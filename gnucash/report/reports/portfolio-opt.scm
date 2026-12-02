;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; portfolio-opt.scm : Portfolio optimization strategies (Min Variance,
;; Max Sharpe vs CDI, Risk Parity, Max Diversification, Equal Weight)
;; and shared TWR / CDI benchmark helpers for GnuCash reports.
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 2 of
;; the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program; if not, contact:
;;
;; Free Software Foundation           Voice:  +1-617-542-5942
;; 51 Franklin Street, Fifth Floor    Fax:    +1-617-542-2652
;; Boston, MA  02110-1301,  USA       gnu@gnu.org
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-module (gnucash reports portfolio-opt))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash report))
(use-modules (gnucash json parser))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))
(use-modules (ice-9 popen))
(use-modules (ice-9 rdelim))

(export gnc:benchmark-cache-dir)
(export gnc:read-benchmark-cache)
(export gnc:benchmark-needs-fetch?)
(export gnc:compute-cdi-return-series)
(export gnc:run-benchmark-fetch)
(export gnc:compute-account-set-twr-series)
(export gnc:project-capped-simplex)
(export gnc:optimize-min-variance)
(export gnc:optimize-max-sharpe)
(export gnc:optimize-max-diversification)
(export gnc:optimize-risk-parity)
(export gnc:portfolio-metrics)
(export gnc:portfolio-optimize-macro-classes)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Shared Benchmark / CDI Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (gnc:benchmark-cache-dir)
  (let ((env-dir (getenv "GNC_BENCHMARK_CACHE_DIR")))
    (if (and env-dir (not (string-null? env-dir)))
        env-dir
        (gnc-build-userdata-path "benchmarks"))))

(define (read-all-from-port port)
  (let loop ((lines '()))
    (let ((line (read-line port 'concat)))
      (if (eof-object? line)
          (string-concatenate-reverse lines)
          (loop (cons line lines))))))

(define (gnc:read-benchmark-cache cache-path)
  (if (not (file-exists? cache-path))
      (list #f #f '())
      (call-with-input-file cache-path
        (lambda (port)
          (let loop ((f-start #f) (f-end #f) (rows '()))
            (let ((line (read-line port)))
              (cond
               ((eof-object? line)
                (list f-start f-end
                      (sort rows (lambda (a b) (string<? (car a) (car b))))))
               (else
                (let ((trimmed (string-trim-both line)))
                  (cond
                   ((string-prefix? "# fetched:" trimmed)
                    (let* ((range-str (string-trim-both
                                       (substring trimmed (string-length "# fetched:"))))
                           (sep (string-contains range-str "..")))
                      (if sep
                          (loop (substring range-str 0 sep)
                                (substring range-str (+ sep 2))
                                rows)
                          (loop f-start f-end rows))))
                   ((or (string-null? trimmed)
                        (string-prefix? "#" trimmed)
                        (string=? trimmed "date,value"))
                    (loop f-start f-end rows))
                   (else
                    (let ((comma (string-index trimmed #\,)))
                      (if comma
                          (let ((d (string-trim-both (substring trimmed 0 comma)))
                                (v (string->number
                                    (string-trim-both (substring trimmed (1+ comma))))))
                            (if (and (not (string-null? d)) v)
                                (loop f-start f-end (cons (cons d v) rows))
                                (loop f-start f-end rows)))
                          (loop f-start f-end rows))))))))))))))

(define (gnc:benchmark-needs-fetch? f-start f-end from-iso to-iso today-iso)
  (let ((eff-end (if (string<=? to-iso today-iso) to-iso today-iso)))
    (and (string<=? from-iso eff-end)
         (or (not f-start)
             (not f-end)
             (string>? f-start from-iso)
             (string<? f-end eff-end)))))

(define (gnc:compute-cdi-return-series rows date-isos)
  (if (null? rows)
      #f
      (let* ((t0-iso (car date-isos))
             (tn-iso (last date-isos))
             (active-rows (filter (lambda (r)
                                    (and (string>? (car r) t0-iso)
                                         (string<=? (car r) tn-iso)))
                                  rows)))
        (if (and (null? active-rows) (string<? t0-iso tn-iso))
            #f
            (let loop ((dates date-isos)
                       (rs active-rows)
                       (factor 1.0)
                       (acc '()))
              (if (null? dates)
                  (reverse acc)
                  (let ((d-iso (car dates)))
                    (let inner ((rs rs) (f factor))
                      (if (and (pair? rs) (string<=? (caar rs) d-iso))
                          (inner (cdr rs) (* f (+ 1.0 (/ (exact->inexact (cdar rs)) 100.0))))
                          (loop (cdr dates) rs f (cons (- f 1.0) acc)))))))))))

(define (read-trimmed-first-line path)
  (and (file-exists? path)
       (call-with-input-file path
         (lambda (port)
           (let ((line (read-line port)))
             (and (string? line)
                  (let ((trimmed (string-trim-both line)))
                    (and (not (string-null? trimmed)) trimmed))))))))

(define (resolve-benchmark-python)
  (let* ((env-py (getenv "GNC_BENCHMARK_PYTHON"))
         (local-venv-py (gnc-build-scm-path "gnucash/reports/support/.venv/bin/python"))
         (configured-py (read-trimmed-first-line
                         (gnc-build-scm-path "gnucash/reports/support/benchmark-python.txt"))))
    (cond
     ((and env-py (not (string-null? env-py)) (file-exists? env-py)) env-py)
     ((file-exists? local-venv-py) local-venv-py)
     ((and configured-py (file-exists? configured-py)) configured-py)
     (else "python3"))))

(define (gnc:run-benchmark-fetch cache-dir from-iso to-iso specs)
  (let ((script-path (gnc-build-scm-path "gnucash/reports/support/benchmark-fetch.py"))
        (python-exe (resolve-benchmark-python)))
    (if (not (file-exists? script-path))
        (format #f (G_ "Fetcher script not found: ~a") script-path)
        (catch #t
          (lambda ()
            (let* ((port (apply open-pipe* OPEN_READ
                                python-exe script-path
                                "--cache-dir" cache-dir
                                "--start" from-iso
                                "--end" to-iso
                                specs))
                   (output (read-all-from-port port))
                   (status (close-pipe port))
                   (exit-code (status:exit-val status)))
              (if (and exit-code (zero? exit-code))
                  (let* ((parsed (json-string->scm output))
                         (raw-results (assoc-ref parsed "results"))
                         (results (cond
                                   ((vector? raw-results) (vector->list raw-results))
                                   ((list? raw-results) raw-results)
                                   (else '()))))
                    (string-join
                     (map (lambda (item)
                            (let ((spec (or (assoc-ref item "spec") "?"))
                                  (st (or (assoc-ref item "status") "?"))
                                  (err (assoc-ref item "error")))
                              (cond
                               ((equal? st "error")
                                (format #f "~a: ~a (~a)" spec (G_ "error") (or err "")))
                               ((equal? st "cached")
                                (format #f "~a: ~a" spec (G_ "up to date")))
                               (else
                                (format #f "~a: ~a (+~a)" spec (G_ "updated")
                                        (or (assoc-ref item "added") 0))))))
                          results)
                     " | "))
                  (format #f (G_ "Fetch failed (exit ~a): ~a") exit-code output))))
          (lambda (key . args)
            (format #f (G_ "Fetch error: ~a ~a") key args))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Historical Time-Weighted Return (TWR) per Account Set
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (dedupe-sorted-nums lst)
  (let loop ((rest lst) (acc '()))
    (cond
     ((null? rest) (reverse acc))
     ((and (pair? acc) (= (car rest) (car acc)))
      (loop (cdr rest) acc))
     (else
      (loop (cdr rest) (cons (car rest) acc))))))

(define (gnc:compute-account-set-twr-series account-set dates-list
                                             report-currency exchange-fn
                                             return-acct-set)
  (define (collector->report-currency-amount c date)
    (gnc:gnc-monetary-amount
     (gnc:sum-collector-commodity
      c report-currency
      (lambda (a b) (exchange-fn a b date)))))

  (if (or (null? account-set) (< (length dates-list) 2))
      (values #f #f)
      (let ((t0 (car dates-list))
            (tn (last dates-list))
            (acct-set (make-hash-table))
            (seen-txns (make-hash-table))
            (cf-by-date (make-hash-table))
            (pre-ie-by-date (make-hash-table))
            (post-ie-by-date (make-hash-table)))
        (for-each (cut hash-set! acct-set <> #t) account-set)
        (for-each
         (lambda (acc)
           (for-each
            (lambda (split)
              (let* ((trans (xaccSplitGetParent split))
                     (tx-date (xaccTransGetDate trans)))
                (unless (or (hash-ref seen-txns trans)
                            (xaccTransGetIsClosingTxn trans)
                            (<= tx-date t0)
                            (> tx-date tn))
                  (hash-set! seen-txns trans #t)
                  (let* ((trans-curr (xaccTransGetCurrency trans))
                         (splits (xaccTransGetSplitList trans))
                         (cf-date (gnc:time64-end-day-time tx-date)))
                    (let loop-s ((rest splits) (va 0) (has-amt? #f) (ve 0))
                      (if (null? rest)
                          (when has-amt?
                            (let* ((same-sign? (or (and (> va 0) (> ve 0))
                                                   (and (< va 0) (< ve 0))))
                                   (cf-raw (if (or (zero? ve) same-sign?) 0 (- ve)))
                                   (ie-raw (if (zero? cf-raw) va (- va cf-raw)))
                                   (conv-amt
                                    (lambda (amt)
                                      (let ((mon (gnc:make-gnc-monetary trans-curr amt)))
                                        (gnc-numeric-convert
                                         (gnc:gnc-monetary-amount
                                          (exchange-fn mon report-currency cf-date))
                                         (gnc-commodity-get-fraction report-currency)
                                         GNC-RND-ROUND)))))
                              (when (not (zero? cf-raw))
                                (let ((cf-conv (conv-amt cf-raw)))
                                  (hashv-set! cf-by-date cf-date
                                              (+ (or (hashv-ref cf-by-date cf-date) 0)
                                                 cf-conv))))
                              (when (not (zero? ie-raw))
                                (let ((ie-conv (conv-amt ie-raw))
                                      (target-tbl (if (> cf-raw 0)
                                                      post-ie-by-date
                                                      pre-ie-by-date)))
                                  (hashv-set! target-tbl cf-date
                                              (+ (or (hashv-ref target-tbl cf-date) 0)
                                                 ie-conv))))))
                          (let* ((s (car rest))
                                 (sa (xaccSplitGetAccount s)))
                            (cond
                             ((null? sa)
                              (loop-s (cdr rest) va has-amt? ve))
                             ((hash-ref acct-set sa)
                              (if (zero? (xaccSplitGetAmount s))
                                  (loop-s (cdr rest) va has-amt? ve)
                                  (loop-s (cdr rest)
                                          (+ va (xaccSplitGetValue s))
                                          #t
                                          ve)))
                             ((or (eqv? (xaccAccountGetType sa) ACCT-TYPE-TRADING)
                                  (and return-acct-set (hash-ref return-acct-set sa)))
                              (loop-s (cdr rest) va has-amt? ve))
                             (else
                              (loop-s (cdr rest) va has-amt?
                                      (+ ve (xaccSplitGetValue s))))))))))))
            (xaccAccountGetSplits acc)))
         account-set)

        (let* ((cf-dates (sort (hash-map->list (lambda (k v) k) cf-by-date) <))
               (v-pre-by-date (make-hash-table))
               (pre-zero-by-date (make-hash-table))
               (eval-dates (dedupe-sorted-nums
                            (sort (append dates-list cf-dates) <)))
               (account-monetaries
                (map
                 (lambda (acc)
                   (let ((comm (xaccAccountGetCommodity acc)))
                     (gnc:account-accumulate-at-dates
                      acc eval-dates
                      #:split->elt (lambda (s)
                                     (gnc:make-gnc-monetary
                                      comm (xaccSplitGetNoclosingBalance s)))
                      #:nosplit->elt (gnc:make-gnc-monetary comm 0))))
                 account-set))
               (date-collectors (apply map gnc:monetaries-add account-monetaries))
               (zero-holdings-list (map gnc-commodity-collector-allzero? date-collectors))
               (values-list (map collector->report-currency-amount date-collectors eval-dates)))
          (when (pair? cf-dates)
            (let* ((pre-dates (map (lambda (d) (- (gnc:time64-start-day-time d) 1))
                                   cf-dates))
                   (pre-monetaries
                    (map
                     (lambda (acc)
                       (let ((comm (xaccAccountGetCommodity acc)))
                         (gnc:account-accumulate-at-dates
                          acc pre-dates
                          #:split->elt (lambda (s)
                                         (gnc:make-gnc-monetary
                                          comm (xaccSplitGetNoclosingBalance s)))
                          #:nosplit->elt (gnc:make-gnc-monetary comm 0))))
                     account-set))
                   (pre-collectors (apply map gnc:monetaries-add pre-monetaries))
                   (pre-zeros (map gnc-commodity-collector-allzero? pre-collectors))
                   (pre-values (map collector->report-currency-amount
                                    pre-collectors cf-dates)))
              (for-each (cut hashv-set! v-pre-by-date <> <>) cf-dates pre-values)
              (for-each (cut hashv-set! pre-zero-by-date <> <>) cf-dates pre-zeros)))
          (if (every zero? values-list)
              (values #f #f)
              (let ((twr-by-date (make-hash-table))
                    (active-by-date (make-hash-table))
                    (v0 (exact->inexact (car values-list)))
                    (z0 (car zero-holdings-list)))
                (hashv-set! twr-by-date (car eval-dates) 0.0)
                (hashv-set! active-by-date (car eval-dates)
                            (or (not z0) (> (abs v0) 1e-6)))
                (let loop ((dates (cdr eval-dates))
                           (vals (cdr values-list))
                           (zero-holds (cdr zero-holdings-list))
                           (v-prev v0)
                           (growth 1.0))
                  (unless (null? dates)
                    (let* ((d (car dates))
                           (v (exact->inexact (car vals)))
                           (zero-hold? (car zero-holds))
                           (cf (exact->inexact (or (hashv-ref cf-by-date d) 0)))
                           (pre-ie (exact->inexact (or (hashv-ref pre-ie-by-date d) 0)))
                           (post-ie (exact->inexact (or (hashv-ref post-ie-by-date d) 0)))
                           (v-pre (exact->inexact (or (hashv-ref v-pre-by-date d) 0)))
                           (pre-zero? (hashv-ref pre-zero-by-date d))
                           (factor
                            (cond
                             ((zero? cf)
                              (cond
                               ((and (> v-prev 0.0) (> v 0.0)) (/ v v-prev))
                               ((and (> v-prev 0.0) (or zero-hold? (< v 0.0))) 0.0)
                               (else 1.0)))
                             ((and (> v-prev 0.0) zero-hold? (< cf 0.0))
                              (max 0.0 (/ (- cf) v-prev)))
                             ((> v-prev 0.0)
                              (if (and (<= (+ v-pre pre-ie) 0.0)
                                       (> cf 0.0)
                                       (> (+ v-pre cf pre-ie post-ie) 0.0))
                                  (let ((f-pre (max 0.0 (/ v-pre v-prev)))
                                        (base-post (+ v-pre cf)))
                                    (* f-pre
                                       (max 0.0
                                            (/ (+ base-post pre-ie post-ie)
                                               base-post))))
                                  (let* ((f-pre (max 0.0 (/ (+ v-pre pre-ie) v-prev)))
                                         (base-post (+ v-pre pre-ie cf))
                                         (f-post (if (and (not (zero? post-ie))
                                                          (> base-post 0.0))
                                                     (max 0.0 (/ (+ base-post post-ie)
                                                                 base-post))
                                                     1.0)))
                                    (* f-pre f-post))))
                             ((and pre-zero? (> cf 0.0))
                              (let ((total-ie (+ pre-ie post-ie)))
                                (if (not (zero? total-ie))
                                    (max 0.0 (/ (+ cf total-ie) cf))
                                    1.0)))
                             ((and (not (zero? post-ie)) (> (+ v-pre cf) 0.0))
                              (let ((base-post (+ v-pre cf)))
                                (max 0.0 (/ (+ base-post post-ie) base-post))))
                             (else 1.0)))
                           (next-v-prev
                            (cond
                             ((and (zero? cf) (> v-prev 0.0) (= v 0.0) (not zero-hold?))
                              v-prev)
                             ((and (not (zero? cf)) (<= v-prev 0.0) pre-zero? (> cf 0.0))
                              (let ((basis (+ cf pre-ie post-ie)))
                                (if (> basis 0.0) basis v)))
                             (else v)))
                           (new-growth (* growth (max 0.0 factor))))
                      (hashv-set! twr-by-date d (- new-growth 1.0))
                      (hashv-set! active-by-date d (or (not zero-hold?) (> (abs v) 1e-6)))
                      (loop (cdr dates) (cdr vals) (cdr zero-holds)
                            next-v-prev new-growth))))
                (values
                 (map (cut hashv-ref twr-by-date <>) dates-list)
                 (map (lambda (d) (and (hashv-ref active-by-date d) #t)) dates-list))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Linear Algebra & Box-Constrained Simplex Optimization
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (ensure-fvec x)
  (let* ((lst (if (vector? x) (vector->list x) x))
         (v (list->vector (map exact->inexact lst))))
    v))

(define (ensure-fmat m)
  (let ((rows (if (vector? m) (vector->list m) m)))
    (list->vector (map ensure-fvec rows))))

(define (vec-dot a b)
  (let ((n (vector-length a)))
    (let loop ((i 0) (s 0.0))
      (if (>= i n)
          s
          (loop (1+ i) (+ s (* (vector-ref a i) (vector-ref b i))))))))

(define (vec-l2-norm a)
  (sqrt (max 0.0 (vec-dot a a))))

(define (vec-linf-diff a b)
  (let ((n (vector-length a)))
    (let loop ((i 0) (mx 0.0))
      (if (>= i n)
          mx
          (loop (1+ i) (max mx (abs (- (vector-ref a i) (vector-ref b i)))))))))

(define (vec-add-scaled a s b)
  (let* ((n (vector-length a))
         (out (make-vector n 0.0)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! out i (+ (vector-ref a i) (* s (vector-ref b i))))
        (loop (1+ i))))
    out))

(define (mat-vec-mul m w)
  (let* ((n (vector-length m))
         (out (make-vector n 0.0)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! out i (vec-dot (vector-ref m i) w))
        (loop (1+ i))))
    out))

(define (quad-form m w)
  (vec-dot w (mat-vec-mul m w)))

(define (mat-trace m)
  (let ((n (vector-length m)))
    (let loop ((i 0) (s 0.0))
      (if (>= i n)
          s
          (loop (1+ i) (+ s (vector-ref (vector-ref m i) i)))))))

(define (regularize-cov raw-cov)
  (let* ((m (ensure-fmat raw-cov))
         (n (vector-length m))
         (avg-diag (if (> n 0) (/ (mat-trace m) n) 0.0))
         (eps (* 1e-10 (max 1e-8 avg-diag)))
         (out (make-vector n #())))
    (let loop-i ((i 0))
      (when (< i n)
        (let* ((src (vector-ref m i))
               (row (make-vector n 0.0)))
          (let loop-j ((j 0))
            (when (< j n)
              (let ((sym (* 0.5 (+ (vector-ref (vector-ref m i) j)
                                   (vector-ref (vector-ref m j) i)))))
                (vector-set! row j (if (= i j) (+ sym eps) sym)))
              (loop-j (1+ j))))
          (vector-set! out i row))
        (loop-i (1+ i))))
    out))

(define (clamp-val x lo hi)
  (max lo (min hi x)))

(define (ensure-bound-vec b n default-val)
  (cond
   ((<= n 0) #())
   ((number? b) (make-vector n (exact->inexact b)))
   ((or (vector? b) (list? b))
    (let ((v (ensure-fvec b)))
      (if (= (vector-length v) n)
          v
          (make-vector n (exact->inexact default-val)))))
   (else (make-vector n (exact->inexact default-val)))))

(define (bounds-feasible? lo-vec hi-vec)
  (let ((n (vector-length lo-vec)))
    (and (> n 0)
         (= n (vector-length hi-vec))
         (let loop ((i 0) (s-lo 0.0) (s-hi 0.0))
           (if (>= i n)
               (and (<= s-lo (+ 1.0 1e-9))
                    (>= s-hi (- 1.0 1e-9)))
               (let ((li (vector-ref lo-vec i))
                     (hi-i (vector-ref hi-vec i)))
                 (and (>= li -1e-9)
                      (<= hi-i (+ 1.0 1e-9))
                      (<= li (+ hi-i 1e-9))
                      (loop (1+ i) (+ s-lo li) (+ s-hi hi-i)))))))))

(define (resolve-bounds n lo-in hi-in)
  (let* ((lo-raw (ensure-bound-vec lo-in n 0.0))
         (hi-raw (ensure-bound-vec hi-in n 1.0))
         (ok? (bounds-feasible? lo-raw hi-raw))
         (lo (if ok? lo-raw (make-vector n 0.0)))
         (hi (if ok? hi-raw (make-vector n 1.0))))
    (values lo hi ok?)))

(define (gnc:project-capped-simplex v-in lo-in hi-in)
  (let* ((v (ensure-fvec v-in))
         (n (vector-length v)))
    (if (<= n 0)
        #()
        (call-with-values
            (lambda () (resolve-bounds n lo-in hi-in))
          (lambda (lo hi _ok)
            (let ((low-init
                   (let loop ((i 1) (m (- (vector-ref v 0) (vector-ref hi 0))))
                     (if (>= i n)
                         (- m 1.0)
                         (loop (1+ i) (min m (- (vector-ref v i) (vector-ref hi i)))))))
                  (high-init
                   (let loop ((i 1) (m (- (vector-ref v 0) (vector-ref lo 0))))
                     (if (>= i n)
                         (+ m 1.0)
                         (loop (1+ i) (max m (- (vector-ref v i) (vector-ref lo i))))))))
              (let loop-bin ((iter 0) (low low-init) (high high-init))
                (let* ((mid (* 0.5 (+ low high)))
                       (s (let loop-s ((i 0) (acc 0.0))
                            (if (>= i n)
                                acc
                                (loop-s (1+ i)
                                        (+ acc (clamp-val (- (vector-ref v i) mid)
                                                          (vector-ref lo i)
                                                          (vector-ref hi i))))))))
                  (if (>= iter 64)
                      (let ((out (make-vector n 0.0)))
                        (let loop-set ((i 0))
                          (when (< i n)
                            (vector-set! out i
                                         (clamp-val (- (vector-ref v i) mid)
                                                    (vector-ref lo i)
                                                    (vector-ref hi i)))
                            (loop-set (1+ i))))
                        ;; Distribute any tiny rounding drift strictly within per-coordinate bounds
                        (let ((err (- 1.0 (let loop-sum ((i 0) (a 0.0))
                                            (if (>= i n) a (loop-sum (1+ i) (+ a (vector-ref out i))))))))
                          (let loop-adj ((i 0) (rem err))
                            (when (and (< i n) (> (abs rem) 1e-12))
                              (let* ((cur (vector-ref out i))
                                     (cand (clamp-val (+ cur rem)
                                                      (vector-ref lo i)
                                                      (vector-ref hi i)))
                                     (delta (- cand cur)))
                                (vector-set! out i cand)
                                (loop-adj (1+ i) (- rem delta))))))
                        out)
                      (if (> s 1.0)
                          (loop-bin (1+ iter) mid high)
                          (loop-bin (1+ iter) low mid)))))))))))

(define (make-uniform-weights n)
  (if (<= n 0)
      #()
      (make-vector n (/ 1.0 n))))

(define (pgd-minimize obj-and-grad w0 lo hi max-iters init-step)
  (let* ((n (vector-length w0))
         (w-start (gnc:project-capped-simplex w0 lo hi)))
    (let loop ((iter 0)
               (w w-start)
               (step init-step))
      (if (>= iter max-iters)
          w
          (call-with-values
              (lambda () (obj-and-grad w))
            (lambda (f grad)
              (let ((gnorm (vec-l2-norm grad)))
                (if (< gnorm 1e-15)
                    w
                    (let loop-bt ((alpha step) (bt 0))
                      (let* ((cand (gnc:project-capped-simplex
                                    (vec-add-scaled w (- alpha) grad)
                                    lo hi)))
                        (call-with-values
                            (lambda () (obj-and-grad cand))
                          (lambda (f-cand _)
                            (let ((desc (- f-cand f))
                                  (lin (* 1e-4 (vec-dot grad (vec-add-scaled cand -1.0 w)))))
                              (cond
                               ((or (<= desc lin) (< (- f-cand f) -1e-15))
                                (if (< (vec-linf-diff cand w) 1e-10)
                                    cand
                                    (loop (1+ iter) cand (min (* init-step 8.0) (* alpha 1.25)))))
                               ((>= bt 35)
                                w)
                               (else
                                (loop-bt (* 0.5 alpha) (1+ bt)))))))))))))))))

(define (gnc:optimize-min-variance cov-in lo hi)
  (let* ((cov (regularize-cov cov-in))
         (n (vector-length cov)))
    (if (<= n 1)
        (make-uniform-weights n)
        (let* ((tr (max 1e-12 (mat-trace cov)))
               (init-step (/ 2.0 tr)))
          (pgd-minimize
           (lambda (w)
             (let ((gw (mat-vec-mul cov w)))
               (values (* 0.5 (vec-dot w gw)) gw)))
           (make-uniform-weights n)
           lo hi 800 init-step)))))

(define (gnc:optimize-mean-var-gamma mu-in cov-in gamma lo hi)
  (let* ((mu (ensure-fvec mu-in))
         (cov (regularize-cov cov-in))
         (n (vector-length cov)))
    (if (<= n 1)
        (make-uniform-weights n)
        (let* ((tr (max 1e-12 (mat-trace cov)))
               (init-step (/ 2.0 tr)))
          (pgd-minimize
           (lambda (w)
             (let* ((sw (mat-vec-mul cov w))
                    (obj (- (* 0.5 (vec-dot w sw)) (* gamma (vec-dot mu w))))
                    (grad (vec-add-scaled sw (- gamma) mu)))
               (values obj grad)))
           (make-uniform-weights n)
           lo hi 800 init-step)))))

(define (optimize-ratio-max num-in cov-in lo hi)
  (let* ((a (ensure-fvec num-in))
         (cov (regularize-cov cov-in))
         (n (vector-length cov)))
    (if (<= n 1)
        (make-uniform-weights n)
        (let* ((eval-ratio
                (lambda (w)
                  (let* ((e (vec-dot a w))
                         (v (max 1e-18 (quad-form cov w))))
                    (/ e (sqrt v)))))
               (ratio-neg-obj-and-grad
                (lambda (w)
                  (let* ((sw (mat-vec-mul cov w))
                         (e (vec-dot a w))
                         (v (max 1e-18 (vec-dot w sw)))
                         (s (sqrt v))
                         (v32 (* v s))
                         ;; Minimize -R(w), so grad = -(V*a - E*(Sigma w)) / V^(3/2)
                         (g (let ((out (make-vector n 0.0)))
                              (let loop ((i 0))
                                (when (< i n)
                                  (let ((num-i (- (* v (vector-ref a i))
                                                  (* e (vector-ref sw i)))))
                                    (vector-set! out i (/ (- num-i) v32)))
                                  (loop (1+ i))))
                              out)))
                    (values (/ (- e) s) g))))
               ;; Normalized-step PGD for scale-invariant ratio objective
               (run-from
                (lambda (w0)
                  (let loop ((iter 0)
                             (w (gnc:project-capped-simplex w0 lo hi))
                             (alpha 0.5))
                    (if (>= iter 800)
                        w
                        (call-with-values
                            (lambda () (ratio-neg-obj-and-grad w))
                          (lambda (f grad)
                            (let ((gnorm (vec-l2-norm grad)))
                              (if (< gnorm 1e-15)
                                  w
                                  (let ((dir (let ((out (make-vector n 0.0)))
                                               (let loop-d ((i 0))
                                                 (when (< i n)
                                                   (vector-set! out i (/ (vector-ref grad i) gnorm))
                                                   (loop-d (1+ i))))
                                               out)))
                                    (let loop-bt ((a-step alpha) (bt 0))
                                      (let ((cand (gnc:project-capped-simplex
                                                   (vec-add-scaled w (- a-step) dir)
                                                   lo hi)))
                                        (call-with-values
                                            (lambda () (ratio-neg-obj-and-grad cand))
                                          (lambda (f-cand _)
                                            (if (or (< f-cand (- f 1e-15))
                                                    (<= (- f-cand f)
                                                        (* 1e-5 (vec-dot grad (vec-add-scaled cand -1.0 w)))))
                                                (if (and (< (vec-linf-diff cand w) 1e-10) (> iter 5))
                                                    cand
                                                    (loop (1+ iter) cand (min 1.0 (* a-step 1.3))))
                                                (if (>= bt 35)
                                                    w
                                                    (loop-bt (* 0.5 a-step) (1+ bt)))))))))))))))))
               (w-minvar (gnc:optimize-min-variance cov lo hi))
               (w-maxnum (gnc:project-capped-simplex
                          (let ((mx (max 1e-12 (vec-l2-norm a)))
                                (out (make-vector n 0.0)))
                            (let loop ((i 0))
                              (when (< i n)
                                (vector-set! out i (* 1000.0 (/ (vector-ref a i) mx)))
                                (loop (1+ i))))
                            out)
                          lo hi))
               (w-unif (gnc:project-capped-simplex (make-uniform-weights n) lo hi))
               (vertex-cands
                (map (lambda (idx)
                       (let ((v (make-vector n 0.0)))
                         (vector-set! v idx 1000.0)
                         (gnc:project-capped-simplex v lo hi)))
                     (iota n)))
               (base-cands (append (list w-maxnum w-unif w-minvar) vertex-cands))
               (pos-cands (filter (lambda (w) (> (vec-dot a w) 1e-12)) base-cands))
               (starts (if (pair? pos-cands) pos-cands base-cands))
               (optimized (map run-from (take starts (min 4 (length starts)))))
               (all-cands (append optimized base-cands)))
          (fold (lambda (cand best)
                  (if (> (eval-ratio cand) (eval-ratio best)) cand best))
                (car all-cands)
                (cdr all-cands))))))

(define (gnc:optimize-max-sharpe mu-in rf cov-in lo hi)
  (let* ((mu (ensure-fvec mu-in))
         (n (vector-length mu))
         (rf-f (exact->inexact rf))
         (excess (make-vector n 0.0)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! excess i (- (vector-ref mu i) rf-f))
        (loop (1+ i))))
    (optimize-ratio-max excess cov-in lo hi)))

(define (gnc:optimize-max-diversification cov-in lo hi)
  (let* ((cov (regularize-cov cov-in))
         (n (vector-length cov))
         (vols (make-vector n 0.0)))
    (let loop ((i 0))
      (when (< i n)
        (vector-set! vols i (sqrt (max 1e-14 (vector-ref (vector-ref cov i) i))))
        (loop (1+ i))))
    (optimize-ratio-max vols cov lo hi)))

(define (gnc:optimize-risk-parity cov-in lo hi)
  (let* ((cov (regularize-cov cov-in))
         (n (vector-length cov)))
    (if (<= n 1)
        (make-uniform-weights n)
        ;; Phase 1: Spinu Cyclical Coordinate Descent on unconstrained y > 0
        (let* ((target-rc (/ 1.0 n))
               (y (make-vector n (/ 1.0 (sqrt (max 1e-12 (mat-trace cov)))))))
          (let loop-sweep ((sweep 0))
            (when (< sweep 300)
              (let ((max-diff 0.0))
                (let loop-i ((i 0))
                  (when (< i n)
                    (let* ((row (vector-ref cov i))
                           (aii (vector-ref row i))
                           (b (let loop-j ((j 0) (acc 0.0))
                                (if (>= j n)
                                    acc
                                    (loop-j (1+ j)
                                            (if (= j i)
                                                acc
                                                (+ acc (* (vector-ref row j)
                                                          (vector-ref y j))))))))
                           (disc (max 0.0 (+ (* b b) (/ (* 4.0 aii) n))))
                           (yi-new (/ (+ (- b) (sqrt disc)) (* 2.0 aii)))
                           (yi-old (vector-ref y i)))
                      (set! max-diff (max max-diff (abs (- yi-new yi-old))))
                      (vector-set! y i (max 1e-15 yi-new)))
                    (loop-i (1+ i))))
                (when (> max-diff 1e-11)
                  (loop-sweep (1+ sweep))))))
          (call-with-values
              (lambda () (resolve-bounds n lo hi))
            (lambda (lo-vec hi-vec _ok)
              (let* ((ysum (let loop-s ((i 0) (s 0.0))
                             (if (>= i n) s (loop-s (1+ i) (+ s (vector-ref y i))))))
                     (w-erc (let ((out (make-vector n 0.0)))
                              (let loop ((i 0))
                                (when (< i n)
                                  (vector-set! out i (/ (vector-ref y i) ysum))
                                  (loop (1+ i))))
                              out))
                     (within-bounds?
                      (let loop ((i 0))
                        (or (>= i n)
                            (and (>= (vector-ref w-erc i) (- (vector-ref lo-vec i) 1e-9))
                                 (<= (vector-ref w-erc i) (+ (vector-ref hi-vec i) 1e-9))
                                 (loop (1+ i)))))))
                (if within-bounds?
                    (gnc:project-capped-simplex w-erc lo hi)
                    ;; Phase 2: Constrained Risk Parity via normalized-step PGD on dispersion loss
                    (let* ((rc-obj-and-grad
                            (lambda (w)
                              (let* ((sw (mat-vec-mul cov w))
                                     (v (max 1e-18 (vec-dot w sw)))
                                     (rc-diff (make-vector n 0.0))
                                     (obj 0.0)
                                     (sum-rc-wg 0.0))
                                (let loop-i ((i 0))
                                  (when (< i n)
                                    (let* ((wgi (* (vector-ref w i) (vector-ref sw i)))
                                           (ri (- (/ wgi v) target-rc)))
                                      (vector-set! rc-diff i ri)
                                      (set! obj (+ obj (* ri ri)))
                                      (set! sum-rc-wg (+ sum-rc-wg (* ri wgi))))
                                    (loop-i (1+ i))))
                                (let ((grad (make-vector n 0.0)))
                                  (let loop-k ((k 0))
                                    (when (< k n)
                                      (let* ((gk (vector-ref sw k))
                                             (rk (vector-ref rc-diff k))
                                             (col-dot
                                              (let loop-i ((i 0) (acc 0.0))
                                                (if (>= i n)
                                                    acc
                                                    (loop-i (1+ i)
                                                            (+ acc (* (vector-ref rc-diff i)
                                                                      (vector-ref w i)
                                                                      (vector-ref (vector-ref cov i) k)))))))
                                             (dk (* (/ 2.0 v)
                                                    (- (+ (* rk gk) col-dot)
                                                       (* (/ (* 2.0 gk) v) sum-rc-wg)))))
                                        (vector-set! grad k dk))
                                      (loop-k (1+ k))))
                                  (values obj grad))))))
                      (let loop ((iter 0)
                                 (w (gnc:project-capped-simplex w-erc lo hi))
                                 (alpha 0.25))
                        (if (>= iter 500)
                            w
                            (call-with-values
                                (lambda () (rc-obj-and-grad w))
                              (lambda (f grad)
                                (let ((gnorm (vec-l2-norm grad)))
                                  (if (< gnorm 1e-15)
                                      w
                                      (let ((dir (let ((out (make-vector n 0.0)))
                                                   (let loop-d ((i 0))
                                                     (when (< i n)
                                                       (vector-set! out i (/ (vector-ref grad i) gnorm))
                                                       (loop-d (1+ i))))
                                                   out)))
                                        (let loop-bt ((a-step alpha) (bt 0))
                                          (let ((cand (gnc:project-capped-simplex
                                                       (vec-add-scaled w (- a-step) dir)
                                                       lo hi)))
                                            (call-with-values
                                                (lambda () (rc-obj-and-grad cand))
                                              (lambda (f-cand _)
                                                (if (or (< f-cand (- f 1e-15))
                                                        (<= (- f-cand f)
                                                            (* 1e-5 (vec-dot grad (vec-add-scaled cand -1.0 w)))))
                                                    (if (and (< (vec-linf-diff cand w) 1e-10) (> iter 5))
                                                        cand
                                                        (loop (1+ iter) cand (min 1.0 (* a-step 1.25))))
                                                    (if (>= bt 35)
                                                        w
                                                        (loop-bt (* 0.5 a-step) (1+ bt))))))))))))))))))))))))

(define (gnc:portfolio-metrics w-in mu-period-in rf-period cov-period-in periods-per-year)
  (let* ((w (ensure-fvec w-in))
         (mu (ensure-fvec mu-period-in))
         (cov (ensure-fmat cov-period-in))
         (n (vector-length w))
         (p (exact->inexact periods-per-year))
         (ret-period (vec-dot w mu))
         (ann-ret (* p ret-period))
         (rf-ann (* p (exact->inexact rf-period)))
         (sw (mat-vec-mul cov w))
         (var-period (max 0.0 (vec-dot w sw)))
         (ann-vol (sqrt (* p var-period)))
         (sharpe (if (> ann-vol 1e-9) (/ (- ann-ret rf-ann) ann-vol) 0.0))
         (weighted-ann-vols
          (let loop ((i 0) (s 0.0))
            (if (>= i n)
                s
                (let ((sig-i (sqrt (* p (max 0.0 (vector-ref (vector-ref cov i) i))))))
                  (loop (1+ i) (+ s (* (vector-ref w i) sig-i)))))))
         (div-ratio (if (> ann-vol 1e-9) (/ weighted-ann-vols ann-vol) 1.0))
         (rc (let ((out (make-vector n 0.0)))
               (if (> var-period 1e-15)
                   (let loop ((i 0))
                     (when (< i n)
                       (vector-set! out i (/ (* (vector-ref w i) (vector-ref sw i))
                                             var-period))
                       (loop (1+ i))))
                   (let loop ((i 0))
                     (when (< i n)
                       (vector-set! out i (/ 1.0 (max 1 n)))
                       (loop (1+ i)))))
               out)))
    `((weights . ,w)
      (annReturn . ,ann-ret)
      (annVol . ,ann-vol)
      (sharpe . ,sharpe)
      (divRatio . ,div-ratio)
      (riskContrib . ,rc))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Efficient Frontier & Multi-Strategy Orchestrator
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (compute-efficient-frontier mu-vec cov-mat lo hi periods-per-year rf-period)
  (let* ((n (vector-length mu-vec))
         (w-min (gnc:optimize-min-variance cov-mat lo hi))
         (m-min (gnc:portfolio-metrics w-min mu-vec rf-period cov-mat periods-per-year))
         (w-max-ret
          (let ((mx (max 1e-12 (vec-l2-norm mu-vec)))
                (scaled (make-vector n 0.0)))
            (let loop ((i 0))
              (when (< i n)
                (vector-set! scaled i (* 1000.0 (/ (vector-ref mu-vec i) mx)))
                (loop (1+ i))))
            (gnc:project-capped-simplex scaled lo hi)))
         (m-max (gnc:portfolio-metrics w-max-ret mu-vec rf-period cov-mat periods-per-year))
         (mu-min (vec-dot w-min mu-vec))
         (mu-max (vec-dot w-max-ret mu-vec))
         (spread (max 1e-8 (- mu-max mu-min)))
         (avg-var (max 1e-12 (/ (mat-trace cov-mat) (max 1 n))))
         (gamma-scale (/ avg-var spread))
         (t-grid '(0.02 0.05 0.1 0.2 0.35 0.5 0.75 1.0 1.4 2.0 3.0 5.0 8.0 14.0 25.0 50.0 100.0 250.0 1000.0))
         (raw-pts
          (cons m-min
                (append
                 (map (lambda (t)
                        (let ((w (gnc:optimize-mean-var-gamma mu-vec cov-mat
                                                              (* t gamma-scale) lo hi)))
                          (gnc:portfolio-metrics w mu-vec rf-period cov-mat periods-per-year)))
                      t-grid)
                 (list m-max))))
         (sorted-pts
          (stable-sort
           raw-pts
           (lambda (a b)
             (let ((va (assoc-ref a 'annVol))
                   (vb (assoc-ref b 'annVol)))
               (if (> (abs (- va vb)) 1e-7)
                   (< va vb)
                   (< (assoc-ref a 'annReturn) (assoc-ref b 'annReturn))))))))
    ;; Enforce non-dominated monotone envelope & deduplicate close points
    (let loop ((rest sorted-pts) (best-ret -1e18) (acc '()))
      (if (null? rest)
          (list->vector (reverse acc))
          (let* ((pt (car rest))
                 (vol (assoc-ref pt 'annVol))
                 (ret (assoc-ref pt 'annReturn)))
            (if (>= ret (- best-ret 1e-7))
                (let* ((kept-ret (max best-ret ret))
                       (near-prev? (and (pair? acc)
                                        (< (abs (- vol (assoc-ref (car acc) 'annVol))) 1e-4)
                                        (< (abs (- kept-ret (assoc-ref (car acc) 'annReturn))) 1e-4))))
                  (if near-prev?
                      (loop (cdr rest) kept-ret acc)
                      (loop (cdr rest) kept-ret
                            (cons `((annVol . ,vol)
                                    (annReturn . ,kept-ret)
                                    (sharpe . ,(assoc-ref pt 'sharpe))
                                    (weights . ,(assoc-ref pt 'weights)))
                                  acc))))
                (loop (cdr rest) best-ret acc)))))))

(define (twr-to-period-returns twr-list)
  (let ((vec (list->vector twr-list))
        (len (length twr-list)))
    (let loop ((t 1) (acc '()))
      (if (>= t len)
          (list->vector (reverse acc))
          (let* ((prev (+ 1.0 (exact->inexact (vector-ref vec (- t 1)))))
                 (curr (+ 1.0 (exact->inexact (vector-ref vec t))))
                 (r (if (> prev 1e-9) (- (/ curr prev) 1.0) 0.0)))
            (loop (1+ t) (cons r acc)))))))

(define (gnc:portfolio-optimize-macro-classes names twr-lists active-lists dates-list
                                              cdi-series fallback-rf-annual
                                              min-w max-w
                                              cur-target-weights cur-actual-weights)
  (let* ((n (length names))
         (num-dates (length dates-list)))
    (cond
     ((< n 2)
      `((ok . #f)
        (reason . insufficient-macros)
        (message . ,(G_ "At least 2 macro classes with historical data are required for portfolio optimization."))))
     ((< num-dates 3)
      `((ok . #f)
        (reason . insufficient-periods)
        (message . ,(G_ "At least 3 evaluation dates (2 return periods) are required for portfolio optimization. Choose a smaller Step Size or wider date interval."))))
     (else
      (let* ((total-periods (- num-dates 1))
             (period-vecs (map twr-to-period-returns twr-lists))
             (active-vecs (map list->vector active-lists))
             (common-indices
              (filter
               (lambda (p)
                 (every (lambda (avec)
                          (and (vector-ref avec p)
                               (vector-ref avec (1+ p))))
                        active-vecs))
               (iota total-periods)))
             (used-full-fallback? (< (length common-indices) 3))
             (sel-indices (if used-full-fallback?
                              (iota total-periods)
                              common-indices))
             (k (length sel-indices))
             (dates-vec (list->vector dates-list))
             (span-days
              (let loop ((idxs sel-indices) (tot 0.0))
                (if (null? idxs)
                    tot
                    (let* ((p (car idxs))
                           (dt (/ (- (vector-ref dates-vec (1+ p))
                                     (vector-ref dates-vec p))
                                  86400.0)))
                      (loop (cdr idxs) (+ tot (max 1.0 dt)))))))
             (avg-days (if (> k 0) (/ span-days k) 30.4375))
             (periods-per-year (/ 365.25 (max 1.0 avg-days)))
             (sel-returns
              (map (lambda (pvec)
                     (list->vector (map (lambda (p) (vector-ref pvec p)) sel-indices)))
                   period-vecs))
             ;; Sample mean vector (length N)
             (mu-vec
              (list->vector
               (map (lambda (rvec)
                      (let loop ((i 0) (s 0.0))
                        (if (>= i k) (/ s k) (loop (1+ i) (+ s (vector-ref rvec i))))))
                    sel-returns)))
             ;; Sample covariance matrix (N x N)
             (ret-vecs (list->vector sel-returns))
             (denom (exact->inexact (max 1 (- k 1))))
             (cov-mat
              (let ((m (make-vector n #())))
                (let loop-i ((i 0))
                  (when (< i n)
                    (let ((row (make-vector n 0.0))
                          (ri (vector-ref ret-vecs i))
                          (mui (vector-ref mu-vec i)))
                      (let loop-j ((j 0))
                        (when (< j n)
                          (let ((rj (vector-ref ret-vecs j))
                                (muj (vector-ref mu-vec j)))
                            (let loop-t ((t 0) (acc 0.0))
                              (if (>= t k)
                                  (vector-set! row j (/ acc denom))
                                  (loop-t (1+ t)
                                          (+ acc (* (- (vector-ref ri t) mui)
                                                    (- (vector-ref rj t) muj)))))))
                          (loop-j (1+ j))))
                      (vector-set! m i row))
                    (loop-i (1+ i))))
                m))
             ;; Correlation matrix (N x N)
             (corr-mat
              (let ((c (make-vector n #())))
                (let loop-i ((i 0))
                  (when (< i n)
                    (let ((row (make-vector n 0.0))
                          (si (sqrt (max 0.0 (vector-ref (vector-ref cov-mat i) i)))))
                      (let loop-j ((j 0))
                        (when (< j n)
                          (let ((sj (sqrt (max 0.0 (vector-ref (vector-ref cov-mat j) j)))))
                            (vector-set!
                             row j
                             (cond
                              ((= i j) 1.0)
                              ((and (> si 1e-12) (> sj 1e-12))
                               (clamp-val (/ (vector-ref (vector-ref cov-mat i) j)
                                             (* si sj))
                                          -1.0 1.0))
                              (else 0.0))))
                          (loop-j (1+ j))))
                      (vector-set! c i row))
                    (loop-i (1+ i))))
                c))
             ;; Risk-free rate (CDI or fallback)
             (rf-source (if cdi-series 'cdi 'fallback))
             (rf-period
              (if cdi-series
                  (let* ((cdi-pvec (twr-to-period-returns cdi-series))
                         (s (fold (lambda (p acc) (+ acc (vector-ref cdi-pvec p)))
                                  0.0 sel-indices)))
                    (/ s k))
                  (/ (exact->inexact fallback-rf-annual) periods-per-year)))
             (rf-annual (* periods-per-year rf-period))
             ;; Resolve per-macro bounds (accepts scalar or vector/list)
             (lo-raw (ensure-bound-vec min-w n 0.0))
             (hi-raw (ensure-bound-vec max-w n 1.0))
             (bounds-ok? (bounds-feasible? lo-raw hi-raw))
             (lo (if bounds-ok? lo-raw (make-vector n 0.0)))
             (hi (if bounds-ok? hi-raw (make-vector n 1.0)))
             (bounds-adjusted? (not bounds-ok?))
             ;; Optimize 5 strategies
             (w-minvar (gnc:optimize-min-variance cov-mat lo hi))
             (w-sharpe (gnc:optimize-max-sharpe mu-vec rf-period cov-mat lo hi))
             (w-erc (gnc:optimize-risk-parity cov-mat lo hi))
             (w-div (gnc:optimize-max-diversification cov-mat lo hi))
             (w-eq (make-uniform-weights n))
             (wrap-strategy
              (lambda (key label w)
                (let ((m (gnc:portfolio-metrics w mu-vec rf-period cov-mat periods-per-year)))
                  (cons (cons 'key key) (cons (cons 'label label) m)))))
             (strategies
              (list
               (wrap-strategy "min-variance" (G_ "Min Variance") w-minvar)
               (wrap-strategy "max-sharpe" (G_ "Max Sharpe (CDI)") w-sharpe)
               (wrap-strategy "risk-parity" (G_ "Risk Parity (ERC)") w-erc)
               (wrap-strategy "max-div" (G_ "Max Diversification") w-div)
               (wrap-strategy "equal-weight" (G_ "Equal Weight (1/N)") w-eq)))
             (m-cur-target
              (gnc:portfolio-metrics (ensure-fvec cur-target-weights)
                                     mu-vec rf-period cov-mat periods-per-year))
             (m-cur-actual
              (gnc:portfolio-metrics (ensure-fvec cur-actual-weights)
                                     mu-vec rf-period cov-mat periods-per-year))
             (macro-stats
              (map (lambda (i name avec)
                     (let* ((mu-i (vector-ref mu-vec i))
                            (ann-ret (* periods-per-year mu-i))
                            (ann-vol (sqrt (* periods-per-year
                                              (max 0.0 (vector-ref (vector-ref cov-mat i) i)))))
                            (sharpe (if (> ann-vol 1e-9) (/ (- ann-ret rf-annual) ann-vol) 0.0))
                            (act-count (count (lambda (p) (vector-ref avec (1+ p)))
                                              (iota total-periods))))
                       `((name . ,name)
                         (annReturn . ,ann-ret)
                         (annVol . ,ann-vol)
                         (sharpe . ,sharpe)
                         (activePeriods . ,act-count))))
                   (iota n) names active-vecs))
             (neg-excess?
              (every (lambda (ms) (<= (- (assoc-ref ms 'annReturn) rf-annual) 0.0))
                     macro-stats))
             (frontier
              (compute-efficient-frontier mu-vec cov-mat lo hi periods-per-year rf-period)))
        `((ok . #t)
          (names . ,(list->vector names))
          (numPeriods . ,k)
          (periodsPerYear . ,periods-per-year)
          (rfSource . ,(if (eq? rf-source 'cdi) "cdi" "fallback"))
          (rfAnnual . ,rf-annual)
          (negativeExcess . ,neg-excess?)
          (boundsAdjusted . ,bounds-adjusted?)
          (usedFullPeriodFallback . ,used-full-fallback?)
          (minWeights . ,lo)
          (maxWeights . ,hi)
          (muPeriod . ,mu-vec)
          (rfPeriod . ,rf-period)
          (covMatrix . ,cov-mat)
          (macroStats . ,(list->vector macro-stats))
          (corrMatrix . ,corr-mat)
          (strategies . ,(list->vector strategies))
          (currentTarget . ,m-cur-target)
          (currentActual . ,m-cur-actual)
          (frontier . ,frontier)))))))
