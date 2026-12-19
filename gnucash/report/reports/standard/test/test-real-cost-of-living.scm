;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-real-cost-of-living.scm : Unit & E2E tests for Phase 14
;; Real Cost of Living (IPCA-Deflated Expenses) & Lifestyle Creep.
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

(use-modules (gnucash core-utils))
(use-modules (gnucash engine))
(use-modules (gnucash app-utils))
(use-modules (gnucash json parser))
(use-modules (gnucash report))
(use-modules (gnucash report stylesheets plain))
(use-modules (gnucash reports portfolio-opt))
(use-modules (gnucash reports standard real-cost-of-living))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-64))
(use-modules (ice-9 format))
(use-modules (tests test-engine-extras))
(use-modules (tests srfi64-extras))
(use-modules (tests test-report-extras))

(setlocale LC_ALL "C")

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-real-cost-of-living")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (rcl-engine-unit-tests)
  (rcl-report-e2e-tests)
  (test-end "test-real-cost-of-living"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (near? a b tol)
  (< (abs (- a b)) tol))

(define (extract-rcl-data-json html-str)
  (let* ((marker "var realCostOfLivingData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_REAL_COST_OF_LIVING_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (make-month-labels y0 m0 count)
  (let loop ((y y0) (m m0) (k 0) (acc '()))
    (if (>= k count)
        (reverse acc)
        (let ((lbl (format #f "~4,'0d-~2,'0d" y m))
              (nm (if (= m 12) 1 (1+ m)))
              (ny (if (= m 12) (1+ y) y)))
          (loop ny nm (1+ k) (cons lbl acc))))))

(define (make-cum-ipca monthly-rate count)
  (let loop ((k 0) (f 1.0) (acc '(0.0)))
    (if (>= k count)
        (reverse acc)
        (let ((nf (* f (+ 1.0 monthly-rate))))
          (loop (1+ k) nf (cons (- nf 1.0) acc))))))

(define (find-cat cats name)
  (find (lambda (c)
          (equal? (or (assoc-ref c 'name) (assoc-ref c "name")) name))
        (if (vector? cats) (vector->list cats) cats)))

(define (rcl-engine-unit-tests)
  (test-group "rcl-engine-unit"
    (let* ((labels (make-month-labels 2025 1 24))
           (ipca (make-cum-ipca 0.01 24))
           ;; Category growing at exact IPCA (1%/mo) -> real change ~0%
           (v-ipca (list->vector (map (lambda (k) (* 2000.0 (expt 1.01 (+ k 0.5)))) (iota 24))))
           ;; Category jumping +25% real in year 2 -> creep
           (v-creep (list->vector (map (lambda (k)
                                         (* (if (< k 12) 1000.0 1250.0)
                                            (expt 1.01 (+ k 0.5))))
                                       (iota 24))))
           ;; Category growing +6% real in year 2 -> watch
           (v-watch (list->vector (map (lambda (k)
                                         (* (if (< k 12) 1000.0 1060.0)
                                            (expt 1.01 (+ k 0.5))))
                                       (iota 24))))
           ;; Category falling -15% real in year 2 -> down
           (v-down (list->vector (map (lambda (k)
                                        (* (if (< k 12) 1000.0 850.0)
                                           (expt 1.01 (+ k 0.5))))
                                      (iota 24))))
           ;; Tiny category jumping +80% real but below minMonthlySpend=100 -> NOT creep
           (v-tiny (list->vector (map (lambda (k)
                                        (* (if (< k 12) 30.0 54.0)
                                           (expt 1.01 (+ k 0.5))))
                                      (iota 24))))
           ;; Income flat in real terms
           (inc-vec (list->vector (map (lambda (k) (* 10000.0 (expt 1.01 (+ k 0.5)))) (iota 24))))
           (res (gnc:compute-real-cost-of-living
                 (list
                  `((name . "Aluguel") (bucket . "essential") (nominalByPeriod . ,v-ipca))
                  `((name . "Restaurantes") (bucket . "lifestyle") (nominalByPeriod . ,v-creep))
                  `((name . "Academia") (bucket . "lifestyle") (nominalByPeriod . ,v-watch))
                  `((name . "Transporte") (bucket . "essential") (nominalByPeriod . ,v-down))
                  `((name . "Apps") (bucket . "lifestyle") (nominalByPeriod . ,v-tiny)))
                 inc-vec labels ipca
                 '((comparisonMode . auto-12m-or-half)
                   (creepThresholdPct . 10.0)
                   (minMonthlySpend . 100.0))))
           (cats (assoc-ref res 'categories))
           (c-alug (find-cat cats "Aluguel"))
           (c-rest (find-cat cats "Restaurantes"))
           (c-acad (find-cat cats "Academia"))
           (c-tran (find-cat cats "Transporte"))
           (c-apps (find-cat cats "Apps")))
      (test-assert "Expense tracking IPCA yields ~0% real change and 'stable'"
        (and (assoc-ref res 'hasIpca)
             (near? (assoc-ref c-alug 'realChangePct) 0.0 0.05)
             (equal? (assoc-ref c-alug 'creepStatus) "stable")))
      (test-assert "Expense +25% real triggers 'creep', +6% 'watch', -15% 'down', tiny below floor stays 'stable'"
        (and (equal? (assoc-ref c-rest 'creepStatus) "creep")
             (near? (assoc-ref c-rest 'realChangePct) 25.0 0.1)
             (equal? (assoc-ref c-acad 'creepStatus) "watch")
             (equal? (assoc-ref c-tran 'creepStatus) "down")
             (equal? (assoc-ref c-apps 'creepStatus) "stable")
             (= (assoc-ref res 'creepCategoryCount) 1)
             (= (assoc-ref res 'watchCategoryCount) 1)))
      (test-assert "Budget mix shares sum to 100% and savings rate compresses when real spending rises"
        (and (near? (+ (assoc-ref res 'essentialPctRecent)
                       (assoc-ref res 'lifestylePctRecent)
                       (assoc-ref res 'savingsPctRecent))
                    100.0 1e-4)
             (< (assoc-ref res 'recentSavingsRatePct) (assoc-ref res 'baseSavingsRatePct))
             (< (assoc-ref res 'savingsRateDeltaPp) 0.0)))
      ;; Fallback without IPCA
      (let ((res-nom (gnc:compute-real-cost-of-living
                      (list `((name . "Aluguel") (bucket . "essential") (nominalByPeriod . ,v-ipca)))
                      inc-vec labels #f '())))
        (test-assert "Fallback without IPCA sets hasIpca=#f and uses nominal values unchanged"
          (and (not (assoc-ref res-nom 'hasIpca))
               (near? (assoc-ref res-nom 'windowIpcaPct) 0.0 1e-9)
               (near? (assoc-ref res-nom 'recentMonthlyReal)
                      (assoc-ref res-nom 'recentMonthlyNom) 1e-9))))

      ;; Price vs Frequency (Volume) decomposition, Laspeyres basket inflation, and median outlier resistance
      (let* ((tx-10 (make-vector 24 10))
             ;; Cafe: flat real ticket=20, freq 10 -> 15 tx/mo (+50% volume, 0% real price inflation)
             (tx-cafe (list->vector (map (lambda (k) (if (< k 12) 10 15)) (iota 24))))
             (v-cafe (list->vector (map (lambda (k)
                                          (* (if (< k 12) 200.0 300.0)
                                             (expt 1.01 (+ k 0.5))))
                                        (iota 24))))
             ;; Restaurantes: constant 10 tx/mo, ticket +25% real
             (p-rest-samp (list->vector
                           (map (lambda (k)
                                  (let ((f (expt 1.01 (+ k 0.5)))
                                        (base (if (< k 12) 100.0 125.0)))
                                    (make-list 10 (* base f))))
                                (iota 24))))
             ;; MercadoOutlier: 9 flat real purchases (100) + 1 huge spike in year 2 (500) -> median ~0%, avg +40%
             (tx-out (make-vector 24 10))
             (v-out (list->vector (map (lambda (k)
                                         (* (if (< k 12) 1000.0 1400.0)
                                            (expt 1.01 (+ k 0.5))))
                                       (iota 24))))
             (p-out-samp (list->vector
                          (map (lambda (k)
                                 (let ((f (expt 1.01 (+ k 0.5))))
                                   (if (< k 12)
                                       (make-list 10 (* 100.0 f))
                                       (cons (* 500.0 f) (make-list 9 (* 100.0 f))))))
                               (iota 24))))
             (res-pv (gnc:compute-real-cost-of-living
                      (list
                       `((name . "Restaurantes") (bucket . "lifestyle")
                         (nominalByPeriod . ,v-creep)
                         (txCountByPeriod . ,tx-10)
                         (purchaseSamplesByPeriod . ,p-rest-samp))
                       `((name . "Cafe") (bucket . "lifestyle")
                         (nominalByPeriod . ,v-cafe)
                         (txCountByPeriod . ,tx-cafe)))
                      inc-vec labels ipca
                      '((comparisonMode . auto-12m-or-half)
                        (creepThresholdPct . 10.0)
                        (minMonthlySpend . 100.0))))
             (pv-cats (assoc-ref res-pv 'categories))
             (pv-rest (find-cat pv-cats "Restaurantes"))
             (pv-cafe (find-cat pv-cats "Cafe"))
             ;; Expected Laspeyres real price inflation: base spend 1000 (rest, +25%) + 200 (cafe, 0%) = 250 / 1200 = +20.833%
             ;; Whereas total real spending jumped (1250+300)/(1000+200) - 1 = +29.167% because of Cafe's volume jump.
             (res-out (gnc:compute-real-cost-of-living
                       (list
                        `((name . "MercadoOutlier") (bucket . "essential")
                          (nominalByPeriod . ,v-out)
                          (txCountByPeriod . ,tx-out)
                          (purchaseSamplesByPeriod . ,p-out-samp)))
                       inc-vec labels ipca
                       '((comparisonMode . auto-12m-or-half))))
             (c-out (find-cat (assoc-ref res-out 'categories) "MercadoOutlier")))
        (test-assert "Price vs Frequency decomposition separates pure price creep from pure volume creep"
          (and (equal? (assoc-ref pv-rest 'primaryDriver) "price")
               (near? (assoc-ref pv-rest 'freqChangePct) 0.0 1e-6)
               (near? (assoc-ref pv-rest 'ticketRealInflationPct) 25.0 0.1)
               (equal? (assoc-ref pv-cafe 'primaryDriver) "volume")
               (near? (assoc-ref pv-cafe 'freqChangePct) 50.0 1e-6)
               (near? (assoc-ref pv-cafe 'ticketRealInflationPct) 0.0 0.1)))
        (test-assert "Laspeyres basket price inflation excludes Cafe volume surge and Base-100 indices start at 100"
          (and (near? (assoc-ref res-pv 'basketRealPriceInflationPct) (* 100.0 (/ 250.0 1200.0)) 0.15)
               (< (assoc-ref res-pv 'basketRealPriceInflationPct)
                  (- (assoc-ref res-pv 'totalRealChangePct) 5.0))
               (near? (vector-ref (assoc-ref res-pv 'ipcaIndexByPeriod) 0) 100.0 1e-6)
               (near? (vector-ref (assoc-ref res-pv 'basketPriceIndexByPeriod) 0) 100.0 1e-6)))
        (test-assert "Median ticket real change resists single outlier spike while mean ticket rises +40%"
          (and (near? (assoc-ref c-out 'ticketRealInflationPct) 40.0 0.15)
               (near? (assoc-ref c-out 'medianTicketRealChangePct) 0.0 0.15)))))))

(define (rcl-report-e2e-tests)
  (test-group-with-cleanup "rcl-report-e2e"
    (let* ((env (create-test-env))
           (root (gnc-get-current-root-account))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Salary" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "INSS" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "IRRF" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Aluguel" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Supermercado" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Restaurantes" (list (cons 'type ACCT-TYPE-EXPENSE))))))
           (bank (cdr (assoc "Bank" accounts)))
           (salary (cdr (assoc "Salary" accounts)))
           (inss (cdr (assoc "INSS" accounts)))
           (irrf (cdr (assoc "IRRF" accounts)))
           (rent (cdr (assoc "Aluguel" accounts)))
           (groc (cdr (assoc "Supermercado" accounts)))
           (rest (cdr (assoc "Restaurantes" accounts)))
           (rest-full-name (gnc-account-get-full-name rest))
           (prev-cache-dir (getenv "GNC_BENCHMARK_CACHE_DIR"))
           (tmpdir (format #f "/tmp/gnc-rcl-ipca-~a" (getpid))))

      ;; Helper: create a single multi-split expense transaction (counts as 1 purchase)
      (define (add-split-expense-txn d m y src dst amt1 amt2 desc)
        (let* ((book (gnc-get-current-book))
               (curr (gnc-default-report-currency))
               (txn (xaccMallocTransaction book))
               (s-src (xaccMallocSplit book))
               (s-d1 (xaccMallocSplit book))
               (s-d2 (xaccMallocSplit book)))
          (xaccTransBeginEdit txn)
          (xaccTransSetCurrency txn curr)
          (xaccTransSetDate txn d m y)
          (xaccTransSetDescription txn desc)
          (xaccSplitSetAccount s-src src)
          (xaccSplitSetParent s-src txn)
          (xaccSplitSetValue s-src (- (+ amt1 amt2)))
          (xaccSplitSetAmount s-src (- (+ amt1 amt2)))
          (xaccSplitSetAccount s-d1 dst)
          (xaccSplitSetParent s-d1 txn)
          (xaccSplitSetValue s-d1 amt1)
          (xaccSplitSetAmount s-d1 amt1)
          (xaccSplitSetAccount s-d2 dst)
          (xaccSplitSetParent s-d2 txn)
          (xaccSplitSetValue s-d2 amt2)
          (xaccSplitSetAmount s-d2 amt2)
          (xaccTransCommitEdit txn)))

      ;; Populate 24 months (2025-01 .. 2026-12)
      ;; - Restaurantes: 2 tx/mo x 500 = 1000 in 2025 vs 4 tx/mo x 350 = 1400 in 2026 -> volume driver
      ;; - Supermercado: 4 tx/mo in both years (1 multi-split txn proving dedup = 4 tx/mo, not 5)
      ;;   with ticket rising 250 -> 325 (+30% nom) -> price driver
      (do ((k 0 (1+ k))) ((>= k 24))
        (let* ((y (+ 2025 (quotient k 12)))
               (m (1+ (modulo k 12)))
               (rent-amt (inexact->exact (round (* 2000.0 (expt 1.005 (+ k 0.5))))))
               (groc-t (if (< k 12) 250 325))
               (groc-s1 (if (< k 12) 100 130))
               (groc-s2 (- groc-t groc-s1)))
          (env-transfer env 5 m y salary bank 10000 #:description "Monthly Salary")
          (env-transfer env 5 m y bank inss 1000 #:description "INSS")
          (env-transfer env 5 m y bank irrf 1000 #:description "IRRF")
          (env-transfer env 10 m y bank rent rent-amt #:description "Rent")
          ;; 4 grocery purchases/mo (first one split into 2 expense splits in same category)
          (add-split-expense-txn 3 m y bank groc groc-s1 groc-s2 "Groceries Split")
          (env-transfer env 10 m y bank groc groc-t #:description "Groceries 2")
          (env-transfer env 17 m y bank groc groc-t #:description "Groceries 3")
          (env-transfer env 24 m y bank groc groc-t #:description "Groceries 4")
          ;; Restaurantes: 2 purchases x 500 in 2025; 4 purchases x 350 in 2026
          (if (< k 12)
              (begin
                (env-transfer env 12 m y bank rest 500 #:description "Dining 1")
                (env-transfer env 22 m y bank rest 500 #:description "Dining 2"))
              (begin
                (env-transfer env 6 m y bank rest 350 #:description "Dining 1")
                (env-transfer env 12 m y bank rest 350 #:description "Dining 2")
                (env-transfer env 18 m y bank rest 350 #:description "Dining 3")
                (env-transfer env 24 m y bank rest 350 #:description "Dining 4")))))

      (false-if-exception (mkdir tmpdir))
      (setenv "GNC_BENCHMARK_CACHE_DIR" tmpdir)
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (call-with-output-file (string-append tmpdir "/IPCA.csv")
            (lambda (p)
              (display "# fetched: 2024-12-01..2027-01-01\ndate,value\n" p)
              (do ((k 0 (1+ k))) ((>= k 24))
                (let ((y (+ 2025 (quotient k 12)))
                      (m (1+ (modulo k 12))))
                  (format p "~4,'0d-~2,'0d-01,0.50\n" y m)))))
          (let ((options (gnc:make-report-options real-cost-of-living-uuid)))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 1 1 2025)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 31 12 2026)))
            (let* ((html (gnc:options->render real-cost-of-living-uuid options
                                              "test-rcl" "rcl-e2e"))
                   (sxml (gnc:options->sxml real-cost-of-living-uuid options
                                            "test-rcl" "rcl-e2e"
                                            #:strip-tag "script"))
                   (data (extract-rcl-data-json html))
                   (ana (and data (assoc-ref data "analysis")))
                   (cats (and ana (vector->list (assoc-ref ana "categories"))))
                   (c-rent (and cats (find-cat cats (gnc-account-get-full-name rent))))
                   (c-groc (and cats (find-cat cats (gnc-account-get-full-name groc))))
                   (c-rest (and cats (find-cat cats rest-full-name)))
                   (c-inss (and cats (find-cat cats (gnc-account-get-full-name inss))))
                   (c-irrf (and cats (find-cat cats (gnc-account-get-full-name irrf))))
                   (template (gnc:find-report-template real-cost-of-living-uuid))
                   (rid (gnc:make-report real-cost-of-living-uuid options))
                   (robj (gnc-report-find rid))
                   (csv (gnc:html-document-export-string
                         ((gnc:report-template-export-thunk template) robj 'csv))))
              (test-assert "E2E: IPCA loaded, payroll taxes auto-excluded, creep/down/stable statuses accurate"
                (and sxml data ana c-rent c-groc c-rest c-inss c-irrf
                     (assoc-ref ana "hasIpca")
                     (assoc-ref data "defaultRealMode")
                     (equal? (assoc-ref c-inss "bucket") "exclude")
                     (equal? (assoc-ref c-irrf "bucket") "exclude")
                     (equal? (assoc-ref c-rent "creepStatus") "stable")
                     (equal? (assoc-ref c-groc "creepStatus") "creep")
                     (equal? (assoc-ref c-rest "creepStatus") "creep")
                     (> (assoc-ref ana "lifestylePctRecent") 10.0)
                     (> (assoc-ref ana "savingsPctRecent") 30.0)))
              (test-assert "E2E: Multi-tx counting, multi-split dedup, price vs volume drivers, and basket price index"
                (and (number? (assoc-ref ana "basketPriceInflationPct"))
                     (vector? (assoc-ref ana "ipcaIndexByPeriod"))
                     (vector? (assoc-ref ana "basketPriceIndexByPeriod"))
                     (near? (assoc-ref c-groc "baseTxPerMonth") 4.0 1e-6)
                     (near? (assoc-ref c-groc "recentTxPerMonth") 4.0 1e-6)
                     (near? (assoc-ref c-groc "ticketNomInflationPct") 30.0 0.2)
                     (number? (assoc-ref c-groc "medianTicketRealChangePct"))
                     (equal? (assoc-ref c-groc "primaryDriver") "price")
                     (near? (assoc-ref c-rest "baseTxPerMonth") 2.0 1e-6)
                     (near? (assoc-ref c-rest "recentTxPerMonth") 4.0 1e-6)
                     (near? (assoc-ref c-rest "freqChangePct") 100.0 1e-6)
                     (near? (assoc-ref c-rest "ticketNomInflationPct") -30.0 0.2)
                     (equal? (assoc-ref c-rest "primaryDriver") "volume")))
              (test-assert "E2E: Report HTML includes required interactive DOM IDs and valid CSV export"
                (and (string-contains html "trend-canvas")
                     (string-contains html "mix-canvas")
                     (string-contains html "creep-wrap")
                     (string-contains html "cat-sel")
                     (string-contains html "cat-canvas")
                     (string-contains html "price-wrap")
                     (string-contains html "mode-real")
                     (string-contains html "mode-nom")
                     (string-contains html "thr-inp")
                     (string-contains html "gncReportOption")
                     (string? csv)
                     (string-contains csv "IPCA Factor")
                     (string-contains csv "Basket Price Index")
                     (string-contains csv "Ticket Inflation (Nom %)")
                     (string-contains csv "Primary Driver")
                     (string-contains csv "Annual Real Impact")
                     (string-contains csv "Restaurantes")))
              ;; Test Category Bucket Overrides JSON: move Restaurantes -> essential
              (set-option! options "Budget Mix" "Category Bucket Overrides JSON"
                           (format #f "{\"~a\":\"essential\"}" rest-full-name))
              (let* ((html-ovr (gnc:options->render real-cost-of-living-uuid options
                                                    "test-rcl-ovr" "rcl-ovr"))
                     (data-ovr (extract-rcl-data-json html-ovr))
                     (ana-ovr (and data-ovr (assoc-ref data-ovr "analysis"))))
                (test-assert "E2E: Category Bucket Overrides JSON shifts Restaurantes from Lifestyle to Essential"
                  (and data-ovr ana-ovr
                       (near? (assoc-ref ana-ovr "lifestylePctRecent") 0.0 1e-6)
                       (> (assoc-ref ana-ovr "essentialPctRecent")
                          (+ (assoc-ref ana "essentialPctRecent") 10.0))))))))
        (lambda ()
          (false-if-exception (delete-file (string-append tmpdir "/IPCA.csv")))
          (false-if-exception (rmdir tmpdir))
          (if prev-cache-dir
              (setenv "GNC_BENCHMARK_CACHE_DIR" prev-cache-dir)
              (unsetenv "GNC_BENCHMARK_CACHE_DIR")))))
    (teardown)))
