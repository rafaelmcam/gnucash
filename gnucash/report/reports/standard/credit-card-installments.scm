;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; credit-card-installments.scm : Credit Card Installments
;; Tracking & Future Monthly Bills Commitment Projection.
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

(define-module (gnucash reports standard credit-card-installments))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash report))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))
(use-modules (ice-9 regex))

(export credit-card-installments-uuid)
(export gnc:parse-installment-description)
(export gnc:project-credit-card-installments)

(define credit-card-installments-uuid "7c4f2a91e83d46b5a902d1e5c8f3b47a")

(define reportname (N_ "Credit Card Installments & Future Bills"))
(define menuname (N_ "Credit Card Installments & Future Bills"))
(define menutip
  (N_ "Project upcoming monthly credit card commitments from booked installments, projected remaining installments, and scheduled charges"))

(define optname-ref-date (N_ "Start Month Date"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))
(define optname-accounts (N_ "Credit Card Accounts"))
(define optname-horizon (N_ "Projection Horizon (Months)"))
(define optname-include-other (N_ "Include Non-Installment Future Charges"))
(define optname-infer-missing (N_ "Project Missing Remaining Installments (k/N)"))

(define optname-show-chart (N_ "Show Monthly Commitment Chart"))
(define optname-show-matrix (N_ "Show Monthly Bills Matrix"))
(define optname-show-plans (N_ "Show Active Installment Plans"))
(define optname-show-categories (N_ "Show Expense Category Breakdown"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

(define *rx-paren*
  (make-regexp "(^|[[:space:]])[([] *([0-9]{1,2}) */ *([0-9]{1,2}) *[])][[:space:]]*"))
(define *rx-parcela*
  (make-regexp "(^|[[:space:]])(parc\\.?|parcela)[[:space:]]+([0-9]{1,2})[[:space:]]*(/|de)[[:space:]]*([0-9]{1,2})([[:space:]]|$)"
               regexp/icase))
(define *rx-of*
  (make-regexp "(^|[[:space:]])([0-9]{1,2})[[:space:]]+de[[:space:]]+([0-9]{1,2})([[:space:]]|$)"
               regexp/icase))
(define *rx-trailing-slash*
  (make-regexp "[[:space:]]+([0-9]{1,2}) */ *([0-9]{1,2})[[:space:]]*$"))

(define (clean-base-purchase-name s)
  (let* ((trimmed (string-trim-both
                   (regexp-substitute/global #f "[[:space:]]+" (or s "") 'pre " " 'post)))
         (stripped (string-trim-right
                    trimmed
                    (lambda (c)
                      (or (char-whitespace? c)
                          (memv c '(#\- #\– #\: #\, #\;)))))))
    (if (string-null? stripped)
        (G_ "Installment")
        stripped)))

(define (gnc:parse-installment-description desc)
  "Parse installment notation such as 'Store (01/10)', 'Parcela 2/6', or '3 de 12'.
Returns (list base-name current-idx total-count) or #f."
  (if (or (not (string? desc)) (string-null? (string-trim-both desc)))
      #f
      (let ((s (string-trim-both desc)))
        (define (valid-pair? k n max-n)
          (and (integer? k) (integer? n)
               (>= k 1) (>= n 2) (<= n max-n) (<= k n)))
        (define (remove-span str a b)
          (string-append (substring str 0 a) " " (substring str b)))
        (let ((m-paren (let loop ((start 0) (last-m #f))
                         (let ((m (regexp-exec *rx-paren* s start)))
                           (if m (loop (match:end m) m) last-m)))))
          (cond
           (m-paren
            (let ((k (string->number (match:substring m-paren 2)))
                  (n (string->number (match:substring m-paren 3))))
              (if (valid-pair? k n 99)
                  (list (clean-base-purchase-name
                         (remove-span s (match:start m-paren) (match:end m-paren)))
                        k n)
                  #f)))
           ((regexp-exec *rx-parcela* s)
            => (lambda (m)
                 (let ((k (string->number (match:substring m 3)))
                       (n (string->number (match:substring m 5))))
                   (if (valid-pair? k n 99)
                       (list (clean-base-purchase-name
                              (remove-span s (match:start m) (match:end m)))
                             k n)
                       #f))))
           ((regexp-exec *rx-of* s)
            => (lambda (m)
                 (let ((k (string->number (match:substring m 2)))
                       (n (string->number (match:substring m 3))))
                   (if (valid-pair? k n 99)
                       (list (clean-base-purchase-name
                              (remove-span s (match:start m) (match:end m)))
                             k n)
                       #f))))
           ((regexp-exec *rx-trailing-slash* s)
            => (lambda (m)
                 (let* ((start (match:start m))
                        (k (string->number (match:substring m 1)))
                        (n (string->number (match:substring m 2)))
                        (prefix-before (substring s 0 start)))
                   ;; Avoid matching date suffixes like 15/03/2026 or 12/05
                   (if (and (valid-pair? k n 60)
                            (not (string-suffix? "/" (string-trim-right prefix-before))))
                       (list (clean-base-purchase-name prefix-before) k n)
                       #f))))
           (else #f))))))

(define (time64->year-month t64)
  (let ((bdt (gnc-localtime t64)))
    (cons (+ 1900 (tm:year bdt))
          (+ 1 (tm:mon bdt)))))

(define (ym-diff y m ref-y ref-m)
  (+ (* (- y ref-y) 12) (- m ref-m)))

(define (add-months-ym ref-y ref-m delta)
  (let* ((tot (+ (* ref-y 12) (- ref-m 1) delta))
         (y (quotient tot 12))
         (m0 (modulo tot 12)))
    (cons y (+ m0 1))))

(define (format-ym y m)
  (format #f "~4,'0d-~2,'0d" y m))

(define (float->monetary currency val)
  (let ((scu (max 1 (gnc-commodity-get-fraction currency))))
    (gnc:make-gnc-monetary currency
                           (/ (inexact->exact (round (* val scu))) scu))))

(define (make-palette-color idx)
  (let ((colors #("#2563eb" "#dc2626" "#16a34a" "#d97706" "#7c3aed"
                  "#0891b2" "#db2777" "#4f46e5" "#65a30d" "#ea580c")))
    (vector-ref colors (modulo idx (vector-length colors)))))

(define (gnc:project-credit-card-installments card-accounts ref-t64 horizon-months
                                             report-currency exchange-fn
                                             include-other? infer-missing?)
  "Project future monthly commitments across @p horizon-months starting from @p ref-t64's month."
  (let* ((ym0 (time64->year-month ref-t64))
         (ref-y (car ym0))
         (ref-m (cdr ym0))
         (H (max 1 (inexact->exact (round horizon-months))))
         (month-labels (list->vector
                        (map (lambda (i)
                               (let ((ym (add-months-ym ref-y ref-m i)))
                                 (format-ym (car ym) (cdr ym))))
                             (iota H))))
         (m-inst (make-vector H 0.0))
         (m-other (make-vector H 0.0))
         (m-booked (make-vector H 0.0))
         (m-proj (make-vector H 0.0))
         (card-tbl (make-hash-table))
         (card-order '())
         (cat-tbl (make-hash-table))
         (cat-order '())
         (plans-tbl (make-hash-table))
         (plan-order '())
         (seen-splits (make-hash-table)))

    (define (ensure-card! card-guid card-name)
      (or (hash-ref card-tbl card-guid)
          (let ((vec (make-vector H 0.0)))
            (hash-set! card-tbl card-guid (list card-guid card-name vec))
            (set! card-order (cons card-guid card-order))
            (hash-ref card-tbl card-guid))))

    (define (ensure-cat! cat-name)
      (or (hash-ref cat-tbl cat-name)
          (let ((vec (make-vector H 0.0)))
            (hash-set! cat-tbl cat-name (list cat-name vec))
            (set! cat-order (cons cat-name cat-order))
            (hash-ref cat-tbl cat-name))))

    (define (add-bucket-amount! m-idx card-guid card-name cat-name amt is-inst? projected?)
      (when (and (>= m-idx 0) (< m-idx H))
        (let ((card-rec (ensure-card! card-guid card-name))
              (cat-rec (ensure-cat! cat-name)))
          (let ((cvec (list-ref card-rec 2))
                (kvec (list-ref cat-rec 1)))
            (vector-set! cvec m-idx (+ (vector-ref cvec m-idx) amt))
            (vector-set! kvec m-idx (+ (vector-ref kvec m-idx) amt)))
          (if is-inst?
              (vector-set! m-inst m-idx (+ (vector-ref m-inst m-idx) amt))
              (vector-set! m-other m-idx (+ (vector-ref m-other m-idx) amt)))
          (if projected?
              (vector-set! m-proj m-idx (+ (vector-ref m-proj m-idx) amt))
              (vector-set! m-booked m-idx (+ (vector-ref m-booked m-idx) amt))))))

    (define (ensure-plan! pkey base-name card-guid card-name cat-name total-n)
      (or (hash-ref plans-tbl pkey)
          (let ((rec (vector base-name           ;; 0
                             card-guid           ;; 1
                             card-name           ;; 2
                             cat-name            ;; 3
                             total-n             ;; 4
                             (make-hash-table)   ;; 5: booked-indices idx -> #t
                             -1                  ;; 6: max-k-at-or-before-m0
                             #f                  ;; 7: max-k-seen (for projection)
                             -9999               ;; 8: max-k-seen month idx
                             0.0                 ;; 9: last-seen amt
                             0                   ;; 10: booked-in-horizon count
                             0                   ;; 11: projected-in-horizon count
                             0.0                 ;; 12: horizon-total
                             -9999               ;; 13: max-month-idx overall
                             0.0)))              ;; 14: sum booked amts in horizon
            (hash-set! plans-tbl pkey rec)
            (set! plan-order (cons pkey plan-order))
            rec)))

    ;; Ensure every selected card appears cleanly in order
    (for-each
     (lambda (c)
       (ensure-card! (gncAccountGetGUID c) (xaccAccountGetName c)))
     card-accounts)

    ;; 1. Scan all splits across selected credit card accounts
    (for-each
     (lambda (card-acct)
       (let* ((card-guid (gncAccountGetGUID card-acct))
              (card-name (xaccAccountGetName card-acct)))
         (for-each
          (lambda (split)
            (let ((sguid (gncSplitGetGUID split)))
              (unless (hash-ref seen-splits sguid)
                (hash-set! seen-splits sguid #t)
                (let* ((txn (xaccSplitGetParent split))
                       (t64 (xaccTransGetDate txn))
                       (ym (time64->year-month t64))
                       (m-idx (ym-diff (car ym) (cdr ym) ref-y ref-m))
                       (raw-val (xaccSplitGetValue split))
                       (curr (xaccTransGetCurrency txn))
                       (conv (exchange-fn (gnc:make-gnc-monetary curr raw-val)
                                          report-currency t64))
                       (card-amt-signed (exact->inexact (gnc:gnc-monetary-amount conv)))
                       ;; Charge on credit card is negative split value -> positive charge amount
                       (charge-amt (- card-amt-signed))
                       (other-splits
                        (filter (lambda (os)
                                  (not (equal? (gncSplitGetGUID os) sguid)))
                                (xaccTransGetSplitList txn)))
                       (exp-split
                        (find (lambda (os)
                                (let ((oa (xaccSplitGetAccount os)))
                                  (and oa (eqv? (xaccAccountGetType oa) ACCT-TYPE-EXPENSE))))
                              other-splits))
                       (first-other
                        (or exp-split (and (pair? other-splits) (car other-splits))))
                       (cat-name
                        (if (and first-other (xaccSplitGetAccount first-other))
                            (xaccAccountGetName (xaccSplitGetAccount first-other))
                            (G_ "Uncategorized")))
                       ;; Ignore bill payments from bank/cash/asset (positive card split with no expense split)
                       (is-bill-payment? (and (> card-amt-signed 1e-6) (not exp-split)))
                       (desc (xaccTransGetDescription txn))
                       (parsed (gnc:parse-installment-description desc)))
                  (when (and (not is-bill-payment?)
                             (> (abs charge-amt) 1e-6)
                             (>= m-idx -36))
                    (if parsed
                        (let* ((base-name (list-ref parsed 0))
                               (k (list-ref parsed 1))
                               (n (list-ref parsed 2))
                               (pkey (string-append card-guid "|"
                                                    (string-downcase base-name) "|"
                                                    (number->string n)))
                               (prec (ensure-plan! pkey base-name card-guid card-name cat-name n))
                               (bidx-tbl (vector-ref prec 5)))
                          (hashv-set! bidx-tbl k #t)
                          (when (and (<= m-idx 0) (> k (vector-ref prec 6)))
                            (vector-set! prec 6 k))
                          (when (or (not (vector-ref prec 7))
                                    (> k (vector-ref prec 7)))
                            (vector-set! prec 7 k)
                            (vector-set! prec 8 m-idx)
                            (vector-set! prec 9 charge-amt))
                          (when (> m-idx (vector-ref prec 13))
                            (vector-set! prec 13 m-idx))
                          (when (and (>= m-idx 0) (< m-idx H))
                            (vector-set! prec 10 (+ (vector-ref prec 10) 1))
                            (vector-set! prec 12 (+ (vector-ref prec 12) charge-amt))
                            (vector-set! prec 14 (+ (vector-ref prec 14) charge-amt))
                            (add-bucket-amount! m-idx card-guid card-name cat-name
                                                charge-amt #t #f)))
                        ;; Non-installment future/current charge in horizon
                        (when (and include-other? (>= m-idx 0) (< m-idx H))
                          (add-bucket-amount! m-idx card-guid card-name cat-name
                                              charge-amt #f #f))))))))
          (xaccAccountGetSplitList card-acct))))
     card-accounts)

    ;; 2. Optionally infer remaining unbooked installments (k_last + 1 .. N)
    (when infer-missing?
      (for-each
       (lambda (pkey)
         (let* ((prec (hash-ref plans-tbl pkey))
                (base-name (vector-ref prec 0))
                (card-guid (vector-ref prec 1))
                (card-name (vector-ref prec 2))
                (cat-name (vector-ref prec 3))
                (total-n (vector-ref prec 4))
                (bidx-tbl (vector-ref prec 5))
                (max-k (vector-ref prec 7))
                (max-m (vector-ref prec 8))
                (inst-amt (vector-ref prec 9)))
           (when (and max-k (< max-k total-n) (> inst-amt 1e-6))
             (let ((end-proj-idx (+ max-m (- total-n max-k))))
               (when (> end-proj-idx (vector-ref prec 13))
                 (vector-set! prec 13 end-proj-idx)))
             (do ((k (+ max-k 1) (+ k 1)))
                 ((> k total-n))
               (unless (hashv-ref bidx-tbl k)
                 (let ((proj-idx (+ max-m (- k max-k))))
                   (when (and (>= proj-idx 0) (< proj-idx H))
                     (vector-set! prec 11 (+ (vector-ref prec 11) 1))
                     (vector-set! prec 12 (+ (vector-ref prec 12) inst-amt))
                     (add-bucket-amount! proj-idx card-guid card-name cat-name
                                         inst-amt #t #t))))))))
       (reverse plan-order)))

    ;; 3. Summarize cards, categories, active plans, and KPIs
    (let* ((card-recs
            (filter (lambda (rec)
                      (let ((v (list-ref rec 2)))
                        (> (fold + 0.0 (vector->list v)) 1e-6)))
                    (map (lambda (cid) (hash-ref card-tbl cid)) (reverse card-order))))
           (cards-list
            (map (lambda (rec)
                   (let* ((vec (list-ref rec 2))
                          (tot (fold + 0.0 (vector->list vec))))
                     `((guid . ,(list-ref rec 0))
                       (name . ,(list-ref rec 1))
                       (total . ,tot)
                       (monthly . ,vec))))
                 card-recs))
           (total-committed
            (let loop ((i 0) (s 0.0))
              (if (>= i H) s
                  (loop (+ i 1) (+ s (vector-ref m-inst i) (vector-ref m-other i))))))
           (total-inst-h (fold + 0.0 (vector->list m-inst)))
           (total-other-h (fold + 0.0 (vector->list m-other)))
           (cats-raw
            (filter-map
             (lambda (cname)
               (let* ((rec (hash-ref cat-tbl cname))
                      (vec (list-ref rec 1))
                      (tot (fold + 0.0 (vector->list vec))))
                 (and (> (abs tot) 1e-6)
                      `((name . ,cname)
                        (total . ,tot)
                        (monthlyAvg . ,(/ tot H))
                        (sharePct . ,(if (> total-committed 1e-6)
                                         (* 100.0 (/ tot total-committed))
                                         0.0))
                        (monthly . ,vec)))))
             (reverse cat-order)))
           (cats-sorted
            (stable-sort cats-raw (lambda (a b) (> (assoc-ref a 'total) (assoc-ref b 'total)))))
           (active-plans
            (stable-sort
             (filter-map
              (lambda (pkey)
                (let* ((prec (hash-ref plans-tbl pkey))
                       (rem-tot (vector-ref prec 12))
                       (booked-cnt (vector-ref prec 10))
                       (proj-cnt (vector-ref prec 11))
                       (rem-cnt (+ booked-cnt proj-cnt)))
                  (and (> rem-cnt 0)
                       (let* ((end-ym (add-months-ym ref-y ref-m (vector-ref prec 13)))
                              (end-str (format-ym (car end-ym) (cdr end-ym)))
                              (inst-amt (if (> rem-cnt 0)
                                            (/ rem-tot rem-cnt)
                                            (vector-ref prec 9)))
                              (cur-idx (max 0 (vector-ref prec 6)))
                              (status (cond
                                       ((and (> booked-cnt 0) (> proj-cnt 0)) "Mixed")
                                       ((> proj-cnt 0) "Projected")
                                       (else "Booked"))))
                         `((purchase . ,(vector-ref prec 0))
                           (cardGuid . ,(vector-ref prec 1))
                           (cardName . ,(vector-ref prec 2))
                           (category . ,(vector-ref prec 3))
                           (currentIdx . ,cur-idx)
                           (totalCount . ,(vector-ref prec 4))
                           (installmentAmount . ,inst-amt)
                           (remainingCount . ,rem-cnt)
                           (remainingTotal . ,rem-tot)
                           (bookedCount . ,booked-cnt)
                           (projectedCount . ,proj-cnt)
                           (endMonth . ,end-str)
                           (status . ,status))))))
              (reverse plan-order))
             (lambda (a b) (> (assoc-ref a 'remainingTotal) (assoc-ref b 'remainingTotal)))))
           (monthly-rows
            (list->vector
             (map (lambda (i)
                    (let* ((inst-v (vector-ref m-inst i))
                           (oth-v (vector-ref m-other i))
                           (tot-v (+ inst-v oth-v)))
                      `((month . ,(vector-ref month-labels i))
                        (installments . ,inst-v)
                        (other . ,oth-v)
                        (total . ,tot-v)
                        (booked . ,(vector-ref m-booked i))
                        (projected . ,(vector-ref m-proj i))
                        (byCard . ,(list->vector
                                    (map (lambda (c)
                                           `((name . ,(assoc-ref c 'name))
                                             (amount . ,(vector-ref (assoc-ref c 'monthly) i))))
                                         cards-list))))))
                  (iota H))))
           (peak-pair
            (let loop ((i 0) (best-m (vector-ref month-labels 0)) (best-v -1.0))
              (if (>= i H)
                  (cons best-m (max 0.0 best-v))
                  (let ((tv (+ (vector-ref m-inst i) (vector-ref m-other i))))
                    (if (> tv best-v)
                        (loop (+ i 1) (vector-ref month-labels i) tv)
                        (loop (+ i 1) best-m best-v))))))
           (last-inst-idx
            (let loop ((i (- H 1)))
              (cond ((< i 0) -1)
                    ((> (vector-ref m-inst i) 1e-6) i)
                    (else (loop (- i 1))))))
           (inst-free-month
            (cond
             ((< last-inst-idx 0) (vector-ref month-labels 0))
             ((< (+ last-inst-idx 1) H) (vector-ref month-labels (+ last-inst-idx 1)))
             (else #f)))
           (cur-month-tot (+ (vector-ref m-inst 0) (vector-ref m-other 0)))
           (next-month-tot (if (> H 1) (+ (vector-ref m-inst 1) (vector-ref m-other 1)) 0.0)))

      `((months . ,month-labels)
        (horizonMonths . ,H)
        (cards . ,(list->vector cards-list))
        (categories . ,(list->vector cats-sorted))
        (monthlyTotals . ,monthly-rows)
        (activePlans . ,(list->vector active-plans))
        (kpis . ((totalCommitted . ,total-committed)
                 (totalInstallmentsHorizon . ,total-inst-h)
                 (totalOtherHorizon . ,total-other-h)
                 (currentMonth . ,(vector-ref month-labels 0))
                 (currentMonthTotal . ,cur-month-tot)
                 (nextMonthTotal . ,next-month-tot)
                 (peakMonth . ,(car peak-pair))
                 (peakAmount . ,(cdr peak-pair))
                 (activePlanCount . ,(length active-plans))
                 (installmentFreeMonth . ,inst-free-month)))))))

(define (options-generator)
  (let ((options (gnc-new-optiondb)))
    (gnc:options-add-report-date!
     options gnc:pagename-general optname-ref-date "a")

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "b")

    (gnc:options-add-price-source!
     options gnc:pagename-general optname-price-source "c" 'pricedb-nearest)

    (gnc-register-number-range-option options
      gnc:pagename-general optname-horizon "d"
      (N_ "Number of future months (starting at Start Month Date) to project.")
      12.0 3.0 36.0 1.0)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-include-other "e"
      (N_ "Include single/non-installment future charges in monthly bill totals.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-infer-missing "f"
      (N_ "When only past installments like (02/10) are recorded, project the remaining future installments automatically.")
      #t)

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-accounts "a"
      (N_ "Credit card accounts included in installment tracking and future bills projection.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-CREDIT)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-CREDIT))

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-chart "a"
      (N_ "Display interactive stacked bar chart of monthly commitments.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-matrix "b"
      (N_ "Display month-by-month matrix across credit cards.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-plans "c"
      (N_ "Display active installment plans table with remaining count and balance.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-categories "d"
      (N_ "Display expense category breakdown across the projection horizon.")
      #t)

    (gnc:options-add-plot-size!
     options gnc:pagename-display
     optname-plot-width optname-plot-height "e"
     (cons 'percent 100.0) (cons 'pixels 360.0))

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

(define (make-cc-installments-widget wid proj report-currency
                                      width-px chart-px
                                      show-chart? show-matrix? show-plans? show-cats?)
  (let* ((kpis (assoc-ref proj 'kpis))
         (cards (vector->list (assoc-ref proj 'cards)))
         (cats (vector->list (assoc-ref proj 'categories)))
         (mrows (vector->list (assoc-ref proj 'monthlyTotals)))
         (plans (vector->list (assoc-ref proj 'activePlans)))
         (fmt-amt (lambda (v) (gnc:monetary->string (float->monetary report-currency v))))
         (chart-payload
          `((months . ,(assoc-ref proj 'months))
            (cards . ,(list->vector
                       (map (lambda (c idx)
                              `((name . ,(assoc-ref c 'name))
                                (color . ,(make-palette-color idx))
                                (data . ,(assoc-ref c 'monthly))))
                            cards (iota (length cards)))))
            (categories . ,(list->vector
                            (map (lambda (c idx)
                                   `((name . ,(assoc-ref c 'name))
                                     (color . ,(make-palette-color idx))
                                     (data . ,(assoc-ref c 'monthly))))
                                 (take cats (min 8 (length cats)))
                                 (iota (min 8 (length cats))))))
            (bookedSeries . ,(list->vector (map (cut assoc-ref <> 'booked) mrows)))
            (projectedSeries . ,(list->vector (map (cut assoc-ref <> 'projected) mrows)))
            (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
            (labels . ((booked . ,(G_ "Booked"))
                       (projected . ,(G_ "Projected"))))))
         (full-payload
          `((kpis . ,kpis)
            (horizonMonths . ,(assoc-ref proj 'horizonMonths))
            (months . ,(assoc-ref proj 'months))
            (cards . ,(assoc-ref proj 'cards))
            (categories . ,(assoc-ref proj 'categories))
            (monthlyTotals . ,(assoc-ref proj 'monthlyTotals))
            (activePlans . ,(assoc-ref proj 'activePlans))))
         (data-json (gnc:substring-replace
                     (scm->json-string full-payload #:pretty #f)
                     "</" "<\\/"))
         (chart-json (gnc:substring-replace
                      (scm->json-string chart-payload #:pretty #f)
                      "</" "<\\/"))
         (free-str (or (assoc-ref kpis 'installmentFreeMonth)
                       (G_ "Beyond horizon")))
         (kpi-html
          (string-append
           "<div class='cci-kpi-grid'>\n"
           "  <div class='cci-kpi'><div class='cci-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Total Committed (Horizon)")) "</div>"
           "<div class='cci-kpi-val'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'totalCommitted))) "</div>"
           "<div class='cci-kpi-sub'>" (gnc:html-string-sanitize (format #f (G_ "Installments: ~a | Other: ~a")
                                                                           (fmt-amt (assoc-ref kpis 'totalInstallmentsHorizon))
                                                                           (fmt-amt (assoc-ref kpis 'totalOtherHorizon)))) "</div></div>\n"
           "  <div class='cci-kpi'><div class='cci-kpi-lbl'>" (gnc:html-string-sanitize (format #f (G_ "Current Month (~a)") (assoc-ref kpis 'currentMonth))) "</div>"
           "<div class='cci-kpi-val'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'currentMonthTotal))) "</div>"
           "<div class='cci-kpi-sub'>" (gnc:html-string-sanitize (format #f (G_ "Next Month: ~a")
                                                                           (fmt-amt (assoc-ref kpis 'nextMonthTotal)))) "</div></div>\n"
           "  <div class='cci-kpi'><div class='cci-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Peak Commitment Month")) "</div>"
           "<div class='cci-kpi-val'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'peakAmount))) "</div>"
           "<div class='cci-kpi-sub'>" (gnc:html-string-sanitize (assoc-ref kpis 'peakMonth)) "</div></div>\n"
           "  <div class='cci-kpi'><div class='cci-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Active Installment Plans")) "</div>"
           "<div class='cci-kpi-val'>" (number->string (assoc-ref kpis 'activePlanCount)) "</div>"
           "<div class='cci-kpi-sub'>" (gnc:html-string-sanitize (format #f (G_ "Installment-Free Month: ~a") free-str)) "</div></div>\n"
           "</div>\n"))
         (chart-html
          (if (not show-chart?)
              ""
              (string-append
               "<div class='cci-card'>\n"
               "  <div class='cci-card-hdr'>\n"
               "    <span class='cci-title'>" (gnc:html-string-sanitize (G_ "Projected Monthly Credit Card Commitments")) "</span>\n"
               "    <div class='cci-mode-bar'>\n"
               "      <button type='button' class='cci-btn active' data-cci-mode='card'>" (gnc:html-string-sanitize (G_ "By Card")) "</button>\n"
               "      <button type='button' class='cci-btn' data-cci-mode='cat'>" (gnc:html-string-sanitize (G_ "By Category")) "</button>\n"
               "      <button type='button' class='cci-btn' data-cci-mode='src'>" (gnc:html-string-sanitize (G_ "Booked vs Projected")) "</button>\n"
               "    </div>\n"
               "  </div>\n"
               "  <div style='position:relative;height:" (number->string chart-px) "px;width:100%;'><canvas id='" wid "-canvas'></canvas></div>\n"
               "</div>\n")))
         (matrix-html
          (if (not show-matrix?)
              ""
              (let ((card-hdrs (string-concatenate
                                (map (lambda (c)
                                       (string-append "<th class='cci-num'>"
                                                      (gnc:html-string-sanitize (assoc-ref c 'name))
                                                      "</th>"))
                                     cards)))
                    (body-rows
                     (string-concatenate
                      (map (lambda (mr)
                             (let ((byc (vector->list (assoc-ref mr 'byCard))))
                               (string-append
                                "<tr><td>" (gnc:html-string-sanitize (assoc-ref mr 'month)) "</td>"
                                (string-concatenate
                                 (map (lambda (p)
                                        (string-append "<td class='cci-num'>"
                                                       (gnc:html-string-sanitize (fmt-amt (assoc-ref p 'amount)))
                                                       "</td>"))
                                      byc))
                                "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref mr 'installments))) "</td>"
                                "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref mr 'other))) "</td>"
                                "<td class='cci-num cci-bold'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref mr 'total))) "</td></tr>\n")))
                           mrows)))
                    (foot-cards
                     (string-concatenate
                      (map (lambda (c)
                             (string-append "<td class='cci-num'>"
                                            (gnc:html-string-sanitize (fmt-amt (assoc-ref c 'total)))
                                            "</td>"))
                           cards))))
                (string-append
                 "<div class='cci-card'>\n"
                 "  <div class='cci-title'>" (gnc:html-string-sanitize (G_ "Monthly Bills Commitment Matrix")) "</div>\n"
                 "  <div style='overflow-x:auto;'><table class='cci-tbl' id='" wid "-matrix'>\n"
                 "    <thead><tr><th>" (gnc:html-string-sanitize (G_ "Month")) "</th>"
                 card-hdrs
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Installments")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Other")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Total")) "</th></tr></thead>\n"
                 "    <tbody>\n" body-rows "    </tbody>\n"
                 "    <tfoot><tr class='cci-total'><td>" (gnc:html-string-sanitize (G_ "Total (Horizon)")) "</td>"
                 foot-cards
                 "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'totalInstallmentsHorizon))) "</td>"
                 "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'totalOtherHorizon))) "</td>"
                 "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref kpis 'totalCommitted))) "</td>"
                 "</tr></tfoot>\n"
                 "  </table></div>\n"
                 "</div>\n"))))
         (plans-html
          (if (not show-plans?)
              ""
              (let ((plan-rows
                     (if (null? plans)
                         (string-append "<tr><td colspan='8'>"
                                        (gnc:html-string-sanitize (G_ "No active installment plans found in this horizon."))
                                        "</td></tr>\n")
                         (string-concatenate
                          (map (lambda (pl)
                                 (let* ((cur (assoc-ref pl 'currentIdx))
                                        (tot (assoc-ref pl 'totalCount))
                                        (pct (min 100.0 (* 100.0 (/ cur (max 1 tot)))))
                                        (st (assoc-ref pl 'status))
                                        (badge-cls (cond ((string=? st "Projected") "cci-badge-proj")
                                                         ((string=? st "Mixed") "cci-badge-mix")
                                                         (else "cci-badge-book"))))
                                   (string-append
                                    "<tr>"
                                    "<td class='cci-bold'>" (gnc:html-string-sanitize (assoc-ref pl 'purchase)) "</td>"
                                    "<td>" (gnc:html-string-sanitize (assoc-ref pl 'cardName)) "</td>"
                                    "<td>" (gnc:html-string-sanitize (assoc-ref pl 'category)) "</td>"
                                    "<td><span class='cci-prog-txt'>" (number->string cur) "/" (number->string tot) "</span>"
                                    "<span class='cci-pbar'><span class='cci-pfill' style='width:" (format #f "~,0f" pct) "%;'></span></span></td>"
                                    "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref pl 'installmentAmount))) "</td>"
                                    "<td class='cci-num'>" (number->string (assoc-ref pl 'remainingCount)) "</td>"
                                    "<td class='cci-num cci-bold'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref pl 'remainingTotal))) "</td>"
                                    "<td>" (gnc:html-string-sanitize (assoc-ref pl 'endMonth))
                                    " <span class='cci-badge " badge-cls "'>" (gnc:html-string-sanitize st) "</span></td>"
                                    "</tr>\n")))
                               plans)))))
                (string-append
                 "<div class='cci-card'>\n"
                 "  <div class='cci-title'>" (gnc:html-string-sanitize (G_ "Active Installment Plans")) "</div>\n"
                 "  <div style='overflow-x:auto;'><table class='cci-tbl' id='" wid "-plans'>\n"
                 "    <thead><tr>"
                 "<th>" (gnc:html-string-sanitize (G_ "Purchase")) "</th>"
                 "<th>" (gnc:html-string-sanitize (G_ "Credit Card")) "</th>"
                 "<th>" (gnc:html-string-sanitize (G_ "Category")) "</th>"
                 "<th>" (gnc:html-string-sanitize (G_ "Progress")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Installment")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Remaining #")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Remaining Total")) "</th>"
                 "<th>" (gnc:html-string-sanitize (G_ "Ends / Status")) "</th>"
                 "</tr></thead>\n"
                 "    <tbody>\n" plan-rows "    </tbody>\n"
                 "  </table></div>\n"
                 "</div>\n"))))
         (cats-html
          (if (or (not show-cats?) (null? cats))
              ""
              (let ((cat-rows
                     (string-concatenate
                      (map (lambda (ct)
                             (string-append
                              "<tr>"
                              "<td>" (gnc:html-string-sanitize (assoc-ref ct 'name)) "</td>"
                              "<td class='cci-num cci-bold'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref ct 'total))) "</td>"
                              "<td class='cci-num'>" (gnc:html-string-sanitize (fmt-amt (assoc-ref ct 'monthlyAvg))) "</td>"
                              "<td class='cci-num'>" (format #f "~,1f%" (assoc-ref ct 'sharePct)) "</td>"
                              "</tr>\n"))
                           cats))))
                (string-append
                 "<div class='cci-card'>\n"
                 "  <div class='cci-title'>" (gnc:html-string-sanitize (G_ "Commitment by Expense Category")) "</div>\n"
                 "  <div style='overflow-x:auto;'><table class='cci-tbl' id='" wid "-cats'>\n"
                 "    <thead><tr>"
                 "<th>" (gnc:html-string-sanitize (G_ "Category")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Total (Horizon)")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Monthly Average")) "</th>"
                 "<th class='cci-num'>" (gnc:html-string-sanitize (G_ "Share (%)")) "</th>"
                 "</tr></thead>\n"
                 "    <tbody>\n" cat-rows "    </tbody>\n"
                 "  </table></div>\n"
                 "</div>\n"))))
         (js-script
          (string-append
           "(function() {\n"
           "var ccInstallmentsData = " data-json ";\n"
           "// END_CC_INSTALLMENTS_DATA\n"
           "var C = " chart-json ";\n"
           "var chartInst = null;\n"
           "function buildDatasets(mode) {\n"
           "  if (mode === 'cat') {\n"
           "    return C.categories.map(function(c) {\n"
           "      return { label: c.name, backgroundColor: c.color, data: c.data };\n"
           "    });\n"
           "  }\n"
           "  if (mode === 'src') {\n"
           "    return [\n"
           "      { label: C.labels.booked, backgroundColor: '#2563eb', data: C.bookedSeries },\n"
           "      { label: C.labels.projected, backgroundColor: '#f59e0b', data: C.projectedSeries }\n"
           "    ];\n"
           "  }\n"
           "  return C.cards.map(function(c) {\n"
           "    return { label: c.name, backgroundColor: c.color, data: c.data };\n"
           "  });\n"
           "}\n"
           "function renderChart(mode) {\n"
           "  var canvas = document.getElementById('" wid "-canvas');\n"
           "  if (!canvas || typeof Chart === 'undefined') return;\n"
           "  var ds = buildDatasets(mode);\n"
           "  if (chartInst) { chartInst.destroy(); chartInst = null; }\n"
           "  chartInst = new Chart(canvas.getContext('2d'), {\n"
           "    type: 'bar',\n"
           "    data: { labels: C.months, datasets: ds },\n"
           "    options: {\n"
           "      responsive: true, maintainAspectRatio: false,\n"
           "      scales: {\n"
           "        xAxes: [{ stacked: true }],\n"
           "        yAxes: [{ stacked: true, ticks: { beginAtZero: true } }]\n"
           "      },\n"
           "      tooltips: {\n"
           "        mode: 'index', intersect: false,\n"
           "        callbacks: {\n"
           "          label: function(item, data) {\n"
           "            var lbl = data.datasets[item.datasetIndex].label || '';\n"
           "            return lbl + ': ' + C.currencySymbol + ' ' + Number(item.yLabel || 0).toFixed(2);\n"
           "          }\n"
           "        }\n"
           "      }\n"
           "    }\n"
           "  });\n"
           "}\n"
           "var btns = document.querySelectorAll('#" wid "-wrap [data-cci-mode]');\n"
           "for (var i = 0; i < btns.length; i++) {\n"
           "  btns[i].onclick = function() {\n"
           "    for (var j = 0; j < btns.length; j++) btns[j].classList.remove('active');\n"
           "    this.classList.add('active');\n"
           "    renderChart(this.getAttribute('data-cci-mode'));\n"
           "  };\n"
           "}\n"
           "renderChart('card');\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".cci-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 18px 0; width:" width-px "; }\n"
      ".cci-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".cci-kpi { flex:1 1 190px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".cci-kpi-lbl { font-size:0.78em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".cci-kpi-val { font-size:1.18em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".cci-kpi-sub { font-size:0.80em; color:#475569; }\n"
      ".cci-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".cci-card-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:10px; }\n"
      ".cci-title { font-weight:600; font-size:1.03em; color:#0f172a; margin-bottom:8px; }\n"
      ".cci-mode-bar { display:inline-flex; gap:6px; }\n"
      ".cci-btn { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.82em; font-weight:600; cursor:pointer; }\n"
      ".cci-btn.active { background:#1e293b; color:#ffffff; border-color:#1e293b; }\n"
      ".cci-tbl { width:100%; border-collapse:collapse; font-size:0.88em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".cci-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; white-space:nowrap; }\n"
      ".cci-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".cci-tbl th.cci-num, .cci-tbl td.cci-num { text-align:right; white-space:nowrap; }\n"
      ".cci-total td { font-weight:700; background:#f8fafc; border-top:1px solid #cbd5e1; }\n"
      ".cci-bold { font-weight:600; }\n"
      ".cci-prog-txt { display:inline-block; min-width:38px; font-size:0.86em; color:#334155; }\n"
      ".cci-pbar { display:inline-block; width:56px; height:7px; background:#e2e8f0; border-radius:4px; overflow:hidden; vertical-align:middle; }\n"
      ".cci-pfill { display:block; height:100%; background:#2563eb; }\n"
      ".cci-badge { display:inline-block; margin-left:4px; padding:1px 6px; border-radius:3px; font-size:0.78em; font-weight:600; }\n"
      ".cci-badge-book { background:#dcfce7; color:#166534; }\n"
      ".cci-badge-proj { background:#fef3c7; color:#92400e; }\n"
      ".cci-badge-mix { background:#dbeafe; color:#1d4ed8; }\n"
      "</style>\n"
      "<div class='cci-wrap' id='" wid "-wrap'>\n"
      kpi-html chart-html matrix-html plans-html cats-html
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (cci-renderer report-obj export-type)
  (let* ((options (gnc:report-options report-obj))
         (get-option (lambda (section name)
                       (gnc-optiondb-lookup-value (gnc:optiondb options) section name)))
         (ref-date (gnc:date-option-absolute-time
                    (get-option gnc:pagename-general optname-ref-date)))
         (report-currency (get-option gnc:pagename-general optname-report-currency))
         (price-source (get-option gnc:pagename-general optname-price-source))
         (report-title (get-option gnc:pagename-general gnc:optname-reportname))
         (horizon (inexact->exact (round (get-option gnc:pagename-general optname-horizon))))
         (include-other? (get-option gnc:pagename-general optname-include-other))
         (infer-missing? (get-option gnc:pagename-general optname-infer-missing))
         (card-accounts (get-option gnc:pagename-accounts optname-accounts))
         (show-chart? (get-option gnc:pagename-display optname-show-chart))
         (show-matrix? (get-option gnc:pagename-display optname-show-matrix))
         (show-plans? (get-option gnc:pagename-display optname-show-plans))
         (show-cats? (get-option gnc:pagename-display optname-show-categories))
         (width (get-option gnc:pagename-display optname-plot-width))
         (height (get-option gnc:pagename-display optname-plot-height))
         (width-css (case (car width)
                      ((percent) (format #f "~a%" (cdr width)))
                      ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
                      (else "100%")))
         (chart-px (if (pair? height)
                       (inexact->exact (round (cdr height)))
                       360))
         (document (gnc:make-html-document)))

    (gnc:html-document-set-title! document report-title)

    (if (null? card-accounts)
        (gnc:html-document-add-object!
         document
         (gnc:html-make-no-account-warning
          report-title (gnc:report-id report-obj)))
        (let* ((commodities (gnc:accounts-get-commodities card-accounts report-currency))
               (exchange-fn (gnc:case-exchange-time-fn
                             price-source report-currency
                             commodities ref-date 5 15))
               (proj (gnc:project-credit-card-installments
                      card-accounts ref-date horizon report-currency
                      exchange-fn include-other? infer-missing?)))
          (if (eq? export-type 'csv)
              (let* ((cards (vector->list (assoc-ref proj 'cards)))
                     (mrows (vector->list (assoc-ref proj 'monthlyTotals)))
                     (plans (vector->list (assoc-ref proj 'activePlans)))
                     (cats (vector->list (assoc-ref proj 'categories)))
                     (matrix-csv
                      (cons (append (list (G_ "Month"))
                                    (map (cut assoc-ref <> 'name) cards)
                                    (list (G_ "Installments") (G_ "Other") (G_ "Total")))
                            (map (lambda (mr)
                                   (append (list (assoc-ref mr 'month))
                                           (map (cut assoc-ref <> 'amount) (vector->list (assoc-ref mr 'byCard)))
                                           (list (assoc-ref mr 'installments)
                                                 (assoc-ref mr 'other)
                                                 (assoc-ref mr 'total))))
                                 mrows)))
                     (plans-csv
                      (if (null? plans)
                          '()
                          (append
                           (list '()
                                 (list (G_ "Purchase") (G_ "Credit Card") (G_ "Category")
                                       (G_ "Current Installment") (G_ "Total Installments")
                                       (G_ "Installment Amount") (G_ "Remaining Count")
                                       (G_ "Remaining Total") (G_ "End Month") (G_ "Status")))
                           (map (lambda (pl)
                                  (list (assoc-ref pl 'purchase)
                                        (assoc-ref pl 'cardName)
                                        (assoc-ref pl 'category)
                                        (assoc-ref pl 'currentIdx)
                                        (assoc-ref pl 'totalCount)
                                        (assoc-ref pl 'installmentAmount)
                                        (assoc-ref pl 'remainingCount)
                                        (assoc-ref pl 'remainingTotal)
                                        (assoc-ref pl 'endMonth)
                                        (assoc-ref pl 'status)))
                                plans))))
                     (cats-csv
                      (if (null? cats)
                          '()
                          (append
                           (list '()
                                 (list (G_ "Category") (G_ "Total (Horizon)")
                                       (G_ "Monthly Average") (G_ "Share (%)")))
                           (map (lambda (ct)
                                  (list (assoc-ref ct 'name)
                                        (assoc-ref ct 'total)
                                        (assoc-ref ct 'monthlyAvg)
                                        (assoc-ref ct 'sharePct)))
                                cats)))))
                (gnc:html-document-set-export-string
                 document
                 (gnc:lists->csv (append matrix-csv plans-csv cats-csv))))
              (gnc:html-document-add-object!
               document
               (make-cc-installments-widget
                (symbol->string (gensym "cci"))
                proj report-currency width-css chart-px
                show-chart? show-matrix? show-plans? show-cats?)))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid credit-card-installments-uuid
 'menu-path (list gnc:menuname-asset-liability)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (cci-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (cci-renderer report-obj #f)))
