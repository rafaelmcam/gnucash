;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-credit-card-installments.scm : Unit & E2E tests for
;; Credit Card Installments & Future Bills report.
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
(use-modules (gnucash reports standard credit-card-installments))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-26))
(use-modules (srfi srfi-64))
(use-modules (ice-9 format))
(use-modules (sxml xpath))
(use-modules (tests test-engine-extras))
(use-modules (tests srfi64-extras))
(use-modules (tests test-report-extras))

(setlocale LC_ALL "C")

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-credit-card-installments")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (parse-installment-unit-test)
  (projection-and-report-e2e-test)
  (billing-cycle-summary-and-quickpay-test)
  (test-end "test-credit-card-installments"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (near? a b tol)
  (< (abs (- a b)) tol))

(define (sxml->text node)
  (cond
   ((string? node) node)
   ((and (pair? node) (eq? (car node) '@)) "")
   ((pair? node) (string-concatenate (map sxml->text (cdr node))))
   (else "")))

(define (extract-cci-data-json html-str)
  (let* ((marker "var ccInstallmentsData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_CC_INSTALLMENTS_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (parse-installment-unit-test)
  (test-group "parse-installment-description-unit"
    (test-equal "Notebook (01/10)"
      '("Notebook" 1 10)
      (gnc:parse-installment-description "Notebook (01/10)"))
    (test-equal "Passagem (3/12)"
      '("Passagem" 3 12)
      (gnc:parse-installment-description "Passagem (3/12)"))
    (test-equal "Geladeira Parcela 02/06"
      '("Geladeira" 2 6)
      (gnc:parse-installment-description "Geladeira Parcela 02/06"))
    (test-equal "Curso 4 de 12"
      '("Curso" 4 12)
      (gnc:parse-installment-description "Curso 4 de 12"))
    (test-equal "Loja XYZ [05/08]"
      '("Loja XYZ" 5 8)
      (gnc:parse-installment-description "Loja XYZ [05/08]"))
    (test-equal "Trailing slash 02/10"
      '("Fone BT" 2 10)
      (gnc:parse-installment-description "Fone BT 02/10"))
    (test-assert "Full date 15/03/2026 is not treated as installment"
      (not (gnc:parse-installment-description "Supermercado 15/03/2026")))
    (test-assert "Date with 2-digit year 15/03/26 is not treated as installment"
      (not (gnc:parse-installment-description "Supermercado 15/03/26")))
    (test-assert "Single non-installment description returns #f"
      (not (gnc:parse-installment-description "Cafe")))
    (test-assert "Invalid cur > total (12/10) returns #f"
      (not (gnc:parse-installment-description "Item (12/10)")))))

(define (add-card-charge! env d m y src-acct dst-acct amt desc)
  ;; env-transfer debits src-acct (-amt) and credits dst-acct (+amt).
  ;; For a credit card purchase: src-acct = card (-amt), dst-acct = expense (+amt).
  ;; For a bill payment: src-acct = bank (-amt), dst-acct = card (+amt).
  (env-transfer env d m y src-acct dst-acct amt #:description desc))

(define (projection-and-report-e2e-test)
  (test-group-with-cleanup "credit-card-installments-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET)
                                  (cons 'commodity (gnc-default-report-currency)))
                            (list "Banco" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Nubank" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Itau" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Eletronicos" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Viagens" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Alimentacao" (list (cons 'type ACCT-TYPE-EXPENSE))))))
           (banco (cdr (assoc "Banco" accounts)))
           (nubank (cdr (assoc "Nubank" accounts)))
           (itau (cdr (assoc "Itau" accounts)))
           (eletronicos (cdr (assoc "Eletronicos" accounts)))
           (viagens (cdr (assoc "Viagens" accounts)))
           (alimentacao (cdr (assoc "Alimentacao" accounts))))

      ;; Reference month: 2026-06 (horizon 6m = Jun..Nov 2026)
      ;; 1. Nubank: Notebook (01/04)..(04/04) = 250.00/mo in Jun, Jul, Aug, Sep 2026 (Booked)
      (for-each
       (lambda (i m)
         (add-card-charge! env 10 m 2026 nubank eletronicos 250
                           (format #f "Notebook (~2,'0d/04)" i)))
       '(1 2 3 4)
       '(6 7 8 9))

      ;; 2. Nubank: non-installment single charge in Jun 2026 = 120.00
      (add-card-charge! env 12 6 2026 nubank alimentacao 120 "Supermercado")

      ;; 3. Bill payment in Jun 2026 from Banco -> Nubank = 500.00 (MUST BE IGNORED!)
      (add-card-charge! env 20 6 2026 banco nubank 500 "Pagamento Fatura Nubank")

      ;; 4. Itau: TV booked only up to Apr 2026: (01/05) in Mar 2026, (02/05) in Apr 2026 = 300.00/mo
      ;;    Remaining (03/05) May [before ref], (04/05) Jun [in horizon], (05/05) Jul [in horizon]
      ;;    should be projected when infer-missing? = #t!
      (add-card-charge! env 15 3 2026 itau eletronicos 300 "TV Sala (01/05)")
      (add-card-charge! env 15 4 2026 itau eletronicos 300 "TV Sala (02/05)")

      ;; 5. Itau: Viagem booked (01/02) Jun and (02/02) Jul = 400.00/mo
      (add-card-charge! env 5 6 2026 itau viagens 400 "Hotel (01/02)")
      (add-card-charge! env 5 7 2026 itau viagens 400 "Hotel (02/02)")

      ;; Check report with infer-missing? = #t and include-other? = #t
      (let ((options (gnc:make-report-options credit-card-installments-uuid)))
        (set-option! options "General" "Start Month Date"
                     (cons 'absolute (gnc-dmy2time64 15 6 2026)))
        (set-option! options "General" "Projection Horizon (Months)" 6.0)
        (set-option! options "General" "Include Non-Installment Future Charges" #t)
        (set-option! options "General" "Project Missing Remaining Installments (k/N)" #t)

        (let* ((html (gnc:options->render credit-card-installments-uuid options
                                          "test-cci" "cci-main"))
               (sxml (gnc:options->sxml credit-card-installments-uuid options
                                        "test-cci" "cci-main"
                                        #:strip-tag "script"))
               (data (extract-cci-data-json html))
               (kpis (and data (assoc-ref data "kpis")))
               (mrows (and data (vector->list (assoc-ref data "monthlyTotals"))))
               (plans (and data (vector->list (assoc-ref data "activePlans"))))
               (cats (and data (vector->list (assoc-ref data "categories"))))
               (template (gnc:find-report-template credit-card-installments-uuid))
               (rid (gnc:make-report credit-card-installments-uuid options))
               (robj (gnc-report-find rid))
               (csv-doc ((gnc:report-template-export-thunk template) robj 'csv))
               (csv (gnc:html-document-export-string csv-doc)))
          ;; Jun 2026: Notebook 250 + Supermercado 120 + TV(proj 04/05) 300 + Hotel 400 = 1070
          ;; Jul 2026: Notebook 250 + TV(proj 05/05) 300 + Hotel 400 = 950
          ;; Aug 2026: Notebook 250
          ;; Sep 2026: Notebook 250
          ;; Oct 2026: 0
          ;; Nov 2026: 0
          ;; Total committed = 1070 + 950 + 250 + 250 = 2520
          ;; Booked installments = 1000 (Notebook) + 800 (Hotel) = 1800
          ;; Projected installments = 600 (TV)
          ;; Other = 120
          (test-assert "CCI XHTML and JSON payload render cleanly"
            (and sxml data kpis))
          (test-assert "Bill payment is excluded and Jun total equals 1070.00"
            (and mrows
                 (equal? (assoc-ref (list-ref mrows 0) "month") "2026-06")
                 (near? (assoc-ref (list-ref mrows 0) "total") 1070.0 1e-4)
                 (near? (assoc-ref (list-ref mrows 1) "total") 950.0 1e-4)
                 (near? (assoc-ref (list-ref mrows 2) "total") 250.0 1e-4)
                 (near? (assoc-ref (list-ref mrows 4) "total") 0.0 1e-4)))
          (test-assert "KPI totals, peak month, active plans, and installment-free month match"
            (and (near? (assoc-ref kpis "totalCommitted") 2520.0 1e-4)
                 (near? (assoc-ref kpis "totalInstallmentsHorizon") 2400.0 1e-4)
                 (near? (assoc-ref kpis "totalOtherHorizon") 120.0 1e-4)
                 (equal? (assoc-ref kpis "peakMonth") "2026-06")
                 (near? (assoc-ref kpis "peakAmount") 1070.0 1e-4)
                 (= 3 (assoc-ref kpis "activePlanCount"))
                 (equal? (assoc-ref kpis "installmentFreeMonth") "2026-10")))
          (test-assert "Projected TV plan reports status Projected and 2 remaining installments in horizon"
            (let ((tv-plan (find (lambda (p) (equal? (assoc-ref p "purchase") "TV Sala")) plans)))
              (and tv-plan
                   (equal? (assoc-ref tv-plan "status") "Projected")
                   (= 2 (assoc-ref tv-plan "remainingCount"))
                   (near? (assoc-ref tv-plan "remainingTotal") 600.0 1e-4)
                   (equal? (assoc-ref tv-plan "endMonth") "2026-07"))))
          (test-assert "Categories sorted descending: Eletronicos (1600), Viagens (800), Alimentacao (120)"
            (and (= 3 (length cats))
                 (equal? (assoc-ref (list-ref cats 0) "name") "Eletronicos")
                 (near? (assoc-ref (list-ref cats 0) "total") 1600.0 1e-4)
                 (equal? (assoc-ref (list-ref cats 1) "name") "Viagens")
                 (near? (assoc-ref (list-ref cats 1) "total") 800.0 1e-4)))
          (test-assert "CSV export includes monthly matrix, active plans, and categories"
            (and (string? csv)
                 (string-contains csv "2026-06")
                 (string-contains csv "Notebook")
                 (string-contains csv "TV Sala")
                 (string-contains csv "Eletronicos"))))

        ;; Turn off infer-missing? and include-other? -> only Booked installments (1800) remain
        (set-option! options "General" "Include Non-Installment Future Charges" #f)
        (set-option! options "General" "Project Missing Remaining Installments (k/N)" #f)
        (let* ((html2 (gnc:options->render credit-card-installments-uuid options
                                           "test-cci" "cci-booked-only"))
               (data2 (extract-cci-data-json html2))
               (kpis2 (and data2 (assoc-ref data2 "kpis"))))
          (test-assert "Disabling projected and other charges keeps exact 1800.00 booked installments"
            (and kpis2
                 (near? (assoc-ref kpis2 "totalCommitted") 1800.0 1e-4)
                 (near? (assoc-ref kpis2 "totalInstallmentsHorizon") 1800.0 1e-4)
                 (near? (assoc-ref kpis2 "totalOtherHorizon") 0.0 1e-4)
                 (= 2 (assoc-ref kpis2 "activePlanCount")))))))
    (teardown)))

(define (billing-cycle-summary-and-quickpay-test)
  (test-group-with-cleanup "credit-card-billing-cycle-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Checking" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Card A" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Card B" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Card Unconf" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Electronics" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Groceries" (list (cons 'type ACCT-TYPE-EXPENSE))))))
           (checking (cdr (assoc "Checking" accounts)))
           (card-a (cdr (assoc "Card A" accounts)))
           (card-b (cdr (assoc "Card B" accounts)))
           (card-unconf (cdr (assoc "Card Unconf" accounts)))
           (electronics (cdr (assoc "Electronics" accounts)))
           (groceries (cdr (assoc "Groceries" accounts))))

      ;; Verify Account KVP Guile SWIG bindings
      (xaccAccountSetCreditClosingDay card-a 10)
      (xaccAccountSetCreditDueDay card-a 17)
      (xaccAccountSetCreditClosingDay card-b 25)
      (xaccAccountSetCreditDueDay card-b 5)

      (test-assert "Guile SWIG bindings persist closing/due day on credit card accounts"
        (and (= 10 (xaccAccountGetCreditClosingDay card-a))
             (= 17 (xaccAccountGetCreditDueDay card-a))
             (= 25 (xaccAccountGetCreditClosingDay card-b))
             (= 5 (xaccAccountGetCreditDueDay card-b))
             (= 0 (xaccAccountGetCreditClosingDay card-unconf))))

      ;; Reference date: 2026-12-13
      ;; Card A (C=10, D=17):
      ;;   Closed: [2026-11-10 .. 2026-12-09], Due: 2026-12-17
      ;;   Open:   [2026-12-10 .. 2027-01-09], Due: 2027-01-17
      ;;   Future: >= 2027-01-10
      (add-card-charge! env 15 11 2026 card-a groceries 400 "Groceries Nov")
      (add-card-charge! env 8 12 2026 card-a electronics 250 "Phone (01/03)")
      (add-card-charge! env 11 12 2026 card-a groceries 120 "Market Dec")
      ;; Partial payment 150.00 -> closed remaining = 650 - 150 = 500
      (add-card-charge! env 12 12 2026 checking card-a 150 "Partial payment")
      ;; Booked future (02/03) on 2027-01-08 falls inside Open [2026-12-10..2027-01-09],
      ;; wait: let's put (02/03) on 2027-01-10 so it is in Future (>= nextCutoff)
      ;; and omit (03/03) so infer-missing? projects 250 in Future (2027-02-10)!
      (add-card-charge! env 10 1 2027 card-a electronics 250 "Phone (02/03)")

      ;; Card B (C=25, D=5): as of 2026-12-13 (< 25th):
      ;;   Closed: [2026-10-25 .. 2026-11-24], Due: 2026-12-05 (Overdue as of 2026-12-13!)
      ;;   Open:   [2026-11-25 .. 2026-12-24], Due: 2027-01-05
      (add-card-charge! env 5 11 2026 card-b groceries 100 "Card B Nov")

      ;; Card Unconf (closing=0): posted on 2026-12-01 = 80
      (add-card-charge! env 1 12 2026 card-unconf groceries 80 "Unconf charge")

      (let* ((ref-t64 (gnc-dmy2time64 13 12 2026))
             (curr (or (xaccAccountGetCommodity card-a) (gnc-default-report-currency)))
             (exch-fn (lambda (mon target-curr date) mon))
             (cycles (gnc:compute-credit-card-cycles
                      (list card-a card-b card-unconf) ref-t64 curr exch-fn #t))
             (c-list (vector->list (assoc-ref cycles 'cards)))
             (ca (find (lambda (c) (equal? (assoc-ref c 'name) "Card A")) c-list))
             (cb (find (lambda (c) (equal? (assoc-ref c 'name) "Card B")) c-list))
             (cu (find (lambda (c) (equal? (assoc-ref c 'name) "Card Unconf")) c-list))
             (tots (assoc-ref cycles 'totals)))

        (test-assert "Card A closed/open/future breakdown and native amount match"
          (and ca
               (assoc-ref ca 'cycleConfigured)
               (equal? (assoc-ref ca 'closedDueDate) "2026-12-17")
               (equal? (assoc-ref ca 'status) "Due Soon")
               (= 4 (assoc-ref ca 'daysUntilDue))
               (near? (assoc-ref ca 'closedCycleCharges) 650.0 1e-4)
               (near? (assoc-ref ca 'paymentsForClosed) 150.0 1e-4)
               (near? (assoc-ref ca 'closedRemaining) 500.0 1e-4)
               (= 50000 (assoc-ref ca 'closedRemainingNativeNum))
               (= 100 (assoc-ref ca 'closedRemainingNativeDenom))
               (near? (assoc-ref ca 'openBalance) 120.0 1e-4)
               (near? (assoc-ref ca 'futureBooked) 250.0 1e-4)
               (near? (assoc-ref ca 'futureProjected) 250.0 1e-4)
               (near? (assoc-ref ca 'futureTotal) 500.0 1e-4)))

        (test-assert "Card B detects cross-month due date and Overdue status; Unconf uses open balance"
          (and cb cu
               (equal? (assoc-ref cb 'closedDueDate) "2026-12-05")
               (equal? (assoc-ref cb 'status) "Overdue")
               (= -8 (assoc-ref cb 'daysUntilDue))
               (near? (assoc-ref cb 'closedRemaining) 100.0 1e-4)
               (not (assoc-ref cu 'cycleConfigured))
               (equal? (assoc-ref cu 'status) "Unconfigured")
               (near? (assoc-ref cu 'closedRemaining) 0.0 1e-4)
               (near? (assoc-ref cu 'openBalance) 80.0 1e-4)))

        (test-assert "Cycle aggregate totals sum closed, open, and future across all cards"
          (and (near? (assoc-ref tots 'totalClosedRemaining) 600.0 1e-4)
               (= 2 (assoc-ref tots 'unpaidCardCount))
               (near? (assoc-ref tots 'totalOpenBalance) 200.0 1e-4)
               (near? (assoc-ref tots 'totalFutureAll) 500.0 1e-4)
               (near? (assoc-ref tots 'totalExposure) 1300.0 1e-4)))

        ;; E2E report rendering includes Billing Cycle Summary & Quick-Pay links + CSV
        (let ((options (gnc:make-report-options credit-card-installments-uuid)))
          (set-option! options "General" "Start Month Date"
                       (cons 'absolute ref-t64))
          (set-option! options "Accounts" "Credit Card Accounts"
                       (list card-a card-b card-unconf))
          (let* ((html (gnc:options->render credit-card-installments-uuid options
                                            "test-cci" "cci-cycle"))
                 (template (gnc:find-report-template credit-card-installments-uuid))
                 (rid (gnc:make-report credit-card-installments-uuid options))
                 (robj (gnc-report-find rid))
                 (csv (gnc:html-document-export-string
                       ((gnc:report-template-export-thunk template) robj 'csv))))
            (test-assert "Rendered HTML contains Billing Cycle Summary, gnc-cc-pay URL with exact amount, and gnc-cc-cycle URL"
              (and (string-contains html "Billing Cycle Summary")
                   (string-contains html "gnc-cc-pay:acct-guid=")
                   (string-contains html "amount=50000/100")
                   (string-contains html "gnc-cc-cycle:acct-guid=")
                   (string-contains html "Pay Closed Bill")))
            (test-assert "CSV export includes Billing Cycle Summary rows"
              (and (string? csv)
                   (string-contains csv "Closed Bill to Pay")
                   (string-contains csv "Card A")
                   (string-contains csv "Card B"))))

          ;; After paying remaining 500.00 on Card A, Card A becomes Paid
          (add-card-charge! env 13 12 2026 checking card-a 500 "Pay remaining Card A")
          (let ((html-paid (gnc:options->render credit-card-installments-uuid options
                                                "test-cci" "cci-cycle-paid")))
            (test-assert "Paying closed bill updates Card A status to Paid"
              (string-contains html-paid "Paid"))))))
    (teardown)))
