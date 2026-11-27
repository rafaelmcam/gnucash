;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-asset-allocation.scm: Tests for Asset Allocation report.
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
(use-modules (gnucash reports standard asset-allocation))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-64))
(use-modules (ice-9 format))
(use-modules (sxml xpath))
(use-modules (tests test-engine-extras))
(use-modules (tests srfi64-extras))
(use-modules (tests test-report-extras))

(setlocale LC_ALL "C")

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-asset-allocation")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (null-and-validation-test)
  (recursive-parent-and-children-test)
  (parent-zero-children-targeted-test)
  (parent-targeted-children-zero-satisfied-test)
  (over-time-chart-colors-and-dashed-target-test)
  (chart-filtering-test)
  (macro-classes-test)
  (recursive-pie-drilldown-test)
  (csv-export-test)
  (test-end "test-asset-allocation"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (alloc-pair acct pct)
  (format #f "~a=~,2f" (gncAccountGetGUID acct) pct))

(define (alloc-spec . pairs)
  (string-join pairs ";"))

(define (extract-chartjs-json-list html-str)
  (let ((marker "var chartjsoptions = "))
    (let loop ((start 0) (acc '()))
      (let ((idx (string-contains html-str marker start)))
        (if (not idx)
            (reverse acc)
            (let* ((json-start (+ idx (string-length marker)))
                   (json-end (string-contains html-str "\n// The following" json-start)))
              (if (not json-end)
                  (reverse acc)
                  (let* ((raw-json (substring html-str json-start json-end))
                         (trimmed-json (string-trim-right
                                        raw-json
                                        (lambda (c)
                                          (or (char-whitespace? c) (char=? c #\;)))))
                         (parsed (json-string->scm trimmed-json)))
                    (loop json-end (cons parsed acc))))))))))

(define (extract-pie-data-json html-str)
  (let* ((marker "var assetAllocPieData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_ASSET_ALLOC_PIE_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (find-pie-child node name)
  (and node
       (find (lambda (c) (equal? (assoc-ref c "name") name))
             (vector->list (assoc-ref node "children")))))

(define (find-table-row sxml row-name)
  (find
   (lambda (row)
     (and (pair? row)
          (eq? (car row) 'tr)
          (let ((cells ((sxpath '(td)) row)))
            (and (pair? cells)
                 (string-contains (sxml->text (car cells)) row-name)))))
   ((sxpath '(// table tbody tr)) sxml)))

(define (sxml->text node)
  (cond
   ((string? node) node)
   ((and (pair? node) (eq? (car node) '@)) "")
   ((pair? node) (string-concatenate (map sxml->text (cdr node))))
   (else "")))

(define (null-and-validation-test)
  (test-group-with-cleanup "null-and-validation"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (bank (cdr (assoc "Bank" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 10 01 2025 equity bank 1000)

      ;; Default empty allocations -> warning without crashing
      (let* ((options (gnc:make-report-options asset-allocation-uuid))
             (sxml (gnc:options->sxml asset-allocation-uuid options
                                      "test-asset-allocation" "empty-alloc"
                                      #:strip-tag "script")))
        (test-assert "empty allocation shows warning"
          (string-contains (sxml->text sxml) "No target allocations configured")))

      ;; Sum != 100% -> validation error message
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair bank 80.0)))
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "bad-sum"
                                       #:strip-tag "script")))
          (test-assert "non-100 sum shows validation error"
            (and (string-contains (sxml->text sxml) "must sum to 100%")
                 (string-contains (sxml->text sxml) "80.00%"))))))
    (teardown)))

;; User Example 1: Parent P (5%), Child 1 (10%), Child 2 (2%) -> Parent effective target = 17%
(define (recursive-parent-and-children-test)
  (test-group-with-cleanup "recursive-parent-and-children"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Assets"
                                  (list "ParentP"
                                        (list "Child1")
                                        (list "Child2"))
                                  (list "Bonds"))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (parent-p (cdr (assoc "ParentP" accounts)))
           (child1 (cdr (assoc "Child1" accounts)))
           (child2 (cdr (assoc "Child2" accounts)))
           (bonds (cdr (assoc "Bonds" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 05 01 2025 equity parent-p 100)
      (env-transfer env 05 01 2025 equity child1 100)
      (env-transfer env 05 01 2025 equity child2 20)
      (env-transfer env 05 01 2025 equity bonds 780)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair parent-p 5.0)
                                 (alloc-pair child1 10.0)
                                 (alloc-pair child2 2.0)
                                 (alloc-pair bonds 83.0)))
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex1"
                                        #:strip-tag "script"))
               (parent-row (find-table-row sxml "ParentP"))
               (parent-cells (map sxml->text ((sxpath '(td)) parent-row)))
               (child1-row (find-table-row sxml "Child1"))
               (child1-cells (map sxml->text ((sxpath '(td)) child1-row))))
          (test-equal "ParentP direct target is 5.00%" "5.00%" (list-ref parent-cells 1))
          (test-equal "ParentP effective target is 17.00%" "17.00%" (list-ref parent-cells 2))
          (test-assert "ParentP target value is 170.00"
            (string-contains (list-ref parent-cells 3) "170.00"))
          (test-assert "ParentP actual value is 220.00"
            (string-contains (list-ref parent-cells 4) "220.00"))
          (test-equal "ParentP actual % is 22.00%" "22.00%" (list-ref parent-cells 5))
          (test-equal "ParentP diff % pts is +5.00%" "+5.00%" (list-ref parent-cells 7))
          (test-equal "Child1 effective target is 10.00%" "10.00%" (list-ref child1-cells 2))
          (test-equal "Child1 actual % is 10.00%" "10.00%" (list-ref child1-cells 5)))))
    (teardown)))

;; User Example 2: Parent Stocks (0%), Stock1 (5%), Stock2 (2%) -> Stocks effective target = 7%,
;; untargeted Stock3 & Checking are excluded from allocated universe.
(define (parent-zero-children-targeted-test)
  (test-group-with-cleanup "parent-zero-children-targeted"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Assets"
                                  (list "Stocks"
                                        (list "Stock1")
                                        (list "Stock2")
                                        (list "UntargetedStock"))
                                  (list "Bonds")
                                  (list "Checking"))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (stocks (cdr (assoc "Stocks" accounts)))
           (stock1 (cdr (assoc "Stock1" accounts)))
           (stock2 (cdr (assoc "Stock2" accounts)))
           (untargeted-stock (cdr (assoc "UntargetedStock" accounts)))
           (bonds (cdr (assoc "Bonds" accounts)))
           (checking (cdr (assoc "Checking" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 05 01 2025 equity stock1 50)
      (env-transfer env 05 01 2025 equity stock2 20)
      (env-transfer env 05 01 2025 equity untargeted-stock 500)
      (env-transfer env 05 01 2025 equity bonds 930)
      (env-transfer env 05 01 2025 equity checking 500)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair stock1 5.0)
                                 (alloc-pair stock2 2.0)
                                 (alloc-pair bonds 93.0)))
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex2"
                                        #:strip-tag "script"))
               (stocks-row (find-table-row sxml "Stocks"))
               (stocks-cells (map sxml->text ((sxpath '(td)) stocks-row))))
          (test-equal "Stocks effective target is 7.00%" "7.00%" (list-ref stocks-cells 2))
          (test-assert "Stocks actual value excludes UntargetedStock (70.00)"
            (string-contains (list-ref stocks-cells 4) "70.00"))
          (test-equal "Stocks actual % is 7.00%" "7.00%" (list-ref stocks-cells 5))
          (test-equal "Stocks diff % pts is 0.00%" "0.00%" (list-ref stocks-cells 7))
          (test-assert "Untargeted Checking excluded from table"
            (not (find-table-row sxml "Checking")))
          (test-assert "Total excludes UntargetedStock & Checking ($1,000.00)"
            (string-contains
             (sxml->text (find-table-row sxml "Total Portfolio"))
             "1,000.00")))))
    (teardown)))

;; User Example 3: Parent Stocks (10%), Child1 (0%) holds 5%, Child2 (0%) holds 5% -> satisfied!
(define (parent-targeted-children-zero-satisfied-test)
  (test-group-with-cleanup "parent-targeted-children-zero-satisfied"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Assets"
                                  (list "Stocks"
                                        (list "SubStock1")
                                        (list "SubStock2"))
                                  (list "Bonds"))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (stocks (cdr (assoc "Stocks" accounts)))
           (sub1 (cdr (assoc "SubStock1" accounts)))
           (sub2 (cdr (assoc "SubStock2" accounts)))
           (bonds (cdr (assoc "Bonds" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 05 01 2025 equity sub1 50)
      (env-transfer env 05 01 2025 equity sub2 50)
      (env-transfer env 05 01 2025 equity bonds 900)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair stocks 10.0)
                                 (alloc-pair bonds 90.0)))
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex3"
                                        #:strip-tag "script"))
               (stocks-row (find-table-row sxml "Stocks"))
               (stocks-cells (map sxml->text ((sxpath '(td)) stocks-row))))
          (test-equal "Stocks effective target is 10.00%" "10.00%" (list-ref stocks-cells 2))
          (test-assert "Stocks target value is 100.00"
            (string-contains (list-ref stocks-cells 3) "100.00"))
          (test-assert "Stocks actual value sums children (100.00)"
            (string-contains (list-ref stocks-cells 4) "100.00"))
          (test-equal "Stocks actual % is 10.00%" "10.00%" (list-ref stocks-cells 5))
          (test-equal "Stocks diff % pts is 0.00%" "0.00%" (list-ref stocks-cells 7)))))
    (teardown)))

;; Verify interactive Pie widget & Over-Time Line chart (solid actual & dashed target sharing color, no bar chart)
(define (over-time-chart-colors-and-dashed-target-test)
  (test-group-with-cleanup "over-time-chart-colors-and-dashed-target"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Equities")
                            (list "FixedIncome")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (eq-acct (cdr (assoc "Equities" accounts)))
           (fi-acct (cdr (assoc "FixedIncome" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      ;; Jan 2025: 50% / 50%
      (env-transfer env 05 01 2025 equity eq-acct 500)
      (env-transfer env 05 01 2025 equity fi-acct 500)
      ;; Mar 2025: Equities grows to 600, Total = 1100
      (env-transfer env 05 03 2025 equity eq-acct 100)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair eq-acct 40.0)
                                 (alloc-pair fi-acct 60.0)))
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "charts"))
               (charts (extract-chartjs-json-list html))
               (pie-data (extract-pie-data-json html)))
          (test-equal "renders 1 gnc:html-chart (line only, no bar)" 1 (length charts))
          (test-assert "interactive pie JSON payload is embedded" pie-data)
          (let* ((acct-root (assoc-ref pie-data "accountTree"))
                 (eq-pie (find-pie-child acct-root "Equities"))
                 (fi-pie (find-pie-child acct-root "FixedIncome"))
                 (line-chart (car charts))
                 (line-datasets (vector->list
                                 (assoc-ref (assoc-ref line-chart "data") "datasets")))
                 (find-ds (lambda (lbl)
                            (find (lambda (d) (equal? (assoc-ref d "label") lbl))
                                  line-datasets)))
                 (eq-actual (find-ds "Equities"))
                 (eq-target (find-ds "Equities (Target)"))
                 (fi-actual (find-ds "FixedIncome"))
                 (fi-target (find-ds "FixedIncome (Target)")))
            (test-equal "chart is line (no bar chart)" "line" (assoc-ref line-chart "type"))
            (test-assert "accountTree root contains Equities & FixedIncome" (and eq-pie fi-pie))
            (test-assert "Equities pie actualVal is 600"
              (< (abs (- (assoc-ref eq-pie "actualVal") 600.0)) 1e-6))
            (test-assert "Equities pie targetPct is 40"
              (< (abs (- (assoc-ref eq-pie "targetPct") 40.0)) 1e-6))
            (test-assert "FixedIncome pie actualVal is 500"
              (< (abs (- (assoc-ref fi-pie "actualVal") 500.0)) 1e-6))
            (test-assert "FixedIncome pie targetPct is 60"
              (< (abs (- (assoc-ref fi-pie "targetPct") 60.0)) 1e-6))
            (test-assert "Equities solid & target datasets exist" (and eq-actual eq-target))
            (test-assert "FixedIncome solid & target datasets exist" (and fi-actual fi-target))
            (test-equal "Equities actual & target share exact same color"
              (assoc-ref eq-actual "borderColor")
              (assoc-ref eq-target "borderColor"))
            (test-equal "FixedIncome actual & target share exact same color"
              (assoc-ref fi-actual "borderColor")
              (assoc-ref fi-target "borderColor"))
            (test-assert "Actual line is solid (no borderDash)"
              (not (assoc-ref eq-actual "borderDash")))
            (test-equal "Target line is dashed [6, 4]"
              #(6 4)
              (assoc-ref eq-target "borderDash"))
            ;; Verify over-time progression for Equities: Jan=0.5, end>=0.54
            (let ((eq-vals (vector->list (assoc-ref eq-actual "data"))))
              (test-assert "Jan allocation is 50%" (< (abs (- (car eq-vals) 0.5)) 1e-6))
              (test-assert "Mar allocation > 54%" (> (last eq-vals) 0.54)))))))
    (teardown)))

(define (csv-export-test)
  (test-group-with-cleanup "csv-export"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Equities")
                            (list "Bonds")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (eq-acct (cdr (assoc "Equities" accounts)))
           (bonds (cdr (assoc "Bonds" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 10 01 2025 equity eq-acct 700)
      (env-transfer env 10 01 2025 equity bonds 300)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair eq-acct 60.0)
                                 (alloc-pair bonds 40.0)))
        (let* ((template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "CSV export contains headers and accounts"
            (and (string? csv)
                 (string-contains csv "Direct Target (%)")
                 (string-contains csv "Effective Target (%)")
                 (string-contains csv "Equities")
                 (string-contains csv "Total Portfolio"))))))
    (teardown)))

(define (chart-filtering-test)
  (test-group-with-cleanup "chart-filtering"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "A1")
                            (list "A2")
                            (list "A3")
                            (list "A4")
                            (list "A5")
                            (list "A6")
                            (list "A7")
                            (list "A8")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (names '("A1" "A2" "A3" "A4" "A5" "A6" "A7" "A8"))
           (pcts  '(25.0 20.0 15.0 12.0 10.0 8.0 6.0 4.0))
           (equity (cdr (assoc "Equity" accounts))))
      (for-each
       (lambda (name pct)
         (env-transfer env 10 01 2025 equity (cdr (assoc name accounts))
                       (inexact->exact (round (* pct 10)))))
       names pcts)

      (let ((alloc-val (apply alloc-spec
                              (map (lambda (name pct)
                                     (alloc-pair (cdr (assoc name accounts)) pct))
                                   names pcts))))
        ;; 1. Default ('top-n = 6): line chart shows 6 largest, pie & table show all 8
        (let ((options (gnc:make-report-options asset-allocation-uuid)))
          (set-option! options "General" "Start Date"
                       (cons 'absolute (gnc-dmy2time64 01 01 2025)))
          (set-option! options "General" "End Date"
                       (cons 'absolute (gnc-dmy2time64 31 03 2025)))
          (set-option! options "Allocation" "Target Allocations" alloc-val)
          (let* ((html (gnc:options->render asset-allocation-uuid options
                                            "test-asset-allocation" "filter-default"))
                 (charts (extract-chartjs-json-list html))
                 (pie-data (extract-pie-data-json html))
                 (pie-children (vector->list
                                (assoc-ref (assoc-ref pie-data "accountTree") "children")))
                 (sxml (gnc:options->sxml asset-allocation-uuid options
                                          "test-asset-allocation" "filter-default"
                                          #:strip-tag "script"))
                 (line-datasets (vector->list
                                 (assoc-ref (assoc-ref (car charts) "data") "datasets"))))
            (test-equal "default filter renders 1 line chart" 1 (length charts))
            (test-equal "pie still shows all 8 root slices" 8 (length pie-children))
            (test-equal "default filter shows 12 line datasets (6 actual + 6 target)"
              12 (length line-datasets))
            (test-assert "table still includes small accounts A7 and A8"
              (and (find-table-row sxml "A7")
                   (find-table-row sxml "A8")))))

        ;; 2. Minimum % filter (Y = 10.0% -> A1..A5 = 5 accounts in line chart, all 8 in pie & table)
        (let ((options (gnc:make-report-options asset-allocation-uuid)))
          (set-option! options "General" "Start Date"
                       (cons 'absolute (gnc-dmy2time64 01 01 2025)))
          (set-option! options "General" "End Date"
                       (cons 'absolute (gnc-dmy2time64 31 03 2025)))
          (set-option! options "Allocation" "Target Allocations" alloc-val)
          (set-option! options "Display" "Chart Account Filter" 'min-pct)
          (set-option! options "Display" "Minimum Allocation in Charts (%)" 10.0)
          (let* ((html (gnc:options->render asset-allocation-uuid options
                                            "test-asset-allocation" "filter-min"))
                 (charts (extract-chartjs-json-list html))
                 (sxml (gnc:options->sxml asset-allocation-uuid options
                                          "test-asset-allocation" "filter-min"
                                          #:strip-tag "script"))
                 (line-datasets (vector->list
                                 (assoc-ref (assoc-ref (car charts) "data") "datasets"))))
            (test-equal "min-pct=10% renders 1 line chart" 1 (length charts))
            (test-equal "min-pct=10% shows 10 line datasets" 10 (length line-datasets))
            (test-assert "table still includes A6, A7, A8"
              (and (find-table-row sxml "A6")
                   (find-table-row sxml "A7")
                   (find-table-row sxml "A8")))))

        ;; 3. 'all mode -> all 8 accounts in line chart
        (let ((options (gnc:make-report-options asset-allocation-uuid)))
          (set-option! options "General" "Start Date"
                       (cons 'absolute (gnc-dmy2time64 01 01 2025)))
          (set-option! options "General" "End Date"
                       (cons 'absolute (gnc-dmy2time64 31 03 2025)))
          (set-option! options "Allocation" "Target Allocations" alloc-val)
          (set-option! options "Display" "Chart Account Filter" 'all)
          (let* ((html (gnc:options->render asset-allocation-uuid options
                                            "test-asset-allocation" "filter-all"))
                 (charts (extract-chartjs-json-list html))
                 (line-datasets (vector->list
                                 (assoc-ref (assoc-ref (car charts) "data") "datasets"))))
            (test-equal "all mode renders 1 line chart" 1 (length charts))
            (test-equal "all mode shows 16 line datasets" 16 (length line-datasets))))

        ;; 4. 'min-pct = 90.0% -> 0 line charts + notice + pie & full table intact
        (let ((options (gnc:make-report-options asset-allocation-uuid)))
          (set-option! options "General" "Start Date"
                       (cons 'absolute (gnc-dmy2time64 01 01 2025)))
          (set-option! options "General" "End Date"
                       (cons 'absolute (gnc-dmy2time64 31 03 2025)))
          (set-option! options "Allocation" "Target Allocations" alloc-val)
          (set-option! options "Display" "Chart Account Filter" 'min-pct)
          (set-option! options "Display" "Minimum Allocation in Charts (%)" 90.0)
          (let* ((html (gnc:options->render asset-allocation-uuid options
                                            "test-asset-allocation" "filter-none"))
                 (charts (extract-chartjs-json-list html))
                 (pie-data (extract-pie-data-json html))
                 (pie-children (vector->list
                                (assoc-ref (assoc-ref pie-data "accountTree") "children")))
                 (sxml (gnc:options->sxml asset-allocation-uuid options
                                          "test-asset-allocation" "filter-none"
                                          #:strip-tag "script")))
            (test-equal "min-pct=90% renders 0 line charts" 0 (length charts))
            (test-equal "min-pct=90% preserves all 8 pie slices" 8 (length pie-children))
            (test-assert "shows threshold notice"
              (string-contains (sxml->text sxml) "No accounts meet the chart filter threshold"))
            (test-assert "full table still shows A1 and A8"
              (and (find-table-row sxml "A1")
                   (find-table-row sxml "A8")))))))
    (teardown)))

(define (macro-classes-test)
  (test-group-with-cleanup "macro-classes"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "BrokerA"
                                  (list "SelicBond"))
                            (list "BankB"
                                  (list "CDB"))
                            (list "Stocks"
                                  (list "SubStock1")
                                  (list "SubStock2"))
                            (list "SmallAsset")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (selic (cdr (assoc "SelicBond" accounts)))
           (cdb (cdr (assoc "CDB" accounts)))
           (stocks (cdr (assoc "Stocks" accounts)))
           (sub1 (cdr (assoc "SubStock1" accounts)))
           (sub2 (cdr (assoc "SubStock2" accounts)))
           (small (cdr (assoc "SmallAsset" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 10 01 2025 equity selic 150)
      (env-transfer env 10 01 2025 equity cdb 100)
      (env-transfer env 10 01 2025 equity sub1 400)
      (env-transfer env 10 01 2025 equity sub2 270)
      (env-transfer env 10 01 2025 equity small 80)

      ;; 1. Virtual parents composing 100%: Selicados=25% (accounts 0%), SmallMacro=8% (0%),
      ;;    plus Stocks:SubStock1=40% and SubStock2=27% -> 25 + 8 + 40 + 27 = 100%.
      (let ((options (gnc:make-report-options asset-allocation-uuid))
            (alloc-val
             (alloc-spec (format #f "~a=0.00|Selicados" (gncAccountGetGUID selic))
                         (format #f "~a=0.00|Selicados" (gncAccountGetGUID cdb))
                         (alloc-pair sub1 40.0)
                         (alloc-pair sub2 27.0)
                         (format #f "~a=0.00|SmallMacro" (gncAccountGetGUID small)))))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations" alloc-val)
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;SmallMacro=8.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-virtual-parent"
                                        #:strip-tag "script"))
               (selic-row (find-table-row sxml "Selicados"))
               (selic-cells (map sxml->text ((sxpath '(td)) selic-row)))
               (small-row (find-table-row sxml "SmallMacro"))
               (html (gnc:options->render asset-allocation-uuid options
                                         "test-asset-allocation" "macro-virtual-parent"))
               (charts (extract-chartjs-json-list html))
               (pie-data (extract-pie-data-json html))
               (macro-root (assoc-ref pie-data "macroTree"))
               (selic-pie (find-pie-child macro-root "Selicados"))
               (stocks-pie (find-pie-child macro-root "Stocks"))
               (small-pie (find-pie-child macro-root "SmallMacro"))
               (line-datasets (vector->list
                               (assoc-ref (assoc-ref (car charts) "data") "datasets")))
               (find-ds (lambda (lbl)
                          (find (lambda (d) (equal? (assoc-ref d "label") lbl))
                                line-datasets)))
               (macro-actual (find-ds "[Macro] Selicados"))
               (macro-target (find-ds "[Macro] Selicados (Target)")))
          (test-assert "Selicados appears in macro table" selic-row)
          (test-assert "SmallMacro appears in macro table" small-row)
          (test-equal "Selicados explicit target is 25.00%" "25.00%" (list-ref selic-cells 2))
          (test-equal "Selicados accounts sum is 0.00%" "0.00%" (list-ref selic-cells 3))
          (test-equal "Selicados effective target is 25.00%" "25.00%" (list-ref selic-cells 4))
          (test-assert "Selicados actual value aggregates cross-tree (250.00)"
            (string-contains (list-ref selic-cells 6) "250.00"))
          (test-equal "Selicados diff % pts is 0.00%" "0.00%" (list-ref selic-cells 9))
          (test-assert "Pie hasMacros is true" (assoc-ref pie-data "hasMacros"))
          (test-assert "macroTree contains Selicados (macro, 250, 25%, 2 children, no target breakdown)"
            (and selic-pie
                 (assoc-ref selic-pie "isMacro")
                 (< (abs (- (assoc-ref selic-pie "actualVal") 250.0)) 1e-6)
                 (< (abs (- (assoc-ref selic-pie "targetPct") 25.0)) 1e-6)
                 (not (assoc-ref selic-pie "hasTargetBreakdown"))
                 (find-pie-child selic-pie "SelicBond")
                 (find-pie-child selic-pie "CDB")))
          (test-assert "macroTree contains Stocks outside macro (670, 67%, target breakdown)"
            (and stocks-pie
                 (not (assoc-ref stocks-pie "isMacro"))
                 (< (abs (- (assoc-ref stocks-pie "actualVal") 670.0)) 1e-6)
                 (< (abs (- (assoc-ref stocks-pie "targetPct") 67.0)) 1e-6)
                 (assoc-ref stocks-pie "hasTargetBreakdown")
                 (find-pie-child stocks-pie "SubStock1")
                 (find-pie-child stocks-pie "SubStock2")))
          (test-assert "macroTree includes SmallMacro (80, 8%) with child SmallAsset"
            (and small-pie
                 (assoc-ref small-pie "isMacro")
                 (< (abs (- (assoc-ref small-pie "actualVal") 80.0)) 1e-6)
                 (find-pie-child small-pie "SmallAsset")))
          (test-assert "Line chart includes [Macro] Selicados solid & dashed target"
            (and macro-actual macro-target))
          (test-equal "Macro actual & target share exact same color"
            (assoc-ref macro-actual "borderColor")
            (assoc-ref macro-target "borderColor"))
          (test-equal "Macro target line is dashed [6, 4]"
            #(6 4)
            (assoc-ref macro-target "borderDash"))
          (test-assert "Line chart excludes [Macro] SmallMacro (<=10%)"
            (not (find-ds "[Macro] SmallMacro")))))

      ;; 2. Accounts inside macro class have direct % <= macro target (slack allowed; still sums to 100%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=10.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=10.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-pair sub1 40.0)
                                 (alloc-pair sub2 27.0)
                                 (alloc-pair small 8.0)))
        (set-option! options "Macro Classes" "Macro Classes" "Selicados=25.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-slack"
                                        #:strip-tag "script"))
               (selic-row (find-table-row sxml "Selicados"))
               (selic-cells (map sxml->text ((sxpath '(td)) selic-row)))
               (selic-acct-row (find-table-row sxml "SelicBond"))
               (selic-acct-cells (map sxml->text ((sxpath '(td)) selic-acct-row)))
               (template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-equal "Explicit target shows 25.00%" "25.00%" (list-ref selic-cells 2))
          (test-equal "Accounts sum shows 20.00%" "20.00%" (list-ref selic-cells 3))
          (test-equal "Effective target uses 25.00%" "25.00%" (list-ref selic-cells 4))
          (test-assert "Target value is 250.00" (string-contains (list-ref selic-cells 5) "250.00"))
          (test-equal "Diff % pts is 0.00%" "0.00%" (list-ref selic-cells 9))
          (test-equal "SelicBond direct target shows 10.00%" "10.00%" (list-ref selic-acct-cells 2))
          (test-assert "CSV export includes Macro Class section"
            (and (string-contains csv "Macro Class")
                 (string-contains csv "Selicados")))))

      ;; 3. Validation error when accounts inside macro class exceed macro target (30% > 25%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=15.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=15.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-pair sub1 75.0)))
        (set-option! options "Macro Classes" "Macro Classes" "Selicados=25.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "macro-exceeded"
                                       #:strip-tag "script")))
          (test-assert "shows Macro class target exceeded warning"
            (string-contains (sxml->text sxml) "Macro class target exceeded"))))

      ;; 4. Validation error when outside_macros + macro_effective != 100% (17 + 25 = 42%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=10.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=10.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-pair small 17.0)))
        (set-option! options "Macro Classes" "Macro Classes" "Selicados=25.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "macro-bad-sum"
                                       #:strip-tag "script")))
          (test-assert "total outside + macro != 100% triggers warning"
            (and (string-contains (sxml->text sxml) "Target allocations must sum to 100%")
                 (string-contains (sxml->text sxml) "42.00%")))))

      ;; 5. 100% macro-only portfolio (zero direct targets on any account)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=0.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=0.00|Selicados" (gncAccountGetGUID cdb))
                                 (format #f "~a=0.00|Equities" (gncAccountGetGUID stocks))
                                 (format #f "~a=0.00|Equities" (gncAccountGetGUID small))))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;Equities=75.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-only"
                                        #:strip-tag "script"))
               (total-row (find-table-row sxml "Total Portfolio"))
               (selic-row (find-table-row sxml "Selicados")))
          (test-assert "macro-only renders Total Portfolio without crashing" total-row)
          (test-assert "macro-only includes Selicados row" selic-row)))

      ;; 6. Inherited 0% macro + ancestor+descendant deduplication + escaped special chars
      (let ((options (gnc:make-report-options asset-allocation-uuid))
            (escaped-macro "Renda%3DPós%7C50%25%3B1")
            (decoded-macro "Renda=Pós|50%;1"))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=0.00|~a" (gncAccountGetGUID stocks) escaped-macro)
                                 (format #f "~a=40.00|~a" (gncAccountGetGUID sub1) escaped-macro)
                                 (alloc-pair sub2 27.0)
                                 (alloc-pair selic 15.0)
                                 (alloc-pair cdb 10.0)
                                 (alloc-pair small 8.0)))
        (set-option! options "Macro Classes" "Macro Classes"
                     (format #f "~a=0.00" escaped-macro))
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-dedup"
                                        #:strip-tag "script"))
               (macro-row (find-table-row sxml decoded-macro))
               (macro-cells (map sxml->text ((sxpath '(td)) macro-row))))
          (test-assert "Escaped special characters decoded in macro table" macro-row)
          (test-equal "Inherited+deduplicated ancestor/child sum is 67.00%"
            "67.00%" (list-ref macro-cells 3))
          (test-assert "Inherited+deduplicated actual value is 670.00"
            (string-contains (list-ref macro-cells 6) "670.00")))))
    (teardown)))

(define (recursive-pie-drilldown-test)
  (test-group-with-cleanup "recursive-pie-drilldown"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Assets"
                                  (list "ParentP"
                                        (list "Child1")
                                        (list "Child2"))
                                  (list "Stocks"
                                        (list "SubStock1")
                                        (list "SubStock2"))
                                  (list "BrokerA"
                                        (list "TesouroA")
                                        (list "TesouroB"))
                                  (list "CDB")
                                  (list "Bonds"))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (parent-p (cdr (assoc "ParentP" accounts)))
           (child1 (cdr (assoc "Child1" accounts)))
           (child2 (cdr (assoc "Child2" accounts)))
           (stocks (cdr (assoc "Stocks" accounts)))
           (sub1 (cdr (assoc "SubStock1" accounts)))
           (sub2 (cdr (assoc "SubStock2" accounts)))
           (broker-a (cdr (assoc "BrokerA" accounts)))
           (tesouro-a (cdr (assoc "TesouroA" accounts)))
           (tesouro-b (cdr (assoc "TesouroB" accounts)))
           (cdb (cdr (assoc "CDB" accounts)))
           (bonds (cdr (assoc "Bonds" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 05 01 2025 equity parent-p 100)
      (env-transfer env 05 01 2025 equity child1 100)
      (env-transfer env 05 01 2025 equity child2 20)
      (env-transfer env 05 01 2025 equity sub1 50)
      (env-transfer env 05 01 2025 equity sub2 50)
      (env-transfer env 05 01 2025 equity tesouro-a 120)
      (env-transfer env 05 01 2025 equity tesouro-b 80)
      (env-transfer env 05 01 2025 equity cdb 100)
      (env-transfer env 05 01 2025 equity bonds 380)

      ;; 1. ParentP with direct + children -> Assets unwraps; ParentP drills to Child1, Child2 & ParentP (Direct)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair parent-p 5.0)
                                 (alloc-pair child1 10.0)
                                 (alloc-pair child2 2.0)
                                 (alloc-pair bonds 83.0)))
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "pie-parent-direct"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "pie-parent-direct"
                                        #:strip-tag "script"))
               (pie-data (extract-pie-data-json html))
               (acct-root (assoc-ref pie-data "accountTree"))
               (p-node (find-pie-child acct-root "ParentP"))
               (b-node (find-pie-child acct-root "Bonds"))
               (p-direct (find-pie-child p-node "ParentP (Direct)"))
               (c1-node (find-pie-child p-node "Child1"))
               (c2-node (find-pie-child p-node "Child2")))
          (test-assert "XHTML parses cleanly with pie widget" sxml)
          (test-assert "Single Assets container auto-unwraps to ParentP + Bonds"
            (and p-node b-node (not (find-pie-child acct-root "Assets"))))
          (test-assert "ParentP rolls up effective 17% and actual 220"
            (and (< (abs (- (assoc-ref p-node "targetPct") 17.0)) 1e-6)
                 (< (abs (- (assoc-ref p-node "actualVal") 220.0)) 1e-6)))
          (test-assert "ParentP hasTargetBreakdown is true and includes Direct + Child1 + Child2"
            (and (assoc-ref p-node "hasTargetBreakdown")
                 p-direct c1-node c2-node
                 (< (abs (- (assoc-ref p-direct "actualVal") 100.0)) 1e-6)
                 (< (abs (- (assoc-ref p-direct "targetPct") 5.0)) 1e-6)
                 (< (abs (- (assoc-ref c1-node "targetPct") 10.0)) 1e-6)
                 (< (abs (- (assoc-ref c2-node "targetPct") 2.0)) 1e-6)))))

      ;; 2. Flexible parent target (Stocks=10%, children 0%) -> hasTargetBreakdown=#f, no bogus (Direct) slice
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair stocks 10.0)
                                 (alloc-pair bonds 90.0)))
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "pie-flex-parent"))
               (pie-data (extract-pie-data-json html))
               (acct-root (assoc-ref pie-data "accountTree"))
               (stocks-node (find-pie-child acct-root "Stocks")))
          (test-assert "Stocks has 2 children SubStock1 & SubStock2 without Direct slice"
            (and stocks-node
                 (not (assoc-ref stocks-node "hasTargetBreakdown"))
                 (= 2 (vector-length (assoc-ref stocks-node "children")))
                 (not (find-pie-child stocks-node "Stocks (Direct)"))
                 (find-pie-child stocks-node "SubStock1")
                 (find-pie-child stocks-node "SubStock2")))))

      ;; 3 & 4. Macro class slack (flexible slice) + nested subaccounts inside Macro Class (BrokerA -> TesouroA, TesouroB)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=10.00|Selicados" (gncAccountGetGUID broker-a))
                                 (format #f "~a=10.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-pair bonds 75.0)))
        (set-option! options "Macro Classes" "Macro Classes" "Selicados=25.00")
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "pie-macro-nested"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "pie-macro-nested"
                                        #:strip-tag "script"))
               (pie-data (extract-pie-data-json html))
               (macro-root (assoc-ref pie-data "macroTree"))
               (selic-node (find-pie-child macro-root "Selicados"))
               (broker-node (find-pie-child selic-node "BrokerA"))
               (flex-node (find (lambda (c) (assoc-ref c "isFlexible"))
                                (vector->list (assoc-ref selic-node "children"))))
               (ta-node (find-pie-child broker-node "TesouroA"))
               (tb-node (find-pie-child broker-node "TesouroB")))
          (test-assert "Nested macro HTML parses cleanly as XHTML" sxml)
          (test-assert "Selicados macro hasTargetBreakdown is true with 5% flexible slack"
            (and selic-node
                 (assoc-ref selic-node "hasTargetBreakdown")
                 flex-node
                 (< (abs (- (assoc-ref flex-node "targetPct") 5.0)) 1e-6)))
          (test-assert "Macro -> BrokerA drills recursively into TesouroA and TesouroB"
            (and broker-node
                 (< (abs (- (assoc-ref broker-node "actualVal") 200.0)) 1e-6)
                 ta-node tb-node
                 (< (abs (- (assoc-ref ta-node "actualVal") 120.0)) 1e-6)
                 (< (abs (- (assoc-ref tb-node "actualVal") 80.0)) 1e-6)))))

      ;; 5. Disabling "Show allocation pie chart" omits assetAllocPieData while keeping line chart + table
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair stocks 25.0)
                                 (alloc-pair bonds 75.0)))
        (set-option! options "Display" "Show allocation pie chart" #f)
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "pie-disabled"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "pie-disabled"
                                        #:strip-tag "script"))
               (charts (extract-chartjs-json-list html)))
          (test-assert "pie disabled omits assetAllocPieData"
            (not (extract-pie-data-json html)))
          (test-equal "pie disabled still renders over-time line chart" 1 (length charts))
          (test-assert "pie disabled still renders table" (find-table-row sxml "Bonds")))))
    (teardown)))
