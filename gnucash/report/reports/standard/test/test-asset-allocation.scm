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
(use-modules (gnucash json builder))
(use-modules (gnucash json parser))
(use-modules (gnucash report))
(use-modules (gnucash report stylesheets plain))
(use-modules (gnucash reports standard asset-allocation))
(use-modules (gnucash reports portfolio-opt))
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
  (no-pie-or-overtime-chart-test)
  (macro-classes-test)
  (csv-export-test)
  (zero-vs-null-targets-test)
  (hierarchical-macro-classes-test)
  (pairwise-correlations-and-plateau-backfill-test)
  (phase16-custom-target-analytics-test)
  (test-end "test-asset-allocation"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (alloc-pair acct pct)
  (format #f "~a=~,2f" (gncAccountGetGUID acct) pct))

(define (alloc-macro-pair acct pct macro-name)
  (format #f "~a=~,2f|~a" (gncAccountGetGUID acct) pct macro-name))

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

(define (extract-opt-data-json html-str)
  (let* ((marker "var assetAllocOptData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_ASSET_ALLOC_OPT_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (extract-contrib-data-json html-str)
  (let* ((marker "var assetAllocContribData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_ASSET_ALLOC_CONTRIB_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (extract-alloc-table-data-json html-str)
  (let* ((marker "var assetAllocTableData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_ASSET_ALLOC_TABLE_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (find-table-row sxml row-name)
  (let* ((alloc-rows
          (append
           ((sxpath '(// (table (@ (equal? (class "aa-alloc-tbl")))) tbody tr)) sxml)
           ((sxpath '(// (table (@ (equal? (class "aa-alloc-tbl")))) tfoot tr)) sxml)))
         (pool (if (pair? alloc-rows)
                   alloc-rows
                   (append ((sxpath '(// table tbody tr)) sxml)
                           ((sxpath '(// table tfoot tr)) sxml)))))
    (find
     (lambda (row)
       (and (pair? row)
            (eq? (car row) 'tr)
            (let ((cells ((sxpath '(td)) row)))
              (and (pair? cells)
                   (string-contains (sxml->text (car cells)) row-name)))))
     pool)))

(define (row-attr row attr-sym)
  (let* ((attrs (assq '@ (cdr row)))
         (entry (and attrs (assq attr-sym (cdr attrs)))))
    (and entry (cadr entry))))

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

      ;; Standalone account target outside any Macro Class -> warning
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-pair bank 100.0)))
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "outside-macro"
                                       #:strip-tag "script")))
          (test-assert "standalone account target outside macro shows warning"
            (and (string-contains (sxml->text sxml) "Target accounts must belong to a Macro Class")
                 (string-contains (sxml->text sxml) "Bank")))))

      ;; Sum != 100% -> validation error message
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-macro-pair bank 0.0 "Cash")))
        (set-option! options "Macro Classes" "Macro Classes" "Cash=80.00")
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
                     (alloc-spec (alloc-macro-pair parent-p 5.0 "Growth")
                                 (alloc-pair child1 10.0)
                                 (alloc-pair child2 2.0)
                                 (alloc-macro-pair bonds 83.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Growth=17.00;Fixed=83.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex1"
                                        #:strip-tag "script"))
               (growth-row (find-table-row sxml "Growth"))
               (growth-cells (map sxml->text ((sxpath '(td)) growth-row)))
               (parent-row (find-table-row sxml "ParentP"))
               (parent-cells (map sxml->text ((sxpath '(td)) parent-row)))
               (direct-row (find-table-row sxml "ParentP (Direct)"))
               (direct-cells (map sxml->text ((sxpath '(td)) direct-row)))
               (child1-row (find-table-row sxml "Child1"))
               (child1-cells (map sxml->text ((sxpath '(td)) child1-row))))
          (test-equal "Growth macro target is 17.00%" "17.00%" (list-ref growth-cells 1))
          (test-assert "Growth macro target value is 170.00"
            (string-contains (list-ref growth-cells 2) "170.00"))
          (test-assert "Growth macro actual value is 220.00"
            (string-contains (list-ref growth-cells 3) "220.00"))
          (test-equal "Growth macro actual % is 22.00%" "22.00%" (list-ref growth-cells 4))
          (test-equal "Growth macro diff % pts is +5.00%" "+5.00%" (list-ref growth-cells 6))
          (test-equal "ParentP is child of Growth macro row"
            (row-attr growth-row 'data-row-id)
            (row-attr parent-row 'data-parent-id))
          (test-assert "ParentP rolled-up target shows 17.00% and 100.0% macro"
            (and (string-contains (list-ref parent-cells 1) "17.00%")
                 (string-contains (list-ref parent-cells 1) "100.0% macro")))
          (test-assert "ParentP (Direct) child row shows 5.00%"
            (and direct-row
                 (equal? (row-attr parent-row 'data-row-id)
                         (row-attr direct-row 'data-parent-id))
                 (string-contains (list-ref direct-cells 1) "5.00%")))
          (test-assert "Child1 shows 10.00% portfolio target and 58.8% macro"
            (and (string-contains (list-ref child1-cells 1) "10.00%")
                 (string-contains (list-ref child1-cells 1) "58.8% macro")))
          (test-assert "Child1 actual % is 10.00%"
            (string-contains (list-ref child1-cells 4) "10.00%")))))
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
                     (alloc-spec (alloc-macro-pair stock1 5.0 "Equities")
                                 (alloc-macro-pair stock2 2.0 "Equities")
                                 (alloc-macro-pair bonds 93.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Equities=7.00;Fixed=93.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex2"
                                        #:strip-tag "script"))
               (eq-row (find-table-row sxml "Equities"))
               (eq-cells (map sxml->text ((sxpath '(td)) eq-row))))
          (test-equal "Equities macro target is 7.00%" "7.00%" (list-ref eq-cells 1))
          (test-assert "Equities actual value excludes UntargetedStock (70.00)"
            (string-contains (list-ref eq-cells 3) "70.00"))
          (test-equal "Equities actual % is 7.00%" "7.00%" (list-ref eq-cells 4))
          (test-equal "Equities diff % pts is 0.00%" "0.00%" (list-ref eq-cells 6))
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
                     (alloc-spec (alloc-macro-pair stocks 10.0 "Equities")
                                 (alloc-macro-pair bonds 90.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Equities=10.00;Fixed=90.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "ex3"
                                        #:strip-tag "script"))
               (eq-row (find-table-row sxml "Equities"))
               (stocks-row (find-table-row sxml "Stocks"))
               (stocks-cells (map sxml->text ((sxpath '(td)) stocks-row)))
               (sub1-row (find-table-row sxml "SubStock1"))
               (sub1-cells (map sxml->text ((sxpath '(td)) sub1-row))))
          (test-equal "Stocks target includes 10.00%" "10.00% (100.0% macro)" (list-ref stocks-cells 1))
          (test-assert "Stocks target value is 100.00"
            (string-contains (list-ref stocks-cells 2) "100.00"))
          (test-assert "Stocks actual value sums children (100.00)"
            (string-contains (list-ref stocks-cells 3) "100.00"))
          (test-assert "Stocks actual % is 10.00%"
            (string-contains (list-ref stocks-cells 4) "10.00%"))
          (test-equal "Stocks diff % pts is 0.00%" "0.00%" (list-ref stocks-cells 6))
          (test-equal "Stocks nests under Equities macro"
            (row-attr eq-row 'data-row-id)
            (row-attr stocks-row 'data-parent-id))
          (test-assert "SubStock1 nests under Stocks with flexible target (—) and 50.00 actual"
            (and sub1-row
                 (equal? (row-attr stocks-row 'data-row-id)
                         (row-attr sub1-row 'data-parent-id))
                 (string=? "—" (list-ref sub1-cells 1))
                 (string-contains (list-ref sub1-cells 3) "50.00"))))))
    (teardown)))

;; Verify neither Pie chart nor Over-Time Line chart is rendered, removed options are gone, and allocation table works
(define (no-pie-or-overtime-chart-test)
  (test-group-with-cleanup "no-pie-or-overtime-chart"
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
                     (alloc-spec (alloc-macro-pair eq-acct 40.0 "EqMacro")
                                 (alloc-macro-pair fi-acct 60.0 "FiMacro")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "EqMacro=40.00;FiMacro=60.00")
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "charts"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "charts"
                                        #:strip-tag "script"))
               (charts (extract-chartjs-json-list html))
               (eq-row (find-table-row sxml "Equities"))
               (fi-row (find-table-row sxml "FixedIncome"))
               (eq-cells (and eq-row (map sxml->text ((sxpath '(td)) eq-row))))
               (fi-cells (and fi-row (map sxml->text ((sxpath '(td)) fi-row)))))
          (test-equal "renders 0 gnc:html-chart objects (no over-time chart)" 0 (length charts))
          (test-assert "no Allocation Over Time heading in HTML"
            (not (string-contains html "Allocation Over Time")))
          (test-assert "no assetAllocPieData embedded in HTML"
            (not (string-contains html "assetAllocPieData")))
          (test-assert "no aa-pie-card widget in HTML"
            (not (string-contains html "aa-pie-card")))
          (for-each
           (lambda (sec-name)
             (let ((sec (car sec-name))
                   (name (cdr sec-name)))
               (test-assert (format #f "Removed option ~a / ~a is absent" sec name)
                 (not (gnc-lookup-option (gnc:optiondb options) sec name)))))
           '(("Display" . "Show allocation pie chart")
             ("Display" . "Show allocation over time chart")
             ("Display" . "Show historical drift / tracking error")
             ("Display" . "Chart Account Filter")
             ("Display" . "Maximum Accounts in Charts")
             ("Display" . "Minimum Allocation in Charts (%)")
             ("Display" . "Line Width")
             ("Display" . "Grid")
             ("Allocation" . "Levels of Subaccounts")))
          (test-assert "Allocation table renders Equities (600.00) and FixedIncome (500.00)"
            (and eq-row fi-row
                 (string-contains (list-ref eq-cells 3) "600.00")
                 (string-contains (list-ref fi-cells 3) "500.00"))))))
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
                     (alloc-spec (alloc-macro-pair eq-acct 60.0 "Stocks")
                                 (alloc-macro-pair bonds 40.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Stocks=60.00;Fixed=40.00")
        (let* ((template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "CSV export contains hierarchical Macro/Account headers and rows"
            (and (string? csv)
                 (string-contains csv "Level")
                 (string-contains csv "Macro Class")
                 (string-contains csv "Target (% Portfolio)")
                 (string-contains csv "Target (% of Macro)")
                 (string-contains csv "\"Macro\",\"Stocks\"")
                 (string-contains csv "\"Account\",\"Stocks\"")
                 (string-contains csv "Equities")
                 (string-contains csv "Total Portfolio"))))))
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
      ;;    Equities=67% (SubStock1=40%, SubStock2=27%) -> 25 + 8 + 67 = 100%.
      (let ((options (gnc:make-report-options asset-allocation-uuid))
            (alloc-val
             (alloc-spec (format #f "~a=|Selicados" (gncAccountGetGUID selic))
                         (format #f "~a=|Selicados" (gncAccountGetGUID cdb))
                         (alloc-macro-pair sub1 40.0 "Equities")
                         (alloc-macro-pair sub2 27.0 "Equities")
                         (format #f "~a=|SmallMacro" (gncAccountGetGUID small)))))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations" alloc-val)
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;Equities=67.00;SmallMacro=8.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-virtual-parent"
                                        #:strip-tag "script"))
               (selic-row (find-table-row sxml "Selicados"))
               (selic-cells (map sxml->text ((sxpath '(td)) selic-row)))
               (selic-bond-row (find-table-row sxml "SelicBond"))
               (small-row (find-table-row sxml "SmallMacro")))
          (test-assert "Selicados appears in hierarchical macro table as depth-0 macro row"
            (and selic-row
                 (equal? "0" (row-attr selic-row 'data-depth))
                 (string-contains (or (row-attr selic-row 'class) "") "aa-alloc-macro")))
          (test-assert "SmallMacro appears in macro table" small-row)
          (test-equal "Selicados target is 25.00%" "25.00%" (list-ref selic-cells 1))
          (test-assert "Selicados actual value aggregates cross-tree (250.00)"
            (string-contains (list-ref selic-cells 3) "250.00"))
          (test-equal "Selicados actual % is 25.00%" "25.00%" (list-ref selic-cells 4))
          (test-equal "Selicados diff % pts is 0.00%" "0.00%" (list-ref selic-cells 6))
          (test-assert "Component SelicBond nests collapsed under Selicados"
            (and selic-bond-row
                 (equal? (row-attr selic-row 'data-row-id)
                         (row-attr selic-bond-row 'data-parent-id))
                 (string-contains (or (row-attr selic-bond-row 'class) "") "aa-alloc-child")
                 (string-contains (or (row-attr selic-bond-row 'style) "") "display:none")))))

      ;; 2. Accounts inside macro class have direct % <= macro target (slack allowed; still sums to 100%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=10.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=10.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-macro-pair sub1 40.0 "Equities")
                                 (alloc-macro-pair sub2 27.0 "Equities")
                                 (alloc-macro-pair small 8.0 "OtherMacro")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;Equities=67.00;OtherMacro=8.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-slack"
                                        #:strip-tag "script"))
               (selic-row (find-table-row sxml "Selicados"))
               (selic-cells (map sxml->text ((sxpath '(td)) selic-row)))
               (selic-acct-row (find-table-row sxml "SelicBond"))
               (selic-acct-cells (map sxml->text ((sxpath '(td)) selic-acct-row)))
               (flex-row (find-table-row sxml "Unassigned Target (Flexible)"))
               (flex-cells (and flex-row (map sxml->text ((sxpath '(td)) flex-row))))
               (template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-equal "Macro effective target uses 25.00%" "25.00%" (list-ref selic-cells 1))
          (test-assert "Target value is 250.00" (string-contains (list-ref selic-cells 2) "250.00"))
          (test-equal "Diff % pts is 0.00%" "0.00%" (list-ref selic-cells 6))
          (test-assert "SelicBond target shows 10.00% and 40.0% macro"
            (and (string-contains (list-ref selic-acct-cells 1) "10.00%")
                 (string-contains (list-ref selic-acct-cells 1) "40.0% macro")))
          (test-assert "Unassigned Target (Flexible) slack row appears under Selicados (5.00% / 20.0% macro)"
            (and flex-row
                 (equal? (row-attr selic-row 'data-row-id)
                         (row-attr flex-row 'data-parent-id))
                 (string-contains (list-ref flex-cells 1) "5.00%")
                 (string-contains (list-ref flex-cells 1) "20.0% macro")))
          (test-assert "CSV export includes Macro Class & Flexible rows"
            (and (string-contains csv "Macro Class")
                 (string-contains csv "Selicados")
                 (string-contains csv "Unassigned Target (Flexible)")))))

      ;; 3. Validation error when accounts inside macro class exceed macro target (30% > 25%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=15.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=15.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-macro-pair sub1 75.0 "Equities")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;Equities=75.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "macro-exceeded"
                                       #:strip-tag "script")))
          (test-assert "shows Macro class target exceeded warning"
            (string-contains (sxml->text sxml) "Macro class target exceeded"))))

      ;; 4. Validation error when macro classes != 100% (17 + 25 = 42%)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=10.00|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=10.00|Selicados" (gncAccountGetGUID cdb))
                                 (alloc-macro-pair small 17.0 "OtherMacro")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Selicados=25.00;OtherMacro=17.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "macro-bad-sum"
                                       #:strip-tag "script")))
          (test-assert "total macro != 100% triggers warning"
            (and (string-contains (sxml->text sxml) "Target allocations must sum to 100%")
                 (string-contains (sxml->text sxml) "42.00%")))))

      ;; 5. 100% macro-only portfolio (zero direct targets on any account)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=|Selicados" (gncAccountGetGUID selic))
                                 (format #f "~a=|Selicados" (gncAccountGetGUID cdb))
                                 (format #f "~a=|Equities" (gncAccountGetGUID stocks))
                                 (format #f "~a=|Equities" (gncAccountGetGUID small))))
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
                     (alloc-spec (format #f "~a=|~a" (gncAccountGetGUID stocks) escaped-macro)
                                 (format #f "~a=40.00|~a" (gncAccountGetGUID sub1) escaped-macro)
                                 (alloc-pair sub2 27.0)
                                 (alloc-macro-pair selic 15.0 "BondsMacro")
                                 (alloc-macro-pair cdb 10.0 "BondsMacro")
                                 (alloc-macro-pair small 8.0 "OtherMacro")))
        (set-option! options "Macro Classes" "Macro Classes"
                     (format #f "~a=;BondsMacro=25.00;OtherMacro=8.00" escaped-macro))
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "macro-dedup"
                                        #:strip-tag "script"))
               (macro-row (find-table-row sxml decoded-macro))
               (macro-cells (map sxml->text ((sxpath '(td)) macro-row))))
          (test-assert "Escaped special characters decoded in macro table" macro-row)
          (test-equal "Inherited+deduplicated macro target is 67.00%"
            "67.00%" (list-ref macro-cells 1))
          (test-assert "Inherited+deduplicated actual value is 670.00"
            (string-contains (list-ref macro-cells 3) "670.00")))))
    (teardown)))

(define (portfolio-optimization-test)
  (test-group-with-cleanup "portfolio-optimization"
    ;; 1. Analytical 2-asset math verification
    (let* ((cov2 #(#(0.01 0.002) #(0.002 0.04)))
           (mu2 #(0.06 0.14))
           (rf2 0.04)
           (w-mv (gnc:optimize-min-variance cov2 0.0 1.0))
           (w-sh (gnc:optimize-max-sharpe mu2 rf2 cov2 0.0 1.0))
           (w-rp (gnc:optimize-risk-parity cov2 0.0 1.0))
           (w-hrp (gnc:optimize-hrp cov2 0.0 1.0))
           (w-md (gnc:optimize-max-diversification cov2 0.0 1.0))
           (m-mv (gnc:portfolio-metrics w-mv mu2 rf2 cov2 1.0))
           (m-sh (gnc:portfolio-metrics w-sh mu2 rf2 cov2 1.0))
           (m-rp (gnc:portfolio-metrics w-rp mu2 rf2 cov2 1.0))
           (m-md (gnc:portfolio-metrics w-md mu2 rf2 cov2 1.0))
           (m-eq (gnc:portfolio-metrics #(0.5 0.5) mu2 rf2 cov2 1.0))
           (rp-rc (assoc-ref m-rp 'riskContrib)))
      (test-assert "Analytical Min Variance w1 ~= 0.8261"
        (< (abs (- (vector-ref w-mv 0) (/ 0.038 0.046))) 1e-3))
      (test-assert "Min Variance weights sum to 1"
        (< (abs (- (+ (vector-ref w-mv 0) (vector-ref w-mv 1)) 1.0)) 1e-6))
      (test-assert "Analytical Max Sharpe w1 ~= 0.3846"
        (< (abs (- (vector-ref w-sh 0) (/ 0.6 1.56))) 1e-3))
      (test-assert "Max Sharpe beats Min Variance and Equal Weight in Sharpe"
        (and (>= (assoc-ref m-sh 'sharpe) (- (assoc-ref m-mv 'sharpe) 1e-6))
             (>= (assoc-ref m-sh 'sharpe) (- (assoc-ref m-eq 'sharpe) 1e-6))))
      (test-assert "Risk Parity equalizes risk contributions (~0.5 each)"
        (and (< (abs (- (vector-ref rp-rc 0) (vector-ref rp-rc 1))) 1e-4)
             (< (abs (- (+ (vector-ref w-rp 0) (vector-ref w-rp 1)) 1.0)) 1e-6)))
      (test-assert "Analytical 2-asset HRP equals exact inverse-variance (0.80, 0.20)"
        (and (< (abs (- (vector-ref w-hrp 0) 0.80)) 1e-5)
             (< (abs (- (vector-ref w-hrp 1) 0.20)) 1e-5)
             (< (abs (- (+ (vector-ref w-hrp 0) (vector-ref w-hrp 1)) 1.0)) 1e-6)))
      (test-assert "Max Diversification beats Equal Weight & Min Variance in divRatio"
        (and (>= (assoc-ref m-md 'divRatio) (- (assoc-ref m-eq 'divRatio) 1e-6))
             (>= (assoc-ref m-md 'divRatio) (- (assoc-ref m-mv 'divRatio) 1e-6)))))

    ;; 1b. Analytical & structural HRP properties (López de Prado 2016)
    (let* (;; Diagonal covariance: HRP must reduce to exact inverse-variance weights
           (cov-diag #(#(0.01 0.0  0.0  0.0)
                       #(0.0  0.04 0.0  0.0)
                       #(0.0  0.0  0.09 0.0)
                       #(0.0  0.0  0.0  0.16)))
           (iv-raw (list (/ 1.0 0.01) (/ 1.0 0.04) (/ 1.0 0.09) (/ 1.0 0.16)))
           (iv-sum (apply + iv-raw))
           (w-diag-exp (list->vector (map (lambda (x) (/ x iv-sum)) iv-raw)))
           (w-diag-hrp (gnc:optimize-hrp cov-diag 0.0 1.0))
           ;; Correlated pair (0,1) with rho=0.95, uncorrelated (2,3), equal var=0.01
           ;; V((0,1)) = 0.00975, V((2,3)) = 0.005 -> alpha_left = 0.005 / 0.01475
           (cov-cluster #(#(0.01   0.0095 0.0    0.0)
                          #(0.0095 0.01   0.0    0.0)
                          #(0.0    0.0    0.01   0.0)
                          #(0.0    0.0    0.0    0.01)))
           (w-cl (gnc:optimize-hrp cov-cluster 0.0 1.0))
           (exp-corr (* 0.5 (/ 0.005 0.01475)))
           (exp-uncorr (* 0.5 (/ 0.00975 0.01475)))
           ;; Scrambled permutation: pair at (1,3), uncorrelated at (0,2)
           (cov-perm #(#(0.01   0.0    0.0    0.0)
                       #(0.0    0.01   0.0    0.0095)
                       #(0.0    0.0    0.01   0.0)
                       #(0.0    0.0095 0.0    0.01)))
           (w-perm (gnc:optimize-hrp cov-perm 0.0 1.0))
           ;; Odd N=3: pair (0,2) with rho=0.90, singleton 1 uncorrelated, var=0.01
           ;; Root splits (0,2) [V=0.0095] vs (1) [V=0.01] -> w[1] = 0.0095/0.0195
           (cov-odd3 #(#(0.01  0.0   0.009)
                       #(0.0   0.01  0.0)
                       #(0.009 0.0   0.01)))
           (w-odd3 (gnc:optimize-hrp cov-odd3 0.0 1.0)))
      (test-assert "4-asset diagonal HRP matches exact IVP weights"
        (every (lambda (i)
                 (< (abs (- (vector-ref w-diag-hrp i) (vector-ref w-diag-exp i))) 1e-5))
               '(0 1 2 3)))
      (test-assert "4-asset correlated-pair HRP matches closed-form tree allocation"
        (and (< (abs (- (vector-ref w-cl 0) exp-corr)) 1e-5)
             (< (abs (- (vector-ref w-cl 1) exp-corr)) 1e-5)
             (< (abs (- (vector-ref w-cl 2) exp-uncorr)) 1e-5)
             (< (abs (- (vector-ref w-cl 3) exp-uncorr)) 1e-5)))
      (test-assert "4-asset HRP is permutation-invariant across column/row shuffles"
        (and (< (abs (- (vector-ref w-perm 0) exp-uncorr)) 1e-5)
             (< (abs (- (vector-ref w-perm 2) exp-uncorr)) 1e-5)
             (< (abs (- (vector-ref w-perm 1) exp-corr)) 1e-5)
             (< (abs (- (vector-ref w-perm 3) exp-corr)) 1e-5)))
      (test-assert "3-asset odd-N HRP clusters correlated pair (0,2) and isolates singleton 1"
        (and (< (abs (- (vector-ref w-odd3 1) (/ 0.0095 0.0195))) 1e-5)
             (< (abs (- (vector-ref w-odd3 0) (* 0.5 (/ 0.01 0.0195)))) 1e-5)
             (< (abs (- (vector-ref w-odd3 2) (* 0.5 (/ 0.01 0.0195)))) 1e-5))))

    ;; 1c. Ill-conditioned 6-asset and tightly constrained 7-asset Efficient Frontier alignment tests
    (let* ((opt-mod (resolve-module '(gnucash reports portfolio-opt)))
           (compute-frontier (module-ref opt-mod 'compute-efficient-frontier))
           (frontier-return-at-vol
            (lambda (fr vol)
              (let ((m (vector-length fr)))
                (cond
                 ((= m 0) #f)
                 ((<= vol (assoc-ref (vector-ref fr 0) 'annVol))
                  (assoc-ref (vector-ref fr 0) 'annReturn))
                 ((>= vol (assoc-ref (vector-ref fr (- m 1)) 'annVol))
                  (assoc-ref (vector-ref fr (- m 1)) 'annReturn))
                 (else
                  (let loop ((i 0))
                    (let* ((p0 (vector-ref fr i))
                           (p1 (vector-ref fr (+ i 1)))
                           (x0 (assoc-ref p0 'annVol))
                           (x1 (assoc-ref p1 'annVol)))
                      (if (<= vol x1)
                          (let ((t (if (> (- x1 x0) 1e-12) (/ (- vol x0) (- x1 x0)) 0.0)))
                            (+ (assoc-ref p0 'annReturn)
                               (* t (- (assoc-ref p1 'annReturn) (assoc-ref p0 'annReturn)))))
                          (loop (+ i 1))))))))))
           (build-cov
            (lambda (vols-list corr-mat)
              (let ((vols (list->vector vols-list))
                    (n (length vols-list)))
                (list->vector
                 (map (lambda (i)
                        (list->vector
                         (map (lambda (j)
                                (* (vector-ref vols i) (vector-ref vols j)
                                   (vector-ref (vector-ref corr-mat i) j)))
                              (iota n))))
                      (iota n))))))
           ;; 6-asset ill-conditioned portfolio: Selic 0.20%, CDB 0.25% (rho=0.98) .. Crypto 75%
           (cov6 (build-cov
                  (list (/ 0.002 (sqrt 12.0)) (/ 0.0025 (sqrt 12.0)) (/ 0.08 (sqrt 12.0))
                        (/ 0.20 (sqrt 12.0)) (/ 0.16 (sqrt 12.0)) (/ 0.75 (sqrt 12.0)))
                  #(#(1.00 0.98 0.10 0.02 0.00 0.00)
                    #(0.98 1.00 0.12 0.03 0.01 0.00)
                    #(0.10 0.12 1.00 0.45 0.25 0.10)
                    #(0.02 0.03 0.45 1.00 0.50 0.25)
                    #(0.00 0.01 0.25 0.50 1.00 0.35)
                    #(0.00 0.00 0.10 0.25 0.35 1.00))))
           (mu6 (vector (/ 0.115 12.0) (/ 0.125 12.0) (/ 0.135 12.0)
                        (/ 0.14 12.0) (/ 0.20 12.0) (/ 0.55 12.0)))
           (rf6 (/ 0.115 12.0))
           (lo6 #(0.0 0.0 0.0 0.0 0.0 0.0))
           (hi6 #(1.0 1.0 1.0 1.0 1.0 1.0))
           (w6-mv (gnc:optimize-min-variance cov6 lo6 hi6))
           (w6-sh (gnc:optimize-max-sharpe mu6 rf6 cov6 lo6 hi6))
           (w6-rp (gnc:optimize-risk-parity cov6 lo6 hi6))
           (w6-hrp (gnc:optimize-hrp cov6 lo6 hi6))
           (w6-md (gnc:optimize-max-diversification cov6 lo6 hi6))
           (w6-bl (gnc:optimize-max-sharpe
                   (gnc:black-litterman-posterior mu6 rf6 cov6 #(0.2 0.2 0.2 0.2 0.15 0.05) 2.5 0.35)
                   rf6 cov6 lo6 hi6))
           (fr6 (compute-frontier mu6 cov6 lo6 hi6 12.0 rf6 w6-sh))
           (m6-mv (gnc:portfolio-metrics w6-mv mu6 rf6 cov6 12.0))
           (m6-sh (gnc:portfolio-metrics w6-sh mu6 rf6 cov6 12.0))
           ;; 7-asset tightly constrained portfolio
           (cov7 (build-cov
                  (list (/ 0.0015 (sqrt 12.0)) (/ 0.04 (sqrt 12.0)) (/ 0.11 (sqrt 12.0))
                        (/ 0.14 (sqrt 12.0)) (/ 0.22 (sqrt 12.0)) (/ 0.17 (sqrt 12.0)) (/ 0.72 (sqrt 12.0)))
                  #(#(1.00 0.15 0.05 0.05 0.02 0.00 0.00)
                    #(0.15 1.00 0.75 0.35 0.25 0.10 0.05)
                    #(0.05 0.75 1.00 0.55 0.45 0.20 0.10)
                    #(0.05 0.35 0.55 1.00 0.65 0.25 0.15)
                    #(0.02 0.25 0.45 0.65 1.00 0.45 0.25)
                    #(0.00 0.10 0.20 0.25 0.45 1.00 0.35)
                    #(0.00 0.05 0.10 0.15 0.25 0.35 1.00))))
           (mu7 (vector (/ 0.115 12.0) (/ 0.125 12.0) (/ 0.105 12.0) (/ 0.095 12.0)
                        (/ 0.100 12.0) (/ 0.220 12.0) (/ 0.580 12.0)))
           (rf7 (/ 0.115 12.0))
           (lo7 #(0.05 0.05 0.05 0.05 0.05 0.10 0.00))
           (hi7 #(0.35 0.30 0.25 0.20 0.30 0.45 0.02))
           (w7-sh (gnc:optimize-max-sharpe mu7 rf7 cov7 lo7 hi7))
           (fr7 (compute-frontier mu7 cov7 lo7 hi7 12.0 rf7 w7-sh))
           (m7-sh (gnc:portfolio-metrics w7-sh mu7 rf7 cov7 12.0)))
      (test-assert "Ill-conditioned 6-asset Min Variance converges cleanly (vol < 0.202%)"
        (< (assoc-ref m6-mv 'annVol) 0.00202))
      (test-assert "Ill-conditioned 6-asset Max Sharpe lies ON the Efficient Frontier (< 0.01%pp)"
        (< (abs (- (assoc-ref m6-sh 'annReturn)
                   (frontier-return-at-vol fr6 (assoc-ref m6-sh 'annVol))))
           1e-4))
      (test-assert "All 6-asset feasible strategies lie ON or BELOW the Efficient Frontier"
        (every (lambda (w)
                 (let ((m (gnc:portfolio-metrics w mu6 rf6 cov6 12.0)))
                   (<= (assoc-ref m 'annReturn)
                       (+ (frontier-return-at-vol fr6 (assoc-ref m 'annVol)) 1e-4))))
               (list w6-mv w6-sh w6-rp w6-hrp w6-md w6-bl)))
      (test-assert "Tightly constrained 7-asset frontier is smooth (>= 12 points)"
        (>= (vector-length fr7) 12))
      (test-assert "Tightly constrained 7-asset Max Sharpe lies ON the Efficient Frontier (< 0.01%pp)"
        (< (abs (- (assoc-ref m7-sh 'annReturn)
                   (frontier-return-at-vol fr7 (assoc-ref m7-sh 'annVol))))
           1e-4))
      (test-assert "All 7-asset constrained strategies lie ON or BELOW the Efficient Frontier"
        (every (lambda (w)
                 (let ((m (gnc:portfolio-metrics w mu7 rf7 cov7 12.0)))
                   (<= (assoc-ref m 'annReturn)
                       (+ (frontier-return-at-vol fr7 (assoc-ref m 'annVol)) 1e-4))))
               (list (gnc:optimize-min-variance cov7 lo7 hi7)
                     w7-sh
                     (gnc:optimize-risk-parity cov7 lo7 hi7)
                     (gnc:optimize-hrp cov7 lo7 hi7)
                     (gnc:optimize-max-diversification cov7 lo7 hi7)))))

    ;; 2. Box constraints [0.20, 0.60] on 3 assets
    (let* ((cov3 #(#(0.010 0.002 -0.001)
                   #(0.002 0.040  0.005)
                   #(-0.001 0.005 0.090)))
           (mu3 #(0.06 0.12 0.18))
           (rf3 0.05)
           (all-w (list (gnc:optimize-min-variance cov3 0.20 0.60)
                        (gnc:optimize-max-sharpe mu3 rf3 cov3 0.20 0.60)
                        (gnc:optimize-risk-parity cov3 0.20 0.60)
                        (gnc:optimize-hrp cov3 0.20 0.60)
                        (gnc:optimize-max-diversification cov3 0.20 0.60))))
      (for-each
       (lambda (w)
         (let ((wl (vector->list w)))
           (test-assert "Constrained weights sum to 1"
             (< (abs (- (apply + wl) 1.0)) 1e-6))
           (test-assert "Constrained weights stay within [0.20, 0.60]"
             (every (lambda (wi) (and (>= wi (- 0.20 1e-6)) (<= wi (+ 0.60 1e-6))))
                    wl))))
       all-w)

      ;; Asymmetric per-asset vector bounds
      (let* ((lo-vec #(0.10 0.25 0.05))
             (hi-vec #(0.35 0.60 0.20))
             (asym-w (list (gnc:optimize-min-variance cov3 lo-vec hi-vec)
                           (gnc:optimize-max-sharpe mu3 rf3 cov3 lo-vec hi-vec)
                           (gnc:optimize-risk-parity cov3 lo-vec hi-vec)
                           (gnc:optimize-hrp cov3 lo-vec hi-vec)
                           (gnc:optimize-max-diversification cov3 lo-vec hi-vec))))
        (for-each
         (lambda (w)
           (test-assert "Per-asset constrained weights sum to 1"
             (< (abs (- (fold + 0.0 (vector->list w)) 1.0)) 1e-6))
           (test-assert "Per-asset constrained weights obey individual [lo_i, hi_i]"
             (every (lambda (i)
                      (and (>= (vector-ref w i) (- (vector-ref lo-vec i) 1e-6))
                           (<= (vector-ref w i) (+ (vector-ref hi-vec i) 1e-6))))
                    '(0 1 2))))
         asym-w)))

    ;; 3. End-to-end GnuCash book with synthetic CDI.csv, TWR cash flows, 3 macro classes
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (brl (gnc-default-report-currency))
           (stk-comm (gnc-commodity-new book "ACAO" "B3" "ACAO" "ACAO" 100))
           (gold-comm (gnc-commodity-new book "OURO" "COMMODITY" "OURO" "OURO" 100))
           (_1 (gnc-commodity-table-insert comm-table stk-comm))
           (_2 (gnc-commodity-table-insert comm-table gold-comm))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Selicados" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Acoes"
                                  (list (cons 'type ACCT-TYPE-STOCK)
                                        (cons 'commodity stk-comm)))
                            (list "Ouro"
                                  (list (cons 'type ACCT-TYPE-STOCK)
                                        (cons 'commodity gold-comm)))
                            (list "Juros" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Dividendos" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (selic (cdr (assoc "Selicados" accounts)))
           (acoes (cdr (assoc "Acoes" accounts)))
           (ouro (cdr (assoc "Ouro" accounts)))
           (juros (cdr (assoc "Juros" accounts)))
           (divs (cdr (assoc "Dividendos" accounts)))
           (equity (cdr (assoc "Equity" accounts)))
           (pricedb (gnc-pricedb-get-db book))
           (add-price
            (lambda (comm d m y val)
              (let ((p (gnc-price-create book)))
                (gnc-price-begin-edit p)
                (gnc-price-set-commodity p comm)
                (gnc-price-set-currency p brl)
                (gnc-price-set-time64 p (gnc-dmy2time64 d m y))
                (gnc-price-set-value p (/ (inexact->exact (round (* val 100))) 100))
                (gnc-price-commit-edit p)
                (gnc-pricedb-add-price pricedb p)
                (gnc-price-unref p))))
           (tmpdir (mkdtemp "/tmp/gnc-opt-test-XXXXXX"))
           (cdi-path (string-append tmpdir "/CDI.csv"))
           (old-env (getenv "GNC_BENCHMARK_CACHE_DIR")))

      (dynamic-wind
        (lambda () (setenv "GNC_BENCHMARK_CACHE_DIR" tmpdir))
        (lambda ()
          ;; Write synthetic daily CDI (~0.04% per day => ~0.84%/month => ~10.5% p.a.)
          (call-with-output-file cdi-path
            (lambda (port)
              (display "# fetched: 2024-12-01..2025-07-10\n" port)
              (display "date,value\n" port)
              (for-each
               (lambda (m)
                 (for-each
                  (lambda (d)
                    (format port "2025-~2,'0d-~2,'0d,0.04\n" m d))
                  '(2 3 4 5 6 8 9 10 11 12 14 15 16 17 18 20 21 22 23 25 27)))
               '(1 2 3 4 5 6))))

          ;; Initial capital on Jan 02, 2025 (from=BRL, to=shares @ 10.00/share)
          (env-transfer env 02 01 2025 equity selic 1000)
          (env-transfer-foreign env 02 01 2025 equity acoes 1000 100)
          (env-transfer-foreign env 02 01 2025 equity ouro 1000 100)

          ;; Initial prices
          (add-price stk-comm 02 01 2025 10.0)
          (add-price gold-comm 02 01 2025 10.0)

          ;; Monthly Selic interest + negatively correlated Acoes / Ouro price moves
          ;; Month 1 (Jan): Selic +0.9%, Acoes +8%, Ouro -4%
          (env-transfer env 25 01 2025 juros selic 9)
          (add-price stk-comm 29 01 2025 10.80)
          (add-price gold-comm 29 01 2025 9.60)
          ;; Month 2 (Feb): Selic +0.85%, Acoes -5%, Ouro +6%
          (env-transfer env 25 02 2025 juros selic 9)
          (add-price stk-comm 26 02 2025 10.26)
          (add-price gold-comm 26 02 2025 10.18)
          ;; Month 3 (Mar): external deposit to Acoes (50 shares @ 10.26 = 513 BRL; TWR must ignore it!) + dividend + Selic +0.9%, Acoes +7%, Ouro -3%
          (env-transfer-foreign env 10 03 2025 equity acoes 513 50)
          (env-transfer env 20 03 2025 divs selic 20)
          (env-transfer env 25 03 2025 juros selic 9)
          (add-price stk-comm 29 03 2025 10.98)
          (add-price gold-comm 29 03 2025 9.87)
          ;; Month 4 (Apr): Selic +0.9%, Acoes +4%, Ouro +1%
          (env-transfer env 25 04 2025 juros selic 9)
          (add-price stk-comm 29 04 2025 11.42)
          (add-price gold-comm 29 04 2025 9.97)
          ;; Month 5 (May): Selic +0.9%, Acoes -2%, Ouro +5%
          (env-transfer env 25 05 2025 juros selic 9)
          (add-price stk-comm 29 05 2025 11.19)
          (add-price gold-comm 29 05 2025 10.47)
          ;; Month 6 (Jun): Selic +0.9%, Acoes +6%, Ouro -2%
          (env-transfer env 25 06 2025 juros selic 9)
          (add-price stk-comm 29 06 2025 11.86)
          (add-price gold-comm 29 06 2025 10.26)

          (let ((options (gnc:make-report-options asset-allocation-uuid))
                (alloc-val
                 (alloc-spec (format #f "~a=|Selicados" (gncAccountGetGUID selic))
                             (format #f "~a=|Acoes" (gncAccountGetGUID acoes))
                             (format #f "~a=|Ouro" (gncAccountGetGUID ouro)))))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 02 01 2025)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 30 06 2025)))
            (set-option! options "General" "Step Size" 'MonthDelta)
            (set-option! options "General" "Price Source" 'pricedb-before)
            (set-option! options "Allocation" "Target Allocations" alloc-val)
            (set-option! options "Macro Classes" "Macro Classes"
                         "Selicados=40.00;Acoes=40.00;Ouro=20.00")
            (let* ((html (gnc:options->render asset-allocation-uuid options
                                              "test-asset-allocation" "opt-cdi"))
                   (sxml (gnc:options->sxml asset-allocation-uuid options
                                            "test-asset-allocation" "opt-cdi"
                                            #:strip-tag "script"))
                   (sxml-text (sxml->text sxml))
                   (opt-data (extract-opt-data-json html))
                   (strategies (vector->list (assoc-ref opt-data "strategies")))
                   (find-strat (lambda (k)
                                 (find (lambda (s) (equal? (assoc-ref s "key") k))
                                       strategies)))
                   (st-mv (find-strat "min-variance"))
                   (st-sh (find-strat "max-sharpe"))
                   (st-rp (find-strat "risk-parity"))
                   (st-hrp (find-strat "hrp"))
                   (st-md (find-strat "max-div"))
                   (st-bl (find-strat "black-litterman"))
                   (st-eq (find-strat "equal-weight"))
                   (template (gnc:find-report-template asset-allocation-uuid))
                   (report-id (gnc:make-report asset-allocation-uuid options))
                   (report-obj (gnc-report-find report-id))
                   (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
                   (csv (gnc:html-document-export-string doc)))
              (test-assert "Optimization XHTML parses cleanly" sxml)
              (test-assert "assetAllocOptData JSON is present" opt-data)
              (test-equal "Uses CDI benchmark as risk-free source"
                "cdi" (assoc-ref opt-data "rfSource"))
              (test-assert "CDI annualized rate > 5%"
                (> (assoc-ref opt-data "rfAnnual") 0.05))
              (test-equal "Computes all 8 optimization strategies (including Brazil Tail-Risk Hedge)"
                8 (length strategies))
              (test-assert "HRP strategy is present" (and st-hrp #t))
              (test-assert "Black-Litterman strategy is present" (and st-bl #t))
              (test-assert "Brazil Tail-Risk Hedge strategy is present" (and (find-strat "brazil-tail-hedge") #t))
              (test-assert "HTML includes optHRP, contribution hrp, brazil-tail-hedge dropdown, and frontier click selection UI"
                (and (string-contains html "function optHRP")
                     (string-contains html "<option value='hrp'")
                     (string-contains html "<option value='brazil-tail-hedge'")
                     (string-contains html "assetAllocTableData")
                     (string-contains html "aa-opt-strategies-updated")
                     (string-contains html "frontier-sel-bar")
                     (string-contains html "findClickedFrontierIndex")
                     (not (find-strat "frontier-point"))
                     (string-contains html "<option value='configured' selected='selected'>Configured Targets</option>")))
              (test-assert "Frontier curve has >= 2 points"
                (>= (vector-length (assoc-ref opt-data "frontier")) 2))
              (for-each
               (lambda (st)
                 (let ((wl (vector->list (assoc-ref st "weights"))))
                   (test-assert (format #f "~a weights sum to 1.0" (assoc-ref st "key"))
                     (< (abs (- (apply + wl) 1.0)) 1e-5))))
               strategies)
              (test-assert "Min Variance has <= volatility than Equal Weight"
                (<= (assoc-ref st-mv "annVol") (+ (assoc-ref st-eq "annVol") 1e-5)))
              (test-assert "Max Sharpe beats Equal Weight and Min Variance in Sharpe"
                (and (>= (assoc-ref st-sh "sharpe") (- (assoc-ref st-eq "sharpe") 1e-5))
                     (>= (assoc-ref st-sh "sharpe") (- (assoc-ref st-mv "sharpe") 1e-5))))
              (test-assert "Optimization tables appear in SXML"
                (and (string-contains sxml-text "Macro Class Portfolio Optimization")
                     (string-contains sxml-text "Risk Contribution (% of Portfolio Variance)")
                     (string-contains sxml-text "Min Variance")
                     (string-contains sxml-text "Max Sharpe (CDI)")
                     (string-contains sxml-text "Black-Litterman (Target Prior)")
                     (string-contains sxml-text "Risk Parity (ERC)")
                     (string-contains sxml-text "Hierarchical Risk Parity (HRP)")
                     (string-contains sxml-text "Sharpe Ratio (vs CDI)")
                     (string-contains sxml-text "Corr: Acoes")))
              (test-assert "Risk Contribution table shows ~33.33% for Risk Parity column"
                (let* ((rtbls ((sxpath '(// table)) sxml))
                       (risk-tbl
                        (find (lambda (tbl)
                                (let* ((attrs (assq '@ (cdr tbl)))
                                       (id-e (and attrs (assq 'id (cdr attrs)))))
                                  (and id-e (string-contains (cadr id-e) "-risk-tbl"))))
                              rtbls))
                       (r-rows (and risk-tbl ((sxpath '(tbody tr)) risk-tbl))))
                  (and risk-tbl
                       (>= (length r-rows) 3)
                       ;; Column 0: Macro, 1: CurTgt, 2: CurAct, 3: MinVar, 4: MaxSharpe, 5: RiskParity
                       (every (lambda (i)
                                (let* ((cells (map sxml->text ((sxpath '(td)) (list-ref r-rows i))))
                                       (rp-str (string-trim-both (list-ref cells 5)))
                                       (rp-num (string->number (string-trim-right rp-str #\%))))
                                  (and rp-num (< (abs (- rp-num 33.33)) 0.1))))
                              '(0 1 2)))))
              (test-assert "Acoes/Ouro historical correlation is negative in table"
                (let* ((ouro-corr-row
                        (find (lambda (row)
                                (and (pair? row)
                                     (eq? (car row) 'tr)
                                     (let ((cells ((sxpath '(td)) row)))
                                       (and (= (length cells) 7)
                                            (string-contains (sxml->text (car cells)) "Ouro")))))
                              (reverse ((sxpath '(// table tbody tr)) sxml))))
                       (ouro-cells (and ouro-corr-row
                                        (map sxml->text ((sxpath '(td)) ouro-corr-row))))
                       ;; Columns: Macro Class, Return, Vol, Sharpe, Corr:Selicados, Corr:Acoes, Corr:Ouro
                       (corr-acoes (and ouro-cells (string->number (string-trim-both (list-ref ouro-cells 5)))))
                       (corr-self (and ouro-cells (string->number (string-trim-both (list-ref ouro-cells 6))))))
                  (and corr-acoes corr-self
                       (< corr-acoes 0.0)
                       (< (abs (- corr-self 1.0)) 1e-3))))
              (test-assert "CSV export includes Macro Class Optimization & Risk Contribution sections"
                (and (string? csv)
                     (string-contains csv "Macro Class Optimization")
                     (string-contains csv "Risk Contribution (% of Variance)")
                     (string-contains csv "Max Sharpe (CDI) (%)")
                     (string-contains csv "Hierarchical Risk Parity (HRP) (%)")
                     (string-contains csv "Black-Litterman (Target Prior) (%)")
                     (string-contains csv "Sharpe Ratio (vs CDI)"))))

            ;; Edge case: high fallback Rf (40%) when CDI cache is removed -> negativeExcess=#t, fallback source
            (when (file-exists? cdi-path) (delete-file cdi-path))
            (set-option! options "Optimization" "Fallback Risk-Free Rate (% p.a.)" 40.0)
            (let* ((html-fb (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "opt-fallback"))
                   (sxml-fb (gnc:options->sxml asset-allocation-uuid options
                                               "test-asset-allocation" "opt-fallback"
                                               #:strip-tag "script"))
                   (opt-fb (extract-opt-data-json html-fb)))
              (test-assert "Missing CDI falls back cleanly"
                (and opt-fb
                     (equal? (assoc-ref opt-fb "rfSource") "fallback")
                     (< (abs (- (assoc-ref opt-fb "rfAnnual") 0.40)) 1e-4)
                     (string-contains (sxml->text sxml-fb) "Fetch / Update CDI"))))

            ;; Edge case: disabling Show macro class optimization omits assetAllocOptData
            (set-option! options "Display" "Show macro class optimization" #f)
            (let ((html-off (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "opt-disabled")))
              (test-assert "Disabling Show macro class optimization omits opt JSON"
                (not (extract-opt-data-json html-off))))

            ;; 4. Per-macro Name=target|min|max option persistence & constraints
            (set-option! options "Display" "Show macro class optimization" #t)
            (set-option! options "Optimization" "Minimum Weight per Macro Class (%)" 0.0)
            (set-option! options "Optimization" "Maximum Weight per Macro Class (%)" 100.0)
            (set-option! options "Optimization" "Fallback Risk-Free Rate (% p.a.)" 10.5)
            (set-option! options "Macro Classes" "Macro Classes"
                         "Selicados=40.00|10.00|30.00;Acoes=40.00|35.00|70.00;Ouro=20.00||25.00")
            (let* ((html-pm (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "opt-per-macro"))
                   (sxml-pm (gnc:options->sxml asset-allocation-uuid options
                                               "test-asset-allocation" "opt-per-macro"
                                               #:strip-tag "script"))
                   (opt-pm (extract-opt-data-json html-pm))
                   (min-ws (vector->list (assoc-ref opt-pm "minWeights")))
                   (max-ws (vector->list (assoc-ref opt-pm "maxWeights")))
                   (pm-strats (vector->list (assoc-ref opt-pm "strategies"))))
              (test-assert "Per-macro constraints XHTML parses cleanly" sxml-pm)
              (test-assert "HTML renders interactive per-macro <input> controls"
                (= 6 (length ((sxpath '(// (input (@ (equal? (class "aa-bound-input")))))) sxml-pm))))
              (test-assert "Per-macro minWeights decoded accurately"
                (and (< (abs (- (list-ref min-ws 0) 0.10)) 1e-6)
                     (< (abs (- (list-ref min-ws 1) 0.35)) 1e-6)
                     (< (abs (- (list-ref min-ws 2) 0.00)) 1e-6)))
              (test-assert "Per-macro maxWeights decoded accurately"
                (and (< (abs (- (list-ref max-ws 0) 0.30)) 1e-6)
                     (< (abs (- (list-ref max-ws 1) 0.70)) 1e-6)
                     (< (abs (- (list-ref max-ws 2) 0.25)) 1e-6)))
              (for-each
               (lambda (st)
                 (unless (equal? (assoc-ref st "key") "equal-weight")
                   (let ((ws (vector->list (assoc-ref st "weights"))))
                     (test-assert (format #f "~a respects per-macro bounds" (assoc-ref st "key"))
                       (and (< (abs (- (fold + 0.0 ws) 1.0)) 1e-5)
                            (every (lambda (i)
                                     (and (>= (list-ref ws i) (- (list-ref min-ws i) 1e-5))
                                          (<= (list-ref ws i) (+ (list-ref max-ws i) 1e-5))))
                                   '(0 1 2)))))))
               pm-strats))

            ;; 5. Interactive Frontier Point selection persistence & target dropdown fallback
            (set-option! options "Macro Classes" "Macro Classes"
                         "Selicados=40.00;Acoes=40.00;Ouro=20.00")
            (set-option! options "Optimization" "Selected Frontier Point" "")
            (set-option! options "Allocation" "Allocation Table Target Source" 'frontier-point)
            (let* ((html-empty-sf (gnc:options->render asset-allocation-uuid options
                                                        "test-asset-allocation" "opt-sf-empty"))
                   (sxml-empty-sf (gnc:options->sxml asset-allocation-uuid options
                                                     "test-asset-allocation" "opt-sf-empty"
                                                     #:strip-tag "script")))
              (test-assert "Empty Selected Frontier Point falls back cleanly with valid XHTML"
                (and sxml-empty-sf
                     (string-contains html-empty-sf "<option value='configured' selected='selected'>Configured Targets</option>"))))

            (set-option! options "Optimization" "Selected Frontier Point"
                         "Selicados=0.300000;Acoes=0.500000;Ouro=0.200000")
            (set-option! options "Allocation" "Allocation Table Target Source" 'frontier-point)
            (set-option! options "Allocation" "Contribution Target Source" 'frontier-point)
            (let* ((rep-sf-id (gnc:make-report asset-allocation-uuid options))
                   (rep-sf-obj (gnc-report-find rep-sf-id))
                   (serialized-sf (gnc:report-serialize rep-sf-obj))
                   (html-sf (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "opt-sf-active"))
                   (sxml-sf (gnc:options->sxml asset-allocation-uuid options
                                               "test-asset-allocation" "opt-sf-active"
                                               #:strip-tag "script"))
                   (opt-sf (extract-opt-data-json html-sf))
                   (sf-strats (vector->list (assoc-ref opt-sf "strategies")))
                   (sf-entry (find (lambda (s) (equal? (assoc-ref s "key") "frontier-point"))
                                   sf-strats))
                   (sf-weights (and sf-entry (vector->list (assoc-ref sf-entry "weights"))))
                   (sf-rc (and sf-entry (vector->list (assoc-ref sf-entry "riskContrib"))))
                   (tpl-sf (gnc:find-report-template asset-allocation-uuid))
                   (doc-sf ((gnc:report-template-export-thunk tpl-sf) rep-sf-obj 'csv))
                   (csv-sf (gnc:html-document-export-string doc-sf))
                   (sxml-sf-text (sxml->text sxml-sf))
                   (sel-tag "<option value='frontier-point' selected='selected'>Selected Frontier</option>")
                   (first-sel (string-contains html-sf sel-tag))
                   (second-sel (and first-sel
                                    (string-contains html-sf sel-tag (+ first-sel 1)))))
              (test-assert "Selected Frontier Point option persists through report serialization"
                (and (string? serialized-sf)
                     (string-contains serialized-sf "Selected Frontier Point")
                     (string-contains serialized-sf "Selicados=0.300000;Acoes=0.500000;Ouro=0.200000")
                     (string-contains serialized-sf "frontier-point")))
              (test-assert "Persisted Selected Frontier XHTML parses cleanly" sxml-sf)
              (test-equal "Persisted Selected Frontier adds 9th strategy (alongside Brazil Tail-Risk Hedge)" 9 (length sf-strats))
              (test-assert "Persisted frontier-point strategy has expected weights and riskContrib"
                (and sf-entry
                     (equal? (assoc-ref sf-entry "label") "Selected Frontier")
                     (= (length sf-weights) 3)
                     (< (abs (- (list-ref sf-weights 0) 0.3)) 1e-5)
                     (< (abs (- (list-ref sf-weights 1) 0.5)) 1e-5)
                     (< (abs (- (list-ref sf-weights 2) 0.2)) 1e-5)
                     (= (length sf-rc) 3)
                     (< (abs (- (fold + 0.0 sf-rc) 1.0)) 1e-5)))
              (test-assert "Selected Frontier appears in strategy table, risk table, dropdowns, and CSV"
                (and (string-contains sxml-sf-text "Selected Frontier")
                     first-sel
                     second-sel
                     (string-contains sxml-sf-text "30.00%")
                     (string-contains sxml-sf-text "50.00%")
                     (string-contains csv-sf "Selected Frontier (%)"))))

            ;; 6. Selecting Brazil Tail-Risk Hedge as Allocation & Contribution Target Source
            (set-option! options "Allocation" "Allocation Table Target Source" 'brazil-tail-hedge)
            (set-option! options "Allocation" "Contribution Target Source" 'brazil-tail-hedge)
            (let* ((rep-bh-id (gnc:make-report asset-allocation-uuid options))
                   (rep-bh-obj (gnc-report-find rep-bh-id))
                   (html-bh (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "opt-br-hedge"))
                   (sxml-bh (gnc:options->sxml asset-allocation-uuid options
                                               "test-asset-allocation" "opt-br-hedge"
                                               #:strip-tag "script"))
                   (tpl-bh (gnc:find-report-template asset-allocation-uuid))
                   (doc-bh ((gnc:report-template-export-thunk tpl-bh) rep-bh-obj 'csv))
                   (csv-bh (gnc:html-document-export-string doc-bh))
                   (bh-tag "<option value='brazil-tail-hedge' selected='selected'>Brazil Tail-Risk Hedge</option>")
                   (bh-first (string-contains html-bh bh-tag))
                   (bh-second (and bh-first (string-contains html-bh bh-tag (+ bh-first 1)))))
              (test-assert "Brazil Tail-Risk Hedge target selection renders valid XHTML, selects both dropdowns, and exports CSV"
                (and sxml-bh
                     bh-first
                     bh-second
                     (string-contains (sxml->text sxml-bh) "Brazil Tail-Risk Hedge")
                     (string-contains csv-bh "Brazil Tail-Risk Hedge (%)"))))))
        (lambda ()
          (when (file-exists? cdi-path) (delete-file cdi-path))
          (when (file-exists? tmpdir) (rmdir tmpdir))
          (if old-env
              (setenv "GNC_BENCHMARK_CACHE_DIR" old-env)
              (unsetenv "GNC_BENCHMARK_CACHE_DIR")))))
    (teardown)))

(define (contribution-allocator-test)
  (test-group-with-cleanup "contribution-allocator"
    ;; 1. Unit tests on buy-only contribution allocation strategies
    (let* ((v #(6000.0 2700.0 1300.0))
           (t #(0.50 0.30 0.20))
           (c-exact (gnc:contribution-exact-rebalance-cash v t))
           (res-wf-rel (gnc:allocate-contribution 'waterfill-relative v t 1000.0 #f 12.0))
           (res-wf-l2 (gnc:allocate-contribution 'waterfill-l2 v t 1000.0 #f 12.0))
           (res-prop (gnc:allocate-contribution 'proportional v t 1000.0 #f 12.0))
           (a-rel (assoc-ref res-wf-rel 'amounts))
           (a-l2 (assoc-ref res-wf-l2 'amounts))
           (a-prop (assoc-ref res-prop 'amounts)))
      (test-assert "Exact rebalance cash == 2000.0"
        (< (abs (- c-exact 2000.0)) 1e-6))
      (test-assert "Relative Water-Filling allocates (0, 300, 700)"
        (and (< (abs (- (vector-ref a-rel 0) 0.0)) 1e-4)
             (< (abs (- (vector-ref a-rel 1) 300.0)) 1e-4)
             (< (abs (- (vector-ref a-rel 2) 700.0)) 1e-4)))
      (test-assert "Absolute L2 Water-Filling allocates (0, 350, 650)"
        (and (< (abs (- (vector-ref a-l2 0) 0.0)) 1e-4)
             (< (abs (- (vector-ref a-l2 1) 350.0)) 1e-4)
             (< (abs (- (vector-ref a-l2 2) 650.0)) 1e-4)))
      (test-assert "Proportional allocates (0, 400, 600)"
        (and (< (abs (- (vector-ref a-prop 0) 0.0)) 1e-4)
             (< (abs (- (vector-ref a-prop 1) 400.0)) 1e-4)
             (< (abs (- (vector-ref a-prop 2) 600.0)) 1e-4)))
      (test-assert "Relative Water-Filling beats Proportional in Max Rel Shortfall & Chi2"
        (let ((rel-after (assoc-ref res-wf-rel 'afterMetrics))
              (prop-after (assoc-ref res-prop 'afterMetrics)))
          (and (< (assoc-ref rel-after 'maxRelShortfall)
                  (assoc-ref prop-after 'maxRelShortfall))
               (< (assoc-ref rel-after 'chi2)
                  (assoc-ref prop-after 'chi2)))))
      (test-assert "L2 Water-Filling achieves strictly lower RMSE than Relative WF and Proportional"
        (let ((l2-rmse (assoc-ref (assoc-ref res-wf-l2 'afterMetrics) 'rmse))
              (rel-rmse (assoc-ref (assoc-ref res-wf-rel 'afterMetrics) 'rmse))
              (prop-rmse (assoc-ref (assoc-ref res-prop 'afterMetrics) 'rmse)))
          (and (< l2-rmse rel-rmse)
               (< l2-rmse prop-rmse))))

      ;; Full rebalance with C = 2000.0 brings all funded classes to exact targets
      (for-each
       (lambda (strat)
         (let* ((res (gnc:allocate-contribution strat v t 2000.0 #f 12.0))
                (amts (assoc-ref res 'amounts))
                (after (assoc-ref res 'afterMetrics)))
           (test-assert (format #f "~a exact rebalance allocates (0, 900, 1100)" strat)
             (and (< (abs (- (vector-ref amts 0) 0.0)) 1e-4)
                  (< (abs (- (vector-ref amts 1) 900.0)) 1e-4)
                  (< (abs (- (vector-ref amts 2) 1100.0)) 1e-4)
                  (< (assoc-ref after 'rmse) 1e-6)))))
       '(waterfill-relative waterfill-l2 proportional)))

    ;; 1b. Minimum Order pruning & 2-level sub-account allocation unit tests
    (let* ((v #(6000.0 2700.0 1300.0))
           (t #(0.50 0.30 0.20))
           (res-min (gnc:allocate-contribution-with-min-order 'waterfill-relative v t 1000.0 400.0 #f 12.0))
           (amts-min (assoc-ref res-min 'amounts))
           (res-tiny (gnc:allocate-contribution-with-min-order 'waterfill-relative v t 200.0 400.0 #f 12.0))
           (amts-tiny (assoc-ref res-tiny 'amounts))
           (sub-amts (gnc:allocate-sub-accounts 'waterfill-relative #(2700.0 1300.0) #(0.60 0.40) 500.0 0.0)))
      (test-assert "Min order 400 prunes 300 order and consolidates 1000 into most underweight class"
        (and (< (abs (vector-ref amts-min 0)) 1e-4)
             (< (abs (vector-ref amts-min 1)) 1e-4)
             (< (abs (- (vector-ref amts-min 2) 1000.0)) 1e-4)))
      (test-assert "Cash < min order (200 < 400) goes 100% to most underweight class"
        (and (< (abs (vector-ref amts-tiny 0)) 1e-4)
             (< (abs (vector-ref amts-tiny 1)) 1e-4)
             (< (abs (- (vector-ref amts-tiny 2) 200.0)) 1e-4)))
      (test-assert "2-level sub-account waterfill distributes 500 accurately across sub-accounts"
        (and (< (abs (- (+ (vector-ref sub-amts 0) (vector-ref sub-amts 1)) 500.0)) 1e-4)
             (> (vector-ref sub-amts 1) (vector-ref sub-amts 0)))))

    ;; 2. Min Active Risk prefers high-volatility underweight class
    (let* ((v-ar #(5500.0 2250.0 2250.0))
           (t-ar #(0.50 0.25 0.25))
           (cov-ar #(#(0.0001 0.0    0.0)
                     #(0.0    0.0900 0.0)
                     #(0.0    0.0    0.0025)))
           (res-ar (gnc:allocate-contribution 'min-active-risk v-ar t-ar 400.0 cov-ar 1.0))
           (res-l2 (gnc:allocate-contribution 'waterfill-l2 v-ar t-ar 400.0 cov-ar 1.0))
           (res-pr (gnc:allocate-contribution 'proportional v-ar t-ar 400.0 cov-ar 1.0))
           (amts-ar (assoc-ref res-ar 'amounts))
           (ar-risk (assoc-ref (assoc-ref res-ar 'afterMetrics) 'activeRiskAnn))
           (l2-risk (assoc-ref (assoc-ref res-l2 'afterMetrics) 'activeRiskAnn))
           (pr-risk (assoc-ref (assoc-ref res-pr 'afterMetrics) 'activeRiskAnn)))
      (test-assert "Min Active Risk sums to 400 and stays non-negative"
        (and (< (abs (- (+ (vector-ref amts-ar 0)
                           (vector-ref amts-ar 1)
                           (vector-ref amts-ar 2))
                        400.0))
                1e-4)
             (every (lambda (x) (>= x -1e-6)) (vector->list amts-ar))))
      (test-assert "Min Active Risk allocates strictly more to higher-vol class 1 than class 2"
        (> (vector-ref amts-ar 1) (+ (vector-ref amts-ar 2) 100.0)))
      (test-assert "Min Active Risk achieves strictly lower active risk than L2 & Proportional"
        (and (< ar-risk l2-risk)
             (< ar-risk pr-risk))))

    ;; 3. Edge cases: zero cash, zero-target class, negative balance
    (let* ((a-zero (gnc:allocate-contribution-waterfill-relative #(6000.0 2700.0 1300.0) #(0.50 0.30 0.20) 0.0))
           (a-ztarget (gnc:allocate-contribution-waterfill-relative #(1000.0 2000.0 2000.0) #(0.0 0.5 0.5) 500.0))
           (a-neg (gnc:allocate-contribution-waterfill-relative #(5000.0 -200.0 3000.0) #(0.5 0.2 0.3) 1000.0)))
      (test-assert "Zero cash returns all zeros"
        (every (lambda (x) (< (abs x) 1e-9)) (vector->list a-zero)))
      (test-assert "0% target class receives 0.0 contribution"
        (and (< (abs (vector-ref a-ztarget 0)) 1e-9)
             (< (abs (- (+ (vector-ref a-ztarget 1) (vector-ref a-ztarget 2)) 500.0)) 1e-6)))
      (test-assert "Negative balance class handled safely and sums to cash"
        (and (> (vector-ref a-neg 1) 0.0)
             (every (lambda (x) (and (finite? x) (>= x -1e-9))) (vector->list a-neg))
             (< (abs (- (apply + (vector->list a-neg)) 1000.0)) 1e-6))))

    ;; 4. End-to-end report rendering & CSV export test
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "RendaFixa")
                            (list "AcoesBR")
                            (list "Internacional")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (rf (cdr (assoc "RendaFixa" accounts)))
           (ac (cdr (assoc "AcoesBR" accounts)))
           (intl (cdr (assoc "Internacional" accounts)))
           (eq-acct (cdr (assoc "Equity" accounts))))
      (env-transfer env 02 01 2025 eq-acct rf 6000)
      (env-transfer env 02 01 2025 eq-acct ac 2700)
      (env-transfer env 02 01 2025 eq-acct intl 1300)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (format #f "~a=50.00|Renda Fixa" (gncAccountGetGUID rf))
                                 (format #f "~a=30.00|Acoes BR" (gncAccountGetGUID ac))
                                 (format #f "~a=20.00|Internacional" (gncAccountGetGUID intl))))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Renda Fixa=50.00;Acoes BR=30.00;Internacional=20.00")
        (set-option! options "Display" "Show macro class optimization" #f)
        (set-option! options "Allocation" "Contribution Cash Amount" 1000.0)
        (set-option! options "Allocation" "Contribution Strategy" 'waterfill-relative)

        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "contrib-plan"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "contrib-plan"
                                        #:strip-tag "script"))
               (sxml-text (sxml->text sxml))
               (contrib-data (extract-contrib-data-json html))
               (rf-row (find-table-row sxml "Renda Fixa"))
               (rf-cells (and rf-row (map sxml->text ((sxpath '(td)) rf-row))))
               (intl-row (find-table-row sxml "Internacional"))
               (intl-cells (and intl-row (map sxml->text ((sxpath '(td)) intl-row))))
               (template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "Contribution planner XHTML parses cleanly" sxml)
          (test-assert "assetAllocContribData JSON is present" contrib-data)
          (test-assert "JSON initialCash matches 1000.0 and initialMinOrder is 0.0"
            (and (< (abs (- (assoc-ref contrib-data "initialCash") 1000.0)) 1e-6)
                 (< (abs (assoc-ref contrib-data "initialMinOrder")) 1e-6)))
          (test-assert "HTML includes Contribution Planner, Min Order input, Band inputs, and OOB button"
            (and (string-contains sxml-text "Macro Class Contribution Planner")
                 (= 1 (length ((sxpath '(// (input (@ (equal? (class "aa-contrib-cash-input")))))) sxml)))
                 (= 1 (length ((sxpath '(// (input (@ (equal? (class "aa-contrib-min-input")))))) sxml)))
                 (= 2 (length ((sxpath '(// (input (@ (equal? (class "aa-band-input")))))) sxml)))
                 (string-contains sxml-text "Out of Band (2)")))
          (test-assert "Rebalance Band Status column flags Renda Fixa Over and Internacional Under"
            (and rf-cells intl-cells
                 (string-contains (list-ref rf-cells 8) "Over")
                 (string-contains (list-ref intl-cells 8) "Under")))
          (test-assert "Rendered summary reflects exact rebalance cash 2000"
            (string-contains sxml-text "2,000.00"))
          (test-assert "CSV export includes Macro Class Contribution Plan"
            (and (string? csv)
                 (string-contains csv "Macro Class Contribution Plan (waterfill-relative)")
                 (string-contains csv "300.")
                 (string-contains csv "700."))))

        ;; 4b. Multi-account macro with Min Order = 400 -> 2-level sub-account orders & CSV sub-lines
        (let* ((env2 (create-test-env))
               (book2 (gnc-get-current-book))
               (accts2 (env-create-account-structure-alist
                        env2
                        (list "Root"
                              (list (cons 'type ACCT-TYPE-ASSET))
                              (list "RF_A")
                              (list "RF_B")
                              (list "Acoes")
                              (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
               (rfa (cdr (assoc "RF_A" accts2)))
               (rfb (cdr (assoc "RF_B" accts2)))
               (aco (cdr (assoc "Acoes" accts2)))
               (eq2 (cdr (assoc "Equity" accts2))))
          (env-transfer env2 02 01 2025 eq2 rfa 1500)
          (env-transfer env2 02 01 2025 eq2 rfb 500)
          (env-transfer env2 02 01 2025 eq2 aco 8000)
          (let ((opts2 (gnc:make-report-options asset-allocation-uuid)))
            (set-option! opts2 "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            (set-option! opts2 "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 31 03 2025)))
            (set-option! opts2 "Allocation" "Target Allocations"
                         (alloc-spec (alloc-macro-pair rfa 30.0 "Renda Fixa")
                                     (alloc-macro-pair rfb 20.0 "Renda Fixa")
                                     (alloc-macro-pair aco 50.0 "Renda Variavel")))
            (set-option! opts2 "Macro Classes" "Macro Classes"
                         "Renda Fixa=50.00;Renda Variavel=50.00")
            (set-option! opts2 "Display" "Show macro class optimization" #f)
            (set-option! opts2 "Allocation" "Contribution Cash Amount" 1000.0)
            (set-option! opts2 "Allocation" "Contribution Minimum Order" 200.0)
            (let* ((html2 (gnc:options->render asset-allocation-uuid opts2
                                               "test-asset-allocation" "contrib-sub"))
                   (sxml2 (gnc:options->sxml asset-allocation-uuid opts2
                                             "test-asset-allocation" "contrib-sub"
                                             #:strip-tag "script"))
                   (cdata2 (extract-contrib-data-json html2))
                   (subs-rf (vector->list (vector-ref (assoc-ref cdata2 "subAccounts") 0)))
                   (template (gnc:find-report-template asset-allocation-uuid))
                   (rid2 (gnc:make-report asset-allocation-uuid opts2))
                   (robj2 (gnc-report-find rid2))
                   (doc2 ((gnc:report-template-export-thunk template) robj2 'csv))
                   (csv2 (gnc:html-document-export-string doc2)))
              (test-assert "2-level contribution planner XHTML parses cleanly" sxml2)
              (test-assert "2-level subAccounts populated with 2 Renda Fixa sub-accounts"
                (and cdata2
                     (= 2 (length subs-rf))
                     (< (abs (- (+ (assoc-ref (car subs-rf) "amount")
                                   (assoc-ref (cadr subs-rf) "amount"))
                                1000.0))
                        1e-4)))
              (test-assert "HTML renders Expand Sub-Orders button and aa-contrib-sub rows"
                (and (string-contains (sxml->text sxml2) "Expand Sub-Orders")
                     (= 3 (length ((sxpath '(// (tr (@ (equal? (class "aa-contrib-sub")))))) sxml2)))))
              (test-assert "CSV export includes 2-level sub-account lines"
                (and (string? csv2)
                     (string-contains csv2 (string-append "  -> " (gnc-account-get-full-name rfa)))
                     (string-contains csv2 (string-append "  -> " (gnc-account-get-full-name rfb))))))))

        ;; Zero cash: widget still renders cleanly, CSV omits Contribution Plan
        (set-option! options "Allocation" "Contribution Cash Amount" 0.0)
        (let* ((html-z (gnc:options->render asset-allocation-uuid options
                                            "test-asset-allocation" "contrib-zero"))
               (sxml-z (gnc:options->sxml asset-allocation-uuid options
                                          "test-asset-allocation" "contrib-zero"
                                          #:strip-tag "script"))
               (contrib-z (extract-contrib-data-json html-z))
               (template (gnc:find-report-template asset-allocation-uuid))
               (rid-z (gnc:make-report asset-allocation-uuid options))
               (robj-z (gnc-report-find rid-z))
               (doc-z ((gnc:report-template-export-thunk template) robj-z 'csv))
               (csv-z (gnc:html-document-export-string doc-z)))
          (test-assert "Zero cash contribution planner XHTML parses cleanly" sxml-z)
          (test-assert "Zero cash contribution JSON present with 0.0"
            (and contrib-z (< (abs (assoc-ref contrib-z "initialCash")) 1e-6)))
          (test-assert "Zero cash CSV omits contribution section"
            (not (string-contains csv-z "Macro Class Contribution Plan"))))

        ;; Disabling Show contribution allocator omits assetAllocContribData
        (set-option! options "Allocation" "Contribution Cash Amount" 1000.0)
        (set-option! options "Display" "Show contribution allocator" #f)
        (let ((html-off (gnc:options->render asset-allocation-uuid options
                                             "test-asset-allocation" "contrib-off")))
          (test-assert "Disabling Show contribution allocator omits contrib JSON"
            (not (extract-contrib-data-json html-off))))))
    (teardown)))

(define (phase4-robust-opt-and-drift-test)
  (test-group-with-cleanup "phase4-robust-opt-and-drift"
    ;; 1. Unit tests: Ledoit-Wolf shrinkage on short noisy series
    (let* ((ret-vecs #(#(0.05 -0.03 0.06 -0.02 0.04)
                       #(0.04 -0.02 0.05 -0.01 0.03)
                       #(-0.02 0.03 -0.01 0.02 0.00)))
           (mu-vec #(0.02 0.018 0.004))
           (lw-res (gnc:ledoit-wolf-shrinkage ret-vecs mu-vec))
           (sigma (car lw-res))
           (lam (cdr lw-res))
           ;; Compute unbiased sample covariance manually for comparison
           (s00 (/ (+ (* 0.03 0.03) (* -0.05 -0.05) (* 0.04 0.04) (* -0.04 -0.04) (* 0.02 0.02)) 4.0))
           (s11 (/ (+ (* 0.022 0.022) (* -0.038 -0.038) (* 0.032 0.032) (* -0.028 -0.028) (* 0.012 0.012)) 4.0))
           (s22 (/ (+ (* -0.024 -0.024) (* 0.026 0.026) (* -0.014 -0.014) (* 0.016 0.016) (* -0.004 -0.004)) 4.0))
           (s01 (/ (+ (* 0.03 0.022) (* -0.05 -0.038) (* 0.04 0.032) (* -0.04 -0.028) (* 0.02 0.012)) 4.0))
           (tr-lw (+ (vector-ref (vector-ref sigma 0) 0)
                     (vector-ref (vector-ref sigma 1) 1)
                     (vector-ref (vector-ref sigma 2) 2)))
           (tr-s (+ s00 s11 s22)))
      (test-assert "Ledoit-Wolf shrinkage lambda in (0, 1]"
        (and (> lam 0.0) (<= lam 1.0)))
      (test-assert "Ledoit-Wolf covariance is symmetric"
        (< (abs (- (vector-ref (vector-ref sigma 0) 1)
                   (vector-ref (vector-ref sigma 1) 0)))
           1e-12))
      (test-assert "Ledoit-Wolf preserves trace of unbiased sample covariance"
        (< (abs (- tr-lw tr-s)) 1e-10))
      (test-assert "Ledoit-Wolf shrinks off-diagonal covariances toward 0"
        (< (abs (vector-ref (vector-ref sigma 0) 1)) (abs s01))))

    ;; 2. Unit tests: Black-Litterman posterior vs target equilibrium & historical
    (let* ((cov #(#(0.0025 0.0)
                  #(0.0    0.0004)))
           (mu #(0.012 0.005))
           (rf 0.003)
           (tgt #(0.40 0.60))
           (mu-bl-0 (gnc:black-litterman-posterior mu rf cov tgt 2.5 0.0))
           (mu-bl-1 (gnc:black-litterman-posterior mu rf cov tgt 2.5 1.0))
           (mu-bl-mid (gnc:black-litterman-posterior mu rf cov tgt 2.5 0.35))
           (w-prior (gnc:optimize-max-sharpe mu-bl-0 rf cov #(0.0 0.0) #(1.0 1.0)))
           (w-hist (gnc:optimize-max-sharpe mu rf cov #(0.0 0.0) #(1.0 1.0))))
      (test-assert "BL with 0% historical weight recovers target allocation"
        (and (< (abs (- (vector-ref w-prior 0) 0.40)) 1e-3)
             (< (abs (- (vector-ref w-prior 1) 0.60)) 1e-3)))
      (test-assert "BL with 100% historical weight matches sample Max Sharpe"
        (< (abs (- (vector-ref mu-bl-1 0) (vector-ref mu 0))) 1e-12))
      (test-assert "BL with 35% historical weight blends prior and historical linearly"
        (< (abs (- (vector-ref mu-bl-mid 0)
                   (+ (* 0.65 (vector-ref mu-bl-0 0))
                      (* 0.35 (vector-ref mu 0)))))
           1e-12)))

    ;; 3. Unit tests: Historical Turnover Drift & Ex-Ante Tracking Error
    (let* ((actuals '((0.50 0.40 0.60)
                      (0.50 0.60 0.40)))
           (tgt #(0.40 0.60))
           (cov #(#(0.01 0.0)
                  #(0.0  0.01)))
           (res (gnc:compute-historical-drift-series actuals tgt cov 12.0))
           (turn (assoc-ref res 'turnoverDrift))
           (te (assoc-ref res 'trackingError)))
      (test-assert "Turnover drift is 10%, 0%, 20%"
        (and (= (length turn) 3)
             (< (abs (- (list-ref turn 0) 0.10)) 1e-9)
             (< (abs (- (list-ref turn 1) 0.00)) 1e-9)
             (< (abs (- (list-ref turn 2) 0.20)) 1e-9)))
      ;; At t=0: d=(0.1, -0.1), d^T Cov d = 0.01*(0.01+0.01)=0.0002, *12=0.0024, sqrt=0.0489898
      (test-assert "Tracking Error matches analytical sqrt(P * d^T Sigma d)"
        (and (list? te)
             (< (abs (- (list-ref te 0) (sqrt 0.0024))) 1e-9)
             (< (abs (- (list-ref te 1) 0.0)) 1e-9))))

    ;; 4. End-to-end report test: Estimator switch & Black-Litterman
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Equities")
                            (list "Bonds")
                            (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (eq-acct (cdr (assoc "Equities" accounts)))
           (bd-acct (cdr (assoc "Bonds" accounts)))
           (inc-acct (cdr (assoc "Income" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 02 01 2025 equity eq-acct 500)
      (env-transfer env 02 01 2025 equity bd-acct 500)
      ;; Feb..May varying income flows so sample covariance and Ledoit-Wolf differ cleanly
      (env-transfer env 15 02 2025 inc-acct eq-acct 30)
      (env-transfer env 15 02 2025 inc-acct bd-acct 5)
      (env-transfer env 15 03 2025 eq-acct inc-acct 15)
      (env-transfer env 15 03 2025 inc-acct bd-acct 8)
      (env-transfer env 15 04 2025 inc-acct eq-acct 40)
      (env-transfer env 15 04 2025 inc-acct bd-acct 4)
      (env-transfer env 15 05 2025 inc-acct eq-acct 10)
      (env-transfer env 15 05 2025 inc-acct bd-acct 6)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-macro-pair eq-acct 40.0 "Stocks")
                                 (alloc-macro-pair bd-acct 60.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes" "Stocks=40.00;Fixed=60.00")
        (set-option! options "Optimization" "Covariance estimator" 'ledoit-wolf)
        (set-option! options "Optimization" "Black-Litterman Historical Weight (%)" 35.0)

        (let* ((html-lw (gnc:options->render asset-allocation-uuid options
                                             "test-asset-allocation" "phase4-lw"))
               (sxml-lw (gnc:options->sxml asset-allocation-uuid options
                                           "test-asset-allocation" "phase4-lw"
                                           #:strip-tag "script"))
               (opt-lw (extract-opt-data-json html-lw)))
          (test-assert "Phase 4 XHTML with Ledoit-Wolf renders cleanly" sxml-lw)
          (test-equal "covEstimator JSON is ledoit-wolf"
            "ledoit-wolf" (assoc-ref opt-lw "covEstimator"))
          (test-assert "shrinkageLambda > 0 and muBLPeriod present in opt JSON"
            (and (> (assoc-ref opt-lw "shrinkageLambda") 0.0)
                 (assoc-ref opt-lw "muBLPeriod"))))

        ;; Switch to Sample Covariance
        (set-option! options "Optimization" "Covariance estimator" 'sample)
        (let* ((html-sm (gnc:options->render asset-allocation-uuid options
                                             "test-asset-allocation" "phase4-sm"))
               (opt-sm (extract-opt-data-json html-sm)))
          (test-equal "covEstimator JSON switches to sample"
            "sample" (assoc-ref opt-sm "covEstimator"))
          (test-equal "shrinkageLambda is 0.0 for sample covariance"
            0.0 (assoc-ref opt-sm "shrinkageLambda")))))
    (teardown)))

(define (live-options-persistence-test)
  (test-group "Live HTML options persistence for Save Config"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Stocks")
                            (list "Bonds")
                            (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (st-acct (cdr (assoc "Stocks" accounts)))
           (bd-acct (cdr (assoc "Bonds" accounts)))
           (inc-acct (cdr (assoc "Income" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 02 01 2025 equity st-acct 500)
      (env-transfer env 02 01 2025 equity bd-acct 500)
      (env-transfer env 15 02 2025 inc-acct st-acct 30)
      (env-transfer env 15 02 2025 inc-acct bd-acct 5)
      (env-transfer env 15 03 2025 st-acct inc-acct 15)
      (env-transfer env 15 03 2025 inc-acct bd-acct 8)
      (env-transfer env 15 04 2025 inc-acct st-acct 40)
      (env-transfer env 15 04 2025 inc-acct bd-acct 4)
      (env-transfer env 15 05 2025 inc-acct st-acct 10)
      (env-transfer env 15 05 2025 inc-acct bd-acct 6)

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-macro-pair st-acct 40.0 "Stocks")
                                 (alloc-macro-pair bd-acct 60.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes" "Stocks=40.00;Fixed=60.00")

        (let* ((rid (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find rid))
               (db (gnc:optiondb (gnc:report-options report-obj)))
               (html-init (gnc:report-render-html report-obj #t))
               (table-init (extract-alloc-table-data-json html-init))
               (contrib-init (extract-contrib-data-json html-init))
               (opt-init (extract-opt-data-json html-init)))
          (test-equal "Initial Contribution Target Source defaults to configured"
            'configured
            (gnc-optiondb-lookup-value (gnc:report-options report-obj)
                                       "Allocation" "Contribution Target Source"))
          (test-equal "Initial Allocation Table Target Source defaults to configured"
            'configured
            (gnc-optiondb-lookup-value (gnc:report-options report-obj)
                                       "Allocation" "Allocation Table Target Source"))
          (test-equal "Initial alloc table JSON carries configured target source and all 8 optTargets"
            (list "configured" 8)
            (list (assoc-ref table-init "initialTargetSource")
                  (vector-length (assoc-ref table-init "optTargets"))))
          (test-assert "Rendered HTML includes WebKit gncReportOption sync hook"
            (and (string? html-init)
                 (string-contains html-init "gncReportOption")))
          (test-equal "Initial contribution JSON carries reportId and configured target source"
            rid (assoc-ref contrib-init "reportId"))
          (test-equal "Initial targetSource in contrib JSON is configured"
            "configured" (assoc-ref contrib-init "initialTargetSource"))
          (test-equal "Initial optimization JSON carries reportId"
            rid (assoc-ref opt-init "reportId"))
          (test-equal "Initial optimization JSON carries both macroSpecs"
            2 (vector-length (assoc-ref opt-init "macroSpecs")))
          (test-equal "Initial hiddenChartMacros defaults to empty vector"
            #() (assoc-ref opt-init "hiddenChartMacros"))
          (test-assert "Initial HTML renders checked chart visibility checkboxes for all macro classes"
            (and (string-contains html-init "data-macro-idx='0' checked='checked' />")
                 (string-contains html-init "data-macro-idx='1' checked='checked' />")))

          ;; Clear needs-save before testing invalid and valid live-option updates
          (gnc:report-set-needs-save?! report-obj #f)
          (test-assert "Malformed JSON safely returns #f without marking needs-save"
            (and (not (gnc:report-apply-live-options-json "{not-json"))
                 (not (gnc:report-needs-save? report-obj))))
          (test-assert "Unknown reportId safely returns #f"
            (not (gnc:report-apply-live-options-json
                  (scm->json-string
                   `((reportId . 999999)
                     (updates . #(((section . "Allocation")
                                   (name . "Contribution Cash Amount")
                                   (value . 500.0)))))))))

          ;; Apply updates for all 7 interactive fields
          (let ((payload
                 (scm->json-string
                  `((reportId . ,rid)
                    (updates . #(((section . "Allocation")
                                  (name . "Rebalance Band (% pts)")
                                  (value . 3.5))
                                 ((section . "Allocation")
                                  (name . "Rebalance Band (% of Target)")
                                  (value . 12.5))
                                 ((section . "Allocation")
                                  (name . "Contribution Cash Amount")
                                  (value . 2500.0))
                                 ((section . "Allocation")
                                  (name . "Contribution Minimum Order")
                                  (value . 300.0))
                                 ((section . "Allocation")
                                  (name . "Contribution Strategy")
                                  (value . "waterfill-l2"))
                                 ((section . "Allocation")
                                  (name . "Contribution Target Source")
                                  (value . "min-variance"))
                                 ((section . "Allocation")
                                  (name . "Allocation Table Target Source")
                                  (value . "hrp"))
                                 ((section . "Macro Classes")
                                  (name . "Macro Classes")
                                  (value . "Stocks=40.00|15.0|75.0;Fixed=60.00|25.0|85.0"))
                                 ((section . "Optimization")
                                  (name . "Hidden Chart Macro Classes")
                                  (value . "Stocks"))))))))
            (test-assert "gnc:report-apply-live-options-json succeeds"
              (gnc:report-apply-live-options-json payload))
            (test-assert "Report marked needs-save after live JS option sync"
              (gnc:report-needs-save? report-obj))

            ;; Verify GncOptionDB reflects all 7 updated options
            (let ((ropts (gnc:report-options report-obj)))
              (test-assert "Band +-pp persisted"
                (< (abs (- (gnc-optiondb-lookup-value ropts "Allocation" "Rebalance Band (% pts)") 3.5)) 1e-6))
              (test-assert "Band +- % target persisted"
                (< (abs (- (gnc-optiondb-lookup-value ropts "Allocation" "Rebalance Band (% of Target)") 12.5)) 1e-6))
              (test-assert "Contribution Cash Amount persisted"
                (< (abs (- (gnc-optiondb-lookup-value ropts "Allocation" "Contribution Cash Amount") 2500.0)) 1e-6))
              (test-assert "Contribution Minimum Order persisted"
                (< (abs (- (gnc-optiondb-lookup-value ropts "Allocation" "Contribution Minimum Order") 300.0)) 1e-6))
              (test-equal "Contribution Strategy persisted"
                'waterfill-l2 (gnc-optiondb-lookup-value ropts "Allocation" "Contribution Strategy"))
              (test-equal "Contribution Target Source persisted"
                'min-variance (gnc-optiondb-lookup-value ropts "Allocation" "Contribution Target Source"))
              (test-equal "Allocation Table Target Source persisted"
                'hrp (gnc-optiondb-lookup-value ropts "Allocation" "Allocation Table Target Source"))
              (test-equal "Macro Classes min/max bounds persisted"
                "Stocks=40.00|15.0|75.0;Fixed=60.00|25.0|85.0"
                (gnc-optiondb-lookup-value ropts "Macro Classes" "Macro Classes"))
              (test-equal "Hidden Chart Macro Classes persisted"
                "Stocks"
                (gnc-optiondb-lookup-value ropts "Optimization" "Hidden Chart Macro Classes")))

            ;; Verify Save Config serialization outputs all persisted options
            (let ((saved-str (gnc:report-serialize report-obj)))
              (test-assert "gnc:report-serialize captures all updated live fields"
                (and (string? saved-str)
                     (string-contains saved-str "3.5")
                     (string-contains saved-str "12.5")
                     (string-contains saved-str "2500.0")
                     (string-contains saved-str "300.0")
                     (string-contains saved-str "waterfill-l2")
                     (string-contains saved-str "min-variance")
                     (string-contains saved-str "Allocation Table Target Source")
                     (string-contains saved-str "'hrp")
                     (string-contains saved-str "Stocks=40.00|15.0|75.0;Fixed=60.00|25.0|85.0")
                     (string-contains saved-str "Hidden Chart Macro Classes")
                     (string-contains saved-str "\"Stocks\"")))))

            ;; Re-render report and verify HTML inputs & JSON reflect persisted values
            (gnc:report-set-dirty?! report-obj #t)
            (let* ((html-after (gnc:report-render-html report-obj #f))
                   (table-after (extract-alloc-table-data-json html-after))
                   (contrib-after (extract-contrib-data-json html-after))
                   (opt-after (extract-opt-data-json html-after))
                   (sxml-after (gnc:options->sxml asset-allocation-uuid
                                                  (gnc:report-options report-obj)
                                                  "test-asset-allocation"
                                                  "live-hidden-chart-macros"
                                                  #:strip-tag "script"))
                   (hrp-strat
                    (find (lambda (s) (equal? (assoc-ref s "key") "hrp"))
                          (vector->list (assoc-ref opt-after "strategies"))))
                   (hrp-stocks-pct (* 100.0 (vector-ref (assoc-ref hrp-strat "weights") 0)))
                   (stocks-row (find-table-row sxml-after "Stocks"))
                   (stocks-cells (and stocks-row (map sxml->text ((sxpath '(td)) stocks-row)))))
              (test-assert "Strict XHTML parses cleanly with hidden chart macro checkboxes"
                sxml-after)
              (test-equal "Re-rendered alloc table JSON reflects hrp target source"
                "hrp" (assoc-ref table-after "initialTargetSource"))
              (test-equal "Allocation table Stocks Target % reflects constrained HRP strategy weight"
                (format #f "~,2f%" hrp-stocks-pct)
                (string-trim-both (list-ref stocks-cells 1)))
              (test-assert "Re-rendered HTML pre-populates band, cash, min-order inputs and selected options"
                (and (string-contains html-after "value='3.5'")
                     (string-contains html-after "value='12.5'")
                     (string-contains html-after "value='2500.00'")
                     (string-contains html-after "value='300.00'")
                     (string-contains html-after "<option value='waterfill-l2' selected='selected'>")
                     (string-contains html-after "<option value='min-variance' selected='selected'>")
                     (string-contains html-after "<option value='hrp' selected='selected'>Hierarchical Risk Parity (HRP)</option>")
                     (string-contains html-after "data-macro-idx='0' />")
                     (string-contains html-after "data-macro-idx='1' checked='checked' />")
                     (string-contains html-after "buildFrontierPts")
                     (string-contains html-after "clipSegmentToBox")
                     (string-contains html-after "FRONTIER_DATASET_IDX")))
              (test-assert "Re-rendered contrib JSON reflects 2500 cash, 300 minOrder, waterfill-l2, min-variance"
                (and (< (abs (- (assoc-ref contrib-after "initialCash") 2500.0)) 1e-6)
                     (< (abs (- (assoc-ref contrib-after "initialMinOrder") 300.0)) 1e-6)
                     (equal? "waterfill-l2" (assoc-ref contrib-after "initialStrategy"))
                     (equal? "min-variance" (assoc-ref contrib-after "initialTargetSource"))))
              (test-assert "Re-rendered opt JSON reflects persisted minWeights/maxWeights and hiddenChartMacros without dropping optimization classes"
                (let ((lo (assoc-ref opt-after "minWeights"))
                      (hi (assoc-ref opt-after "maxWeights")))
                  (and (< (abs (- (vector-ref lo 0) 0.15)) 1e-6)
                       (< (abs (- (vector-ref lo 1) 0.25)) 1e-6)
                       (< (abs (- (vector-ref hi 0) 0.75)) 1e-6)
                       (< (abs (- (vector-ref hi 1) 0.85)) 1e-6)
                       (equal? #("Stocks") (assoc-ref opt-after "hiddenChartMacros"))
                       (= 2 (vector-length (assoc-ref opt-after "names")))
                       (= 2 (vector-length (assoc-ref opt-after "macroStats"))))))))))
    (teardown)))

(define (write-test-csv path headers rows)
  (call-with-output-file path
    (lambda (port)
      (for-each (lambda (h) (format port "~a\n" h)) headers)
      (format port "date,value\n")
      (for-each (lambda (r) (format port "~a,~,6f\n" (car r) (cdr r))) rows))))

(define (make-monthly-isos start-yr start-mo count)
  (let loop ((i 0) (yr start-yr) (mo start-mo) (acc '()))
    (if (>= i count)
        (reverse acc)
        (let* ((d-iso (format #f "~4,'0d-~2,'0d-15" yr mo))
               (next-mo (if (= mo 12) 1 (+ mo 1)))
               (next-yr (if (= mo 12) (+ yr 1) yr)))
          (loop (1+ i) next-yr next-mo (cons d-iso acc))))))

(define (ticker-backfill-and-fx-optimization-test)
  (test-group "Ticker historical backfill and FX BRL conversion"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (brl (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (usd (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (vwra-comm (gnc-commodity-new book "VWRA.L" "ETF" "VWRA.L" "VWRA.L" 10000))
           (ivvb-comm (gnc-commodity-new book "IVVB11" "B3" "IVVB11" "IVVB11" 10000))
           (btc-comm (gnc-commodity-new book "BTC" "CRYPTO" "BTC" "BTC" 100000000))
           (td-comm (gnc-commodity-new book "Tesouro IPCA+ 2045" "Tesouro Direto"
                                       "Tesouro IPCA+ 2045" "Tesouro IPCA+ 2045" 10000))
           (_ins (begin
                   (gnc-commodity-table-insert comm-table vwra-comm)
                   (gnc-commodity-table-insert comm-table ivvb-comm)
                   (gnc-commodity-table-insert comm-table btc-comm)
                   (gnc-commodity-table-insert comm-table td-comm)))
           (prev-cache-dir (getenv "GNC_BENCHMARK_CACHE_DIR"))
           (tmpdir (format #f "/tmp/gnc-aa-backfill-~a" (getpid))))
      (test-equal "VWRA.L maps to YAHOO:VWRA.L"
        "YAHOO:VWRA.L" (gnc:commodity->history-spec vwra-comm "BRL"))
      (test-equal "B3 IVVB11 maps to YAHOO:IVVB11.SA"
        "YAHOO:IVVB11.SA" (gnc:commodity->history-spec ivvb-comm "BRL"))
      (test-equal "BTC maps to YAHOO:BTC-USD"
        "YAHOO:BTC-USD" (gnc:commodity->history-spec btc-comm "BRL"))
      (test-equal "Tesouro IPCA+ 2045 maps to TESOURO spec"
        "TESOURO:Tesouro IPCA+ 2045|Tesouro IPCA+ 2045"
        (gnc:commodity->history-spec td-comm "BRL"))
      (test-equal "USD currency maps to FX:USD:BRL"
        "FX:USD:BRL" (gnc:commodity->history-spec usd "BRL"))
      (test-equal "BRL currency maps to 'brl-cash"
        'brl-cash (gnc:commodity->history-spec brl "BRL"))

      (false-if-exception (mkdir tmpdir))
      (setenv "GNC_BENCHMARK_CACHE_DIR" tmpdir)

      ;; Seed 5.5y IVVB11.SA (BRL), 3y VWRA.L (USD) + FX_USD_BRL, and 5.5y CDI
      (let* ((dates-5y (make-monthly-isos 2021 1 66))
             (dates-3y (make-monthly-isos 2023 7 36))
             (ivvb-rows
              (map (lambda (d i)
                     (cons d (+ 200.0 (* i 2.5) (* 8.0 (sin (* 0.7 i))))))
                   dates-5y (iota (length dates-5y))))
             (vwra-rows
              (map (lambda (d i)
                     (cons d (+ 90.0 (* i 1.2) (* 3.0 (cos (* 0.5 i))))))
                   dates-3y (iota (length dates-3y))))
             (fx-rows
              (map (lambda (d i)
                     (cons d (+ 4.90 (* 0.02 i) (* 0.12 (sin (* 0.35 i))))))
                   dates-3y (iota (length dates-3y))))
             (cdi-rows
              (map (lambda (d _i) (cons d 0.90))
                   dates-5y (iota (length dates-5y)))))
        (write-test-csv (string-append tmpdir "/YAHOO_IVVB11.SA.csv")
                        '("# fetched: 2021-01-01..2026-06-15" "# currency: BRL" "# source: yahoo")
                        ivvb-rows)
        (write-test-csv (string-append tmpdir "/YAHOO_VWRA.L.csv")
                        '("# fetched: 2023-07-01..2026-06-15" "# currency: USD" "# source: yahoo")
                        vwra-rows)
        (write-test-csv (string-append tmpdir "/FX_USD_BRL.csv")
                        '("# fetched: 2023-07-01..2026-06-15" "# currency: BRL" "# source: yahoo_fx")
                        fx-rows)
        (write-test-csv (string-append tmpdir "/CDI.csv")
                        '("# fetched: 2021-01-01..2026-06-15" "# currency: BRL" "# source: bcb_sgs_12")
                        cdi-rows)

        ;; Check BRL FX conversion and 15-day staleness cutoff
        (let* ((converted (gnc:compute-ticker-brl-price-series
                           "YAHOO:VWRA.L" tmpdir
                           '("2023-07-20" "2023-08-20" "2026-08-30")
                           "BRL" cdi-rows #t))
               (p0 (* (cdar vwra-rows) (cdar fx-rows)))
               (p1 (* (cdr (cadr vwra-rows)) (cdr (cadr fx-rows)))))
          (test-assert "USD ETF converts cleanly to BRL via FX_USD_BRL"
            (and (vector? converted)
                 (< (abs (- (vector-ref converted 0) p0)) 1e-4)
                 (< (abs (- (vector-ref converted 1) p1)) 1e-4)))
          (test-assert "Stale date > 15 days after last cache row returns #f"
            (not (vector-ref converted 2))))

        ;; Build accounts with ONLY 2 months of GnuCash history (Apr..Jun 2026)
        (let* ((accounts (env-create-account-structure-alist
                          env
                          (list "Root"
                                (list (cons 'type ACCT-TYPE-ASSET))
                                (list "Global" (list (cons 'commodity vwra-comm)))
                                (list "Brasil" (list (cons 'commodity ivvb-comm)))
                                (list "Caixa" (list (cons 'commodity brl)))
                                (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)
                                                     (cons 'commodity brl))))))
               (g-acct (cdr (assoc "Global" accounts)))
               (b-acct (cdr (assoc "Brasil" accounts)))
               (c-acct (cdr (assoc "Caixa" accounts)))
               (eq-acct (cdr (assoc "Equity" accounts))))
          ;; Seed PriceDB in BRL for Apr..Jun 2026 (2 months)
          (for-each
           (lambda (dmy p-vwra p-ivvb)
             (let ((d (car dmy)) (m (cadr dmy)) (y (caddr dmy)))
               (let ((pv (gnc-price-create book))
                     (pb (gnc-price-create book)))
                 (gnc-price-begin-edit pv)
                 (gnc-price-set-commodity pv vwra-comm)
                 (gnc-price-set-currency pv brl)
                 (gnc-price-set-time64 pv (gnc-dmy2time64 d m y))
                 (gnc-price-set-value pv (inexact->exact (round (* p-vwra 100))))
                 (gnc-pricedb-add-price (gnc-pricedb-get-db book) pv)
                 (gnc-price-commit-edit pv)
                 (gnc-price-begin-edit pb)
                 (gnc-price-set-commodity pb ivvb-comm)
                 (gnc-price-set-currency pb brl)
                 (gnc-price-set-time64 pb (gnc-dmy2time64 d m y))
                 (gnc-price-set-value pb (inexact->exact (round (* p-ivvb 100))))
                 (gnc-pricedb-add-price (gnc-pricedb-get-db book) pb)
                 (gnc-price-commit-edit pb))))
           '((15 04 2026) (15 05 2026) (15 06 2026))
           '(720.0 745.0 770.0)
           '(360.0 372.0 385.0))
          (env-transfer env 15 04 2026 eq-acct c-acct 1000)
          ;; Buy shares directly via txns so GnuCash end balances are non-zero
          (env-create-transaction env (gnc-dmy2time64 15 04 2026) eq-acct g-acct 10)
          (env-create-transaction env (gnc-dmy2time64 15 04 2026) eq-acct b-acct 20)

          (let ((options (gnc:make-report-options asset-allocation-uuid)))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 15 04 2026)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 15 06 2026)))
            (set-option! options "General" "Step Size" 'MonthDelta)
            (set-option! options "General" "Report's currency" brl)
            (set-option! options "Allocation" "Target Allocations"
                         (alloc-spec (alloc-macro-pair g-acct 40.0 "Global")
                                     (alloc-macro-pair b-acct 40.0 "Brasil")
                                     (alloc-macro-pair c-acct 20.0 "Caixa")))
            (set-option! options "Macro Classes" "Macro Classes"
                         "Global=40.00;Brasil=40.00;Caixa=20.00")
            (set-option! options "Optimization" "History Lookback" 'auto-10y)
            (set-option! options "Optimization" "Proxy BRL cash/fixed accounts with CDI" #t)

            (let* ((html-auto (gnc:options->render asset-allocation-uuid options
                                                   "test-asset-allocation" "backfill-auto"))
                   (sxml-auto (gnc:options->sxml asset-allocation-uuid options
                                                 "test-asset-allocation" "backfill-auto"
                                                 #:strip-tag "script"))
                   (opt-auto (extract-opt-data-json html-auto)))
              (test-assert "Backfill Auto-10Y XHTML parses cleanly" sxml-auto)
              (test-assert "Backfill extends 2m GnuCash history to >= 30 monthly periods"
                (and opt-auto
                     (assoc-ref opt-auto "frontier")
                     (>= (assoc-ref opt-auto "numPeriods") 30)))
              (test-assert "HTML shows History backfill (BRL) provenance note"
                (string-contains html-auto "History backfill (BRL):")))

            ;; Switch lookback to 1Y -> restricts periods to ~11..13
            (set-option! options "Optimization" "History Lookback" '1y)
            (let* ((html-1y (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "backfill-1y"))
                   (opt-1y (extract-opt-data-json html-1y)))
              (test-assert "Backfill 1Y restricts optimization periods to ~12"
                (and opt-1y
                     (>= (assoc-ref opt-1y "numPeriods") 11)
                     (<= (assoc-ref opt-1y "numPeriods") 14))))

            ;; Switch lookback to report-period -> uses GnuCash-only window (2 months)
            (set-option! options "Optimization" "History Lookback" 'report-period)
            (let* ((html-rp (gnc:options->render asset-allocation-uuid options
                                                 "test-asset-allocation" "backfill-rp"))
                   (opt-rp (extract-opt-data-json html-rp)))
              (test-assert "Report-period mode does not backfill from ticker cache"
                (<= (or (and opt-rp (assoc-ref opt-rp "numPeriods")) 0) 3)))))

        ;; 5. Heterogeneous multi-asset Min Variance & Risk Parity under variance-preserving LW
        (let* ((k 24)
               (r-selic (list->vector (map (lambda (i) (+ 0.009 (* 0.0008 (cos (* 1.3 i))))) (iota k))))
               (r-eq (list->vector (map (lambda (i) (+ 0.011 (* 0.055 (sin (* 0.9 i))))) (iota k))))
               (r-btc (list->vector (map (lambda (i) (+ 0.025 (* 0.19 (cos (* 0.6 i))))) (iota k))))
               (ret-vecs (vector r-selic r-eq r-btc))
               (mean-v (lambda (v) (/ (fold + 0.0 (vector->list v)) (vector-length v))))
               (mu-het (vector (mean-v r-selic) (mean-v r-eq) (mean-v r-btc)))
               (lw-het (gnc:ledoit-wolf-shrinkage ret-vecs mu-het))
               (sigma-het (car lw-het))
               (w-mv (gnc:optimize-min-variance sigma-het #(0.0 0.0 0.0) #(1.0 1.0 1.0)))
               (w-rp (gnc:optimize-risk-parity sigma-het #(0.0 0.0 0.0) #(1.0 1.0 1.0)))
               (w-hrp (gnc:optimize-hrp sigma-het #(0.0 0.0 0.0) #(1.0 1.0 1.0)))
               (m-rp (gnc:portfolio-metrics w-rp mu-het 0.009 sigma-het 12.0))
               (rc-rp (assoc-ref m-rp 'riskContrib)))
          (test-assert "Heterogeneous LW Min Variance favors low-vol Selic (> 85%, not 1/N)"
            (> (vector-ref w-mv 0) 0.85))
          (test-assert "Heterogeneous LW Risk Parity preserves inverse-risk ordering Selic > Eq > Crypto"
            (and (> (vector-ref w-rp 0) (vector-ref w-rp 1))
                 (> (vector-ref w-rp 1) (vector-ref w-rp 2))))
          (test-assert "Heterogeneous LW HRP preserves inverse-risk ordering Selic > Eq > Crypto and sums to 1"
            (and (> (vector-ref w-hrp 0) (vector-ref w-hrp 1))
                 (> (vector-ref w-hrp 1) (vector-ref w-hrp 2))
                 (< (abs (- (fold + 0.0 (vector->list w-hrp)) 1.0)) 1e-6)))
          (test-assert "Heterogeneous Risk Parity equalizes risk contributions (~33.3% each)"
            (and (< (abs (- (vector-ref rc-rp 0) (/ 1.0 3.0))) 0.02)
                 (< (abs (- (vector-ref rc-rp 1) (/ 1.0 3.0))) 0.02)
                 (< (abs (- (vector-ref rc-rp 2) (/ 1.0 3.0))) 0.02))))

        ;; 6. Frozen Yahoo plateau stripping and Tesouro Selic pre-issuance CDI chaining
        (let ((frozen-rows
               (append '(("2022-01-14" . 64.5) ("2022-02-14" . 65.2))
                       (map (lambda (d) (cons (format #f "2025-12-~2,'0d" (+ d 1)) 63.63)) (iota 20))
                       '(("2026-06-12" . 97.5) ("2026-06-15" . 98.0))))
              (selic-bond-rows '(("2025-02-03" . 16000.0) ("2025-03-14" . 16150.0) ("2026-06-15" . 19500.0))))
          (write-test-csv (string-append tmpdir "/YAHOO_IRFM_TEST.SA.csv")
                          '("# fetched: 2022-01-01..2026-06-15" "# currency: BRL" "# source: yahoo")
                          frozen-rows)
          (write-test-csv (string-append tmpdir "/TESOURO_tesouro_selic_2031.csv")
                          '("# fetched: 2021-01-01..2026-06-15" "# currency: BRL" "# source: tesouro_direto")
                          selic-bond-rows)
          (let ((p-clean (gnc:compute-ticker-brl-price-series
                          "YAHOO:IRFM_TEST.SA" tmpdir
                          '("2022-02-15" "2025-12-20" "2026-06-15")
                          "BRL" cdi-rows #t))
                (p-selic (gnc:compute-ticker-brl-price-series
                          "TESOURO:Tesouro Selic 2031|Tesouro Selic 2031" tmpdir
                          '("2021-02-15" "2025-02-03" "2026-06-15")
                          "BRL" cdi-rows #t)))
            (test-assert "Frozen >=15d Yahoo plateau is stripped while valid dates remain"
              (and (vector? p-clean)
                   (< (abs (- (vector-ref p-clean 0) 65.2)) 1e-6)
                   (not (vector-ref p-clean 1))
                   (< (abs (- (vector-ref p-clean 2) 98.0)) 1e-6)))
            (test-assert "Tesouro Selic chains pre-issuance CDI smoothly to issuance PU"
              (and (vector? p-selic)
                   (number? (vector-ref p-selic 0))
                   (> (vector-ref p-selic 0) 0.0)
                   (< (vector-ref p-selic 0) 16000.0)
                   (< (abs (- (vector-ref p-selic 1) 16000.0)) 1e-4)
                   (< (abs (- (vector-ref p-selic 2) 19500.0)) 1e-4)))))

        ;; Cleanup temp cache files and restore env
        (for-each (lambda (fname)
                    (false-if-exception (delete-file (string-append tmpdir "/" fname))))
                  '("YAHOO_IVVB11.SA.csv" "YAHOO_VWRA.L.csv" "FX_USD_BRL.csv" "CDI.csv"
                    "YAHOO_IRFM_TEST.SA.csv" "TESOURO_tesouro_selic_2031.csv"))
        (false-if-exception (rmdir tmpdir))
        (if prev-cache-dir
            (setenv "GNC_BENCHMARK_CACHE_DIR" prev-cache-dir)
            (unsetenv "GNC_BENCHMARK_CACHE_DIR"))))
    (teardown)))

(define (zero-vs-null-targets-test)
  (test-group-with-cleanup "zero-vs-null-targets"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "StkMain")
                            (list "StkZero")
                            (list "StkNull")
                            (list "FixedAcct")
                            (list "CryptoAcct")
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (stk-main (cdr (assoc "StkMain" accounts)))
           (stk-zero (cdr (assoc "StkZero" accounts)))
           (stk-null (cdr (assoc "StkNull" accounts)))
           (fixed-acct (cdr (assoc "FixedAcct" accounts)))
           (crypto-acct (cdr (assoc "CryptoAcct" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      ;; Total actual portfolio = 500 + 300 + 200 = 1000
      ;; StkMain = 390, StkZero = 60 (6.00% > 5pp band -> Over), StkNull = 50, FixedAcct = 300, CryptoAcct = 200
      (env-transfer env 10 01 2025 equity stk-main 390)
      (env-transfer env 10 01 2025 equity stk-zero 60)
      (env-transfer env 10 01 2025 equity stk-null 50)
      (env-transfer env 10 01 2025 equity fixed-acct 300)
      (env-transfer env 10 01 2025 equity crypto-acct 200)

      ;; 1. Explicit 0.00% Macro Class (Crypto=0.00) alongside Stocks=60% (null=inherited? no, explicit 60%)
      ;;    and Fixed=40%, plus StkZero=0.00|Stocks (explicit 0%) vs StkNull=|Stocks (null/unset).
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair stk-main 60.0 "Stocks")
                      (alloc-macro-pair stk-zero 0.0 "Stocks")
                      (format #f "~a=|Stocks" (gncAccountGetGUID stk-null))
                      (alloc-macro-pair fixed-acct 40.0 "Fixed")
                      (format #f "~a=|Crypto" (gncAccountGetGUID crypto-acct))))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Stocks=;Fixed=40.00;Crypto=0.00")
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "zero-vs-null-main"))
               (sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "zero-vs-null-main"
                                        #:strip-tag "script"))
               (crypto-row (find-table-row sxml "Crypto"))
               (crypto-cells (and crypto-row (map sxml->text ((sxpath '(td)) crypto-row))))
               (stk-zero-row (find-table-row sxml "StkZero"))
               (stk-zero-cells (and stk-zero-row (map sxml->text ((sxpath '(td)) stk-zero-row))))
               (stk-null-row (find-table-row sxml "StkNull"))
               (stk-null-cells (and stk-null-row (map sxml->text ((sxpath '(td)) stk-null-row))))
               (stocks-row (find-table-row sxml "Stocks"))
               (stocks-cells (and stocks-row (map sxml->text ((sxpath '(td)) stocks-row)))))
          (test-assert "zero-vs-null XHTML parses cleanly" sxml)
          (test-assert "Stocks with null target inherits sub-accounts (60.00% + 0.00% = 60.00%)"
            (and stocks-row
                 (equal? "60.00%" (string-trim-both (list-ref stocks-cells 1)))))
          (test-assert "Explicit 0% Crypto is included in Total Portfolio (actual 20%) and shows 0.00% target + Over band"
            (and crypto-row
                 (equal? "0.00%" (string-trim-both (list-ref crypto-cells 1)))
                 (equal? "20.00%" (string-trim-both (list-ref crypto-cells 4)))
                 (equal? "+20.00%" (string-trim-both (list-ref crypto-cells 6)))
                 (equal? "Over" (string-trim-both (list-ref crypto-cells 8)))))
          (test-assert "Explicit 0% StkZero displays 0.00% target and Over band"
            (and stk-zero-row
                 (string-contains (list-ref stk-zero-cells 1) "0.00%")
                 (equal? "Over" (string-trim-both (list-ref stk-zero-cells 8)))))
          (test-assert "Null StkNull displays em-dash (—) for target, target value, diff, and band"
            (and stk-null-row
                 (equal? "—" (string-trim-both (list-ref stk-null-cells 1)))
                 (equal? "—" (string-trim-both (list-ref stk-null-cells 2)))
                 (equal? "—" (string-trim-both (list-ref stk-null-cells 6)))
                 (equal? "—" (string-trim-both (list-ref stk-null-cells 8)))))))

      ;; 2. Explicit 0.00% Macro Class does NOT inherit sub-account targets -> triggers exceeded error
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair stk-main 60.0 "Stocks")
                      (alloc-macro-pair fixed-acct 40.0 "Fixed")
                      (alloc-macro-pair crypto-acct 10.0 "Crypto")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Stocks=60.00;Fixed=40.00;Crypto=0.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "zero-macro-exceeded"
                                       #:strip-tag "script")))
          (test-assert "Explicit 0% macro with non-zero child target triggers exceeded error"
            (string-contains (sxml->text sxml) "Macro class target exceeded"))))

      ;; 3. Standalone 0.00% account outside Macro Classes -> triggers error
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair stk-main 60.0 "Stocks")
                      (alloc-macro-pair fixed-acct 40.0 "Fixed")
                      (alloc-pair crypto-acct 0.0)))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Stocks=60.00;Fixed=40.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "zero-outside-macro"
                                       #:strip-tag "script")))
          (test-assert "Standalone 0% account outside macro triggers warning"
            (string-contains (sxml->text sxml) "Target accounts must belong to a Macro Class"))))

      ;; 4. Macro with only a 0%-target leaf still renders cleanly with configured target
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair stk-main 0.0 "Stocks")
                      (alloc-macro-pair fixed-acct 50.0 "Fixed")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Stocks=50.00;Fixed=50.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "zero-sub-no-contrib"
                                        #:strip-tag "script"))
               (stk-row (find-table-row sxml "Stocks")))
          (test-assert "Macro with explicit 0% leaf renders cleanly with configured 50.00% target"
            (and stk-row (string-contains (sxml->text stk-row) "50.00%"))))))
    (teardown)))

(define (hierarchical-macro-classes-test)
  (test-group-with-cleanup "hierarchical-macro-classes-and-tree-opt"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (brl-comm (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Ext B3 RV")
                            (list "Ext Offsh RF")
                            (list "Ext Offsh Empty" (list (cons 'commodity brl-comm)))
                            (list "IPCA Curto")
                            (list "IPCA Longo")
                            (list "Selic CDI")
                            (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (b3-acct (cdr (assoc "Ext B3 RV" accounts)))
           (off-acct (cdr (assoc "Ext Offsh RF" accounts)))
           (empty-acct (cdr (assoc "Ext Offsh Empty" accounts)))
           (ipca-s (cdr (assoc "IPCA Curto" accounts)))
           (ipca-l (cdr (assoc "IPCA Longo" accounts)))
           (cdi-acct (cdr (assoc "Selic CDI" accounts)))
           (inc-acct (cdr (assoc "Income" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (for-each (lambda (a v) (env-transfer env 02 01 2025 equity a v))
                (list b3-acct off-acct ipca-s ipca-l cdi-acct)
                (list 1500 1500 2500 1500 2000))
      ;; Monthly varying returns (Jan..Jun 2025) so covariance/Sharpe optimization is non-trivial
      (for-each
       (lambda (m d-b3 d-off d-is d-il d-cdi)
         (env-transfer env 15 m 2025 inc-acct b3-acct d-b3)
         (env-transfer env 15 m 2025 inc-acct off-acct d-off)
         (env-transfer env 15 m 2025 inc-acct ipca-s d-is)
         (env-transfer env 15 m 2025 inc-acct ipca-l d-il)
         (env-transfer env 15 m 2025 inc-acct cdi-acct d-cdi))
       '(2 3 4 5)
       '(40 -20 55 25)
       '(10 25 8 15)
       '(20 18 22 19)
       '(35 -10 45 12)
       '(18 19 20 19))

      ;; 1. Tree roll-up & inheritance:
      ;; Exterior=40 (children 15 + 15 => 10% Flexible inside Exterior)
      ;; Inflacao= (blank => inherits 25 + 15 = 40 from children)
      ;; CDI=20 => total across roots = 100%
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                      (alloc-macro-pair off-acct 15.0 "Ext Offsh RF")
                      (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                      (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                      (alloc-macro-pair cdi-acct 20.0 "CDI")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Exterior=40.00;Ext B3 RV=15.00|||Exterior;Ext Offsh RF=15.00|||Exterior;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "hier-rollup"
                                        #:strip-tag "script"))
               (html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "hier-rollup"))
               (tbl-data (extract-alloc-table-data-json html))
               (template (gnc:find-report-template asset-allocation-uuid))
               (rid (gnc:make-report asset-allocation-uuid options))
               (robj (gnc-report-find rid))
               (csv-doc ((gnc:report-template-export-thunk template) robj 'csv))
               (csv (gnc:html-document-export-string csv-doc))
               (ext-row (find-table-row sxml "Exterior"))
               (inf-row (find-table-row sxml "Inflacao"))
               (sub-row (find-table-row sxml "Ext B3 RV"))
               (tot-row (find-table-row sxml "Total Portfolio")))
          (test-assert "Hierarchical macro classes XHTML renders cleanly" sxml)
          (test-assert "Parent rows roll up target 40% / 40%, Total = 100%, Sub-Macro badge & Flexible slack present"
            (and tbl-data
                 (< (abs (- (assoc-ref tbl-data "totalAllocation") 100.0)) 1e-4)
                 ext-row inf-row sub-row tot-row
                 (string-contains (sxml->text ext-row) "40.00%")
                 (string-contains (sxml->text inf-row) "40.00%")
                 (string-contains (sxml->text sub-row) "Sub-Macro")
                 (string-contains (sxml->text sub-row) "15.00%")
                 (string-contains (sxml->text tot-row) "100.00%")
                 (string-contains (sxml->text sxml) "Unassigned Target (Flexible)")))
          (test-assert "CSV export includes Macro, Sub-Macro, and Flexible rows"
            (and (string? csv)
                 (string-contains csv "Sub-Macro")
                 (string-contains csv "Exterior")
                 (string-contains csv "Inflacao")))
          (let ((resolved (gnc:resolve-macro-class-account-groups
                           (gnc-get-current-root-account)
                           "Exterior=40.00;Ext B3 RV=15.00|||Exterior;Ext Offsh RF=15.00|||Exterior;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00"
                           (alloc-spec
                            (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                            (alloc-macro-pair off-acct 15.0 "Ext Offsh RF")
                            (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                            (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                            (alloc-macro-pair cdi-acct 20.0 "CDI"))
                           (list ACCT-TYPE-ASSET))))
            (test-assert "gnc:resolve-macro-class-account-groups still resolves leaf account groups cleanly with 4th parent field"
              (and (assoc-ref resolved "Ext B3 RV")
                   (assoc-ref resolved "IPCA Curto"))))))

      ;; 2. Logical validation warnings (child sum > parent cap, cycle, missing parent)
      (for-each
       (lambda (tc-name mc-str expected-err)
         (let ((options (gnc:make-report-options asset-allocation-uuid)))
           (set-option! options "General" "Start Date"
                        (cons 'absolute (gnc-dmy2time64 31 01 2025)))
           (set-option! options "General" "End Date"
                        (cons 'absolute (gnc-dmy2time64 31 05 2025)))
           (set-option! options "Allocation" "Target Allocations"
                        (alloc-spec
                         (alloc-macro-pair b3-acct 20.0 "Ext B3 RV")
                         (alloc-macro-pair off-acct 20.0 "Ext Offsh RF")))
           (set-option! options "Macro Classes" "Macro Classes" mc-str)
           (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                           "test-asset-allocation" tc-name
                                           #:strip-tag "script")))
             (test-assert (format #f "Hierarchy constraint check: ~a" tc-name)
               (string-contains (sxml->text sxml) expected-err)))))
       '("hier-exceeded" "hier-cycle" "hier-missing-parent")
       '("Exterior=30.00;Ext B3 RV=20.00|||Exterior;Ext Offsh RF=20.00|||Exterior;Rest=70.00"
         "A=50.00|||B;B=50.00|||A"
         "Ext B3 RV=100.00|||NoSuchParent")
       '("Macro class target exceeded"
         "Invalid Macro Class hierarchy"
         "Invalid Macro Class hierarchy"))

      ;; 3. Unit tests: project-tree-simplex, group-bounds-feasible?, multi-strategy opt & Brazil Hedge
      (let* ((lo #(0.05 0.05 0.05 0.05))
             (hi #(0.50 0.50 0.50 0.50))
             (grps '((#(0 1) 0.25 0.45) (#(2 3) 0.30 0.60)))
             (bad-min-gt-max '((#(0 1) 0.25 0.45)))
             (proj (gnc:project-tree-simplex #(0.60 0.20 0.15 0.05) lo hi grps))
             (g0 (+ (vector-ref proj 0) (vector-ref proj 1)))
             (g1 (+ (vector-ref proj 2) (vector-ref proj 3))))
        (test-assert "gnc:project-tree-simplex satisfies simplex, box, and group constraints"
          (and (gnc:group-bounds-feasible? lo hi grps)
               (not (gnc:group-bounds-feasible? #(0.30 0.25 0.05 0.05) hi bad-min-gt-max))
               (not (gnc:group-bounds-feasible? lo #(0.10 0.10 0.50 0.50) bad-min-gt-max))
               (< (abs (- (+ g0 g1) 1.0)) 1e-6)
               (>= g0 (- 0.25 1e-5)) (<= g0 (+ 0.45 1e-5))
               (>= g1 (- 0.30 1e-5)) (<= g1 (+ 0.60 1e-5))))

        (let* ((twrs (list '(0.0 0.03 -0.01 0.04 0.06)
                           '(0.0 0.01 0.025 0.03 0.04)
                           '(0.0 0.012 0.022 0.034 0.045)
                           '(0.0 0.02 -0.005 0.025 0.035)))
               (acts (make-list 4 '(#t #t #t #t #t)))
               (dates '(1738281600 1740700800 1743379200 1745971200 1748649600))
               (cdi '(0.0 0.01 0.02 0.03 0.04))
               (res (gnc:portfolio-optimize-macro-classes
                     '("Ext B3 RV" "Ext Offsh RF" "IPCA Curto" "IPCA Longo")
                     twrs acts dates cdi 0.12 lo hi
                     #(0.15 0.15 0.40 0.30) #(0.15 0.15 0.40 0.30)
                     #:group-bounds grps))
               (strats (vector->list (assoc-ref res 'strategies)))
               (fr (vector->list (assoc-ref res 'frontier)))
               (check-w?
                (lambda (w)
                  (let ((s (+ (vector-ref w 0) (vector-ref w 1)))
                        (t (+ (vector-ref w 2) (vector-ref w 3))))
                    (and (< (abs (- (+ s t) 1.0)) 1e-4)
                         (>= s (- 0.25 1e-4)) (<= s (+ 0.45 1e-4))
                         (>= t (- 0.30 1e-4)) (<= t (+ 0.60 1e-4))
                         (every (lambda (i)
                                  (and (>= (vector-ref w i) (- (vector-ref lo i) 1e-4))
                                       (<= (vector-ref w i) (+ (vector-ref hi i) 1e-4))))
                                '(0 1 2 3))))))
               (mvecs (vector
                       #(0 0 0 0 0 0 1 0 0 0)
                       #(0 0 0 0 0 0 0 1 0 0)
                       #(0 1 0 0 0 0 0 0 0 0)
                       #(0 0 1 0 0 0 0 0 0 0)))
               (hsol (gnc:compute-macro-brazil-hedge-weights
                      mvecs #(0.15 0.15 0.40 0.30) lo hi
                      '((selectedProfile . "strong") (lens . "real")
                        (maxLossPct . -5.0) (minOffshorePct . 25.0) (maxDefensivePct . 55.0))
                      grps)))
          (test-assert "All 6 constrained strategies and frontier points obey leaf + parent group bounds"
            (and (assoc-ref res 'ok)
                 (not (assoc-ref res 'boundsAdjusted))
                 (every (lambda (st)
                          (or (equal? (assoc-ref st 'key) "equal-weight")
                              (check-w? (assoc-ref st 'weights))))
                        strats)
                 (every (lambda (pt) (check-w? (assoc-ref pt 'weights))) fr)
                 (check-w? (assoc-ref hsol 'weights))))))

      ;; 4. E2E report optimization with parent Opt Min/Max + rolled-up target source + Contribution Planner
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                      (alloc-macro-pair off-acct 25.0 "Ext Offsh RF")
                      (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                      (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                      (alloc-macro-pair cdi-acct 20.0 "CDI")))
        ;; Parent constraints: Exterior in [25%, 45%], Inflacao in [20%, 50%]
        (set-option! options "Macro Classes" "Macro Classes"
                     "Exterior=|25|45;Ext B3 RV=15.00|5|35|Exterior;Ext Offsh RF=25.00|10|35|Exterior;Inflacao=|20|50;IPCA Curto=25.00|10|40|Inflacao;IPCA Longo=15.00|5|35|Inflacao;CDI=20.00|10|40")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "hier-opt-e2e"
                                        #:strip-tag "script"))
               (html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "hier-opt-e2e"))
               (ext-row (find-table-row sxml "Exterior")))
          (test-assert "E2E hierarchical custom-target allocation and correlations table render cleanly without optimization widgets"
            (and sxml ext-row
                 (string-contains (sxml->text ext-row) "40.00%")
                 (string-contains html "aa-corr-tbl")
                 (string-contains html "Return (% p.a.)")
                 (string-contains html "Volatility (% p.a.)")
                 (string-contains html "Corr: Ext B3 RV")
                 (not (string-contains html "Efficient Frontier"))
                 (not (string-contains html "Macro Class Portfolio Optimization"))
                 (not (string-contains html "Macro Class Contribution Planner"))
                 (not (string-contains html "Sharpe (vs CDI)"))
                 (not (string-contains html "-target-src"))))))

      ;; 5. Regression tests for gnc:stitch-macro-twr-with-backfill with #f/short GNC series
      ;;    (previously triggered Guile 3.0.11 CPS LICM SIGSEGV on #f vector-length hoisting)
      (call-with-values
          (lambda ()
            (gnc:stitch-macro-twr-with-backfill
             #f #f '() '("2024-01-01" "2024-02-01" "2024-03-01") "/nonexistent" "BRL" '() #t))
        (lambda (st-twr st-act prov)
          (test-assert "gnc:stitch-macro-twr-with-backfill handles #f #f with empty constituents without crashing"
            (and (not st-twr)
                 (not st-act)
                 (= 0 (assoc-ref prov 'gncPeriods))
                 (= 0 (assoc-ref prov 'backfillPeriods))))))

      (call-with-values
          (lambda ()
            (gnc:stitch-macro-twr-with-backfill
             #f #f '((brl-cash . 1.0))
             '("2024-01-01" "2024-02-01" "2024-03-01")
             "/nonexistent" "BRL"
             '(("2024-01-01" . 0.05) ("2024-02-01" . 0.05) ("2024-03-01" . 0.05))
             #t))
        (lambda (st-twr st-act prov)
          (test-assert "gnc:stitch-macro-twr-with-backfill backfills #f #f with CDI proxy cleanly"
            (and (list? st-twr)
                 (= 3 (length st-twr))
                 (equal? st-act '(#t #t #t))
                 (= 0 (assoc-ref prov 'gncPeriods))
                 (= 2 (assoc-ref prov 'backfillPeriods))))))

      (call-with-values
          (lambda ()
            (gnc:stitch-macro-twr-with-backfill
             '(0.0) '(#t) '((brl-cash . 1.0))
             '("2024-01-01" "2024-02-01" "2024-03-01")
             "/nonexistent" "BRL"
             '(("2024-01-01" . 0.05) ("2024-02-01" . 0.05) ("2024-03-01" . 0.05))
             #t))
        (lambda (st-twr st-act prov)
          (test-assert "gnc:stitch-macro-twr-with-backfill guards short GNC lists cleanly"
            (and (list? st-twr)
                 (= 3 (length st-twr))
                 (= 0 (assoc-ref prov 'gncPeriods))
                 (= 2 (assoc-ref prov 'backfillPeriods))))))

      ;; E2E asset-allocation test: zero-balance foreign account mapped to a new leaf under Exterior
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Correlations" "History Lookback" '10y)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                      (alloc-macro-pair off-acct 25.0 "Ext Offsh RF")
                      (alloc-macro-pair empty-acct 0.0 "Ext Offsh Empty")
                      (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                      (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                      (alloc-macro-pair cdi-acct 20.0 "CDI")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Exterior=;Ext B3 RV=15.00|||Exterior;Ext Offsh RF=25.00|||Exterior;Ext Offsh Empty=0.00|||Exterior;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "hier-empty-leaf"
                                        #:strip-tag "script"))
               (html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "hier-empty-leaf")))
          (test-assert "E2E report with zero-balance lookback leaf sub-macro renders correlations cleanly without crash"
            (and sxml
                 (string-contains (sxml->text sxml) "Ext Offsh Empty")
                 (string-contains html "aa-corr-tbl")
                 (string-contains html "Excluded macro classes without historical returns:")))))

      ;; 6. 3-level hierarchy (depth-2 grandchild macro class) + defensive "↳ " prefix healing
      (for-each
       (lambda (tc-name mc-tag)
         (let ((options (gnc:make-report-options asset-allocation-uuid)))
           (set-option! options "General" "Start Date"
                        (cons 'absolute (gnc-dmy2time64 31 01 2025)))
           (set-option! options "General" "End Date"
                        (cons 'absolute (gnc-dmy2time64 31 05 2025)))
           (set-option! options "General" "Step Size" 'MonthDelta)
           (set-option! options "Allocation" "Target Allocations"
                        (alloc-spec
                         (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                         (alloc-macro-pair off-acct 25.0 mc-tag)
                         (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                         (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                         (alloc-macro-pair cdi-acct 20.0 "CDI")))
           (set-option! options "Macro Classes" "Macro Classes"
                        "Grandparent=;Ext B3 RV=15.00|||Grandparent;Parent=|||Grandparent;Grandchild=25.00|||Parent;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00")
           (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                           "test-asset-allocation" tc-name
                                           #:strip-tag "script"))
                  (html (gnc:options->render asset-allocation-uuid options
                                             "test-asset-allocation" tc-name))
                  (tbl-data (extract-alloc-table-data-json html))
                  (trows (if tbl-data (vector->list (assoc-ref tbl-data "rows")) '()))
                  (macro-rows (filter-map (lambda (r) (and (equal? #t (assoc-ref r "isMacro")) r)) trows))
                  (gc-rows (filter-map (lambda (r) (and (equal? (assoc-ref r "macroName") "Grandchild") r)) macro-rows))
                  (gc-row (and (= 1 (length gc-rows)) (car gc-rows)))
                  (par-row (find (lambda (r) (equal? (assoc-ref r "macroName") "Parent")) macro-rows))
                  (gp-row (find (lambda (r) (equal? (assoc-ref r "macroName") "Grandparent")) macro-rows))
                  (dup-arrow-rows (filter-map (lambda (r)
                                                (and (string-contains (or (assoc-ref r "macroName") "") "↳") r))
                                              macro-rows))
                  (gc-tr-rows
                   (filter-map (lambda (tr) (and (string-contains (sxml->text tr) "Grandchild") tr))
                               ((sxpath '(// (table (@ (equal? (class "aa-alloc-tbl")))) tbody tr)) sxml))))
             (test-assert (format #f "~a: depth-2 Grandchild renders once with non-zero rollup and appears in correlations" tc-name)
               (and sxml tbl-data
                    (= 1 (length gc-rows))
                    (= 1 (length gc-tr-rows))
                    (null? dup-arrow-rows)
                    (equal? #t (assoc-ref gc-row "isSubMacro"))
                    (> (assoc-ref gc-row "actualVal") 1000.0)
                    par-row gp-row
                    (< (abs (- (assoc-ref par-row "actualVal") (assoc-ref gc-row "actualVal"))) 1e-4)
                    (> (assoc-ref gp-row "actualVal") (assoc-ref par-row "actualVal"))
                    (string-contains (sxml->text (car gc-tr-rows)) "Sub-Macro")
                    (string-contains html "Corr: Grandchild"))))))
       '("depth2-clean" "depth2-arrow-healed")
       '("Grandchild" "↳ Grandchild"))

      ;; 7. Deleted/stale account GUIDs in Target Allocations are ignored gracefully (never hard-block)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      "deadbeef000000000000000000000001=10.00|Ext B3 RV"
                      (alloc-macro-pair b3-acct 15.0 "Ext B3 RV")
                      (alloc-macro-pair off-acct 25.0 "Ext Offsh RF")
                      (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                      (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                      (alloc-macro-pair cdi-acct 20.0 "CDI")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Exterior=;Ext B3 RV=15.00|||Exterior;Ext Offsh RF=25.00|||Exterior;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00")
        (let* ((sxml (gnc:options->sxml asset-allocation-uuid options
                                        "test-asset-allocation" "stale-guid-ok"
                                        #:strip-tag "script"))
               (html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "stale-guid-ok"))
               (tbl-data (extract-alloc-table-data-json html)))
          (test-assert "Stale deleted-account GUID does not block report when active Macro Classes still sum to 100%"
            (and sxml tbl-data
                 (not (string-contains (sxml->text sxml) "Missing target accounts"))
                 (string-contains (sxml->text sxml) "deleted account reference(s) in Target Allocations were ignored")))
          (test-assert "Streamlined Asset Allocation renders ONLY KPI strip, Allocation table with bullets, and Correlations table"
            (and (string-contains html "aa-kpi-grid")
                 (string-contains html "-kpi-total")
                 (string-contains html "-kpi-oob")
                 (string-contains html "-kpi-drift")
                 (string-contains html "-kpi-status")
                 (string-contains html "aa-bullet")
                 (string-contains html "aa-bullet-tgt")
                 (string-contains html "aa-corr-tbl")
                 (string-contains html "Macro Class Historical Performance &amp; Correlations")
                 (not (string-contains html "Efficient Frontier"))
                 (not (string-contains html "Macro Class Portfolio Optimization"))
                 (not (string-contains html "Macro Class Contribution Planner"))
                 (not (string-contains html "Sharpe (vs CDI)"))
                 (not (string-contains html "cmlAndLabelsPlugin"))
                 (not (string-contains html "-target-src"))))
          (set-option! options "Display" "Show correlations table" #f)
          (let ((html-nocorr (gnc:options->render asset-allocation-uuid options
                                                  "test-asset-allocation" "stale-guid-nocorr")))
            (test-assert "Disabling Show correlations table hides aa-corr-tbl"
              (and (not (string-contains html-nocorr "id='aa-corr-tbl'"))
                   (not (string-contains html-nocorr "Macro Class Historical Performance &amp; Correlations")))))))

      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 05 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec
                      "deadbeef000000000000000000000002=15.00|Ext B3 RV"
                      (alloc-macro-pair off-acct 25.0 "Ext Offsh RF")
                      (alloc-macro-pair ipca-s 25.0 "IPCA Curto")
                      (alloc-macro-pair ipca-l 15.0 "IPCA Longo")
                      (alloc-macro-pair cdi-acct 20.0 "CDI")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "Exterior=;Ext B3 RV=;Ext Offsh RF=25.00|||Exterior;Inflacao=;IPCA Curto=25.00|||Inflacao;IPCA Longo=15.00|||Inflacao;CDI=20.00")
        (let ((sxml (gnc:options->sxml asset-allocation-uuid options
                                       "test-asset-allocation" "stale-guid-sum"
                                       #:strip-tag "script")))
          (test-assert "Stale deleted-account GUID that reduces total below 100% triggers sum warning with note instead of Missing target accounts"
            (and sxml
                 (not (string-contains (sxml->text sxml) "Missing target accounts"))
                 (string-contains (sxml->text sxml) "Target allocations must sum to 100%")
                 (string-contains (sxml->text sxml) "deleted account reference(s) in Target Allocations were automatically ignored"))))))
    (teardown)))

(define (pairwise-correlations-and-plateau-backfill-test)
  (test-group-with-cleanup "pairwise-correlations-and-plateau-backfill"
    ;; 1. Unit test: pairwise correlations preserve long pair overlap and mark <3 overlap as #f
    (let* ((num-dates 25) ; 24 monthly periods
           (dates-list (map (lambda (i)
                              (let ((yr (+ 2023 (quotient i 12)))
                                    (mo (+ 1 (remainder i 12))))
                                (gnc-dmy2time64 28 mo yr)))
                            (iota num-dates)))
           (rets-a '(0.04 -0.02 0.05 0.01 -0.03 0.06 0.02 -0.04 0.03 0.01 -0.01 0.05
                     0.02 -0.03 0.04 0.03 -0.02 0.05 -0.01 0.04 0.02 -0.05 0.03 0.06))
           (rets-b '(0.041 -0.019 0.048 0.012 -0.028 0.058 0.021 -0.039 0.031 0.009 -0.011 0.049
                     0.022 -0.031 0.039 0.028 -0.019 0.051 -0.008 0.038 0.021 -0.048 0.032 0.059))
           (rets-c (append (make-list 12 0.0)
                           '(0.03 -0.01 0.02 0.04 -0.02 0.03 0.01 -0.01 0.02 0.03 -0.01 0.02)))
           (rets-d (append (make-list 22 0.0) '(0.05 -0.02)))
           (rets->twr (lambda (rs)
                        (let loop ((rest rs) (f 1.0) (acc '(0.0)))
                          (if (null? rest)
                              (reverse acc)
                              (let ((nf (* f (+ 1.0 (car rest)))))
                                (loop (cdr rest) nf (cons (- nf 1.0) acc)))))))
           (twr-a (rets->twr rets-a))
           (twr-b (rets->twr rets-b))
           (twr-c (rets->twr rets-c))
           (twr-d (rets->twr rets-d))
           (act-ab (make-list num-dates #t))
           (act-c (append (make-list 12 #f) (make-list 13 #t)))
           (act-d (append (make-list 22 #f) (make-list 3 #t)))
           (res (gnc:compute-pairwise-macro-correlations
                 '("A" "B" "C" "D")
                 (list twr-a twr-b twr-c twr-d)
                 (list act-ab act-ab act-c act-d)
                 dates-list))
           (cmat (assoc-ref res 'corrMatrix))
           (pmat (assoc-ref res 'pairCounts))
           (stats (vector->list (assoc-ref res 'macroStats)))
           (st-c (list-ref stats 2))
           (c-active-rets (drop rets-c 12))
           (c-prod (fold (lambda (r acc) (* acc (+ 1.0 r))) 1.0 c-active-rets))
           (c-span-days (fold (lambda (i acc)
                                (+ acc (/ (- (list-ref dates-list (1+ i))
                                             (list-ref dates-list i))
                                          86400.0)))
                              0.0 (iota 12 12)))
           (c-expected-ann (- (expt c-prod (/ 365.25 c-span-days)) 1.0)))
      (test-assert "Pairwise correlations preserve full 24m overlap for A vs B despite 2m class D"
        (and (equal? #t (assoc-ref res 'ok))
             (equal? "pairwise" (assoc-ref res 'covEstimator))
             (= 24 (vector-ref (vector-ref pmat 0) 1))
             (> (vector-ref (vector-ref cmat 0) 1) 0.95)
             (= 2 (vector-ref (vector-ref pmat 0) 3))
             (not (vector-ref (vector-ref cmat 0) 3))
             (= 2 (assoc-ref res 'minOverlap))
             (= 24 (assoc-ref res 'maxOverlap))
             (= 2 (assoc-ref res 'commonPeriods))))
      (test-assert "Pairwise macroStats compute class C annualized return strictly over its 12 active months"
        (and (= 12 (assoc-ref st-c 'activePeriods))
             (< (abs (- (assoc-ref st-c 'annReturn) c-expected-ann)) 1e-4)
             (> (assoc-ref st-c 'annVol) 0.04))))

    ;; 2. Unit test: gnc:stitch-macro-twr-with-backfill replaces >=2-period flat 0.0 GnuCash plateau
    (let* ((tmp-dir (string-append "/tmp/gnc-plateau-test-" (number->string (getpid))))
           (spec "YAHOO:TESTPLAT.SA")
           (key (gnc:benchmark-spec->key spec))
           (csv-path (string-append tmp-dir "/" key ".csv"))
           (date-isos '("2025-01-31" "2025-02-28" "2025-03-31" "2025-04-30" "2025-05-31"))
           (gnc-twr '(0.0 0.10 0.10 0.10 0.10))
           (gnc-act '(#t #t #t #t #t)))
      (when (file-exists? tmp-dir)
        (when (file-exists? csv-path) (delete-file csv-path))
        (rmdir tmp-dir))
      (mkdir tmp-dir)
      (write-test-csv csv-path
                      '("# fetched: 2025-01-01..2025-06-01" "# currency: BRL")
                      '(("2025-01-31" . 100.0)
                        ("2025-02-28" . 102.0)
                        ("2025-03-31" . 105.0)
                        ("2025-04-30" . 110.0)
                        ("2025-05-31" . 115.5)))
      (call-with-values
          (lambda ()
            (gnc:stitch-macro-twr-with-backfill
             gnc-twr gnc-act (list (cons spec 1.0)) date-isos tmp-dir "BRL" '() #t))
        (lambda (st-twr st-act prov)
          (let* ((tvec (list->vector st-twr))
                 (r0 (- (/ (+ 1.0 (vector-ref tvec 1)) (+ 1.0 (vector-ref tvec 0))) 1.0))
                 (r1 (- (/ (+ 1.0 (vector-ref tvec 2)) (+ 1.0 (vector-ref tvec 1))) 1.0))
                 (r3 (- (/ (+ 1.0 (vector-ref tvec 4)) (+ 1.0 (vector-ref tvec 3))) 1.0)))
            (test-assert "Stale >=2-period flat 0.0 GNC plateau is replaced by ticker backfill while non-zero GNC period is preserved"
              (and (= 1 (assoc-ref prov 'gncPeriods))
                   (= 3 (assoc-ref prov 'backfillPeriods))
                   (< (abs (- r0 0.10)) 1e-6)
                   (< (abs (- r1 (- (/ 105.0 102.0) 1.0))) 1e-6)
                   (< (abs (- r3 (- (/ 115.5 110.0) 1.0))) 1e-6))))))
      (when (file-exists? csv-path) (delete-file csv-path))
      (when (file-exists? tmp-dir) (rmdir tmp-dir)))

    ;; 3. E2E render & CSV export with default Pairwise Sample and a <3-overlap pair
    (let* ((env (create-test-env))
           (usd (gnc-commodity-table-lookup
                 (gnc-commodity-table-get-table (gnc-get-current-book))
                 "CURRENCY" "USD"))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET)
                                  (cons 'commodity usd))
                            (list "LongA")
                            (list "LongB")
                            (list "ShortC")
                            (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (a-acct (cdr (assoc "LongA" accounts)))
           (b-acct (cdr (assoc "LongB" accounts)))
           (c-acct (cdr (assoc "ShortC" accounts)))
           (inc-acct (cdr (assoc "Income" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (env-transfer env 02 01 2025 equity a-acct 1000)
      (env-transfer env 02 01 2025 equity b-acct 1000)
      (for-each
       (lambda (mo da db)
         (env-transfer env 15 mo 2025 inc-acct a-acct da)
         (env-transfer env 15 mo 2025 inc-acct b-acct db))
       '(2 3 4 5 6)
       '(40 -20 55 -15 35)
       '(42 -18 52 -14 33))
      ;; Fund ShortC only in April so it overlaps only 2 periods (Apr->May, May->Jun)
      (env-transfer env 20 04 2025 equity c-acct 500)
      (env-transfer env 15 05 2025 inc-acct c-acct 20)
      (env-transfer env 15 06 2025 inc-acct c-acct -10)
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 30 06 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-macro-pair a-acct 40.0 "MacroA")
                                 (alloc-macro-pair b-acct 40.0 "MacroB")
                                 (alloc-macro-pair c-acct 20.0 "MacroC")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "MacroA=40.00;MacroB=40.00;MacroC=20.00")
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "pairwise-e2e"))
               (template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "E2E default Asset Allocation uses Pairwise Sample, shows Periods column, and flags <3 overlap with em-dash"
            (and (string-contains html "Pairwise Sample")
                 (string-contains html "id='aa-corr-tbl'")
                 (string-contains html ">Periods</th>")
                 (string-contains html "insufficient overlap")
                 (string-contains html "—</td>")
                 (string-contains html "title='")))
          (test-assert "CSV export includes Periods column and exports blank cells cleanly for <3 overlap pairs"
            (and (string? csv)
                 (string-contains csv "\"Periods\"")
                 (string-contains csv "\"MacroC\"")
                 (string-contains csv "\"\"")))))
      (teardown))))

(define (phase16-custom-target-analytics-test)
  (test-group-with-cleanup "phase16-custom-target-analytics"
    ;; 1. Unit test: gnc:compute-target-vs-actual-risk-contrib (no Sharpe, handles #f corr)
    (let* ((corr (vector (vector 1.0 0.1 #f)
                         (vector 0.1 1.0 0.3)
                         (vector #f 0.3 1.0)))
           (rc (gnc:compute-target-vs-actual-risk-contrib
                '("CDI" "IPCA" "RV")
                '(0.01 0.06 0.25)
                corr
                '(0.40 0.20 0.40)
                '(0.50 0.20 0.30)))
           (tgt (assoc-ref rc 'target))
           (act (assoc-ref rc 'actual))
           (rc-tgt (assoc-ref tgt 'riskContrib))
           (rc-sum (fold + 0.0 (vector->list rc-tgt)))
           (rv-rc (vector-ref rc-tgt 2))
           (eff-bets (assoc-ref tgt 'effectiveBets)))
      (test-assert "Risk contribution detects RV concentration, normalizes to 1.0, and handles #f pairwise corr"
        (and (equal? #t (assoc-ref rc 'ok))
             (> rv-rc 0.70)
             (< (abs (- rc-sum 1.0)) 1e-6)
             (>= (assoc-ref tgt 'divRatio) 1.0)
             (>= (assoc-ref act 'divRatio) 1.0)
             (>= eff-bets 1.0)
             (<= eff-bets 3.0)
             (equal? "RV" (assoc-ref tgt 'topDriverName)))))

    ;; 2. Unit test: gnc:compute-brazil-lookthrough-actual-vs-target (currency, indexer, jurisdiction + override)
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (brl-comm (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (usd-comm (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (b3-ns "B3")
           (us-ns "NASDAQ")
           (wrld-comm (gnc-commodity-new book "WRLD11" b3-ns "WRLD11" "" 1))
           (vwra-comm (gnc-commodity-new book "VWRA" us-ns "VWRA" "" 1))
           (_1 (gnc-commodity-table-insert comm-table wrld-comm))
           (_2 (gnc-commodity-table-insert comm-table vwra-comm))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root" (list (cons 'type ACCT-TYPE-ASSET) (cons 'commodity brl-comm))
                            (list "Tesouro Selic")
                            (list "Tesouro IPCA 2035")
                            (list "ETF WRLD11" (list (cons 'commodity wrld-comm)))
                            (list "ETF VWRA" (list (cons 'commodity vwra-comm)))
                            (list "Custom Override"))))
           (a-cdi (cdr (assoc "Tesouro Selic" accounts)))
           (a-ipca (cdr (assoc "Tesouro IPCA 2035" accounts)))
           (a-b3 (cdr (assoc "ETF WRLD11" accounts)))
           (a-off (cdr (assoc "ETF VWRA" accounts)))
           (a-ovr (cdr (assoc "Custom Override" accounts)))
           (ovr-str (format #f "~a=usd-rf|USD|offshore|na" (gncAccountGetGUID a-ovr)))
           (leaves
            (list
             `((name . "Pos") (targetPct . 30.0) (actualVal . 3000.0)
               (accounts . ,(list (list a-cdi 3000.0 0.0))))
             `((name . "Inflacao") (targetPct . 20.0) (actualVal . 2000.0)
               (accounts . ,(list (list a-ipca 2000.0 20.0))))
             `((name . "Ext B3") (targetPct . 20.0) (actualVal . 2000.0)
               (accounts . ,(list (list a-b3 2000.0 20.0))))
             `((name . "Ext Offshore") (targetPct . 30.0) (actualVal . 3000.0)
               (accounts . ,(list (list a-off 2000.0 20.0)
                                  (list a-ovr 1000.0 10.0))))))
           (lt (gnc:compute-brazil-lookthrough-actual-vs-target leaves brl-comm ovr-str))
           (find-pct (lambda (lst k field)
                       (let ((it (find (lambda (x) (eq? (assoc-ref x 'key) k)) lst)))
                         (if it (assoc-ref it field) 0.0))))
           (curr-l (assoc-ref lt 'currency))
           (idx-l (assoc-ref lt 'indexer))
           (jur-l (assoc-ref lt 'jurisdiction)))
      (test-assert "Brazil look-through classifies BRL/USD, indexers, jurisdiction, and overrides summing to 100%"
        (and (equal? #t (assoc-ref lt 'ok))
             (< (abs (- (find-pct curr-l 'brl 'actualPct) 50.0)) 1e-4)
             (< (abs (- (find-pct curr-l 'usd 'actualPct) 50.0)) 1e-4)
             (< (abs (- (find-pct idx-l 'cdi 'targetPct) 30.0)) 1e-4)
             (< (abs (- (find-pct idx-l 'ipca 'targetPct) 20.0)) 1e-4)
             (< (abs (- (find-pct idx-l 'rf-usd 'targetPct) 10.0)) 1e-4)
             (< (abs (- (find-pct jur-l 'br-local 'actualPct) 50.0)) 1e-4)
             (< (abs (- (find-pct jur-l 'br-b3-fx 'actualPct) 20.0)) 1e-4)
             (< (abs (- (find-pct jur-l 'offshore 'actualPct) 30.0)) 1e-4)
             (< (abs (- (+ (assoc-ref lt 'brazilTotalActualPct) (assoc-ref lt 'offshoreActualPct)) 100.0)) 1e-4)
             (< (abs (- (+ (assoc-ref lt 'brazilTotalTargetPct) (assoc-ref lt 'offshoreTargetPct)) 100.0)) 1e-4))))
    (teardown)

    ;; 3. E2E render, display toggles, and CSV export
    (let* ((env (create-test-env))
           (usd (gnc-commodity-table-lookup
                 (gnc-commodity-table-get-table (gnc-get-current-book))
                 "CURRENCY" "USD"))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET) (cons 'commodity usd))
                            (list "Selic CDI")
                            (list "IPCA Longo")
                            (list "Acoes BR")
                            (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (cdi-a (cdr (assoc "Selic CDI" accounts)))
           (ipca-a (cdr (assoc "IPCA Longo" accounts)))
           (rv-a (cdr (assoc "Acoes BR" accounts)))
           (inc-a (cdr (assoc "Income" accounts)))
           (eq-a (cdr (assoc "Equity" accounts))))
      (env-transfer env 02 01 2025 eq-a cdi-a 4000)
      (env-transfer env 02 01 2025 eq-a ipca-a 2000)
      (env-transfer env 02 01 2025 eq-a rv-a 4000)
      (for-each
       (lambda (mo d1 d2 d3)
         (env-transfer env 15 mo 2025 inc-a cdi-a d1)
         (env-transfer env 15 mo 2025 inc-a ipca-a d2)
         (env-transfer env 15 mo 2025 inc-a rv-a d3))
       '(2 3 4 5 6)
       '(40 42 41 43 42)
       '(50 -30 60 20 40)
       '(300 -280 420 -200 350))
      (let ((options (gnc:make-report-options asset-allocation-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 30 06 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "Allocation" "Next Contribution Cash" 2000.0)
        (set-option! options "Allocation" "Target Allocations"
                     (alloc-spec (alloc-macro-pair cdi-a 50.0 "CDI")
                                 (alloc-macro-pair ipca-a 20.0 "IPCA")
                                 (alloc-macro-pair rv-a 30.0 "RV BR")))
        (set-option! options "Macro Classes" "Macro Classes"
                     "CDI=50.00;IPCA=20.00;RV BR=30.00")
        (let* ((html (gnc:options->render asset-allocation-uuid options
                                          "test-asset-allocation" "phase16-e2e"))
               (template (gnc:find-report-template asset-allocation-uuid))
               (report-id (gnc:make-report asset-allocation-uuid options))
               (report-obj (gnc-report-find report-id))
               (doc ((gnc:report-template-export-thunk template) report-obj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "Phase 16 E2E renders look-through card, risk contribution card, and Next Contribution Simulator without Sharpe/opt widgets"
            (and (string-contains html "aa-lookthrough-card")
                 (string-contains html "aa-risk-contrib-card")
                 (string-contains html "id='aa-risk-tbl'")
                 (string-contains html "-sim-cash")
                 (string-contains html "-sim-panel")
                 (string-contains html "id='aa-corr-tbl'")
                 (not (string-contains html "Sharpe (vs CDI)"))
                 (not (string-contains html "Efficient Frontier"))
                 (not (string-contains html "Macro Class Portfolio Optimization"))
                 (not (string-contains html "Macro Class Contribution Planner"))
                 (not (string-contains html "-target-src"))))
          (test-assert "Phase 16 CSV export includes Next Contribution, Look-Through, and Risk Contribution sections"
            (and (string? csv)
                 (string-contains csv "\"Next Contribution\"")
                 (string-contains csv "\"Dimension\"")
                 (string-contains csv "\"Risk Contribution\""))))
        (set-option! options "Display" "Show Brazil look-through exposure" #f)
        (set-option! options "Display" "Show risk contribution (Target vs Actual)" #f)
        (let ((html-off (gnc:options->render asset-allocation-uuid options
                                             "test-asset-allocation" "phase16-toggles-off")))
          (test-assert "Disabling Phase 16 Display toggles hides look-through and risk contribution cards"
            (and (not (string-contains html-off "aa-lookthrough-card"))
                 (not (string-contains html-off "aa-risk-contrib-card"))
                 (not (string-contains html-off "id='aa-risk-tbl'"))))))
      (teardown))))
