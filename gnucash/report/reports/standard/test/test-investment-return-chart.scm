;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-investment-return-chart.scm: Tests for Investment Return
;; Over Time (TWR) chart report.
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
(use-modules (gnucash report))
(use-modules (gnucash report stylesheets plain))
(use-modules (gnucash reports standard investment-return-chart))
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
  (test-begin "test-investment-return-chart")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (null-test)
  (stock-twr-with-contribution-test)
  (asset-interest-twr-test)
  (parent-weighted-twr-test)
  (internal-transfer-test)
  (bank-account-twr-test)
  (stale-price-large-deposit-test)
  (missing-initial-price-test)
  (deep-leaf-stock-selection-test)
  (zero-to-first-deposit-stale-price-test)
  (excluded-income-expense-accounts-test)
  (multisplit-edge-cases-test)
  (liquidation-and-boundary-edge-cases-test)
  (cdi-out-of-range-cache-test)
  (benchmark-cdi-and-ticker-test)
  (report-action-anchor-test)
  (csv-export-test)
  (xirr-and-risk-metrics-unit-test)
  (phase2-summary-and-drawdown-report-test)
  (phase3-math-unit-test)
  (phase3-ipca-rolling-heatmap-report-test)
  (phase5-attribution-unit-test)
  (phase5-macro-grouping-and-attribution-report-test)
  (test-end "test-investment-return-chart"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (null-test)
  (test-group-with-cleanup "null-test"
    (let* ((book (gnc-get-current-book))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (test-assert "null-test renders"
        (gnc:options->sxml investment-return-chart-uuid options
                           "test-investment-return-chart" "null-test"
                           #:strip-tag "script")))
    (teardown)))

(define (setup-stock-contribution-env)
  (let* ((env (create-test-env))
         (book (gnc-get-current-book))
         (USD (gnc-default-report-currency))
         (comm-table (gnc-commodity-table-get-table book))
         (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
         (structure
          (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                (list "Broker"
                      (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK))))
                (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
         (account-alist (env-create-account-structure-alist env structure))
         (bank (cdr (assoc "Bank" account-alist)))
         (equity (cdr (assoc "Equity" account-alist)))
         (aapl (cdr (assoc "AAPL" account-alist))))
    (gnc-commodity-table-insert comm-table AAPL)
    (xaccAccountSetCommodity aapl AAPL)

    (env-transfer env 01 01 2020 equity bank 10000)
    ;; Day 1: Buy 10 AAPL @ $100 ($1000)
    (env-create-multisplit-transaction
     env 01 01 2020
     (list (vector bank -1000 -1000)
           (vector aapl  1000    10))
     #:description "buy 10 AAPL @ $100")
    ;; Day 2: Price is $110 (+10%), buy 10 more AAPL @ $110 ($1100 deposit)
    (env-create-multisplit-transaction
     env 02 01 2020
     (list (vector bank -1100 -1100)
           (vector aapl  1100    10))
     #:description "buy 10 AAPL @ $110")
    ;; Day 3: Price rises to $121 (+10% on total -> cumulative TWR +21.00%)
    (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 121)
    account-alist))

(define (stock-twr-with-contribution-test)
  (test-group-with-cleanup "stock-twr-with-contribution"
    (let* ((account-alist (setup-stock-contribution-env))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-general "Report's currency"
                   (gnc-default-report-currency))
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "stock-twr" #:strip-tag "script")))
        (test-equal "headers"
          '("Date" "AAPL")
          (sxml->table-row-col sxml 1 0 #f))
        (test-equal "day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "day 2 10.00%"
          '("2020-01-02" "10.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "day 3 21.00%"
          '("2020-01-03" "21.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (asset-interest-twr-test)
  (test-group-with-cleanup "asset-interest-twr"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (structure
            (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "BondAsset" (list (cons 'type ACCT-TYPE-ASSET)))
                  (list "Income" (list (cons 'type ACCT-TYPE-INCOME)))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (bond (cdr (assoc "BondAsset" account-alist)))
           (income (cdr (assoc "Income" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (env-transfer env 01 01 2020 equity bank 5000)
      (env-transfer env 01 01 2020 bank bond 1000)
      (env-transfer env 02 01 2020 income bond 50)
      (env-transfer env 03 01 2020 bank bond 200)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list bond))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "asset-interest" #:strip-tag "script")))
        (test-equal "day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "day 2 5.00% interest"
          '("2020-01-02" "5.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "day 3 5.00% after deposit"
          '("2020-01-03" "5.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (parent-weighted-twr-test)
  (test-group-with-cleanup "parent-weighted-twr"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STKA (gnc-commodity-new book "Stock A" "NASDAQ" "STKA" "" 1))
           (STKB (gnc-commodity-new book "Stock B" "NASDAQ" "STKB" "" 1))
           (structure
            (list "Investments" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "StockA" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "StockB" (list (cons 'type ACCT-TYPE-STOCK)))))
           (account-alist (env-create-account-structure-alist env structure))
           (investments (cdr (assoc "Investments" account-alist)))
           (stock-a (cdr (assoc "StockA" account-alist)))
           (stock-b (cdr (assoc "StockB" account-alist)))
           (bank (env-create-root-account env ACCT-TYPE-BANK USD))
           (equity (env-create-root-account env ACCT-TYPE-EQUITY USD)))
      (gnc-commodity-table-insert comm-table STKA)
      (gnc-commodity-table-insert comm-table STKB)
      (xaccAccountSetCommodity stock-a STKA)
      (xaccAccountSetCommodity stock-b STKB)

      (env-transfer env 01 01 2020 equity bank 10000)
      ;; Initial allocation: StockA = $1000 (25%), StockB = $3000 (75%)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector stock-a 1000 10)))
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -3000 -3000)
             (vector stock-b 3000 30)))
      ;; Day 2: StockA +20% ($120), StockB 0% ($100) => weighted return = +5.00%
      (gnc-pricedb-create USD STKA (gnc-dmy2time64 02 01 2020) 120)
      (gnc-pricedb-create USD STKB (gnc-dmy2time64 02 01 2020) 100)

      ;; 1) Parent selected directly without selecting children
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 02 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list investments))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)

        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "parent-only" #:strip-tag "script")))
          (test-equal "parent-only headers"
            '("Date" "Investments")
            (sxml->table-row-col sxml 1 0 #f))
          (test-equal "parent-only day 1"
            '("2020-01-01" "0.00%")
            (sxml->table-row-col sxml 1 1 #f))
          (test-equal "parent-only weighted 5.00%"
            '("2020-01-02" "5.00%")
            (sxml->table-row-col sxml 1 2 #f))))

      ;; 2) Parent + children selected with Levels of Subaccounts = 1
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 02 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts"
                     (list investments stock-a stock-b))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 1)
        (set-option! options gnc:pagename-display "Show table" #t)

        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "parent-level-1" #:strip-tag "script")))
          (test-equal "level-1 weighted 5.00%"
            '("2020-01-02" "5.00%")
            (sxml->table-row-col sxml 1 2 #f))))

      ;; 3) Children + Consolidated Portfolio
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 02 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts"
                     (list investments stock-a stock-b))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show Consolidated Portfolio" #t)
        (set-option! options gnc:pagename-display "Show table" #t)

        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "consolidated" #:strip-tag "script")))
          (test-equal "consolidated headers"
            '("Date" "StockA" "StockB" "Total Portfolio")
            (sxml->table-row-col sxml 1 0 #f))
          (test-equal "consolidated day 2"
            '("2020-01-02" "20.00%" "0.00%" "5.00%")
            (sxml->table-row-col sxml 1 2 #f)))))
    (teardown)))

(define (internal-transfer-test)
  (test-group-with-cleanup "internal-transfer"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STKA (gnc-commodity-new book "Stock A" "NASDAQ" "STKA" "" 1))
           (structure
            (list "Investments" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "BrokerCash" (list (cons 'type ACCT-TYPE-ASSET)))
                  (list "StockA" (list (cons 'type ACCT-TYPE-STOCK)))))
           (account-alist (env-create-account-structure-alist env structure))
           (investments (cdr (assoc "Investments" account-alist)))
           (cash (cdr (assoc "BrokerCash" account-alist)))
           (stock-a (cdr (assoc "StockA" account-alist)))
           (bank (env-create-root-account env ACCT-TYPE-BANK USD))
           (equity (env-create-root-account env ACCT-TYPE-EQUITY USD))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (gnc-commodity-table-insert comm-table STKA)
      (xaccAccountSetCommodity stock-a STKA)

      (env-transfer env 01 01 2020 equity bank 5000)
      ;; Day 1: External deposit $1000 into BrokerCash
      (env-transfer env 01 01 2020 bank cash 1000)
      ;; Day 2: Internal transfer $500 from BrokerCash to buy 5 STKA @ $100
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector cash -500 -500)
             (vector stock-a 500 5)))
      ;; Day 3: STKA rises to $110 ($550 stock + $500 cash = $1050 => +5.00%)
      (gnc-pricedb-create USD STKA (gnc-dmy2time64 03 01 2020) 110)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list investments))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "internal-transfer" #:strip-tag "script")))
        (test-equal "day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "day 2 internal transfer stays 0.00%"
          '("2020-01-02" "0.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "day 3 5.00%"
          '("2020-01-03" "5.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (bank-account-twr-test)
  (test-group-with-cleanup "bank-account-twr"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (structure
            (list "BankFolder" (list (cons 'type ACCT-TYPE-BANK))
                  (list "SavingsCDB" (list (cons 'type ACCT-TYPE-BANK)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank-folder (cdr (assoc "BankFolder" account-alist)))
           (savings (cdr (assoc "SavingsCDB" account-alist)))
           (wallet (env-create-root-account env ACCT-TYPE-CASH USD))
           (income (env-create-root-account env ACCT-TYPE-INCOME USD))
           (equity (env-create-root-account env ACCT-TYPE-EQUITY USD))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (env-transfer env 01 01 2020 equity wallet 5000)
      (env-transfer env 01 01 2020 wallet savings 1000)
      (env-transfer env 02 01 2020 income savings 50)
      (env-transfer env 03 01 2020 wallet savings 500)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list bank-folder))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "bank-account" #:strip-tag "script")))
        (test-equal "bank headers"
          '("Date" "BankFolder")
          (sxml->table-row-col sxml 1 0 #f))
        (test-equal "bank day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "bank day 2 5.00% interest"
          '("2020-01-02" "5.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "bank day 3 5.00% after deposit"
          '("2020-01-03" "5.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (stale-price-large-deposit-test)
  (test-group-with-cleanup "stale-price-large-deposit"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (structure
            (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Broker"
                        (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK))))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (gnc-commodity-table-insert comm-table AAPL)
      (xaccAccountSetCommodity aapl AAPL)

      (env-transfer env 01 01 2020 equity bank 50000)
      ;; Day 1: Buy 10 AAPL @ $100 (adds $100 to PriceDB)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector aapl  1000    10))
       #:pricedb? #t)
      ;; Day 2: Buy 100 AAPL @ $105 without updating PriceDB (stale $100)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector bank -10500 -10500)
             (vector aapl  10500    100))
       #:pricedb? #f)
      ;; Day 3: PriceDB updates to $110 (+10%)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 110)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "stale-price" #:strip-tag "script")))
        (test-equal "stale price day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "stale price day 2 stays 0.00% (not -50.00%)"
          '("2020-01-02" "0.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "stale price day 3 10.00%"
          '("2020-01-03" "10.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (missing-initial-price-test)
  (test-group-with-cleanup "missing-initial-price"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (structure
            (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Broker"
                        (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK))))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (gnc-commodity-table-insert comm-table AAPL)
      (xaccAccountSetCommodity aapl AAPL)

      (env-transfer env 01 01 2020 equity bank 5000)
      ;; Day 1: Buy 10 AAPL without any PriceDB price
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector aapl  1000    10))
       #:pricedb? #f)
      ;; Day 2: PriceDB gets $100; Day 3: $110 (+10%)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 02 01 2020) 100)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 110)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "missing-initial-price" #:strip-tag "script")))
        (test-equal "missing initial price day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "missing initial price day 2 0.00% (not -100%)"
          '("2020-01-02" "0.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "missing initial price day 3 10.00%"
          '("2020-01-03" "10.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (deep-leaf-stock-selection-test)
  (test-group-with-cleanup "deep-leaf-stock-selection"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (PETR4 (gnc-commodity-new book "Petrobras" "B3" "PETR4" "" 1))
           (structure
            (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Investments" (list (cons 'type ACCT-TYPE-ASSET))
                        (list "Stocks" (list (cons 'type ACCT-TYPE-ASSET))
                              (list "PETR4" (list (cons 'type ACCT-TYPE-STOCK)))))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (petr4 (cdr (assoc "PETR4" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (gnc-commodity-table-insert comm-table PETR4)
      (xaccAccountSetCommodity petr4 PETR4)

      (env-transfer env 01 01 2020 equity bank 5000)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector petr4 1000   100)))
      (gnc-pricedb-create USD PETR4 (gnc-dmy2time64 02 01 2020) 11)

      ;; Select ONLY the depth-4 leaf STOCK account, leaving Levels of Subaccounts at default (2)
      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 02 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list petr4))
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "deep-leaf-stock" #:strip-tag "script")))
        (test-equal "deep leaf headers"
          '("Date" "PETR4")
          (sxml->table-row-col sxml 1 0 #f))
        (test-equal "deep leaf day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "deep leaf day 2 10.00%"
          '("2020-01-02" "10.00%")
          (sxml->table-row-col sxml 1 2 #f))))
    (teardown)))

(define (zero-to-first-deposit-stale-price-test)
  (test-group-with-cleanup "zero-to-first-deposit-stale-price"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (structure
            (list "Assets" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Broker"
                        (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK))))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (gnc-commodity-table-insert comm-table AAPL)
      (xaccAccountSetCommodity aapl AAPL)

      (env-transfer env 01 01 2020 equity bank 5000)
      ;; Day 1: Account has 0 balance while PriceDB already has an older price $90
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 01 01 2020) 90)
      ;; Day 2: First purchase of 10 AAPL @ $100 (CF = $1000) without updating PriceDB
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector bank -1000 -1000)
             (vector aapl  1000    10))
       #:pricedb? #f)
      ;; Day 3: PriceDB updates to $102 (+2.00% over $100 cost basis)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 102)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "zero-to-first-deposit" #:strip-tag "script")))
        (test-equal "zero-to-first-deposit day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "zero-to-first-deposit day 2 0.00%"
          '("2020-01-02" "0.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "zero-to-first-deposit day 3 2.00% (not 13.33%)"
          '("2020-01-03" "2.00%")
          (sxml->table-row-col sxml 1 3 #f))))
    (teardown)))

(define (excluded-income-expense-accounts-test)
  (test-group-with-cleanup "excluded-income-expense-accounts"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Savings" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Income" (list (cons 'type ACCT-TYPE-INCOME))
                        (list "Interest")
                        (list "Salary"))
                  (list "Expenses" (list (cons 'type ACCT-TYPE-EXPENSE))
                        (list "Tax")
                        (list "Groceries"))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (savings (cdr (assoc "Savings" account-alist)))
           (interest (cdr (assoc "Interest" account-alist)))
           (salary (cdr (assoc "Salary" account-alist)))
           (tax (cdr (assoc "Tax" account-alist)))
           (groceries (cdr (assoc "Groceries" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      ;; Day 1: Initial deposit $1000 from Equity -> Savings (0.00%)
      (env-transfer env 01 01 2020 equity savings 1000)
      ;; Day 2: Deselected Income:Salary $1000 -> Savings (external deposit, stays 0.00%, base $2000)
      (env-transfer env 02 01 2020 salary savings 1000)
      ;; Day 3: Selected Income:Interest $100 -> Savings (+5.00% on $2000, base $2100)
      (env-transfer env 03 01 2020 interest savings 100)
      ;; Day 4: Deselected Expenses:Groceries $500 <- Savings (external withdrawal, stays 5.00%, base $1600)
      (env-transfer env 04 01 2020 savings groceries 500)
      ;; Day 5: Selected Expenses:Tax $16 <- Savings (-1.00% fee on $1600 -> 1.05 * 0.99 - 1 = 3.95%)
      (env-transfer env 05 01 2020 savings tax 16)

      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 05 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list savings))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-accounts "Income/Expense Accounts in Return"
                   (list interest tax))
      (set-option! options gnc:pagename-display "Show table" #t)

      (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                     "test-investment-return-chart"
                                     "excluded-inc-exp" #:strip-tag "script")))
        (test-equal "day 1 0.00%"
          '("2020-01-01" "0.00%")
          (sxml->table-row-col sxml 1 1 #f))
        (test-equal "day 2 deselected salary treated as cash flow"
          '("2020-01-02" "0.00%")
          (sxml->table-row-col sxml 1 2 #f))
        (test-equal "day 3 selected interest +5.00%"
          '("2020-01-03" "5.00%")
          (sxml->table-row-col sxml 1 3 #f))
        (test-equal "day 4 deselected groceries treated as withdrawal"
          '("2020-01-04" "5.00%")
          (sxml->table-row-col sxml 1 4 #f))
        (test-equal "day 5 selected tax -1.00% -> 3.95%"
          '("2020-01-05" "3.95%")
          (sxml->table-row-col sxml 1 5 #f))))
    (teardown)))

(define (multisplit-edge-cases-test)
  (test-group-with-cleanup "multisplit-edge-cases"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Checking" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "CDBs" (list (cons 'type ACCT-TYPE-ASSET))
                        (list "CDB1" (list (cons 'type ACCT-TYPE-ASSET)))
                        (list "CDB2" (list (cons 'type ACCT-TYPE-ASSET))))
                  (list "CDBFee" (list (cons 'type ACCT-TYPE-ASSET)))
                  (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Income" (list (cons 'type ACCT-TYPE-INCOME))
                        (list "Interest")
                        (list "Dividend")
                        (list "CapGain"))
                  (list "Expenses" (list (cons 'type ACCT-TYPE-EXPENSE))
                        (list "IRRF")
                        (list "Fee"))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (checking (cdr (assoc "Checking" account-alist)))
           (cdb1 (cdr (assoc "CDB1" account-alist)))
           (cdb2 (cdr (assoc "CDB2" account-alist)))
           (cdb-fee (cdr (assoc "CDBFee" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (interest (cdr (assoc "Interest" account-alist)))
           (dividend (cdr (assoc "Dividend" account-alist)))
           (capgain (cdr (assoc "CapGain" account-alist)))
           (irrf (cdr (assoc "IRRF" account-alist)))
           (fee (cdr (assoc "Fee" account-alist)))
           (equity (cdr (assoc "Equity" account-alist))))
      (gnc-commodity-table-insert comm-table AAPL)
      (xaccAccountSetCommodity aapl AAPL)
      (env-transfer env 01 01 2020 equity checking 50000)

      ;; 1) Sibling interest + IRRF split across CDB1 (1000) and CDB2 (2000)
      (env-transfer env 01 01 2020 checking cdb1 1000)
      (env-transfer env 01 01 2020 checking cdb2 2000)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector interest -150 -150)
             (vector irrf       25   25)
             (vector cdb1       50   50)
             (vector cdb2       75   75))
       #:currency USD)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 02 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list cdb1 cdb2))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show Consolidated Portfolio" #t)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "ms-sibling-irrf" #:strip-tag "script")))
          (test-equal "sibling irrf headers"
            '("Date" "CDB1" "CDB2" "Total Portfolio")
            (sxml->table-row-col sxml 1 0 #f))
          (test-equal "sibling irrf day 2"
            '("2020-01-02" "5.00%" "3.75%" "4.17%")
            (sxml->table-row-col sxml 1 2 #f))))

      ;; 2) Buy with brokerage fee from zero and on existing position
      ;; Day 1: empty (0.00%)
      ;; Day 2: Buy 10 AAPL @ 100 + 20 fee (CF=1020, fee=-20 -> -1.96%)
      ;; Day 3: Buy 10 AAPL @ 100 + 20 fee (1000/1020 * 2000/2020 - 1 = -2.93%)
      ;; Day 4: PriceDB -> 110 (+10% -> +6.78%)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector checking -1020 -1020)
             (vector aapl      1000    10)
             (vector fee         20    20))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 02 01 2020) 100)
      (env-create-multisplit-transaction
       env 03 01 2020
       (list (vector checking -1020 -1020)
             (vector aapl      1000    10)
             (vector fee         20    20))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 100)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 04 01 2020) 110)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 04 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "ms-buy-fee" #:strip-tag "script")))
          (test-equal "buy fee day 1"
            '("2020-01-01" "0.00%")
            (sxml->table-row-col sxml 1 1 #f))
          (test-equal "buy fee day 2"
            '("2020-01-02" "-1.96%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "buy fee day 3"
            '("2020-01-03" "-2.93%")
            (sxml->table-row-col sxml 1 3 #f))
          (test-equal "buy fee day 4"
            '("2020-01-04" "6.78%")
            (sxml->table-row-col sxml 1 4 #f))))

      ;; 3) Partial redemption with IRRF
      (env-transfer env 01 01 2020 checking cdb-fee 1000)
      (env-transfer env 02 01 2020 interest cdb-fee 100)
      (env-create-multisplit-transaction
       env 03 01 2020
       (list (vector checking 539  539)
             (vector irrf      11   11)
             (vector cdb-fee -550 -550)))
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 03 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list cdb-fee))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "ms-redemption-irrf" #:strip-tag "script")))
          (test-equal "redemption irrf day 2 10.00%"
            '("2020-01-02" "10.00%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "redemption irrf day 3 8.90%"
            '("2020-01-03" "8.90%")
            (sxml->table-row-col sxml 1 3 #f))))

      ;; 4) Dummy 0-share/0-value dividend split on AAPL + 5) 5-split stock sale with capgain & fee
      ;; Reset a fresh sub-period starting 2021-01-01 using AAPL (20 shares held -> sell down or use fresh book):
      )
    (teardown))
  ;; Separate clean books for 4) dummy dividend split and 5) 5-split realized capgain sale
  (test-group-with-cleanup "multisplit-dummy-dividend-and-capgain"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (MSFT (gnc-commodity-new book "Microsoft" "NASDAQ" "MSFT" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Checking" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "MSFT" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Income" (list (cons 'type ACCT-TYPE-INCOME))
                        (list "Dividend")
                        (list "CapGain"))
                  (list "Expenses" (list (cons 'type ACCT-TYPE-EXPENSE))
                        (list "Fee"))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (checking (cdr (assoc "Checking" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (msft (cdr (assoc "MSFT" account-alist)))
           (dividend (cdr (assoc "Dividend" account-alist)))
           (capgain (cdr (assoc "CapGain" account-alist)))
           (fee (cdr (assoc "Fee" account-alist)))
           (equity (cdr (assoc "Equity" account-alist))))
      (gnc-commodity-table-insert comm-table AAPL)
      (gnc-commodity-table-insert comm-table MSFT)
      (xaccAccountSetCommodity aapl AAPL)
      (xaccAccountSetCommodity msft MSFT)
      (env-transfer env 01 01 2020 equity checking 50000)

      ;; 4) Dummy 0-share/0-value dividend split
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector checking -1000 -1000)
             (vector aapl      1000    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 01 01 2020) 100)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector checking  50  50)
             (vector aapl       0   0)
             (vector dividend -50 -50))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 03 01 2020) 110)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 03 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "ms-dummy-div" #:strip-tag "script")))
          (test-equal "dummy div day 2 0.00%"
            '("2020-01-02" "0.00%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "dummy div day 3 10.00%"
            '("2020-01-03" "10.00%")
            (sxml->table-row-col sxml 1 3 #f))))

      ;; 5) 5-split stock sale with realized capital gain + brokerage fee
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector checking -1000 -1000)
             (vector msft      1000    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD MSFT (gnc-dmy2time64 01 01 2020) 100)
      (gnc-pricedb-create USD MSFT (gnc-dmy2time64 02 01 2020) 120)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector checking 588 588)
             (vector fee       12  12)
             (vector msft    -600  -5)
             (vector msft     100   0)
             (vector capgain -100 -100))
       #:pricedb? #f)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 03 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list msft))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "ms-5split-sale" #:strip-tag "script")))
          (test-equal "5-split sale day 2 18.80%"
            '("2020-01-02" "18.80%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "5-split sale day 3 stays 18.80%"
            '("2020-01-03" "18.80%")
            (sxml->table-row-col sxml 1 3 #f)))))
    (teardown)))

(define (liquidation-and-boundary-edge-cases-test)
  (test-group-with-cleanup "liquidation-and-boundary-edge-cases"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (AAPL (gnc-commodity-new book "Apple" "NASDAQ" "AAPL" "" 1))
           (GOOG (gnc-commodity-new book "Google" "NASDAQ" "GOOG" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "AAPL" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "GOOG" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "CDB" (list (cons 'type ACCT-TYPE-ASSET)))
                  (list "CDBLoss" (list (cons 'type ACCT-TYPE-ASSET)))
                  (list "Income" (list (cons 'type ACCT-TYPE-INCOME))
                        (list "Interest"))
                  (list "Expenses" (list (cons 'type ACCT-TYPE-EXPENSE))
                        (list "Fee")
                        (list "Loss"))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (goog (cdr (assoc "GOOG" account-alist)))
           (cdb (cdr (assoc "CDB" account-alist)))
           (cdb-loss (cdr (assoc "CDBLoss" account-alist)))
           (interest (cdr (assoc "Interest" account-alist)))
           (fee (cdr (assoc "Fee" account-alist)))
           (loss (cdr (assoc "Loss" account-alist)))
           (equity (cdr (assoc "Equity" account-alist))))
      (gnc-commodity-table-insert comm-table AAPL)
      (gnc-commodity-table-insert comm-table GOOG)
      (xaccAccountSetCommodity aapl AAPL)
      (xaccAccountSetCommodity goog GOOG)
      (env-transfer env 01 01 2020 equity bank 50000)

      ;; 1) Full liquidation with stale PriceDB + re-entry
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector aapl  1000    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 01 01 2020) 100)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector bank  1200 1200)
             (vector aapl -1200  -10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 04 01 2020
       (list (vector bank -1500 -1500)
             (vector aapl  1500    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 04 01 2020) 150)
      (gnc-pricedb-create USD AAPL (gnc-dmy2time64 05 01 2020) 165)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 05 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "full-liquidation" #:strip-tag "script")))
          (test-equal "liquidation day 1 0.00%"
            '("2020-01-01" "0.00%")
            (sxml->table-row-col sxml 1 1 #f))
          (test-equal "liquidation day 2 20.00% despite stale price"
            '("2020-01-02" "20.00%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "liquidation day 3 stays 20.00%"
            '("2020-01-03" "20.00%")
            (sxml->table-row-col sxml 1 3 #f))
          (test-equal "re-entry day 4 stays 20.00%"
            '("2020-01-04" "20.00%")
            (sxml->table-row-col sxml 1 4 #f))
          (test-equal "re-entry day 5 rises to 32.00%"
            '("2020-01-05" "32.00%")
            (sxml->table-row-col sxml 1 5 #f))))

      ;; 2) Missing initial price + 2nd deposit
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector goog  1000    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD GOOG (gnc-dmy2time64 02 01 2020) 100)
      (env-create-multisplit-transaction
       env 02 01 2020
       (list (vector bank -1000 -1000)
             (vector goog  1000    10))
       #:pricedb? #f)
      (gnc-pricedb-create USD GOOG (gnc-dmy2time64 03 01 2020) 100)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 03 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list goog))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "missing-init-2nd-dep" #:strip-tag "script")))
          (test-equal "missing init + 2nd dep day 1 0.00%"
            '("2020-01-01" "0.00%")
            (sxml->table-row-col sxml 1 1 #f))
          (test-equal "missing init + 2nd dep day 2 0.00%"
            '("2020-01-02" "0.00%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "missing init + 2nd dep day 3 0.00% (not 100%)"
            '("2020-01-03" "0.00%")
            (sxml->table-row-col sxml 1 3 #f))))

      ;; 3) Tiny residual balance + large deposit + separate fee on same day
      (env-transfer env 01 01 2020 bank cdb 5)
      (env-transfer env 02 01 2020 bank cdb 10000)
      (env-transfer env 02 01 2020 cdb fee 15)
      (env-transfer env 03 01 2020 interest cdb 999)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 03 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list cdb))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "tiny-residual-fee" #:strip-tag "script")))
          (test-equal "tiny residual day 2 -0.15% (not -100%)"
            '("2020-01-02" "-0.15%")
            (sxml->table-row-col sxml 1 2 #f))
          (test-equal "tiny residual day 3 9.84%"
            '("2020-01-03" "9.84%")
            (sxml->table-row-col sxml 1 3 #f))))

      ;; 4) Genuine total loss (zero holdings with cf = 0)
      (env-transfer env 01 01 2020 bank cdb-loss 100)
      (env-transfer env 02 01 2020 cdb-loss loss 100)
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 02 01 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list cdb-loss))
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #t)
        (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart"
                                       "genuine-total-loss" #:strip-tag "script")))
          (test-equal "total loss day 2 -100.00%"
            '("2020-01-02" "-100.00%")
            (sxml->table-row-col sxml 1 2 #f)))))
    (teardown)))

(define (cdi-out-of-range-cache-test)
  (test-group-with-cleanup "cdi-out-of-range-cache"
    (let* ((account-alist (setup-stock-contribution-env))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (bench-dir (gnc-build-userdata-path "benchmarks"))
           (cdi-path (string-append bench-dir "/CDI.csv"))
           (cdi-csv (string-append
                     "# fetched: 2019-12-20..2019-12-30\n"
                     "date,value\n"
                     "2019-12-30,0.02\n"))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)
      (set-option! options "Benchmarks" "Show CDI" #t)

      (with-temp-file cdi-path cdi-csv
        (lambda ()
          (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                         "test-investment-return-chart"
                                         "cdi-out-of-range" #:strip-tag "script")))
            (test-equal "out-of-range cdi omitted from headers"
              '("Date" "AAPL")
              (sxml->table-row-col sxml 1 0 #f))))))
    (teardown)))

(define (ensure-dir path)
  (unless (file-exists? path)
    (ensure-dir (dirname path))
    (mkdir path)))

(define (with-temp-file path content thunk)
  (let ((had-prev? (file-exists? path))
        (prev-content #f))
    (when had-prev?
      (set! prev-content
        (call-with-input-file path
          (lambda (p)
            (let lp ((acc '()))
              (let ((c (read-char p)))
                (if (eof-object? c)
                    (list->string (reverse acc))
                    (lp (cons c acc)))))))))
    (dynamic-wind
      (lambda ()
        (ensure-dir (dirname path))
        (call-with-output-file path
          (lambda (p) (display content p))))
      thunk
      (lambda ()
        (if had-prev?
            (call-with-output-file path
              (lambda (p) (display prev-content p)))
            (when (file-exists? path)
              (delete-file path)))))))

(define (benchmark-cdi-and-ticker-test)
  (test-group-with-cleanup "benchmark-cdi-and-ticker"
    (let* ((account-alist (setup-stock-contribution-env))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (bench-dir (gnc-build-userdata-path "benchmarks"))
           (cdi-path (string-append bench-dir "/CDI.csv"))
           (ibov-path (string-append bench-dir "/IBOVESPA.csv"))
           (divo-path (string-append bench-dir "/YAHOO_DIVO11.SA.csv"))
           (cdi-csv (string-append
                     "# fetched: 2019-12-22..2020-01-03\n"
                     "date,value\n"
                     "2020-01-01,10.0\n"
                     "2020-01-02,10.0\n"
                     "2020-01-03,10.0\n"))
           (ibov-csv (string-append
                      "# fetched: 2019-12-22..2020-01-03\n"
                      "date,value\n"
                      "2020-01-01,100000\n"
                      "2020-01-02,105000\n"
                      "2020-01-03,110000\n"))
           (divo-csv (string-append
                      "# fetched: 2019-12-22..2020-01-03\n"
                      "date,value\n"
                      "2020-01-01,50\n"
                      "2020-01-02,51\n"
                      "2020-01-03,55\n"))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
      (set-option! options gnc:pagename-display "Show table" #t)
      (set-option! options "Benchmarks" "Show CDI" #t)
      (set-option! options "Benchmarks" "Show IBOVESPA" #t)
      (set-option! options "Benchmarks" "Custom Yahoo Finance Tickers" "DIVO11.SA")

      (with-temp-file cdi-path cdi-csv
        (lambda ()
          (with-temp-file ibov-path ibov-csv
            (lambda ()
              (with-temp-file divo-path divo-csv
                (lambda ()
                  (let ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                                 "test-investment-return-chart"
                                                 "benchmark-cdi-ticker"
                                                 #:strip-tag "script")))
                    (test-equal "benchmark headers"
                      '("Date" "AAPL" "CDI" "IBOVESPA" "DIVO11.SA")
                      (sxml->table-row-col sxml 1 0 #f))
                    (test-equal "benchmark day 1 all 0.00%"
                      '("2020-01-01" "0.00%" "0.00%" "0.00%" "0.00%")
                      (sxml->table-row-col sxml 1 1 #f))
                    (test-equal "benchmark day 2"
                      '("2020-01-02" "10.00%" "10.00%" "5.00%" "2.00%")
                      (sxml->table-row-col sxml 1 2 #f))
                    (test-equal "benchmark day 3"
                      '("2020-01-03" "21.00%" "21.00%" "10.00%" "10.00%")
                      (sxml->table-row-col sxml 1 3 #f)))

                  (let* ((template (gnc:find-report-template investment-return-chart-uuid))
                         (report-id (gnc:make-report investment-return-chart-uuid options))
                         (report (gnc-report-find report-id))
                         (export-thunk (gnc:report-template-export-thunk template))
                         (document (export-thunk report 'csv)))
                    (test-assert "benchmark csv has no export error"
                      (not (gnc:html-document-export-error document)))
                    (test-equal "benchmark csv matches series"
                      (string-append
                       "\"Date\",\"AAPL\",\"CDI\",\"IBOVESPA\",\"DIVO11.SA\"\n"
                       "\"2020-01-01\",0.0,0.0,0.0,0.0\n"
                       "\"2020-01-02\",10.0,10.0,5.0,2.0\n"
                       "\"2020-01-03\",21.0,21.0,10.0,10.0")
                      (gnc:html-document-export-string document))))))))))
    (teardown)))

(define (report-action-anchor-test)
  (test-group-with-cleanup "report-action-anchor"
    (let* ((book (gnc-get-current-book))
           (options (gnc:make-report-options investment-return-chart-uuid))
           (report-id (gnc:make-report investment-return-chart-uuid options))
           (report (gnc-report-find report-id))
           (calls 0)
           (url (gnc:make-report-action-anchor
                 report
                 (lambda () (set! calls (1+ calls)))))
           (id-str (substring url (string-contains url "id=")))
           (pipe-pos (string-index id-str #\|))
           (hash-pos (string-index id-str #\# pipe-pos))
           (anchor-id (string->number
                       (substring id-str (1+ pipe-pos)
                                  (or hash-pos (string-length id-str))))))
      (test-equal "first invocation returns src-id"
        report-id
        (gnc:report-get-linked-report report-id anchor-id))
      (test-equal "second invocation returns src-id without re-running thunk"
        report-id
        (gnc:report-get-linked-report report-id anchor-id))
      (test-equal "thunk invoked exactly once"
        1
        calls))
    (teardown)))

(define (csv-export-test)
  (test-group-with-cleanup "csv-export"
    (let* ((account-alist (setup-stock-contribution-env))
           (aapl (cdr (assoc "AAPL" account-alist)))
           (options (gnc:make-report-options investment-return-chart-uuid)))
      (set-option! options gnc:pagename-general "Start Date"
                   (cons 'absolute (gnc-dmy2time64 01 01 2020)))
      (set-option! options gnc:pagename-general "End Date"
                   (cons 'absolute (gnc-dmy2time64 03 01 2020)))
      (set-option! options gnc:pagename-general "Step Size" 'DayDelta)
      (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
      (set-option! options gnc:pagename-accounts "Accounts" (list aapl))
      (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)

      (let* ((template (gnc:find-report-template investment-return-chart-uuid))
             (report-id (gnc:make-report investment-return-chart-uuid options))
             (report (gnc-report-find report-id))
             (export-thunk (gnc:report-template-export-thunk template))
             (document (export-thunk report 'csv)))
        (test-assert "csv output has no export error"
          (not (gnc:html-document-export-error document)))
        (test-equal "csv output matches TWR series"
          "\"Date\",\"AAPL\"\n\"2020-01-01\",0.0\n\"2020-01-02\",10.0\n\"2020-01-03\",21.0"
          (gnc:html-document-export-string document))))
    (teardown)))

(define (approx=? a b tol)
  (and (number? a) (number? b) (< (abs (- a b)) tol)))

(define (xirr-and-risk-metrics-unit-test)
  (test-group "xirr-and-risk-metrics-unit"
    (let* ((d0 (gnc-dmy2time64 01 01 2020))
           (d-mid (gnc-dmy2time64 01 07 2020))
           (d-end (+ d0 (inexact->exact (round (* 365.25 86400))))))
      ;; 1) Exact 1-year 20% return: -1000 -> +1200 => XIRR = 0.20
      (let ((r1 (gnc:compute-xirr (list (cons d0 -1000.0) (cons d-end 1200.0)))))
        (test-assert "1-year lump sum XIRR ~= 20%"
          (approx=? r1 0.20 1e-5)))

      ;; 2) Mid-year deposit (-1000 at t0, -1000 at t0+0.5y, +2420 at t0+1y):
      ;; Solve NPV(r) = 0 and verify XIRR exceeds 21% simple total gain / avg capital
      (let* ((cfs (list (cons d0 -1000.0) (cons d-mid -1000.0) (cons d-end 2420.0)))
             (r2 (gnc:compute-xirr cfs)))
        (test-assert "mid-year deposit XIRR exists and > 25%"
          (and r2 (> r2 0.25) (< r2 0.35)))
        (let* ((sec-yr (* 365.25 86400.0))
               (npv (fold (lambda (p acc)
                            (+ acc (* (cdr p)
                                      (expt (+ 1.0 r2)
                                            (- (/ (- (car p) d0) sec-yr))))))
                          0.0 cfs)))
          (test-assert "XIRR solves NPV ~= 0"
            (< (abs npv) 1e-4))))

      ;; 3) Degenerate inputs return #f
      (test-equal "same-sign cashflows -> #f"
        #f
        (gnc:compute-xirr (list (cons d0 -1000.0) (cons d-end -500.0))))
      (test-equal "single cashflow -> #f"
        #f
        (gnc:compute-xirr (list (cons d0 -1000.0))))
      (test-equal "sub-day span -> #f"
        #f
        (gnc:compute-xirr (list (cons d0 -1000.0) (cons (+ d0 3600) 1100.0)))))

    ;; 4) Drawdown series, recovery date & unrecovered case
    (let* ((d0 (gnc-dmy2time64 01 01 2020))
           (d1 (gnc-dmy2time64 01 02 2020))
           (d2 (gnc-dmy2time64 01 03 2020))
           (d3 (gnc-dmy2time64 01 04 2020))
           (dates (list d0 d1 d2 d3))
           ;; Wealth: 1.00 -> 1.20 (peak) -> 0.96 (-20% dd) -> 1.20 (recovered)
           (dd-rec (gnc:compute-drawdown-series '(0.0 0.20 -0.04 0.20) dates)))
      (test-assert "max drawdown is -20%"
        (approx=? (assoc-ref dd-rec 'max-drawdown) -0.20 1e-9))
      (test-equal "drawdown recovered? is #t"
        #t (assoc-ref dd-rec 'recovered?))
      (test-equal "peak-date is d1"
        d1 (assoc-ref dd-rec 'peak-date))
      (test-equal "trough-date is d2"
        d2 (assoc-ref dd-rec 'trough-date))
      (test-equal "recovery-date is d3"
        d3 (assoc-ref dd-rec 'recovery-date))
      (test-equal "duration-days matches d3 - d1"
        (inexact->exact (round (/ (- d3 d1) 86400.0)))
        (assoc-ref dd-rec 'duration-days))
      (test-assert "drawdown series matches expected points"
        (every (lambda (x y) (< (abs (- x y)) 1e-9))
               (assoc-ref dd-rec 'series)
               '(0.0 0.0 -0.20 0.0))))

    (let* ((dates (list (gnc-dmy2time64 01 01 2020)
                        (gnc-dmy2time64 01 02 2020)
                        (gnc-dmy2time64 01 03 2020)))
           (dd-unrec (gnc:compute-drawdown-series '(0.0 0.25 0.0) dates))
           (dd-flat (gnc:compute-drawdown-series '(0.0 0.05 0.10) dates)))
      (test-assert "unrecovered drawdown is -20%"
        (approx=? (assoc-ref dd-unrec 'max-drawdown) -0.20 1e-9))
      (test-equal "unrecovered recovered? is #f"
        #f (assoc-ref dd-unrec 'recovered?))
      (test-equal "unrecovered recovery-date is #f"
        #f (assoc-ref dd-unrec 'recovery-date))
      (test-assert "monotone rising series has 0 drawdown"
        (approx=? (assoc-ref dd-flat 'max-drawdown) 0.0 1e-12)))

    ;; 5) Return & risk metrics: Beta ~ 2.0, positive Alpha, CAGR, Sharpe, Sortino, % of CDI
    (let* ((dates (map (lambda (m)
                         (let ((yr (if (= m 13) 2021 2020))
                               (mo (if (= m 13) 1 m)))
                           (gnc-dmy2time64 01 mo yr)))
                       (iota 13 1)))
           ;; Step-level returns constructed via cumulative wealth:
           ;; CDI: constant +1% per step
           (build-twr (lambda (step-rets)
                        (let loop ((rs step-rets) (w 1.0) (acc '(0.0)))
                          (if (null? rs)
                              (reverse acc)
                              (let ((nw (* w (+ 1.0 (car rs)))))
                                (loop (cdr rs) nw (cons (- nw 1.0) acc)))))))
           (rf-steps (make-list 12 0.01))
           (bench-steps '(0.03 -0.01 0.04 0.00 0.02 -0.02 0.05 0.01 0.03 -0.01 0.04 0.02))
           ;; Portfolio excess = 2 * bench excess + 0.005 positive alpha each period
           (port-steps (map (lambda (rb rf)
                              (+ rf (* 2.0 (- rb rf)) 0.005))
                            bench-steps rf-steps))
           (rf-twr (build-twr rf-steps))
           (bench-twr (build-twr bench-steps))
           (port-twr (build-twr port-steps))
           (m (gnc:compute-return-risk-metrics port-twr dates rf-twr bench-twr)))
      (test-assert "Beta ~= 2.00"
        (approx=? (assoc-ref m 'beta) 2.0 1e-6))
      (test-assert "Alpha positive (~= 0.06 annualized)"
        (and (assoc-ref m 'alpha) (> (assoc-ref m 'alpha) 0.05) (< (assoc-ref m 'alpha) 0.07)))
      (test-assert "Volatility positive"
        (and (assoc-ref m 'volatility) (> (assoc-ref m 'volatility) 0.05)))
      (test-assert "Sharpe and Sortino positive"
        (and (assoc-ref m 'sharpe) (> (assoc-ref m 'sharpe) 1.0)
             (assoc-ref m 'sortino) (> (assoc-ref m 'sortino) 1.0)))
      (test-assert "% of CDI > 1.0 (beats CDI)"
        (and (assoc-ref m 'pct-of-cdi) (> (assoc-ref m 'pct-of-cdi) 1.5))))))

(define (phase2-summary-and-drawdown-report-test)
  (test-group-with-cleanup "phase2-summary-and-drawdown-report"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STK (gnc-commodity-new book "TestFund" "B3" "TESTF" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "TestFund" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (stk (cdr (assoc "TestFund" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (bench-dir (gnc-build-userdata-path "benchmarks"))
           (cdi-path (string-append bench-dir "/CDI.csv"))
           (ibov-path (string-append bench-dir "/IBOVESPA.csv"))
           (cdi-csv (string-append
                     "# fetched: 2020-01-01..2021-01-01\n"
                     "date,value\n"
                     "2020-01-01,10.0\n"
                     "2020-04-01,10.0\n"
                     "2020-07-01,10.0\n"
                     "2020-10-01,10.0\n"
                     "2021-01-01,10.0\n"))
           (ibov-csv (string-append
                      "# fetched: 2020-01-01..2021-01-01\n"
                      "date,value\n"
                      "2020-01-01,100000\n"
                      "2020-04-01,110000\n"
                      "2020-07-01,95000\n"
                      "2020-10-01,105000\n"
                      "2021-01-01,115000\n")))
      (gnc-commodity-table-insert comm-table STK)
      (xaccAccountSetCommodity stk STK)
      (env-transfer env 01 01 2020 equity bank 10000)

      ;; Initial purchase: 10 shares @ $100 = $1,000 on 2020-01-01
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector stk   1000    10))
       #:pricedb? #f)
      ;; Q1 peak @ $120, Q2 dip @ $90 (-25% drawdown from peak!), deposit on 2020-07-01, Q3/Q4 rally @ $120 -> $150
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 01 2020) 100)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 04 2020) 120)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 07 2020) 90)
      ;; Deposit $1,800 @ $90 = 20 more shares on 2020-07-01
      (env-create-multisplit-transaction
       env 01 07 2020
       (list (vector bank -1800 -1800)
             (vector stk   1800    20))
       #:pricedb? #f)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 10 2020) 120)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 01 2021) 150)

      ;; Verify summary table + underwater drawdown chart (2 canvases total)
      (with-temp-file cdi-path cdi-csv
        (lambda ()
          (with-temp-file ibov-path ibov-csv
            (lambda ()
              (let ((options (gnc:make-report-options investment-return-chart-uuid)))
                (set-option! options gnc:pagename-general "Start Date"
                             (cons 'absolute (gnc-dmy2time64 01 01 2020)))
                (set-option! options gnc:pagename-general "End Date"
                             (cons 'absolute (gnc-dmy2time64 01 01 2021)))
                (set-option! options gnc:pagename-general "Step Size" 'QuarterDelta)
                (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
                (set-option! options gnc:pagename-accounts "Accounts" (list stk))
                (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
                (set-option! options gnc:pagename-display "Show table" #f)
                (set-option! options gnc:pagename-display "Show risk and return summary" #t)
                (set-option! options gnc:pagename-display "Show drawdown chart" #t)
                (set-option! options "Benchmarks" "Show CDI" #t)
                (set-option! options "Benchmarks" "Show IBOVESPA" #t)

                (let* ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                               "test-investment-return-chart"
                                               "phase2-summary-dd" #:strip-tag "script"))
                       (canvases ((sxpath '(// canvas)) sxml))
                       (summary-tables ((sxpath '(// (table (@ (equal? (id "risk-return-summary-table"))))))
                                        sxml))
                       (headers (sxml->table-row-col sxml 1 0 #f))
                       (row-stk (sxml->table-row-col sxml 1 1 #f))
                       (row-cdi (sxml->table-row-col sxml 1 2 #f))
                       (row-ibov (sxml->table-row-col sxml 1 3 #f)))
                  (test-equal "renders 2 canvas charts (TWR + Underwater Drawdown)"
                    2 (length canvases))
                  (test-equal "renders #risk-return-summary-table"
                    1 (length summary-tables))
                  (test-equal "summary table includes expected columns"
                    '("Series" "TWR" "CAGR" "MWRR (XIRR)" "Net Invested"
                      "Total Profit" "Volatility (Ann.)" "Sharpe" "Sortino"
                      "% of CDI" "Beta (vs IBOVESPA)" "Alpha (Ann.)"
                      "Max Drawdown" "Drawdown Recovery")
                    headers)
                  (test-equal "TestFund series label"
                    "TestFund" (list-ref row-stk 0))
                  ;; TWR = 50.00%, MWRR != TWR (capital weighted into Q3/Q4 rally -> higher XIRR)
                  (test-equal "TestFund TWR is 50.00%"
                    "50.00%" (list-ref row-stk 1))
                  (test-assert "TestFund MWRR (XIRR) differs from TWR and is positive"
                    (and (not (string=? (list-ref row-stk 3) "—"))
                         (not (string=? (list-ref row-stk 3) "50.00%"))))
                  ;; Net Invested = $1000 + $1800 = $2,800.00; Ending = 30 * 150 = $4,500; Profit = $1,700.00
                  (test-assert "Net Invested displays $2,800.00"
                    (string-contains (list-ref row-stk 4) "2,800.00"))
                  (test-assert "Total Profit displays $1,700.00"
                    (string-contains (list-ref row-stk 5) "1,700.00"))
                  ;; Max Drawdown from $120 peak (Q1) to $90 trough (Q2) = -25.00%
                  (test-equal "TestFund Max Drawdown is -25.00%"
                    "-25.00%" (list-ref row-stk 12))
                  (test-assert "TestFund Drawdown Recovery shows recovered date 2020-10-01"
                    (string-contains (list-ref row-stk 13) "rec. 2020-10-01"))
                  ;; Benchmark row suppresses MWRR/Net Invested/Total Profit
                  (test-equal "CDI benchmark has dash for MWRR/Net Invested/Total Profit"
                    '("—" "—" "—")
                    (list (list-ref row-cdi 3) (list-ref row-cdi 4) (list-ref row-cdi 5)))
                  (test-equal "IBOVESPA row label present"
                    "IBOVESPA" (list-ref row-ibov 0)))

                ;; Turning off Show drawdown chart leaves only 1 canvas
                (set-option! options gnc:pagename-display "Show drawdown chart" #f)
                (let* ((sxml-nodd (gnc:options->sxml investment-return-chart-uuid options
                                                    "test-investment-return-chart"
                                                    "phase2-no-dd" #:strip-tag "script"))
                       (canvases ((sxpath '(// canvas)) sxml-nodd)))
                  (test-equal "disabling Show drawdown chart leaves 1 canvas"
                    1 (length canvases)))

                ;; Turning off Show risk and return summary removes summary table
                (set-option! options gnc:pagename-display "Show risk and return summary" #f)
                (let* ((sxml-nosum (gnc:options->sxml investment-return-chart-uuid options
                                                     "test-investment-return-chart"
                                                     "phase2-no-summary" #:strip-tag "script"))
                       (tables ((sxpath '(// (table (@ (equal? (id "risk-return-summary-table"))))))
                                sxml-nosum)))
                  (test-equal "disabling Show risk and return summary removes table"
                    0 (length tables)))))))))
    (teardown)))

(define (phase3-math-unit-test)
  (test-group "phase3-math-unit"
    ;; 1) IPCA monthly compounding & smooth intra-month geometric proration
    (let* ((ipca-rows '(("2020-01-01" . 1.0)
                        ("2020-02-01" . 2.0)))
           (s-full (gnc:compute-ipca-return-series
                    ipca-rows
                    '("2019-12-31" "2020-01-31" "2020-02-29"))))
      (test-assert "IPCA full-month compounding 1% then 2% -> 1.00% and 3.02%"
        (and s-full
             (approx=? (list-ref s-full 0) 0.0 1e-9)
             (approx=? (list-ref s-full 1) 0.01 1e-6)
             (approx=? (list-ref s-full 2) 0.0302 1e-6)))
      (let ((s-mid (gnc:compute-ipca-return-series
                    '(("2020-01-01" . 2.0))
                    '("2020-01-01" "2020-01-16" "2020-01-31"))))
        (test-assert "IPCA intra-month proration is strictly intermediate"
          (and s-mid
               (> (list-ref s-mid 1) 0.0)
               (< (list-ref s-mid 1) (list-ref s-mid 2)))))
      (test-equal "IPCA out-of-range cache returns #f"
        #f
        (gnc:compute-ipca-return-series
         '(("2019-01-01" . 0.5))
         '("2020-01-01" "2020-02-01"))))

    ;; 2) Fisher deflation: (1 + 0.21) / (1 + 0.10) - 1 = 0.10
    (let ((deflated (gnc:deflate-twr-series '(0.0 0.21) '(0.0 0.10))))
      (test-assert "Fisher deflation exact 10%"
        (and (approx=? (list-ref deflated 0) 0.0 1e-9)
             (approx=? (list-ref deflated 1) 0.10 1e-9))))

    ;; 3) Rolling return series (6M, 12M, and too-short 24M -> #f)
    (let* ((dates (map (lambda (k)
                         (let* ((yr (+ 2020 (quotient k 12)))
                                (mo (1+ (modulo k 12))))
                           (gnc-dmy2time64 01 mo yr)))
                       (iota 25 0)))
           (twr (map (lambda (k) (- (expt 1.01 k) 1.0)) (iota 25 0)))
           (r6 (gnc:compute-rolling-return-series twr dates 6))
           (r12 (gnc:compute-rolling-return-series twr dates 12))
           (r24-short (gnc:compute-rolling-return-series (take twr 13) (take dates 13) 24)))
      (test-assert "6M rolling return ~= (1.01^6 - 1)"
        (and r6
             (>= (length (car r6)) 18)
             (every (lambda (v) (approx=? v (- (expt 1.01 6) 1.0) 0.025))
                    (cdr r6))))
      (test-assert "12M rolling return ~= (1.01^12 - 1)"
        (and r12
             (>= (length (car r12)) 12)
             (every (lambda (v) (approx=? v (- (expt 1.01 12) 1.0) 0.025))
                    (cdr r12))))
      (test-equal "24M rolling on 12M horizon returns #f"
        #f r24-short))

    ;; 4) Monthly returns matrix midpoint bucketing avoids phantom next-year row
    (let* ((dates (map (lambda (k)
                         (let* ((yr (+ 2020 (quotient k 12)))
                                (mo (1+ (modulo k 12))))
                           (gnc-dmy2time64 01 mo yr)))
                       (iota 13 0)))
           (twr (map (lambda (k) (- (expt 1.01 k) 1.0)) (iota 13 0)))
           (mat (gnc:compute-monthly-returns-matrix twr dates)))
      (test-equal "exactly 1 calendar year row (2020)"
        1 (length mat))
      (test-equal "year row is 2020"
        2020 (assoc-ref (car mat) 'year))
      (test-assert "all 12 months populated at ~1.00% and annual ~= 1.01^12 - 1"
        (let ((months (assoc-ref (car mat) 'months))
              (ann (assoc-ref (car mat) 'annual)))
          (and (= (length months) 12)
               (every (lambda (m) (approx=? m 0.01 1e-6)) months)
               (approx=? ann (- (expt 1.01 12) 1.0) 1e-6)))))))

(define (phase3-ipca-rolling-heatmap-report-test)
  (test-group-with-cleanup "phase3-ipca-rolling-heatmap-report"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STK (gnc-commodity-new book "Phase3Fund" "B3" "PH3F" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "Phase3Fund" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (bank (cdr (assoc "Bank" account-alist)))
           (stk (cdr (assoc "Phase3Fund" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (bench-dir (gnc-build-userdata-path "benchmarks"))
           (cdi-path (string-append bench-dir "/CDI.csv"))
           (ipca-path (string-append bench-dir "/IPCA.csv"))
           ;; 24 months: 2020..2021
           (cdi-csv
            (string-append
             "# fetched: 2020-01-01..2022-01-01\n"
             "date,value\n"
             (string-join
              (map (lambda (k)
                     (let* ((t (+ (gnc-dmy2time64 01 01 2020) (* k 86400)))
                            (bdt (gnc-localtime t)))
                       (format #f "~4,'0d-~2,'0d-~2,'0d,0.03"
                               (+ 1900 (tm:year bdt)) (1+ (tm:mon bdt)) (tm:mday bdt))))
                   (iota 732 0))
              "\n")))
           (ipca-csv
            (string-append
             "# fetched: 2020-01-01..2022-01-01\n"
             "date,value\n"
             (string-join
              (map (lambda (k)
                     (let ((yr (+ 2020 (quotient k 12)))
                           (mo (1+ (modulo k 12))))
                       (format #f "~4,'0d-~2,'0d-01,0.50" yr mo)))
                   (iota 25 0))
              "\n"))))
      (gnc-commodity-table-insert comm-table STK)
      (xaccAccountSetCommodity stk STK)
      (env-transfer env 01 01 2020 equity bank 10000)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -1000 -1000)
             (vector stk   1000    10))
       #:pricedb? #f)
      ;; Populate monthly prices: +1% every month for 24 months (2020-01-01 .. 2022-01-01)
      (for-each
       (lambda (k)
         (let* ((yr (+ 2020 (quotient k 12)))
                (mo (1+ (modulo k 12)))
                (p (/ (inexact->exact (round (* 1000000 (expt 1.01 k)))) 10000)))
           (gnc-pricedb-create USD STK (gnc-dmy2time64 01 mo yr) p)))
       (iota 25 0))

      (with-temp-file cdi-path cdi-csv
        (lambda ()
          (with-temp-file ipca-path ipca-csv
            (lambda ()
              (let ((options (gnc:make-report-options investment-return-chart-uuid)))
                (set-option! options gnc:pagename-general "Start Date"
                             (cons 'absolute (gnc-dmy2time64 01 01 2020)))
                (set-option! options gnc:pagename-general "End Date"
                             (cons 'absolute (gnc-dmy2time64 01 01 2022)))
                (set-option! options gnc:pagename-general "Step Size" 'MonthDelta)
                (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
                (set-option! options gnc:pagename-accounts "Accounts" (list stk))
                (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
                (set-option! options gnc:pagename-display "Show table" #f)
                (set-option! options gnc:pagename-display "Show risk and return summary" #t)
                (set-option! options gnc:pagename-display "Show drawdown chart" #t)
                (set-option! options gnc:pagename-display "Rolling return window" '12m)
                (set-option! options gnc:pagename-display "Show monthly returns heatmap" #t)
                (set-option! options "Benchmarks" "Show CDI" #t)

                ;; Part A: Nominal + 12M Rolling + Heatmap
                (let* ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                               "test-investment-return-chart"
                                               "phase3-nominal" #:strip-tag "script"))
                       (canvases ((sxpath '(// canvas)) sxml))
                       (hm-tables ((sxpath '(// (table (@ (equal? (id "monthly-returns-heatmap-table"))))))
                                   sxml))
                       (hm-headers (sxml->table-row-col sxml 2 0 #f))
                       (hm-2020 (sxml->table-row-col sxml 2 1 #f))
                       (hm-2021 (sxml->table-row-col sxml 2 2 #f)))
                  (test-equal "renders 3 canvases (TWR + Drawdown + 12M Rolling)"
                    3 (length canvases))
                  (test-equal "renders #monthly-returns-heatmap-table"
                    1 (length hm-tables))
                  (test-equal "heatmap includes Year, Jan..Dec, Year Total, CDI, vs CDI"
                    '("Year" "Jan" "Feb" "Mar" "Apr" "May" "Jun"
                      "Jul" "Aug" "Sep" "Oct" "Nov" "Dec"
                      "Year Total" "CDI" "vs CDI")
                    hm-headers)
                  (test-equal "heatmap first row is 2020"
                    "2020" (car hm-2020))
                  (test-equal "heatmap second row is 2021"
                    "2021" (car hm-2021))
                  (test-equal "2020 annual return matches 1.01^12 - 1 (~= 12.68%)"
                    "12.68%" (list-ref hm-2020 13)))

                ;; Turning off heatmap removes #monthly-returns-heatmap-table
                (set-option! options gnc:pagename-display "Show monthly returns heatmap" #f)
                (let* ((sxml-nohm (gnc:options->sxml investment-return-chart-uuid options
                                                    "test-investment-return-chart"
                                                    "phase3-no-hm" #:strip-tag "script"))
                       (hm-tables ((sxpath '(// (table (@ (equal? (id "monthly-returns-heatmap-table"))))))
                                   sxml-nohm)))
                  (test-equal "disabling heatmap removes #monthly-returns-heatmap-table"
                    0 (length hm-tables)))

                ;; Turning Rolling return window to 'none leaves 2 canvases
                (set-option! options gnc:pagename-display "Rolling return window" 'none)
                (let* ((sxml-noroll (gnc:options->sxml investment-return-chart-uuid options
                                                      "test-investment-return-chart"
                                                      "phase3-no-roll" #:strip-tag "script"))
                       (canvases ((sxpath '(// canvas)) sxml-noroll)))
                  (test-equal "Rolling return window 'none reduces canvases from 3 to 2"
                    2 (length canvases)))

                ;; Part B: Real / IPCA-adjusted mode
                (set-option! options gnc:pagename-display "Show monthly returns heatmap" #t)
                (set-option! options "Benchmarks" "Show IPCA" #t)
                (set-option! options "Benchmarks" "Adjust returns for IPCA (Real)" #t)
                (let* ((sxml-real (gnc:options->sxml investment-return-chart-uuid options
                                                    "test-investment-return-chart"
                                                    "phase3-real-ipca" #:strip-tag "script"))
                       (row-stk (sxml->table-row-col sxml-real 1 1 #f))
                       (row-ipca (sxml->table-row-col sxml-real 1 3 #f))
                       (hm-2020-real (sxml->table-row-col sxml-real 2 1 #f)))
                  (test-equal "IPCA row label in Real mode"
                    "IPCA" (list-ref row-ipca 0))
                  (test-equal "IPCA Real TWR is 0.00%"
                    "0.00%" (list-ref row-ipca 1))
                  ;; 24m nominal = 1.01^24 - 1 = 26.9735%; 24m IPCA = 1.005^24 - 1 = 12.7160%
                  ;; Real = (1.01/1.005)^24 - 1 = 12.6490% -> 12.65%
                  (test-equal "Phase3Fund Real TWR matches exact Fisher deflation (12.65%)"
                    "12.65%" (list-ref row-stk 1))
                  (test-assert "Real 2020 heatmap Jan < nominal 1.00% (~0.50%)"
                    (string=? (list-ref hm-2020-real 1) "0.50%")))))))))
    (teardown)))

(define (phase5-attribution-unit-test)
  (test-group "phase5-attribution-unit"
    ;; Analytical 2-sleeve, 2-period Carino attribution:
    ;; Sleeve A: 600 -> 660 (+10%) -> 660 (0%), TWR = +10%, Profit = 60
    ;; Sleeve B: 400 -> 400 (0%) -> 440 (+10%), TWR = +10%, Profit = 40
    ;; Total:    1000 -> 1060 (+6.00%) -> 1100 (+3.773585% step, +10.00% cum)
    (let* ((twr-a '(0.0 0.10 0.10))
           (twr-b '(0.0 0.00 0.10))
           (twr-p '(0.0 0.06 0.10))
           (val-a '(600.0 660.0 660.0))
           (val-b '(400.0 400.0 440.0))
           (res (gnc:compute-return-attribution
                 '("Equities" "Bonds")
                 (list twr-a twr-b)
                 (list val-a val-b)
                 '(60.0 40.0)
                 twr-p)))
      (test-assert "Carino attribution result is returned" res)
      (let* ((sleeves (assoc-ref res 'sleeves))
             (sa (car sleeves))
             (sb (cadr sleeves))
             (ca (assoc-ref sa 'contribution))
             (cb (assoc-ref sb 'contribution))
             (resid (assoc-ref res 'residual))
             (tot (assoc-ref res 'totalReturn))
             (tot-p (assoc-ref res 'totalProfit)))
        (test-assert "Carino contributions sum exactly to 10.00% total return"
          (approx=? (+ ca cb) tot 1e-9))
        (test-assert "Carino residual is 0"
          (approx=? resid 0.0 1e-9))
        (test-assert "Total profit is $100"
          (approx=? tot-p 100.0 1e-9))
        ;; Equities weight is ~60% (t=1: 0.60 * 0.10), Bonds weight at t=2 is 400/1060
        (test-assert "Equities contribution ~= +6.11%"
          (and (> ca 0.060) (< ca 0.063)))
        (test-assert "Bonds contribution ~= +3.89%"
          (and (> cb 0.037) (< cb 0.040)))
        (test-assert "End weights match 660/1100=60% and 440/1100=40%"
          (and (approx=? (assoc-ref sa 'endWeight) 0.60 1e-9)
               (approx=? (assoc-ref sb 'endWeight) 0.40 1e-9)))))

    ;; Single sleeve returns #f
    (test-equal "Attribution with < 2 sleeves returns #f"
      #f
      (gnc:compute-return-attribution
       '("OnlyOne") '((0.0 0.10)) '((100.0 110.0)) '(10.0) '(0.0 0.10)))))

(define (phase5-macro-grouping-and-attribution-report-test)
  (test-group-with-cleanup "phase5-macro-grouping-and-attribution-report"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STKA (gnc-commodity-new book "StockA" "B3" "STKA" "" 1))
           (STKB (gnc-commodity-new book "StockB" "B3" "STKB" "" 1))
           (BOND (gnc-commodity-new book "BondC"  "B3" "BNDC" "" 1))
           (structure
            (list "Root" (list (cons 'type ACCT-TYPE-ASSET))
                  (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                  (list "StocksA" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "StocksB" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Bonds" (list (cons 'type ACCT-TYPE-STOCK)))
                  (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))))
           (account-alist (env-create-account-structure-alist env structure))
           (root (gnc-get-current-root-account))
           (bank (cdr (assoc "Bank" account-alist)))
           (stka (cdr (assoc "StocksA" account-alist)))
           (stkb (cdr (assoc "StocksB" account-alist)))
           (bonds (cdr (assoc "Bonds" account-alist)))
           (equity (cdr (assoc "Equity" account-alist)))
           (cache-file (string-append (gnc:macro-classes-cache-dir) "/"
                                      (gncAccountGetGUID root) ".json")))
      (gnc-commodity-table-insert comm-table STKA)
      (gnc-commodity-table-insert comm-table STKB)
      (gnc-commodity-table-insert comm-table BOND)
      (xaccAccountSetCommodity stka STKA)
      (xaccAccountSetCommodity stkb STKB)
      (xaccAccountSetCommodity bonds BOND)
      (env-transfer env 01 01 2020 equity bank 10000)

      ;; Purchase initial positions on 2020-01-01:
      ;; StocksA: $400 (4 shares @ 100), StocksB: $200 (2 shares @ 100), Bonds: $400 (4 shares @ 100)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -400 -400) (vector stka 400 4)) #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -200 -200) (vector stkb 200 2)) #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 01 2020
       (list (vector bank -400 -400) (vector bonds 400 4)) #:pricedb? #f)

      (gnc-pricedb-create USD STKA  (gnc-dmy2time64 01 01 2020) 100)
      (gnc-pricedb-create USD STKB  (gnc-dmy2time64 01 01 2020) 100)
      (gnc-pricedb-create USD BOND  (gnc-dmy2time64 01 01 2020) 100)
      ;; Month 1 (2020-02-01): Equities +10% (440 + 220 = 660), Bonds 0% (400) -> Port 1060 (+6.00%)
      (gnc-pricedb-create USD STKA  (gnc-dmy2time64 01 02 2020) 110)
      (gnc-pricedb-create USD STKB  (gnc-dmy2time64 01 02 2020) 110)
      (gnc-pricedb-create USD BOND  (gnc-dmy2time64 01 02 2020) 100)
      ;; Month 2 (2020-03-01): Equities 0% (660), Bonds +10% (440) -> Port 1100 (+10.00%)
      (gnc-pricedb-create USD STKA  (gnc-dmy2time64 01 03 2020) 110)
      (gnc-pricedb-create USD STKB  (gnc-dmy2time64 01 03 2020) 110)
      (gnc-pricedb-create USD BOND  (gnc-dmy2time64 01 03 2020) 110)

      ;; Step A: Run Asset Allocation report with Macro Classes Equities & FixedIncome so config persists
      (let ((aa-opts (gnc:make-report-options asset-allocation-uuid)))
        (set-option! aa-opts "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! aa-opts "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 01 03 2020)))
        (set-option! aa-opts "General" "Step Size" 'MonthDelta)
        (set-option! aa-opts "General" "Price Source" 'pricedb-before)
        (set-option! aa-opts "Macro Classes" "Macro Classes"
                     "Equities=60.00;FixedIncome=40.00")
        (set-option! aa-opts "Allocation" "Target Allocations"
                     (string-append
                      (format #f "~a=40.00|Equities;" (gncAccountGetGUID stka))
                      (format #f "~a=20.00|Equities;" (gncAccountGetGUID stkb))
                      (format #f "~a=40.00|FixedIncome" (gncAccountGetGUID bonds))))
        (test-assert "Asset Allocation renders and persists Macro Classes for book"
          (gnc:options->sxml asset-allocation-uuid aa-opts
                             "test-investment-return-chart" "phase5-aa-save"
                             #:strip-tag "script")))

      ;; Step B: Run Investment Return Chart with Group by Asset Allocation Macro Classes = #t
      (let ((options (gnc:make-report-options investment-return-chart-uuid)))
        (set-option! options gnc:pagename-general "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2020)))
        (set-option! options gnc:pagename-general "End Date"
                     (cons 'absolute (gnc-dmy2time64 01 03 2020)))
        (set-option! options gnc:pagename-general "Step Size" 'MonthDelta)
        (set-option! options gnc:pagename-general "Price Source" 'pricedb-before)
        (set-option! options gnc:pagename-accounts "Accounts" (list stka stkb bonds))
        (set-option! options gnc:pagename-accounts "Group by Asset Allocation Macro Classes" #t)
        (set-option! options gnc:pagename-accounts "Levels of Subaccounts" 'all)
        (set-option! options gnc:pagename-display "Show table" #f)
        (set-option! options gnc:pagename-display "Show Consolidated Portfolio" #t)
        (set-option! options gnc:pagename-display "Show risk and return summary" #t)
        (set-option! options gnc:pagename-display "Show monthly returns heatmap" #f)
        (set-option! options gnc:pagename-display "Show return attribution" #t)

        (let* ((sxml (gnc:options->sxml investment-return-chart-uuid options
                                       "test-investment-return-chart" "phase5-macro-attrib"
                                       #:strip-tag "script"))
               (sum-headers (sxml->table-row-col sxml 1 0 #f))
               (sum-row1 (sxml->table-row-col sxml 1 1 #f))
               (sum-row2 (sxml->table-row-col sxml 1 2 #f))
               (sum-row3 (sxml->table-row-col sxml 1 3 #f))
               (attr-tbls ((sxpath '(// (table (@ (equal? (id "return-attribution-table"))))))
                           sxml))
               (attr-headers (sxml->table-row-col sxml 2 0 #f))
               (attr-r1 (sxml->table-row-col sxml 2 1 #f))
               (attr-r2 (sxml->table-row-col sxml 2 2 #f))
               (attr-tot (sxml->table-row-col sxml 2 -1 #f)))
          (test-equal "Summary table shows Equities, FixedIncome, Total Portfolio"
            '("Equities" "FixedIncome" "Total Portfolio")
            (list (car sum-row1) (car sum-row2) (car sum-row3)))
          (test-equal "Equities Macro TWR is 10.00%" "10.00%" (cadr sum-row1))
          (test-equal "FixedIncome Macro TWR is 10.00%" "10.00%" (cadr sum-row2))
          (test-equal "Total Portfolio TWR is 10.00%" "10.00%" (cadr sum-row3))
          (test-equal "Renders #return-attribution-table" 1 (length attr-tbls))
          (test-equal "Attribution table first column header is Macro Class"
            "Macro Class" (car attr-headers))
          (test-equal "Attribution lists Equities & FixedIncome & Total Portfolio"
            '("Equities" "FixedIncome" "Total Portfolio")
            (list (car attr-r1) (car attr-r2) (car attr-tot)))
          (test-equal "Attribution Equities end weight is 60.00%" "60.00%" (list-ref attr-r1 2))
          (test-equal "Attribution Equities contribution is +6.11%" "+6.11%" (list-ref attr-r1 4))
          (test-equal "Attribution FixedIncome contribution is +3.89%" "+3.89%" (list-ref attr-r2 4))
          (test-equal "Attribution Total Portfolio contribution matches 10.00%"
            "10.00%" (list-ref attr-tot 4)))

        ;; Disabling Show return attribution removes #return-attribution-table
        (set-option! options gnc:pagename-display "Show return attribution" #f)
        (let* ((sxml-noattr (gnc:options->sxml investment-return-chart-uuid options
                                              "test-investment-return-chart" "phase5-no-attrib"
                                              #:strip-tag "script"))
               (attr-tbls ((sxpath '(// (table (@ (equal? (id "return-attribution-table"))))))
                           sxml-noattr)))
          (test-equal "Disabling Show return attribution removes table" 0 (length attr-tbls)))

        ;; Disabling Macro grouping reverts to individual account sleeves (Account attribution)
        (set-option! options gnc:pagename-accounts "Group by Asset Allocation Macro Classes" #f)
        (set-option! options gnc:pagename-display "Show return attribution" #t)
        (let* ((sxml-acct (gnc:options->sxml investment-return-chart-uuid options
                                            "test-investment-return-chart" "phase5-acct-attrib"
                                            #:strip-tag "script"))
               (attr-headers (sxml->table-row-col sxml-acct 2 0 #f))
               (attr-r1 (sxml->table-row-col sxml-acct 2 1 #f))
               (attr-r2 (sxml->table-row-col sxml-acct 2 2 #f))
               (attr-r3 (sxml->table-row-col sxml-acct 2 3 #f)))
          (test-equal "Unchecked Macro grouping sets Attribution header to Account"
            "Account" (car attr-headers))
          (test-equal "Account attribution covers Bonds, StocksA, StocksB"
            '("Bonds" "StocksA" "StocksB")
            (list (car attr-r1) (car attr-r2) (car attr-r3)))
          (let ((html-p15 (gnc:options->render investment-return-chart-uuid options
                                              "test-investment-return-chart" "phase15-ui")))
            (test-assert "Phase 15: IRC renders toolbar, zeroLineColor, UI JSON, and Total + Benchmarks toggle"
              (and (string-contains html-p15 "irc-ctrlbar")
                   (string-contains html-p15 "data-irc-range='6m'")
                   (string-contains html-p15 "data-irc-range='ytd'")
                   (string-contains html-p15 "Total + Benchmarks")
                   (string-contains html-p15 "zeroLineColor")
                   (string-contains html-p15 "investmentReturnUiData")
                   (string-contains html-p15 "__ircCharts")
                   (string-contains html-p15 "data-irc-wid=")
                   (string-contains html-p15 "irc-sort-hdr")
                   (string-contains html-p15 "height:500px;")
                   (string-contains html-p15 "height:340px;")
                   (not (string-contains html-p15 "height:100%;"))
                   (not (string-contains html-p15 "height:65%;")))))))
      (when (file-exists? cache-file) (delete-file cache-file)))
    (teardown)))
