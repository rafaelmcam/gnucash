;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-fx-risk-scenarios.scm: Tests for FX Attribution,
;; Effective Look-Through Exposure, Tail Risk & Stress Scenarios.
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
(use-modules (gnucash reports standard fx-risk-scenarios))
(use-modules (gnucash reports portfolio-opt))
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
  (test-begin "test-fx-risk-scenarios")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (setenv "GNC_BENCHMARK_FETCH_DISABLE" "1")
  (fx-risk-unit-test)
  (fx-risk-e2e-test)
  (fx-risk-regressions-test)
  (fx-risk-edge-cases-test)
  (test-end "test-fx-risk-scenarios"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (extract-fxr-data-json html-str)
  (let* ((marker "var fxRiskScenariosData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_FX_RISK_SCENARIOS_DATA" json-start)))
           (and json-end
                (let* ((raw (substring html-str json-start json-end))
                       (trimmed (string-trim-right raw (lambda (c) (or (char=? c #\;) (char-whitespace? c))))))
                  (json-string->scm trimmed)))))))

(define (near? a b tol)
  (and (number? a) (number? b) (<= (abs (- a b)) tol)))

(define (sxml->text node)
  (cond
   ((string? node) node)
   ((pair? node) (string-concatenate (map sxml->text (cdr node))))
   (else "")))

(define (fx-risk-unit-test)
  (test-group "fx-risk-unit"
    ;; 1. FX Attribution multiplicative identity & zero-total singularity safety
    (let* ((pos
            (list
             ;; +10% local * +20% FX => +32% total, +2% cross, P&L = 320
             '((guid . "g-us") (fullName . "Assets:VWRA") (ticker . "VWRA")
               (exposureCurrency . "USD") (factor . usd-global)
               (startValue . 1000.0) (endValue . 1320.0) (netFlow . 0.0)
               (totalReturn . 0.32) (fxReturn . 0.20))
             ;; Zero-total-return canceling case: +10% local, -9.090909% FX => r_tot = 0, pnl = 0
             `((guid . "g-zero") (fullName . "Assets:Hedge") (ticker . "USD")
               (exposureCurrency . "USD") (factor . usd-global)
               (startValue . 1000.0) (endValue . 1000.0) (netFlow . 0.0)
               (totalReturn . 0.0) (fxReturn . ,(- (/ 1.0 1.1) 1.0)))))
           (attr (gnc:compute-fx-attribution pos))
           (rows (assoc-ref attr 'positions))
           (r0 (list-ref rows 0))
           (r1 (list-ref rows 1))
           (tots (assoc-ref attr 'totals)))
      (test-assert "FX decomposition identity: local 10%, fx 20%, cross 2% => 32%"
        (and (near? (assoc-ref r0 'localReturn) 0.10 1e-6)
             (near? (assoc-ref r0 'fxReturn) 0.20 1e-6)
             (near? (assoc-ref r0 'crossReturn) 0.02 1e-6)
             (near? (+ (assoc-ref r0 'localPnl) (assoc-ref r0 'fxPnl) (assoc-ref r0 'crossPnl))
                    (assoc-ref r0 'totalPnl) 1e-6)
             (near? (assoc-ref r0 'localPnl) 100.0 1e-6)
             (near? (assoc-ref r0 'fxPnl) 200.0 1e-6)
             (near? (assoc-ref r0 'crossPnl) 20.0 1e-6)))
      (test-assert "Zero-total-return singularity check stays finite and sums to totalPnl"
        (and (near? (assoc-ref r1 'localReturn) 0.10 1e-5)
             (near? (+ (assoc-ref r1 'localPnl) (assoc-ref r1 'fxPnl) (assoc-ref r1 'crossPnl))
                    0.0 1e-6)))
      (test-assert "Portfolio P&L totals sum cleanly"
        (near? (assoc-ref tots 'totalPnl) 320.0 1e-6)))

    ;; 2. Effective Look-Through Exposure (B3 IVVB11 + native USD vs BRL)
    (let* ((exp-pos
            (list
             '((fullName . "IVVB11") (marketValue . 3000.0) (factor . usd-global) (exposureCurrency . "USD"))
             '((fullName . "VWRA") (marketValue . 2000.0) (factor . usd-global) (exposureCurrency . "USD"))
             '((fullName . "PETR4") (marketValue . 3000.0) (factor . brl-rv) (exposureCurrency . "BRL"))
             '((fullName . "Selic") (marketValue . 2000.0) (factor . brl-cdi) (exposureCurrency . "BRL"))))
           (lt (gnc:compute-effective-exposure exp-pos "BRL")))
      (test-assert "Look-through aggregates IVVB11 + VWRA to 50% USD / 50% Foreign"
        (and (near? (assoc-ref lt 'totalValue) 10000.0 1e-6)
             (near? (assoc-ref lt 'usdLookthroughPct) 50.0 1e-6)
             (near? (assoc-ref lt 'foreignCurrencyPct) 50.0 1e-6)
             (= 3 (length (assoc-ref lt 'factors)))
             (= 2 (length (assoc-ref lt 'currencies))))))

    ;; 3. Tail Risk (VaR / CVaR) & insufficient data handling
    (let* ((too-few (gnc:compute-tail-risk-metrics '(0.02) 12.0 0.95))
           (sample-rets '(-0.12 -0.08 -0.05 -0.03 -0.01 0.01 0.02 0.02 0.03 0.04
                          0.05 0.01 -0.02 0.03 0.04 0.02 -0.04 0.03 0.02 0.01))
           (tr (gnc:compute-tail-risk-metrics sample-rets 12.0 0.95)))
      (test-assert "< 2 observations sets hasEnoughData = #f"
        (not (assoc-ref too-few 'hasEnoughData)))
      (test-assert "Tail Risk 95%: histCVaR <= histVaR, paramCVaR <= paramVaR, negative MDD"
        (and (assoc-ref tr 'hasEnoughData)
             (<= (assoc-ref tr 'histCvar) (assoc-ref tr 'histVar))
             (<= (assoc-ref tr 'paramCvar) (assoc-ref tr 'paramVar))
             (< (assoc-ref tr 'maxDrawdown) 0.0)
             (> (assoc-ref tr 'annualizedVol) 0.0))))

    ;; 4. Stress Scenarios (Parametric + FX Symmetry + Custom + Historical Replay)
    (let* ((s-pos
            (list
             '((fullName . "VWRA") (marketValue . 5000.0) (factor . usd-global) (exposureCurrency . "USD"))
             '((fullName . "PETR4") (marketValue . 5000.0) (factor . brl-rv) (exposureCurrency . "BRL"))))
           (h-dates '("2020-01-31" "2020-02-29" "2020-03-31" "2020-04-30"
                      "2021-12-31" "2022-06-30" "2022-12-31" "2023-06-30"))
           ;; COVID Feb+Mar 2020: (1 - 0.10)*(1 - 0.20) - 1 = -28%; 2022: (1 - 0.05)*(1 - 0.10) - 1 = -14.5%
           (h-rets '(-0.10 -0.20 0.05 0.10 -0.05 -0.10 0.08))
           (custom '((brRv . -0.30) (usdGlobal . -0.20) (fxUsd . 0.20) (brRf . -0.10) (cryptoGold . -0.35)))
           (st (gnc:compute-stress-scenarios s-pos "BRL" h-dates h-rets custom))
           (par (assoc-ref st 'parametric))
           (hist (assoc-ref st 'historical))
           (find-s (lambda (lst id) (find (lambda (s) (equal? (assoc-ref s 'id) id)) lst)))
           (fx-up (find-s par "fx-usd-up-20"))
           (fx-dn (find-s par "fx-usd-down-20"))
           (eq30 (find-s par "equity-crash-30"))
           (cust (find-s par "custom"))
           (h-cov (find-s hist "hist-covid-2020"))
           (h-w3m (find-s hist "hist-worst-3m")))
      (test-assert "FX +/-20% shocks are symmetric on 50% USD portfolio (+1000 / -1000)"
        (and (near? (assoc-ref fx-up 'portfolioImpact) 1000.0 1e-4)
             (near? (assoc-ref fx-dn 'portfolioImpact) -1000.0 1e-4)
             (near? (assoc-ref fx-up 'portfolioReturnPct) 10.0 1e-4)))
      (test-assert "Global Equities Crash -30% impacts full equity portfolio by -3000 (-30%)"
        (near? (assoc-ref eq30 'portfolioImpact) -3000.0 1e-4))
      (test-assert "Custom multiplicative shock: USD leg ((0.8*1.2)-1 = -4% -> -200) + BR (-30% -> -1500) = -1700"
        (near? (assoc-ref cust 'portfolioImpact) -1700.0 1e-4))
      (test-assert "Historical replay COVID compounds exact 2020-02..-03 (-28%) and finds Worst 3M"
        (and h-cov
             (near? (assoc-ref h-cov 'portfolioReturnPct) -28.0 1e-4)
             (near? (assoc-ref h-cov 'portfolioImpact) -2800.0 1e-4)
             h-w3m)))))

(define (fx-risk-e2e-test)
  (test-group-with-cleanup "fx-risk-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (BRL (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (USD (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank BRL" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "PETR4" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "IVVB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Tesouro IPCA" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Tesouro Selic" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "VWRA" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Equity BRL" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Equity USD" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Bank USD" (list (cons 'type ACCT-TYPE-BANK))))))
           (PETR (gnc-commodity-new book "Petrobras" "B3" "PETR4" "" 1))
           (IVVB (gnc-commodity-new book "iShares SP500" "B3" "IVVB11" "" 1))
           (VWRA-C (gnc-commodity-new book "Vanguard FTSE" "NASDAQ" "VWRA" "" 1))
           (bank-brl (cdr (assoc "Bank BRL" accounts)))
           (petr (cdr (assoc "PETR4" accounts)))
           (ivvb (cdr (assoc "IVVB11" accounts)))
           (ipca (cdr (assoc "Tesouro IPCA" accounts)))
           (selic (cdr (assoc "Tesouro Selic" accounts)))
           (vwra (cdr (assoc "VWRA" accounts)))
           (eq-brl (cdr (assoc "Equity BRL" accounts)))
           (eq-usd (cdr (assoc "Equity USD" accounts)))
           (bank-usd (cdr (assoc "Bank USD" accounts))))
      (for-each (cut xaccAccountSetCommodity <> BRL) (list bank-brl ipca selic eq-brl))
      (xaccAccountSetCommodity eq-usd USD)
      (xaccAccountSetCommodity bank-usd USD)
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list PETR IVVB VWRA-C))
      (xaccAccountSetCommodity petr PETR)
      (xaccAccountSetCommodity ivvb IVVB)
      (xaccAccountSetCommodity vwra VWRA-C)

      ;; FX USD -> BRL moves from 5.00 (2024-12-15) to 6.00 (2025-06-30) => +20% FX!
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 15 12 2024) 5)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 12 2024) 5)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 03 2025) 11/2)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 30 06 2025) 6)

      ;; Fund before 2025-01-01
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector eq-brl -10000 -10000) (vector bank-brl 10000 10000))
       #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank-brl -1000 -1000) (vector ipca 1000 1000))
       #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank-brl -1000 -1000) (vector selic 1000 1000))
       #:currency BRL #:pricedb? #f)
      (env-create-transaction env (gnc-dmy2time64 15 12 2024) eq-usd bank-usd 1000)

      ;; Buy BRL securities (1000 BRL each) on 2024-12-15
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank-brl -1000 -1000) (vector petr 1000 100))
       #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank-brl -1000 -1000) (vector ivvb 1000 10))
       #:currency BRL #:pricedb? #f)

      ;; Buy VWRA in USD: 10 shares @ USD 20 = USD 200 (= BRL 1000 at FX 5.00)
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank-usd -200 -200) (vector vwra 200 10))
       #:currency USD #:pricedb? #f)

      ;; Closing prices (currency first, commodity second!):
      ;; 2024-12-31 (start): PETR=10 BRL, IVVB=100 BRL, VWRA=20 USD
      (gnc-pricedb-create BRL PETR   (gnc-dmy2time64 31 12 2024) 10)
      (gnc-pricedb-create BRL IVVB   (gnc-dmy2time64 31 12 2024) 100)
      (gnc-pricedb-create USD VWRA-C (gnc-dmy2time64 31 12 2024) 20)
      ;; Intermediate 2025-03-31
      (gnc-pricedb-create BRL PETR   (gnc-dmy2time64 31 03 2025) 21/2)
      (gnc-pricedb-create BRL IVVB   (gnc-dmy2time64 31 03 2025) 115)
      (gnc-pricedb-create USD VWRA-C (gnc-dmy2time64 31 03 2025) 21)
      ;; 2025-06-30 (end): PETR=11 BRL (+10%), IVVB=132 BRL (+32%), VWRA=22 USD (+10% USD -> +32% BRL)
      (gnc-pricedb-create BRL PETR   (gnc-dmy2time64 30 06 2025) 11)
      (gnc-pricedb-create BRL IVVB   (gnc-dmy2time64 30 06 2025) 132)
      (gnc-pricedb-create USD VWRA-C (gnc-dmy2time64 30 06 2025) 22)

      (let ((options (gnc:make-report-options fx-risk-scenarios-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 30 06 2025)))
        (set-option! options "General" "Report's currency" BRL)
        (set-option! options "General" "Price Source" 'pricedb-before)
        (set-option! options "Accounts" "Investment & Cash Accounts"
                     (list petr ivvb ipca selic vwra))
        (set-option! options "FX & Risk" "Use 10Y Ticker/CDI Backfill for Stress & VaR" #f)

        (let* ((html (gnc:options->render fx-risk-scenarios-uuid options
                                          "test-fx-risk-scenarios" "e2e"))
               (sxml (gnc:options->sxml fx-risk-scenarios-uuid options
                                        "test-fx-risk-scenarios" "e2e"
                                        #:strip-tag "script"))
               (data (extract-fxr-data-json html))
               (fx-pos (vector->list (assoc-ref (assoc-ref data "fxAttribution") "positions")))
               (lt (assoc-ref data "lookthrough"))
               (find-pos (lambda (nm)
                           (find (lambda (p) (string-contains (assoc-ref p "fullName") nm))
                                 fx-pos)))
               (petr-p (find-pos "PETR4"))
               (ivvb-p (find-pos "IVVB11"))
               (ipca-p (find-pos "Tesouro IPCA"))
               (selic-p (find-pos "Tesouro Selic"))
               (vwra-p (find-pos "VWRA")))
          (test-assert "XHTML parses cleanly" sxml)
          (test-assert "Embedded fxRiskScenariosData JSON is present" data)
          (test-assert "Auto-classification maps B3 IVVB11 & VWRA to usd-global/USD, PETR4 brl-rv/BRL, IPCA/Selic"
            (and (equal? "brl-rv" (assoc-ref petr-p "factor"))
                 (equal? "BRL" (assoc-ref petr-p "exposureCurrency"))
                 (equal? "usd-global" (assoc-ref ivvb-p "factor"))
                 (equal? "USD" (assoc-ref ivvb-p "exposureCurrency"))
                 (equal? "brl-ipca" (assoc-ref ipca-p "factor"))
                 (equal? "brl-cdi" (assoc-ref selic-p "factor"))
                 (equal? "usd-global" (assoc-ref vwra-p "factor"))
                 (equal? "USD" (assoc-ref vwra-p "exposureCurrency"))))
          (test-assert "VWRA and IVVB11 both decompose +32% total into +10% local * +20% FX"
            (and (near? (assoc-ref vwra-p "fxReturn") 0.20 1e-4)
                 (near? (assoc-ref vwra-p "localReturn") 0.10 1e-4)
                 (near? (assoc-ref vwra-p "totalReturn") 0.32 1e-4)
                 (near? (assoc-ref ivvb-p "fxReturn") 0.20 1e-4)
                 (near? (assoc-ref ivvb-p "localReturn") 0.10 1e-4)
                 (near? (assoc-ref petr-p "fxReturn") 0.0 1e-6)
                 (near? (assoc-ref petr-p "localReturn") 0.10 1e-4)))
          ;; End values: PETR=1100, IVVB=1320, IPCA=1000, Selic=1000, VWRA=1320 => Total 5740, USD=2640 (45.993%)
          (test-assert "USD Look-Through includes BOTH VWRA and IVVB11 (2640 / 5740 = 45.993%)"
            (and (near? (assoc-ref lt "totalValue") 5740.0 1e-4)
                 (near? (assoc-ref lt "usdLookthroughPct") (* 100.0 (/ 2640.0 5740.0)) 1e-2))))

        ;; Override test: reclassify IVVB11 to brl-rv|BRL => USD Look-Through drops to VWRA only (1320 / 5740 = 22.9965%)
        (set-option! options "FX & Risk" "Account Factor / FX Overrides"
                     (format #f "~a=brl-rv|BRL" (gncAccountGetGUID ivvb)))
        (let* ((html-ov (gnc:options->render fx-risk-scenarios-uuid options
                                             "test-fx-risk-scenarios" "e2e-override"))
               (data-ov (extract-fxr-data-json html-ov))
               (lt-ov (assoc-ref data-ov "lookthrough"))
               (par-ov (vector->list (assoc-ref (assoc-ref data-ov "stress") "parametric")))
               (fx-up-ov (find (lambda (s) (equal? (assoc-ref s "id") "fx-usd-up-20")) par-ov)))
          (test-assert "Override IVVB11->brl-rv|BRL cuts USD Look-Through in half and FX +20% impact to +264"
            (and (near? (assoc-ref lt-ov "usdLookthroughPct") (* 100.0 (/ 1320.0 5740.0)) 1e-2)
                 (near? (assoc-ref fx-up-ov "portfolioImpact") 264.0 1e-2))))

        ;; CSV Export verification
        (let* ((template (gnc:find-report-template fx-risk-scenarios-uuid))
               (rid (gnc:make-report fx-risk-scenarios-uuid options))
               (robj (gnc-report-find rid))
               (doc ((gnc:report-template-export-thunk template) robj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "CSV export contains Effective Exposure, FX Attribution, Tail Risk, and Stress Scenarios"
            (and (string? csv)
                 (string-contains csv "Effective Exposure")
                 (string-contains csv "FX Attribution Account")
                 (string-contains csv "Tail Risk Metric")
                 (string-contains csv "Stress Scenario")
                 (string-contains csv "PETR4"))))))
    (teardown)))

(define (fx-risk-edge-cases-test)
  (test-group-with-cleanup "fx-risk-edge-cases"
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
      ;; 1. Empty account selection renders warning cleanly
      (let ((opts-empty (gnc:make-report-options fx-risk-scenarios-uuid)))
        (set-option! opts-empty "Accounts" "Investment & Cash Accounts" '())
        (let ((sxml (gnc:options->sxml fx-risk-scenarios-uuid opts-empty
                                      "test-fx-risk-scenarios" "no-acct"
                                      #:strip-tag "script")))
          (test-assert "Empty account selection renders cleanly" sxml)))

      ;; 2. Invalid date range renders warning cleanly
      (let ((opts-bad (gnc:make-report-options fx-risk-scenarios-uuid)))
        (set-option! opts-bad "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 06 2025)))
        (set-option! opts-bad "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (let ((sxml (gnc:options->sxml fx-risk-scenarios-uuid opts-bad
                                      "test-fx-risk-scenarios" "bad-dates"
                                      #:strip-tag "script")))
          (test-assert "Invalid date range shows warning"
            (string-contains (sxml->text sxml) "Start date must be earlier"))))

      ;; 3. Single report-currency cash account has 0% FX exposure and 0 FX shock
      (env-transfer env 01 01 2025 equity bank 5000)
      (let ((opts-cash (gnc:make-report-options fx-risk-scenarios-uuid)))
        (set-option! opts-cash "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! opts-cash "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! opts-cash "Accounts" "Investment & Cash Accounts" (list bank))
        (set-option! opts-cash "FX & Risk" "Use 10Y Ticker/CDI Backfill for Stress & VaR" #f)
        (let* ((html (gnc:options->render fx-risk-scenarios-uuid opts-cash
                                          "test-fx-risk-scenarios" "cash-only"))
               (data (extract-fxr-data-json html))
               (lt (assoc-ref data "lookthrough"))
               (par (vector->list (assoc-ref (assoc-ref data "stress") "parametric")))
               (fx-up (find (lambda (s) (equal? (assoc-ref s "id") "fx-usd-up-20")) par)))
          (test-assert "Single report-currency cash has 0% foreign exposure and 0 FX shock impact"
            (and (near? (assoc-ref lt "foreignCurrencyPct") 0.0 1e-6)
                 (near? (assoc-ref fx-up "portfolioImpact") 0.0 1e-6))))))
    (teardown)))

(define (fx-risk-regressions-test)
  (test-group-with-cleanup "fx-risk-regressions"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (BRL (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (USD (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
           (now-t (current-time))
           (today-iso (gnc-print-time64 now-t iso-fmt))
           (tmp-cache (format #f "/tmp/gnc-fxr-test-cache-~a" (getpid)))
           (prev-cache-env (getenv "GNC_BENCHMARK_CACHE_DIR"))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank BRL" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Tesouro Reserva" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Previdencia UnpricedStart" (list (cons 'type ACCT-TYPE-MUTUAL)))
                            (list "Previdencia MidPeriod" (list (cons 'type ACCT-TYPE-MUTUAL)))
                            (list "WRLD11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Salario" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Equity BRL" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (RESERVA (gnc-commodity-new book "Tesouro Reserva" "Tesouro Direto" "TRES" "" 1))
           (PREV-A (gnc-commodity-new book "Fundo Prev A" "FUNDS" "PREVA" "" 100))
           (PREV-B (gnc-commodity-new book "Fundo Prev B" "FUNDS" "PREVB" "" 100))
           (WRLD (gnc-commodity-new book "Investo WRLD11" "B3" "WRLD11" "" 1))
           (bank (cdr (assoc "Bank BRL" accounts)))
           (reserva (cdr (assoc "Tesouro Reserva" accounts)))
           (prev-a (cdr (assoc "Previdencia UnpricedStart" accounts)))
           (prev-b (cdr (assoc "Previdencia MidPeriod" accounts)))
           (wrld (cdr (assoc "WRLD11" accounts)))
           (salario (cdr (assoc "Salario" accounts)))
           (eq-brl (cdr (assoc "Equity BRL" accounts))))
      (for-each (cut xaccAccountSetCommodity <> BRL) (list bank salario eq-brl))
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list RESERVA PREV-A PREV-B WRLD))
      (xaccAccountSetCommodity reserva RESERVA)
      (xaccAccountSetCommodity prev-a PREV-A)
      (xaccAccountSetCommodity prev-b PREV-B)
      (xaccAccountSetCommodity wrld WRLD)

      ;; Temp FX_USD_BRL.csv with 2025-01-01=5.00 and today=5.75 (+15% FX), plus ONE stale 2024-06-01 pricedb quote
      (unless (file-exists? tmp-cache) (mkdir tmp-cache))
      (call-with-output-file (string-append tmp-cache "/FX_USD_BRL.csv")
        (lambda (p)
          (format p "# fetched: 2025-01-01..~a\n# currency: BRL\n# source: yahoo_fx\ndate,value\n2025-01-01,5.00\n~a,5.75\n"
                  today-iso today-iso)))
      (setenv "GNC_BENCHMARK_CACHE_DIR" tmp-cache)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 01 06 2024) 24/5)

      ;; Seed BRL
      (env-create-multisplit-transaction
       env 01 12 2024
       (list (vector eq-brl -20000 -20000) (vector bank 20000 20000))
       #:currency BRL #:pricedb? #f)

      ;; 1. Tesouro Reserva
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank -1000 -1000) (vector reserva 1000 100))
       #:currency BRL #:pricedb? #f)

      ;; 2. Previdencia UnpricedStart: bought 2024-12-01 (500 quotas @ 2.00 = 1000), NO pricedb before 2025-01-01!
      (env-create-multisplit-transaction
       env 01 12 2024
       (list (vector bank -1000 -1000) (vector prev-a 1000 500))
       #:currency BRL #:pricedb? #f)

      ;; 3. Previdencia MidPeriod: funded directly from Income:Salario in 2025 (500 @ 2.00 + 500 @ 2.10 = 2050 flow)
      (env-create-multisplit-transaction
       env 15 02 2025
       (list (vector salario -1000 -1000) (vector prev-b 1000 500))
       #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 03 2025
       (list (vector salario -1050 -1050) (vector prev-b 1050 500))
       #:currency BRL #:pricedb? #f)

      ;; 4. WRLD11 (1000 BRL before 2025-01-01, priced in BRL)
      (env-create-multisplit-transaction
       env 15 12 2024
       (list (vector bank -1000 -1000) (vector wrld 1000 10))
       #:currency BRL #:pricedb? #f)

      ;; Prices (note PREV-A intentionally has NO price <= 2025-01-01!)
      (gnc-pricedb-create BRL RESERVA (gnc-dmy2time64 31 12 2024) 10)
      (gnc-pricedb-create BRL RESERVA now-t 10)
      (gnc-pricedb-create BRL PREV-A  now-t 11/5) ; 2.20 => 1100 vs recovered start 1000 (+10%)
      (gnc-pricedb-create BRL PREV-B  now-t 11/5) ; 2.20 => 2200 vs 2050 payroll netFlow (P&L +150)
      (gnc-pricedb-create BRL WRLD    (gnc-dmy2time64 31 12 2024) 100)
      (gnc-pricedb-create BRL WRLD    now-t 1265/10) ; 126.50 (+26.5% total BRL ~ +10% local * +15% FX)

      (dynamic-wind
        (lambda () #f)
        (lambda ()
          (let ((opts (gnc:make-report-options fx-risk-scenarios-uuid)))
            (set-option! opts "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            ;; Intentionally use a future End Date (2099-12-31) to test today-clamping!
            (set-option! opts "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 31 12 2099)))
            (set-option! opts "General" "Report's currency" BRL)
            (set-option! opts "General" "Price Source" 'pricedb-before)
            (set-option! opts "Accounts" "Investment & Cash Accounts"
                         (list reserva prev-a prev-b wrld))
            (set-option! opts "FX & Risk" "Use 10Y Ticker/CDI Backfill for Stress & VaR" #f)

            (let* ((html (gnc:options->render fx-risk-scenarios-uuid opts
                                              "test-fx-risk-scenarios" "regressions"))
                   (data (extract-fxr-data-json html))
                   (fx-pos (vector->list (assoc-ref (assoc-ref data "fxAttribution") "positions")))
                   (find-p (lambda (nm) (find (lambda (p) (string-contains (assoc-ref p "fullName") nm)) fx-pos)))
                   (res-p (find-p "Tesouro Reserva"))
                   (pa-p (find-p "UnpricedStart"))
                   (pb-p (find-p "MidPeriod"))
                   (wrld-p (find-p "WRLD11"))
                   (fx-rates (assoc-ref data "fxRatesByCurrency")))
              (test-assert "Tesouro Reserva auto-classifies as brl-cdi/BRL (not brl-rv)"
                (and (equal? "brl-cdi" (assoc-ref res-p "factor"))
                     (equal? "BRL" (assoc-ref res-p "exposureCurrency"))))
              (test-assert "Future End Date + stale pricedb falls back to FX_USD_BRL.csv (+15% FX)"
                (and (near? (assoc-ref wrld-p "fxReturn") 0.15 1e-4)
                     (near? (assoc-ref wrld-p "localReturn") 0.10 1e-4)
                     (near? (assoc-ref fx-rates "USD") 0.15 1e-4)))
              (test-assert "Unpriced starting Previdencia recovers startValue=1000 from txn cost (+10% return)"
                (and (near? (assoc-ref pa-p "startValue") 1000.0 1e-4)
                     (near? (assoc-ref pa-p "totalPnl") 100.0 1e-4)
                     (near? (assoc-ref pa-p "totalReturn") 0.10 1e-4)))
              (test-assert "Payroll Previdencia funded from Salario counts 2050 as netFlow (P&L +150, TWR ~ 7.6%)"
                (and (near? (assoc-ref pb-p "netFlow") 2050.0 1e-4)
                     (near? (assoc-ref pb-p "totalPnl") 150.0 1e-4)
                     (< (abs (assoc-ref pb-p "totalReturn")) 0.20)))
              (test-assert "Custom shock sliders render summary banner, renderStress handler, and highlighted table row"
                (and (string-contains html "-custom-summary")
                     (string-contains html "function renderStress()")
                     (string-contains html "fxr-custom-row"))))))
        (lambda ()
          (if prev-cache-env
              (setenv "GNC_BENCHMARK_CACHE_DIR" prev-cache-env)
              (unsetenv "GNC_BENCHMARK_CACHE_DIR"))
          (system* "rm" "-rf" tmp-cache))))
    (teardown)))
