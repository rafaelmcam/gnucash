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
  (fx-risk-brazil-tail-test)
  (fx-risk-hedge-planner-test)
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
          (test-assert "Brazil Tail Risk UI & JS helpers are present in rendered HTML"
            (and (assoc-ref data "brazilTailRisk")
                 (string-contains html "-br-tail-kpis")
                 (string-contains html "-br-tail-heatmap")
                 (string-contains html "function computeBrazilTailRisk(")))
          (test-assert "Auto-classification maps B3 IVVB11 & VWRA to usd-global/USD, PETR4 brl-rv/BRL, IPCA/Selic + Custody"
            (and (equal? "brl-rv" (assoc-ref petr-p "factor"))
                 (equal? "BRL" (assoc-ref petr-p "exposureCurrency"))
                 (equal? "br-local" (assoc-ref petr-p "custody"))
                 (equal? "usd-global" (assoc-ref ivvb-p "factor"))
                 (equal? "USD" (assoc-ref ivvb-p "exposureCurrency"))
                 (equal? "br-b3-fx" (assoc-ref ivvb-p "custody"))
                 (equal? "brl-ipca" (assoc-ref ipca-p "factor"))
                 (equal? "brl-cdi" (assoc-ref selic-p "factor"))
                 (equal? "usd-global" (assoc-ref vwra-p "factor"))
                 (equal? "USD" (assoc-ref vwra-p "exposureCurrency"))
                 (equal? "offshore" (assoc-ref vwra-p "custody"))))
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
          (test-assert "CSV export contains Effective Exposure, FX Attribution, Tail Risk, Stress, Brazil Tail Risk, and Hedge Planner"
            (and (string? csv)
                 (string-contains csv "Effective Exposure")
                 (string-contains csv "FX Attribution Account")
                 (string-contains csv "Tail Risk Metric")
                 (string-contains csv "Stress Scenario")
                 (string-contains csv "Brazil Tail Risk Scenario")
                 (string-contains csv "Brazil Hedge Profile")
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

(define (fx-risk-brazil-tail-test)
  (test-group "fx-risk-brazil-tail-unit"
    (let* ((find-br (lambda (bt id)
                      (find (lambda (s) (equal? (assoc-ref s 'id) id))
                            (assoc-ref bt 'scenarios))))
           ;; 1. Mixed portfolio verifying concentration KPIs & multi-custody
           (mixed-pos
            (list
             '((fullName . "Selic") (marketValue . 2000.0) (factor . brl-cdi) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
             '((fullName . "IPCA 2028") (marketValue . 1000.0) (factor . brl-ipca) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "short"))
             '((fullName . "IPCA 2055") (marketValue . 1000.0) (factor . brl-ipca) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "long"))
             '((fullName . "PETR4") (marketValue . 1000.0) (factor . brl-rv) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
             '((fullName . "WRLD11 B3") (marketValue . 2000.0) (factor . usd-global) (exposureCurrency . "USD") (custody . "br-b3-fx") (durationBucket . "na"))
             '((fullName . "IB01 Offshore") (marketValue . 1500.0) (factor . usd-rf) (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na"))
             '((fullName . "VWRA Offshore") (marketValue . 1000.0) (factor . usd-global) (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na"))
             '((fullName . "BTC Ledger") (marketValue . 500.0) (factor . crypto-gold) (exposureCurrency . "USD") (custody . "self-custody") (durationBucket . "na"))))
           (bt-mixed (gnc:compute-brazil-tail-risk mixed-pos "BRL")))
      (test-assert "Brazil Tail concentration breakdown tracks BRL, BR-Local, BR-B3-FX, Jurisdiction BR, and Offshore+Self"
        (and (near? (assoc-ref bt-mixed 'totalValue) 10000.0 1e-4)
             (near? (assoc-ref bt-mixed 'brlCurrencyPct) 50.0 1e-4)
             (near? (assoc-ref bt-mixed 'sovereignBrPct) 50.0 1e-4)
             (near? (assoc-ref bt-mixed 'b3DollarizedPct) 20.0 1e-4)
             (near? (assoc-ref bt-mixed 'jurisdictionBrPct) 70.0 1e-4)
             (near? (assoc-ref bt-mixed 'offshorePct) 25.0 1e-4)
             (near? (assoc-ref bt-mixed 'selfCustodyPct) 5.0 1e-4)
             (near? (assoc-ref bt-mixed 'offshoreProtectedPct) 30.0 1e-4)
             (near? (assoc-ref bt-mixed 'usdRfPct) 15.0 1e-4)
             (near? (assoc-ref bt-mixed 'longDurationBrPct) 10.0 1e-4)
             (near? (assoc-ref bt-mixed 'riskScore)
                    (+ (* 0.35 50.0) (* 0.30 50.0) (* 0.25 70.0) (* 0.10 10.0))
                    1e-4))))

    ;; 2. Duration sensitivity: IPCA+ Long loses -49.5% vs IPCA+ Short -9.0% in Fiscal Dominance
    (let* ((bt-short (gnc:compute-brazil-tail-risk
                      '(((fullName . "IPCA Short") (marketValue . 1000.0) (factor . brl-ipca)
                         (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "short")))
                      "BRL"))
           (bt-long (gnc:compute-brazil-tail-risk
                     '(((fullName . "IPCA Long") (marketValue . 1000.0) (factor . brl-ipca)
                        (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "long")))
                     "BRL"))
           (sc-s (find (lambda (s) (equal? (assoc-ref s 'id) "br-fiscal-dominance")) (assoc-ref bt-short 'scenarios)))
           (sc-l (find (lambda (s) (equal? (assoc-ref s 'id) "br-fiscal-dominance")) (assoc-ref bt-long 'scenarios))))
      (test-assert "Fiscal Dominance penalizes Long IPCA+ (-49.5%) much harder than Short IPCA+ (-9.0%)"
        (and (near? (assoc-ref sc-s 'nominalReturnPct) -9.0 1e-4)
             (near? (assoc-ref sc-l 'nominalReturnPct) -49.5 1e-4))))

    ;; 3. usd-rf vs usd-global in Perfect Storm: T-Bills +40.4% vs Global Equities -5.5%
    (let* ((bt-rf (gnc:compute-brazil-tail-risk
                   '(((fullName . "IB01") (marketValue . 1000.0) (factor . usd-rf)
                      (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na")))
                   "BRL"))
           (bt-eq (gnc:compute-brazil-tail-risk
                   '(((fullName . "VWRA") (marketValue . 1000.0) (factor . usd-global)
                      (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na")))
                   "BRL"))
           (sc-rf (find (lambda (s) (equal? (assoc-ref s 'id) "br-perfect-storm")) (assoc-ref bt-rf 'scenarios)))
           (sc-eq (find (lambda (s) (equal? (assoc-ref s 'id) "br-perfect-storm")) (assoc-ref bt-eq 'scenarios))))
      (test-assert "Perfect Storm: usd-rf gains +40.4% while usd-global falls -5.5%"
        (and (near? (assoc-ref sc-rf 'nominalReturnPct) 40.4 1e-4)
             (near? (assoc-ref sc-eq 'nominalReturnPct) -5.5 1e-4))))

    ;; 4. Custody differentiation in Sovereign Confiscation: Offshore (+71.0%) vs B3 Dollarized (+11.15%)
    (let* ((bt-off (gnc:compute-brazil-tail-risk
                    '(((fullName . "VWRA") (marketValue . 1000.0) (factor . usd-global)
                       (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na")))
                    "BRL"))
           (bt-b3 (gnc:compute-brazil-tail-risk
                   '(((fullName . "IVVB11") (marketValue . 1000.0) (factor . usd-global)
                      (exposureCurrency . "USD") (custody . "br-b3-fx") (durationBucket . "na")))
                   "BRL"))
           (sc-off (find (lambda (s) (equal? (assoc-ref s 'id) "br-sovereign-confiscation")) (assoc-ref bt-off 'scenarios)))
           (sc-b3 (find (lambda (s) (equal? (assoc-ref s 'id) "br-sovereign-confiscation")) (assoc-ref bt-b3 'scenarios))))
      (test-assert "Sovereign Confiscation differentiates Offshore (+71% BRL / -5% USD) vs B3-FX (+11.15% BRL / -38.25% USD)"
        (and (near? (assoc-ref sc-off 'nominalReturnPct) 71.0 1e-4)
             (near? (assoc-ref sc-off 'usdPowerReturnPct) -5.0 1e-4)
             (near? (assoc-ref sc-b3 'nominalReturnPct) 11.15 1e-4)
             (near? (assoc-ref sc-b3 'usdPowerReturnPct) -38.25 1e-4))))

    ;; 5. Multi-lens purchasing power math on 100% CDI in Fiscal Dominance
    (let* ((bt-cdi (gnc:compute-brazil-tail-risk
                    '(((fullName . "CDI") (marketValue . 1000.0) (factor . brl-cdi)
                       (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na")))
                    "BRL"))
           (sc-cdi (find (lambda (s) (equal? (assoc-ref s 'id) "br-fiscal-dominance")) (assoc-ref bt-cdi 'scenarios))))
      (test-assert "Multi-lens CDI in Fiscal Dominance: +2% nominal, -8.93% real, -27.14% USD power"
        (and (near? (assoc-ref sc-cdi 'nominalReturnPct) 2.0 1e-4)
             (near? (assoc-ref sc-cdi 'realReturnPct) (* 100.0 (- (/ 1.02 1.12) 1.0)) 1e-3)
             (near? (assoc-ref sc-cdi 'usdPowerReturnPct) (* 100.0 (- (/ 1.02 1.40) 1.0)) 1e-3))))

    ;; 6. Historical BR crisis windows (2015-2016 fiscal + 2017 Joesley Day)
    (let* ((st-h (gnc:compute-stress-scenarios
                  '(((fullName . "PETR4") (marketValue . 1000.0) (factor . brl-rv) (exposureCurrency . "BRL")))
                  "BRL"
                  '("2015-01-31" "2015-07-31" "2016-01-31" "2017-04-30" "2017-05-31" "2017-06-30" "2018-01-31")
                  '(-0.10 -0.20 0.05 -0.15 -0.05 0.02)
                  '()))
           (hist (assoc-ref st-h 'historical))
           (h15 (find (lambda (s) (equal? (assoc-ref s 'id) "hist-br-2015-2016")) hist))
           (h17 (find (lambda (s) (equal? (assoc-ref s 'id) "hist-br-joesley-2017")) hist)))
      (test-assert "BR Historical replay computes exact 2015-2016 (-28%) and Joesley Day (-19.25%)"
        (and h15 h17
             (near? (assoc-ref h15 'portfolioReturnPct) -28.0 1e-4)
             (near? (assoc-ref h17 'portfolioReturnPct) -19.25 1e-4)))))

  ;; 7. E2E test: auto-classification of custody & duration + 4-part override
  (test-group-with-cleanup "fx-risk-brazil-tail-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (BRL (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (USD (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (IVVB (gnc-commodity-new book "iShares SP500 B3" "B3" "IVVB11" "" 1))
           (USDB (gnc-commodity-new book "Investo US Treasury B3" "B3" "USDB11" "" 1))
           (BSHV (gnc-commodity-new book "iShares Short Treasury BDR" "BDR" "BSHV39" "" 1))
           (VWRA (gnc-commodity-new book "Vanguard FTSE All-World" "LSE" "VWRA" "" 1))
           (IB01 (gnc-commodity-new book "iShares Treasury Bond 0-1yr" "LSE" "IB01" "" 1))
           (BTC  (gnc-commodity-new book "Bitcoin" "CRYPTO" "BTC" "" 1))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank BRL" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Bank USD" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Tesouro IPCA 2055 Longo" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Tesouro IPCA 2028 Curto" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "IVVB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "USDB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "BSHV39" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "VWRA" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "IB01" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "BTC Cold Wallet" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Equity BRL" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Equity USD" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (bank-brl (cdr (assoc "Bank BRL" accounts)))
           (bank-usd (cdr (assoc "Bank USD" accounts)))
           (ipca-long (cdr (assoc "Tesouro IPCA 2055 Longo" accounts)))
           (ipca-short (cdr (assoc "Tesouro IPCA 2028 Curto" accounts)))
           (ivvb (cdr (assoc "IVVB11" accounts)))
           (usdb (cdr (assoc "USDB11" accounts)))
           (bshv (cdr (assoc "BSHV39" accounts)))
           (vwra (cdr (assoc "VWRA" accounts)))
           (ib01 (cdr (assoc "IB01" accounts)))
           (btc  (cdr (assoc "BTC Cold Wallet" accounts)))
           (eq-brl (cdr (assoc "Equity BRL" accounts)))
           (eq-usd (cdr (assoc "Equity USD" accounts))))
      (for-each (cut xaccAccountSetCommodity <> BRL)
                (list bank-brl ipca-long ipca-short eq-brl))
      (for-each (cut xaccAccountSetCommodity <> USD) (list bank-usd eq-usd))
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list IVVB USDB BSHV VWRA IB01 BTC))
      (xaccAccountSetCommodity ivvb IVVB)
      (xaccAccountSetCommodity usdb USDB)
      (xaccAccountSetCommodity bshv BSHV)
      (xaccAccountSetCommodity vwra VWRA)
      (xaccAccountSetCommodity ib01 IB01)
      (xaccAccountSetCommodity btc BTC)

      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 12 2024) 5)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 03 2025) 5)
      (env-transfer env 01 12 2024 eq-brl bank-brl 15000)
      (env-transfer env 01 12 2024 bank-brl ipca-long 2000)
      (env-transfer env 01 12 2024 bank-brl ipca-short 2000)
      (env-create-transaction env (gnc-dmy2time64 01 12 2024) eq-usd bank-usd 1000)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-brl -2000 -2000) (vector ivvb 2000 20)) #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-brl -1000 -1000) (vector usdb 1000 10)) #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-brl -1000 -1000) (vector bshv 1000 10)) #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-usd -200 -200) (vector vwra 200 10)) #:currency USD #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-usd -200 -200) (vector ib01 200 10)) #:currency USD #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-usd -100 -100) (vector btc 100 1)) #:currency USD #:pricedb? #f)
      (gnc-pricedb-create BRL IVVB (gnc-dmy2time64 31 03 2025) 100)
      (gnc-pricedb-create BRL USDB (gnc-dmy2time64 31 03 2025) 100)
      (gnc-pricedb-create BRL BSHV (gnc-dmy2time64 31 03 2025) 100)
      (gnc-pricedb-create USD VWRA (gnc-dmy2time64 31 03 2025) 20)
      (gnc-pricedb-create USD IB01 (gnc-dmy2time64 31 03 2025) 20)
      (gnc-pricedb-create USD BTC  (gnc-dmy2time64 31 03 2025) 100)

      (let ((opts (gnc:make-report-options fx-risk-scenarios-uuid)))
        (set-option! opts "General" "Start Date" (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! opts "General" "End Date" (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! opts "General" "Report's currency" BRL)
        (set-option! opts "General" "Price Source" 'pricedb-before)
        (set-option! opts "Accounts" "Investment & Cash Accounts"
                     (list ipca-long ipca-short ivvb usdb bshv vwra ib01 btc))
        (set-option! opts "FX & Risk" "Use 10Y Ticker/CDI Backfill for Stress & VaR" #f)

        (let* ((sxml (gnc:options->sxml fx-risk-scenarios-uuid opts
                                        "test-fx-risk-scenarios" "br-tail-e2e"
                                        #:strip-tag "script"))
               (html (gnc:options->render fx-risk-scenarios-uuid opts
                                          "test-fx-risk-scenarios" "br-tail-e2e"))
               (data (extract-fxr-data-json html))
               (pos (vector->list (assoc-ref (assoc-ref data "fxAttribution") "positions")))
               (find-p (lambda (nm) (find (lambda (p) (string-contains (assoc-ref p "fullName") nm)) pos)))
               (lt (assoc-ref data "lookthrough"))
               (bt (assoc-ref data "brazilTailRisk"))
               (sc-list (vector->list (assoc-ref bt "scenarios")))
               (ext-before (find (lambda (s) (equal? (assoc-ref s "id") "br-sovereign-confiscation")) sc-list))
               (bkt-contribs (assoc-ref ext-before "bucketContributions")))
          (test-assert "Brazil Tail E2E XHTML parses cleanly" sxml)
          (test-assert "Auto-detection differentiates 4 foreign asset classes (B3 RF, B3 RV, Offshore RF, Offshore RV) plus local/self-custody"
            (and (equal? "long" (assoc-ref (find-p "2055 Longo") "durationBucket"))
                 (equal? "br-local" (assoc-ref (find-p "2055 Longo") "custody"))
                 (equal? "short" (assoc-ref (find-p "2028 Curto") "durationBucket"))
                 (equal? "usd-global" (assoc-ref (find-p "IVVB11") "factor"))
                 (equal? "br-b3-fx" (assoc-ref (find-p "IVVB11") "custody"))
                 (equal? "usd-rf" (assoc-ref (find-p "USDB11") "factor"))
                 (equal? "br-b3-fx" (assoc-ref (find-p "USDB11") "custody"))
                 (equal? "usd-rf" (assoc-ref (find-p "BSHV39") "factor"))
                 (equal? "br-b3-fx" (assoc-ref (find-p "BSHV39") "custody"))
                 (equal? "usd-global" (assoc-ref (find-p "VWRA") "factor"))
                 (equal? "offshore" (assoc-ref (find-p "VWRA") "custody"))
                 (equal? "usd-rf" (assoc-ref (find-p "IB01") "factor"))
                 (equal? "offshore" (assoc-ref (find-p "IB01") "custody"))
                 (equal? "self-custody" (assoc-ref (find-p "BTC") "custody"))
                 (> (assoc-ref lt "b3FxRfPct") 0.0)
                 (> (assoc-ref lt "b3FxRvPct") 0.0)
                 (> (assoc-ref lt "offshoreRfPct") 0.0)
                 (> (assoc-ref lt "offshoreRvPct") 0.0)
                 (number? (assoc-ref bkt-contribs "br-b3-fx-rf"))
                 (number? (assoc-ref bkt-contribs "br-b3-fx-rv"))))

          ;; 4-part override: move IVVB11 from br-b3-fx -> offshore -> drops b3FxRvPct to 0 while keeping b3FxRfPct (USDB11+BSHV39) & improving Sovereign Confiscation
          (set-option! opts "FX & Risk" "Account Factor / FX Overrides"
                       (format #f "~a=usd-global|USD|offshore|na" (gncAccountGetGUID ivvb)))
          (let* ((html-ov (gnc:options->render fx-risk-scenarios-uuid opts
                                               "test-fx-risk-scenarios" "br-tail-e2e-ov"))
                 (data-ov (extract-fxr-data-json html-ov))
                 (bt-ov (assoc-ref data-ov "brazilTailRisk"))
                 (ext-after (find (lambda (s) (equal? (assoc-ref s "id") "br-sovereign-confiscation"))
                                  (vector->list (assoc-ref bt-ov "scenarios")))))
            (test-assert "4-part override moves IVVB11 to offshore, drops b3FxRvPct to 0 keeping b3FxRfPct, and improves Sovereign Confiscation"
              (and (near? (assoc-ref bt-ov "b3FxRvPct") 0.0 1e-4)
                   (> (assoc-ref bt-ov "b3FxRfPct") 0.0)
                   (< (assoc-ref bt-ov "b3DollarizedPct") (assoc-ref bt "b3DollarizedPct"))
                   (> (assoc-ref bt-ov "offshoreProtectedPct") (assoc-ref bt "offshoreProtectedPct"))
                   (> (assoc-ref ext-after "nominalReturnPct") (assoc-ref ext-before "nominalReturnPct"))))))))
      (teardown)))

(define (fx-risk-hedge-planner-test)
  (test-group "fx-risk-hedge-planner-unit"
    (let* ((find-p (lambda (plan id)
                     (find (lambda (p) (equal? (assoc-ref p 'id) id))
                           (assoc-ref plan 'profiles)))))
      ;; 1. Vulnerable BR-only portfolio -> Moderate & Strong shields improve loss & meet offshore floor
      (let* ((br-only
              (list
               '((fullName . "Acoes BR") (marketValue . 5000.0) (factor . brl-rv) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
               '((fullName . "IPCA 2055") (marketValue . 3000.0) (factor . brl-ipca) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "long"))
               '((fullName . "Selic") (marketValue . 2000.0) (factor . brl-cdi) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))))
             (plan (gnc:compute-brazil-hedge-plan br-only "BRL" '()))
             (p-cur (find-p plan "current"))
             (p-mod (find-p plan "moderate"))
             (p-str (find-p plan "strong")))
        (test-assert "Moderate and Strong shields reduce BR crisis loss, respect caps, and track carry drag"
          (and (> (assoc-ref p-mod 'worstCoreRealPct) (assoc-ref p-cur 'worstCoreRealPct))
               (> (assoc-ref p-str 'worstCoreRealPct) (assoc-ref p-mod 'worstCoreRealPct))
               (>= (assoc-ref p-mod 'offshoreProtectedPct) 14.99)
               (<= (assoc-ref p-mod 'defensivePct) 40.01)
               (>= (assoc-ref p-str 'offshoreProtectedPct) 24.99)
               (<= (assoc-ref p-str 'defensivePct) 55.01)
               (<= (assoc-ref (assoc-ref p-str 'weights) 'offshore-crypto-gold) 15.01)
               (real? (assoc-ref p-str 'carryDragPct))
               (> (assoc-ref p-str 'turnoverPct) 0.0)
               (< (assoc-ref p-cur 'resilienceScore) 45.0)
               (> (assoc-ref p-str 'resilienceScore) (assoc-ref p-mod 'resilienceScore))
               (> (assoc-ref p-mod 'resilienceScore) (assoc-ref p-cur 'resilienceScore))
               (member (assoc-ref p-cur 'resilienceGrade) '("D" "F"))
               (near? (assoc-ref p-cur 'alignmentPct) 100.0 1e-4))))

      ;; 1b. Direct resilience score & Macro Class solver tests
      (let* ((sc-bad (gnc:compute-brazil-resilience-score -32.0 -38.0 -55.0 0.0))
             (sc-good (gnc:compute-brazil-resilience-score -4.0 -10.0 -15.0 45.0))
             (mvecs (vector
                     #(0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0)   ;; BR RV (idx 4)
                     #(0.0 0.0 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)   ;; BR IPCA Long (idx 2)
                     #(0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.5 0.5 0.0))) ;; Offshore USD 50/50 RF+Eq (idx 7,8)
             (cur-w #(0.5 0.5 0.0))
             (lo-w  #(0.05 0.05 0.05))
             (hi-w  #(0.80 0.80 0.70))
             (sol (gnc:compute-macro-brazil-hedge-weights
                   mvecs cur-w lo-w hi-w
                   '((selectedProfile . "strong") (lens . "real")
                     (maxLossPct . -5.0) (minOffshorePct . 25.0) (maxDefensivePct . 55.0))))
             (w-sol (assoc-ref sol 'weights)))
        (test-assert "Resilience grader scores shielded portfolio A/A+ vs D/F for vulnerable BR"
          (and (< (assoc-ref sc-bad 'score) 25.0)
               (equal? "F" (assoc-ref sc-bad 'grade))
               (>= (assoc-ref sc-good 'score) 80.0)
               (member (assoc-ref sc-good 'grade) '("A" "A+"))))
        (test-assert "Macro hedge solver respects bounds, sums to 1, adds Offshore USD, and boosts resilience"
          (and (= 3 (vector-length w-sol))
               (near? (+ (vector-ref w-sol 0) (vector-ref w-sol 1) (vector-ref w-sol 2)) 1.0 1e-5)
               (>= (vector-ref w-sol 0) (- (vector-ref lo-w 0) 1e-5))
               (<= (vector-ref w-sol 2) (+ (vector-ref hi-w 2) 1e-5))
               (>= (vector-ref w-sol 2) 0.249)
               (> (assoc-ref (assoc-ref sol 'recommendedResilience) 'score)
                  (assoc-ref (assoc-ref sol 'currentResilience) 'score)))))

      ;; 1c. 4 foreign asset classes unit tests (effective exposure + 10-sleeve hedge + 4-foreign macro solver)
      (let* ((pos4
              (list
               '((fullName . "Selic") (marketValue . 5000.0) (factor . brl-cdi) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
               '((fullName . "USDB11") (marketValue . 1000.0) (factor . usd-rf) (exposureCurrency . "USD") (custody . "br-b3-fx") (durationBucket . "na"))
               '((fullName . "IVVB11") (marketValue . 1500.0) (factor . usd-global) (exposureCurrency . "USD") (custody . "br-b3-fx") (durationBucket . "na"))
               '((fullName . "IB01") (marketValue . 1250.0) (factor . usd-rf) (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na"))
               '((fullName . "VWRA") (marketValue . 1250.0) (factor . usd-global) (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na"))))
             (lt4 (gnc:compute-effective-exposure pos4 "BRL"))
             (fb4 (assoc-ref lt4 'foreignBreakdown))
             (fb-pct (lambda (bk)
                       (let ((r (find (lambda (x) (equal? (assoc-ref x 'bucket) bk)) fb4)))
                         (and r (assoc-ref r 'weightPct)))))
             (plan4 (gnc:compute-brazil-hedge-plan pos4 "BRL" '()))
             (p4-cur (find-p plan4 "current"))
             (mvecs4 (vector
                      #(1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)  ;; BR CDI
                      #(0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0 0.0)  ;; Ext B3 RF (USDB11)
                      #(0.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0 0.0)  ;; Ext B3 RV (IVVB11)
                      #(0.0 0.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0 0.0)  ;; Ext Offsh RF (IB01)
                      #(0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 1.0 0.0)));; Ext Offsh RV (VWRA)
             (sol4 (gnc:compute-macro-brazil-hedge-weights
                    mvecs4 #(0.6 0.1 0.1 0.1 0.1) #(0.0 0.0 0.0 0.0 0.0) #(1.0 0.5 0.5 0.5 0.5)
                    '((selectedProfile . "extreme") (lens . "usd")
                      (maxLossPct . -20.0) (minOffshorePct . 45.0) (maxDefensivePct . 70.0))))
             (w4 (assoc-ref sol4 'weights)))
        (test-assert "Effective exposure, 10-sleeve planner, and macro solver separate all 4 foreign asset classes"
          (and (near? (fb-pct "br-b3-fx-rf") 10.0 1e-4)
               (near? (fb-pct "br-b3-fx-rv") 15.0 1e-4)
               (near? (fb-pct "offshore-usd-rf") 12.5 1e-4)
               (near? (fb-pct "offshore-eq") 12.5 1e-4)
               (near? (assoc-ref lt4 'b3FxRfPct) 10.0 1e-4)
               (near? (assoc-ref lt4 'b3FxRvPct) 15.0 1e-4)
               (near? (assoc-ref lt4 'offshoreRfPct) 12.5 1e-4)
               (near? (assoc-ref lt4 'offshoreRvPct) 12.5 1e-4)
               (= 10 (length (assoc-ref plan4 'sleeves)))
               (near? (assoc-ref p4-cur 'b3FxRfPct) 10.0 1e-4)
               (near? (assoc-ref p4-cur 'b3FxRvPct) 15.0 1e-4)
               (near? (assoc-ref p4-cur 'offshoreRfPct) 12.5 1e-4)
               (near? (assoc-ref p4-cur 'offshoreRvPct) 12.5 1e-4)
               (= 5 (vector-length w4))
               (>= (+ (vector-ref w4 3) (vector-ref w4 4)) 0.449))))

      ;; 2. Extreme shield distinguishes B3-FX (WRLD11) from true Offshore and rotates B3-FX -> Offshore
      (let* ((b3-heavy
              (list
               '((fullName . "Selic") (marketValue . 5000.0) (factor . brl-cdi) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
               '((fullName . "WRLD11 B3") (marketValue . 5000.0) (factor . usd-global) (exposureCurrency . "USD") (custody . "br-b3-fx") (durationBucket . "na"))))
             (plan2 (gnc:compute-brazil-hedge-plan b3-heavy "BRL" '()))
             (p2-cur (find-p plan2 "current"))
             (p2-ext (find-p plan2 "extreme")))
        (test-assert "Extreme shield rotates BR-B3-FX into true Offshore and cuts Sovereign USD loss"
          (and (< (assoc-ref p2-ext 'b3DollarizedPct) (assoc-ref p2-cur 'b3DollarizedPct))
               (>= (assoc-ref p2-ext 'offshoreProtectedPct) 44.99)
               (> (assoc-ref p2-ext 'extremeUsdPct) (assoc-ref p2-cur 'extremeUsdPct)))))

      ;; 3. Exact Zero-Tax Contribution Transition math: 90k CDI + 10k Offshore, minOffshore=30%, contrib=5000/mo -> 28571.43 / 6m
      (let* ((zt-pos
              (list
               '((fullName . "Selic") (marketValue . 90000.0) (factor . brl-cdi) (exposureCurrency . "BRL") (custody . "br-local") (durationBucket . "na"))
               '((fullName . "IB01 Offshore") (marketValue . 10000.0) (factor . usd-rf) (exposureCurrency . "USD") (custody . "offshore") (durationBucket . "na"))))
             (plan3 (gnc:compute-brazil-hedge-plan
                     zt-pos "BRL"
                     '((lens . "real") (maxLossPct . -40.0) (minOffshorePct . 30.0)
                       (maxDefensivePct . 50.0) (includeExtreme . #f) (monthlyContrib . 5000.0))))
             (p3-cus (find-p plan3 "custom"))
             (split-sum (fold (lambda (kv a) (+ a (cdr kv))) 0.0 (assoc-ref p3-cus 'monthlySplit))))
        (test-assert "Zero-tax contribution plan yields exact R$ 28,571.43 (6 months @ R$ 5k/mo) and split sums to 5000"
          (and (near? (assoc-ref p3-cus 'contribNeeded) (/ 20000.0 0.70) 1.0)
               (= (assoc-ref p3-cus 'monthsToTarget) 6)
               (near? split-sum 5000.0 1e-3))))))

  ;; 4. E2E test: Hedge Planner UI, JSON payload, XHTML validity
  (test-group-with-cleanup "fx-risk-hedge-planner-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (comm-table (gnc-commodity-table-get-table book))
           (BRL (gnc-commodity-table-lookup comm-table "CURRENCY" "BRL"))
           (USD (gnc-commodity-table-lookup comm-table "CURRENCY" "USD"))
           (IVVB (gnc-commodity-new book "iShares SP500 B3" "B3" "IVVB11" "" 1))
           (IB01 (gnc-commodity-new book "iShares Treasury Bond 0-1yr" "LSE" "IB01" "" 1))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank BRL" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Bank USD" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Tesouro Selic" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "IVVB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "IB01" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Equity BRL" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Equity USD" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (bank-brl (cdr (assoc "Bank BRL" accounts)))
           (bank-usd (cdr (assoc "Bank USD" accounts)))
           (selic (cdr (assoc "Tesouro Selic" accounts)))
           (ivvb (cdr (assoc "IVVB11" accounts)))
           (ib01 (cdr (assoc "IB01" accounts)))
           (eq-brl (cdr (assoc "Equity BRL" accounts)))
           (eq-usd (cdr (assoc "Equity USD" accounts))))
      (for-each (cut xaccAccountSetCommodity <> BRL) (list bank-brl selic eq-brl))
      (for-each (cut xaccAccountSetCommodity <> USD) (list bank-usd eq-usd))
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list IVVB IB01))
      (xaccAccountSetCommodity ivvb IVVB)
      (xaccAccountSetCommodity ib01 IB01)

      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 12 2024) 5)
      (gnc-pricedb-create BRL USD (gnc-dmy2time64 31 03 2025) 5)
      (env-transfer env 01 12 2024 eq-brl bank-brl 10000)
      (env-transfer env 01 12 2024 bank-brl selic 6000)
      (env-create-transaction env (gnc-dmy2time64 01 12 2024) eq-usd bank-usd 1000)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-brl -2000 -2000) (vector ivvb 2000 20)) #:currency BRL #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 12 2024 (list (vector bank-usd -400 -400) (vector ib01 400 20)) #:currency USD #:pricedb? #f)
      (gnc-pricedb-create BRL IVVB (gnc-dmy2time64 31 03 2025) 100)
      (gnc-pricedb-create USD IB01 (gnc-dmy2time64 31 03 2025) 20)

      (let ((opts (gnc:make-report-options fx-risk-scenarios-uuid))
            (prev-mc-env (getenv "GNC_MACRO_CLASSES_DIR"))
            (tmp-mc (format #f "/tmp/gnc-fxr-mc-prefs-~a" (getpid))))
        (dynamic-wind
          (lambda () (setenv "GNC_MACRO_CLASSES_DIR" tmp-mc))
          (lambda ()
            (set-option! opts "General" "Start Date" (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            (set-option! opts "General" "End Date" (cons 'absolute (gnc-dmy2time64 31 03 2025)))
            (set-option! opts "General" "Report's currency" BRL)
            (set-option! opts "General" "Price Source" 'pricedb-before)
            (set-option! opts "Accounts" "Investment & Cash Accounts" (list selic ivvb ib01))
            (set-option! opts "FX & Risk" "Use 10Y Ticker/CDI Backfill for Stress & VaR" #f)
            (set-option! opts "FX & Risk" "Hedge Target: Active Shield Profile" 'strong)
            (let* ((sxml (gnc:options->sxml fx-risk-scenarios-uuid opts
                                            "test-fx-risk-scenarios" "hedge-e2e"
                                            #:strip-tag "script"))
                   (html (gnc:options->render fx-risk-scenarios-uuid opts
                                              "test-fx-risk-scenarios" "hedge-e2e"))
                   (data (extract-fxr-data-json html))
                   (hp (assoc-ref data "brazilHedgePlan"))
                   (profs (vector->list (assoc-ref hp "profiles")))
                   (loaded (gnc:load-book-brazil-hedge-prefs (gnc-get-current-root-account))))
              (test-assert "Hedge Planner E2E XHTML parses cleanly" sxml)
              (test-assert "Rendered HTML includes Hedge Scorecard, 5 profiles with grades, JS grader, and book pref persistence"
                (and hp
                     (= 5 (length profs))
                     (every (lambda (pr)
                              (and (number? (assoc-ref pr "resilienceScore"))
                                   (string? (assoc-ref pr "resilienceGrade"))))
                            profs)
                     (string-contains html "-hedge-scorecard")
                     (string-contains html "-hedge-controls")
                     (string-contains html "-hedge-profiles-table")
                     (string-contains html "-hedge-delta-table")
                     (string-contains html "function computeResilienceScore(")
                     (string-contains html "function computeBrazilHedgePlan(")
                     loaded
                     (equal? "strong" (assoc-ref loaded 'selectedProfile))))))
          (lambda ()
            (if prev-mc-env
                (setenv "GNC_MACRO_CLASSES_DIR" prev-mc-env)
                (unsetenv "GNC_MACRO_CLASSES_DIR"))
            (system* "rm" "-rf" tmp-mc)))))
      (teardown)))
