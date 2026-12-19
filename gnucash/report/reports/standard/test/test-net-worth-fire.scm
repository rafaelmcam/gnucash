;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-net-worth-fire.scm: Tests for Net Worth Bridge & FIRE
;; Projection report and shared real-deflation / Monte Carlo APIs.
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
(use-modules (gnucash reports standard net-worth-fire))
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
  (test-begin "test-net-worth-fire")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (real-deflation-and-bridge-unit-test)
  (fire-metrics-and-monte-carlo-unit-test)
  (net-worth-bridge-e2e-test)
  (ipca-real-e2e-test)
  (macro-calibration-and-edge-cases-test)
  (test-end "test-net-worth-fire"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (extract-nwf-data-json html-str)
  (let* ((marker "var netWorthFireData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_NET_WORTH_FIRE_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (near? a b tol)
  (< (abs (- a b)) tol))

(define (sxml->text node)
  (cond
   ((string? node) node)
   ((and (pair? node) (eq? (car node) '@)) "")
   ((pair? node) (string-concatenate (map sxml->text (cdr node))))
   (else "")))

(define (real-deflation-and-bridge-unit-test)
  (test-group "real-deflation-and-bridge-unit"
    (let* ((vals '(100.0 105.0 110.25))
           (ipca '(0.0 0.05 0.1025))
           (real-vals (gnc:deflate-monetary-series vals ipca)))
      (test-equal "deflate-monetary-series produces 3 values" 3 (length real-vals))
      (test-assert "t=0 scaled to 110.25 end purchasing power"
        (near? (list-ref real-vals 0) 110.25 1e-6))
      (test-assert "t=1 scaled by 1.1025/1.05 = 110.25"
        (near? (list-ref real-vals 1) 110.25 1e-6))
      (test-assert "t=2 unchanged at end date"
        (near? (list-ref real-vals 2) 110.25 1e-6))
      (test-equal "deflate-monetary-series returns input unchanged when ipca=#f"
        vals (gnc:deflate-monetary-series vals #f)))

    ;; Flat nominal NW under positive IPCA => negative real market gain + exact real identity
    (let* ((periods
            (list `((startDate . "2025-01-01")
                    (endDate . "2025-02-01")
                    (startNw . 1000.0)
                    (endNw . 1000.0)
                    (activeIncome . 0.0)
                    (livingExpenses . 0.0)
                    (otherExternal . 0.0)
                    (netSavings . 0.0)
                    (invIncome . 0.0)
                    (invFees . 0.0)
                    (marketGain . 0.0))
                  `((startDate . "2025-02-01")
                    (endDate . "2025-03-01")
                    (startNw . 1000.0)
                    (endNw . 1050.0)
                    (activeIncome . 200.0)
                    (livingExpenses . 150.0)
                    (otherExternal . 0.0)
                    (netSavings . 50.0)
                    (invIncome . 10.0)
                    (invFees . 5.0)
                    (marketGain . -5.0))))
           (ipca '(0.0 0.02 0.0404))
           (real-pers (gnc:compute-real-bridge-periods periods ipca))
           (p1 (list-ref real-pers 0))
           (p2 (list-ref real-pers 1)))
      (test-equal "compute-real-bridge-periods returns 2 periods" 2 (length real-pers))
      (test-assert "Period 1 real startNw > nominal due to inflation scaling"
        (near? (assoc-ref p1 'startNw) 1040.4 1e-4))
      (test-assert "Flat nominal NW under positive IPCA yields negative real market gain"
        (< (assoc-ref p1 'marketGain) -15.0))
      (for-each
       (lambda (p)
         (let ((rhs (+ (assoc-ref p 'startNw)
                       (assoc-ref p 'netSavings)
                       (assoc-ref p 'invIncome)
                       (- (assoc-ref p 'invFees))
                       (assoc-ref p 'marketGain))))
           (test-assert "Real period satisfies exact bridge identity"
             (near? (assoc-ref p 'endNw) rhs 1e-6))))
       real-pers))))

(define (fire-metrics-and-monte-carlo-unit-test)
  (test-group "fire-metrics-and-monte-carlo-unit"
    (let ((fm (gnc:estimate-fire-metrics
               300000.0 4000.0 10000.0 6000.0 1500.0 4.0 6.0 20.0)))
      ;; Annual exp = 48000, at 4% SWR => target = 1,200,000
      (test-assert "FIRE target = 1,200,000"
        (near? (assoc-ref fm 'fireTarget) 1200000.0 1e-4))
      (test-assert "FI progress = 25%"
        (near? (assoc-ref fm 'fiProgressPct) 25.0 1e-6))
      (test-assert "SWR monthly income = 1,000"
        (near? (assoc-ref fm 'swrMonthlyIncome) 1000.0 1e-6))
      (test-assert "SWR coverage = 25%"
        (near? (assoc-ref fm 'swrCoveragePct) 25.0 1e-6))
      (test-assert "Passive income coverage = 37.5%"
        (near? (assoc-ref fm 'passiveCoveragePct) 37.5 1e-6))
      (test-assert "Savings rate = 60%"
        (near? (assoc-ref fm 'savingsRatePct) 60.0 1e-6))
      (test-assert "Coast FIRE = 1.2M / 1.06^20"
        (near? (assoc-ref fm 'coastFireTarget)
               (/ 1200000.0 (expt 1.06 20.0)) 1e-2))
      (test-assert "Deterministic years to FI is positive finite (~8-12 yrs)"
        (let ((y (assoc-ref fm 'detYearsToFi)))
          (and (number? y) (> y 7.0) (< y 13.0)))))

    ;; Edge cases: zero expenses & already FI
    (let ((fm-zero (gnc:estimate-fire-metrics 100000.0 0.0 0.0 1000.0 0.0 4.0 5.0 20.0))
          (fm-done (gnc:estimate-fire-metrics 2000000.0 4000.0 8000.0 4000.0 0.0 4.0 5.0 20.0)))
      (test-equal "Zero expenses yields fireTarget 0.0 and #f detYearsToFi"
        0.0 (assoc-ref fm-zero 'fireTarget))
      (test-equal "Zero expenses yields #f detYearsToFi"
        #f (assoc-ref fm-zero 'detYearsToFi))
      (test-equal "Already FI yields 0.0 detYearsToFi"
        0.0 (assoc-ref fm-done 'detYearsToFi)))

    ;; Monte Carlo deterministic reproducibility & percentile ordering
    (let* ((mc1 (gnc:run-fire-monte-carlo 100000.0 2000.0 1200000.0 6.0 14.0 20 4.0 30 200 42))
           (mc2 (gnc:run-fire-monte-carlo 100000.0 2000.0 1200000.0 6.0 14.0 20 4.0 30 200 42))
           (p10 (vector->list (assoc-ref mc1 'p10)))
           (p25 (vector->list (assoc-ref mc1 'p25)))
           (p50 (vector->list (assoc-ref mc1 'p50)))
           (p75 (vector->list (assoc-ref mc1 'p75)))
           (p90 (vector->list (assoc-ref mc1 'p90))))
      (test-equal "Seeded Monte Carlo is deterministic"
        (assoc-ref mc1 'p50) (assoc-ref mc2 'p50))
      (test-assert "Percentile ordering P10 <= P25 <= P50 <= P75 <= P90 at all horizons"
        (every (lambda (a b c d e) (and (<= a b) (<= b c) (<= c d) (<= d e)))
               p10 p25 p50 p75 p90)))

    ;; Zero-volatility Monte Carlo matches exact deterministic compounding
    (let* ((mc0 (gnc:run-fire-monte-carlo 100000.0 0.0 300000.0 6.0 0.0 10 4.0 30 50 42))
           (end-p50 (vector-ref (assoc-ref mc0 'p50) 10))
           (expected (* 100000.0 (expt 1.06 10))))
      (test-assert "Zero-vol MC matches exact 10Y compounding (100k * 1.06^10)"
        (near? end-p50 expected 1.0))
      (test-assert "Zero-vol P10 equals P90"
        (near? (vector-ref (assoc-ref mc0 'p10) 10)
               (vector-ref (assoc-ref mc0 'p90) 10)
               1e-6)))

    ;; Higher SWR reduces retirement survival probability
    (let ((mc-low (gnc:run-fire-monte-carlo 100000.0 2000.0 1000000.0 5.0 15.0 20 3.0 30 250 42))
          (mc-high (gnc:run-fire-monte-carlo 100000.0 2000.0 1000000.0 5.0 15.0 20 8.5 30 250 42)))
      (test-assert "3% SWR has higher 30Y survival rate than 8.5% SWR"
        (> (assoc-ref mc-low 'swrSuccessPct)
           (assoc-ref mc-high 'swrSuccessPct))))))

(define (net-worth-bridge-e2e-test)
  (test-group-with-cleanup "net-worth-bridge-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (STK (gnc-commodity-new book "TestStock" "B3" "TSTK" "" 1))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Stock" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Card" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Salary" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Dividends" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "CapGains" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Food" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Interest" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "IRPF" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "BrokerFee" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (bank (cdr (assoc "Bank" accounts)))
           (stock (cdr (assoc "Stock" accounts)))
           (card (cdr (assoc "Card" accounts)))
           (salary (cdr (assoc "Salary" accounts)))
           (divs (cdr (assoc "Dividends" accounts)))
           (capgains (cdr (assoc "CapGains" accounts)))
           (food (cdr (assoc "Food" accounts)))
           (interest (cdr (assoc "Interest" accounts)))
           (irpf (cdr (assoc "IRPF" accounts)))
           (bfee (cdr (assoc "BrokerFee" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (gnc-commodity-table-insert comm-table STK)
      (xaccAccountSetCommodity stock STK)

      ;; Start balances on 2025-01-01: Bank +1000, Card -200 => Start NW = 800
      (env-transfer env 01 01 2025 equity bank 1000)
      (env-transfer env 01 01 2025 card equity 200)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 01 01 2025) 100)

      ;; Month 1 (Jan 2025, 01/01..31/01):
      ;; Salary +500, Food expense -200 (on Card), Card payoff transfer 100 (internal NW)
      ;; => ActiveIncome=500, LivingExpenses=200, NetSavings=300, End NW=1100
      (env-transfer env 10 01 2025 salary bank 500)
      (env-transfer env 15 01 2025 card food 200)
      (env-transfer env 20 01 2025 bank card 100)

      ;; Month 2 (Feb 2025, 01/02..28/02):
      ;; Dividend 100 gross with IRPF 15 withheld -> +85 to Bank
      ;; Buy 5 shares STK @ 100 (= 500) + BrokerFee 10 -> -510 from Bank
      ;; Card interest expense 20 (Bank -120 -> Card +100, Interest +20)
      ;; STK rises from 100 to 120 on 2025-02-28 => Market Gain = +100
      (env-create-multisplit-transaction
       env 05 02 2025
       (list (vector divs -100 -100)
             (vector irpf   15   15)
             (vector bank   85   85))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 10 02 2025
       (list (vector bank  -510 -510)
             (vector stock  500    5)
             (vector bfee    10   10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 02 2025
       (list (vector bank     -120 -120)
             (vector card      100  100)
             (vector interest   20   20))
       #:pricedb? #f)
      (gnc-pricedb-create USD STK (gnc-dmy2time64 28 02 2025) 120)

      ;; Month 3 (Mar 2025, 01/03..31/03):
      ;; Sell 5 shares STK for 600 (+600 Bank, -600 Stock), plus pure zero-share lot scrub CapGains +100
      ;; Must NOT double-count +100 CapGains into InvIncome or NetSavings!
      (env-create-multisplit-transaction
       env 10 03 2025
       (list (vector bank  600 600)
             (vector stock -600 -5))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 10 03 2025
       (list (vector capgains -100 -100)
             (vector stock     100 0))
       #:currency USD
       #:pricedb? #f)

      (let ((options (gnc:make-report-options net-worth-fire-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! options "General" "Step Size" 'MonthDelta)
        (set-option! options "General" "Price Source" 'pricedb-before)
        (set-option! options "Accounts" "Net Worth Accounts" (list bank stock card))
        (set-option! options "Accounts" "Investment Income Accounts" (list divs capgains))
        (set-option! options "Accounts" "Investment Tax & Fee Accounts" (list irpf bfee))
        (set-option! options "FIRE & Projection" "Adjust values for IPCA (Real)" #f)
        (set-option! options "FIRE & Projection" "Projection Return Model" 'custom)
        (set-option! options "FIRE & Projection" "Expected Real Return (% p.a.)" 6.0)
        (set-option! options "FIRE & Projection" "Expected Annual Volatility (% p.a.)" 10.0)

        (let* ((html (gnc:options->render net-worth-fire-uuid options
                                          "test-net-worth-fire" "e2e"))
               (sxml (gnc:options->sxml net-worth-fire-uuid options
                                        "test-net-worth-fire" "e2e"
                                        #:strip-tag "script"))
               (data (extract-nwf-data-json html))
               (periods (vector->list (assoc-ref data "nominalPeriods")))
               (p1 (list-ref periods 0))
               (p2 (list-ref periods 1))
               (p3 (list-ref periods 2)))
          (test-assert "Report XHTML parses cleanly" sxml)
          (test-assert "Embedded netWorthFireData JSON is present" data)
          (test-equal "Three monthly periods generated" 3 (length periods))

          ;; Period 1: Start 800 -> End 1100, Salary 500, Food 200, NetSavings 300, MarketGain 0
          (test-assert "P1 startNw=800, endNw=1100"
            (and (near? (assoc-ref p1 "startNw") 800.0 1e-6)
                 (near? (assoc-ref p1 "endNw") 1100.0 1e-6)))
          (test-assert "P1 activeIncome=500, livingExpenses=200, netSavings=300, marketGain=0"
            (and (near? (assoc-ref p1 "activeIncome") 500.0 1e-6)
                 (near? (assoc-ref p1 "livingExpenses") 200.0 1e-6)
                 (near? (assoc-ref p1 "netSavings") 300.0 1e-6)
                 (near? (assoc-ref p1 "marketGain") 0.0 1e-6)))

          ;; Period 2: Start 1100 -> End 1255 (Bank: 1000+500-100+85-510-120=855, Stock: 600, Card: -200-200+100+100=-200 => 1255)
          ;; InvIncome = 100, InvFees = 25 (15 IRPF + 10 BrokerFee), LivingExpenses = 20 (interest), NetSavings = -20, MarketGain = +100
          (test-assert "P2 startNw=1100, endNw=1255"
            (and (near? (assoc-ref p2 "startNw") 1100.0 1e-6)
                 (near? (assoc-ref p2 "endNw") 1255.0 1e-6)))
          (test-assert "P2 invIncome=100, invFees=25, livingExpenses=20, netSavings=-20, marketGain=+100"
            (and (near? (assoc-ref p2 "invIncome") 100.0 1e-6)
                 (near? (assoc-ref p2 "invFees") 25.0 1e-6)
                 (near? (assoc-ref p2 "livingExpenses") 20.0 1e-6)
                 (near? (assoc-ref p2 "netSavings") -20.0 1e-6)
                 (near? (assoc-ref p2 "marketGain") 100.0 1e-6)))

          ;; Period 3: zero-share CapGains scrub is ignored, Stock sold at 600 => Bank 1455, Stock 0, Card -200 => End 1255
          (test-assert "P3 ignores zero-share lot scrub gain (invIncome=0, netSavings=0, endNw=1255)"
            (and (near? (assoc-ref p3 "invIncome") 0.0 1e-6)
                 (near? (assoc-ref p3 "netSavings") 0.0 1e-6)
                 (near? (assoc-ref p3 "marketGain") 0.0 1e-6)
                 (near? (assoc-ref p3 "endNw") 1255.0 1e-6)))

          ;; Exact accounting identity across all periods
          (for-each
           (lambda (p)
             (let ((rhs (+ (assoc-ref p "startNw")
                           (assoc-ref p "netSavings")
                           (assoc-ref p "invIncome")
                           (- (assoc-ref p "invFees"))
                           (assoc-ref p "marketGain"))))
               (test-assert "E2E period satisfies accounting identity"
                 (near? (assoc-ref p "endNw") rhs 1e-6))))
           periods))

        ;; Verify CSV export
        (let* ((template (gnc:find-report-template net-worth-fire-uuid))
               (rid (gnc:make-report net-worth-fire-uuid options))
               (robj (gnc-report-find rid))
               (doc ((gnc:report-template-export-thunk template) robj 'csv))
               (csv (gnc:html-document-export-string doc)))
          (test-assert "CSV export includes bridge, FIRE summary, and Monte Carlo percentiles"
            (and (string? csv)
                 (string-contains csv "Period Start")
                 (string-contains csv "Market Gain")
                 (string-contains csv "FIRE Summary")
                 (string-contains csv "Coast FIRE Target")
                 (string-contains csv "P50"))))))
      (teardown)))

(define (ipca-real-e2e-test)
  (test-group-with-cleanup "ipca-real-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (bank (cdr (assoc "Bank" accounts)))
           (equity (cdr (assoc "Equity" accounts)))
           (prev-cache-dir (getenv "GNC_BENCHMARK_CACHE_DIR"))
           (tmpdir (format #f "/tmp/gnc-nwf-ipca-~a" (getpid))))
      (env-transfer env 01 01 2025 equity bank 1000)
      (false-if-exception (mkdir tmpdir))
      (setenv "GNC_BENCHMARK_CACHE_DIR" tmpdir)
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (call-with-output-file (string-append tmpdir "/IPCA.csv")
            (lambda (p)
              (display "# fetched: 2024-12-01..2025-04-01\ndate,value\n" p)
              (display "2025-01-01,1.00\n2025-02-01,1.00\n2025-03-01,1.00\n" p)))
          (let ((options (gnc:make-report-options net-worth-fire-uuid)))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 01 03 2025)))
            (set-option! options "General" "Step Size" 'MonthDelta)
            (set-option! options "Accounts" "Net Worth Accounts" (list bank))
            (set-option! options "FIRE & Projection" "Adjust values for IPCA (Real)" #t)
            (let* ((html (gnc:options->render net-worth-fire-uuid options
                                              "test-net-worth-fire" "ipca-e2e"))
                   (data (extract-nwf-data-json html))
                   (real-pers (vector->list (assoc-ref data "realPeriods")))
                   (sum-real-mkt (fold + 0.0 (map (cut assoc-ref <> "marketGain") real-pers)))
                   (start-real (assoc-ref (car real-pers) "startNw"))
                   (end-real (assoc-ref (last real-pers) "endNw")))
              (test-assert "hasIpca is true and defaultRealMode is true"
                (and (assoc-ref data "hasIpca")
                     (assoc-ref data "defaultRealMode")))
              (test-assert "Start NW in end purchasing power > 1000"
                (> start-real 1015.0))
              (test-assert "Flat cash under 2 months of 1% IPCA loses purchasing power (real market gain < -15)"
                (< sum-real-mkt -15.0))
              (test-assert "End NW minus Real Start NW equals Real Market Gain"
                (near? (- end-real start-real) sum-real-mkt 1e-6)))))
        (lambda ()
          (false-if-exception (delete-file (string-append tmpdir "/IPCA.csv")))
          (false-if-exception (rmdir tmpdir))
          (if prev-cache-dir
              (setenv "GNC_BENCHMARK_CACHE_DIR" prev-cache-dir)
              (unsetenv "GNC_BENCHMARK_CACHE_DIR")))))
    (teardown)))

(define (macro-calibration-and-edge-cases-test)
  ;; 1. Empty book / no accounts selected renders cleanly without crash
  (test-group-with-cleanup "empty-book-edge-case"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (_accs (env-create-account-structure-alist
                   env
                   (list "Root" (list (cons 'type ACCT-TYPE-ASSET)))))
           (options (gnc:make-report-options net-worth-fire-uuid)))
      (test-assert "Empty book renders cleanly"
        (gnc:options->sxml net-worth-fire-uuid options
                           "test-net-worth-fire" "empty-book"
                           #:strip-tag "script")))
    (teardown))

  ;; 2. Persisted Macro Classes calibration via Ledoit-Wolf + invalid dates
  (test-group-with-cleanup "macro-calibration-and-edge-cases"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (S1 (gnc-commodity-new book "StockA" "B3" "STKA" "" 1))
           (S2 (gnc-commodity-new book "BondB" "B3" "BNDB" "" 1))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "StockA" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "BondB" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (root (gnc-get-current-root-account))
           (bank (cdr (assoc "Bank" accounts)))
           (sa (cdr (assoc "StockA" accounts)))
           (sb (cdr (assoc "BondB" accounts)))
           (equity (cdr (assoc "Equity" accounts)))
           (prev-mc-dir (getenv "GNC_MACRO_CLASSES_DIR"))
           (tmpdir (format #f "/tmp/gnc-nwf-mc-~a" (getpid))))
      (gnc-commodity-table-insert comm-table S1)
      (gnc-commodity-table-insert comm-table S2)
      (xaccAccountSetCommodity sa S1)
      (xaccAccountSetCommodity sb S2)

      (env-transfer env 01 01 2024 equity bank 2000)
      (env-create-multisplit-transaction
       env 01 01 2024
       (list (vector bank -1000 -1000) (vector sa 1000 10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 01 01 2024
       (list (vector bank -1000 -1000) (vector sb 1000 10))
       #:pricedb? #f)
      ;; Seed 13 monthly prices so Ledoit-Wolf Macro calibration succeeds cleanly
      (for-each
       (lambda (m)
         (let* ((yr (+ 2024 (quotient m 12)))
                (mo (1+ (modulo m 12)))
                (d (gnc-dmy2time64 01 mo yr))
                (p1 (/ (inexact->exact (round (* 10000 (* 100.0 (expt 1.015 m) (+ 1.0 (* 0.03 (sin m))))))) 10000))
                (p2 (/ (inexact->exact (round (* 10000 (* 100.0 (expt 1.008 m))))) 10000)))
           (gnc-pricedb-create USD S1 d p1)
           (gnc-pricedb-create USD S2 d p2)))
       (iota 13 0))

      (false-if-exception (mkdir tmpdir))
      (setenv "GNC_MACRO_CLASSES_DIR" tmpdir)
      (dynamic-wind
        (lambda () #t)
        (lambda ()
          (let ((mc-str "Equities=50.00;Fixed=50.00")
                (al-str (format #f "~a=50.00|Equities;~a=50.00|Fixed"
                                (gncAccountGetGUID sa) (gncAccountGetGUID sb))))
            (gnc:save-book-macro-classes! root mc-str al-str))
          (let ((options (gnc:make-report-options net-worth-fire-uuid)))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2024)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            (set-option! options "General" "Step Size" 'MonthDelta)
            (set-option! options "General" "Price Source" 'pricedb-before)
            (set-option! options "Accounts" "Net Worth Accounts" (list bank sa sb))
            (set-option! options "FIRE & Projection" "Projection Return Model" 'portfolio-macro)
            (let* ((html (gnc:options->render net-worth-fire-uuid options
                                              "test-net-worth-fire" "macro-cal"))
                   (data (extract-nwf-data-json html))
                   (cal-src (assoc-ref data "calibrationSource"))
                   (cal (assoc-ref data "calibration")))
              (test-assert "Portfolio calibration detects persisted Macro Classes"
                (and (string? cal-src)
                     (string-contains cal-src "Macro Classes")
                     (assoc-ref cal "annVolPct")
                     (> (assoc-ref cal "annVolPct") 0.0)))
              (test-assert "Phase 15: FIRE report renders compact axis formatter, WF labels, Avg SR line, log toggle, FI P50 marker, and progress bar"
                (and (string-contains html "fmtCompactCur")
                     (string-contains html "wfLabelPlugin")
                     (string-contains html "Avg Savings Rate")
                     (string-contains html "mc-linear")
                     (string-contains html "mc-log")
                     (string-contains html "fiMarkerPlugin")
                     (string-contains html "FI P50:")
                     (string-contains html "nwf-prog-track")))))

          ;; 3. Invalid date interval warns gracefully without crash
          (let ((options (gnc:make-report-options net-worth-fire-uuid)))
            (set-option! options "General" "Start Date"
                         (cons 'absolute (gnc-dmy2time64 01 06 2025)))
            (set-option! options "General" "End Date"
                         (cons 'absolute (gnc-dmy2time64 01 01 2025)))
            (let ((sxml (gnc:options->sxml net-worth-fire-uuid options
                                          "test-net-worth-fire" "bad-dates"
                                          #:strip-tag "script")))
              (test-assert "Invalid dates renders warning"
                (string-contains (sxml->text sxml) "Start date must be earlier")))))
        (lambda ()
          (let ((fpath (string-append tmpdir "/" (gncAccountGetGUID root) ".json")))
            (false-if-exception (delete-file fpath)))
          (false-if-exception (rmdir tmpdir))
          (if prev-mc-dir
              (setenv "GNC_MACRO_CLASSES_DIR" prev-mc-dir)
              (unsetenv "GNC_MACRO_CLASSES_DIR")))))
    (teardown)))
