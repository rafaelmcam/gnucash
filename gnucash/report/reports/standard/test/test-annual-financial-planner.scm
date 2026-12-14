;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-annual-financial-planner.scm : Unit & 5-Portfolio E2E tests
;; for Annual Financial Planner (12M, Rebalance & PGBL).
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
(use-modules (gnucash reports standard annual-financial-planner))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-26))
(use-modules (srfi srfi-64))
(use-modules (ice-9 format))
(use-modules (tests test-engine-extras))
(use-modules (tests srfi64-extras))
(use-modules (tests test-report-extras))

(setlocale LC_ALL "C")

(define (run-test)
  (test-runner-factory gnc:test-runner)
  (test-begin "test-annual-financial-planner")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (irpf-pgbl-unit-test)
  (multi-portfolio-simulation-tests)
  (hierarchical-macro-targets-test)
  (december-cross-year-e2e-test)
  (pgbl-override-and-excess-cap-e2e-test)
  (test-end "test-annual-financial-planner"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (near? a b tol)
  (< (abs (- a b)) tol))

(define (extract-afp-data-json html-str)
  (let* ((marker "var annualFinancialPlanData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_ANNUAL_FINANCIAL_PLAN_DATA" json-start)))
           (and json-end
                (let* ((raw-json (substring html-str json-start json-end))
                       (trimmed-json (string-trim-right
                                      raw-json
                                      (lambda (c)
                                        (or (char-whitespace? c) (char=? c #\;))))))
                  (json-string->scm trimmed-json)))))))

(define (irpf-pgbl-unit-test)
  (test-group "irpf-pgbl-unit"
    (test-assert "Annual base <= 27110.40 pays 0 IRPF"
      (near? (gnc:br-irpf-annual-progressive-tax 27110.40) 0.0 1e-6))
    (test-assert "Annual base 100000 pays 0.275*100000 - 10752 = 16748.00"
      (near? (gnc:br-irpf-annual-progressive-tax 100000.0) 16748.0 1e-4))

    (let ((s-comp (gnc:compute-br-irpf-annual-summary
                   180000.0 15000.0 6600.0 15000.0 10000.0 2 6000.0 15000.0 18000.0)))
      (test-assert "PGBL 12% cap is 21600 (excludes 13th/PLR) and remaining space is 15000"
        (and (near? (assoc-ref s-comp 'pgblLimit) 21600.0 1e-4)
             (near? (assoc-ref s-comp 'pgblRemainingSpace) 15000.0 1e-4)
             (near? (assoc-ref s-comp 'pgblExcess) 0.0 1e-4)))
      (test-assert "Education deduction is capped at 3561.50 * (1 + 2 dependents) = 10684.50"
        (and (near? (assoc-ref s-comp 'eduCap) 10684.50 1e-4)
             (near? (assoc-ref s-comp 'eduDeductible) 10684.50 1e-4)))
      (test-assert "Complete model beats Simplified and PGBL yields 27.5% deferral (5940.00)"
        (and (equal? (assoc-ref s-comp 'recommendedModel) "complete")
             (> (assoc-ref s-comp 'taxSavingsComplete) 0.0)
             (near? (assoc-ref s-comp 'pgblTaxSaving) (* 0.275 21600.0) 1e-2))))

    (let ((s-simp (gnc:compute-br-irpf-annual-summary
                   100000.0 0.0 0.0 0.0 5000.0 0 0.0 0.0 8000.0)))
      (test-assert "Simplified model wins when deductible expenses < 16754.34"
        (and (equal? (assoc-ref s-simp 'recommendedModel) "simplified")
             (near? (assoc-ref s-simp 'simplifiedDeduction) 16754.34 1e-4)
             (< (assoc-ref s-simp 'taxSimplified) (assoc-ref s-simp 'taxComplete)))))

    ;; PGBL >12% excess: IR deferral plateaus strictly at 12% ceiling
    (let ((s-at-cap (gnc:compute-br-irpf-annual-summary
                     180000.0 0.0 0.0 21600.0 10000.0 0 0.0 0.0 0.0))
          (s-over-cap (gnc:compute-br-irpf-annual-summary
                       180000.0 0.0 0.0 40000.0 10000.0 0 0.0 0.0 0.0)))
      (test-assert "PGBL above 12% keeps pgblDeductibleUsed and pgblTaxSaving strictly capped at 12%"
        (and (near? (assoc-ref s-over-cap 'pgblLimit) 21600.0 1e-4)
             (near? (assoc-ref s-over-cap 'pgblDeductibleUsed) 21600.0 1e-4)
             (near? (assoc-ref s-over-cap 'pgblExcess) 18400.0 1e-4)
             (near? (assoc-ref s-over-cap 'pgblRemainingAfterPlan) 0.0 1e-4)
             (near? (assoc-ref s-over-cap 'pgblTaxSaving) (assoc-ref s-at-cap 'pgblTaxSaving) 1e-6))))

    ;; Look-ahead PGBL auto-scheduling reserves manual overrides in later months
    (let* ((m-look (map (lambda (t)
                          `((ym . ,(format #f "2027-~2,'0d" (+ t 1))) (year . 2027) (month . ,(+ t 1))
                            (income . 15000.0) (taxableIncome . 15000.0) (exclusiveIncome . 0.0)
                            (inssRpps . 1500.0) (irrf . 2000.0) (expenses . 5000.0)
                            (ccInstallments . 0.0) (extraCash . 0.0)
                            (pgblOverride . ,(if (= t 4) 8000.0 #f))))
                        (iota 6)))
           (sl-look (list '((name . "RF") (parent . "") (currentValue . 10000.0) (targetWeight . 0.80) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-rf") (unrealizedGainRatio . 0.1) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
                          '((name . "PGBL") (parent . "") (currentValue . 5000.0) (targetWeight . 0.20) (expectedAnnualReturn . 0.0) (isPgbl . #t) (taxBucket . "br-pgbl") (unrealizedGainRatio . 0.1) (taxRate . 0.0) (exemptMonthlyLimit . 0.0))))
           (sim-look (gnc:simulate-annual-financial-plan
                      m-look sl-look
                      '((strategy . waterfill-relative) (bandAbsPp . 2.0) (minOrder . 100.0)
                        (allowSells . #f) (pgblAutoSchedule . #t)
                        (pgblRoomByYear . ((2027 . 10000.0))))))
           (mr-look (vector->list (assoc-ref sim-look 'months))))
      (test-assert "Look-ahead PGBL reserves manual Month-5 override (8k) so earlier auto months take 400/mo totaling exact 10k"
        (and (near? (assoc-ref (list-ref mr-look 0) 'pgblPlanned) 400.0 1e-4)
             (near? (assoc-ref (list-ref mr-look 4) 'pgblPlanned) 8000.0 1e-4)
             (near? (assoc-ref (list-ref mr-look 5) 'pgblPlanned) 400.0 1e-4)
             (near? (assoc-ref sim-look 'totalPgblPlanned) 10000.0 1e-4)
             (near? (assoc-ref (list-ref mr-look 0) 'investableCash) 6500.0 1e-4))))))

(define (make-months-list start-y start-m n-months inc tax-inc exp extra pgbl-ovr)
  (map (lambda (t)
         (let* ((tot (+ (* start-y 12) (- start-m 1) t))
                (y (quotient tot 12))
                (m (+ 1 (modulo tot 12)))
                (ym (format #f "~4,'0d-~2,'0d" y m)))
           `((ym . ,ym) (year . ,y) (month . ,m)
             (income . ,inc) (taxableIncome . ,tax-inc) (exclusiveIncome . 0.0)
             (expenses . ,exp) (ccInstallments . 0.0) (extraCash . ,extra)
             (pgblOverride . ,pgbl-ovr))))
       (iota n-months)))

(define (multi-portfolio-simulation-tests)
  (test-group "multi-portfolio-simulation"
    ;; Portfolio 1: Young accumulator (high savings vs portfolio) -> smooth buy-only convergence
    (let* ((months1 (make-months-list 2026 10 6 18000.0 18000.0 8000.0 0.0 #f))
           (sleeves1
            (list
             '((name . "BR Stocks") (parent . "") (currentValue . 30000.0) (targetWeight . 0.46) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-stock") (unrealizedGainRatio . 0.20) (taxRate . 0.15) (exemptMonthlyLimit . 20000.0))
             '((name . "Fixed Income") (parent . "") (currentValue . 10000.0) (targetWeight . 0.35) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-rf") (unrealizedGainRatio . 0.10) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
             '((name . "PGBL Fund") (parent . "") (currentValue . 5000.0) (targetWeight . 0.19) (expectedAnnualReturn . 0.0) (isPgbl . #t) (taxBucket . "br-pgbl") (unrealizedGainRatio . 0.10) (taxRate . 0.0) (exemptMonthlyLimit . 0.0))))
           (sim1 (gnc:simulate-annual-financial-plan
                  months1 sleeves1
                  '((strategy . waterfill-relative) (bandAbsPp . 2.0) (minOrder . 100.0)
                    (allowSells . #t) (pgblAutoSchedule . #t)
                    (pgblRoomByYear . ((2026 . 6000.0) (2027 . 9000.0))))))
           (mrows1 (vector->list (assoc-ref sim1 'months)))
           (st1-pgbl (find (lambda (s) (equal? (assoc-ref s 'name) "PGBL Fund"))
                           (vector->list (assoc-ref sim1 'sleeveTotals)))))
      (test-assert "Portfolio 1: Multi-year PGBL auto-schedules 2000/mo in 2026 and 3000/mo in 2027 (no non-deductible overflow)"
        (and (near? (assoc-ref (list-ref mrows1 0) 'pgblPlanned) 2000.0 1e-4)
             (near? (assoc-ref (list-ref mrows1 2) 'pgblPlanned) 2000.0 1e-4)
             (near? (assoc-ref (list-ref mrows1 3) 'pgblPlanned) 3000.0 1e-4)
             (near? (assoc-ref (list-ref mrows1 5) 'pgblPlanned) 3000.0 1e-4)
             (near? (assoc-ref sim1 'totalPgblPlanned) 15000.0 1e-4)
             st1-pgbl
             (near? (assoc-ref st1-pgbl 'totalBought) 15000.0 1e-4)))
      (test-assert "Portfolio 1: Accumulator converges by buying alone with no sells needed"
        (and (> (assoc-ref sim1 'initialMaxDriftPp) 10.0)
             (<= (assoc-ref sim1 'endMaxDriftPp) 2.0)
             (string? (assoc-ref sim1 'firstConvergedMonth))
             (not (assoc-ref sim1 'needsSells)))))

    ;; Portfolio 2: Heavily overweight BR Stocks (300k, 75% vs 40% = +140k excess!) with small contributions
    ;; Verifies Pass 2 sells 20k/mo month-by-month (NOT flat 11 months then jump!), drift monotonically drops!
    (let* ((months2 (make-months-list 2026 7 12 10000.0 10000.0 8000.0 0.0 #f))
           (sleeves2
            (list
             '((name . "BR Stocks") (parent . "") (currentValue . 300000.0) (targetWeight . 0.40) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-stock") (unrealizedGainRatio . 0.25) (taxRate . 0.15) (exemptMonthlyLimit . 20000.0))
             '((name . "Fixed Income") (parent . "") (currentValue . 60000.0) (targetWeight . 0.35) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-rf") (unrealizedGainRatio . 0.10) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
             '((name . "Offshore ETF") (parent . "") (currentValue . 40000.0) (targetWeight . 0.25) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "foreign") (unrealizedGainRatio . 0.20) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))))
           (sim2 (gnc:simulate-annual-financial-plan
                  months2 sleeves2
                  '((strategy . waterfill-relative) (bandAbsPp . 2.0) (minOrder . 100.0)
                    (sellTriggerPp . 5.0) (maxAnnualTurnoverPct . 40.0) (onlyIr15 . #t)
                    (allowSells . #t) (pgblAutoSchedule . #f))))
           (mrows2 (vector->list (assoc-ref sim2 'months)))
           (sells2 (vector->list (assoc-ref sim2 'sellPlan)))
           (drifts (map (cut assoc-ref <> 'maxAbsDriftPp) mrows2)))
      (test-assert "Portfolio 2: Monthly tax-free 20k BR Stock sells reduce drift smoothly across months (no flat-11-mo cliff)"
        (and (assoc-ref sim2 'needsSells)
             (>= (length sells2) 6)
             (equal? (assoc-ref (list-ref sells2 0) 'month) "2026-07")
             (near? (assoc-ref (list-ref sells2 0) 'amount) 20000.0 1e-4)
             (equal? (assoc-ref (list-ref sells2 1) 'month) "2026-08")
             (near? (assoc-ref (list-ref sells2 1) 'amount) 20000.0 1e-4)
             (near? (assoc-ref sim2 'totalEstSellTax) 0.0 1e-4)
             ;; Strict progress across first 6 months!
             (< (list-ref drifts 1) (list-ref drifts 0))
             (< (list-ref drifts 3) (list-ref drifts 1))
             (< (list-ref drifts 5) (list-ref drifts 3))
             (<= (assoc-ref sim2 'endMaxDriftPp) 2.5))))

    ;; Portfolio 3: Manual pgblOverride + Deficit (invCash = 0) + PGBL Target Class Index (not named PGBL)
    (let* ((months3
            (list
             '((ym . "2026-12") (year . 2026) (month . 12) (income . 5000.0) (taxableIncome . 5000.0) (exclusiveIncome . 0.0) (expenses . 5000.0) (ccInstallments . 0.0) (extraCash . 0.0) (pgblOverride . 3500.0))
             '((ym . "2027-01") (year . 2027) (month . 1)  (income . 10000.0) (taxableIncome . 10000.0) (exclusiveIncome . 0.0) (expenses . 5000.0) (ccInstallments . 0.0) (extraCash . 0.0) (pgblOverride . 2000.0))))
           (sleeves3
            (list
             '((name . "Equities") (parent . "") (currentValue . 10000.0) (targetWeight . 0.50) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-stock") (unrealizedGainRatio . 0.15) (taxRate . 0.15) (exemptMonthlyLimit . 20000.0))
             '((name . "Pension Reserve") (parent . "") (currentValue . 10000.0) (targetWeight . 0.50) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-rf") (unrealizedGainRatio . 0.10) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))))
           (sim3 (gnc:simulate-annual-financial-plan
                  months3 sleeves3
                  '((strategy . waterfill-relative) (bandAbsPp . 2.0) (minOrder . 100.0)
                    (allowSells . #f) (pgblAutoSchedule . #t) (pgblTargetIndex . 1))))
           (mrows3 (vector->list (assoc-ref sim3 'months))))
      (test-assert "Portfolio 3: Explicit pgblOverride is honored even on 0-savings month and updates selected target sleeve buys & reduces remCash"
        (and (near? (assoc-ref (list-ref mrows3 0) 'pgblPlanned) 3500.0 1e-4)
             (near? (vector-ref (assoc-ref (list-ref mrows3 0) 'buys) 1) 3500.0 1e-4)
             (near? (assoc-ref (list-ref mrows3 1) 'pgblPlanned) 2000.0 1e-4)
             ;; In month 1 (5000 invCash, 2000 PGBL -> Pension goes 13500+2000=15500, Equities at 10000 gets all 3000 remCash!)
             (near? (vector-ref (assoc-ref (list-ref mrows3 1) 'buys) 0) 3000.0 1e-4)
             (near? (vector-ref (assoc-ref (list-ref mrows3 1) 'buys) 1) 2000.0 1e-4))))))

(define (hierarchical-macro-targets-test)
  (test-group-with-cleanup "hierarchical-macro-targets"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (root (gnc-get-current-root-account))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Ext RV" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Ext RF" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Inflacao" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Legado" (list (cons 'type ACCT-TYPE-ASSET))))))
           (ext-rv (cdr (assoc "Ext RV" accounts)))
           (ext-rf (cdr (assoc "Ext RF" accounts)))
           (inf (cdr (assoc "Inflacao" accounts)))
           (leg (cdr (assoc "Legado" accounts)))
           (mc-str "Exterior=30;Exterior RV=20||10|Exterior;Exterior RF=|0|100|Exterior;Inflacao=70;Legado=0")
           (al-str (string-append (gncAccountGetGUID ext-rv) "=|Exterior RV;"
                                  (gncAccountGetGUID ext-rf) "=|Exterior RF;"
                                  (gncAccountGetGUID inf) "=|Inflacao;"
                                  (gncAccountGetGUID leg) "=|Legado"))
           (resolved (gnc:resolve-book-macro-targets
                      root mc-str al-str (list ACCT-TYPE-ASSET))))
      ;; Portfolio 4: Parent residual target -> Exterior RF gets 10%, Exterior RV 20%, Inflacao 70%, Legado 0% (25k overweight sold)
      (let* ((by-name (map (lambda (g) (cons (assoc-ref g 'name) (assoc-ref g 'targetWeight))) resolved))
             (sim4 (gnc:simulate-annual-financial-plan
                    (make-months-list 2026 7 6 10000.0 10000.0 7000.0 0.0 #f)
                    (list
                     `((name . "Exterior RV") (parent . "Exterior") (currentValue . 10000.0) (targetWeight . ,(assoc-ref by-name "Exterior RV")) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "foreign") (unrealizedGainRatio . 0.15) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
                     `((name . "Exterior RF") (parent . "Exterior") (currentValue . 10000.0) (targetWeight . ,(assoc-ref by-name "Exterior RF")) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "foreign") (unrealizedGainRatio . 0.15) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
                     `((name . "Inflacao") (parent . "") (currentValue . 55000.0) (targetWeight . ,(assoc-ref by-name "Inflacao")) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-rf") (unrealizedGainRatio . 0.10) (taxRate . 0.15) (exemptMonthlyLimit . 0.0))
                     `((name . "Legado") (parent . "") (currentValue . 25000.0) (targetWeight . ,(assoc-ref by-name "Legado")) (expectedAnnualReturn . 0.0) (isPgbl . #f) (taxBucket . "br-stock") (unrealizedGainRatio . 0.10) (taxRate . 0.15) (exemptMonthlyLimit . 20000.0)))
                    '((strategy . waterfill-relative) (bandAbsPp . 2.0) (minOrder . 100.0)
                      (sellTriggerPp . 5.0) (maxAnnualTurnoverPct . 60.0) (onlyIr15 . #t)
                      (allowSells . #t) (pgblAutoSchedule . #f))))
             (st-leg (find (lambda (s) (equal? (assoc-ref s 'name) "Legado"))
                           (vector->list (assoc-ref sim4 'sleeveTotals)))))
        (test-assert "Hierarchical macro resolver sets exact leaf weights (0.20, 0.10, 0.70, 0.00) with no double counting"
          (and (near? (assoc-ref by-name "Exterior RV") 0.20 1e-6)
               (near? (assoc-ref by-name "Exterior RF") 0.10 1e-6)
               (near? (assoc-ref by-name "Inflacao") 0.70 1e-6)
               (near? (assoc-ref by-name "Legado") 0.00 1e-6)))
        (test-assert "Zero-target sleeve receives 0 buys and is liquidated via tax-smart sell chunks"
          (and st-leg
               (near? (assoc-ref st-leg 'totalBought) 0.0 1e-4)
               (near? (assoc-ref st-leg 'totalSold) 25000.0 1e-4)
               (near? (assoc-ref sim4 'totalEstSellTax) 0.0 1e-4)))))
    (teardown)))

(define (december-cross-year-e2e-test)
  (test-group-with-cleanup "december-cross-year-2026-2027-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (root (gnc-get-current-root-account))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Fixed Income" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "BR Stocks" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "PGBL Fund" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Card A" (list (cons 'type ACCT-TYPE-CREDIT)))
                            (list "Salary" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "13th Salary" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Capital Gains" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Dividends" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Cashback" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Living" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "INSS" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "RPPS" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "IRRF" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Brokerage Fees" (list (cons 'type ACCT-TYPE-EXPENSE))))))
           (equity (cdr (assoc "Equity" accounts)))
           (rf-acct (cdr (assoc "Fixed Income" accounts)))
           (stk-acct (cdr (assoc "BR Stocks" accounts)))
           (pgbl-acct (cdr (assoc "PGBL Fund" accounts)))
           (card-a (cdr (assoc "Card A" accounts)))
           (salary (cdr (assoc "Salary" accounts)))
           (bonus13 (cdr (assoc "13th Salary" accounts)))
           (capgain (cdr (assoc "Capital Gains" accounts)))
           (divs (cdr (assoc "Dividends" accounts)))
           (cashback (cdr (assoc "Cashback" accounts)))
           (living (cdr (assoc "Living" accounts)))
           (inss (cdr (assoc "INSS" accounts)))
           (rpps (cdr (assoc "RPPS" accounts)))
           (irrf (cdr (assoc "IRRF" accounts)))
           (fees (cdr (assoc "Brokerage Fees" accounts))))

      ;; Initial portfolio balances before 2026-12-14
      (env-transfer env 10 1 2026 equity stk-acct 80000 #:description "Initial BR Stocks")
      (env-transfer env 10 1 2026 equity rf-acct 30000 #:description "Initial Fixed Income")
      (env-transfer env 15 3 2026 equity pgbl-acct 5000 #:description "PGBL YTD March")

      ;; Exact 2026 Jan..Nov salary = 11 * 12000 = 132000; Dec = 12000 (posted Dec 5) -> MUST NOT double-count Dec!
      ;; Plus noisy Capital Gains (80k), Dividends (2k/mo), Cashback (300/mo), and Brokerage Fees (500):
      ;; ALL of those MUST be excluded from baseMonthlyTaxable & Living expenses!
      ;; INSS (900/mo) + RPPS (1000/mo) = 1900/mo and IRRF (2000/mo) are separated from Living Expenses (6000/mo).
      (env-transfer env 20 12 2025 bonus13 equity 12000 #:description "13th Salary 2025")
      (for-each
       (lambda (m)
         (env-transfer env 5 m 2026 salary equity 12000 #:description "Monthly Salary")
         (env-transfer env 10 m 2026 divs equity 2000 #:description "Monthly Dividends")
         (env-transfer env 12 m 2026 cashback equity 300 #:description "Card Cashback")
         (env-transfer env 15 m 2026 equity living 6000 #:description "Living Expense")
         (env-transfer env 15 m 2026 equity inss 900 #:description "INSS")
         (env-transfer env 15 m 2026 equity rpps 1000 #:description "RPPS")
         (env-transfer env 15 m 2026 equity irrf 2000 #:description "IRRF"))
       '(1 2 3 4 5 6 7 8 9 10 11))
      ;; Huge one-off capital gain + brokerage fee in Oct 2026 + Dec 5 salary already posted
      (env-transfer env 20 10 2026 capgain equity 80000 #:description "Stock Redemption Gain")
      (env-transfer env 20 10 2026 equity fees 500 #:description "Correction Fee")
      (env-transfer env 5 12 2026 salary equity 12000 #:description "Dec 2026 Salary")

      ;; Credit Card installment in Dec 2026 & Jan 2027
      (env-transfer env 10 12 2026 card-a living 750 #:description "Appliance (01/02)")
      (env-transfer env 10 1 2027 card-a living 750 #:description "Appliance (02/02)")

      ;; Note: intentionally NO Asset Allocation Macro Classes configured for this book!
      ;; Run as of 2026-12-14 -> Single Calendar Year mode: 2026 (Current Year) & 2027 (Next Year)!
      (let ((options (gnc:make-report-options annual-financial-planner-uuid)))
        (set-option! options "General" "Start Month Date"
                     (cons 'absolute (gnc-dmy2time64 14 12 2026)))
        (set-option! options "General" "Planning Year" 'current-year)
        (let* ((html (gnc:options->render annual-financial-planner-uuid options
                                          "test-afp" "afp-dec"))
               (sxml (gnc:options->sxml annual-financial-planner-uuid options
                                        "test-afp" "afp-dec"
                                        #:strip-tag "script"))
               (data (extract-afp-data-json html))
               (years (and data (assoc-ref data "years")))
               (b26 (and years (assoc-ref years "2026")))
               (b27 (and years (assoc-ref years "2027")))
               (sim26 (and b26 (assoc-ref b26 "simulation")))
               (ir26 (and b26 (assoc-ref b26 "irpf")))
               (all26 (and b26 (vector->list (assoc-ref b26 "currentMonths"))))
               (m26 (and sim26 (vector->list (assoc-ref sim26 "months"))))
               (sim27 (and b27 (assoc-ref b27 "simulation")))
               (ir27 (and b27 (assoc-ref b27 "irpf")))
               (all27 (and b27 (vector->list (assoc-ref b27 "currentMonths"))))
               (m27 (and sim27 (vector->list (assoc-ref sim27 "months"))))
               (template (gnc:find-report-template annual-financial-planner-uuid))
               (rid (gnc:make-report annual-financial-planner-uuid options))
               (robj (gnc-report-find rid))
               (csv (gnc:html-document-export-string
                     ((gnc:report-template-export-thunk template) robj 'csv))))
          (test-assert "Portfolio 5 (Current Year 2026): 11 Actual + 1 Planned; Dec investable = 14100; 2026 YTD+Dec PGBL capped at 17280"
            (and sxml data b26 b27 sim26 ir26 sim27 ir27
                 (equal? (assoc-ref data "activeYearKey") "2026")
                 (= (length all26) 12)
                 (= (assoc-ref b26 "actualMonthCount") 11)
                 (= (assoc-ref b26 "plannedMonthCount") 1)
                 (= (length m26) 1)
                 (near? (assoc-ref (list-ref m26 0) "taxableIncome") 12000.0 1e-4)
                 (near? (assoc-ref (list-ref m26 0) "inssRpps") 1900.0 1e-4)
                 (near? (assoc-ref (list-ref m26 0) "irrf") 2000.0 1e-4)
                 (near? (assoc-ref (list-ref m26 0) "expenses") 6000.0 1e-4)
                 (near? (assoc-ref (list-ref m26 0) "investableCash") 14100.0 1e-4)
                 (near? (assoc-ref (list-ref m26 0) "ccInstallments") 750.0 1e-4)
                 (near? (assoc-ref ir26 "pgblYtd") 5000.0 1e-4)
                 (near? (assoc-ref ir26 "pgblPlanned") 12280.0 1e-2)
                 (near? (assoc-ref ir26 "pgblTotalYear") 17280.0 1e-2)))
          (test-assert "Portfolio 5 (Next Year 2027): 12 Planned months, Jan CC=750 & investable=2100, Section 2 matches 144k/22.8k/24k & full 17280 PGBL"
            (and (= (length all27) 12)
                 (= (assoc-ref b27 "actualMonthCount") 0)
                 (= (assoc-ref b27 "plannedMonthCount") 12)
                 (= (length m27) 12)
                 (near? (assoc-ref (list-ref m27 0) "investableCash") 2100.0 1e-4)
                 (near? (assoc-ref (list-ref m27 0) "ccInstallments") 750.0 1e-4)
                 (near? (assoc-ref ir26 "grossTaxable") 144000.0 1e-4)
                 (near? (assoc-ref ir27 "grossTaxable") 144000.0 1e-4)
                 (near? (assoc-ref ir26 "inssAnnual") 22800.0 1e-4)
                 (near? (assoc-ref ir26 "irrfWithheld") 24000.0 1e-4)
                 (near? (assoc-ref ir27 "pgblYtd") 0.0 1e-4)
                 (near? (assoc-ref ir27 "pgblLimit") (* 0.12 144000.0) 1e-4)
                 (near? (assoc-ref ir27 "pgblPlanned") 17280.0 1e-2)
                 (near? (assoc-ref ir27 "pgblRemainingAfterPlan") 0.0 1e-2)))
          (test-assert "Portfolio 5: Streamlined PGBL/IRPF UI & CSV exclude Convergence/Buys/Sells sections"
            (and (string-contains html "gncReportOption")
                 (string-contains html "yr-cur")
                 (string-contains html "yr-nxt")
                 (string-contains html "qinss")
                 (string-contains html "qirrf")
                 (string-contains html "cf-tot-tax")
                 (string-contains html "cf-tot-inss")
                 (string-contains html "cf-tot-irrf")
                 (string-contains html "pgblYtd")
                 (not (string-contains html "Portfolio Convergence"))
                 (not (string-contains html "Where to Invest Each Month"))
                 (not (string-contains html "Required Sell"))
                 (not (string-contains html "sell-trig"))
                 (not (string-contains html "max-turn"))
                 (not (string-contains html "ir15-only"))
                 (not (string-contains html "pgbl-cls"))
                 (not (string-contains html "Chart.bundle.min.js"))
                 (string? csv)
                 (string-contains csv "INSS / RPPS")
                 (string-contains csv "IRRF (Withheld)")
                 (string-contains csv "Non-PGBL Surplus")
                 (string-contains csv "IRPF Year 2026")
                 (not (string-contains csv "IRPF Year 2027"))))
          ;; Switch option to 'next-year and verify Next Year bundle becomes active
          (set-option! options "General" "Planning Year" 'next-year)
          (let* ((html-nxt (gnc:options->render annual-financial-planner-uuid options
                                                 "test-afp-nxt" "afp-dec-nxt"))
                 (data-nxt (extract-afp-data-json html-nxt))
                 (rid-nxt (gnc:make-report annual-financial-planner-uuid options))
                 (robj-nxt (gnc-report-find rid-nxt))
                 (csv-nxt (gnc:html-document-export-string
                           ((gnc:report-template-export-thunk template) robj-nxt 'csv))))
            (test-assert "Portfolio 5 (Planning Year = next-year): activates 2027 with 12 planned months and single-year 2027 CSV"
              (and data-nxt
                   (equal? (assoc-ref data-nxt "activeYearKey") "2027")
                   (equal? (assoc-ref data-nxt "activeYearMode") "next-year")
                   (= (vector-length (assoc-ref (assoc-ref data-nxt "simulation") "months")) 12)
                   (string? csv-nxt)
                   (string-contains csv-nxt "IRPF Year 2027")
                   (not (string-contains csv-nxt "IRPF Year 2026"))))))))
    (teardown)))

(define (pgbl-override-and-excess-cap-e2e-test)
  (test-group-with-cleanup "pgbl-override-and-excess-cap-e2e"
    (let* ((env (create-test-env))
           (root (gnc-get-current-root-account))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY)))
                            (list "Brasilprev Fund" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Salary" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Living" (list (cons 'type ACCT-TYPE-EXPENSE))))))
           (equity (cdr (assoc "Equity" accounts)))
           (prev-acct (cdr (assoc "Brasilprev Fund" accounts)))
           (salary (cdr (assoc "Salary" accounts)))
           (living (cdr (assoc "Living" accounts))))

      ;; Custom PGBL account name without "pgbl" substring + YTD April contribution (4000)
      (env-transfer env 15 4 2026 equity prev-acct 4000 #:description "April Previdencia Contribution")
      (for-each
       (lambda (m)
         (env-transfer env 5 m 2026 salary equity 10000 #:description "Monthly Salary")
         (env-transfer env 15 m 2026 equity living 4000 #:description "Monthly Living"))
       '(1 2 3 4 5 6 7 8 9 10 11))

      (let ((options (gnc:make-report-options annual-financial-planner-uuid)))
        (set-option! options "General" "Start Month Date"
                     (cons 'absolute (gnc-dmy2time64 14 12 2026)))
        (set-option! options "General" "Planning Year" 'current-year)
        (set-option! options "Accounts" "PGBL Accounts" (list prev-acct))
        (let* ((html-base (gnc:options->render annual-financial-planner-uuid options
                                               "test-afp-p6a" "afp-p6a"))
               (data-base (extract-afp-data-json html-base))
               (ir-base (and data-base (assoc-ref data-base "irpf"))))
          (test-assert "Portfolio 6a: Explicit PGBL Accounts detects YTD 4000 even without 'pgbl' in account name"
            (and data-base ir-base
                 (near? (assoc-ref ir-base "grossTaxable") 120000.0 1e-4)
                 (near? (assoc-ref ir-base "pgblYtd") 4000.0 1e-4)
                 (near? (assoc-ref ir-base "pgblPlanned") 6000.0 1e-2)
                 (near? (assoc-ref ir-base "pgblTotalYear") 10000.0 1e-2)
                 (near? (assoc-ref ir-base "pgblExcess") 0.0 1e-4))))
        ;; Override Dec PGBL to 15000 (total 19000 vs 12% cap 14400 -> excess 4600)
        (set-option! options "IRPF & PGBL" "Plan Overrides JSON"
                     "{\"months\":{\"2026-12\":{\"pgblOverride\":15000}}}")
        (let* ((html-ovr (gnc:options->render annual-financial-planner-uuid options
                                              "test-afp-p6b" "afp-p6b"))
               (data-ovr (extract-afp-data-json html-ovr))
               (ir-ovr (and data-ovr (assoc-ref data-ovr "irpf")))
               (expected-ref
                (gnc:compute-br-irpf-annual-summary
                 120000.0 0.0 4000.0 15000.0 0.0 0 0.0 0.0 0.0)))
          (test-assert "Portfolio 6b: Manual pgblOverride above 12% flags pgblExcess=4600 while strictly capping deductible & tax saving at 12%"
            (and data-ovr ir-ovr
                 (near? (assoc-ref ir-ovr "pgblYtd") 4000.0 1e-4)
                 (near? (assoc-ref ir-ovr "pgblPlanned") 15000.0 1e-4)
                 (near? (assoc-ref ir-ovr "pgblTotalYear") 19000.0 1e-4)
                 (near? (assoc-ref ir-ovr "pgblExcess") 4600.0 1e-4)
                 (near? (assoc-ref ir-ovr "pgblDeductibleUsed") 14400.0 1e-4)
                 (near? (assoc-ref ir-ovr "pgblTaxSaving")
                        (assoc-ref expected-ref 'pgblTaxSaving) 1e-4))))))
    (teardown)))
