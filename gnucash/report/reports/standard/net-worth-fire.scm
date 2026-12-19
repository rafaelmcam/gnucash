;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; net-worth-fire.scm : Real Net Worth Bridge, Savings Rate &
;; Portfolio-Calibrated FIRE / Monte Carlo Projection report.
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

(define-module (gnucash reports standard net-worth-fire))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))

(export net-worth-fire-uuid)

(define net-worth-fire-uuid "8b3f5e2a9c414d70a6e18f2c5b904d3e")

(define reportname (N_ "Net Worth Bridge & FIRE Projection"))
(define menuname (N_ "Net Worth Bridge & FIRE"))
(define menutip
  (N_ "Decompose nominal/real net worth growth (savings, income, market gain) and project FIRE scenarios"))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-stepsize (N_ "Step Size"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))

(define optname-nw-accounts (N_ "Net Worth Accounts"))
(define optname-inv-income-accounts (N_ "Investment Income Accounts"))
(define optname-inv-fee-accounts (N_ "Investment Tax & Fee Accounts"))

(define pagename-fire (N_ "FIRE & Projection"))
(define optname-adjust-ipca (N_ "Adjust values for IPCA (Real)"))
(define optname-swr-pct (N_ "Safe Withdrawal Rate (% real p.a.)"))
(define optname-horizon-years (N_ "Projection Horizon (Years)"))
(define optname-retirement-years (N_ "Retirement Phase (Years)"))
(define optname-override-monthly-exp (N_ "Override Monthly Expenses (0 = auto)"))
(define optname-override-monthly-contrib (N_ "Override Monthly Contribution (0 = auto)"))
(define optname-return-model (N_ "Projection Return Model"))
(define optname-custom-real-ret (N_ "Expected Real Return (% p.a.)"))
(define optname-custom-vol (N_ "Expected Annual Volatility (% p.a.)"))
(define optname-fallback-inflation (N_ "Fallback Expected Inflation (% p.a.)"))

(define optname-show-bridge (N_ "Show Net Worth Bridge"))
(define optname-show-savings (N_ "Show Savings Rate & Expenses"))
(define optname-show-fire (N_ "Show FIRE & Monte Carlo Projection"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

(define *ipca-fetch-status* (make-hash-table))

(define nw-account-types
  (list ACCT-TYPE-ASSET
        ACCT-TYPE-BANK
        ACCT-TYPE-CASH
        ACCT-TYPE-STOCK
        ACCT-TYPE-MUTUAL
        ACCT-TYPE-RECEIVABLE
        ACCT-TYPE-LIABILITY
        ACCT-TYPE-CREDIT
        ACCT-TYPE-PAYABLE))

(define investment-asset-types
  (list ACCT-TYPE-STOCK ACCT-TYPE-MUTUAL ACCT-TYPE-ASSET ACCT-TYPE-BANK))

(define inv-income-keywords
  '("dividend" "interest" "juros" "provento" "rendimento" "jcp" "cupom"
    "yield" "aluguel" "bonific" "fii" "renda fixa" "selic" "cdb"))

(define inv-fee-keywords
  '("irpf" "darf" "iof" "imposto de renda" "imposto-renda" "corretagem"
    "custodia" "custódia" "emolumento" "brokerage" "investment fee"
    "investment-fee" "come-cotas" "taxa b3"))

(define (acct-matches-keywords? acct keywords)
  (let* ((nm (string-downcase (or (xaccAccountGetName acct) "")))
         (fnm (string-downcase (or (gnc-account-get-full-name acct) ""))))
    (any (lambda (kw)
           (or (string-contains nm kw)
               (string-contains fnm kw)))
         keywords)))

(define (options-generator)
  (let ((options (gnc-new-optiondb)))
    ;; General tab
    (gnc:options-add-date-interval!
     options gnc:pagename-general optname-from-date optname-to-date "a")

    (gnc:options-add-interval-choice!
     options gnc:pagename-general optname-stepsize "b" 'MonthDelta)

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "c")

    (gnc:options-add-price-source!
     options gnc:pagename-general optname-price-source "d" 'pricedb-before)

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-nw-accounts "a"
      (N_ "Asset and liability accounts included in Net Worth calculation.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             nw-account-types (gnc-account-get-descendants-sorted root))
            '()))
      nw-account-types)

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-inv-income-accounts "b"
      (N_ "Income accounts classified as investment yields/dividends/interest rather than active salary income.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (filter (lambda (a) (acct-matches-keywords? a inv-income-keywords))
                    (gnc:filter-accountlist-type
                     (list ACCT-TYPE-INCOME)
                     (gnc-account-get-descendants-sorted root)))
            '()))
      (list ACCT-TYPE-INCOME))

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-inv-fee-accounts "c"
      (N_ "Expense accounts classified as investment taxes, IR, IOF, or brokerage/custody fees rather than living expenses.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (filter (lambda (a) (acct-matches-keywords? a inv-fee-keywords))
                    (gnc:filter-accountlist-type
                     (list ACCT-TYPE-EXPENSE)
                     (gnc-account-get-descendants-sorted root)))
            '()))
      (list ACCT-TYPE-EXPENSE))

    ;; FIRE & Projection tab
    (gnc-register-simple-boolean-option options
      pagename-fire optname-adjust-ipca "a"
      (N_ "Deflate historical net worth, cash flows, and expenses to end-date constant purchasing power using cached IPCA (BCB series 433).")
      #t)

    (gnc-register-number-range-option options
      pagename-fire optname-swr-pct "b"
      (N_ "Safe Withdrawal Rate (% of FIRE portfolio withdrawn per year in real terms).")
      4.0 1.0 10.0 0.25)

    (gnc-register-number-range-option options
      pagename-fire optname-horizon-years "c"
      (N_ "Accumulation projection horizon in years.")
      20.0 1.0 50.0 1.0)

    (gnc-register-number-range-option options
      pagename-fire optname-retirement-years "d"
      (N_ "Retirement drawdown horizon used to test Safe Withdrawal Rate survival probability.")
      30.0 5.0 60.0 5.0)

    (gnc-register-number-range-option options
      pagename-fire optname-override-monthly-exp "e"
      (N_ "Manual monthly living expenses in report currency (leave 0 to auto-detect from trailing 12M actual expenses).")
      0.0 0.0 1E9 100.0)

    (gnc-register-number-range-option options
      pagename-fire optname-override-monthly-contrib "f"
      (N_ "Manual monthly net contribution in report currency (leave 0 to auto-detect from trailing 12M net savings).")
      0.0 0.0 1E9 100.0)

    (gnc-register-multichoice-option options
      pagename-fire optname-return-model "g"
      (N_ "Source of expected real return and volatility used by the FIRE & Monte Carlo simulator.")
      "portfolio-macro"
      (list
       (vector 'portfolio-macro (G_ "Auto from Portfolio (Macro Classes / TWR)"))
       (vector 'custom (G_ "Custom Real Return & Volatility"))))

    (gnc-register-number-range-option options
      pagename-fire optname-custom-real-ret "h"
      (N_ "Expected annual real return (% p.a. above inflation) used in Custom mode or as fallback.")
      5.0 -10.0 25.0 0.25)

    (gnc-register-number-range-option options
      pagename-fire optname-custom-vol "i"
      (N_ "Expected annual portfolio volatility (% p.a.) used in Custom mode or as fallback.")
      12.0 0.0 60.0 0.5)

    (gnc-register-number-range-option options
      pagename-fire optname-fallback-inflation "j"
      (N_ "Fallback annual inflation (% p.a.) used to deflate nominal portfolio returns when IPCA cache is unavailable.")
      4.5 0.0 30.0 0.25)

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-bridge "a"
      (N_ "Display the Net Worth Bridge (waterfall, periodic drivers, and breakdown table)?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-savings "b"
      (N_ "Display the Savings Rate, Living Expenses, and Coverage panel?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-fire "c"
      (N_ "Display the interactive FIRE & Monte Carlo fan-chart simulator?")
      #t)

    (gnc:options-add-plot-size!
     options gnc:pagename-display optname-plot-width optname-plot-height "d"
     (cons 'percent 100.0) (cons 'pixels 420.0))

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

(define (time64-midday t)
  (let ((tm (gnc-localtime t)))
    (set-tm:hour tm 12)
    (set-tm:min tm 0)
    (set-tm:sec tm 0)
    (gnc-mktime tm)))

(define (subtract-years-time64 t years)
  (let ((tm (gnc-localtime t)))
    (set-tm:year tm (- (tm:year tm) years))
    (gnc:time64-start-day-time (gnc-mktime tm))))

(define (dedupe-sorted-numbers lst)
  (let loop ((rest lst) (acc '()))
    (cond
     ((null? rest) (reverse acc))
     ((and (pair? acc) (= (car rest) (car acc))) (loop (cdr rest) acc))
     (else (loop (cdr rest) (cons (car rest) acc))))))

(define (make-acct-set accts)
  (let ((h (make-hash-table)))
    (for-each (cut hash-set! h <> #t) accts)
    h))

(define (find-period-index tx-date dates-vec num-periods)
  (let loop ((p 0))
    (cond
     ((>= p num-periods) #f)
     ((<= tx-date (vector-ref dates-vec (1+ p)))
      (if (> tx-date (vector-ref dates-vec p)) p #f))
     (else (loop (1+ p))))))

(define (nwf-valid-real? x)
  (and (number? x)
       (real? x)
       (not (nan? x))
       (not (inf? x))))

(define (nwf-clamp x lo hi)
  (max lo (min hi x)))

(define (ipca-annualized-rate ipca-series dates-list fallback-ann-pct)
  (let ((fb (/ (exact->inexact fallback-ann-pct) 100.0)))
    (if (or (not ipca-series)
            (< (length ipca-series) 2)
            (< (length dates-list) 2))
        fb
        (let* ((days (/ (- (last dates-list) (car dates-list)) 86400.0))
               (yrs (max (/ 1.0 12.0) (/ days 365.25)))
               (pi-tot (exact->inexact (last ipca-series)))
               (gross (max 1e-6 (+ 1.0 pi-tot))))
          (if (<= days 15.0)
              fb
              (- (expt gross (/ 1.0 yrs)) 1.0))))))

(define (try-calibrate-portfolio root nw-accounts dates-list report-currency
                                 exchange-fn ipca-rows fallback-inflation-pct)
  "Attempt portfolio calibration in order:
1) Persisted Macro Classes + Ledoit-Wolf + optional cached ticker/CDI backfill
2) Direct TWR of Net Worth Accounts over dates-list
Returns #f or alist ((realReturnPct . x) (annVolPct . y) (nominalAnnPct . z)
                     (inflationPct . inf) (source . desc) (macroNames . #(...)))."
  (define iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
  (define target-curr-code
    (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
  (define cache-dir (gnc:benchmark-cache-dir))

  (define (calibrate-from-macros)
    (catch #t
      (lambda ()
        (let* ((loaded (and root (not (null? root)) (gnc:load-book-macro-classes root)))
               (mc-str (and loaded (car loaded)))
               (al-str (and loaded (cdr loaded)))
               (groups (and mc-str
                            (gnc:resolve-macro-class-account-groups
                             root mc-str al-str investment-asset-types))))
          (if (or (not groups) (< (length groups) 2))
              #f
              (let* ((end-t64 (last dates-list))
                     (min-start (subtract-years-time64 end-t64 10))
                     (raw-cal-dates
                      (dedupe-sorted-numbers
                       (map gnc:time64-end-day-time
                            (gnc:make-date-list
                             (time64-midday min-start)
                             (time64-midday end-t64)
                             (gnc:deltasym-to-delta 'MonthDelta)))))
                     (cal-dates
                      (cond
                       ((null? raw-cal-dates) dates-list)
                       ((< (last raw-cal-dates) end-t64)
                        (append raw-cal-dates (list end-t64)))
                       (else raw-cal-dates)))
                     (cal-isos (map (cut gnc-print-time64 <> iso-fmt) cal-dates))
                     (cdi-meta (gnc:read-benchmark-cache-meta (string-append cache-dir "/CDI.csv")))
                     (cdi-rows (or (assoc-ref cdi-meta 'rows) '()))
                     (cdi-series (gnc:compute-cdi-return-series cdi-rows cal-isos))
                     (ret-accts
                      (if (and root (not (null? root)))
                          (filter (lambda (a)
                                    (memv (xaccAccountGetType a)
                                          (list ACCT-TYPE-INCOME ACCT-TYPE-EXPENSE)))
                                  (gnc-account-get-descendants root))
                          '()))
                     (ret-set (make-acct-set ret-accts))
                     (acct-end-val
                      (lambda (acc)
                        (let ((bals (gnc:account-get-balances-at-dates acc (list end-t64))))
                          (if (null? bals)
                              0.0
                              (exact->inexact
                               (gnc:gnc-monetary-amount
                                (exchange-fn (car bals) report-currency end-t64)))))))
                     (active-groups '()))
                (for-each
                 (lambda (grp)
                   (let* ((mname (car grp))
                          (accts (cdr grp))
                          (end-v (fold + 0.0 (map acct-end-val accts))))
                     (when (> end-v 1e-4)
                       (let* ((const-raw
                               (filter-map
                                (lambda (a)
                                  (let* ((comm (xaccAccountGetCommodity a))
                                         (spec (and comm (gnc:commodity->history-spec comm target-curr-code)))
                                         (v (max 0.0 (acct-end-val a))))
                                    (and spec (> v 1e-4) (cons spec v))))
                                accts)))
                         (call-with-values
                             (lambda ()
                               (gnc:compute-account-set-twr-series
                                accts cal-dates report-currency exchange-fn ret-set))
                           (lambda (gnc-twr gnc-act)
                             (if (pair? const-raw)
                                 (call-with-values
                                     (lambda ()
                                       (gnc:stitch-macro-twr-with-backfill
                                        gnc-twr gnc-act const-raw cal-isos
                                        cache-dir target-curr-code cdi-rows #t))
                                   (lambda (st-twr st-act prov)
                                     (when st-twr
                                       (set! active-groups
                                         (cons (list mname end-v st-twr st-act) active-groups)))))
                                 (when gnc-twr
                                   (set! active-groups
                                     (cons (list mname end-v gnc-twr gnc-act) active-groups))))))))))
                 groups)
                (set! active-groups (reverse active-groups))
                (if (< (length active-groups) 2)
                    #f
                    (let* ((m-names (map car active-groups))
                           (m-vals (map cadr active-groups))
                           (tot-v (fold + 0.0 m-vals))
                           (weights (map (lambda (v) (/ v (max 1e-9 tot-v))) m-vals))
                           (opt-res
                            (gnc:portfolio-optimize-macro-classes
                             m-names
                             (map caddr active-groups)
                             (map cadddr active-groups)
                             cal-dates
                             cdi-series
                             0.105
                             (make-list (length m-names) 0.0)
                             (make-list (length m-names) 1.0)
                             weights
                             weights
                             #:cov-estimator 'ledoit-wolf)))
                      (if (not (and opt-res (assoc-ref opt-res 'ok)))
                          #f
                          (let* ((cur-act (assoc-ref opt-res 'currentActual))
                                 (nom-ret (exact->inexact (assoc-ref cur-act 'annReturn)))
                                 (ann-vol (exact->inexact (assoc-ref cur-act 'annVol)))
                                 (cal-ipca (gnc:compute-ipca-return-series ipca-rows cal-isos))
                                 (ann-inf (ipca-annualized-rate cal-ipca cal-dates fallback-inflation-pct))
                                 (real-ret (- (/ (+ 1.0 nom-ret) (max 1e-6 (+ 1.0 ann-inf))) 1.0))
                                 (real-pct (nwf-clamp (* 100.0 real-ret) -10.0 25.0))
                                 (vol-pct (nwf-clamp (* 100.0 ann-vol) 0.5 60.0))
                                 (nper (or (assoc-ref opt-res 'numPeriods) 0)))
                            (and (nwf-valid-real? real-pct)
                                 (nwf-valid-real? vol-pct)
                                 `((realReturnPct . ,real-pct)
                                   (annVolPct . ,vol-pct)
                                   (nominalAnnPct . ,(* 100.0 nom-ret))
                                   (inflationPct . ,(* 100.0 ann-inf))
                                   (source . ,(format #f
                                                      (G_ "Calibrated from ~a Macro Classes (Ledoit-Wolf, ~a periods)")
                                                      (length m-names) nper))
                                   (macroNames . ,(list->vector m-names))))))))))))
      (lambda _ #f)))

  (define (calibrate-from-nw-twr)
    (catch #t
      (lambda ()
        (let* ((inv-accts (filter (lambda (a)
                                    (memv (xaccAccountGetType a) investment-asset-types))
                                  nw-accounts))
               (target-accts (if (pair? inv-accts) inv-accts nw-accounts))
               (ret-accts
                (if (and root (not (null? root)))
                    (filter (lambda (a)
                              (memv (xaccAccountGetType a)
                                    (list ACCT-TYPE-INCOME ACCT-TYPE-EXPENSE)))
                            (gnc-account-get-descendants root))
                    '()))
               (ret-set (make-acct-set ret-accts)))
          (if (< (length dates-list) 7)
              #f
              (call-with-values
                  (lambda ()
                    (gnc:compute-account-set-twr-series
                     target-accts dates-list report-currency exchange-fn ret-set))
                (lambda (twr-s act-s)
                  (if (or (not twr-s) (< (length twr-s) 7))
                      #f
                      (let* ((date-isos (map (cut gnc-print-time64 <> iso-fmt) dates-list))
                             (ipca-s (gnc:compute-ipca-return-series ipca-rows date-isos))
                             (stats (gnc:compute-return-risk-metrics twr-s dates-list #f #f))
                             (nom-cagr (and stats (assoc-ref stats 'cagr)))
                             (ann-vol (and stats (assoc-ref stats 'vol))))
                        (if (not (and (nwf-valid-real? nom-cagr) (nwf-valid-real? ann-vol)))
                            #f
                            (let* ((ann-inf (ipca-annualized-rate ipca-s dates-list fallback-inflation-pct))
                                   (real-ret (- (/ (+ 1.0 nom-cagr) (max 1e-6 (+ 1.0 ann-inf))) 1.0))
                                   (real-pct (nwf-clamp (* 100.0 real-ret) -10.0 25.0))
                                   (vol-pct (nwf-clamp (* 100.0 ann-vol) 0.5 60.0)))
                              `((realReturnPct . ,real-pct)
                                (annVolPct . ,vol-pct)
                                (nominalAnnPct . ,(* 100.0 nom-cagr))
                                (inflationPct . ,(* 100.0 ann-inf))
                                (source . ,(format #f
                                                   (G_ "Calibrated from historical portfolio TWR (~a periods)")
                                                   (- (length dates-list) 1)))
                                (macroNames . #())))))))))))
      (lambda _ #f)))

  (or (calibrate-from-macros)
      (calibrate-from-nw-twr)))

(define (compute-trailing-12m-averages active-periods dates-list)
  "Compute trailing 12-month (or full span if shorter) annualized monthly averages
for activeIncome, livingExpenses, netSavings, and invIncome."
  (if (or (null? active-periods) (< (length dates-list) 2))
      '((avgMonthlyIncome . 0.0)
        (avgMonthlyExp . 0.0)
        (avgMonthlySavings . 0.0)
        (avgMonthlyInvInc . 0.0)
        (monthsCovered . 0.0))
      (let* ((end-t64 (last dates-list))
             (one-yr-ago (subtract-years-time64 end-t64 1))
             (p-vec (list->vector active-periods))
             (d-vec (list->vector dates-list))
             (t-cnt (length active-periods))
             ;; Start from earliest period overlapping the trailing 12M window
             (start-k
              (let loop ((k (- t-cnt 1)))
                (cond
                 ((<= k 0) 0)
                 ((<= (vector-ref d-vec k) one-yr-ago) k)
                 (else (loop (- k 1))))))
             (span-days (max 1.0 (/ (- (vector-ref d-vec t-cnt)
                                        (vector-ref d-vec start-k))
                                     86400.0)))
             (months (max 1.0 (/ span-days 30.4375))))
        (let loop ((k start-k) (s-inc 0.0) (s-exp 0.0) (s-sav 0.0) (s-inv 0.0))
          (if (>= k t-cnt)
              `((avgMonthlyIncome . ,(/ s-inc months))
                (avgMonthlyExp . ,(/ s-exp months))
                (avgMonthlySavings . ,(/ s-sav months))
                (avgMonthlyInvInc . ,(/ s-inv months))
                (monthsCovered . ,months))
              (let ((per (vector-ref p-vec k)))
                (loop (1+ k)
                      (+ s-inc (assoc-ref per 'activeIncome))
                      (+ s-exp (assoc-ref per 'livingExpenses))
                      (+ s-sav (assoc-ref per 'netSavings))
                      (+ s-inv (assoc-ref per 'invIncome)))))))))

(define (build-net-worth-fire-widget wid report-title report-currency width height payload)
  (let* ((width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (chart-px
          (max 280
               (if (eq? (car height) 'pixels)
                   (inexact->exact (round (cdr height)))
                   380)))
         (json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (js-script
          (string-append
           "(function() {\n"
           "var netWorthFireData = " json-str ";\n"
           "// END_NET_WORTH_FIRE_DATA\n"
           "var D = netWorthFireData;\n"
           "var wid = '" wid "';\n"
           "var wfChart = null, perChart = null, savChart = null, mcChart = null;\n"
           "var state = {\n"
           "  realMode: !!D.defaultRealMode,\n"
           "  mcScale: 'linear',\n"
           "  swrPct: D.fireInputs.swrPct,\n"
           "  horizonYears: D.fireInputs.horizonYears,\n"
           "  retirementYears: D.fireInputs.retirementYears,\n"
           "  monthlyExp: D.fireInputs.monthlyExp,\n"
           "  monthlyContrib: D.fireInputs.monthlyContrib,\n"
           "  realReturnPct: D.fireInputs.realReturnPct,\n"
           "  volPct: D.fireInputs.volPct\n"
           "};\n"
           "function el(id) { return document.getElementById(wid + '-' + id); }\n"
           "function syncReportOptions(reportId, updates) {\n"
           "  if (typeof reportId !== 'number' || !updates || !updates.length) return;\n"
           "  if (window.webkit && window.webkit.messageHandlers && window.webkit.messageHandlers.gncReportOption) {\n"
           "    window.webkit.messageHandlers.gncReportOption.postMessage(JSON.stringify({ reportId: reportId, updates: updates }));\n"
           "  }\n"
           "}\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var av = Math.abs(v);\n"
           "  if (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function') {\n"
           "    try { return sign + av.toLocaleString(undefined, { style:'currency', currency:D.currencyIso }); } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + av.toFixed(2);\n"
           "}\n"
           "function fmtSignedCur(v) {\n"
           "  if (Math.abs(v) < 0.005) return fmtCur(0);\n"
           "  return (v > 0 ? '+' : '') + fmtCur(v);\n"
           "}\n"
           "function fmtCompactCur(v) {\n"
           "  if (v === null || v === undefined || !isFinite(v)) return '';\n"
           "  var sign = v < -0.5 ? '-' : '';\n"
           "  var av = Math.abs(v);\n"
           "  var sym = D.currencySymbol || '';\n"
           "  if (av >= 1e9) return sign + sym + ' ' + (av / 1e9).toFixed(av >= 1e10 ? 1 : 2).replace(/\\.0+$/, '') + 'B';\n"
           "  if (av >= 1e6) return sign + sym + ' ' + (av / 1e6).toFixed(av >= 1e7 ? 1 : 2).replace(/\\.0+$/, '') + 'M';\n"
           "  if (av >= 1e3) return sign + sym + ' ' + (av / 1e3).toFixed(av >= 1e4 ? 0 : 1).replace(/\\.0+$/, '') + 'k';\n"
           "  return sign + sym + ' ' + av.toFixed(0);\n"
           "}\n"
           "function fmtCompactSignedCur(v) {\n"
           "  if (Math.abs(v) < 0.5) return fmtCompactCur(0);\n"
           "  return (v > 0 ? '+' : '') + fmtCompactCur(v);\n"
           "}\n"
           "function fmtPct(v, d) {\n"
           "  if (v === null || v === undefined || !isFinite(v)) return '—';\n"
           "  return v.toFixed(d === undefined ? 1 : d) + '%';\n"
           "}\n"
           "function fmtYrs(v) {\n"
           "  if (v === null || v === undefined || !isFinite(v)) return D.labels.notReached;\n"
           "  return v.toFixed(1) + ' ' + D.labels.yearsUnit;\n"
           "}\n"
           "function getActivePeriods() {\n"
           "  return (state.realMode && D.hasIpca) ? D.realPeriods : D.nominalPeriods;\n"
           "}\n"
           "function computeTotals(periods) {\n"
           "  var n = periods.length;\n"
           "  var startNw = n > 0 ? periods[0].startNw : 0;\n"
           "  var endNw = n > 0 ? periods[n - 1].endNw : D.currentNwNominal;\n"
           "  var activeInc = 0, livExp = 0, othExt = 0, netSav = 0, invInc = 0, invFee = 0, mkt = 0;\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    var p = periods[i];\n"
           "    activeInc += p.activeIncome;\n"
           "    livExp += p.livingExpenses;\n"
           "    othExt += p.otherExternal;\n"
           "    netSav += p.netSavings;\n"
           "    invInc += p.invIncome;\n"
           "    invFee += p.invFees;\n"
           "    mkt += p.marketGain;\n"
           "  }\n"
           "  return { startNw:startNw, endNw:endNw, netChange:(endNw - startNw),\n"
           "    activeIncome:activeInc, livingExpenses:livExp, otherExternal:othExt,\n"
           "    netSavings:netSav, invIncome:invInc, invFees:invFee, marketGain:mkt };\n"
           "}\n"
           "function quantileSorted(arr, q) {\n"
           "  var k = arr.length;\n"
           "  if (!k) return 0;\n"
           "  var pos = q * (k - 1);\n"
           "  var lo = Math.floor(pos), hi = Math.ceil(pos);\n"
           "  if (lo === hi) return arr[lo];\n"
           "  return arr[lo] + (pos - lo) * (arr[hi] - arr[lo]);\n"
           "}\n"
           "function runJsMonteCarlo() {\n"
           "  var nw0 = D.currentNwNominal;\n"
           "  var expM = Math.max(0, state.monthlyExp);\n"
           "  var contrib = state.monthlyContrib;\n"
           "  var swr = Math.max(0.25, state.swrPct);\n"
           "  var fireTarget = expM > 1e-6 ? (expM * 12) / (swr / 100) : 0;\n"
           "  var h = Math.max(1, Math.min(60, Math.round(state.horizonYears)));\n"
           "  var retYrs = Math.max(1, Math.min(60, Math.round(state.retirementYears)));\n"
           "  var mu = state.realReturnPct / 100;\n"
           "  var sig = Math.max(0, state.volPct / 100);\n"
           "  var nPaths = 400;\n"
           "  var dt = 1 / 12;\n"
           "  var zeroVol = (sig <= 1e-9);\n"
           "  var detGm = Math.pow(Math.max(1e-6, 1 + mu), dt);\n"
           "  var driftDt = (Math.log(Math.max(1e-6, 1 + mu)) - 0.5 * sig * sig) * dt;\n"
           "  var volSqrtDt = sig * Math.sqrt(dt);\n"
           "  var rng = 42 >>> 0;\n"
           "  function nextU() { rng = (Math.imul(1664525, rng) + 1013904223) >>> 0; return (rng + 0.5) / 4294967296; }\n"
           "  function nextG() { return Math.sqrt(-2 * Math.log(nextU())) * Math.cos(2 * Math.PI * nextU()); }\n"
           "  var yearly = [];\n"
           "  for (var y = 0; y <= h; y++) yearly.push(new Array(nPaths));\n"
           "  var fiYrs = new Array(nPaths);\n"
           "  var reached = 0;\n"
           "  var totM = h * 12;\n"
           "  for (var p = 0; p < nPaths; p++) {\n"
           "    yearly[0][p] = nw0;\n"
           "    var w = nw0;\n"
           "    var found = (fireTarget > 1e-6 && nw0 >= fireTarget);\n"
           "    fiYrs[p] = found ? 0 : 1e9;\n"
           "    if (found) reached++;\n"
           "    for (var m = 1; m <= totM; m++) {\n"
           "      var gm = zeroVol ? detGm : Math.exp(driftDt + volSqrtDt * nextG());\n"
           "      w = Math.max(0, w * gm + contrib);\n"
           "      if (!found && fireTarget > 1e-6 && w >= fireTarget) { found = true; fiYrs[p] = m / 12; reached++; }\n"
           "      if (m % 12 === 0) yearly[m / 12][p] = w;\n"
           "    }\n"
           "  }\n"
           "  var years = [], p10 = [], p25 = [], p50 = [], p75 = [], p90 = [];\n"
           "  for (var y = 0; y <= h; y++) {\n"
           "    var s = yearly[y].slice().sort(function(a, b) { return a - b; });\n"
           "    years.push(y);\n"
           "    p10.push(quantileSorted(s, 0.10));\n"
           "    p25.push(quantileSorted(s, 0.25));\n"
           "    p50.push(quantileSorted(s, 0.50));\n"
           "    p75.push(quantileSorted(s, 0.75));\n"
           "    p90.push(quantileSorted(s, 0.90));\n"
           "  }\n"
           "  fiYrs.sort(function(a, b) { return a - b; });\n"
           "  function qFi(q) { var v = quantileSorted(fiYrs, q); return v >= 1e8 ? null : v; }\n"
           "  var wRet0 = fireTarget > 1e-6 ? fireTarget : Math.max(1000, nw0);\n"
           "  var wd = wRet0 * (swr / 100) / 12;\n"
           "  var retM = retYrs * 12, surv = 0;\n"
           "  for (var p = 0; p < nPaths; p++) {\n"
           "    var w = wRet0;\n"
           "    for (var m = 1; m <= retM; m++) {\n"
           "      if (w <= 1e-6) { w = 0; break; }\n"
           "      var gm = zeroVol ? detGm : Math.exp(driftDt + volSqrtDt * nextG());\n"
           "      w = Math.max(0, w * gm - wd);\n"
           "    }\n"
           "    if (w > 1e-6) surv++;\n"
           "  }\n"
           "  var coastFire = (fireTarget > 1e-6) ? (fireTarget / Math.pow(Math.max(1e-6, 1 + mu), h)) : 0;\n"
           "  var swrMonthly = Math.max(0, nw0) * (swr / 100) / 12;\n"
           "  var swrCov = expM > 1e-6 ? 100 * swrMonthly / expM : 0;\n"
           "  var fiProg = fireTarget > 1e-6 ? 100 * nw0 / fireTarget : 0;\n"
           "  return {\n"
           "    fireTarget: fireTarget, coastFire: coastFire, swrMonthly: swrMonthly,\n"
           "    swrCoveragePct: swrCov, fiProgressPct: fiProg,\n"
           "    probReachFiPct: 100 * reached / nPaths,\n"
           "    yearsToFiP10: fireTarget > 1e-6 ? qFi(0.10) : null,\n"
           "    yearsToFiP50: fireTarget > 1e-6 ? qFi(0.50) : null,\n"
           "    yearsToFiP90: fireTarget > 1e-6 ? qFi(0.90) : null,\n"
           "    swrSuccessPct: 100 * surv / nPaths,\n"
           "    years: years, p10: p10, p25: p25, p50: p50, p75: p75, p90: p90\n"
           "  };\n"
           "}\n"
           "function renderKpis(totals, mc) {\n"
           "  var host = el('kpis');\n"
           "  if (!host) return;\n"
           "  var avgExp = D.trailing12m.avgMonthlyExp;\n"
           "  var avgInc = D.trailing12m.avgMonthlyIncome;\n"
           "  var avgInv = D.trailing12m.avgMonthlyInvInc;\n"
           "  var savRate = avgInc > 1e-6 ? 100 * (avgInc - avgExp) / avgInc : null;\n"
           "  var passCov = avgExp > 1e-6 ? 100 * avgInv / avgExp : 0;\n"
           "  var cards = [\n"
           "    { lbl: D.labels.kpiCurrentNw, val: fmtCur(totals.endNw),\n"
           "      sub: D.labels.kpiStart + ': ' + fmtCur(totals.startNw) + (state.realMode && D.hasIpca ? ' (' + D.labels.realBadge + ')' : '') },\n"
           "    { lbl: D.labels.kpiNetChange, val: fmtSignedCur(totals.netChange),\n"
           "      cls: totals.netChange >= 0 ? 'nwf-pos' : 'nwf-neg',\n"
           "      sub: D.labels.savingsShort + ': ' + fmtSignedCur(totals.netSavings) + ' | ' + D.labels.marketShort + ': ' + fmtSignedCur(totals.marketGain) },\n"
           "    { lbl: D.labels.kpiSavingsRate, val: fmtPct(savRate, 1),\n"
           "      cls: (savRate !== null && savRate >= 0) ? 'nwf-pos' : 'nwf-neg',\n"
           "      sub: D.labels.kpiAvgExp + ': ' + fmtCur(avgExp) + '/mo' },\n"
           "    { lbl: D.labels.kpiFireProgress, val: fmtPct(mc.fiProgressPct, 1),\n"
           "      progressPct: Math.max(0, Math.min(100, isFinite(mc.fiProgressPct) ? mc.fiProgressPct : 0)),\n"
           "      sub: D.labels.kpiTarget + ': ' + fmtCur(mc.fireTarget) + ' | SWR: ' + fmtPct(mc.swrCoveragePct, 1) + ' (' + D.labels.passiveShort + ': ' + fmtPct(passCov, 1) + ')' },\n"
           "    { lbl: D.labels.kpiYearsToFi, val: fmtYrs(mc.yearsToFiP50),\n"
           "      sub: 'Coast FIRE: ' + fmtCur(mc.coastFire) + ' | ' + state.retirementYears.toFixed(0) + 'Y SWR: ' + fmtPct(mc.swrSuccessPct, 0) }\n"
           "  ];\n"
           "  host.innerHTML = '';\n"
           "  for (var i = 0; i < cards.length; i++) {\n"
           "    var c = cards[i];\n"
           "    var div = document.createElement('div');\n"
           "    div.className = 'nwf-kpi-card';\n"
           "    var l = document.createElement('div'); l.className = 'nwf-kpi-lbl'; l.textContent = c.lbl;\n"
           "    var v = document.createElement('div'); v.className = 'nwf-kpi-val' + (c.cls ? ' ' + c.cls : ''); v.textContent = c.val;\n"
           "    var s = document.createElement('div'); s.className = 'nwf-kpi-sub'; s.textContent = c.sub;\n"
           "    div.appendChild(l); div.appendChild(v); div.appendChild(s);\n"
           "    if (typeof c.progressPct === 'number') {\n"
           "      var pt = document.createElement('div'); pt.className = 'nwf-prog-track';\n"
           "      var pf = document.createElement('div'); pf.className = 'nwf-prog-fill';\n"
           "      pf.style.width = c.progressPct.toFixed(1) + '%';\n"
           "      pf.style.background = c.progressPct >= 99.9 ? '#16a34a' : '#1d4ed8';\n"
           "      pt.appendChild(pf); div.appendChild(pt);\n"
           "    }\n"
           "    host.appendChild(div);\n"
           "  }\n"
           "}\n"
           "function renderBridgeSection(periods, totals) {\n"
           "  var wfCanvas = el('wf-canvas');\n"
           "  var perCanvas = el('per-canvas');\n"
           "  var tblHost = el('bridge-table');\n"
           "  var modeEl = el('mode-label');\n"
           "  if (modeEl) modeEl.textContent = (state.realMode && D.hasIpca) ? D.labels.realBadge : D.labels.nominalBadge;\n"
           "  if (typeof Chart === 'function' && wfCanvas) {\n"
           "    if (wfChart) { wfChart.destroy(); wfChart = null; }\n"
           "    var c0 = totals.startNw;\n"
           "    var c1 = c0 + totals.netSavings;\n"
           "    var c2 = c1 + totals.invIncome;\n"
           "    var c3 = c2 - totals.invFees;\n"
           "    var c4 = totals.endNw;\n"
           "    var wfData = [\n"
           "      [0, c0],\n"
           "      [Math.min(c0, c1), Math.max(c0, c1)],\n"
           "      [Math.min(c1, c2), Math.max(c1, c2)],\n"
           "      [Math.min(c2, c3), Math.max(c2, c3)],\n"
           "      [Math.min(c3, c4), Math.max(c3, c4)],\n"
           "      [0, c4]\n"
           "    ];\n"
           "    var wfDeltas = [c0, totals.netSavings, totals.invIncome, -totals.invFees, totals.marketGain, c4];\n"
           "    var wfColors = [\n"
           "      '#334155',\n"
           "      totals.netSavings >= 0 ? '#2563eb' : '#dc2626',\n"
           "      totals.invIncome >= 0 ? '#16a34a' : '#dc2626',\n"
           "      totals.invFees >= 0 ? '#ea580c' : '#16a34a',\n"
           "      totals.marketGain >= 0 ? '#7c3aed' : '#b91c1c',\n"
           "      '#0f172a'\n"
           "    ];\n"
           "    var wfLabelPlugin = {\n"
           "      afterDatasetsDraw: function(chart) {\n"
           "        if (!chart || !chart.chartArea) return;\n"
           "        var meta = chart.getDatasetMeta(0);\n"
           "        if (!meta || !meta.data) return;\n"
           "        var ctx = chart.ctx, ca = chart.chartArea;\n"
           "        ctx.save();\n"
           "        ctx.font = 'bold 10px sans-serif';\n"
           "        ctx.textAlign = 'center';\n"
           "        ctx.fillStyle = '#0f172a';\n"
           "        for (var i = 0; i < meta.data.length && i < wfDeltas.length; i++) {\n"
           "          var vm = meta.data[i]._view;\n"
           "          if (!vm) continue;\n"
           "          var val = wfDeltas[i];\n"
           "          var txt = (i === 0 || i === 5) ? fmtCompactCur(val) : fmtCompactSignedCur(val);\n"
           "          var isNeg = (i > 0 && i < 5 && val < 0);\n"
           "          var yTop = Math.min(vm.y, vm.base);\n"
           "          var yBot = Math.max(vm.y, vm.base);\n"
           "          var ty = isNeg ? Math.min(ca.bottom - 3, yBot + 11) : Math.max(ca.top + 10, yTop - 5);\n"
           "          ctx.fillText(txt, vm.x, ty);\n"
           "        }\n"
           "        ctx.restore();\n"
           "      }\n"
           "    };\n"
           "    wfChart = new Chart(wfCanvas.getContext('2d'), {\n"
           "      type: 'bar',\n"
           "      plugins: [wfLabelPlugin],\n"
           "      data: {\n"
           "        labels: [D.labels.startNw, D.labels.netSavings, D.labels.invIncome, D.labels.invFees, D.labels.marketGain, D.labels.endNw],\n"
           "        datasets: [{ label: D.labels.waterfallTitle, data: wfData, backgroundColor: wfColors }]\n"
           "      },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false, animation: { duration: 150 },\n"
           "        layout: { padding: { top: 22, bottom: 16 } },\n"
           "        legend: { display: false },\n"
           "        tooltips: {\n"
           "          backgroundColor: 'rgba(15, 23, 42, 0.92)', xPadding: 10, yPadding: 8,\n"
           "          callbacks: {\n"
           "            label: function(item) {\n"
           "              var idx = item.index;\n"
           "              return (idx === 0 || idx === 5) ? fmtCur(wfDeltas[idx]) : fmtSignedCur(wfDeltas[idx]);\n"
           "            }\n"
           "          }\n"
           "        },\n"
           "        scales: { yAxes: [{ ticks: { callback: function(v) { return fmtCompactCur(v); } } }] }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "  if (typeof Chart === 'function' && perCanvas) {\n"
           "    if (perChart) { perChart.destroy(); perChart = null; }\n"
           "    var pLabels = [], sSav = [], sInv = [], sFee = [], sMkt = [], sEnd = [];\n"
           "    for (var i = 0; i < periods.length; i++) {\n"
           "      var p = periods[i];\n"
           "      pLabels.push(p.endDate);\n"
           "      sSav.push(p.netSavings);\n"
           "      sInv.push(p.invIncome);\n"
           "      sFee.push(-p.invFees);\n"
           "      sMkt.push(p.marketGain);\n"
           "      sEnd.push(p.endNw);\n"
           "    }\n"
           "    perChart = new Chart(perCanvas.getContext('2d'), {\n"
           "      type: 'bar',\n"
           "      data: {\n"
           "        labels: pLabels,\n"
           "        datasets: [\n"
           "          { label: D.labels.endNw, data: sEnd, type: 'line', yAxisID: 'y-nw', borderColor: '#0f172a', backgroundColor: 'transparent', borderWidth: 2, pointRadius: 2, order: 0 },\n"
           "          { label: D.labels.netSavings, data: sSav, backgroundColor: '#2563eb', yAxisID: 'y-flow', stack: 'drv' },\n"
           "          { label: D.labels.invIncome, data: sInv, backgroundColor: '#16a34a', yAxisID: 'y-flow', stack: 'drv' },\n"
           "          { label: D.labels.invFees, data: sFee, backgroundColor: '#ea580c', yAxisID: 'y-flow', stack: 'drv' },\n"
           "          { label: D.labels.marketGain, data: sMkt, backgroundColor: '#7c3aed', yAxisID: 'y-flow', stack: 'drv' }\n"
           "        ]\n"
           "      },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false, animation: { duration: 150 },\n"
           "        tooltips: { mode: 'index', intersect: false, backgroundColor: 'rgba(15, 23, 42, 0.92)', xPadding: 10, yPadding: 8, callbacks: { label: function(item, data) { return data.datasets[item.datasetIndex].label + ': ' + fmtSignedCur(item.yLabel); } } },\n"
           "        scales: {\n"
           "          xAxes: [{ stacked: true }],\n"
           "          yAxes: [\n"
           "            { id: 'y-flow', position: 'left', stacked: true, ticks: { callback: function(v) { return fmtCompactCur(v); } } },\n"
           "            { id: 'y-nw', position: 'right', gridLines: { drawOnChartArea: false }, ticks: { callback: function(v) { return fmtCompactCur(v); } } }\n"
           "          ]\n"
           "        }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "  if (tblHost) {\n"
           "    tblHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'nwf-tbl';\n"
           "    var hdrs = [D.labels.period, D.labels.startNw, D.labels.netSavings, D.labels.invIncome, D.labels.invFees, D.labels.marketGain, D.labels.endNw];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) {\n"
           "      var th = document.createElement('th'); if (h > 0) th.className = 'nwf-num'; th.textContent = hdrs[h]; hr.appendChild(th);\n"
           "    }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < periods.length; i++) {\n"
           "      var p = periods[i], tr = document.createElement('tr');\n"
           "      var cells = [p.endDate, fmtCur(p.startNw), fmtSignedCur(p.netSavings), fmtSignedCur(p.invIncome), fmtCur(p.invFees), fmtSignedCur(p.marketGain), fmtCur(p.endNw)];\n"
           "      for (var c = 0; c < cells.length; c++) {\n"
           "        var td = document.createElement('td'); if (c > 0) td.className = 'nwf-num'; td.textContent = cells[c]; tr.appendChild(td);\n"
           "      }\n"
           "      tbody.appendChild(tr);\n"
           "    }\n"
           "    tbl.appendChild(tbody);\n"
           "    var tfoot = document.createElement('tfoot'), fr = document.createElement('tr'); fr.className = 'nwf-total-row';\n"
           "    var fcells = [D.labels.total, fmtCur(totals.startNw), fmtSignedCur(totals.netSavings), fmtSignedCur(totals.invIncome), fmtCur(totals.invFees), fmtSignedCur(totals.marketGain), fmtCur(totals.endNw)];\n"
           "    for (var c = 0; c < fcells.length; c++) {\n"
           "      var td = document.createElement('td'); if (c > 0) td.className = 'nwf-num'; td.textContent = fcells[c]; fr.appendChild(td);\n"
           "    }\n"
           "    tfoot.appendChild(fr); tbl.appendChild(tfoot);\n"
           "    tblHost.appendChild(tbl);\n"
           "  }\n"
           "}\n"
           "function renderSavingsSection(periods) {\n"
           "  var savCanvas = el('sav-canvas');\n"
           "  if (typeof Chart === 'function' && savCanvas) {\n"
           "    if (savChart) { savChart.destroy(); savChart = null; }\n"
           "    var lbls = [], aInc = [], lExp = [], nSav = [], sRate = [], sumInc = 0, sumExp = 0;\n"
           "    for (var i = 0; i < periods.length; i++) {\n"
           "      var p = periods[i];\n"
           "      lbls.push(p.endDate);\n"
           "      aInc.push(p.activeIncome);\n"
           "      lExp.push(p.livingExpenses);\n"
           "      nSav.push(p.activeIncome - p.livingExpenses);\n"
           "      sumInc += p.activeIncome;\n"
           "      sumExp += p.livingExpenses;\n"
           "      sRate.push(p.activeIncome > 1e-6 ? 100 * (p.activeIncome - p.livingExpenses) / p.activeIncome : null);\n"
           "    }\n"
           "    var avgSr = sumInc > 1e-6 ? 100 * (sumInc - sumExp) / sumInc : null;\n"
           "    var savDs = [\n"
           "      { label: D.labels.savingsRatePct, data: sRate, type: 'line', yAxisID: 'y-rate', borderColor: '#0f172a', backgroundColor: 'transparent', borderWidth: 2, pointRadius: 2 },\n"
           "      { label: D.labels.activeIncome, data: aInc, backgroundColor: '#0284c7', yAxisID: 'y-amt' },\n"
           "      { label: D.labels.livingExpenses, data: lExp, backgroundColor: '#ef4444', yAxisID: 'y-amt' },\n"
           "      { label: D.labels.activeSavings, data: nSav, backgroundColor: '#10b981', yAxisID: 'y-amt' }\n"
           "    ];\n"
           "    if (avgSr !== null) {\n"
           "      savDs.splice(1, 0, { label: 'Avg Savings Rate (' + avgSr.toFixed(1) + '%)', data: lbls.map(function() { return avgSr; }), type: 'line', yAxisID: 'y-rate', borderColor: 'rgba(15,23,42,0.45)', backgroundColor: 'transparent', borderDash: [5, 4], borderWidth: 1.5, pointRadius: 0 });\n"
           "    }\n"
           "    savChart = new Chart(savCanvas.getContext('2d'), {\n"
           "      type: 'bar',\n"
           "      data: { labels: lbls, datasets: savDs },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false, animation: { duration: 150 },\n"
           "        tooltips: {\n"
           "          mode: 'index', intersect: false,\n"
           "          backgroundColor: 'rgba(15, 23, 42, 0.92)', xPadding: 10, yPadding: 8,\n"
           "          callbacks: {\n"
           "            label: function(item, data) {\n"
           "              var ds = data.datasets[item.datasetIndex];\n"
           "              if (ds.yAxisID === 'y-rate') return ds.label + ': ' + fmtPct(item.yLabel, 1);\n"
           "              return ds.label + ': ' + fmtCur(item.yLabel);\n"
           "            }\n"
           "          }\n"
           "        },\n"
           "        scales: {\n"
           "          yAxes: [\n"
           "            { id: 'y-amt', position: 'left', ticks: { callback: function(v) { return fmtCompactCur(v); } } },\n"
           "            { id: 'y-rate', position: 'right', gridLines: { drawOnChartArea: false }, ticks: { callback: function(v) { return v + '%'; } } }\n"
           "          ]\n"
           "        }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "}\n"
           "function renderFireSection(mc) {\n"
           "  var sumEl = el('fire-summary');\n"
           "  if (sumEl) {\n"
           "    sumEl.innerHTML = '';\n"
           "    var line = document.createElement('div');\n"
           "    line.textContent =\n"
           "      D.labels.fireTarget + ': ' + fmtCur(mc.fireTarget) +\n"
           "      '  |  P50 ' + D.labels.yearsToFi + ': ' + fmtYrs(mc.yearsToFiP50) +\n"
           "      ' (P10: ' + fmtYrs(mc.yearsToFiP10) + ', P90: ' + fmtYrs(mc.yearsToFiP90) + ')' +\n"
           "      '  |  ' + D.labels.probReach + ': ' + fmtPct(mc.probReachFiPct, 1) +\n"
           "      '  |  ' + state.retirementYears.toFixed(0) + 'Y SWR Survival: ' + fmtPct(mc.swrSuccessPct, 1);\n"
           "    sumEl.appendChild(line);\n"
           "  }\n"
           "  var mcCanvas = el('mc-canvas');\n"
           "  if (typeof Chart === 'function' && mcCanvas) {\n"
           "    if (mcChart) { mcChart.destroy(); mcChart = null; }\n"
           "    var yrLbls = mc.years.map(function(y) { return D.labels.yrPrefix + ' ' + y; });\n"
           "    var tgtLine = mc.years.map(function() { return mc.fireTarget > 1e-6 ? mc.fireTarget : null; });\n"
           "    var isLog = (state.mcScale === 'log');\n"
           "    function cleanMc(arr) { return isLog ? arr.map(function(v) { return (typeof v === 'number' && v > 1e-6) ? v : null; }) : arr; }\n"
           "    var fiMarkerPlugin = {\n"
           "      afterDatasetsDraw: function(chart) {\n"
           "        if (!chart || !chart.chartArea || !chart.scales) return;\n"
           "        var fiY = mc.yearsToFiP50;\n"
           "        if (typeof fiY !== 'number' || !isFinite(fiY) || fiY < 0 || fiY > state.horizonYears || !mc.years.length) return;\n"
           "        var xSc = chart.scales['x-axis-0'];\n"
           "        if (!xSc) return;\n"
           "        var loIdx = Math.floor(fiY), hiIdx = Math.min(mc.years.length - 1, loIdx + 1), frac = fiY - loIdx;\n"
           "        var xLo = xSc.getPixelForValue(undefined, loIdx);\n"
           "        var xHi = xSc.getPixelForValue(undefined, hiIdx);\n"
           "        var px = xLo + (xHi - xLo) * frac;\n"
           "        var ca = chart.chartArea, ctx = chart.ctx;\n"
           "        ctx.save();\n"
           "        ctx.setLineDash([4, 3]); ctx.strokeStyle = 'rgba(29, 78, 216, 0.72)'; ctx.lineWidth = 1.6;\n"
           "        ctx.beginPath(); ctx.moveTo(px, ca.top); ctx.lineTo(px, ca.bottom); ctx.stroke();\n"
           "        ctx.setLineDash([]);\n"
           "        var lbl = 'FI P50: ' + fmtYrs(fiY);\n"
           "        ctx.font = 'bold 10px sans-serif';\n"
           "        var tw = ctx.measureText(lbl).width + 10;\n"
           "        var bx = Math.max(ca.left + 2, Math.min(ca.right - tw - 2, px - tw / 2));\n"
           "        ctx.fillStyle = '#1d4ed8';\n"
           "        ctx.fillRect(bx, ca.top + 3, tw, 15);\n"
           "        ctx.fillStyle = '#ffffff'; ctx.textAlign = 'center'; ctx.textBaseline = 'middle';\n"
           "        ctx.fillText(lbl, bx + tw / 2, ca.top + 10.5);\n"
           "        ctx.restore();\n"
           "      }\n"
           "    };\n"
           "    var yAxisCfg = isLog ? {\n"
           "      type: 'logarithmic',\n"
           "      ticks: { callback: function(v) { if (v <= 0) return ''; var lg = Math.log10(v); var p = Math.pow(10, Math.floor(lg)); var d = v / p; return (Math.abs(d - 1) < 0.05 || Math.abs(d - 2) < 0.05 || Math.abs(d - 5) < 0.05) ? fmtCompactCur(v) : ''; } }\n"
           "    } : {\n"
           "      ticks: { callback: function(v) { return fmtCompactCur(v); } }\n"
           "    };\n"
           "    mcChart = new Chart(mcCanvas.getContext('2d'), {\n"
           "      type: 'line',\n"
           "      plugins: [fiMarkerPlugin],\n"
           "      data: {\n"
           "        labels: yrLbls,\n"
           "        datasets: [\n"
           "          { label: 'P90', data: cleanMc(mc.p90), borderColor: 'rgba(22,163,74,0.65)', backgroundColor: 'transparent', borderWidth: 1, borderDash: [4,3], pointRadius: 0, fill: false },\n"
           "          { label: 'P10–P90 Band', data: cleanMc(mc.p10), borderColor: 'rgba(220,38,38,0.65)', backgroundColor: 'rgba(37,99,235,0.12)', borderWidth: 1, borderDash: [4,3], pointRadius: 0, fill: '-1' },\n"
           "          { label: 'P75', data: cleanMc(mc.p75), borderColor: 'rgba(37,99,235,0.35)', backgroundColor: 'transparent', borderWidth: 1, pointRadius: 0, fill: false },\n"
           "          { label: 'P25–P75 Band', data: cleanMc(mc.p25), borderColor: 'rgba(37,99,235,0.35)', backgroundColor: 'rgba(37,99,235,0.22)', borderWidth: 1, pointRadius: 0, fill: '-1' },\n"
           "          { label: 'P50 (Median)', data: cleanMc(mc.p50), borderColor: '#1d4ed8', backgroundColor: 'transparent', borderWidth: 2.8, pointRadius: 2, fill: false },\n"
           "          { label: D.labels.fireTarget, data: cleanMc(tgtLine), borderColor: '#b91c1c', backgroundColor: 'transparent', borderWidth: 2, borderDash: [6,4], pointRadius: 0, fill: false }\n"
           "        ]\n"
           "      },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false, animation: { duration: 120 },\n"
           "        tooltips: { mode: 'index', intersect: false, backgroundColor: 'rgba(15, 23, 42, 0.92)', xPadding: 10, yPadding: 8, callbacks: { label: function(item, data) { return data.datasets[item.datasetIndex].label + ': ' + fmtCur(item.yLabel); } } },\n"
           "        scales: { yAxes: [yAxisCfg] }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "}\n"
           "function renderAll() {\n"
           "  var periods = getActivePeriods();\n"
           "  var totals = computeTotals(periods);\n"
           "  var mc = runJsMonteCarlo();\n"
           "  renderKpis(totals, mc);\n"
           "  renderBridgeSection(periods, totals);\n"
           "  renderSavingsSection(periods);\n"
           "  renderFireSection(mc);\n"
           "}\n"
           "var realBtn = el('btn-real'), nomBtn = el('btn-nom');\n"
           "if (realBtn && nomBtn) {\n"
           "  realBtn.onclick = function() {\n"
           "    if (!D.hasIpca) return;\n"
           "    state.realMode = true;\n"
           "    realBtn.classList.add('active'); nomBtn.classList.remove('active');\n"
           "    syncReportOptions(D.reportId, [{ section: D.optSections.fire, name: D.optNames.adjustIpca, value: true }]);\n"
           "    renderAll();\n"
           "  };\n"
           "  nomBtn.onclick = function() {\n"
           "    state.realMode = false;\n"
           "    nomBtn.classList.add('active'); realBtn.classList.remove('active');\n"
           "    syncReportOptions(D.reportId, [{ section: D.optSections.fire, name: D.optNames.adjustIpca, value: false }]);\n"
           "    renderAll();\n"
           "  };\n"
           "}\n"
           "function bindInput(id, key, optName, isCustomModel) {\n"
           "  var inp = el(id);\n"
           "  if (!inp) return;\n"
           "  inp.onchange = function() {\n"
           "    var val = parseFloat(inp.value);\n"
           "    if (isNaN(val)) return;\n"
           "    state[key] = val;\n"
           "    var ups = [{ section: D.optSections.fire, name: optName, value: val }];\n"
           "    if (isCustomModel) ups.push({ section: D.optSections.fire, name: D.optNames.returnModel, value: 'custom' });\n"
           "    syncReportOptions(D.reportId, ups);\n"
           "    renderAll();\n"
           "  };\n"
           "}\n"
           "bindInput('in-contrib', 'monthlyContrib', D.optNames.overrideContrib, false);\n"
           "bindInput('in-exp', 'monthlyExp', D.optNames.overrideExp, false);\n"
           "bindInput('in-swr', 'swrPct', D.optNames.swrPct, false);\n"
           "bindInput('in-ret', 'realReturnPct', D.optNames.customRet, true);\n"
           "bindInput('in-vol', 'volPct', D.optNames.customVol, true);\n"
           "bindInput('in-horizon', 'horizonYears', D.optNames.horizonYrs, false);\n"
           "bindInput('in-retire', 'retirementYears', D.optNames.retireYrs, false);\n"
           "var mcLinBtn = el('mc-linear'), mcLogBtn = el('mc-log');\n"
           "if (mcLinBtn && mcLogBtn) {\n"
           "  mcLinBtn.onclick = function() { state.mcScale = 'linear'; mcLinBtn.classList.add('active'); mcLogBtn.classList.remove('active'); renderFireSection(runJsMonteCarlo()); };\n"
           "  mcLogBtn.onclick = function() { state.mcScale = 'log'; mcLogBtn.classList.add('active'); mcLinBtn.classList.remove('active'); renderFireSection(runJsMonteCarlo()); };\n"
           "}\n"
           "renderAll();\n"
           "})();\n"))
         (show-bridge? (assoc-ref payload 'showBridge))
         (show-savings? (assoc-ref payload 'showSavings))
         (show-fire? (assoc-ref payload 'showFire))
         (has-ipca? (assoc-ref payload 'hasIpca))
         (def-real? (assoc-ref payload 'defaultRealMode))
         (fire-in (assoc-ref payload 'fireInputs))
         (cal-src (assoc-ref payload 'calibrationSource)))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".nwf-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 18px 0; }\n"
      ".nwf-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".nwf-kpi-card { flex:1 1 180px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".nwf-kpi-lbl { font-size:0.78em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".nwf-kpi-val { font-size:1.22em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".nwf-kpi-sub { font-size:0.80em; color:#475569; }\n"
      ".nwf-prog-track { width:100%; height:5px; background:#e2e8f0; border-radius:3px; overflow:hidden; margin-top:6px; }\n"
      ".nwf-prog-fill { height:5px; border-radius:3px; transition:width 0.2s; }\n"
      ".nwf-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".nwf-hdr { display:flex; flex-wrap:wrap; justify-content:space-between; align-items:center; gap:8px; margin-bottom:10px; }\n"
      ".nwf-title { font-weight:600; font-size:1.03em; color:#0f172a; }\n"
      ".nwf-badge { display:inline-block; margin-left:6px; padding:1px 6px; border-radius:3px; font-size:0.78em; background:#e0f2fe; color:#0369a1; border:1px solid #bae6fd; }\n"
      ".nwf-btn-group { display:inline-flex; border:1px solid #cbd5e1; border-radius:4px; overflow:hidden; background:#ffffff; }\n"
      ".nwf-btn-group button { border:none; border-right:1px solid #cbd5e1; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.84em; cursor:pointer; }\n"
      ".nwf-btn-group button:last-child { border-right:none; }\n"
      ".nwf-btn-group button.active { background:#1d4ed8; color:#ffffff; font-weight:600; }\n"
      ".nwf-two-col { display:flex; flex-wrap:wrap; gap:14px; margin-bottom:10px; }\n"
      ".nwf-col { flex:1 1 360px; min-width:280px; background:#ffffff; border:1px solid #e5e7eb; border-radius:4px; padding:8px; }\n"
      ".nwf-tbl { width:100%; border-collapse:collapse; font-size:0.85em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".nwf-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".nwf-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".nwf-tbl th.nwf-num, .nwf-tbl td.nwf-num { text-align:right; white-space:nowrap; }\n"
      ".nwf-total-row td { font-weight:600; background:#f1f5f9; border-top:2px solid #cbd5e1; }\n"
      ".nwf-fire-ctrls { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; padding:8px 10px; }\n"
      ".nwf-ctrl { display:inline-flex; flex-direction:column; font-size:0.80em; color:#334155; gap:2px; }\n"
      ".nwf-ctrl input { width:105px; padding:3px 6px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; background:#ffffff; }\n"
      ".nwf-fire-summary { font-size:0.88em; color:#0f172a; background:#eff6ff; border:1px solid #bfdbfe; border-radius:4px; padding:7px 10px; margin-bottom:10px; font-weight:500; }\n"
      ".nwf-pos { color:#15803d; }\n"
      ".nwf-neg { color:#b91c1c; }\n"
      "</style>\n"
      "<div class='nwf-wrap' id='" wid "-wrap' style='width:" width-css ";'>\n"
      "  <div class='nwf-kpi-grid' id='" wid "-kpis'></div>\n"
      (if show-bridge?
          (string-append
           "  <div class='nwf-card'>\n"
           "    <div class='nwf-hdr'>\n"
           "      <div class='nwf-title'>" (gnc:html-string-sanitize (G_ "Net Worth Bridge"))
           " <span class='nwf-badge' id='" wid "-mode-label'>"
           (gnc:html-string-sanitize (if (and has-ipca? def-real?) (G_ "Real (IPCA)") (G_ "Nominal")))
           "</span></div>\n"
           (if has-ipca?
               (string-append
                "      <div class='nwf-btn-group'>\n"
                "        <button type='button' id='" wid "-btn-real'"
                (if def-real? " class='active'" "") ">" (gnc:html-string-sanitize (G_ "Real (IPCA)")) "</button>\n"
                "        <button type='button' id='" wid "-btn-nom'"
                (if (not def-real?) " class='active'" "") ">" (gnc:html-string-sanitize (G_ "Nominal")) "</button>\n"
                "      </div>\n")
               "")
           "    </div>\n"
           "    <div class='nwf-two-col'>\n"
           "      <div class='nwf-col'><div style='position:relative;height:" (number->string chart-px) "px;'><canvas id='" wid "-wf-canvas'></canvas></div></div>\n"
           "      <div class='nwf-col'><div style='position:relative;height:" (number->string chart-px) "px;'><canvas id='" wid "-per-canvas'></canvas></div></div>\n"
           "    </div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-bridge-table'></div>\n"
           "  </div>\n")
          "")
      (if show-savings?
          (string-append
           "  <div class='nwf-card'>\n"
           "    <div class='nwf-hdr'>\n"
           "      <div class='nwf-title'>" (gnc:html-string-sanitize (G_ "Active Income, Living Expenses & Savings Rate")) "</div>\n"
           "    </div>\n"
           "    <div style='position:relative;height:" (number->string (max 240 (quotient (* chart-px 4) 5))) "px;'><canvas id='" wid "-sav-canvas'></canvas></div>\n"
           "  </div>\n")
          "")
      (if show-fire?
          (string-append
           "  <div class='nwf-card'>\n"
           "    <div class='nwf-hdr'>\n"
           "      <div class='nwf-title'>" (gnc:html-string-sanitize (G_ "FIRE & Monte Carlo Projection"))
           " <span class='nwf-badge'>" (gnc:html-string-sanitize (or cal-src "")) "</span></div>\n"
           "      <div class='nwf-btn-group'>\n"
           "        <button type='button' id='" wid "-mc-linear' class='active'>" (gnc:html-string-sanitize (G_ "Linear")) "</button>\n"
           "        <button type='button' id='" wid "-mc-log'>" (gnc:html-string-sanitize (G_ "Log")) "</button>\n"
           "      </div>\n"
           "    </div>\n"
           "    <div class='nwf-fire-ctrls'>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Monthly Contrib"))
           "<input type='number' step='any' id='" wid "-in-contrib' value='" (format #f "~,2f" (assoc-ref fire-in 'monthlyContrib)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Monthly Expenses"))
           "<input type='number' min='0' step='any' id='" wid "-in-exp' value='" (format #f "~,2f" (assoc-ref fire-in 'monthlyExp)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "SWR (% real)"))
           "<input type='number' min='0.5' max='15' step='0.25' id='" wid "-in-swr' value='" (format #f "~,2f" (assoc-ref fire-in 'swrPct)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Real Return (% p.a.)"))
           "<input type='number' min='-15' max='30' step='0.25' id='" wid "-in-ret' value='" (format #f "~,2f" (assoc-ref fire-in 'realReturnPct)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Volatility (% p.a.)"))
           "<input type='number' min='0' max='60' step='0.5' id='" wid "-in-vol' value='" (format #f "~,2f" (assoc-ref fire-in 'volPct)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Horizon (Yrs)"))
           "<input type='number' min='1' max='50' step='1' id='" wid "-in-horizon' value='" (format #f "~,0f" (assoc-ref fire-in 'horizonYears)) "' /></label>\n"
           "      <label class='nwf-ctrl'>" (gnc:html-string-sanitize (G_ "Retirement (Yrs)"))
           "<input type='number' min='5' max='60' step='5' id='" wid "-in-retire' value='" (format #f "~,0f" (assoc-ref fire-in 'retirementYears)) "' /></label>\n"
           "    </div>\n"
           "    <div class='nwf-fire-summary' id='" wid "-fire-summary'></div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;'><canvas id='" wid "-mc-canvas'></canvas></div>\n"
           "  </div>\n")
          "")
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (net-worth-fire-renderer report-obj export-type)
  (define (get-option section name)
    (gnc-optiondb-lookup-value (gnc:report-options report-obj) section name))

  (gnc:report-starting reportname)
  (let* ((to-date-t64 (gnc:time64-end-day-time
                       (gnc:date-option-absolute-time
                        (get-option gnc:pagename-general optname-to-date))))
         (from-date-t64 (gnc:time64-start-day-time
                         (gnc:date-option-absolute-time
                          (get-option gnc:pagename-general optname-from-date))))
         (interval (get-option gnc:pagename-general optname-stepsize))
         (report-currency (get-option gnc:pagename-general optname-report-currency))
         (price-source (get-option gnc:pagename-general optname-price-source))
         (report-title (get-option gnc:pagename-general gnc:optname-reportname))
         (report-id (and report-obj (gnc:report-id report-obj)))

         (nw-accounts (or (get-option gnc:pagename-accounts optname-nw-accounts) '()))
         (inv-income-accts (or (get-option gnc:pagename-accounts optname-inv-income-accounts) '()))
         (inv-fee-accts (or (get-option gnc:pagename-accounts optname-inv-fee-accounts) '()))

         (adjust-ipca? (get-option pagename-fire optname-adjust-ipca))
         (swr-pct (get-option pagename-fire optname-swr-pct))
         (horizon-years (get-option pagename-fire optname-horizon-years))
         (retirement-years (get-option pagename-fire optname-retirement-years))
         (override-exp (get-option pagename-fire optname-override-monthly-exp))
         (override-contrib (get-option pagename-fire optname-override-monthly-contrib))
         (return-model (get-option pagename-fire optname-return-model))
         (custom-real-ret (get-option pagename-fire optname-custom-real-ret))
         (custom-vol (get-option pagename-fire optname-custom-vol))
         (fallback-inflation (get-option pagename-fire optname-fallback-inflation))

         (show-bridge? (get-option gnc:pagename-display optname-show-bridge))
         (show-savings? (get-option gnc:pagename-display optname-show-savings))
         (show-fire? (get-option gnc:pagename-display optname-show-fire))
         (width (get-option gnc:pagename-display optname-plot-width))
         (height (get-option gnc:pagename-display optname-plot-height))

         (root (gnc-get-current-root-account))
         (document (gnc:make-html-document)))

    (cond
     ((null? nw-accounts)
      (gnc:html-document-add-object!
       document
       (gnc:html-make-no-account-warning (gnc:html-string-sanitize report-title) report-id)))

     ((<= to-date-t64 from-date-t64)
      (gnc:html-document-add-object!
       document
       (gnc:html-make-generic-warning
        (gnc:html-string-sanitize report-title) report-id
        (G_ "Invalid dates")
        (G_ "Start date must be earlier than End date."))))

     (else
      (let* ((iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
             (raw-dates
              (dedupe-sorted-numbers
               (map gnc:time64-end-day-time
                    (gnc:make-date-list
                     (time64-midday from-date-t64)
                     (time64-midday to-date-t64)
                     (gnc:deltasym-to-delta interval)))))
             (dates-list
              (cond
               ((null? raw-dates) (list (gnc:time64-end-day-time from-date-t64) to-date-t64))
               ((< (last raw-dates) to-date-t64) (append raw-dates (list to-date-t64)))
               (else raw-dates)))
             (dates-list
              (if (< (length dates-list) 2)
                  (list (gnc:time64-end-day-time from-date-t64) to-date-t64)
                  dates-list))
             (dates-vec (list->vector dates-list))
             (num-dates (length dates-list))
             (num-periods (- num-dates 1))
             (date-isos (map (cut gnc-print-time64 <> iso-fmt) dates-list))
             (commodity-list
              (gnc:accounts-get-commodities
               (if (and root (not (null? root))) (gnc-account-get-descendants root) nw-accounts)
               report-currency))
             (exchange-fn
              (gnc:case-exchange-time-fn
               price-source report-currency commodity-list to-date-t64 5 15)))

        (gnc:report-percent-done 20)
        ;; 1. Net Worth valuation at each evaluation date (Asset + negative Liability)
        (let* ((nw-series-per-acct
                (map (lambda (acc)
                       (let ((bals (gnc:account-get-balances-at-dates acc dates-list)))
                         (map (lambda (bal d)
                                (exact->inexact
                                 (gnc:gnc-monetary-amount
                                  (exchange-fn bal report-currency d))))
                              bals dates-list)))
                     nw-accounts))
               (nw-series
                (if (null? nw-series-per-acct)
                    (make-list num-dates 0.0)
                    (apply map + nw-series-per-acct)))
               (nw-vec (list->vector nw-series))
               (nw-set (make-acct-set nw-accounts))
               (inv-inc-set (make-acct-set inv-income-accts))
               (inv-fee-set (make-acct-set inv-fee-accts))
               (seen-txns (make-hash-table))
               (act-inc-vec (make-vector num-periods 0.0))
               (liv-exp-vec (make-vector num-periods 0.0))
               (oth-ext-vec (make-vector num-periods 0.0))
               (inv-inc-vec (make-vector num-periods 0.0))
               (inv-fee-vec (make-vector num-periods 0.0))
               (t0 (car dates-list))
               (tn (last dates-list)))

          (gnc:report-percent-done 45)
          ;; 2. Scan transactions touching Net Worth accounts in (t0, tn]
          (for-each
           (lambda (acc)
             (for-each
              (lambda (split)
                (let* ((trans (xaccSplitGetParent split))
                       (tx-date (xaccTransGetDate trans)))
                  (unless (or (hash-ref seen-txns trans)
                              (xaccTransGetIsClosingTxn trans)
                              (<= tx-date t0)
                              (> tx-date tn))
                    (hash-set! seen-txns trans #t)
                    (let ((p-idx (find-period-index tx-date dates-vec num-periods)))
                      (when p-idx
                        (let* ((trans-curr (xaccTransGetCurrency trans))
                               (cf-date (gnc:time64-end-day-time tx-date))
                               (splits (xaccTransGetSplitList trans))
                               (conv
                                (lambda (raw-num)
                                  (exact->inexact
                                   (gnc:gnc-monetary-amount
                                    (exchange-fn
                                     (gnc:make-gnc-monetary trans-curr raw-num)
                                     report-currency cf-date))))))
                          (let loop ((rest splits)
                                     (has-real-nw? #f)
                                     (v-nw-real 0)
                                     (v-nw-zero 0)
                                     (raw-act-inc 0)
                                     (raw-liv-exp 0)
                                     (raw-inv-inc 0)
                                     (raw-inv-fee 0)
                                     (raw-oth-ext 0))
                            (if (null? rest)
                                (when (and has-real-nw? (not (zero? v-nw-real)))
                                  ;; Deduct zero-share lot-gain offsets so realized gains are never double-counted
                                  (let* ((adj-inv-inc raw-inv-inc)
                                         (adj-act-inc raw-act-inc)
                                         (adj-oth-ext raw-oth-ext))
                                    (when (not (zero? v-nw-zero))
                                      (cond
                                       ((not (zero? raw-inv-inc))
                                        (set! adj-inv-inc (- adj-inv-inc v-nw-zero)))
                                       ((not (zero? raw-act-inc))
                                        (set! adj-act-inc (- adj-act-inc v-nw-zero)))
                                       (else
                                        (set! adj-oth-ext (- adj-oth-ext v-nw-zero)))))
                                    (vector-set! act-inc-vec p-idx (+ (vector-ref act-inc-vec p-idx) (conv adj-act-inc)))
                                    (vector-set! liv-exp-vec p-idx (+ (vector-ref liv-exp-vec p-idx) (conv raw-liv-exp)))
                                    (vector-set! inv-inc-vec p-idx (+ (vector-ref inv-inc-vec p-idx) (conv adj-inv-inc)))
                                    (vector-set! inv-fee-vec p-idx (+ (vector-ref inv-fee-vec p-idx) (conv raw-inv-fee)))
                                    (vector-set! oth-ext-vec p-idx (+ (vector-ref oth-ext-vec p-idx) (conv adj-oth-ext)))))
                                (let* ((s (car rest))
                                       (sa (xaccSplitGetAccount s))
                                       (sv (xaccSplitGetValue s)))
                                  (cond
                                   ((null? sa)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc raw-liv-exp raw-inv-inc raw-inv-fee raw-oth-ext))
                                   ((hash-ref nw-set sa)
                                    (if (zero? (xaccSplitGetAmount s))
                                        (loop (cdr rest) has-real-nw? v-nw-real (+ v-nw-zero sv)
                                              raw-act-inc raw-liv-exp raw-inv-inc raw-inv-fee raw-oth-ext)
                                        (loop (cdr rest) #t (+ v-nw-real sv) v-nw-zero
                                              raw-act-inc raw-liv-exp raw-inv-inc raw-inv-fee raw-oth-ext)))
                                   ((eqv? (xaccAccountGetType sa) ACCT-TYPE-TRADING)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc raw-liv-exp raw-inv-inc raw-inv-fee raw-oth-ext))
                                   ((hash-ref inv-inc-set sa)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc raw-liv-exp (- raw-inv-inc sv) raw-inv-fee raw-oth-ext))
                                   ((hash-ref inv-fee-set sa)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc raw-liv-exp raw-inv-inc (+ raw-inv-fee sv) raw-oth-ext))
                                   ((eqv? (xaccAccountGetType sa) ACCT-TYPE-INCOME)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          (- raw-act-inc sv) raw-liv-exp raw-inv-inc raw-inv-fee raw-oth-ext))
                                   ((eqv? (xaccAccountGetType sa) ACCT-TYPE-EXPENSE)
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc (+ raw-liv-exp sv) raw-inv-inc raw-inv-fee raw-oth-ext))
                                   (else
                                    (loop (cdr rest) has-real-nw? v-nw-real v-nw-zero
                                          raw-act-inc raw-liv-exp raw-inv-inc raw-inv-fee (- raw-oth-ext sv)))))))))))))
              (xaccAccountGetSplits acc)))
           nw-accounts)

          (gnc:report-percent-done 70)
          ;; 3. Build nominal & IPCA-adjusted periods, calibrate portfolio, run FIRE & Monte Carlo
          (let* ((nominal-periods
                  (map (lambda (p)
                         (let* ((s-nw (vector-ref nw-vec p))
                                (e-nw (vector-ref nw-vec (1+ p)))
                                (act-inc (vector-ref act-inc-vec p))
                                (liv-exp (vector-ref liv-exp-vec p))
                                (oth-ext (vector-ref oth-ext-vec p))
                                (net-sav (+ (- act-inc liv-exp) oth-ext))
                                (inv-inc (vector-ref inv-inc-vec p))
                                (inv-fee (vector-ref inv-fee-vec p))
                                (mkt-gain (- (- e-nw s-nw)
                                             (- (+ net-sav inv-inc) inv-fee))))
                           `((startDate . ,(list-ref date-isos p))
                             (endDate . ,(list-ref date-isos (1+ p)))
                             (startNw . ,s-nw)
                             (endNw . ,e-nw)
                             (activeIncome . ,act-inc)
                             (livingExpenses . ,liv-exp)
                             (otherExternal . ,oth-ext)
                             (netSavings . ,net-sav)
                             (invIncome . ,inv-inc)
                             (invFees . ,inv-fee)
                             (marketGain . ,mkt-gain))))
                       (iota num-periods)))
                 (cache-dir (gnc:benchmark-cache-dir))
                 (ipca-path (string-append cache-dir "/IPCA.csv"))
                 (ipca-meta (gnc:read-benchmark-cache-meta ipca-path))
                 (ipca-rows (or (assoc-ref ipca-meta 'rows) '()))
                 (ipca-series (gnc:compute-ipca-return-series ipca-rows date-isos))
                 (has-ipca? (and (list? ipca-series) (= (length ipca-series) num-dates)))
                 (real-periods
                  (if has-ipca?
                      (gnc:compute-real-bridge-periods nominal-periods ipca-series)
                      nominal-periods))
                 (real-nw-series
                  (if has-ipca?
                      (gnc:deflate-monetary-series nw-series ipca-series)
                      nw-series))
                 (use-real? (and adjust-ipca? has-ipca?))
                 (active-periods (if use-real? real-periods nominal-periods))
                 (current-nw (last nw-series))
                 (trailing (compute-trailing-12m-averages active-periods dates-list))
                 (auto-exp (max 0.0 (assoc-ref trailing 'avgMonthlyExp)))
                 (auto-contrib (assoc-ref trailing 'avgMonthlySavings))
                 (eff-exp (if (> override-exp 1e-6) (exact->inexact override-exp) auto-exp))
                 (eff-contrib (if (> (abs override-contrib) 1e-6) (exact->inexact override-contrib) auto-contrib))
                 (auto-cal (and (eq? return-model 'portfolio-macro)
                                (try-calibrate-portfolio
                                 root nw-accounts dates-list report-currency
                                 exchange-fn ipca-rows fallback-inflation)))
                 (eff-real-ret (if auto-cal
                                   (assoc-ref auto-cal 'realReturnPct)
                                   (exact->inexact custom-real-ret)))
                 (eff-vol (if auto-cal
                              (assoc-ref auto-cal 'annVolPct)
                              (exact->inexact custom-vol)))
                 (cal-src (if auto-cal
                              (assoc-ref auto-cal 'source)
                              (G_ "Custom real return & volatility inputs")))
                 (fire-metrics
                  (gnc:estimate-fire-metrics
                   current-nw
                   eff-exp
                   (assoc-ref trailing 'avgMonthlyIncome)
                   eff-contrib
                   (assoc-ref trailing 'avgMonthlyInvInc)
                   swr-pct eff-real-ret horizon-years))
                 (mc-res
                  (gnc:run-fire-monte-carlo
                   current-nw eff-contrib (assoc-ref fire-metrics 'fireTarget)
                   eff-real-ret eff-vol horizon-years swr-pct retirement-years
                   500 42))
                 (curr-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
                 (today-iso (gnc-print-time64 (gnc:get-today) iso-fmt))
                 (ipca-needs-fetch?
                  (and (string=? curr-iso "BRL")
                       (gnc:benchmark-needs-fetch?
                        (assoc-ref ipca-meta 'fetchedStart)
                        (assoc-ref ipca-meta 'fetchedEnd)
                        (car date-isos) (last date-isos) today-iso))))

            ;; One-click IPCA cache update banner for BRL reports when IPCA is missing or stale
            (when (and (not (eq? export-type 'csv))
                       ipca-needs-fetch?)
              (let* ((fetch-url
                      (gnc:make-report-action-anchor
                       report-obj
                       (lambda ()
                         (let ((msg (gnc:run-benchmark-fetch
                                     cache-dir (car date-isos) (last date-isos) '("IPCA")
                                     #:target-currency "BRL")))
                           (hashv-set! *ipca-fetch-status* report-id msg)))))
                     (last-msg (and report-id (hashv-ref *ipca-fetch-status* report-id))))
                (gnc:html-document-add-object!
                 document
                 (gnc:make-html-text
                  (string-append
                   "<p style='margin:6px 0 10px 0;padding:8px 12px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;font-size:0.88em;'>"
                   (gnc:html-string-sanitize
                    (G_ "IPCA (BCB series 433) benchmark cache is missing or out of date for this period. "))
                   "<a href='" fetch-url "' style='font-weight:600;color:#1d4ed8;'>"
                   (gnc:html-string-sanitize (G_ "Fetch / Update IPCA (BCB)")) "</a>"
                   (if last-msg
                       (string-append " — " (gnc:html-string-sanitize last-msg))
                       "")
                   "</p>")))))

            (let ((payload
                   `((reportId . ,report-id)
                     (currencyIso . ,curr-iso)
                     (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
                     (currentNwNominal . ,current-nw)
                     (hasIpca . ,(if has-ipca? #t #f))
                     (defaultRealMode . ,(if use-real? #t #f))
                     (showBridge . ,(if show-bridge? #t #f))
                     (showSavings . ,(if show-savings? #t #f))
                     (showFire . ,(if show-fire? #t #f))
                     (calibrationSource . ,cal-src)
                     (calibration . ,(or auto-cal '((realReturnPct . #f))))
                     (nominalPeriods . ,(list->vector nominal-periods))
                     (realPeriods . ,(list->vector real-periods))
                     (nominalNwSeries . ,(list->vector nw-series))
                     (realNwSeries . ,(list->vector real-nw-series))
                     (dateLabels . ,(list->vector date-isos))
                     (trailing12m . ,trailing)
                     (fireInputs . ((swrPct . ,(exact->inexact swr-pct))
                                    (horizonYears . ,(exact->inexact horizon-years))
                                    (retirementYears . ,(exact->inexact retirement-years))
                                    (monthlyExp . ,eff-exp)
                                    (monthlyContrib . ,eff-contrib)
                                    (realReturnPct . ,eff-real-ret)
                                    (volPct . ,eff-vol)))
                     (fireMetrics . ,fire-metrics)
                     (monteCarlo . ,mc-res)
                     (optSections . ((fire . ,pagename-fire)))
                     (optNames . ((adjustIpca . ,optname-adjust-ipca)
                                  (swrPct . ,optname-swr-pct)
                                  (horizonYrs . ,optname-horizon-years)
                                  (retireYrs . ,optname-retirement-years)
                                  (overrideExp . ,optname-override-monthly-exp)
                                  (overrideContrib . ,optname-override-monthly-contrib)
                                  (returnModel . ,optname-return-model)
                                  (customRet . ,optname-custom-real-ret)
                                  (customVol . ,optname-custom-vol)))
                     (labels . ((realBadge . ,(G_ "Real (IPCA)"))
                                (nominalBadge . ,(G_ "Nominal"))
                                (waterfallTitle . ,(G_ "Net Worth Bridge"))
                                (period . ,(G_ "Period End"))
                                (startNw . ,(G_ "Start NW"))
                                (netSavings . ,(G_ "Net Savings"))
                                (invIncome . ,(G_ "Inv. Income"))
                                (invFees . ,(G_ "Taxes & Fees"))
                                (marketGain . ,(G_ "Market Gain"))
                                (endNw . ,(G_ "End NW"))
                                (total . ,(G_ "Total"))
                                (activeIncome . ,(G_ "Active Income"))
                                (livingExpenses . ,(G_ "Living Expenses"))
                                (activeSavings . ,(G_ "Active Savings"))
                                (savingsRatePct . ,(G_ "Savings Rate (%)"))
                                (kpiCurrentNw . ,(G_ "Current Net Worth"))
                                (kpiStart . ,(G_ "Start"))
                                (kpiNetChange . ,(G_ "Period Change"))
                                (savingsShort . ,(G_ "Savings"))
                                (marketShort . ,(G_ "Market"))
                                (kpiSavingsRate . ,(G_ "Savings Rate (12M)"))
                                (kpiAvgExp . ,(G_ "Avg Expense"))
                                (kpiFireProgress . ,(G_ "FIRE Progress"))
                                (kpiTarget . ,(G_ "Target"))
                                (passiveShort . ,(G_ "Passive"))
                                (kpiYearsToFi . ,(G_ "Median Years to FI"))
                                (fireTarget . ,(G_ "FIRE Target"))
                                (yearsToFi . ,(G_ "Years to FI"))
                                (probReach . ,(G_ "Reach Prob."))
                                (notReached . ,(G_ "Not reached"))
                                (yearsUnit . ,(G_ "yrs"))
                                (yrPrefix . ,(G_ "Yr")))))))

              (gnc:html-document-add-object!
               document
               (build-net-worth-fire-widget
                (symbol->string (gensym "nwf"))
                report-title report-currency width height payload))

              (when (eq? export-type 'csv)
                (let* ((bridge-hdr
                        (list (G_ "Period Start") (G_ "Period End")
                              (G_ "Start NW") (G_ "Active Income")
                              (G_ "Living Expenses") (G_ "Other External")
                              (G_ "Net Savings") (G_ "Inv. Income")
                              (G_ "Taxes & Fees") (G_ "Market Gain")
                              (G_ "End NW")))
                       (bridge-rows
                        (map (lambda (p)
                               (list (assoc-ref p 'startDate)
                                     (assoc-ref p 'endDate)
                                     (assoc-ref p 'startNw)
                                     (assoc-ref p 'activeIncome)
                                     (assoc-ref p 'livingExpenses)
                                     (assoc-ref p 'otherExternal)
                                     (assoc-ref p 'netSavings)
                                     (assoc-ref p 'invIncome)
                                     (assoc-ref p 'invFees)
                                     (assoc-ref p 'marketGain)
                                     (assoc-ref p 'endNw)))
                             active-periods))
                       (fire-rows
                        (list
                         '()
                         (list (G_ "FIRE Summary") (G_ "Value"))
                         (list (G_ "Current Net Worth") current-nw)
                         (list (G_ "Monthly Living Expenses") eff-exp)
                         (list (G_ "Monthly Contribution") eff-contrib)
                         (list (G_ "FIRE Target") (assoc-ref fire-metrics 'fireTarget))
                         (list (G_ "Coast FIRE Target") (assoc-ref fire-metrics 'coastFireTarget))
                         (list (G_ "SWR Coverage (%)") (assoc-ref fire-metrics 'swrCoveragePct))
                         (list (G_ "Passive Income Coverage (%)") (assoc-ref fire-metrics 'passiveCoveragePct))
                         (list (G_ "Monte Carlo P50 Years to FI") (or (assoc-ref mc-res 'yearsToFiP50) ""))
                         (list (G_ "SWR Survival Rate (%)") (assoc-ref mc-res 'swrSuccessPct))))
                       (mc-hdr
                        (list '()
                              (list (G_ "Year") "P10" "P25" "P50" "P75" "P90" (G_ "FIRE Target"))))
                       (mc-yrs (vector->list (assoc-ref mc-res 'years)))
                       (mc-p10 (vector->list (assoc-ref mc-res 'p10)))
                       (mc-p25 (vector->list (assoc-ref mc-res 'p25)))
                       (mc-p50 (vector->list (assoc-ref mc-res 'p50)))
                       (mc-p75 (vector->list (assoc-ref mc-res 'p75)))
                       (mc-p90 (vector->list (assoc-ref mc-res 'p90)))
                       (mc-rows
                        (map (lambda (y v10 v25 v50 v75 v90)
                               (list y v10 v25 v50 v75 v90 (assoc-ref fire-metrics 'fireTarget)))
                             mc-yrs mc-p10 mc-p25 mc-p50 mc-p75 mc-p90)))
                  (gnc:html-document-set-export-string
                   document
                   (gnc:lists->csv
                    (append (list bridge-hdr) bridge-rows fire-rows mc-hdr mc-rows)))))))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid net-worth-fire-uuid
 'menu-path (list gnc:menuname-investments)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (net-worth-fire-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (net-worth-fire-renderer report-obj #f)))
