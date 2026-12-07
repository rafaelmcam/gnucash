;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; asset-allocation.scm : Target vs actual asset allocation
;; report with recursive account tree roll-up and historical chart.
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

(define-module (gnucash reports standard asset-allocation))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-9))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))

(export asset-allocation-uuid)

(define asset-allocation-uuid "4e9a1c7d3b2f48e6a501c9d2b7f4831a")

(define reportname (N_ "Asset Allocation"))
(define menuname (N_ "Asset Allocation"))
(define menutip
  (N_ "Compare target vs actual asset allocation across accounts and over time"))

(define pagename-allocation (N_ "Allocation"))
(define optname-target-allocations (N_ "Target Allocations"))
(define optname-levels (N_ "Levels of Subaccounts"))
(define optname-contribution-cash (N_ "Contribution Cash Amount"))
(define optname-contribution-strategy (N_ "Contribution Strategy"))
(define optname-contribution-target-source (N_ "Contribution Target Source"))
(define optname-alloc-target-source (N_ "Allocation Table Target Source"))
(define optname-contribution-min-order (N_ "Contribution Minimum Order"))
(define optname-band-abs-pp (N_ "Rebalance Band (% pts)"))
(define optname-band-rel-pct (N_ "Rebalance Band (% of Target)"))

(define pagename-macro-classes (N_ "Macro Classes"))
(define optname-macro-classes (N_ "Macro Classes"))

(define pagename-optimization (N_ "Optimization"))
(define optname-show-optimization (N_ "Show macro class optimization"))
(define optname-show-contribution (N_ "Show contribution allocator"))
(define optname-opt-min-weight (N_ "Minimum Weight per Macro Class (%)"))
(define optname-opt-max-weight (N_ "Maximum Weight per Macro Class (%)"))
(define optname-opt-fallback-rf (N_ "Fallback Risk-Free Rate (% p.a.)"))
(define optname-opt-cov-estimator (N_ "Covariance estimator"))
(define optname-opt-bl-view-weight (N_ "Black-Litterman Historical Weight (%)"))
(define optname-opt-history-lookback (N_ "History Lookback"))
(define optname-opt-proxy-brl-cdi (N_ "Proxy BRL cash/fixed accounts with CDI"))
(define optname-opt-hidden-chart-macros (N_ "Hidden Chart Macro Classes"))
(define optname-opt-selected-frontier (N_ "Selected Frontier Point"))

(define *cdi-fetch-status* (make-hash-table))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-stepsize (N_ "Step Size"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))

(define optname-fullname (N_ "Show long account names"))
(define optname-show-pie-chart (N_ "Show allocation pie chart"))
(define optname-show-time-chart (N_ "Show allocation over time chart"))
(define optname-show-drift-series (N_ "Show historical drift / tracking error"))
(define optname-show-table (N_ "Show table"))
(define optname-chart-filter-mode (N_ "Chart Account Filter"))
(define optname-chart-top-n (N_ "Maximum Accounts in Charts"))
(define optname-chart-min-pct (N_ "Minimum Allocation in Charts (%)"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))
(define optname-line-width (N_ "Line Width"))
(define opthelp-line-width (N_ "Set line width in pixels."))
(define optname-y-grid (N_ "Grid"))

(define-record-type <alloc-node>
  (make-alloc-node acct depth direct has-direct? effective has-target? universe-accts
                   val-series actual-pct-series
                   target-val actual-val diff-val
                   actual-pct diff-pct-pts rel-diff-pct)
  alloc-node?
  (acct node-acct)
  (depth node-depth)
  (direct node-direct)
  (has-direct? node-has-direct?)
  (effective node-effective)
  (has-target? node-has-target?)
  (universe-accts node-universe-accts)
  (val-series node-val-series set-node-val-series!)
  (actual-pct-series node-actual-pct-series set-node-actual-pct-series!)
  (target-val node-target-val set-node-target-val!)
  (actual-val node-actual-val set-node-actual-val!)
  (diff-val node-diff-val set-node-diff-val!)
  (actual-pct node-actual-pct set-node-actual-pct!)
  (diff-pct-pts node-diff-pct-pts set-node-diff-pct-pts!)
  (rel-diff-pct node-rel-diff-pct set-node-rel-diff-pct!))

(define-record-type <macro-node>
  (make-macro-node name explicit-target opt-min opt-max
                   accounts-sum accounts-has-target? effective has-target?
                   assigned-accts universe-accts
                   val-series actual-pct-series
                   target-val actual-val diff-val
                   actual-pct diff-pct-pts rel-diff-pct)
  macro-node?
  (name macro-name)
  (explicit-target macro-explicit-target)
  (opt-min macro-opt-min)
  (opt-max macro-opt-max)
  (accounts-sum macro-accounts-sum)
  (accounts-has-target? macro-accounts-has-target?)
  (effective macro-effective)
  (has-target? macro-has-target?)
  (assigned-accts macro-assigned-accts)
  (universe-accts macro-universe-accts)
  (val-series macro-val-series set-macro-val-series!)
  (actual-pct-series macro-actual-pct-series set-macro-actual-pct-series!)
  (target-val macro-target-val set-macro-target-val!)
  (actual-val macro-actual-val set-macro-actual-val!)
  (diff-val macro-diff-val set-macro-diff-val!)
  (actual-pct macro-actual-pct set-macro-actual-pct!)
  (diff-pct-pts macro-diff-pct-pts set-macro-diff-pct-pts!)
  (rel-diff-pct macro-rel-diff-pct set-macro-rel-diff-pct!))

(define (options-generator)
  (let ((options (gnc-new-optiondb)))

    ;; Allocation tab (default)
    (gnc-register-account-allocation-option options
      pagename-allocation optname-target-allocations
      "a"
      (N_ "Assign each targeted account to a Macro Class and optionally specify sub-allocations within that Macro Class (must sum <= macro class target). Standalone targets outside Macro Classes are not allowed.")
      "")

    (gnc:options-add-account-levels!
     options pagename-allocation optname-levels "b"
     (N_ "Maximum number of levels in the account tree displayed in the over-time chart (the pie chart supports recursive drill-down and the table always shows all accounts).")
     'all)

    (gnc-register-number-range-option options
      pagename-allocation optname-contribution-cash
      "c" (N_ "Cash amount to allocate across macro classes (can also be edited live in the report).")
      0.0 0.0 10E9 0.01)

    (gnc-register-multichoice-option options
      pagename-allocation optname-contribution-strategy
      "d" (N_ "Strategy used to allocate buy-only cash inflows toward macro class targets.")
      "waterfill-relative"
      (list
       (vector 'waterfill-relative (G_ "Relative Water-Filling (Equalize Funding Ratio)"))
       (vector 'waterfill-l2 (G_ "Absolute Water-Filling (Min % pts Error)"))
       (vector 'min-active-risk (G_ "Min Active Risk (Covariance-Weighted)"))
       (vector 'proportional (G_ "Proportional to Target Deficit"))))

    (gnc-register-multichoice-option options
      pagename-allocation optname-contribution-target-source
      "d0" (N_ "Target weights used by the Contribution Planner (configured targets or an optimization strategy).")
      "configured"
      (list
       (vector 'configured (G_ "Configured Targets"))
       (vector 'min-variance (G_ "Min Variance"))
       (vector 'max-sharpe (G_ "Max Sharpe"))
       (vector 'risk-parity (G_ "Risk Parity"))
       (vector 'hrp (G_ "Hierarchical Risk Parity (HRP)"))
       (vector 'max-div (G_ "Max Diversification"))
       (vector 'black-litterman (G_ "Black-Litterman"))
       (vector 'equal-weight (G_ "Equal Weight (1/N)"))
       (vector 'frontier-point (G_ "Selected Frontier"))))

    (gnc-register-multichoice-option options
      pagename-allocation optname-alloc-target-source
      "d0b" (N_ "Target weights displayed in the Macro Class & Component Account Allocations table (configured targets or an optimization strategy).")
      "configured"
      (list
       (vector 'configured (G_ "Configured Targets"))
       (vector 'min-variance (G_ "Min Variance"))
       (vector 'max-sharpe (G_ "Max Sharpe"))
       (vector 'risk-parity (G_ "Risk Parity"))
       (vector 'hrp (G_ "Hierarchical Risk Parity (HRP)"))
       (vector 'max-div (G_ "Max Diversification"))
       (vector 'black-litterman (G_ "Black-Litterman"))
       (vector 'equal-weight (G_ "Equal Weight (1/N)"))
       (vector 'frontier-point (G_ "Selected Frontier"))))

    (gnc-register-number-range-option options
      pagename-allocation optname-contribution-min-order
      "d1" (N_ "Minimum order amount per buy allocation; smaller orders are pruned and consolidated into the most underweight classes.")
      0.0 0.0 10E9 0.01)

    (gnc-register-number-range-option options
      pagename-allocation optname-band-abs-pp
      "e" (N_ "Absolute tolerance band (+/- percentage points from target) before flagging out-of-band drift. Set 0 to disable.")
      5.0 0.0 50.0 0.5)

    (gnc-register-number-range-option options
      pagename-allocation optname-band-rel-pct
      "f" (N_ "Relative tolerance band (+/- % of target weight) before flagging out-of-band drift. Set 0 to disable.")
      25.0 0.0 100.0 1.0)

    ;; Macro Classes tab
    (gnc-register-macro-classes-option options
      pagename-macro-classes optname-macro-classes
      "a"
      (N_ "Define required top-level macro classes and optional target percentages (leave empty to inherit sum of assigned accounts; enter 0 for an explicit 0% target). Macro classes must sum to 100%.")
      "")

    ;; Optimization tab
    (gnc-register-number-range-option options
      pagename-optimization optname-opt-min-weight
      "a" (N_ "Minimum weight constraint per macro class (%).")
      0.0 0.0 50.0 1.0)

    (gnc-register-number-range-option options
      pagename-optimization optname-opt-max-weight
      "b" (N_ "Maximum weight constraint per macro class (%).")
      100.0 10.0 100.0 5.0)

    (gnc-register-number-range-option options
      pagename-optimization optname-opt-fallback-rf
      "c" (N_ "Fallback annual risk-free rate (% p.a.) used when CDI benchmark cache is unavailable.")
      10.5 0.0 50.0 0.25)

    (gnc-register-multichoice-option options
      pagename-optimization optname-opt-cov-estimator
      "d" (N_ "Covariance matrix estimator used by optimization and active risk calculations.")
      "ledoit-wolf"
      (list
       (vector 'ledoit-wolf (G_ "Ledoit-Wolf Shrinkage (Robust)"))
       (vector 'sample (G_ "Sample Covariance"))))

    (gnc-register-number-range-option options
      pagename-optimization optname-opt-bl-view-weight
      "e" (N_ "Blend weight (%) given to historical returns vs your Target Allocation equilibrium prior in the Black-Litterman strategy (0% = pure target prior, 100% = pure historical).")
      35.0 0.0 100.0 5.0)

    (gnc-register-multichoice-option options
      pagename-optimization optname-opt-history-lookback
      "f" (N_ "Historical lookback horizon used for portfolio optimization. Extends short GnuCash account histories using cached underlying ticker and Tesouro Direto histories (converted to Report Currency).")
      "auto-10y"
      (list
       (vector 'auto-10y (G_ "Auto (10Y -> 5Y -> 3Y -> 1Y fallback)"))
       (vector '10y (G_ "10 Years"))
       (vector '5y (G_ "5 Years"))
       (vector '3y (G_ "3 Years"))
       (vector '1y (G_ "1 Year"))
       (vector 'report-period (G_ "Report Date Interval Only"))))

    (gnc-register-simple-boolean-option options
      pagename-optimization optname-opt-proxy-brl-cdi
      "g" (N_ "When extending BRL cash/bank accounts without a market ticker beyond their GnuCash history, proxy their historical return using cached CDI.")
      #t)

    (gnc-register-string-option options
      pagename-optimization optname-opt-hidden-chart-macros
      "h" (N_ "Semicolon-separated list of macro class names hidden from the Efficient Frontier scatter chart (visual scale only; does not alter optimization calculations).")
      "")

    (gnc-register-string-option options
      pagename-optimization optname-opt-selected-frontier
      "i" (N_ "Semicolon-separated macro class weights (Macro=weight) for a point clicked on the Efficient Frontier curve.")
      "")

    ;; General tab
    (gnc:options-add-date-interval!
     options gnc:pagename-general
     optname-from-date optname-to-date "a")

    (gnc:options-add-interval-choice!
     options gnc:pagename-general optname-stepsize "b" 'MonthDelta)

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "c")

    (gnc:options-add-price-source!
     options gnc:pagename-general
     optname-price-source "d" 'pricedb-before)

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-fullname
      "a" (N_ "Show the full account name?") #f)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-pie-chart
      "b" (N_ "Display an interactive drill-down pie chart of current allocation (accounts and macro classes)?") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-time-chart
      "c" (N_ "Display a line chart of actual vs target percentages over time?") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-drift-series
      "c1" (N_ "Overlay historical portfolio turnover drift and annualized ex-ante tracking error from target allocation on the Allocation Over Time chart.") #f)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-table
      "d" (N_ "Display a summary rebalancing table?") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-contribution
      "d0a" (N_ "Display an interactive monthly contribution allocator to guide new cash inflows toward macro class targets.") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-optimization
      "d0" (N_ "Compute and display portfolio optimization strategies (Min Variance, Max Sharpe vs CDI, Risk Parity, Hierarchical Risk Parity (HRP), Max Diversification, Black-Litterman, Equal Weight) for macro classes based on historical returns.") #t)

    (gnc-register-multichoice-callback-option options
      gnc:pagename-display optname-chart-filter-mode
      "d1" (N_ "Choose which target accounts are shown in the over-time chart (the pie chart shows the full hierarchy interactively and the table always shows all accounts).")
      "top-n"
      (list
       (vector 'top-n (G_ "Top N largest allocations"))
       (vector 'min-pct (G_ "Allocations >= minimum %"))
       (vector 'all (G_ "All target accounts")))
      (lambda (x)
        (gnc-optiondb-set-option-selectable-by-name
         options gnc:pagename-display optname-chart-top-n (eq? x 'top-n))
        (gnc-optiondb-set-option-selectable-by-name
         options gnc:pagename-display optname-chart-min-pct (eq? x 'min-pct))))

    (gnc-register-number-range-option options
      gnc:pagename-display optname-chart-top-n
      "d2" (N_ "Maximum number of largest-allocation accounts to display in charts.")
      6 1 50 1)

    (gnc-register-number-range-option options
      gnc:pagename-display optname-chart-min-pct
      "d3" (N_ "Minimum target or actual allocation percentage required for an account to appear in charts.")
      5.0 0.0 100.0 0.5)

    (gnc:options-add-plot-size!
     options gnc:pagename-display
     optname-plot-width optname-plot-height "e"
     (cons 'percent 100.0) (cons 'pixels 450.0))

    (gnc-register-number-range-option options
      gnc:pagename-display optname-line-width
      "f" opthelp-line-width
      2.0 0.5 5.0 0.5)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-y-grid
      "g" (N_ "Add grid lines.") #t)

    (gnc:options-set-default-section options pagename-allocation)

    options))

(define (dedupe-sorted-numbers lst)
  (let loop ((rest lst) (acc '()))
    (cond
     ((null? rest) (reverse acc))
     ((and (pair? acc) (= (car rest) (car acc)))
      (loop (cdr rest) acc))
     (else
      (loop (cdr rest) (cons (car rest) acc))))))

(define (time64-midday t64)
  (let ((bdt (gnc-localtime t64)))
    (set-tm:sec bdt 0)
    (set-tm:min bdt 0)
    (set-tm:hour bdt 12)
    (set-tm:isdst bdt -1)
    (gnc-mktime bdt)))

(define (subtract-years-time64 t64 years)
  (let* ((bdt (gnc-localtime t64))
         (yr (+ (tm:year bdt) 1900))
         (mon (+ (tm:mon bdt) 1))
         (day (tm:mday bdt))
         (target-yr (- yr years))
         (clamped-day (if (and (= mon 2) (= day 29)) 28 day)))
    (gnc:time64-start-day-time (gnc-dmy2time64 clamped-day mon target-yr))))

(define (iso-date->start-time64 d-iso)
  (and (string? d-iso)
       (>= (string-length d-iso) 10)
       (let ((y (string->number (substring d-iso 0 4)))
             (m (string->number (substring d-iso 5 7)))
             (d (string->number (substring d-iso 8 10))))
         (and (integer? y) (integer? m) (integer? d)
              (gnc:time64-start-day-time (gnc-dmy2time64 d m y))))))

(define (parse-percent-number str)
  (let ((normalized
         (string-map (lambda (c) (if (char=? c #\,) #\. c))
                     (string-trim-both str))))
    (and (not (string-null? normalized))
         (let ((num (string->number normalized)))
           (and (number? num) (exact->inexact num))))))

(define (build-guid-account-table root)
  (let ((tbl (make-hash-table)))
    (when root
      (for-each
       (lambda (acct)
         (hash-set! tbl (gncAccountGetGUID acct) acct))
       (gnc-account-get-descendants root)))
    tbl))

(define (unescape-alloc-token str)
  (let ((len (string-length str)))
    (let loop ((i 0) (acc '()))
      (cond
       ((>= i len) (list->string (reverse acc)))
       ((and (char=? (string-ref str i) #\%) (<= (+ i 3) len))
        (let ((code (string-downcase (substring str (+ i 1) (+ i 3)))))
          (cond
           ((string=? code "25") (loop (+ i 3) (cons #\% acc)))
           ((string=? code "3b") (loop (+ i 3) (cons #\; acc)))
           ((string=? code "3d") (loop (+ i 3) (cons #\= acc)))
           ((string=? code "7c") (loop (+ i 3) (cons #\| acc)))
           (else (loop (+ i 1) (cons (string-ref str i) acc))))))
       (else
        (loop (+ i 1) (cons (string-ref str i) acc)))))))

(define (parse-hidden-chart-macros raw)
  (if (not (string? raw))
      '()
      (filter
       (lambda (s) (not (string-null? s)))
       (map (lambda (tok)
              (unescape-alloc-token (string-trim-both tok)))
            (string-split raw #\;)))))

(define (parse-selected-frontier-weights raw opt-names)
  "Parse semicolon-separated Macro=weight string into a normalized weight vector aligned to opt-names."
  (if (or (not (string? raw))
          (string-null? (string-trim-both raw))
          (null? opt-names))
      #f
      (let ((name->w (make-hash-table)))
        (for-each
         (lambda (tok)
           (let ((trimmed (string-trim-both tok)))
             (unless (string-null? trimmed)
               (let ((eq-idx (string-index trimmed #\=)))
                 (when (and eq-idx (> eq-idx 0))
                   (let* ((mname (string-trim-both
                                  (unescape-alloc-token (substring trimmed 0 eq-idx))))
                          (val (parse-percent-number (substring trimmed (+ eq-idx 1)))))
                     (when (and (not (string-null? mname))
                                val (real? val) (finite? val) (>= val 0.0))
                       (hash-set! name->w mname val))))))))
         (string-split raw #\;))
        (let* ((k (length opt-names))
               (w (make-vector k 0.0)))
          (let loop ((i 0) (names opt-names) (tot 0.0))
            (if (null? names)
                (if (<= tot 1e-9)
                    #f
                    (let norm ((j 0))
                      (if (< j k)
                          (begin
                            (vector-set! w j (/ (vector-ref w j) tot))
                            (norm (+ j 1)))
                          w)))
                (let ((wi (or (hash-ref name->w (car names)) 0.0)))
                  (vector-set! w i wi)
                  (loop (+ i 1) (cdr names) (+ tot wi)))))))))

(define (augment-opt-result-with-selected-frontier opt-res selected-frontier-str)
  "Append the persisted Selected Frontier strategy to opt-res when selected-frontier-str is valid."
  (if (or (not opt-res) (not (assoc-ref opt-res 'ok)))
      opt-res
      (let* ((opt-names (vector->list (assoc-ref opt-res 'names)))
             (w-vec (parse-selected-frontier-weights selected-frontier-str opt-names)))
        (if (not w-vec)
            opt-res
            (let* ((metrics
                    (gnc:portfolio-metrics
                     w-vec
                     (assoc-ref opt-res 'muPeriod)
                     (assoc-ref opt-res 'rfPeriod)
                     (assoc-ref opt-res 'covMatrix)
                     (assoc-ref opt-res 'periodsPerYear)))
                   (frontier-strat
                    `((key . "frontier-point")
                      (label . ,(G_ "Selected Frontier"))
                      ,@metrics))
                   (orig-strats
                    (filter (lambda (st)
                              (not (equal? (assoc-ref st 'key) "frontier-point")))
                            (vector->list (assoc-ref opt-res 'strategies))))
                   (new-strats (list->vector (append orig-strats (list frontier-strat)))))
              (map (lambda (p)
                     (if (eq? (car p) 'strategies)
                         (cons 'strategies new-strats)
                         p))
                   opt-res))))))

(define (parse-allocations-string raw guid->acct)
  (let ((acct->direct (make-hash-table))
        (acct->macro (make-hash-table))
        (total 0.0)
        (missing-count 0))
    (when (string? raw)
      (for-each
       (lambda (token)
         (let ((trimmed (string-trim-both token)))
           (unless (string-null? trimmed)
             (let ((eq-idx (string-index trimmed #\=)))
               (when (and eq-idx (> eq-idx 0))
                 (let* ((guid (string-trim-both (substring trimmed 0 eq-idx)))
                        (rhs (substring trimmed (+ eq-idx 1)))
                        (pipe-idx (string-index rhs #\|))
                        (val-str (string-trim-both
                                  (if pipe-idx
                                      (substring rhs 0 pipe-idx)
                                      rhs)))
                        (macro-name (if pipe-idx
                                        (string-trim-both
                                         (unescape-alloc-token
                                          (substring rhs (+ pipe-idx 1))))
                                        ""))
                        (val (and (not (string-null? val-str))
                                  (parse-percent-number val-str)))
                        (has-val? (and val (real? val) (finite? val) (>= val 0.0)))
                        (acct (hash-ref guid->acct guid)))
                   (when (or has-val?
                             (not (string-null? macro-name)))
                     (if acct
                         (begin
                           (when has-val?
                             (set! total (+ total val))
                             (hash-set! acct->direct acct
                                        (+ (or (hash-ref acct->direct acct) 0.0) val)))
                           (unless (string-null? macro-name)
                             (hash-set! acct->macro acct macro-name)))
                         (begin
                           (when has-val?
                             (set! total (+ total val)))
                           (set! missing-count (+ missing-count 1)))))))))))
       (string-split raw #\;)))
    (values acct->direct acct->macro total missing-count)))

(define (parse-opt-bound-pct str)
  (let ((num (parse-percent-number str)))
    (and num (>= num 0.0) (<= num 100.0) num)))

(define (parse-macro-classes-string raw)
  (let ((seen (make-hash-table))
        (entries '()))
    (when (string? raw)
      (for-each
       (lambda (token)
         (let ((trimmed (string-trim-both token)))
           (unless (string-null? trimmed)
             (let* ((eq-idx (string-index trimmed #\=))
                    (raw-name (if eq-idx (substring trimmed 0 eq-idx) trimmed))
                    (name (string-trim-both (unescape-alloc-token raw-name)))
                    (rhs (if eq-idx (substring trimmed (+ eq-idx 1)) ""))
                    (parts (string-split rhs #\|))
                    (val (and eq-idx
                              (pair? parts)
                              (not (string-null? (string-trim-both (car parts))))
                              (parse-percent-number (car parts))))
                    (explicit (and val (real? val) (finite? val) (>= val 0.0) val))
                    (opt-min (and (>= (length parts) 2)
                                  (parse-opt-bound-pct (list-ref parts 1))))
                    (opt-max (and (>= (length parts) 3)
                                  (parse-opt-bound-pct (list-ref parts 2)))))
               (unless (or (string-null? name) (hash-ref seen name))
                 (hash-set! seen name #t)
                 (set! entries
                   (cons (list name explicit opt-min opt-max)
                         entries)))))))
       (string-split raw #\;)))
    (reverse entries)))

(define (build-macro-nodes root macro-specs acct->direct acct->macro)
  (let ((macro-table (make-hash-table))
        (acct->eff-macro (make-hash-table))
        (ordered-names '())
        (outside-macros-direct 0.0)
        (outside-macros-has-target? #f))
    (for-each
     (lambda (spec)
       (let ((name (car spec))
             (explicit (list-ref spec 1))
             (opt-min (list-ref spec 2))
             (opt-max (list-ref spec 3)))
         (unless (hash-ref macro-table name)
           ;; entry: (list explicit accounts-sum accounts-has-target? assigned-accts-rev covered-accts-rev opt-min opt-max)
           (hash-set! macro-table name (list explicit 0.0 #f '() '() opt-min opt-max))
           (set! ordered-names (cons name ordered-names)))))
     macro-specs)

    ;; Walk tree top-down tracking nearest macro class per account (no double-counting).
    (define (walk acct inherited-macro)
      (let* ((own-macro-raw (hash-ref acct->macro acct))
             (own-macro (and own-macro-raw
                             (not (string-null? own-macro-raw))
                             own-macro-raw))
             (eff-macro (or own-macro inherited-macro))
             (direct-raw (hash-ref acct->direct acct))
             (has-direct? (number? direct-raw))
             (direct (or direct-raw 0.0)))
        (if (not eff-macro)
            (when has-direct?
              (set! outside-macros-direct (+ outside-macros-direct direct))
              (set! outside-macros-has-target? #t))
            (begin
              (hash-set! acct->eff-macro (gncAccountGetGUID acct) eff-macro)
              (unless (hash-ref macro-table eff-macro)
                (hash-set! macro-table eff-macro (list #f 0.0 #f '() '() #f #f))
                (set! ordered-names (cons eff-macro ordered-names)))
              (let* ((entry (hash-ref macro-table eff-macro))
                     (explicit (list-ref entry 0))
                     (cur-sum (list-ref entry 1))
                     (cur-has-tgt? (list-ref entry 2))
                     (assigned-rev (list-ref entry 3))
                     (covered-rev (list-ref entry 4))
                     (opt-min (list-ref entry 5))
                     (opt-max (list-ref entry 6))
                     (new-assigned
                      (if (and own-macro (not (equal? own-macro inherited-macro)))
                          (cons acct assigned-rev)
                          assigned-rev)))
                (hash-set! macro-table eff-macro
                           (list explicit
                                 (+ cur-sum direct)
                                 (or cur-has-tgt? has-direct?)
                                 new-assigned
                                 (cons acct covered-rev)
                                 opt-min
                                 opt-max)))))
        (for-each (cut walk <> eff-macro)
                  (gnc-account-get-children-sorted acct))))

    (when root
      (for-each (cut walk <> #f)
                (gnc-account-get-children-sorted root)))

    (values
     (map
      (lambda (name)
        (let* ((entry (hash-ref macro-table name))
               (explicit (list-ref entry 0))
               (accounts-sum (list-ref entry 1))
               (accounts-has-target? (list-ref entry 2))
               (assigned-accts (reverse (list-ref entry 3)))
               (covered-accts (reverse (list-ref entry 4)))
               (opt-min (list-ref entry 5))
               (opt-max (list-ref entry 6))
               (has-target? (or (number? explicit) accounts-has-target?))
               (effective (cond ((number? explicit) explicit)
                                (accounts-has-target? accounts-sum)
                                (else 0.0))))
          (make-macro-node name explicit opt-min opt-max
                           accounts-sum accounts-has-target? effective has-target?
                           assigned-accts covered-accts
                           '() '() 0.0 0.0 0.0 0.0 0.0 0.0)))
      (reverse ordered-names))
     outside-macros-direct
     outside-macros-has-target?
     acct->eff-macro)))

(define (make-pie-node id name full-name is-macro? is-flexible? macro-tag
                       actual-val has-target? target-pct target-val has-target-breakdown?
                       children)
  (let ((diff-val (- actual-val target-val)))
    `((id . ,id)
      (name . ,name)
      (fullName . ,full-name)
      (isMacro . ,is-macro?)
      (isFlexible . ,is-flexible?)
      (macroTag . ,(or macro-tag ""))
      (actualVal . ,actual-val)
      (hasTarget . ,(if has-target? #t #f))
      (targetPct . ,target-pct)
      (targetVal . ,target-val)
      (diffVal . ,diff-val)
      (hasTargetBreakdown . ,has-target-breakdown?)
      (children . ,(list->vector children)))))

(define (sort-pie-nodes nodes)
  (stable-sort
   nodes
   (lambda (a b)
     (let ((flex-a? (assoc-ref a 'isFlexible))
           (flex-b? (assoc-ref b 'isFlexible)))
       (cond
        ((and flex-a? (not flex-b?)) #f)
        ((and (not flex-a?) flex-b?) #t)
        (else
         (let* ((sa (max (abs (assoc-ref a 'actualVal)) (assoc-ref a 'targetVal)))
                (sb (max (abs (assoc-ref b 'actualVal)) (assoc-ref b 'targetVal))))
           (if (> (abs (- sa sb)) 1e-6)
               (> sa sb)
               (let ((ta (assoc-ref a 'targetPct))
                     (tb (assoc-ref b 'targetPct)))
                 (if (> (abs (- ta tb)) 1e-6)
                     (> ta tb)
                     (string<? (assoc-ref a 'name) (assoc-ref b 'name))))))))))))

(define (unwrap-single-container raw-nodes)
  (let loop ((nodes raw-nodes))
    (if (and (= (length nodes) 1)
             (let ((n (car nodes)))
               (and (not (assoc-ref n 'isMacro))
                    (> (vector-length (assoc-ref n 'children)) 0))))
        (loop (vector->list (assoc-ref (car nodes) 'children)))
        nodes)))

(define (build-acct-pie-subtree acct allowed-fn acct->direct acct->eff-macro
                                acct-end-val total-end-val acct->name)
  (if (not (allowed-fn acct))
      #f
      (let* ((own-val (acct-end-val acct))
             (direct-raw (hash-ref acct->direct acct))
             (has-direct? (number? direct-raw))
             (direct-pct (or direct-raw 0.0))
             (raw-children
              (filter-map
               (lambda (child)
                 (build-acct-pie-subtree child allowed-fn acct->direct
                                         acct->eff-macro acct-end-val
                                         total-end-val acct->name))
               (gnc-account-get-children-sorted acct)))
             (children-actual (fold + 0.0 (map (cut assoc-ref <> 'actualVal) raw-children)))
             (children-target-pct (fold + 0.0 (map (cut assoc-ref <> 'targetPct) raw-children)))
             (children-has-target? (any (cut assoc-ref <> 'hasTarget) raw-children))
             (total-actual (+ own-val children-actual))
             (total-target-pct (+ direct-pct children-target-pct))
             (has-target? (or has-direct? children-has-target?))
             (total-target-val (* total-end-val (/ total-target-pct 100.0)))
             (need-direct-leaf?
              (and (pair? raw-children)
                   (or (> (abs own-val) 1e-6)
                       (and has-direct? children-has-target?))))
             (guid (gncAccountGetGUID acct))
             (acct-short (acct->name acct))
             (acct-full (gnc-account-get-full-name acct))
             (eff-macro (hash-ref acct->eff-macro guid))
             (direct-leaf
              (and need-direct-leaf?
                   (make-pie-node
                    (string-append guid ":direct")
                    (format #f (G_ "~a (Direct)") acct-short)
                    (format #f (G_ "~a (Direct)") acct-full)
                    #f #f eff-macro
                    own-val has-direct? direct-pct (* total-end-val (/ direct-pct 100.0))
                    #f '())))
             (final-children
              (sort-pie-nodes
               (if direct-leaf (cons direct-leaf raw-children) raw-children)))
             (children-eff-target
              (fold + 0.0 (map (cut assoc-ref <> 'targetPct) final-children)))
             (has-target-breakdown?
              (and (pair? final-children)
                   (or (> children-eff-target 1e-6)
                       (any (cut assoc-ref <> 'hasTarget) final-children)))))
        (if (and (<= (abs total-actual) 1e-6)
                 (not has-target?)
                 (null? final-children))
            #f
            (make-pie-node guid acct-short acct-full #f #f eff-macro
                           total-actual has-target? total-target-pct total-target-val
                           has-target-breakdown? final-children)))))

(define (build-account-pie-tree root acct->direct acct->eff-macro acct-end-val
                                total-end-val total-allocation acct->name)
  (let* ((raw-top
          (if root
              (filter-map
               (lambda (child)
                 (build-acct-pie-subtree child (lambda (_) #t) acct->direct
                                         acct->eff-macro acct-end-val
                                         total-end-val acct->name))
               (gnc-account-get-children-sorted root))
              '()))
         (top-children (sort-pie-nodes (unwrap-single-container raw-top)))
         (root-has-target-breakdown?
          (and (pair? top-children)
               (> (fold + 0.0 (map (cut assoc-ref <> 'targetPct) top-children)) 1e-6))))
    (make-pie-node "acct-root" (G_ "Account Tree") (G_ "Account Tree")
                   #f #f "" total-end-val #t total-allocation total-end-val
                   root-has-target-breakdown? top-children)))

(define (unwrap-macro-outside-nodes raw-nodes guid->acct acct->eff-macro)
  (define (has-macro-desc? acct)
    (any (lambda (d) (hash-ref acct->eff-macro (gncAccountGetGUID d)))
         (gnc-account-get-descendants acct)))
  (let loop ((nodes raw-nodes))
    (append-map
     (lambda (n)
       (let* ((id (assoc-ref n 'id))
              (acct (and (string? id) (hash-ref guid->acct id)))
              (children (vector->list (assoc-ref n 'children))))
         (if (and acct
                  (pair? children)
                  (or (has-macro-desc? acct)
                      (and (= (length nodes) 1) (= (length children) 1))))
             (loop children)
             (list n))))
     nodes)))

(define (build-macro-pie-tree root guid->acct active-macro-nodes acct->direct
                              acct->eff-macro acct-end-val total-end-val
                              total-allocation acct->name)
  (let* ((macro-pie-nodes
          (map
           (lambda (m)
             (let* ((mname (macro-name m))
                    (allowed-fn
                     (lambda (x)
                       (equal? (hash-ref acct->eff-macro (gncAccountGetGUID x))
                               mname)))
                    (member-nodes
                     (filter-map
                      (lambda (a)
                        (build-acct-pie-subtree a allowed-fn acct->direct
                                                acct->eff-macro acct-end-val
                                                total-end-val acct->name))
                      (macro-assigned-accts m)))
                    (members-target-sum
                     (fold + 0.0 (map (cut assoc-ref <> 'targetPct) member-nodes)))
                    (any-member-has-target?
                     (any (cut assoc-ref <> 'hasTarget) member-nodes))
                    (eff-target (macro-effective m))
                    (slack-pct (max 0.0 (- eff-target members-target-sum)))
                    (flex-leaf
                     (and any-member-has-target?
                          (> slack-pct 0.01)
                          (make-pie-node
                           (string-append "macro-flex:" mname)
                           (G_ "Unassigned Target (Flexible)")
                           (G_ "Unassigned Target (Flexible)")
                           #f #t mname
                           0.0 #t slack-pct (* total-end-val (/ slack-pct 100.0))
                           #f '())))
                    (final-members
                     (sort-pie-nodes
                      (if flex-leaf (cons flex-leaf member-nodes) member-nodes)))
                    (has-target-breakdown? (> members-target-sum 1e-6)))
               (make-pie-node
                (string-append "macro:" mname)
                mname
                (string-append (G_ "[Macro] ") mname)
                #t #f mname
                (macro-actual-val m) (macro-has-target? m) eff-target (macro-target-val m)
                has-target-breakdown? final-members)))
           active-macro-nodes))
         (outside-raw
          (if root
              (filter-map
               (lambda (child)
                 (build-acct-pie-subtree
                  child
                  (lambda (x) (not (hash-ref acct->eff-macro (gncAccountGetGUID x))))
                  acct->direct acct->eff-macro acct-end-val
                  total-end-val acct->name))
               (gnc-account-get-children-sorted root))
              '()))
         (outside-nodes
          (unwrap-macro-outside-nodes outside-raw guid->acct acct->eff-macro))
         (top-nodes (sort-pie-nodes (append macro-pie-nodes outside-nodes))))
    (make-pie-node "macro-root"
                   (G_ "Portfolio & Macro Classes")
                   (G_ "Portfolio & Macro Classes")
                   #f #f "" total-end-val #t total-allocation total-end-val
                   #t top-nodes)))

(define (build-allocation-tree root acct->direct)
  (define nodes '())

  (define (walk acct depth ancestor-targeted?)
    (let* ((direct-raw (hash-ref acct->direct acct))
           (has-direct? (number? direct-raw))
           (direct (or direct-raw 0.0))
           (in-universe? (or has-direct? ancestor-targeted?))
           (child-results
            (map (cut walk <> (+ depth 1) in-universe?)
                 (gnc-account-get-children-sorted acct)))
           (effective
            (+ direct (fold + 0.0 (map node-effective child-results))))
           (has-target?
            (or has-direct? (any node-has-target? child-results)))
           (universe-accts
            (append (if in-universe? (list acct) '())
                    (append-map node-universe-accts child-results)))
           (node (make-alloc-node acct depth direct has-direct? effective has-target? universe-accts
                                  '() '() 0.0 0.0 0.0 0.0 0.0 0.0)))
      (when has-target?
        (set! nodes (cons node nodes)))
      node))

  (when root
    (for-each (cut walk <> 1 #f)
              (gnc-account-get-children-sorted root)))
  (reverse nodes))

(define (sum-number-lists lists count)
  (if (null? lists)
      (make-list count 0.0)
      (apply map + lists)))

(define (float->monetary currency val)
  (let ((scu (max 1 (gnc-commodity-get-fraction currency))))
    (gnc:make-gnc-monetary currency
                           (/ (inexact->exact (round (* val scu))) scu))))

(define (format-signed-pct val decimals)
  (let* ((eps (/ 0.5 (expt 10 decimals)))
         (clean-val (if (< (abs val) eps) 0.0 val))
         (sign (if (> clean-val 0.0) "+" "")))
    (if (= decimals 1)
        (format #f "~a~,1f%" sign clean-val)
        (format #f "~a~,2f%" sign clean-val))))

(define (format-signed-currency currency val)
  (let ((mon-str (gnc:monetary->string (float->monetary currency val))))
    (if (> val 0.004)
        (string-append "+" mon-str)
        mon-str)))

(define (make-interactive-pie-widget report-title end-date report-currency
                                     width height total-end-val
                                     has-macros? macro-tree account-tree)
  (let* ((wid (symbol->string (gensym "allocpie")))
         (width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (canvas-px
          (max 280
               (if (eq? (car height) 'pixels)
                   (inexact->exact (round (cdr height)))
                   380)))
         (list-max-px (+ canvas-px 36))
         (pie-payload
          `((currencyIso . ,(gnc-commodity-get-mnemonic report-currency))
            (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
            (totalPortfolio . ,total-end-val)
            (asOfDate . ,(qof-print-date end-date))
            (hasMacros . ,has-macros?)
            (macroTree . ,macro-tree)
            (accountTree . ,account-tree)
            (labels . ((actual . ,(G_ "Actual"))
                       (target . ,(G_ "Target"))
                       (diff . ,(G_ "Diff"))
                       (itemCol . ,(G_ "Allocation"))
                       (pctViewTotal . ,(G_ "% View / Total"))
                       (targetCol . ,(G_ "Target"))
                       (outerInnerCaption . ,(G_ "Outer ring: Actual  |  Inner ring: Target"))
                       (actualOnlyCaption . ,(G_ "Single ring: Actual (no per-child targets at this level)"))
                       (singleActualCaption . ,(G_ "Pie: Actual Allocation"))
                       (singleTargetCaption . ,(G_ "Pie: Target Allocation"))
                       (clickToDrill . ,(G_ "Click a slice or row with ▸ to drill down"))
                       (leafHint . ,(G_ "Leaf level — use breadcrumbs above to go back"))
                       (up . ,(G_ "↑ Up"))
                       (macroBadge . ,(G_ "Macro"))
                       (flexBadge . ,(G_ "Flexible"))
                       (drillTooltip . ,(G_ "(Click to drill down)"))
                       (flexibleParentNote . ,(G_ "Target is defined only at this parent level (child allocations are flexible). Showing Actual breakdown in outer ring."))
                       (noTargetFallbackNote . ,(G_ "No explicit child target breakdown at this level; displaying Actual breakdown instead."))
                       (emptyActualNote . ,(G_ "All sub-items at this level currently have zero actual balance."))
                       (negativeNotice . ,(G_ "Negative balances are clamped to 0 in pie slices (exact signed values shown in the list)."))))))
         (json-str (gnc:substring-replace
                    (scm->json-string pie-payload #:pretty #f)
                    "</" "<\\/"))
         (title-text (format #f (G_ "~a — Allocation Breakdown (~a)")
                             report-title (qof-print-date end-date)))
         (js-script
          (string-append
           "(function() {\n"
           "var assetAllocPieData = " json-str ";\n"
           "// END_ASSET_ALLOC_PIE_DATA\n"
           "var D = assetAllocPieData;\n"
           "var wid = '" wid "';\n"
           "var PALETTE = [\n"
           "  '#1f77b4','#ff7f0e','#2ca02c','#d62728','#9467bd',\n"
           "  '#8c564b','#e377c2','#7f7f7f','#bcbd22','#17becf',\n"
           "  '#393b79','#637939','#8c6d31','#843c39','#7b4173',\n"
           "  '#3182bd','#e6550d','#31a354','#756bb1','#636363'\n"
           "];\n"
           "var FLEX_COLOR = '#bdc3c7';\n"
           "var state = {\n"
           "  viewMode: D.hasMacros ? 'macro' : 'account',\n"
           "  metricMode: 'actual-target',\n"
           "  stack: [D.hasMacros ? D.macroTree : D.accountTree]\n"
           "};\n"
           "var pieChart = null;\n"
           "var currentChildren = [];\n"
           "var hasIntl = (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function');\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var absV = Math.abs(v);\n"
           "  if (hasIntl) {\n"
           "    try {\n"
           "      return sign + absV.toLocaleString(undefined, {style:'currency', currency:D.currencyIso});\n"
           "    } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + absV.toFixed(2);\n"
           "}\n"
           "function fmtSignedCur(v) {\n"
           "  if (Math.abs(v) < 0.005) return fmtCur(0);\n"
           "  return (v > 0 ? '+' : '') + fmtCur(v);\n"
           "}\n"
           "function fmtPct(v) { return v.toFixed(1) + '%'; }\n"
           "function fmtPct2(v) { return v.toFixed(2) + '%'; }\n"
           "function el(id) { return document.getElementById(wid + '-' + id); }\n"
           "function getSliceColors(children) {\n"
           "  var cols = [];\n"
           "  var ci = 0;\n"
           "  for (var i = 0; i < children.length; i++) {\n"
           "    if (children[i].isFlexible) {\n"
           "      cols.push(FLEX_COLOR);\n"
           "    } else {\n"
           "      cols.push(PALETTE[ci % PALETTE.length]);\n"
           "      ci++;\n"
           "    }\n"
           "  }\n"
           "  return cols;\n"
           "}\n"
           "function sumPosActual(children) {\n"
           "  var s = 0;\n"
           "  for (var i = 0; i < children.length; i++) s += Math.max(0, children[i].actualVal);\n"
           "  return s;\n"
           "}\n"
           "function sumTargetPct(children) {\n"
           "  var s = 0;\n"
           "  for (var i = 0; i < children.length; i++) s += Math.max(0, children[i].targetPct);\n"
           "  return s;\n"
           "}\n"
           "function renderSummary(node) {\n"
           "  var summaryEl = el('summary');\n"
           "  if (!summaryEl) return;\n"
           "  var pctTotal = D.totalPortfolio > 1e-9 ? (100 * node.actualVal / D.totalPortfolio) : 0;\n"
           "  var txt = D.labels.actual + ': ' + fmtCur(node.actualVal) + ' (' + fmtPct2(pctTotal) + ')';\n"
           "  if (node.targetPct > 1e-6) {\n"
           "    txt += '  |  ' + D.labels.target + ': ' + fmtCur(node.targetVal) + ' (' + fmtPct2(node.targetPct) + ')';\n"
           "    txt += '  |  ' + D.labels.diff + ': ' + fmtSignedCur(node.diffVal);\n"
           "  }\n"
           "  summaryEl.textContent = txt;\n"
           "}\n"
           "function renderBreadcrumbs() {\n"
           "  var bar = el('breadcrumbs');\n"
           "  if (!bar) return;\n"
           "  bar.innerHTML = '';\n"
           "  if (state.stack.length > 1) {\n"
           "    var upBtn = document.createElement('button');\n"
           "    upBtn.type = 'button';\n"
           "    upBtn.className = 'aa-up-btn';\n"
           "    upBtn.textContent = D.labels.up;\n"
           "    upBtn.onclick = function() {\n"
           "      if (state.stack.length > 1) { state.stack.pop(); render(); }\n"
           "    };\n"
           "    bar.appendChild(upBtn);\n"
           "  }\n"
           "  for (var i = 0; i < state.stack.length; i++) {\n"
           "    if (i > 0) {\n"
           "      var sep = document.createElement('span');\n"
           "      sep.className = 'aa-bc-sep';\n"
           "      sep.textContent = ' › ';\n"
           "      bar.appendChild(sep);\n"
           "    }\n"
           "    (function(idx, n) {\n"
           "      var isLast = (idx === state.stack.length - 1);\n"
           "      if (isLast) {\n"
           "        var cur = document.createElement('span');\n"
           "        cur.className = 'aa-bc-current';\n"
           "        cur.textContent = n.name;\n"
           "        bar.appendChild(cur);\n"
           "      } else {\n"
           "        var link = document.createElement('button');\n"
           "        link.type = 'button';\n"
           "        link.className = 'aa-bc-link';\n"
           "        link.textContent = n.name;\n"
           "        link.onclick = function() {\n"
           "          state.stack = state.stack.slice(0, idx + 1);\n"
           "          render();\n"
           "        };\n"
           "        bar.appendChild(link);\n"
           "      }\n"
           "    })(i, state.stack[i]);\n"
           "  }\n"
           "  var hasDrillable = false;\n"
           "  for (var j = 0; j < currentChildren.length; j++) {\n"
           "    if (currentChildren[j].children && currentChildren[j].children.length > 0) { hasDrillable = true; break; }\n"
           "  }\n"
           "  var hint = document.createElement('span');\n"
           "  hint.className = 'aa-drill-hint';\n"
           "  hint.textContent = hasDrillable ? D.labels.clickToDrill : D.labels.leafHint;\n"
           "  bar.appendChild(hint);\n"
           "}\n"
           "function renderBreakdownList(node, children, colors, posActualSum, targetPctSum) {\n"
           "  var host = el('list');\n"
           "  if (!host) return;\n"
           "  host.innerHTML = '';\n"
           "  var tbl = document.createElement('table');\n"
           "  tbl.className = 'aa-breakdown-tbl';\n"
           "  var thead = document.createElement('thead');\n"
           "  var hr = document.createElement('tr');\n"
           "  var colsHdr = [D.labels.itemCol, D.labels.actual, D.labels.pctViewTotal, D.labels.targetCol, D.labels.diff];\n"
           "  for (var h = 0; h < colsHdr.length; h++) {\n"
           "    var th = document.createElement('th');\n"
           "    if (h > 0) th.className = 'aa-num';\n"
           "    th.textContent = colsHdr[h];\n"
           "    hr.appendChild(th);\n"
           "  }\n"
           "  thead.appendChild(hr);\n"
           "  tbl.appendChild(thead);\n"
           "  var tbody = document.createElement('tbody');\n"
           "  for (var i = 0; i < children.length; i++) {\n"
           "    (function(c, color) {\n"
           "      var tr = document.createElement('tr');\n"
           "      var canDrill = (c.children && c.children.length > 0);\n"
           "      if (canDrill) {\n"
           "        tr.className = 'aa-row-drill';\n"
           "        tr.onclick = function() { drillInto(c); };\n"
           "      } else {\n"
           "        tr.className = 'aa-row-leaf';\n"
           "      }\n"
           "      var tdName = document.createElement('td');\n"
           "      var dot = document.createElement('span');\n"
           "      dot.className = 'aa-swatch';\n"
           "      dot.style.backgroundColor = color;\n"
           "      tdName.appendChild(dot);\n"
           "      var lbl = document.createElement('span');\n"
           "      lbl.className = 'aa-item-name';\n"
           "      lbl.textContent = c.name;\n"
           "      tdName.appendChild(lbl);\n"
           "      if (c.isMacro) {\n"
           "        var mb = document.createElement('span');\n"
           "        mb.className = 'aa-badge aa-badge-macro';\n"
           "        mb.textContent = D.labels.macroBadge;\n"
           "        tdName.appendChild(mb);\n"
           "      } else if (c.isFlexible) {\n"
           "        var fb = document.createElement('span');\n"
           "        fb.className = 'aa-badge aa-badge-flex';\n"
           "        fb.textContent = D.labels.flexBadge;\n"
           "        tdName.appendChild(fb);\n"
           "      }\n"
           "      if (canDrill) {\n"
           "        var arr = document.createElement('span');\n"
           "        arr.className = 'aa-arrow';\n"
           "        arr.textContent = ' ▸';\n"
           "        tdName.appendChild(arr);\n"
           "      }\n"
           "      tr.appendChild(tdName);\n"
           "      var tdAct = document.createElement('td');\n"
           "      tdAct.className = 'aa-num';\n"
           "      tdAct.textContent = c.isFlexible ? '—' : fmtCur(c.actualVal);\n"
           "      tr.appendChild(tdAct);\n"
           "      var tdPct = document.createElement('td');\n"
           "      tdPct.className = 'aa-num';\n"
           "      var pctView = posActualSum > 1e-9 ? (100 * Math.max(0, c.actualVal) / posActualSum) : 0;\n"
           "      var pctTot = D.totalPortfolio > 1e-9 ? (100 * c.actualVal / D.totalPortfolio) : 0;\n"
           "      tdPct.textContent = c.isFlexible ? '—' : (fmtPct(pctView) + ' / ' + fmtPct(pctTot));\n"
           "      tr.appendChild(tdPct);\n"
           "      var tdTgt = document.createElement('td');\n"
           "      tdTgt.className = 'aa-num';\n"
           "      if (c.hasTarget) {\n"
           "        if (state.stack.length > 1 && targetPctSum > 1e-6) {\n"
           "          tdTgt.textContent = fmtPct(100 * c.targetPct / targetPctSum) + ' / ' + fmtPct(c.targetPct);\n"
           "        } else {\n"
           "          tdTgt.textContent = fmtPct2(c.targetPct);\n"
           "        }\n"
           "      } else {\n"
           "        tdTgt.textContent = '—';\n"
           "      }\n"
           "      tr.appendChild(tdTgt);\n"
           "      var tdDiff = document.createElement('td');\n"
           "      tdDiff.className = 'aa-num';\n"
           "      if (c.hasTarget && !c.isFlexible) {\n"
           "        tdDiff.textContent = fmtSignedCur(c.diffVal);\n"
           "        if (c.diffVal > 0.005) tdDiff.className += ' aa-pos';\n"
           "        else if (c.diffVal < -0.005) tdDiff.className += ' aa-neg';\n"
           "      } else {\n"
           "        tdDiff.textContent = '—';\n"
           "      }\n"
           "      tr.appendChild(tdDiff);\n"
           "      tbody.appendChild(tr);\n"
           "    })(children[i], colors[i]);\n"
           "  }\n"
           "  tbl.appendChild(tbody);\n"
           "  host.appendChild(tbl);\n"
           "}\n"
           "function drillInto(child) {\n"
           "  if (child && child.children && child.children.length > 0) {\n"
           "    state.stack.push(child);\n"
           "    render();\n"
           "  }\n"
           "}\n"
           "function updateToolbarButtons() {\n"
           "  var card = el('card');\n"
           "  if (!card) return;\n"
           "  var vBtns = card.querySelectorAll('[data-aa-view]');\n"
           "  for (var i = 0; i < vBtns.length; i++) {\n"
           "    vBtns[i].classList.toggle('active', vBtns[i].getAttribute('data-aa-view') === state.viewMode);\n"
           "  }\n"
           "  var mBtns = card.querySelectorAll('[data-aa-metric]');\n"
           "  for (var j = 0; j < mBtns.length; j++) {\n"
           "    mBtns[j].classList.toggle('active', mBtns[j].getAttribute('data-aa-metric') === state.metricMode);\n"
           "  }\n"
           "}\n"
           "function render() {\n"
           "  var node = state.stack[state.stack.length - 1];\n"
           "  currentChildren = (node && node.children && node.children.length > 0) ? node.children : [node];\n"
           "  updateToolbarButtons();\n"
           "  renderSummary(node);\n"
           "  renderBreadcrumbs();\n"
           "  var colors = getSliceColors(currentChildren);\n"
           "  var actualData = [];\n"
           "  var targetData = [];\n"
           "  var labels = [];\n"
           "  var hasNeg = false;\n"
           "  for (var i = 0; i < currentChildren.length; i++) {\n"
           "    var c = currentChildren[i];\n"
           "    labels.push(c.name);\n"
           "    if (c.actualVal < -1e-6) hasNeg = true;\n"
           "    actualData.push(Math.max(0, c.actualVal));\n"
           "    targetData.push(Math.max(0, c.targetVal));\n"
           "  }\n"
           "  var posActualSum = sumPosActual(currentChildren);\n"
           "  var targetPctSum = sumTargetPct(currentChildren);\n"
           "  var canShowTargets = !!(node.hasTargetBreakdown && targetPctSum > 1e-6);\n"
           "  var noteParts = [];\n"
           "  var captionTxt = '';\n"
           "  var showOuter = true;\n"
           "  var showInner = false;\n"
           "  if (state.metricMode === 'actual-target') {\n"
           "    if (canShowTargets && posActualSum > 1e-9) {\n"
           "      showOuter = true; showInner = true;\n"
           "      captionTxt = D.labels.outerInnerCaption;\n"
           "    } else if (canShowTargets) {\n"
           "      showOuter = false; showInner = true;\n"
           "      captionTxt = D.labels.singleTargetCaption;\n"
           "      noteParts.push(D.labels.emptyActualNote);\n"
           "    } else {\n"
           "      showOuter = true; showInner = false;\n"
           "      captionTxt = D.labels.actualOnlyCaption;\n"
           "      if (node.targetPct > 1e-6) noteParts.push(D.labels.flexibleParentNote);\n"
           "    }\n"
           "  } else if (state.metricMode === 'actual') {\n"
           "    showOuter = true; showInner = false;\n"
           "    captionTxt = D.labels.singleActualCaption;\n"
           "    if (posActualSum <= 1e-9) noteParts.push(D.labels.emptyActualNote);\n"
           "  } else {\n"
           "    if (canShowTargets) {\n"
           "      showOuter = false; showInner = true;\n"
           "      captionTxt = D.labels.singleTargetCaption;\n"
           "    } else {\n"
           "      showOuter = true; showInner = false;\n"
           "      captionTxt = D.labels.actualOnlyCaption;\n"
           "      noteParts.push(D.labels.noTargetFallbackNote);\n"
           "    }\n"
           "  }\n"
           "  if (hasNeg) noteParts.push(D.labels.negativeNotice);\n"
           "  var noteEl = el('note');\n"
           "  if (noteEl) {\n"
           "    if (noteParts.length > 0) {\n"
           "      noteEl.textContent = noteParts.join(' ');\n"
           "      noteEl.style.display = 'block';\n"
           "    } else {\n"
           "      noteEl.style.display = 'none';\n"
           "    }\n"
           "  }\n"
           "  var capEl = el('ring-caption');\n"
           "  if (capEl) capEl.textContent = captionTxt;\n"
           "  renderBreakdownList(node, currentChildren, colors, posActualSum, targetPctSum);\n"
           "  var datasets = [];\n"
           "  if (showOuter) {\n"
           "    datasets.push({\n"
           "      label: D.labels.actual,\n"
           "      data: actualData,\n"
           "      backgroundColor: colors,\n"
           "      borderColor: '#ffffff',\n"
           "      borderWidth: 2\n"
           "    });\n"
           "  }\n"
           "  if (showInner) {\n"
           "    datasets.push({\n"
           "      label: D.labels.target,\n"
           "      data: targetData,\n"
           "      backgroundColor: colors,\n"
           "      borderColor: '#ffffff',\n"
           "      borderWidth: 2\n"
           "    });\n"
           "  }\n"
           "  var canvas = el('canvas');\n"
           "  if (!canvas || typeof Chart !== 'function') return;\n"
           "  if (pieChart) { pieChart.destroy(); pieChart = null; }\n"
           "  var isDual = (datasets.length === 2);\n"
           "  pieChart = new Chart(canvas.getContext('2d'), {\n"
           "    type: 'doughnut',\n"
           "    data: { labels: labels, datasets: datasets },\n"
           "    options: {\n"
           "      responsive: true,\n"
           "      maintainAspectRatio: false,\n"
           "      animation: { duration: 150 },\n"
           "      cutoutPercentage: isDual ? 30 : 0,\n"
           "      legend: { display: false },\n"
           "      tooltips: {\n"
           "        mode: 'nearest',\n"
           "        intersect: true,\n"
           "        backgroundColor: 'rgba(36, 36, 36, 0.94)',\n"
           "        titleMarginBottom: 8,\n"
           "        xPadding: 10,\n"
           "        yPadding: 10,\n"
           "        bodySpacing: 4,\n"
           "        callbacks: {\n"
           "          title: function(items) {\n"
           "            if (!items || !items.length) return '';\n"
           "            var c = currentChildren[items[0].index];\n"
           "            return c ? (c.fullName || c.name) : '';\n"
           "          },\n"
           "          label: function(item, data) {\n"
           "            var dsLabel = data.datasets[item.datasetIndex].label || '';\n"
           "            var c = currentChildren[item.index];\n"
           "            if (!c) return '';\n"
           "            var lines = [];\n"
           "            if (dsLabel === D.labels.actual) {\n"
           "              var pv = posActualSum > 1e-9 ? (100 * Math.max(0, c.actualVal) / posActualSum) : 0;\n"
           "              var pt = D.totalPortfolio > 1e-9 ? (100 * c.actualVal / D.totalPortfolio) : 0;\n"
           "              lines.push(D.labels.actual + ': ' + fmtCur(c.actualVal) + ' (' + fmtPct(pv) + ' view / ' + fmtPct(pt) + ' total)');\n"
           "              if (c.hasTarget) {\n"
           "                lines.push(D.labels.target + ': ' + fmtCur(c.targetVal) + ' (' + fmtPct2(c.targetPct) + ')');\n"
           "                if (!c.isFlexible) lines.push(D.labels.diff + ': ' + fmtSignedCur(c.diffVal));\n"
           "              }\n"
           "            } else {\n"
           "              var tpv = targetPctSum > 1e-6 ? (100 * c.targetPct / targetPctSum) : 0;\n"
           "              lines.push(D.labels.target + ': ' + fmtCur(c.targetVal) + ' (' + fmtPct(tpv) + ' view / ' + fmtPct2(c.targetPct) + ' total)');\n"
           "              if (!c.isFlexible) {\n"
           "                lines.push(D.labels.actual + ': ' + fmtCur(c.actualVal));\n"
           "                lines.push(D.labels.diff + ': ' + fmtSignedCur(c.diffVal));\n"
           "              }\n"
           "            }\n"
           "            if (c.children && c.children.length > 0) lines.push(D.labels.drillTooltip);\n"
           "            return lines;\n"
           "          }\n"
           "        }\n"
           "      },\n"
           "      onHover: function(evt, elements) {\n"
           "        if (elements && elements.length > 0) {\n"
           "          var c = currentChildren[elements[0]._index];\n"
           "          evt.target.style.cursor = (c && c.children && c.children.length > 0) ? 'pointer' : 'default';\n"
           "        } else {\n"
           "          evt.target.style.cursor = 'default';\n"
           "        }\n"
           "      }\n"
           "    }\n"
           "  });\n"
           "  canvas.onclick = function(evt) {\n"
           "    if (!pieChart) return;\n"
           "    var active = pieChart.getElementAtEvent(evt);\n"
           "    if (active && active.length > 0) {\n"
           "      var c = currentChildren[active[0]._index];\n"
           "      if (c && c.children && c.children.length > 0) drillInto(c);\n"
           "    }\n"
           "  };\n"
           "}\n"
           "var cardEl = el('card');\n"
           "if (cardEl) {\n"
           "  var viewBtns = cardEl.querySelectorAll('[data-aa-view]');\n"
           "  for (var i = 0; i < viewBtns.length; i++) {\n"
           "    viewBtns[i].onclick = function() {\n"
           "      state.viewMode = this.getAttribute('data-aa-view');\n"
           "      state.stack = [state.viewMode === 'macro' ? D.macroTree : D.accountTree];\n"
           "      render();\n"
           "    };\n"
           "  }\n"
           "  var metricBtns = cardEl.querySelectorAll('[data-aa-metric]');\n"
           "  for (var j = 0; j < metricBtns.length; j++) {\n"
           "    metricBtns[j].onclick = function() {\n"
           "      state.metricMode = this.getAttribute('data-aa-metric');\n"
           "      render();\n"
           "    };\n"
           "  }\n"
           "}\n"
           "render();\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".aa-pie-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin:10px 0 18px 0; box-sizing:border-box; }\n"
      ".aa-pie-hdr { display:flex; flex-wrap:wrap; justify-content:space-between; align-items:baseline; gap:8px; margin-bottom:8px; }\n"
      ".aa-pie-title { font-weight:600; font-size:1.05em; color:#1f2937; }\n"
      ".aa-pie-summary { font-size:0.88em; color:#374151; }\n"
      ".aa-pie-controls { display:flex; flex-wrap:wrap; gap:10px; align-items:center; justify-content:space-between; margin-bottom:8px; }\n"
      ".aa-btn-group { display:inline-flex; border:1px solid #cbd5e1; border-radius:4px; overflow:hidden; background:#ffffff; }\n"
      ".aa-btn-group button { border:none; border-right:1px solid #cbd5e1; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.85em; cursor:pointer; }\n"
      ".aa-btn-group button:last-child { border-right:none; }\n"
      ".aa-btn-group button.active { background:#1f77b4; color:#ffffff; font-weight:600; }\n"
      ".aa-breadcrumbs { display:flex; flex-wrap:wrap; align-items:center; gap:4px; padding:6px 8px; background:#f3f4f6; border-radius:4px; margin-bottom:8px; font-size:0.88em; }\n"
      ".aa-up-btn { border:1px solid #cbd5e1; background:#ffffff; color:#1f2937; border-radius:3px; padding:2px 8px; cursor:pointer; margin-right:6px; font-size:0.9em; }\n"
      ".aa-bc-link { border:none; background:transparent; color:#1d4ed8; cursor:pointer; padding:2px 4px; text-decoration:underline; font-size:1em; }\n"
      ".aa-bc-current { font-weight:600; color:#111827; padding:2px 4px; }\n"
      ".aa-bc-sep { color:#6b7280; }\n"
      ".aa-drill-hint { margin-left:auto; color:#6b7280; font-size:0.86em; font-style:italic; }\n"
      ".aa-pie-note { padding:6px 10px; margin-bottom:8px; background:#fff8e1; border:1px solid #ffe082; border-radius:4px; font-size:0.85em; color:#5d4037; }\n"
      ".aa-pie-body { display:flex; flex-wrap:wrap; gap:16px; align-items:flex-start; }\n"
      ".aa-pie-left { flex:1 1 320px; min-width:260px; }\n"
      ".aa-ring-caption { text-align:center; font-size:0.82em; color:#4b5563; margin-top:4px; }\n"
      ".aa-pie-right { flex:1 1 360px; overflow-y:auto; border:1px solid #e5e7eb; border-radius:4px; background:#ffffff; }\n"
      ".aa-breakdown-tbl { width:100%; border-collapse:collapse; font-size:0.86em; }\n"
      ".aa-breakdown-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #e2e8f0; position:sticky; top:0; }\n"
      ".aa-breakdown-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".aa-breakdown-tbl th.aa-num, .aa-breakdown-tbl td.aa-num { text-align:right; white-space:nowrap; }\n"
      ".aa-row-drill { cursor:pointer; }\n"
      ".aa-row-drill:hover { background:#eff6ff; }\n"
      ".aa-swatch { display:inline-block; width:10px; height:10px; border-radius:2px; margin-right:6px; vertical-align:middle; }\n"
      ".aa-item-name { vertical-align:middle; }\n"
      ".aa-arrow { color:#1d4ed8; font-weight:600; }\n"
      ".aa-badge { display:inline-block; margin-left:5px; padding:1px 5px; border-radius:3px; font-size:0.78em; vertical-align:middle; }\n"
      ".aa-badge-macro { background:#e0f2fe; color:#0369a1; border:1px solid #bae6fd; }\n"
      ".aa-badge-flex { background:#f1f5f9; color:#475569; border:1px solid #cbd5e1; }\n"
      ".aa-pos { color:#15803d; }\n"
      ".aa-neg { color:#b91c1c; }\n"
      "</style>\n"
      "<div class='aa-pie-card' id='" wid "-card' style='width:" width-css ";'>\n"
      "  <div class='aa-pie-hdr'>\n"
      "    <div class='aa-pie-title'>" (gnc:html-string-sanitize title-text) "</div>\n"
      "    <div class='aa-pie-summary' id='" wid "-summary'></div>\n"
      "  </div>\n"
      "  <div class='aa-pie-controls'>\n"
      (if has-macros?
          (string-append
           "    <div class='aa-btn-group'>\n"
           "      <button type='button' data-aa-view='macro' class='active'>"
           (gnc:html-string-sanitize (G_ "Macro Classes & Portfolio")) "</button>\n"
           "      <button type='button' data-aa-view='account'>"
           (gnc:html-string-sanitize (G_ "Account Tree")) "</button>\n"
           "    </div>\n")
          "")
      "    <div class='aa-btn-group'>\n"
      "      <button type='button' data-aa-metric='actual-target' class='active'>"
      (gnc:html-string-sanitize (G_ "Actual + Target")) "</button>\n"
      "      <button type='button' data-aa-metric='actual'>"
      (gnc:html-string-sanitize (G_ "Actual")) "</button>\n"
      "      <button type='button' data-aa-metric='target'>"
      (gnc:html-string-sanitize (G_ "Target")) "</button>\n"
      "    </div>\n"
      "  </div>\n"
      "  <div class='aa-breadcrumbs' id='" wid "-breadcrumbs'></div>\n"
      "  <div class='aa-pie-note' id='" wid "-note' style='display:none;'></div>\n"
      "  <div class='aa-pie-body'>\n"
      "    <div class='aa-pie-left'>\n"
      "      <div style='position:relative;height:" (number->string canvas-px) "px;'>\n"
      "        <canvas id='" wid "-canvas'></canvas>\n"
      "      </div>\n"
      "      <div class='aa-ring-caption' id='" wid "-ring-caption'></div>\n"
      "    </div>\n"
      "    <div class='aa-pie-right' style='max-height:" (number->string list-max-px) "px;'>\n"
      "      <div id='" wid "-list'></div>\n"
      "    </div>\n"
      "  </div>\n"
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (sort-alloc-tree-rows rows)
  (stable-sort
   rows
   (lambda (a b)
     (let ((flex-a? (assoc-ref a 'isFlex))
           (flex-b? (assoc-ref b 'isFlex)))
       (cond
        ((and flex-a? (not flex-b?)) #f)
        ((and (not flex-a?) flex-b?) #t)
        (else
         (let ((sa (max (abs (assoc-ref a 'actualVal)) (assoc-ref a 'targetVal)))
               (sb (max (abs (assoc-ref b 'actualVal)) (assoc-ref b 'targetVal))))
           (if (> (abs (- sa sb)) 1e-6)
               (> sa sb)
               (let ((ta (assoc-ref a 'targetPct))
                     (tb (assoc-ref b 'targetPct)))
                 (if (> (abs (- ta tb)) 1e-6)
                     (> ta tb)
                     (string<? (assoc-ref a 'name) (assoc-ref b 'name))))))))))))

(define (build-macro-acct-rows acct parent-id depth id-box allowed-fn
                               macro-name macro-eff macro-actual
                               acct->direct acct-end-val total-end-val acct->name)
  (if (not (allowed-fn acct))
      #f
      (let* ((my-id (let ((n (car id-box)))
                      (set-car! id-box (+ n 1))
                      (string-append "r-" (number->string n))))
             (own-val (acct-end-val acct))
             (direct-raw (hash-ref acct->direct acct))
             (has-direct? (number? direct-raw))
             (direct-pct (or direct-raw 0.0))
             (raw-children
              (filter-map
               (lambda (child)
                 (build-macro-acct-rows
                  child my-id (+ depth 1) id-box allowed-fn
                  macro-name macro-eff macro-actual
                  acct->direct acct-end-val total-end-val acct->name))
               (gnc-account-get-children-sorted acct)))
             (children-actual (fold + 0.0 (map (cut assoc-ref <> 'actualVal) raw-children)))
             (children-target-pct (fold + 0.0 (map (cut assoc-ref <> 'targetPct) raw-children)))
             (children-has-target? (any (cut assoc-ref <> 'hasTarget) raw-children))
             (total-actual (+ own-val children-actual))
             (total-target-pct (+ direct-pct children-target-pct))
             (has-target? (or has-direct? children-has-target?))
             (need-direct-leaf?
              (and (pair? raw-children)
                   (or (> (abs own-val) 1e-6)
                       (and has-direct? children-has-target?))))
             (short-name (acct->name acct))
             (full-name (gnc-account-get-full-name acct))
             (direct-leaf
              (and need-direct-leaf?
                   (let* ((did (let ((n (car id-box)))
                                 (set-car! id-box (+ n 1))
                                 (string-append "r-" (number->string n))))
                          (d-tgt-val (* total-end-val (/ direct-pct 100.0)))
                          (d-act-pct (if (> (abs total-end-val) 1e-9)
                                         (* 100.0 (/ own-val total-end-val))
                                         0.0))
                          (d-has-tgt has-direct?)
                          (d-diff (- own-val d-tgt-val)))
                     `((id . ,did)
                       (parentId . ,my-id)
                       (rowType . account)
                       (depth . ,(+ depth 1))
                       (name . ,(format #f (G_ "~a (Direct)") short-name))
                       (fullName . ,(format #f (G_ "~a (Direct)") full-name))
                       (macroName . ,macro-name)
                       (isFlex . #f)
                       (isDirectLeaf . #t)
                       (hasTarget . ,d-has-tgt)
                       (targetPct . ,direct-pct)
                       (targetPctOfMacro . ,(if (> macro-eff 1e-6)
                                                (* 100.0 (/ direct-pct macro-eff))
                                                0.0))
                       (targetVal . ,d-tgt-val)
                       (actualVal . ,own-val)
                       (actualPct . ,d-act-pct)
                       (actualPctOfMacro . ,(if (> (abs macro-actual) 1e-9)
                                                (* 100.0 (/ own-val macro-actual))
                                                0.0))
                       (diffVal . ,d-diff)
                       (diffPctPts . ,(- d-act-pct direct-pct))
                       (relDiffPct . ,(if (> (abs d-tgt-val) 1e-9)
                                          (* 100.0 (/ d-diff d-tgt-val))
                                          0.0))
                       (children . ())))))
             (final-children
              (sort-alloc-tree-rows
               (if direct-leaf (cons direct-leaf raw-children) raw-children)))
             (target-val (* total-end-val (/ total-target-pct 100.0)))
             (actual-pct (if (> (abs total-end-val) 1e-9)
                             (* 100.0 (/ total-actual total-end-val))
                             0.0))
             (diff-val (- total-actual target-val)))
        (if (and (> depth 1)
                 (<= (abs total-actual) 1e-6)
                 (not has-target?)
                 (null? final-children))
            #f
            `((id . ,my-id)
              (parentId . ,parent-id)
              (rowType . account)
              (depth . ,depth)
              (name . ,short-name)
              (fullName . ,full-name)
              (macroName . ,macro-name)
              (isFlex . #f)
              (isDirectLeaf . #f)
              (hasTarget . ,has-target?)
              (targetPct . ,total-target-pct)
              (targetPctOfMacro . ,(if (> macro-eff 1e-6)
                                       (* 100.0 (/ total-target-pct macro-eff))
                                       0.0))
              (targetVal . ,target-val)
              (actualVal . ,total-actual)
              (actualPct . ,actual-pct)
              (actualPctOfMacro . ,(if (> (abs macro-actual) 1e-9)
                                       (* 100.0 (/ total-actual macro-actual))
                                       0.0))
              (diffVal . ,diff-val)
              (diffPctPts . ,(- actual-pct total-target-pct))
              (relDiffPct . ,(if (> (abs target-val) 1e-9)
                                 (* 100.0 (/ diff-val target-val))
                                 0.0))
              (children . ,final-children))))))

(define (build-macro-alloc-tree-data active-macro-nodes acct->direct acct->eff-macro
                                     acct-end-val total-end-val acct->name)
  (let ((id-box (list 0)))
    (map
     (lambda (m idx)
       (let* ((mname (macro-name m))
              (mid (string-append "m-" (number->string idx)))
              (macro-eff (macro-effective m))
              (macro-actual (macro-actual-val m))
              (allowed-fn
               (lambda (x)
                 (equal? (hash-ref acct->eff-macro (gncAccountGetGUID x)) mname)))
              (member-rows
               (filter-map
                (lambda (a)
                  (build-macro-acct-rows
                   a mid 1 id-box allowed-fn mname macro-eff macro-actual
                   acct->direct acct-end-val total-end-val acct->name))
                (macro-assigned-accts m)))
              (members-tgt-sum (fold + 0.0 (map (cut assoc-ref <> 'targetPct) member-rows)))
              (any-member-has-target? (any (cut assoc-ref <> 'hasTarget) member-rows))
              (slack-pct (max 0.0 (- macro-eff members-tgt-sum)))
              (flex-row
               (and any-member-has-target?
                    (> slack-pct 0.01)
                    (let ((fid (let ((n (car id-box)))
                                 (set-car! id-box (+ n 1))
                                 (string-append "r-" (number->string n))))
                          (sval (* total-end-val (/ slack-pct 100.0))))
                      `((id . ,fid)
                        (parentId . ,mid)
                        (rowType . flexible)
                        (depth . 1)
                        (name . ,(G_ "Unassigned Target (Flexible)"))
                        (fullName . ,(G_ "Unassigned Target (Flexible)"))
                        (macroName . ,mname)
                        (isFlex . #t)
                        (hasTarget . #t)
                        (targetPct . ,slack-pct)
                        (targetPctOfMacro . ,(if (> macro-eff 1e-6)
                                                 (* 100.0 (/ slack-pct macro-eff))
                                                 0.0))
                        (targetVal . ,sval)
                        (actualVal . 0.0)
                        (actualPct . 0.0)
                        (actualPctOfMacro . 0.0)
                        (diffVal . 0.0)
                        (diffPctPts . 0.0)
                        (relDiffPct . 0.0)
                        (children . ())))))
              (final-children
               (sort-alloc-tree-rows
                (if flex-row (cons flex-row member-rows) member-rows))))
         `((id . ,mid)
           (parentId . #f)
           (rowType . macro)
           (depth . 0)
           (name . ,mname)
           (fullName . ,mname)
           (macroName . ,mname)
           (assignedCount . ,(length (macro-assigned-accts m)))
           (explicitTarget . ,(macro-explicit-target m))
           (accountsSum . ,(macro-accounts-sum m))
           (accountsHasTarget . ,(macro-accounts-has-target? m))
           (isFlex . #f)
           (hasTarget . ,(macro-has-target? m))
           (targetPct . ,macro-eff)
           (targetPctOfMacro . 100.0)
           (targetVal . ,(macro-target-val m))
           (actualVal . ,macro-actual)
           (actualPct . ,(macro-actual-pct m))
           (actualPctOfMacro . 100.0)
           (diffVal . ,(macro-diff-val m))
           (diffPctPts . ,(macro-diff-pct-pts m))
           (relDiffPct . ,(macro-rel-diff-pct m))
           (children . ,final-children))))
     active-macro-nodes
     (iota (length active-macro-nodes)))))

(define (flatten-alloc-tree-rows nodes)
  (append-map
   (lambda (n)
     (cons n (flatten-alloc-tree-rows (assoc-ref n 'children))))
   nodes))

(define (eval-rebalance-band has-tgt? is-flex? diff-pp rel-diff band-abs band-rel)
  (cond
   ((or (not has-tgt?) is-flex? (and (<= band-abs 1e-6) (<= band-rel 1e-6)))
    'none)
   ((or (and (> band-abs 1e-6) (> (abs diff-pp) (+ band-abs 1e-6)))
        (and (> band-rel 1e-6) (> (abs rel-diff) (+ band-rel 1e-6))))
    (if (> diff-pp 0.0) 'over 'under))
   (else 'ok)))

(define (js-report-option-sync-snippet)
  (string-append
   "function syncReportOptions(reportId, updates) {\n"
   "  if (typeof reportId !== 'number' || !updates || !updates.length) return;\n"
   "  if (window.webkit && window.webkit.messageHandlers && window.webkit.messageHandlers.gncReportOption) {\n"
   "    window.webkit.messageHandlers.gncReportOption.postMessage(JSON.stringify({ reportId: reportId, updates: updates }));\n"
   "  }\n"
   "}\n"))

(define (make-macro-allocation-tree-table-widget wid report-title end-date report-currency
                                                 width total-end-val total-allocation
                                                 macro-tree-data band-abs-pp band-rel-pct
                                                 report-id opt-res alloc-target-source)
  (let* ((width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (cur-iso (gnc-commodity-get-mnemonic report-currency))
         (cur-sym (gnc-commodity-get-nice-symbol report-currency))
         (opt-ok? (and opt-res (assoc-ref opt-res 'ok)))
         (opt-names (if opt-ok? (vector->list (assoc-ref opt-res 'names)) '()))
         (opt-targets
          (if opt-ok?
              (map (lambda (st)
                     `((key . ,(assoc-ref st 'key))
                       (label . ,(assoc-ref st 'label))
                       (weightsByMacro . ,(map (lambda (mname idx)
                                                 (cons mname
                                                       (* 100.0 (vector-ref (assoc-ref st 'weights) idx))))
                                               opt-names
                                               (iota (length opt-names))))))
                   (vector->list (assoc-ref opt-res 'strategies)))
              '()))
         (target-src-str
          (cond ((symbol? alloc-target-source) (symbol->string alloc-target-source))
                ((string? alloc-target-source) alloc-target-source)
                (else "configured")))
         (matched-opt
          (and (not (string=? target-src-str "configured"))
               (find (lambda (ot) (equal? (assoc-ref ot 'key) target-src-str))
                     opt-targets)))
         (effective-target-src (if matched-opt target-src-str "configured"))
         (flat-rows (flatten-alloc-tree-rows macro-tree-data))
         (resolve-row-eff
          (lambda (row)
            (let* ((is-macro? (eq? (assoc-ref row 'rowType) 'macro))
                   (is-flex? (assoc-ref row 'isFlex))
                   (cfg-has-tgt? (assoc-ref row 'hasTarget))
                   (cfg-tgt-pct (assoc-ref row 'targetPct))
                   (cfg-tgt-pct-m (assoc-ref row 'targetPctOfMacro))
                   (act-val (assoc-ref row 'actualVal))
                   (act-pct (assoc-ref row 'actualPct))
                   (mname (assoc-ref row 'macroName)))
              (if (not matched-opt)
                  (let* ((tgt-val (assoc-ref row 'targetVal))
                         (has-rel-base? (and cfg-has-tgt? (not is-flex?) (> (abs tgt-val) 1e-9))))
                    `((hasTgt . ,cfg-has-tgt?)
                      (tgtPct . ,cfg-tgt-pct)
                      (tgtPctM . ,cfg-tgt-pct-m)
                      (tgtVal . ,tgt-val)
                      (diffVal . ,(assoc-ref row 'diffVal))
                      (diffPp . ,(assoc-ref row 'diffPctPts))
                      (relDiff . ,(assoc-ref row 'relDiffPct))
                      (hasRelBase . ,has-rel-base?)))
                  (let* ((wbm (assoc-ref matched-opt 'weightsByMacro))
                         (macro-tgt (or (assoc-ref wbm mname) 0.0))
                         (eff-has-tgt? (or is-macro? cfg-has-tgt?))
                         (eff-tgt-pct-m (cond (is-macro? 100.0)
                                              (cfg-has-tgt? cfg-tgt-pct-m)
                                              (else 0.0)))
                         (eff-tgt-pct (cond (is-macro? macro-tgt)
                                            (cfg-has-tgt? (* macro-tgt (/ cfg-tgt-pct-m 100.0)))
                                            (else 0.0)))
                         (eff-tgt-val (* total-end-val (/ eff-tgt-pct 100.0)))
                         (eff-diff-val (- act-val eff-tgt-val))
                         (eff-diff-pp (- act-pct eff-tgt-pct))
                         (has-rel-base? (and eff-has-tgt? (not is-flex?) (> (abs eff-tgt-val) 1e-9)))
                         (eff-rel-diff (if has-rel-base?
                                           (* 100.0 (/ eff-diff-val eff-tgt-val))
                                           0.0)))
                    `((hasTgt . ,eff-has-tgt?)
                      (tgtPct . ,eff-tgt-pct)
                      (tgtPctM . ,eff-tgt-pct-m)
                      (tgtVal . ,eff-tgt-val)
                      (diffVal . ,eff-diff-val)
                      (diffPp . ,eff-diff-pp)
                      (relDiff . ,eff-rel-diff)
                      (hasRelBase . ,has-rel-base?)))))))
         (oob-macro-count
          (count (lambda (m)
                   (let ((eff (resolve-row-eff m)))
                     (memq (eval-rebalance-band
                            (assoc-ref eff 'hasTgt)
                            (assoc-ref m 'isFlex)
                            (assoc-ref eff 'diffPp)
                            (assoc-ref eff 'relDiff)
                            band-abs-pp band-rel-pct)
                           '(over under))))
                 macro-tree-data))
         (footer-tgt-pct
          (if (not matched-opt)
              total-allocation
              (fold + 0.0
                    (map (lambda (m)
                           (or (assoc-ref (assoc-ref matched-opt 'weightsByMacro)
                                          (assoc-ref m 'macroName))
                               0.0))
                         macro-tree-data))))
         (footer-tgt-val (* total-end-val (/ footer-tgt-pct 100.0)))
         (footer-diff-val (- total-end-val footer-tgt-val))
         (footer-diff-pp (- 100.0 footer-tgt-pct))
         (footer-rel-diff (if (> (abs footer-tgt-val) 1e-9)
                              (* 100.0 (/ footer-diff-val footer-tgt-val))
                              0.0))
         (rows-payload
          (list->vector
           (map (lambda (row)
                  `((id . ,(assoc-ref row 'id))
                    (macroName . ,(assoc-ref row 'macroName))
                    (isMacro . ,(if (eq? (assoc-ref row 'rowType) 'macro) #t #f))
                    (isFlex . ,(if (assoc-ref row 'isFlex) #t #f))
                    (cfgHasTgt . ,(if (assoc-ref row 'hasTarget) #t #f))
                    (cfgTgtPct . ,(assoc-ref row 'targetPct))
                    (cfgTgtPctM . ,(assoc-ref row 'targetPctOfMacro))
                    (actualVal . ,(assoc-ref row 'actualVal))
                    (actualPct . ,(assoc-ref row 'actualPct))))
                flat-rows)))
         (table-payload
          `((reportId . ,(if (integer? report-id) report-id #f))
            (optionSection . ,pagename-allocation)
            (targetSourceOptionName . ,optname-alloc-target-source)
            (currencyIso . ,cur-iso)
            (currencySymbol . ,cur-sym)
            (totalEndVal . ,total-end-val)
            (totalAllocation . ,total-allocation)
            (initialTargetSource . ,effective-target-src)
            (optTargets . ,(list->vector opt-targets))
            (rows . ,rows-payload)
            (labels . ((macroWord . ,(G_ "macro"))))))
         (table-json-str (gnc:substring-replace
                          (scm->json-string table-payload #:pretty #f)
                          "</" "<\\/"))
         (target-select-html
          (if (null? opt-targets)
              ""
              (string-append
               "<label class='aa-band-lbl'>"
               (gnc:html-string-sanitize (G_ "Target"))
               " <select id='" wid "-target-src' class='aa-alloc-select'>\n"
               "<option value='configured'"
               (if (string=? effective-target-src "configured") " selected='selected'" "")
               ">"
               (gnc:html-string-sanitize (G_ "Configured Targets")) "</option>\n"
               (string-concatenate
                (map (lambda (ot)
                       (let ((k (assoc-ref ot 'key))
                             (lbl (assoc-ref ot 'label)))
                         (string-append
                          "<option value='" (gnc:html-string-sanitize k) "'"
                          (if (equal? k effective-target-src) " selected='selected'" "")
                          ">"
                          (gnc:html-string-sanitize lbl) "</option>\n")))
                     opt-targets))
               "</select></label>\n")))
         (rows-html
          (string-concatenate
           (map
            (lambda (row)
              (let* ((rid (assoc-ref row 'id))
                     (pid (assoc-ref row 'parentId))
                     (depth (assoc-ref row 'depth))
                     (is-macro? (eq? (assoc-ref row 'rowType) 'macro))
                     (is-flex? (assoc-ref row 'isFlex))
                     (has-children? (pair? (assoc-ref row 'children)))
                     (eff (resolve-row-eff row))
                     (has-tgt? (assoc-ref eff 'hasTgt))
                     (tgt-pct (assoc-ref eff 'tgtPct))
                     (tgt-pct-m (assoc-ref eff 'tgtPctM))
                     (tgt-val (assoc-ref eff 'tgtVal))
                     (act-val (assoc-ref row 'actualVal))
                     (act-pct (assoc-ref row 'actualPct))
                     (act-pct-m (assoc-ref row 'actualPctOfMacro))
                     (diff-val (assoc-ref eff 'diffVal))
                     (diff-pp (assoc-ref eff 'diffPp))
                     (rel-diff (assoc-ref eff 'relDiff))
                     (has-rel-base? (assoc-ref eff 'hasRelBase))
                     (band-st (eval-rebalance-band has-tgt? is-flex? diff-pp rel-diff
                                                   band-abs-pp band-rel-pct))
                     (band-html
                      (case band-st
                        ((ok) (string-append "<span class='aa-band aa-band-ok'>"
                                             (gnc:html-string-sanitize (G_ "OK"))
                                             "</span>"))
                        ((over) (string-append "<span class='aa-band aa-band-over'>"
                                               (gnc:html-string-sanitize (G_ "Over"))
                                               "</span>"))
                        ((under) (string-append "<span class='aa-band aa-band-under'>"
                                                (gnc:html-string-sanitize (G_ "Under"))
                                                "</span>"))
                        (else "—")))
                     (diff-cls
                      (cond ((or (not has-tgt?) is-flex?) "")
                            ((> diff-val 0.005) " aa-pos")
                            ((< diff-val -0.005) " aa-neg")
                            (else "")))
                     (row-cls
                      (string-append
                       "aa-alloc-row "
                       (if is-macro? "aa-alloc-macro" "aa-alloc-child")
                       (if has-children? " aa-has-kids" "")
                       (if is-flex? " aa-alloc-flex" "")))
                     (pad-px (+ 8 (* depth 18)))
                     (caret-html
                      (if has-children?
                          "<span class='aa-alloc-caret'>&#9656;</span> "
                          "<span class='aa-alloc-leaf-dot'>&#8226;</span> "))
                     (badge-html
                      (cond
                       ((and is-macro? (> (assoc-ref row 'assignedCount) 0))
                        (let* ((cnt (assoc-ref row 'assignedCount))
                               (exp (assoc-ref row 'explicitTarget))
                               (flex-only? (and (number? exp)
                                                (> exp 1e-6)
                                                (not (assoc-ref row 'accountsHasTarget)))))
                          (string-append
                           " <span class='aa-badge aa-badge-macro'>"
                           (format #f (G_ "~a accts") cnt)
                           "</span>"
                           (if flex-only?
                               (string-append " <span class='aa-badge aa-badge-flex'>"
                                              (gnc:html-string-sanitize (G_ "Flexible"))
                                              "</span>")
                               ""))))
                       (is-flex?
                        (string-append " <span class='aa-badge aa-badge-flex'>"
                                       (gnc:html-string-sanitize (G_ "Flexible"))
                                       "</span>"))
                       (else "")))
                     (tgt-pct-html
                      (cond
                       ((not has-tgt?) "—")
                       (is-macro? (format #f "~,2f%" tgt-pct))
                       (else
                        (string-append
                         (format #f "~,2f%" tgt-pct)
                         " <span class='aa-sub-pct'>("
                         (format #f "~,1f%" tgt-pct-m)
                         " " (gnc:html-string-sanitize (G_ "macro"))
                         ")</span>"))))
                     (tgt-val-str
                      (if has-tgt?
                          (gnc:html-string-sanitize
                           (gnc:monetary->string (float->monetary report-currency tgt-val)))
                          "—"))
                     (act-val-str
                      (if is-flex?
                          "—"
                          (gnc:html-string-sanitize
                           (gnc:monetary->string (float->monetary report-currency act-val)))))
                     (act-pct-html
                      (cond
                       (is-flex? "—")
                       (is-macro? (format #f "~,2f%" act-pct))
                       (else
                        (string-append
                         (format #f "~,2f%" act-pct)
                         " <span class='aa-sub-pct'>("
                         (format #f "~,1f%" act-pct-m)
                         " " (gnc:html-string-sanitize (G_ "macro"))
                         ")</span>"))))
                     (diff-str
                      (if (and has-tgt? (not is-flex?))
                          (gnc:html-string-sanitize
                           (format-signed-currency report-currency diff-val))
                          "—"))
                     (diff-pp-str
                      (if (and has-tgt? (not is-flex?))
                          (gnc:html-string-sanitize (format-signed-pct diff-pp 2))
                          "—"))
                     (rel-diff-str
                      (if has-rel-base?
                          (gnc:html-string-sanitize (format-signed-pct rel-diff 2))
                          "—")))
                (string-append
                 "<tr class='" row-cls "'"
                 " data-row-id='" rid "'"
                 (if pid (string-append " data-parent-id='" pid "'") "")
                 " data-depth='" (number->string depth) "'"
                 " data-has-children='" (if has-children? "1" "0") "'"
                 " data-has-tgt='" (if has-tgt? "1" "0") "'"
                 " data-is-flex='" (if is-flex? "1" "0") "'"
                 " data-diff-pp='" (format #f "~,4f" diff-pp) "'"
                 " data-rel-diff='" (format #f "~,4f" rel-diff) "'"
                 " data-band-status='" (symbol->string band-st) "'"
                 " data-expanded='0'"
                 (if (> depth 0) " style='display:none;'" "")
                 ">"
                 "<td style='padding-left:" (number->string pad-px) "px;'>"
                 caret-html
                 "<span class='aa-alloc-name'>"
                 (gnc:html-string-sanitize (assoc-ref row 'name))
                 "</span>"
                 badge-html
                 "</td>"
                 "<td class='aa-num'>" tgt-pct-html "</td>"
                 "<td class='aa-num'>" tgt-val-str "</td>"
                 "<td class='aa-num'>" act-val-str "</td>"
                 "<td class='aa-num'>" act-pct-html "</td>"
                 "<td class='aa-num" diff-cls "'>" diff-str "</td>"
                 "<td class='aa-num" diff-cls "'>" diff-pp-str "</td>"
                 "<td class='aa-num" diff-cls "'>" rel-diff-str "</td>"
                 "<td class='aa-num aa-band-cell'>" band-html "</td>"
                 "</tr>\n")))
            flat-rows)))
         (js-script
          (string-append
           "(function() {\n"
           "var assetAllocTableData = " table-json-str ";\n"
           "// END_ASSET_ALLOC_TABLE_DATA\n"
           "var D = assetAllocTableData;\n"
           (js-report-option-sync-snippet)
           "var reportId = D.reportId;\n"
           "var OPT_SEC = D.optionSection;\n"
           "var OPT_BAND_ABS = " (scm->json-string optname-band-abs-pp) ";\n"
           "var OPT_BAND_REL = " (scm->json-string optname-band-rel-pct) ";\n"
           "var OPT_TARGET_SRC = D.targetSourceOptionName;\n"
           "var hasIntl = (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function');\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var absV = Math.abs(v);\n"
           "  if (hasIntl) {\n"
           "    try { return sign + absV.toLocaleString(undefined, {style:'currency', currency:D.currencyIso}); } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + absV.toFixed(2);\n"
           "}\n"
           "function fmtSignedCur(v) {\n"
           "  if (Math.abs(v) < 0.004) return fmtCur(0.0);\n"
           "  return (v > 0.0 ? '+' : '') + fmtCur(v);\n"
           "}\n"
           "function fmtSignedPct(v, dec) {\n"
           "  var eps = 0.5 / Math.pow(10, dec);\n"
           "  var c = Math.abs(v) < eps ? 0.0 : v;\n"
           "  return (c > 0.0 ? '+' : '') + c.toFixed(dec) + '%';\n"
           "}\n"
           "var tbl = document.getElementById('" wid "-tbl');\n"
           "if (!tbl) return;\n"
           "var tbody = tbl.querySelector('tbody');\n"
           "if (!tbody) return;\n"
           "var rows = tbody.querySelectorAll('tr.aa-alloc-row');\n"
           "var expandState = {};\n"
           "var oobOnly = false;\n"
           "var LBL = {\n"
           "  ok: " (scm->json-string (G_ "OK")) ",\n"
           "  over: " (scm->json-string (G_ "Over")) ",\n"
           "  under: " (scm->json-string (G_ "Under")) ",\n"
           "  oobPrefix: " (scm->json-string (G_ "Out of Band")) "\n"
           "};\n"
           "for (var i = 0; i < rows.length; i++) {\n"
           "  expandState[rows[i].getAttribute('data-row-id')] = false;\n"
           "}\n"
           "function evalBand(r, absB, relB) {\n"
           "  if (r.getAttribute('data-has-tgt') !== '1' || r.getAttribute('data-is-flex') === '1' || (absB <= 1e-6 && relB <= 1e-6)) return 'none';\n"
           "  var dp = parseFloat(r.getAttribute('data-diff-pp') || '0');\n"
           "  var rd = parseFloat(r.getAttribute('data-rel-diff') || '0');\n"
           "  if ((absB > 1e-6 && Math.abs(dp) > absB + 1e-6) || (relB > 1e-6 && Math.abs(rd) > relB + 1e-6)) {\n"
           "    return dp > 0 ? 'over' : 'under';\n"
           "  }\n"
           "  return 'ok';\n"
           "}\n"
           "function refreshBands() {\n"
           "  var absEl = document.getElementById('" wid "-band-abs');\n"
           "  var relEl = document.getElementById('" wid "-band-rel');\n"
           "  var absB = absEl ? Math.max(0.0, parseFloat((absEl.value || '0').replace(',', '.')) || 0.0) : 0.0;\n"
           "  var relB = relEl ? Math.max(0.0, parseFloat((relEl.value || '0').replace(',', '.')) || 0.0) : 0.0;\n"
           "  var oobCnt = 0;\n"
           "  for (var i = 0; i < rows.length; i++) {\n"
           "    var r = rows[i], st = evalBand(r, absB, relB);\n"
           "    r.setAttribute('data-band-status', st);\n"
           "    if (!r.getAttribute('data-parent-id') && (st === 'over' || st === 'under')) oobCnt++;\n"
           "    var cell = r.querySelector('.aa-band-cell');\n"
           "    if (cell) {\n"
           "      if (st === 'ok') cell.innerHTML = '<span class=\"aa-band aa-band-ok\"></span>';\n"
           "      else if (st === 'over') cell.innerHTML = '<span class=\"aa-band aa-band-over\"></span>';\n"
           "      else if (st === 'under') cell.innerHTML = '<span class=\"aa-band aa-band-under\"></span>';\n"
           "      else cell.textContent = '—';\n"
           "      var sp = cell.querySelector('.aa-band');\n"
           "      if (sp) sp.textContent = LBL[st];\n"
           "    }\n"
           "  }\n"
           "  var oobBtn = document.getElementById('" wid "-oob-btn');\n"
           "  if (oobBtn) {\n"
           "    oobBtn.textContent = LBL.oobPrefix + ' (' + oobCnt + ')';\n"
           "    oobBtn.classList.toggle('active', oobOnly);\n"
           "  }\n"
           "}\n"
           "function syncVisibility() {\n"
           "  var vis = {};\n"
           "  for (var i = 0; i < rows.length; i++) {\n"
           "    var r = rows[i], id = r.getAttribute('data-row-id'), pid = r.getAttribute('data-parent-id');\n"
           "    var st = r.getAttribute('data-band-status');\n"
           "    var show = !pid ? (!oobOnly || st === 'over' || st === 'under') : !!(vis[pid] && expandState[pid]);\n"
           "    vis[id] = show;\n"
           "    r.style.display = show ? '' : 'none';\n"
           "    var isOpen = !!expandState[id];\n"
           "    r.setAttribute('data-expanded', isOpen ? '1' : '0');\n"
           "    var caret = r.querySelector('.aa-alloc-caret');\n"
           "    if (caret) caret.textContent = isOpen ? '\\u25be' : '\\u25b8';\n"
           "  }\n"
           "}\n"
           "for (var i = 0; i < rows.length; i++) {\n"
           "  if (rows[i].getAttribute('data-has-children') === '1') {\n"
           "    rows[i].onclick = function() {\n"
           "      var id = this.getAttribute('data-row-id');\n"
           "      expandState[id] = !expandState[id];\n"
           "      syncVisibility();\n"
           "    };\n"
           "  }\n"
           "}\n"
           "var expBtn = document.getElementById('" wid "-expand');\n"
           "var colBtn = document.getElementById('" wid "-collapse');\n"
           "var oobBtn = document.getElementById('" wid "-oob-btn');\n"
           "var absEl = document.getElementById('" wid "-band-abs');\n"
           "var relEl = document.getElementById('" wid "-band-rel');\n"
           "if (expBtn) expBtn.onclick = function() {\n"
           "  for (var i = 0; i < rows.length; i++) expandState[rows[i].getAttribute('data-row-id')] = true;\n"
           "  syncVisibility();\n"
           "};\n"
           "if (colBtn) colBtn.onclick = function() {\n"
           "  for (var i = 0; i < rows.length; i++) expandState[rows[i].getAttribute('data-row-id')] = false;\n"
           "  syncVisibility();\n"
           "};\n"
           "if (oobBtn) oobBtn.onclick = function() { oobOnly = !oobOnly; refreshBands(); syncVisibility(); };\n"
           "function syncBands() {\n"
           "  var absB = absEl ? Math.max(0.0, parseFloat((absEl.value || '0').replace(',', '.')) || 0.0) : 0.0;\n"
           "  var relB = relEl ? Math.max(0.0, parseFloat((relEl.value || '0').replace(',', '.')) || 0.0) : 0.0;\n"
           "  syncReportOptions(reportId, [\n"
           "    { section: OPT_SEC, name: OPT_BAND_ABS, value: absB },\n"
           "    { section: OPT_SEC, name: OPT_BAND_REL, value: relB }\n"
           "  ]);\n"
           "}\n"
           "if (absEl) { absEl.oninput = function() { refreshBands(); syncVisibility(); syncBands(); }; absEl.onchange = syncBands; }\n"
           "if (relEl) { relEl.oninput = function() { refreshBands(); syncVisibility(); syncBands(); }; relEl.onchange = syncBands; }\n"
           "function findOptTarget(key) {\n"
           "  if (!key || key === 'configured' || !D.optTargets) return null;\n"
           "  for (var i = 0; i < D.optTargets.length; i++) if (D.optTargets[i].key === key) return D.optTargets[i];\n"
           "  return null;\n"
           "}\n"
           "function applyTargetSource(srcKey, persist) {\n"
           "  var opt = findOptTarget(srcKey);\n"
           "  var wbm = opt ? opt.weightsByMacro : null;\n"
           "  var totalEndVal = D.totalEndVal || 0.0;\n"
           "  for (var i = 0; i < rows.length && D.rows && i < D.rows.length; i++) {\n"
           "    var r = rows[i], rData = D.rows[i];\n"
           "    var effHasTgt = rData.cfgHasTgt, effTgtPct = rData.cfgTgtPct, effTgtPctM = rData.cfgTgtPctM;\n"
           "    if (wbm) {\n"
           "      var mTgt = wbm.hasOwnProperty(rData.macroName) ? wbm[rData.macroName] : 0.0;\n"
           "      if (rData.isMacro) { effHasTgt = true; effTgtPct = mTgt; effTgtPctM = 100.0; }\n"
           "      else if (rData.cfgHasTgt) { effHasTgt = true; effTgtPctM = rData.cfgTgtPctM; effTgtPct = mTgt * (effTgtPctM / 100.0); }\n"
           "      else { effHasTgt = false; effTgtPct = 0.0; effTgtPctM = 0.0; }\n"
           "    }\n"
           "    var effTgtVal = totalEndVal * (effTgtPct / 100.0);\n"
           "    var effDiffVal = rData.actualVal - effTgtVal;\n"
           "    var effDiffPp = rData.actualPct - effTgtPct;\n"
           "    var hasRelBase = (effHasTgt && !rData.isFlex && Math.abs(effTgtVal) > 1e-9);\n"
           "    var effRelDiff = hasRelBase ? (100.0 * effDiffVal / effTgtVal) : 0.0;\n"
           "    r.setAttribute('data-has-tgt', effHasTgt ? '1' : '0');\n"
           "    r.setAttribute('data-diff-pp', effDiffPp.toFixed(4));\n"
           "    r.setAttribute('data-rel-diff', effRelDiff.toFixed(4));\n"
           "    var tds = r.querySelectorAll('td');\n"
           "    if (tds.length >= 9) {\n"
           "      if (!effHasTgt) tds[1].textContent = '—';\n"
           "      else if (rData.isMacro) tds[1].textContent = effTgtPct.toFixed(2) + '%';\n"
           "      else {\n"
           "        tds[1].innerHTML = effTgtPct.toFixed(2) + \"% <span class='aa-sub-pct'></span>\";\n"
           "        var subSp = tds[1].querySelector('.aa-sub-pct');\n"
           "        if (subSp) subSp.textContent = '(' + effTgtPctM.toFixed(1) + '% ' + D.labels.macroWord + ')';\n"
           "      }\n"
           "      tds[2].textContent = effHasTgt ? fmtCur(effTgtVal) : '—';\n"
           "      var showDiff = (effHasTgt && !rData.isFlex);\n"
           "      tds[5].textContent = showDiff ? fmtSignedCur(effDiffVal) : '—';\n"
           "      tds[6].textContent = showDiff ? fmtSignedPct(effDiffPp, 2) : '—';\n"
           "      tds[7].textContent = hasRelBase ? fmtSignedPct(effRelDiff, 2) : '—';\n"
           "      var signCls = (!showDiff) ? '' : (effDiffVal > 0.005 ? 'aa-pos' : (effDiffVal < -0.005 ? 'aa-neg' : ''));\n"
           "      for (var ci = 5; ci <= 7; ci++) {\n"
           "        tds[ci].classList.remove('aa-pos', 'aa-neg');\n"
           "        if (signCls) tds[ci].classList.add(signCls);\n"
           "      }\n"
           "    }\n"
           "  }\n"
           "  var tfootRow = tbl.querySelector('tfoot tr');\n"
           "  if (tfootRow) {\n"
           "    var ftds = tfootRow.querySelectorAll('td');\n"
           "    var fTgtPct = D.totalAllocation;\n"
           "    if (wbm && D.rows) {\n"
           "      fTgtPct = 0.0;\n"
           "      for (var i = 0; i < D.rows.length; i++) if (D.rows[i].isMacro && wbm.hasOwnProperty(D.rows[i].macroName)) fTgtPct += wbm[D.rows[i].macroName];\n"
           "    }\n"
           "    var fTgtVal = totalEndVal * (fTgtPct / 100.0), fDiffVal = totalEndVal - fTgtVal, fDiffPp = 100.0 - fTgtPct;\n"
           "    if (ftds.length >= 8) {\n"
           "      ftds[1].textContent = fTgtPct.toFixed(2) + '%';\n"
           "      ftds[2].textContent = fmtCur(fTgtVal);\n"
           "      ftds[5].textContent = Math.abs(fDiffVal) < 0.004 ? fmtCur(0.0) : fmtSignedCur(fDiffVal);\n"
           "      ftds[6].textContent = Math.abs(fDiffPp) < 0.005 ? '0.00%' : fmtSignedPct(fDiffPp, 2);\n"
           "      ftds[7].textContent = Math.abs(fTgtVal) > 1e-9 ? (Math.abs(fDiffVal) < 0.004 ? '0.00%' : fmtSignedPct(100.0 * fDiffVal / fTgtVal, 2)) : '—';\n"
           "    }\n"
           "  }\n"
           "  refreshBands();\n"
           "  syncVisibility();\n"
           "  if (persist) syncReportOptions(reportId, [{ section: OPT_SEC, name: OPT_TARGET_SRC, value: srcKey || 'configured' }]);\n"
           "}\n"
           "var targetSel = document.getElementById('" wid "-target-src');\n"
           "if (targetSel) targetSel.onchange = function() { applyTargetSource(this.value, true); };\n"
           "if (typeof window !== 'undefined' && typeof window.addEventListener === 'function') {\n"
           "  window.addEventListener('aa-opt-strategies-updated', function(ev) {\n"
           "    if (!ev || !ev.detail || !ev.detail.strategies || !D.optTargets) return;\n"
           "    var namesArr = ev.detail.names || [], stratsArr = ev.detail.strategies;\n"
           "    var incomingKeys = {};\n"
           "    for (var s = 0; s < stratsArr.length; s++) {\n"
           "      var st = stratsArr[s];\n"
           "      if (!st || !st.key) continue;\n"
           "      incomingKeys[st.key] = true;\n"
           "      var nextMap = {};\n"
           "      if (st.weights) {\n"
           "        for (var j = 0; j < namesArr.length && j < st.weights.length; j++) nextMap[namesArr[j]] = st.weights[j] * 100.0;\n"
           "      }\n"
           "      var ot = findOptTarget(st.key);\n"
           "      if (ot) {\n"
           "        ot.weightsByMacro = nextMap;\n"
           "        if (st.label) ot.label = st.label;\n"
           "      } else {\n"
           "        D.optTargets.push({ key: st.key, label: st.label || st.key, weightsByMacro: nextMap });\n"
           "      }\n"
           "      if (targetSel) {\n"
           "        var optEl = null;\n"
           "        for (var oi = 0; oi < targetSel.options.length; oi++) {\n"
           "          if (targetSel.options[oi].value === st.key) { optEl = targetSel.options[oi]; break; }\n"
           "        }\n"
           "        if (!optEl) {\n"
           "          optEl = document.createElement('option');\n"
           "          optEl.value = st.key;\n"
           "          targetSel.appendChild(optEl);\n"
           "        }\n"
           "        optEl.textContent = st.label || st.key;\n"
           "      }\n"
           "    }\n"
           "    for (var ti = D.optTargets.length - 1; ti >= 0; ti--) {\n"
           "      if (!incomingKeys[D.optTargets[ti].key]) D.optTargets.splice(ti, 1);\n"
           "    }\n"
           "    if (targetSel) {\n"
           "      var prevVal = targetSel.value;\n"
           "      for (var oi = targetSel.options.length - 1; oi >= 0; oi--) {\n"
           "        var ov = targetSel.options[oi].value;\n"
           "        if (ov && ov !== 'configured' && !incomingKeys[ov]) targetSel.remove(oi);\n"
           "      }\n"
           "      if (prevVal && prevVal !== 'configured' && !incomingKeys[prevVal]) {\n"
           "        targetSel.value = 'configured';\n"
           "        applyTargetSource('configured', true);\n"
           "      } else if (targetSel.value && targetSel.value !== 'configured') {\n"
           "        applyTargetSource(targetSel.value, false);\n"
           "      }\n"
           "    }\n"
           "  });\n"
           "}\n"
           "refreshBands();\n"
           "syncVisibility();\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      "<style type='text/css'>\n"
      ".aa-alloc-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin:10px 0 18px 0; box-sizing:border-box; }\n"
      ".aa-alloc-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:8px; }\n"
      ".aa-alloc-title { font-weight:600; font-size:1.0em; color:#1f2937; }\n"
      ".aa-alloc-hint { font-size:0.84em; color:#4b5563; font-style:italic; }\n"
      ".aa-alloc-actions { display:flex; gap:6px; align-items:center; flex-wrap:wrap; }\n"
      ".aa-alloc-actions button { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:3px 9px; font-size:0.84em; cursor:pointer; }\n"
      ".aa-alloc-actions button:hover { background:#eff6ff; border-color:#93c5fd; }\n"
      ".aa-alloc-actions button.active { background:#b91c1c; border-color:#991b1b; color:#ffffff; font-weight:600; }\n"
      ".aa-band-lbl { font-size:0.82em; color:#334155; display:inline-flex; align-items:center; gap:4px; }\n"
      ".aa-alloc-select { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 6px; font-size:0.95em; }\n"
      ".aa-band-input { width:56px; padding:2px 4px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; }\n"
      ".aa-band { display:inline-block; padding:1px 7px; border-radius:10px; font-size:0.80em; font-weight:600; }\n"
      ".aa-band-ok { background:#dcfce7; color:#166534; border:1px solid #86efac; }\n"
      ".aa-band-over { background:#fef3c7; color:#92400e; border:1px solid #fcd34d; }\n"
      ".aa-band-under { background:#fee2e2; color:#991b1b; border:1px solid #fca5a5; }\n"
      ".aa-alloc-tbl { width:100%; border-collapse:collapse; font-size:0.88em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".aa-alloc-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".aa-alloc-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".aa-alloc-tbl th.aa-num, .aa-alloc-tbl td.aa-num { text-align:right; white-space:nowrap; }\n"
      ".aa-alloc-macro { font-weight:600; background:#f8fafc; color:#0f172a; }\n"
      ".aa-has-kids { cursor:pointer; }\n"
      ".aa-has-kids:hover { background:#eff6ff; }\n"
      ".aa-alloc-child { color:#334155; }\n"
      ".aa-alloc-flex { color:#64748b; font-style:italic; }\n"
      ".aa-alloc-caret { display:inline-block; width:12px; color:#1d4ed8; font-weight:bold; }\n"
      ".aa-alloc-leaf-dot { display:inline-block; width:12px; color:#94a3b8; }\n"
      ".aa-sub-pct { font-size:0.86em; color:#64748b; }\n"
      ".aa-alloc-total td { font-weight:600; background:#f1f5f9; border-top:2px solid #cbd5e1; }\n"
      "</style>\n"
      "<div class='aa-alloc-card' id='" wid "-card' style='width:" width-css ";'>\n"
      "  <div class='aa-alloc-hdr'>\n"
      "    <div>\n"
      "      <span class='aa-alloc-title'>" (gnc:html-string-sanitize (format #f (G_ "Macro Class & Component Account Allocations (~a)") (qof-print-date end-date))) "</span>\n"
      "      <span class='aa-alloc-hint'> — " (gnc:html-string-sanitize (G_ "Click a macro class to inspect its component accounts")) "</span>\n"
      "    </div>\n"
      "    <div class='aa-alloc-actions'>\n"
      target-select-html
      "      <label class='aa-band-lbl'>" (gnc:html-string-sanitize (G_ "Band ±pp"))
      " <input type='number' class='aa-band-input' id='" wid "-band-abs' min='0' max='50' step='0.5' value='" (format #f "~,1f" band-abs-pp) "' /></label>\n"
      "      <label class='aa-band-lbl'>" (gnc:html-string-sanitize (G_ "±% target"))
      " <input type='number' class='aa-band-input' id='" wid "-band-rel' min='0' max='100' step='1' value='" (format #f "~,1f" band-rel-pct) "' /></label>\n"
      "      <button type='button' id='" wid "-oob-btn'>" (gnc:html-string-sanitize (format #f (G_ "Out of Band (~a)") oob-macro-count)) "</button>\n"
      "      <button type='button' id='" wid "-expand'>" (gnc:html-string-sanitize (G_ "Expand All")) "</button>\n"
      "      <button type='button' id='" wid "-collapse'>" (gnc:html-string-sanitize (G_ "Collapse All")) "</button>\n"
      "    </div>\n"
      "  </div>\n"
      "  <div style='overflow-x:auto;'>\n"
      "    <table class='aa-alloc-tbl' id='" wid "-tbl'>\n"
      "      <thead><tr>"
      "<th>" (gnc:html-string-sanitize (G_ "Macro Class / Account")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Target %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Target Value")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Actual Value")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Actual %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Difference")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Diff (% pts)")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Diff vs Target")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Status")) "</th>"
      "</tr></thead>\n"
      "      <tbody>\n" rows-html "      </tbody>\n"
      "      <tfoot><tr class='grand-total aa-alloc-total'>"
      "<td>" (gnc:html-string-sanitize (G_ "Total Portfolio")) "</td>"
      "<td class='aa-num'>" (format #f "~,2f%" footer-tgt-pct) "</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency footer-tgt-val))) "</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency total-end-val))) "</td>"
      "<td class='aa-num'>100.00%</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize
                             (if (< (abs footer-diff-val) 0.004)
                                 (gnc:monetary->string (float->monetary report-currency 0.0))
                                 (format-signed-currency report-currency footer-diff-val))) "</td>"
      "<td class='aa-num'>" (if (< (abs footer-diff-pp) 0.005)
                                "0.00%"
                                (gnc:html-string-sanitize (format-signed-pct footer-diff-pp 2))) "</td>"
      "<td class='aa-num'>" (cond
                             ((<= (abs footer-tgt-val) 1e-9) "—")
                             ((< (abs footer-diff-val) 0.004) "0.00%")
                             (else (gnc:html-string-sanitize (format-signed-pct footer-rel-diff 2)))) "</td>"
      "<td class='aa-num'><span class='aa-band aa-band-ok'>" (gnc:html-string-sanitize (G_ "OK")) "</span></td>"
      "</tr></tfoot>\n"
      "    </table>\n"
      "  </div>\n"
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (make-optimization-frontier-widget wid report-title width height opt-result report-id macro-specs hidden-chart-macros-str)
  (let* ((width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (canvas-px
          (max 280
               (if (eq? (car height) 'pixels)
                   (inexact->exact (round (* 0.85 (cdr height))))
                   340)))
         (names-vec (assoc-ref opt-result 'names))
         (min-w-vec (assoc-ref opt-result 'minWeights))
         (max-w-vec (assoc-ref opt-result 'maxWeights))
         (hidden-macros (parse-hidden-chart-macros hidden-chart-macros-str))
         (payload
          `((reportId . ,(if (integer? report-id) report-id #f))
            (macroOptionSection . ,pagename-macro-classes)
            (macroOptionName . ,optname-macro-classes)
            (hiddenChartOptionSection . ,pagename-optimization)
            (hiddenChartOptionName . ,optname-opt-hidden-chart-macros)
            (hiddenChartMacros . ,(list->vector hidden-macros))
            (selectedFrontierOptionSection . ,pagename-optimization)
            (selectedFrontierOptionName . ,optname-opt-selected-frontier)
            (macroSpecs . ,(list->vector
                            (map (lambda (m)
                                   `((name . ,(list-ref m 0))
                                     (targetPct . ,(or (list-ref m 1) #f))
                                     (optMin . ,(or (list-ref m 2) #f))
                                     (optMax . ,(or (list-ref m 3) #f))))
                                 (or macro-specs '()))))
            (names . ,names-vec)
            (numPeriods . ,(assoc-ref opt-result 'numPeriods))
            (periodsPerYear . ,(assoc-ref opt-result 'periodsPerYear))
            (rfSource . ,(assoc-ref opt-result 'rfSource))
            (rfAnnual . ,(assoc-ref opt-result 'rfAnnual))
            (covEstimator . ,(assoc-ref opt-result 'covEstimator))
            (shrinkageLambda . ,(assoc-ref opt-result 'shrinkageLambda))
            (blViewWeight . ,(assoc-ref opt-result 'blViewWeight))
            (rfPeriod . ,(assoc-ref opt-result 'rfPeriod))
            (muPeriod . ,(assoc-ref opt-result 'muPeriod))
            (muBLPeriod . ,(assoc-ref opt-result 'muBLPeriod))
            (covMatrix . ,(assoc-ref opt-result 'covMatrix))
            (minWeights . ,min-w-vec)
            (maxWeights . ,max-w-vec)
            (macroStats . ,(assoc-ref opt-result 'macroStats))
            (strategies . ,(assoc-ref opt-result 'strategies))
            (currentTarget . ,(assoc-ref opt-result 'currentTarget))
            (currentActual . ,(assoc-ref opt-result 'currentActual))
            (frontier . ,(assoc-ref opt-result 'frontier))
            (labels . ((frontier . ,(G_ "Efficient Frontier"))
                       (cdi . ,(G_ "CDI (Risk-Free)"))
                       (fallbackRf . ,(G_ "Fallback Risk-Free Rate"))
                       (macros . ,(G_ "Macro Classes"))
                       (currentTarget . ,(G_ "Current Target"))
                       (currentActual . ,(G_ "Current Actual"))
                       (xAxis . ,(G_ "Annualized Volatility (%)"))
                       (yAxis . ,(G_ "Annualized Return (%)"))
                       (retLbl . ,(G_ "Return"))
                       (volLbl . ,(G_ "Volatility"))
                       (sharpeLbl . ,(G_ "Sharpe"))
                       (divLbl . ,(G_ "Diversification"))
                       (weightsLbl . ,(G_ "Weights"))
                       (sumLabel . ,(G_ "Sum Min / Max"))
                       (errRange . ,(G_ "Values must be between 0% and 100%."))
                       (errMinGtMax . ,(G_ "Min % cannot exceed Max % for a macro class."))
                       (errSumMin . ,(G_ "Sum of Min % bounds cannot exceed 100%."))
                       (errSumMax . ,(G_ "Sum of Max % bounds must be at least 100%."))
                       (selectedFrontier . ,(G_ "Selected Frontier"))
                       (frontierClickHint . ,(G_ "Click any point on the Efficient Frontier curve to select it as a strategy."))
                       (clearSelection . ,(G_ "Clear Selection"))))))
         (json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (title-text (format #f (G_ "~a — Efficient Frontier & Strategies (vs CDI)")
                             report-title))
         (bounds-rows-html
          (string-concatenate
           (map
            (lambda (idx)
              (let ((mname (vector-ref names-vec idx))
                    (lo-pct (* 100.0 (vector-ref min-w-vec idx)))
                    (hi-pct (* 100.0 (vector-ref max-w-vec idx))))
                (string-append
                 "<tr>"
                 "<td class='aa-b-name'>" (gnc:html-string-sanitize mname) "</td>"
                 "<td class='aa-b-cell'><input type='number' class='aa-bound-input' data-bound='min' data-idx='"
                 (number->string idx) "' min='0' max='100' step='1' value='"
                 (format #f "~,1f" lo-pct) "' /></td>"
                 "<td class='aa-b-cell'><input type='number' class='aa-bound-input' data-bound='max' data-idx='"
                 (number->string idx) "' min='0' max='100' step='1' value='"
                 (format #f "~,1f" hi-pct) "' /></td>"
                 "</tr>\n")))
            (iota (vector-length names-vec)))))
         (chart-vis-items-html
          (string-concatenate
           (map
            (lambda (idx)
              (let* ((mname (vector-ref names-vec idx))
                     (checked? (not (member mname hidden-macros))))
                (string-append
                 "<label class='aa-chart-vis-item'>"
                 "<input type='checkbox' class='aa-macro-vis-chk' data-macro-idx='"
                 (number->string idx) "'"
                 (if checked? " checked='checked'" "")
                 " /> "
                 (gnc:html-string-sanitize mname)
                 "</label>\n")))
            (iota (vector-length names-vec)))))
         (js-script
          (string-append
           "(function() {\n"
           "var assetAllocOptData = " json-str ";\n"
           "// END_ASSET_ALLOC_OPT_DATA\n"
           "var D = assetAllocOptData;\n"
           "var wid = '" wid "';\n"
           "var n = D.names.length;\n"
           "var optChart = null;\n"
           "var FRONTIER_DATASET_IDX = 0;\n"
           "var MACRO_DATASET_IDX = 2;\n"
           "var currentFrontier = D.frontier;\n"
           "var baseStrategies = [];\n"
           "var selectedFrontier = null;\n"
           "for (var s0 = 0; s0 < D.strategies.length; s0++) {\n"
           "  if (D.strategies[s0] && D.strategies[s0].key === 'frontier-point') selectedFrontier = D.strategies[s0];\n"
           "  else baseStrategies.push(D.strategies[s0]);\n"
           "}\n"
           "var baseStrats = baseStrategies.slice();\n"
           "function getAllStrats() {\n"
           "  return selectedFrontier ? baseStrats.concat([selectedFrontier]) : baseStrats.slice();\n"
           "}\n"
           "var currentStrats = getAllStrats();\n"
           "var hiddenMacros = {};\n"
           "if (D.hiddenChartMacros && D.hiddenChartMacros.length) {\n"
           "  for (var h = 0; h < D.hiddenChartMacros.length; h++) {\n"
           "    hiddenMacros[D.hiddenChartMacros[h]] = true;\n"
           "  }\n"
           "}\n"
           "function vecDot(a, b) {\n"
           "  var s = 0.0; for (var i = 0; i < a.length; i++) s += a[i] * b[i]; return s;\n"
           "}\n"
           "function vecL2(a) { return Math.sqrt(Math.max(0.0, vecDot(a, a))); }\n"
           "function vecLinfDiff(a, b) {\n"
           "  var m = 0.0; for (var i = 0; i < a.length; i++) { var d = Math.abs(a[i] - b[i]); if (d > m) m = d; } return m;\n"
           "}\n"
           "function vecAddScaled(a, s, b) {\n"
           "  var out = new Array(a.length); for (var i = 0; i < a.length; i++) out[i] = a[i] + s * b[i]; return out;\n"
           "}\n"
           "function matVecMul(m, w) {\n"
           "  var out = new Array(m.length); for (var i = 0; i < m.length; i++) out[i] = vecDot(m[i], w); return out;\n"
           "}\n"
           "function quadForm(m, w) { return vecDot(w, matVecMul(m, w)); }\n"
           "function matTrace(m) { var s = 0.0; for (var i = 0; i < m.length; i++) s += m[i][i]; return s; }\n"
           "function regularizeCov(cov) {\n"
           "  var k = cov.length, avgD = k > 0 ? matTrace(cov) / k : 0.0;\n"
           "  var eps = 1e-10 * Math.max(1e-8, avgD);\n"
           "  var out = new Array(k);\n"
           "  for (var i = 0; i < k; i++) {\n"
           "    out[i] = new Array(k);\n"
           "    for (var j = 0; j < k; j++) {\n"
           "      var sym = 0.5 * (cov[i][j] + cov[j][i]);\n"
           "      out[i][j] = (i === j) ? (sym + eps) : sym;\n"
           "    }\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function clampVal(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }\n"
           "function projectCappedSimplex(v, lo, hi) {\n"
           "  var k = v.length;\n"
           "  var low = v[0] - hi[0], high = v[0] - lo[0];\n"
           "  for (var i = 1; i < k; i++) {\n"
           "    if (v[i] - hi[i] < low) low = v[i] - hi[i];\n"
           "    if (v[i] - lo[i] > high) high = v[i] - lo[i];\n"
           "  }\n"
           "  low -= 1.0; high += 1.0;\n"
           "  var mid = 0.0;\n"
           "  for (var it = 0; it < 64; it++) {\n"
           "    mid = 0.5 * (low + high);\n"
           "    var s = 0.0;\n"
           "    for (var i = 0; i < k; i++) s += clampVal(v[i] - mid, lo[i], hi[i]);\n"
           "    if (s > 1.0) low = mid; else high = mid;\n"
           "  }\n"
           "  var out = new Array(k), tot = 0.0;\n"
           "  for (var i = 0; i < k; i++) { out[i] = clampVal(v[i] - mid, lo[i], hi[i]); tot += out[i]; }\n"
           "  var rem = 1.0 - tot;\n"
           "  for (var i = 0; i < k && Math.abs(rem) > 1e-12; i++) {\n"
           "    var cand = clampVal(out[i] + rem, lo[i], hi[i]);\n"
           "    rem -= (cand - out[i]); out[i] = cand;\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function uniformW(k) { var w = new Array(k); for (var i = 0; i < k; i++) w[i] = 1.0 / k; return w; }\n"
           "function covDiagMin(m) { var mn = null; for (var i = 0; i < m.length; i++) { var d = Math.max(1e-12, m[i][i]); if (mn === null || d < mn) mn = d; } return Math.max(1e-12, mn || 1e-12); }\n"
           "function pgdMin(objGrad, w0, lo, hi, maxIters, initStep, maxStepOpt) {\n"
           "  var w = projectCappedSimplex(w0, lo, hi), step = initStep, maxS = maxStepOpt || (initStep * 64.0);\n"
           "  for (var it = 0; it < maxIters; it++) {\n"
           "    var res = objGrad(w), f = res.f, grad = res.grad;\n"
           "    if (vecL2(grad) < 1e-15) break;\n"
           "    var alpha = step, accepted = false;\n"
           "    for (var bt = 0; bt < 35; bt++) {\n"
           "      var cand = projectCappedSimplex(vecAddScaled(w, -alpha, grad), lo, hi);\n"
           "      var fc = objGrad(cand).f;\n"
           "      var lin = 1e-4 * vecDot(grad, vecAddScaled(cand, -1.0, w));\n"
           "      if (fc - f <= lin || fc - f < -1e-15) {\n"
           "        var diff = vecLinfDiff(cand, w);\n"
           "        w = cand; accepted = true;\n"
           "        if (diff < 1e-10) return w;\n"
           "        step = Math.min(maxS, alpha * 1.5);\n"
           "        break;\n"
           "      }\n"
           "      alpha *= 0.5;\n"
           "    }\n"
           "    if (!accepted) break;\n"
           "  }\n"
           "  return w;\n"
           "}\n"
           "function maximizeLinearBox(mu, lo, hi) {\n"
           "  var k = mu.length, w = new Array(k), rem = 1.0, idxs = new Array(k);\n"
           "  for (var i = 0; i < k; i++) { w[i] = lo[i]; rem -= lo[i]; idxs[i] = i; }\n"
           "  idxs.sort(function(a, b) { return mu[b] - mu[a]; });\n"
           "  rem = Math.max(0.0, rem);\n"
           "  for (var m = 0; m < k && rem > 1e-15; m++) {\n"
           "    var idx = idxs[m], cap = Math.max(0.0, hi[idx] - w[idx]), add = Math.min(rem, cap);\n"
           "    w[idx] += add; rem -= add;\n"
           "  }\n"
           "  return projectCappedSimplex(w, lo, hi);\n"
           "}\n"
           "function smoMinimizeQP(mu, covRaw, gamma, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  if (k <= 1) return uniformW(k);\n"
           "  var w = projectCappedSimplex(uniformW(k), lo, hi), g = new Array(k);\n"
           "  function refreshGrad() {\n"
           "    var sw = matVecMul(cov, w);\n"
           "    for (var i = 0; i < k; i++) g[i] = sw[i] - gamma * mu[i];\n"
           "  }\n"
           "  var tol = 1e-13 * Math.max(1.0, matTrace(cov), Math.abs(gamma) * vecL2(mu));\n"
           "  refreshGrad();\n"
           "  for (var it = 0; it < 3000; it++) {\n"
           "    if (it > 0 && (it % 250) === 0) refreshGrad();\n"
           "    var bi = -1, bj = -1, minG = 1e30, maxG = -1e30;\n"
           "    for (var i = 0; i < k; i++) {\n"
           "      if (w[i] < hi[i] - 1e-12 && g[i] < minG) { minG = g[i]; bi = i; }\n"
           "      if (w[i] > lo[i] + 1e-12 && g[i] > maxG) { maxG = g[i]; bj = i; }\n"
           "    }\n"
           "    if (bi < 0 || bj < 0 || bi === bj || (maxG - minG) <= tol) break;\n"
           "    var denom = Math.max(1e-18, cov[bi][bi] + cov[bj][bj] - 2.0 * cov[bi][bj]);\n"
           "    var dMax = Math.min(hi[bi] - w[bi], w[bj] - lo[bj]);\n"
           "    var d = clampVal((maxG - minG) / denom, 0.0, dMax);\n"
           "    if (d <= 1e-15) break;\n"
           "    w[bi] += d; w[bj] -= d;\n"
           "    for (var m = 0; m < k; m++) g[m] += d * (cov[m][bi] - cov[m][bj]);\n"
           "  }\n"
           "  return projectCappedSimplex(w, lo, hi);\n"
           "}\n"
           "function optMinVariance(covRaw, lo, hi) {\n"
           "  var k = covRaw.length, z = new Array(k); for (var i = 0; i < k; i++) z[i] = 0.0;\n"
           "  return smoMinimizeQP(z, covRaw, 0.0, lo, hi);\n"
           "}\n"
           "function optGamma(mu, covRaw, gamma, lo, hi) {\n"
           "  return smoMinimizeQP(mu, covRaw, gamma, lo, hi);\n"
           "}\n"
           "function optRatioMax(a, covRaw, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  function evalR(w) { return vecDot(a, w) / Math.sqrt(Math.max(1e-18, quadForm(cov, w))); }\n"
           "  function negGrad(w) {\n"
           "    var sw = matVecMul(cov, w), e = vecDot(a, w), v = Math.max(1e-18, vecDot(w, sw)), s = Math.sqrt(v), v32 = v * s;\n"
           "    var g = new Array(k);\n"
           "    for (var i = 0; i < k; i++) g[i] = -(v * a[i] - e * sw[i]) / v32;\n"
           "    return { f: -e / s, grad: g };\n"
           "  }\n"
           "  function runFrom(w0) {\n"
           "    var w = projectCappedSimplex(w0, lo, hi), alpha = 0.5;\n"
           "    for (var it = 0; it < 800; it++) {\n"
           "      var res = negGrad(w), f = res.f, grad = res.grad, gn = vecL2(grad);\n"
           "      if (gn < 1e-15) break;\n"
           "      var dir = new Array(k); for (var i = 0; i < k; i++) dir[i] = grad[i] / gn;\n"
           "      var aStep = alpha, accepted = false;\n"
           "      for (var bt = 0; bt < 35; bt++) {\n"
           "        var cand = projectCappedSimplex(vecAddScaled(w, -aStep, dir), lo, hi);\n"
           "        var fc = negGrad(cand).f;\n"
           "        if (fc < f - 1e-15 || fc - f <= 1e-5 * vecDot(grad, vecAddScaled(cand, -1.0, w))) {\n"
           "          var diff = vecLinfDiff(cand, w); w = cand; accepted = true;\n"
           "          if (diff < 1e-10 && it > 5) return w;\n"
           "          alpha = Math.min(1.0, aStep * 1.3); break;\n"
           "        }\n"
           "        aStep *= 0.5;\n"
           "      }\n"
           "      if (!accepted) break;\n"
           "    }\n"
           "    return w;\n"
           "  }\n"
           "  var wMV = optMinVariance(cov, lo, hi), mx = Math.max(1e-12, vecL2(a)), sc = new Array(k);\n"
           "  for (var i = 0; i < k; i++) sc[i] = 1000.0 * a[i] / mx;\n"
           "  var cands = [projectCappedSimplex(sc, lo, hi), projectCappedSimplex(uniformW(k), lo, hi), wMV];\n"
           "  for (var i = 0; i < k; i++) { var u = new Array(k); for (var j = 0; j < k; j++) u[j] = (i === j) ? 1000.0 : 0.0; cands.push(projectCappedSimplex(u, lo, hi)); }\n"
           "  var pos = []; for (var i = 0; i < cands.length; i++) if (vecDot(a, cands[i]) > 1e-12) pos.push(cands[i]);\n"
           "  var starts = pos.length ? pos : cands, best = cands[0], bestR = evalR(best);\n"
           "  var allCands = cands.slice(0);\n"
           "  for (var i = 0; i < Math.min(4, starts.length); i++) allCands.push(runFrom(starts[i]));\n"
           "  for (var i = 0; i < allCands.length; i++) { var r = evalR(allCands[i]); if (r > bestR) { bestR = r; best = allCands[i]; } }\n"
           "  return best;\n"
           "}\n"
           "function optMaxSharpe(mu, rf, covRaw, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  if (k <= 1) return uniformW(k);\n"
           "  var exc = new Array(k); for (var i = 0; i < k; i++) exc[i] = mu[i] - rf;\n"
           "  var wRatio = optRatioMax(exc, cov, lo, hi);\n"
           "  var wMaxRet = maximizeLinearBox(mu, lo, hi);\n"
           "  function evalSh(w) { return (vecDot(w, mu) - rf) / Math.sqrt(Math.max(1e-18, quadForm(cov, w))); }\n"
           "  if (vecDot(wMaxRet, mu) - rf <= 1e-12) return wRatio;\n"
           "  var eRat = vecDot(wRatio, mu) - rf;\n"
           "  var w = (eRat > 1e-12 && evalSh(wRatio) > evalSh(wMaxRet)) ? wRatio : wMaxRet;\n"
           "  for (var it = 0; it < 25; it++) {\n"
           "    var e = vecDot(w, mu) - rf, v = Math.max(1e-18, quadForm(cov, w));\n"
           "    if (e <= 1e-12) break;\n"
           "    var wNext = smoMinimizeQP(mu, cov, v / e, lo, hi);\n"
           "    if (vecLinfDiff(wNext, w) < 1e-10) { w = wNext; break; }\n"
           "    w = wNext;\n"
           "  }\n"
           "  var best = wRatio;\n"
           "  if (evalSh(wMaxRet) > evalSh(best)) best = wMaxRet;\n"
           "  if (evalSh(w) > evalSh(best)) best = w;\n"
           "  return best;\n"
           "}\n"
           "function optMaxDiv(covRaw, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length, vols = new Array(k);\n"
           "  for (var i = 0; i < k; i++) vols[i] = Math.sqrt(Math.max(1e-14, cov[i][i]));\n"
           "  return optRatioMax(vols, cov, lo, hi);\n"
           "}\n"
           "function optRiskParity(covRaw, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length, trc = 1.0 / k;\n"
           "  var y = new Array(k), initY = 1.0 / Math.sqrt(Math.max(1e-12, matTrace(cov)));\n"
           "  for (var i = 0; i < k; i++) y[i] = initY;\n"
           "  for (var sw = 0; sw < 300; sw++) {\n"
           "    var md = 0.0;\n"
           "    for (var i = 0; i < k; i++) {\n"
           "      var aii = cov[i][i], b = 0.0;\n"
           "      for (var j = 0; j < k; j++) if (j !== i) b += cov[i][j] * y[j];\n"
           "      var yn = (-b + Math.sqrt(Math.max(0.0, b * b + 4.0 * aii / k))) / (2.0 * aii);\n"
           "      md = Math.max(md, Math.abs(yn - y[i])); y[i] = Math.max(1e-15, yn);\n"
           "    }\n"
           "    if (md < 1e-11) break;\n"
           "  }\n"
           "  var ysum = 0.0; for (var i = 0; i < k; i++) ysum += y[i];\n"
           "  var wErc = new Array(k), inB = true;\n"
           "  for (var i = 0; i < k; i++) { wErc[i] = y[i] / ysum; if (wErc[i] < lo[i] - 1e-9 || wErc[i] > hi[i] + 1e-9) inB = false; }\n"
           "  if (inB) return projectCappedSimplex(wErc, lo, hi);\n"
           "  function rcGrad(w) {\n"
           "    var sw = matVecMul(cov, w), v = Math.max(1e-18, vecDot(w, sw)), rcD = new Array(k), obj = 0.0, sRW = 0.0;\n"
           "    for (var i = 0; i < k; i++) { var wgi = w[i] * sw[i], ri = wgi / v - trc; rcD[i] = ri; obj += ri * ri; sRW += ri * wgi; }\n"
           "    var grad = new Array(k);\n"
           "    for (var c = 0; c < k; c++) {\n"
           "      var gc = sw[c], colD = 0.0;\n"
           "      for (var i = 0; i < k; i++) colD += rcD[i] * w[i] * cov[i][c];\n"
           "      grad[c] = (2.0 / v) * ((rcD[c] * gc + colD) - (2.0 * gc / v) * sRW);\n"
           "    }\n"
           "    return { f: obj, grad: grad };\n"
           "  }\n"
           "  var w = projectCappedSimplex(wErc, lo, hi), alpha = 0.25;\n"
           "  for (var it = 0; it < 500; it++) {\n"
           "    var res = rcGrad(w), f = res.f, grad = res.grad, gn = vecL2(grad);\n"
           "    if (gn < 1e-15) break;\n"
           "    var dir = new Array(k); for (var i = 0; i < k; i++) dir[i] = grad[i] / gn;\n"
           "    var aStep = alpha, accepted = false;\n"
           "    for (var bt = 0; bt < 35; bt++) {\n"
           "      var cand = projectCappedSimplex(vecAddScaled(w, -aStep, dir), lo, hi);\n"
           "      var fc = rcGrad(cand).f;\n"
           "      if (fc < f - 1e-15 || fc - f <= 1e-5 * vecDot(grad, vecAddScaled(cand, -1.0, w))) {\n"
           "        var diff = vecLinfDiff(cand, w); w = cand; accepted = true;\n"
           "        if (diff < 1e-10 && it > 5) return w;\n"
           "        alpha = Math.min(1.0, aStep * 1.25); break;\n"
           "      }\n"
           "      aStep *= 0.5;\n"
           "    }\n"
           "    if (!accepted) break;\n"
           "  }\n"
           "  return w;\n"
           "}\n"
           "function optHRP(covRaw, lo, hi) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  if (k <= 1) return k <= 0 ? [] : [1.0];\n"
           "  var sd = new Array(k);\n"
           "  for (var i = 0; i < k; i++) sd[i] = Math.sqrt(Math.max(1e-18, cov[i][i]));\n"
           "  var totalNodes = 2 * k - 1;\n"
           "  var leftCh = new Array(totalNodes), rightCh = new Array(totalNodes), cdist = new Array(totalNodes);\n"
           "  for (var i = 0; i < totalNodes; i++) {\n"
           "    leftCh[i] = -1; rightCh[i] = -1;\n"
           "    cdist[i] = new Array(totalNodes);\n"
           "    for (var j = 0; j < totalNodes; j++) cdist[i][j] = 0.0;\n"
           "  }\n"
           "  for (var i = 0; i < k; i++) {\n"
           "    for (var j = i + 1; j < k; j++) {\n"
           "      var rho = clampVal(cov[i][j] / (sd[i] * sd[j]), -1.0, 1.0);\n"
           "      var dij = Math.sqrt(Math.max(0.0, 0.5 * (1.0 - rho)));\n"
           "      cdist[i][j] = dij; cdist[j][i] = dij;\n"
           "    }\n"
           "  }\n"
           "  var active = []; for (var i = 0; i < k; i++) active.push(i);\n"
           "  for (var step = 0; step < k - 1; step++) {\n"
           "    var bestU = -1, bestV = -1, bestD = 1e18;\n"
           "    for (var ai = 0; ai < active.length; ai++) {\n"
           "      for (var bi = ai + 1; bi < active.length; bi++) {\n"
           "        var a = active[ai], b = active[bi];\n"
           "        var u = a < b ? a : b, v = a < b ? b : a;\n"
           "        var d = cdist[a][b];\n"
           "        if (d < bestD - 1e-12 || (Math.abs(d - bestD) <= 1e-12 && (u < bestU || (u === bestU && v < bestV)))) {\n"
           "          bestD = d; bestU = u; bestV = v;\n"
           "        }\n"
           "      }\n"
           "    }\n"
           "    var wId = k + step;\n"
           "    leftCh[wId] = bestU; rightCh[wId] = bestV;\n"
           "    var nextAct = [];\n"
           "    for (var m = 0; m < active.length; m++) {\n"
           "      var node = active[m];\n"
           "      if (node !== bestU && node !== bestV) {\n"
           "        var dMin = Math.min(cdist[bestU][node], cdist[bestV][node]);\n"
           "        cdist[wId][node] = dMin; cdist[node][wId] = dMin;\n"
           "        nextAct.push(node);\n"
           "      }\n"
           "    }\n"
           "    nextAct.push(wId);\n"
           "    active = nextAct;\n"
           "  }\n"
           "  function quasiDiag(node) {\n"
           "    if (node < k) return [node];\n"
           "    return quasiDiag(leftCh[node]).concat(quasiDiag(rightCh[node]));\n"
           "  }\n"
           "  function clusterIvpVar(idxs) {\n"
           "    var m = idxs.length, ivs = new Array(m), ivSum = 0.0;\n"
           "    for (var i = 0; i < m; i++) { ivs[i] = 1.0 / Math.max(1e-18, cov[idxs[i]][idxs[i]]); ivSum += ivs[i]; }\n"
           "    var wIvp = new Array(m); for (var i = 0; i < m; i++) wIvp[i] = ivs[i] / Math.max(1e-18, ivSum);\n"
           "    var v = 0.0;\n"
           "    for (var a = 0; a < m; a++) for (var b = 0; b < m; b++) v += wIvp[a] * wIvp[b] * cov[idxs[a]][idxs[b]];\n"
           "    return Math.max(1e-18, v);\n"
           "  }\n"
           "  var weights = new Array(k); for (var i = 0; i < k; i++) weights[i] = 0.0;\n"
           "  function bisect(idxs, budget) {\n"
           "    var len = idxs.length;\n"
           "    if (len === 1) { weights[idxs[0]] = budget; return; }\n"
           "    var mid = Math.floor(len / 2);\n"
           "    var left = idxs.slice(0, mid), right = idxs.slice(mid);\n"
           "    var vL = clusterIvpVar(left), vR = clusterIvpVar(right), alpha = vR / (vL + vR);\n"
           "    var lMin = 0.0, lMax = 0.0, rMin = 0.0, rMax = 0.0;\n"
           "    for (var i = 0; i < left.length; i++) { lMin += lo[left[i]]; lMax += hi[left[i]]; }\n"
           "    for (var j = 0; j < right.length; j++) { rMin += lo[right[j]]; rMax += hi[right[j]]; }\n"
           "    var wlLo = Math.max(lMin, budget - rMax), wlHi = Math.min(lMax, budget - rMin);\n"
           "    var wL = clampVal(alpha * budget, Math.min(wlLo, wlHi), Math.max(wlLo, wlHi));\n"
           "    bisect(left, wL);\n"
           "    bisect(right, budget - wL);\n"
           "  }\n"
           "  bisect(quasiDiag(totalNodes - 1), 1.0);\n"
           "  return weights;\n"
           "}\n"
           "function metricsFor(w, mu, rfP, cov, P) {\n"
           "  var annRet = P * vecDot(w, mu), rfAnn = P * rfP, sw = matVecMul(cov, w);\n"
           "  var varP = Math.max(0.0, vecDot(w, sw)), annVol = Math.sqrt(P * varP);\n"
           "  var sharpe = annVol > 1e-9 ? (annRet - rfAnn) / annVol : 0.0;\n"
           "  var wSig = 0.0, rc = new Array(w.length);\n"
           "  for (var i = 0; i < w.length; i++) {\n"
           "    wSig += w[i] * Math.sqrt(P * Math.max(0.0, cov[i][i]));\n"
           "    rc[i] = varP > 1e-15 ? (w[i] * sw[i] / varP) : (1.0 / Math.max(1, w.length));\n"
           "  }\n"
           "  var divRatio = annVol > 1e-9 ? wSig / annVol : 1.0;\n"
           "  return { weights: w, riskContrib: rc, annReturn: annRet, annVol: annVol, sharpe: sharpe, divRatio: divRatio };\n"
           "}\n"
           "function computeFrontierJS(mu, covRaw, lo, hi, P, rfP, wSharpeOpt) {\n"
           "  var cov = regularizeCov(covRaw);\n"
           "  var wMin = optMinVariance(cov, lo, hi), mMin = metricsFor(wMin, mu, rfP, cov, P);\n"
           "  var wMax = maximizeLinearBox(mu, lo, hi), mMax = metricsFor(wMax, mu, rfP, cov, P);\n"
           "  var spread = vecDot(wMax, mu) - vecDot(wMin, mu);\n"
           "  if (spread <= 1e-10) return [{ annVol: mMin.annVol, annReturn: mMin.annReturn, sharpe: mMin.sharpe, weights: mMin.weights }];\n"
           "  var varMin = Math.max(1e-14, quadForm(cov, wMin)), varMax = Math.max(varMin, quadForm(cov, wMax));\n"
           "  var gLo = 0.01 * varMin / spread, gHi = 50.0 * Math.max(varMax, 10.0 * varMin) / spread;\n"
           "  var numGrid = 24, logR = gLo > 0.0 ? Math.log(gHi / gLo) : 0.0;\n"
           "  var wSh = wSharpeOpt || optMaxSharpe(mu, rfP, cov, lo, hi), mSh = metricsFor(wSh, mu, rfP, cov, P);\n"
           "  var shExc = vecDot(wSh, mu) - rfP;\n"
           "  var plist = [{ g: 0.0, keep: true, m: mMin }];\n"
           "  if (shExc > 1e-12) plist.push({ g: Math.max(1e-18, quadForm(cov, wSh)) / shExc, keep: true, m: mSh });\n"
           "  for (var k = 0; k < numGrid; k++) {\n"
           "    var gk = gLo * Math.exp(logR * (k / (numGrid - 1)));\n"
           "    plist.push({ g: gk, keep: false, m: metricsFor(smoMinimizeQP(mu, cov, gk, lo, hi), mu, rfP, cov, P) });\n"
           "  }\n"
           "  plist.sort(function(a, b) { return a.g - b.g; });\n"
           "  plist.push({ g: null, keep: true, m: mMax });\n"
           "  var volSpan = Math.max(1e-4, mMax.annVol - mMin.annVol), retSpan = Math.max(1e-4, mMax.annReturn - mMin.annReturn);\n"
           "  for (var subIt = 0; subIt < 16; subIt++) {\n"
           "    var bestGap = 0.0, bestPos = -1, bestG = null;\n"
           "    for (var i = 0; i + 1 < plist.length; i++) {\n"
           "      var a = plist[i], b = plist[i + 1];\n"
           "      var dv = Math.abs(b.m.annVol - a.m.annVol) / volSpan;\n"
           "      var dr = Math.abs(b.m.annReturn - a.m.annReturn) / retSpan;\n"
           "      var gap = Math.max(dv, dr), gMid = null;\n"
           "      if (a.g !== null && b.g !== null && b.g > 1.02 * Math.max(a.g, 1e-15)) {\n"
           "        gMid = a.g > 1e-15 ? Math.sqrt(a.g * b.g) : 0.5 * b.g;\n"
           "      } else if (a.g !== null && b.g === null && a.g < 1e5 * gHi) {\n"
           "        gMid = 3.0 * a.g;\n"
           "      }\n"
           "      if (gMid !== null && gap > bestGap) { bestGap = gap; bestPos = i; bestG = gMid; }\n"
           "    }\n"
           "    if (bestG === null || bestGap <= 0.035) break;\n"
           "    var nEntry = { g: bestG, keep: false, m: metricsFor(smoMinimizeQP(mu, cov, bestG, lo, hi), mu, rfP, cov, P) };\n"
           "    plist.splice(bestPos + 1, 0, nEntry);\n"
           "  }\n"
           "  plist.sort(function(a, b) {\n"
           "    if (Math.abs(a.m.annVol - b.m.annVol) > 1e-7) return a.m.annVol - b.m.annVol;\n"
           "    return b.m.annReturn - a.m.annReturn;\n"
           "  });\n"
           "  var out = [], bestRet = -1e18;\n"
           "  for (var i = 0; i < plist.length; i++) {\n"
           "    var keep = plist[i].keep, pm = plist[i].m;\n"
           "    if (keep || pm.annReturn >= bestRet - 1e-7) {\n"
           "      var kr = Math.max(bestRet, pm.annReturn); bestRet = kr;\n"
           "      var prev = out.length ? out[out.length - 1] : null;\n"
           "      var nearEx = prev && Math.abs(pm.annVol - prev.annVol) < 1e-9 && Math.abs(kr - prev.annReturn) < 1e-9;\n"
           "      var nearPrev = !keep && prev && Math.abs(pm.annVol - prev.annVol) < 5e-5 && Math.abs(kr - prev.annReturn) < 5e-5;\n"
           "      if (!nearEx && !nearPrev) {\n"
           "        out.push({ annVol: pm.annVol, annReturn: kr, sharpe: pm.sharpe, weights: pm.weights });\n"
           "      }\n"
           "    }\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function pt(annVol, annRet, extra) {\n"
           "  return { x: +(annVol * 100.0).toFixed(3), y: +(annRet * 100.0).toFixed(3), meta: extra || null };\n"
           "}\n"
           "function buildMacroPts() {\n"
           "  var macroPts = [];\n"
           "  for (var m = 0; m < D.macroStats.length; m++) {\n"
           "    var ms = D.macroStats[m];\n"
           "    if (!hiddenMacros[ms.name]) {\n"
           "      macroPts.push(pt(ms.annVol, ms.annReturn, { label: ms.name, sharpe: ms.sharpe }));\n"
           "    }\n"
           "  }\n"
           "  return macroPts;\n"
           "}\n"
           "function hasHiddenMacros() {\n"
           "  for (var i = 0; i < D.names.length; i++) {\n"
           "    if (hiddenMacros[D.names[i]]) return true;\n"
           "  }\n"
           "  return false;\n"
           "}\n"
           "function isDatasetVisible(dsIdx) {\n"
           "  if (!optChart || typeof optChart.getDatasetMeta !== 'function') return true;\n"
           "  if (!optChart.data || !optChart.data.datasets || dsIdx < 0 || dsIdx >= optChart.data.datasets.length) return true;\n"
           "  var meta = optChart.getDatasetMeta(dsIdx);\n"
           "  if (!meta) return true;\n"
           "  if (meta.hidden === true) return false;\n"
           "  if (meta.hidden === null && optChart.data.datasets[dsIdx] && optChart.data.datasets[dsIdx].hidden === true) return false;\n"
           "  return true;\n"
           "}\n"
           "function interpFrontierPt(f0, f1, t) {\n"
           "  var vol = f0.annVol + t * (f1.annVol - f0.annVol);\n"
           "  var ret = f0.annReturn + t * (f1.annReturn - f0.annReturn);\n"
           "  var sh = (typeof f0.sharpe === 'number' && typeof f1.sharpe === 'number') ? (f0.sharpe + t * (f1.sharpe - f0.sharpe)) : f0.sharpe;\n"
           "  var w = null;\n"
           "  if (f0.weights && f1.weights && f0.weights.length === f1.weights.length) {\n"
           "    w = new Array(f0.weights.length);\n"
           "    for (var k = 0; k < w.length; k++) w[k] = f0.weights[k] + t * (f1.weights[k] - f0.weights[k]);\n"
           "  }\n"
           "  return pt(vol, ret, { annVol: vol, annReturn: ret, sharpe: sh, weights: w });\n"
           "}\n"
           "function clipSegmentToBox(x0, y0, x1, y1, maxX, minY, maxY) {\n"
           "  var dx = x1 - x0, dy = y1 - y0;\n"
           "  var t0 = 0.0, t1 = 1.0;\n"
           "  var checks = [\n"
           "    [dx, maxX - x0],\n"
           "    [-dy, y0 - minY],\n"
           "    [dy, maxY - y0]\n"
           "  ];\n"
           "  for (var i = 0; i < checks.length; i++) {\n"
           "    var p = checks[i][0], q = checks[i][1];\n"
           "    if (Math.abs(p) < 1e-12) {\n"
           "      if (q < 0.0) return null;\n"
           "    } else {\n"
           "      var r = q / p;\n"
           "      if (p < 0.0) { if (r > t1) return null; if (r > t0) t0 = r; }\n"
           "      else { if (r < t0) return null; if (r < t1) t1 = r; }\n"
           "    }\n"
           "  }\n"
           "  return t0 <= t1 ? { t0: t0, t1: t1 } : null;\n"
           "}\n"
           "function buildFrontierPts(frontierArr, stratsArr) {\n"
           "  if (!frontierArr || !frontierArr.length) return [];\n"
           "  if (!hasHiddenMacros()) {\n"
           "    var fullPts = [];\n"
           "    for (var i = 0; i < frontierArr.length; i++) fullPts.push(pt(frontierArr[i].annVol, frontierArr[i].annReturn, frontierArr[i]));\n"
           "    return fullPts;\n"
           "  }\n"
           "  var hasVis = false, maxX = 0.0, minY = 1e18, maxY = -1e18;\n"
           "  function addVis(vx, vy) {\n"
           "    hasVis = true;\n"
           "    if (vx > maxX) maxX = vx;\n"
           "    if (vy < minY) minY = vy;\n"
           "    if (vy > maxY) maxY = vy;\n"
           "  }\n"
           "  if (isDatasetVisible(1)) addVis(0.0, D.rfAnnual * 100.0);\n"
           "  if (isDatasetVisible(MACRO_DATASET_IDX)) {\n"
           "    var visM = buildMacroPts();\n"
           "    for (var m = 0; m < visM.length; m++) addVis(visM[m].x, visM[m].y);\n"
           "  }\n"
           "  if (isDatasetVisible(3) && D.currentTarget) addVis(D.currentTarget.annVol * 100.0, D.currentTarget.annReturn * 100.0);\n"
           "  if (isDatasetVisible(4) && D.currentActual) addVis(D.currentActual.annVol * 100.0, D.currentActual.annReturn * 100.0);\n"
           "  if (stratsArr) {\n"
           "    for (var s = 0; s < stratsArr.length; s++) {\n"
           "      if (isDatasetVisible(5 + s)) addVis(stratsArr[s].annVol * 100.0, stratsArr[s].annReturn * 100.0);\n"
           "    }\n"
           "  }\n"
           "  if (!hasVis) {\n"
           "    var fallbackPts = [];\n"
           "    for (var i = 0; i < frontierArr.length; i++) fallbackPts.push(pt(frontierArr[i].annVol, frontierArr[i].annReturn, frontierArr[i]));\n"
           "    return fallbackPts;\n"
           "  }\n"
           "  var spanX = Math.max(2.0, maxX), spanY = Math.max(2.0, maxY - minY);\n"
           "  var limMaxX = maxX + spanX * 0.08, limMinY = minY - spanY * 0.08, limMaxY = maxY + spanY * 0.08;\n"
           "  var out = [];\n"
           "  function pushUnique(p) {\n"
           "    var prev = out.length ? out[out.length - 1] : null;\n"
           "    if (!prev || Math.abs(p.x - prev.x) > 1e-4 || Math.abs(p.y - prev.y) > 1e-4) out.push(p);\n"
           "  }\n"
           "  if (frontierArr.length === 1) {\n"
           "    var p0 = pt(frontierArr[0].annVol, frontierArr[0].annReturn, frontierArr[0]);\n"
           "    if (p0.x <= limMaxX && p0.y >= limMinY && p0.y <= limMaxY) out.push(p0);\n"
           "    return out;\n"
           "  }\n"
           "  for (var i = 0; i + 1 < frontierArr.length; i++) {\n"
           "    var f0 = frontierArr[i], f1 = frontierArr[i + 1];\n"
           "    var c = clipSegmentToBox(f0.annVol * 100.0, f0.annReturn * 100.0, f1.annVol * 100.0, f1.annReturn * 100.0, limMaxX, limMinY, limMaxY);\n"
           "    if (c) {\n"
           "      pushUnique(interpFrontierPt(f0, f1, c.t0));\n"
           "      pushUnique(interpFrontierPt(f0, f1, c.t1));\n"
           "    }\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function buildDatasets(frontierArr, stratsArr) {\n"
           "  var frontierPts = buildFrontierPts(frontierArr, stratsArr);\n"
           "  var macroPts = buildMacroPts();\n"
           "  var rfLabel = (D.rfSource === 'cdi') ? D.labels.cdi : D.labels.fallbackRf;\n"
           "  var datasets = [\n"
           "    { label: D.labels.frontier, data: frontierPts, showLine: true, fill: false, borderColor: '#64748b', backgroundColor: '#64748b', borderWidth: 2, pointRadius: 4, pointHoverRadius: 7, pointHitRadius: 10, tension: 0 },\n"
           "    { label: rfLabel, data: [pt(0.0, D.rfAnnual, { label: rfLabel })], showLine: false, backgroundColor: '#f59e0b', borderColor: '#b45309', borderWidth: 2, pointStyle: 'star', pointRadius: 8, pointHoverRadius: 10 },\n"
           "    { label: D.labels.macros, data: macroPts, showLine: false, backgroundColor: '#94a3b8', borderColor: '#475569', borderWidth: 1.5, pointStyle: 'circle', pointRadius: 5, pointHoverRadius: 7 },\n"
           "    { label: D.labels.currentTarget, data: [pt(D.currentTarget.annVol, D.currentTarget.annReturn, D.currentTarget)], showLine: false, backgroundColor: '#0ea5e9', borderColor: '#0369a1', borderWidth: 2, pointStyle: 'rectRot', pointRadius: 7, pointHoverRadius: 9 },\n"
           "    { label: D.labels.currentActual, data: [pt(D.currentActual.annVol, D.currentActual.annReturn, D.currentActual)], showLine: false, backgroundColor: '#14b8a6', borderColor: '#0f766e', borderWidth: 2, pointStyle: 'rect', pointRadius: 6, pointHoverRadius: 8 }\n"
           "  ];\n"
           "  var stratStyles = [\n"
           "    { bg: '#2563eb', bd: '#1d4ed8', shape: 'triangle' },\n"
           "    { bg: '#16a34a', bd: '#15803d', shape: 'circle' },\n"
           "    { bg: '#9333ea', bd: '#7e22ce', shape: 'rectRounded' },\n"
           "    { bg: '#dc2626', bd: '#991b1b', shape: 'cross' },\n"
           "    { bg: '#ea580c', bd: '#c2410c', shape: 'crossRot' },\n"
           "    { bg: '#db2777', bd: '#be185d', shape: 'star' },\n"
           "    { bg: '#6b7280', bd: '#374151', shape: 'dash' }\n"
           "  ];\n"
           "  for (var s = 0; s < stratsArr.length; s++) {\n"
           "    var st = stratsArr[s];\n"
           "    if (st && st.key === 'frontier-point') {\n"
           "      datasets.push({ label: st.label, data: [pt(st.annVol, st.annReturn, st)], showLine: false, backgroundColor: '#06b6d4', borderColor: '#0e7490', borderWidth: 3, pointStyle: 'rectRot', pointRadius: 9, pointHoverRadius: 11 });\n"
           "    } else {\n"
           "      var sty = stratStyles[s % stratStyles.length];\n"
           "      datasets.push({ label: st.label, data: [pt(st.annVol, st.annReturn, st)], showLine: false, backgroundColor: sty.bg, borderColor: sty.bd, borderWidth: 2, pointStyle: sty.shape, pointRadius: 7, pointHoverRadius: 9 });\n"
           "    }\n"
           "  }\n"
           "  return datasets;\n"
           "}\n"
           "function syncTableColumns(tbl, cols) {\n"
           "  if (!tbl) return;\n"
           "  var targetLen = 1 + cols.length;\n"
           "  var trHead = tbl.querySelector('thead tr');\n"
           "  if (trHead) {\n"
           "    var ths = trHead.querySelectorAll('th');\n"
           "    while (ths.length < targetLen) {\n"
           "      trHead.appendChild(document.createElement('th'));\n"
           "      ths = trHead.querySelectorAll('th');\n"
           "    }\n"
           "    while (ths.length > targetLen) {\n"
           "      trHead.removeChild(ths[ths.length - 1]);\n"
           "      ths = trHead.querySelectorAll('th');\n"
           "    }\n"
           "    for (var c = 0; c < cols.length; c++) {\n"
           "      if (c >= 2 && cols[c].label) ths[c + 1].textContent = cols[c].label;\n"
           "      ths[c + 1].classList.toggle('aa-frontier-col', cols[c].key === 'frontier-point');\n"
           "    }\n"
           "  }\n"
           "  var tb = tbl.querySelector('tbody');\n"
           "  if (!tb) return;\n"
           "  var trs = tb.querySelectorAll('tr');\n"
           "  for (var r = 0; r < trs.length; r++) {\n"
           "    var isTotal = (r === n);\n"
           "    var tds = trs[r].querySelectorAll('td');\n"
           "    while (tds.length < targetLen) {\n"
           "      var ntd = document.createElement('td');\n"
           "      ntd.className = isTotal ? 'total-number-cell' : 'number-cell';\n"
           "      if (isTotal) ntd.textContent = '100.00%';\n"
           "      trs[r].appendChild(ntd);\n"
           "      tds = trs[r].querySelectorAll('td');\n"
           "    }\n"
           "    while (tds.length > targetLen) {\n"
           "      trs[r].removeChild(tds[tds.length - 1]);\n"
           "      tds = trs[r].querySelectorAll('td');\n"
           "    }\n"
           "    for (var c = 0; c < cols.length; c++) {\n"
           "      if (isTotal) tds[c + 1].textContent = '100.00%';\n"
           "      tds[c + 1].classList.toggle('aa-frontier-col', cols[c].key === 'frontier-point');\n"
           "    }\n"
           "  }\n"
           "}\n"
           "function updateStrategyTable(stratsArr) {\n"
           "  var cols = [D.currentTarget, D.currentActual].concat(stratsArr);\n"
           "  var tbl = document.getElementById(wid + '-strat-tbl');\n"
           "  if (tbl) {\n"
           "    syncTableColumns(tbl, cols);\n"
           "    var tbody = tbl.querySelector('tbody');\n"
           "    if (tbody) {\n"
           "      var rows = tbody.querySelectorAll('tr');\n"
           "      for (var i = 0; i < n && i < rows.length; i++) {\n"
           "        var cells = rows[i].querySelectorAll('td');\n"
           "        for (var c = 0; c < cols.length && c + 1 < cells.length; c++) {\n"
           "          cells[c + 1].textContent = (cols[c].weights[i] * 100.0).toFixed(2) + '%';\n"
           "        }\n"
           "      }\n"
           "      var metricSpecs = [\n"
           "        { off: n + 1, key: 'annReturn', fmt: function(v) { return (v * 100.0).toFixed(2) + '%'; } },\n"
           "        { off: n + 2, key: 'annVol', fmt: function(v) { return (v * 100.0).toFixed(2) + '%'; } },\n"
           "        { off: n + 3, key: 'sharpe', fmt: function(v) { return v.toFixed(2); } },\n"
           "        { off: n + 4, key: 'divRatio', fmt: function(v) { return v.toFixed(2); } }\n"
           "      ];\n"
           "      for (var m = 0; m < metricSpecs.length; m++) {\n"
           "        var sp = metricSpecs[m];\n"
           "        if (sp.off < rows.length) {\n"
           "          var mcells = rows[sp.off].querySelectorAll('td');\n"
           "          for (var c = 0; c < cols.length && c + 1 < mcells.length; c++) {\n"
           "            mcells[c + 1].textContent = sp.fmt(cols[c][sp.key]);\n"
           "          }\n"
           "        }\n"
           "      }\n"
           "    }\n"
           "  }\n"
           "  var rtbl = document.getElementById(wid + '-risk-tbl');\n"
           "  if (rtbl) {\n"
           "    syncTableColumns(rtbl, cols);\n"
           "    var rtbody = rtbl.querySelector('tbody');\n"
           "    if (rtbody) {\n"
           "      var rrows = rtbody.querySelectorAll('tr');\n"
           "      for (var i = 0; i < n && i < rrows.length; i++) {\n"
           "        var rcells = rrows[i].querySelectorAll('td');\n"
           "        for (var c = 0; c < cols.length && c + 1 < rcells.length; c++) {\n"
           "          if (cols[c].riskContrib) rcells[c + 1].textContent = (cols[c].riskContrib[i] * 100.0).toFixed(2) + '%';\n"
           "        }\n"
           "      }\n"
           "    }\n"
           "  }\n"
           "}\n"
           "function readBounds() {\n"
           "  var card = document.getElementById(wid + '-card');\n"
           "  var lo = new Array(n), hi = new Array(n);\n"
           "  var minInputs = card.querySelectorAll(\"[data-bound='min']\");\n"
           "  var maxInputs = card.querySelectorAll(\"[data-bound='max']\");\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    lo[i] = parseFloat(minInputs[i].value);\n"
           "    hi[i] = parseFloat(maxInputs[i].value);\n"
           "  }\n"
           "  return { loPct: lo, hiPct: hi };\n"
           "}\n"
           "function validateBounds(loPct, hiPct) {\n"
           "  var sumLo = 0.0, sumHi = 0.0;\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    if (isNaN(loPct[i]) || isNaN(hiPct[i]) || loPct[i] < 0 || hiPct[i] > 100) return { ok: false, msg: D.labels.errRange };\n"
           "    if (loPct[i] > hiPct[i] + 1e-6) return { ok: false, msg: D.labels.errMinGtMax };\n"
           "    sumLo += loPct[i]; sumHi += hiPct[i];\n"
           "  }\n"
           "  if (sumLo > 100.01) return { ok: false, msg: D.labels.errSumMin };\n"
           "  if (sumHi < 99.99) return { ok: false, msg: D.labels.errSumMax };\n"
           "  return { ok: true, msg: D.labels.sumLabel + ': ' + sumLo.toFixed(1) + '% / ' + sumHi.toFixed(1) + '%' };\n"
           "}\n"
           "function showStatus() {\n"
           "  var b = readBounds(), v = validateBounds(b.loPct, b.hiPct);\n"
           "  var stEl = document.getElementById(wid + '-bounds-status');\n"
           "  var btn = document.getElementById(wid + '-recalc');\n"
           "  if (stEl) { stEl.textContent = v.msg; stEl.className = v.ok ? 'aa-b-ok' : 'aa-b-err'; }\n"
           "  if (btn) btn.disabled = !v.ok;\n"
           "  return v.ok ? b : null;\n"
           "}\n"
           (js-report-option-sync-snippet)
           "function escapeMacroToken(s) {\n"
           "  return String(s || '').replace(/%/g, '%25').replace(/;/g, '%3b').replace(/=/g, '%3d').replace(/\\|/g, '%7c');\n"
           "}\n"
           "function serializeMacroSpecs(loPct, hiPct) {\n"
           "  if (!D.macroSpecs || !D.macroSpecs.length) return null;\n"
           "  var idxByName = {};\n"
           "  for (var i = 0; i < D.names.length; i++) idxByName[D.names[i]] = i;\n"
           "  var tokens = [];\n"
           "  for (var j = 0; j < D.macroSpecs.length; j++) {\n"
           "    var ms = D.macroSpecs[j];\n"
           "    var idx = idxByName.hasOwnProperty(ms.name) ? idxByName[ms.name] : -1;\n"
           "    var minV = idx >= 0 ? loPct[idx] : ms.optMin;\n"
           "    var maxV = idx >= 0 ? hiPct[idx] : ms.optMax;\n"
           "    var minOk = typeof minV === 'number' && !isNaN(minV) && minV >= 0 && minV <= 100;\n"
           "    var maxOk = typeof maxV === 'number' && !isNaN(maxV) && maxV >= 0 && maxV <= 100;\n"
           "    var tgtStr = (typeof ms.targetPct === 'number' && !isNaN(ms.targetPct) && ms.targetPct >= 0) ? Number(ms.targetPct).toFixed(2) : '';\n"
           "    var rhs = (minOk || maxOk) ? (tgtStr + '|' + (minOk ? minV.toFixed(1) : '') + '|' + (maxOk ? maxV.toFixed(1) : '')) : tgtStr;\n"
           "    tokens.push(escapeMacroToken(ms.name) + '=' + rhs);\n"
           "  }\n"
           "  return tokens.join(';');\n"
           "}\n"
           "function syncMacroBounds() {\n"
           "  var b = showStatus(); if (!b) return;\n"
           "  var serialized = serializeMacroSpecs(b.loPct, b.hiPct);\n"
           "  if (typeof serialized === 'string') {\n"
           "    syncReportOptions(D.reportId, [{ section: D.macroOptionSection, name: D.macroOptionName, value: serialized }]);\n"
           "  }\n"
           "}\n"
           "function syncHiddenChartMacros() {\n"
           "  var hiddenTokens = [];\n"
           "  for (var i = 0; i < D.names.length; i++) {\n"
           "    if (hiddenMacros[D.names[i]]) hiddenTokens.push(escapeMacroToken(D.names[i]));\n"
           "  }\n"
           "  syncReportOptions(D.reportId, [{\n"
           "    section: D.hiddenChartOptionSection,\n"
           "    name: D.hiddenChartOptionName,\n"
           "    value: hiddenTokens.join(';')\n"
           "  }]);\n"
           "}\n"
           "function refreshChartMacroVisibility(persist) {\n"
           "  if (optChart && optChart.data && optChart.data.datasets) {\n"
           "    if (optChart.data.datasets[MACRO_DATASET_IDX]) {\n"
           "      optChart.data.datasets[MACRO_DATASET_IDX].data = buildMacroPts();\n"
           "    }\n"
           "    if (optChart.data.datasets[FRONTIER_DATASET_IDX]) {\n"
           "      optChart.data.datasets[FRONTIER_DATASET_IDX].data = buildFrontierPts(currentFrontier, currentStrats);\n"
           "    }\n"
           "    optChart.update();\n"
           "  }\n"
           "  if (persist) syncHiddenChartMacros();\n"
           "}\n"
           "function serializeSelectedFrontier() {\n"
           "  if (!selectedFrontier || !selectedFrontier.weights) return '';\n"
           "  var parts = [];\n"
           "  for (var i = 0; i < D.names.length && i < selectedFrontier.weights.length; i++) {\n"
           "    parts.push(escapeMacroToken(D.names[i]) + '=' + selectedFrontier.weights[i].toFixed(6));\n"
           "  }\n"
           "  return parts.join(';');\n"
           "}\n"
           "function syncSelectedFrontier() {\n"
           "  if (!D.selectedFrontierOptionName) return;\n"
           "  syncReportOptions(D.reportId, [{\n"
           "    section: D.selectedFrontierOptionSection,\n"
           "    name: D.selectedFrontierOptionName,\n"
           "    value: serializeSelectedFrontier()\n"
           "  }]);\n"
           "}\n"
           "function broadcastStrategies(stratsArr) {\n"
           "  if (typeof window !== 'undefined' && typeof window.dispatchEvent === 'function') {\n"
           "    try {\n"
           "      window.dispatchEvent(new CustomEvent('aa-opt-strategies-updated', {\n"
           "        detail: { names: D.names, strategies: stratsArr }\n"
           "      }));\n"
           "    } catch (e) {}\n"
           "  }\n"
           "}\n"
           "function updateFrontierSelectionBar() {\n"
           "  var barEl = document.getElementById(wid + '-frontier-sel-bar');\n"
           "  var txtEl = document.getElementById(wid + '-frontier-sel-text');\n"
           "  var clrEl = document.getElementById(wid + '-frontier-sel-clear');\n"
           "  if (barEl) barEl.classList.toggle('active', !!selectedFrontier);\n"
           "  if (clrEl) clrEl.style.display = selectedFrontier ? '' : 'none';\n"
           "  if (txtEl) {\n"
           "    if (!selectedFrontier) {\n"
           "      txtEl.textContent = D.labels.frontierClickHint;\n"
           "    } else {\n"
           "      var wp = [];\n"
           "      for (var k = 0; k < D.names.length && selectedFrontier.weights && k < selectedFrontier.weights.length; k++) {\n"
           "        wp.push(D.names[k] + ' ' + (selectedFrontier.weights[k] * 100.0).toFixed(1) + '%');\n"
           "      }\n"
           "      txtEl.textContent = D.labels.selectedFrontier + ': ' +\n"
           "        D.labels.retLbl + ' ' + (selectedFrontier.annReturn * 100.0).toFixed(2) + '% | ' +\n"
           "        D.labels.volLbl + ' ' + (selectedFrontier.annVol * 100.0).toFixed(2) + '% | ' +\n"
           "        D.labels.sharpeLbl + ' ' + selectedFrontier.sharpe.toFixed(2) + ' — ' + wp.join(', ');\n"
           "    }\n"
           "  }\n"
           "}\n"
           "function refreshChartDatasets() {\n"
           "  if (!optChart) return;\n"
           "  optChart.active = [];\n"
           "  optChart.lastActive = [];\n"
           "  optChart.data.datasets = buildDatasets(currentFrontier, currentStrats);\n"
           "  optChart.update();\n"
           "}\n"
           "function selectFrontierWeights(rawW, persist) {\n"
           "  if (!rawW || rawW.length !== n) return;\n"
           "  var w = new Array(n), tot = 0.0;\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    var vi = Number(rawW[i]);\n"
           "    w[i] = (isFinite(vi) && vi > 0.0) ? vi : 0.0;\n"
           "    tot += w[i];\n"
           "  }\n"
           "  if (tot <= 1e-12) return;\n"
           "  for (var i = 0; i < n; i++) w[i] /= tot;\n"
           "  var m = metricsFor(w, D.muPeriod, D.rfPeriod, D.covMatrix, D.periodsPerYear);\n"
           "  m.key = 'frontier-point';\n"
           "  m.label = D.labels.selectedFrontier;\n"
           "  selectedFrontier = m;\n"
           "  currentStrats = getAllStrats();\n"
           "  refreshChartDatasets();\n"
           "  updateStrategyTable(currentStrats);\n"
           "  updateFrontierSelectionBar();\n"
           "  broadcastStrategies(currentStrats);\n"
           "  if (persist) syncSelectedFrontier();\n"
           "}\n"
           "function clearSelectedFrontier(persist) {\n"
           "  if (!selectedFrontier) return;\n"
           "  selectedFrontier = null;\n"
           "  currentStrats = getAllStrats();\n"
           "  refreshChartDatasets();\n"
           "  updateStrategyTable(currentStrats);\n"
           "  updateFrontierSelectionBar();\n"
           "  broadcastStrategies(currentStrats);\n"
           "  if (persist) syncSelectedFrontier();\n"
           "}\n"
           "function recalculate() {\n"
           "  var b = showStatus(); if (!b) return;\n"
           "  var lo = new Array(n), hi = new Array(n);\n"
           "  for (var i = 0; i < n; i++) { lo[i] = b.loPct[i] / 100.0; hi[i] = b.hiPct[i] / 100.0; }\n"
           "  var mu = D.muPeriod, rf = D.rfPeriod, cov = D.covMatrix, P = D.periodsPerYear;\n"
           "  var wrap = function(orig, w) { var m = metricsFor(w, mu, rf, cov, P); m.key = orig.key; m.label = orig.label; return m; };\n"
           "  var strats = [], wSh = null;\n"
           "  for (var s = 0; s < baseStrategies.length; s++) {\n"
           "    var orig = baseStrategies[s];\n"
           "    if (orig.key === 'min-variance') strats.push(wrap(orig, optMinVariance(cov, lo, hi)));\n"
           "    else if (orig.key === 'max-sharpe') { wSh = optMaxSharpe(mu, rf, cov, lo, hi); strats.push(wrap(orig, wSh)); }\n"
           "    else if (orig.key === 'risk-parity') strats.push(wrap(orig, optRiskParity(cov, lo, hi)));\n"
           "    else if (orig.key === 'hrp') strats.push(wrap(orig, optHRP(cov, lo, hi)));\n"
           "    else if (orig.key === 'max-div') strats.push(wrap(orig, optMaxDiv(cov, lo, hi)));\n"
           "    else if (orig.key === 'black-litterman') strats.push(wrap(orig, optMaxSharpe(D.muBLPeriod || mu, rf, cov, lo, hi)));\n"
           "    else strats.push(orig);\n"
           "  }\n"
           "  baseStrats = strats;\n"
           "  var frontier = computeFrontierJS(mu, cov, lo, hi, P, rf, wSh);\n"
           "  if (selectedFrontier && frontier && frontier.length > 0) {\n"
           "    var targetVol = selectedFrontier.annVol, bestPt = frontier[0], bestDist = Math.abs(frontier[0].annVol - targetVol);\n"
           "    for (var fi = 1; fi < frontier.length; fi++) {\n"
           "      var dist = Math.abs(frontier[fi].annVol - targetVol);\n"
           "      if (dist < bestDist) { bestDist = dist; bestPt = frontier[fi]; }\n"
           "    }\n"
           "    if (bestPt && bestPt.weights) {\n"
           "      var sm = metricsFor(bestPt.weights, mu, rf, cov, P);\n"
           "      sm.key = 'frontier-point'; sm.label = D.labels.selectedFrontier;\n"
           "      selectedFrontier = sm;\n"
           "      syncSelectedFrontier();\n"
           "    }\n"
           "  }\n"
           "  currentFrontier = frontier;\n"
           "  currentStrats = getAllStrats();\n"
           "  refreshChartDatasets();\n"
           "  updateStrategyTable(currentStrats);\n"
           "  updateFrontierSelectionBar();\n"
           "  broadcastStrategies(currentStrats);\n"
           "}\n"
           "function setBoundsInputs(loArr, hiArr) {\n"
           "  var card = document.getElementById(wid + '-card');\n"
           "  var minInputs = card.querySelectorAll(\"[data-bound='min']\");\n"
           "  var maxInputs = card.querySelectorAll(\"[data-bound='max']\");\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    minInputs[i].value = (loArr[i] * 100.0).toFixed(1);\n"
           "    maxInputs[i].value = (hiArr[i] * 100.0).toFixed(1);\n"
           "  }\n"
           "}\n"
           "var card = document.getElementById(wid + '-card');\n"
           "if (card) {\n"
           "  var inputs = card.querySelectorAll('.aa-bound-input');\n"
           "  for (var i = 0; i < inputs.length; i++) {\n"
           "    inputs[i].oninput = syncMacroBounds;\n"
           "    inputs[i].onchange = syncMacroBounds;\n"
           "    inputs[i].onkeydown = function(ev) { if (ev.key === 'Enter') { recalculate(); syncMacroBounds(); } };\n"
           "  }\n"
           "  var rcBtn = document.getElementById(wid + '-recalc');\n"
           "  if (rcBtn) rcBtn.onclick = function() { recalculate(); syncMacroBounds(); };\n"
           "  var rstBtn = document.getElementById(wid + '-reset');\n"
           "  if (rstBtn) rstBtn.onclick = function() { setBoundsInputs(D.minWeights, D.maxWeights); recalculate(); syncMacroBounds(); };\n"
           "  var unBtn = document.getElementById(wid + '-unconstr');\n"
           "  if (unBtn) unBtn.onclick = function() {\n"
           "    var z = new Array(n), o = new Array(n); for (var i = 0; i < n; i++) { z[i] = 0.0; o[i] = 1.0; }\n"
           "    setBoundsInputs(z, o); recalculate(); syncMacroBounds();\n"
           "  };\n"
           "  var visChks = card.querySelectorAll('.aa-macro-vis-chk');\n"
           "  for (var v = 0; v < visChks.length; v++) {\n"
           "    visChks[v].onchange = function() {\n"
           "      var idx = parseInt(this.getAttribute('data-macro-idx'), 10);\n"
           "      if (!isNaN(idx) && idx >= 0 && idx < D.names.length) {\n"
           "        if (this.checked) delete hiddenMacros[D.names[idx]];\n"
           "        else hiddenMacros[D.names[idx]] = true;\n"
           "        refreshChartMacroVisibility(true);\n"
           "      }\n"
           "    };\n"
           "  }\n"
           "  var visAllBtn = document.getElementById(wid + '-vis-all');\n"
           "  if (visAllBtn) visAllBtn.onclick = function() {\n"
           "    hiddenMacros = {};\n"
           "    var chks = card.querySelectorAll('.aa-macro-vis-chk');\n"
           "    for (var c = 0; c < chks.length; c++) chks[c].checked = true;\n"
           "    refreshChartMacroVisibility(true);\n"
           "  };\n"
           "  var clrBtn = document.getElementById(wid + '-frontier-sel-clear');\n"
           "  if (clrBtn) clrBtn.onclick = function() { clearSelectedFrontier(true); };\n"
           "}\n"
           "showStatus();\n"
           "if (selectedFrontier) updateStrategyTable(currentStrats);\n"
           "updateFrontierSelectionBar();\n"
           "var canvas = document.getElementById(wid + '-canvas');\n"
           "if (!canvas || typeof Chart !== 'function') return;\n"
           "function findClickedFrontierIndex(evt, elements) {\n"
           "  if (elements && elements.length) {\n"
           "    for (var i = 0; i < elements.length; i++) {\n"
           "      if (elements[i]._datasetIndex === FRONTIER_DATASET_IDX) return elements[i]._index;\n"
           "    }\n"
           "  }\n"
           "  if (!optChart || !Chart.helpers || typeof Chart.helpers.getRelativePosition !== 'function') return -1;\n"
           "  var pos = Chart.helpers.getRelativePosition(evt, optChart);\n"
           "  var meta = optChart.getDatasetMeta(FRONTIER_DATASET_IDX);\n"
           "  if (!meta || meta.hidden || !meta.data) return -1;\n"
           "  var bestIdx = -1, bestD2 = 225.0;\n"
           "  for (var i = 0; i < meta.data.length; i++) {\n"
           "    var vm = meta.data[i]._view;\n"
           "    if (!vm) continue;\n"
           "    var dx = pos.x - vm.x, dy = pos.y - vm.y, d2 = dx * dx + dy * dy;\n"
           "    if (d2 <= bestD2) { bestD2 = d2; bestIdx = i; }\n"
           "  }\n"
           "  return bestIdx;\n"
           "}\n"
           "optChart = new Chart(canvas.getContext('2d'), {\n"
           "  type: 'scatter',\n"
           "  data: { datasets: buildDatasets(currentFrontier, currentStrats) },\n"
           "  options: {\n"
           "    responsive: true,\n"
           "    maintainAspectRatio: false,\n"
           "    animation: { duration: 150 },\n"
           "    chartArea: { backgroundColor: '#fffdf6' },\n"
           "    onHover: function(evt, elements) {\n"
           "      if (!evt || !evt.target) return;\n"
           "      evt.target.style.cursor = (findClickedFrontierIndex(evt, elements) >= 0) ? 'pointer' : 'default';\n"
           "    },\n"
           "    onClick: function(evt, elements) {\n"
           "      var idx = findClickedFrontierIndex(evt, elements);\n"
           "      if (idx < 0 || !optChart || !optChart.data || !optChart.data.datasets) return;\n"
           "      var ds0 = optChart.data.datasets[FRONTIER_DATASET_IDX];\n"
           "      var p = (ds0 && ds0.data && idx < ds0.data.length) ? ds0.data[idx] : null;\n"
           "      if (p && p.meta && p.meta.weights) selectFrontierWeights(p.meta.weights, true);\n"
           "    },\n"
           "    legend: {\n"
           "      position: 'right',\n"
           "      labels: { boxWidth: 12 },\n"
           "      onClick: function(e, legendItem) {\n"
           "        if (Chart.defaults && Chart.defaults.global && Chart.defaults.global.legend && typeof Chart.defaults.global.legend.onClick === 'function') {\n"
           "          Chart.defaults.global.legend.onClick.call(this, e, legendItem);\n"
           "        }\n"
           "        if (hasHiddenMacros()) refreshChartMacroVisibility(false);\n"
           "      }\n"
           "    },\n"
           "    tooltips: {\n"
           "      mode: 'nearest',\n"
           "      intersect: true,\n"
           "      backgroundColor: 'rgba(36, 36, 36, 0.94)',\n"
           "      xPadding: 10,\n"
           "      yPadding: 10,\n"
           "      bodySpacing: 3,\n"
           "      callbacks: {\n"
           "        title: function(items, data) {\n"
           "          if (!items || !items.length) return '';\n"
           "          var it = items[0], ds = data.datasets[it.datasetIndex], p = ds.data[it.index];\n"
           "          if (p && p.meta && p.meta.label) return p.meta.label;\n"
           "          return ds.label || '';\n"
           "        },\n"
           "        label: function(item, data) {\n"
           "          var ds = data.datasets[item.datasetIndex], p = ds.data[item.index];\n"
           "          var lines = [D.labels.retLbl + ': ' + p.y.toFixed(2) + '%', D.labels.volLbl + ': ' + p.x.toFixed(2) + '%'];\n"
           "          if (p && p.meta && typeof p.meta.sharpe === 'number') lines.push(D.labels.sharpeLbl + ': ' + p.meta.sharpe.toFixed(2));\n"
           "          if (p && p.meta && typeof p.meta.divRatio === 'number') lines.push(D.labels.divLbl + ': ' + p.meta.divRatio.toFixed(2));\n"
           "          if (p && p.meta && p.meta.weights) {\n"
           "            var wp = []; for (var k = 0; k < D.names.length; k++) wp.push(D.names[k] + ' ' + (p.meta.weights[k] * 100.0).toFixed(1) + '%');\n"
           "            lines.push(D.labels.weightsLbl + ': ' + wp.join(', '));\n"
           "          }\n"
           "          return lines;\n"
           "        }\n"
           "      }\n"
           "    },\n"
           "    scales: {\n"
           "      xAxes: [{ type: 'linear', position: 'bottom', scaleLabel: { display: true, labelString: D.labels.xAxis }, ticks: { beginAtZero: true, callback: function(v) { return v.toFixed(1) + '%'; } } }],\n"
           "      yAxes: [{ type: 'linear', scaleLabel: { display: true, labelString: D.labels.yAxis }, ticks: { callback: function(v) { return v.toFixed(1) + '%'; } } }]\n"
           "    }\n"
           "  }\n"
           "});\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".aa-opt-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin:10px 0 14px 0; box-sizing:border-box; }\n"
      ".aa-opt-title { font-weight:600; font-size:1.0em; color:#1f2937; margin-bottom:8px; }\n"
      ".aa-bounds-box { background:#ffffff; border:1px solid #e2e8f0; border-radius:4px; padding:8px 10px; margin-bottom:10px; }\n"
      ".aa-bounds-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:6px; font-size:0.88em; }\n"
      ".aa-bounds-actions { display:flex; align-items:center; gap:6px; flex-wrap:wrap; }\n"
      ".aa-bounds-actions button { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:3px 9px; font-size:0.9em; cursor:pointer; }\n"
      ".aa-bounds-actions button.primary { background:#2563eb; border-color:#1d4ed8; color:#ffffff; font-weight:600; }\n"
      ".aa-bounds-actions button:disabled { opacity:0.5; cursor:not-allowed; }\n"
      ".aa-bounds-tbl { width:auto; border-collapse:collapse; font-size:0.86em; }\n"
      ".aa-bounds-tbl th { text-align:left; padding:3px 10px 3px 4px; color:#475569; border-bottom:1px solid #e2e8f0; }\n"
      ".aa-bounds-tbl td { padding:3px 10px 3px 4px; }\n"
      ".aa-bound-input { width:72px; padding:2px 4px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; }\n"
      ".aa-b-ok { color:#15803d; font-size:0.92em; }\n"
      ".aa-b-err { color:#b91c1c; font-weight:600; font-size:0.92em; }\n"
      ".aa-chart-vis-bar { display:flex; flex-wrap:wrap; align-items:center; gap:6px 10px; background:#ffffff; border:1px solid #e2e8f0; border-radius:4px; padding:6px 10px; margin-bottom:8px; font-size:0.84em; color:#334155; }\n"
      ".aa-chart-vis-lbl { font-weight:600; color:#475569; margin-right:2px; }\n"
      ".aa-chart-vis-item { display:inline-flex; align-items:center; gap:4px; cursor:pointer; user-select:none; padding:1px 6px; border-radius:3px; background:#f8fafc; border:1px solid #e2e8f0; }\n"
      ".aa-chart-vis-item:hover { background:#f1f5f9; }\n"
      ".aa-chart-vis-bar button { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 8px; font-size:0.92em; cursor:pointer; margin-left:auto; }\n"
      ".aa-frontier-sel-bar { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; padding:6px 10px; margin-top:8px; font-size:0.84em; color:#334155; }\n"
      ".aa-frontier-sel-bar.active { background:#ecfeff; border-color:#67e8f9; color:#155e75; font-weight:500; }\n"
      ".aa-frontier-sel-bar button { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 8px; font-size:0.92em; cursor:pointer; }\n"
      ".aa-frontier-col { background:#ecfeff; }\n"
      "</style>\n"
      "<div class='aa-opt-card' id='" wid "-card' style='width:" width-css ";'>\n"
      "  <div class='aa-opt-title'>" (gnc:html-string-sanitize title-text) "</div>\n"
      "  <div class='aa-bounds-box'>\n"
      "    <div class='aa-bounds-hdr'>\n"
      "      <strong>" (gnc:html-string-sanitize (G_ "Macro Class Allocation Constraints (Min % - Max %)")) "</strong>\n"
      "      <div class='aa-bounds-actions'>\n"
      "        <span id='" wid "-bounds-status'></span>\n"
      "        <button type='button' id='" wid "-recalc' class='primary'>" (gnc:html-string-sanitize (G_ "Recalculate")) "</button>\n"
      "        <button type='button' id='" wid "-reset'>" (gnc:html-string-sanitize (G_ "Reset")) "</button>\n"
      "        <button type='button' id='" wid "-unconstr'>" (gnc:html-string-sanitize (G_ "0%–100%")) "</button>\n"
      "      </div>\n"
      "    </div>\n"
      "    <table class='aa-bounds-tbl'>\n"
      "      <thead><tr><th>" (gnc:html-string-sanitize (G_ "Macro Class")) "</th><th>" (gnc:html-string-sanitize (G_ "Min (%)")) "</th><th>" (gnc:html-string-sanitize (G_ "Max (%)")) "</th></tr></thead>\n"
      "      <tbody>\n"
      bounds-rows-html
      "      </tbody>\n"
      "    </table>\n"
      "  </div>\n"
      "  <div class='aa-chart-vis-bar'>\n"
      "    <span class='aa-chart-vis-lbl'>" (gnc:html-string-sanitize (G_ "Chart Macro Points (scale only):")) "</span>\n"
      chart-vis-items-html
      "    <button type='button' id='" wid "-vis-all'>" (gnc:html-string-sanitize (G_ "Show All")) "</button>\n"
      "  </div>\n"
      "  <div style='position:relative;height:" (number->string canvas-px) "px;'>\n"
      "    <canvas id='" wid "-canvas'></canvas>\n"
      "  </div>\n"
      "  <div class='aa-frontier-sel-bar' id='" wid "-frontier-sel-bar'>\n"
      "    <span id='" wid "-frontier-sel-text'></span>\n"
      "    <button type='button' id='" wid "-frontier-sel-clear' style='display:none;'>" (gnc:html-string-sanitize (G_ "Clear Selection")) "</button>\n"
      "  </div>\n"
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (extract-targeted-leaf-accounts macro-row)
  (define (walk rows)
    (append-map
     (lambda (r)
       (if (assoc-ref r 'isFlex)
           '()
           (let* ((kids (or (assoc-ref r 'children) '()))
                  (targeted-sub-kids
                   (filter (lambda (c)
                             (and (not (assoc-ref c 'isFlex))
                                  (not (eq? (assoc-ref c 'isDirectLeaf) #t))
                                  (assoc-ref c 'hasTarget)))
                           kids)))
             (cond
              ((pair? targeted-sub-kids)
               (let ((direct-leaves
                      (filter (lambda (c)
                                (and (eq? (assoc-ref c 'isDirectLeaf) #t)
                                     (assoc-ref c 'hasTarget)))
                              kids)))
                 (append direct-leaves (walk targeted-sub-kids))))
              ((assoc-ref r 'hasTarget) (list r))
              (else '())))))
     rows))
  (if macro-row
      (walk (or (assoc-ref macro-row 'children) '()))
      '()))

(define (build-contribution-context active-macro-nodes outside-macros-direct
                                    total-end-val contrib-cash contrib-min-order
                                    contrib-strategy contrib-target-source opt-res macro-tree-data)
  (let* ((base-names (map macro-name active-macro-nodes))
         (base-actuals (map macro-actual-val active-macro-nodes))
         (base-targets (map (lambda (m) (/ (macro-effective m) 100.0))
                            active-macro-nodes))
         (macros-actual-sum (fold + 0.0 base-actuals))
         (include-other? (> outside-macros-direct 0.01))
         (names (if include-other?
                    (append base-names (list (G_ "Other (Outside Macro Classes)")))
                    base-names))
         (actuals (if include-other?
                      (append base-actuals (list (- total-end-val macros-actual-sum)))
                      base-actuals))
         (targets (if include-other?
                      (append base-targets (list (/ outside-macros-direct 100.0)))
                      base-targets))
         (tgt-sum (fold + 0.0 targets))
         (configured-weights-vec
          (list->vector
           (if (> tgt-sum 1e-9)
               (map (lambda (t) (/ t tgt-sum)) targets)
               (make-list (max 1 (length targets)) (/ 1.0 (max 1 (length targets)))))))
         (opt-ok? (and opt-res
                       (assoc-ref opt-res 'ok)
                       (equal? base-names (vector->list (assoc-ref opt-res 'names)))))
         (cov-mat (and opt-ok? (assoc-ref opt-res 'covMatrix)))
         (ppy (if opt-ok? (assoc-ref opt-res 'periodsPerYear) 12.0))
         (opt-targets
          (if opt-ok?
              (map (lambda (st)
                     `((key . ,(assoc-ref st 'key))
                       (label . ,(assoc-ref st 'label))
                       (weights . ,(assoc-ref st 'weights))))
                   (vector->list (assoc-ref opt-res 'strategies)))
              '()))
         (target-source-str
          (cond ((symbol? contrib-target-source) (symbol->string contrib-target-source))
                ((string? contrib-target-source) contrib-target-source)
                (else "configured")))
         (matched-opt
          (and opt-ok?
               (not (string=? target-source-str "configured"))
               (find (lambda (ot) (equal? (assoc-ref ot 'key) target-source-str))
                     opt-targets)))
         (effective-targets
          (if matched-opt
              (let ((wlist (vector->list (assoc-ref matched-opt 'weights))))
                (if include-other? (append wlist (list 0.0)) wlist))
              targets))
         (alloc (gnc:allocate-contribution-with-min-order
                 contrib-strategy actuals effective-targets contrib-cash contrib-min-order
                 cov-mat ppy))
         (macro-amts (assoc-ref alloc 'amounts))
         (sub-accounts-by-macro
          (list->vector
           (map
            (lambda (idx _name)
              (let* ((mrow (and (< idx (length macro-tree-data))
                                (list-ref macro-tree-data idx)))
                     (leaves (extract-targeted-leaf-accounts mrow))
                     (sub-tgts (map (lambda (r) (/ (assoc-ref r 'targetPct) 100.0))
                                    leaves))
                     (t-sum (fold + 0.0 sub-tgts)))
                (if (or (null? leaves) (<= t-sum 1e-9))
                    #()
                    (let* ((sub-acts (map (cut assoc-ref <> 'actualVal) leaves))
                           (macro-cash (vector-ref macro-amts idx))
                           (sub-amts (gnc:allocate-sub-accounts
                                      contrib-strategy sub-acts sub-tgts
                                      macro-cash contrib-min-order)))
                      (list->vector
                       (map (lambda (leaf lidx)
                              (let ((amt (vector-ref sub-amts lidx))
                                    (act (assoc-ref leaf 'actualVal))
                                    (tpct (assoc-ref leaf 'targetPct)))
                                `((name . ,(assoc-ref leaf 'name))
                                  (fullName . ,(assoc-ref leaf 'fullName))
                                  (actualVal . ,act)
                                  (targetPct . ,tpct)
                                  (normWeight . ,(if (> t-sum 1e-9)
                                                     (/ (/ tpct 100.0) t-sum)
                                                     (/ 1.0 (length leaves))))
                                  (amount . ,amt)
                                  (newVal . ,(+ act amt)))))
                            leaves
                            (iota (length leaves))))))))
            (iota (length names))
            names))))
    `((names . ,(list->vector names))
      (actuals . ,(list->vector actuals))
      (targets . ,configured-weights-vec)
      (targetSource . ,(if matched-opt target-source-str "configured"))
      (hasCov . ,(if cov-mat #t #f))
      (covMatrix . ,(or cov-mat #()))
      (periodsPerYear . ,ppy)
      (optTargets . ,(list->vector opt-targets))
      (subAccounts . ,sub-accounts-by-macro)
      (alloc . ,alloc))))

(define (make-contribution-allocator-widget wid report-currency width contrib-ctx report-id)
  (let* ((width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (names-vec (assoc-ref contrib-ctx 'names))
         (actuals-vec (assoc-ref contrib-ctx 'actuals))
         (targets-vec (assoc-ref contrib-ctx 'targets))
         (has-cov? (assoc-ref contrib-ctx 'hasCov))
         (cov-mat (assoc-ref contrib-ctx 'covMatrix))
         (ppy (assoc-ref contrib-ctx 'periodsPerYear))
         (opt-targets (assoc-ref contrib-ctx 'optTargets))
         (sub-accounts-vec (assoc-ref contrib-ctx 'subAccounts))
         (alloc (assoc-ref contrib-ctx 'alloc))
         (cur-strat (assoc-ref alloc 'strategy))
         (cur-target-src (or (assoc-ref contrib-ctx 'targetSource) "configured"))
         (cash (assoc-ref alloc 'cash))
         (min-order (or (assoc-ref alloc 'minOrder) 0.0))
         (total-before (assoc-ref alloc 'totalBefore))
         (total-after (assoc-ref alloc 'totalAfter))
         (exact-cash (assoc-ref alloc 'exactRebalanceCash))
         (amounts-vec (assoc-ref alloc 'amounts))
         (pct-cash-vec (assoc-ref alloc 'pctOfCash))
         (new-vals-vec (assoc-ref alloc 'newValues))
         (cur-w-vec (assoc-ref alloc 'curWeights))
         (new-w-vec (assoc-ref alloc 'newWeights))
         (tgt-w-vec (assoc-ref alloc 'targetWeights))
         (before-m (assoc-ref alloc 'beforeMetrics))
         (after-m (assoc-ref alloc 'afterMetrics))
         (n (vector-length names-vec))
         (has-any-subs?
          (any (lambda (i) (> (vector-length (vector-ref sub-accounts-vec i)) 0))
               (iota n)))
         (cur-iso (gnc-commodity-get-mnemonic report-currency))
         (cur-sym (gnc-commodity-get-nice-symbol report-currency))
         (payload
          `((reportId . ,(if (integer? report-id) report-id #f))
            (optionMeta . ((section . ,pagename-allocation)
                           (cashName . ,optname-contribution-cash)
                           (minOrderName . ,optname-contribution-min-order)
                           (strategyName . ,optname-contribution-strategy)
                           (targetSourceName . ,optname-contribution-target-source)))
            (currencyIso . ,cur-iso)
            (currencySymbol . ,cur-sym)
            (names . ,names-vec)
            (actuals . ,actuals-vec)
            (configuredTargets . ,targets-vec)
            (hasCov . ,has-cov?)
            (covMatrix . ,cov-mat)
            (periodsPerYear . ,ppy)
            (optTargets . ,opt-targets)
            (subAccounts . ,sub-accounts-vec)
            (initialCash . ,cash)
            (initialMinOrder . ,min-order)
            (initialStrategy . ,cur-strat)
            (initialTargetSource . ,cur-target-src)
            (labels . ((title . ,(G_ "Macro Class Contribution Planner"))
                       (cashLabel . ,(G_ "Contribution Cash"))
                       (exactBtn . ,(G_ "Exact Rebalance"))
                       (clearBtn . ,(G_ "Clear"))
                       (expandSubs . ,(G_ "Expand Sub-Orders"))
                       (collapseSubs . ,(G_ "Collapse Sub-Orders"))
                       (configuredTargets . ,(G_ "Configured Targets"))
                       (strategyDescWaterfillRelative . ,(G_ "Relative Water-Filling equalizes the post-contribution funding ratio (Actual / Target) across the most underweight macro classes first — minimizing worst relative shortfall, chi-squared drift, and KL divergence without selling."))
                       (strategyDescWaterfillL2 . ,(G_ "Absolute Water-Filling projects onto the non-negative simplex to minimize Euclidean (L2 / percentage-point RMSE) deviation across all macro classes."))
                       (strategyDescMinActiveRisk . ,(G_ "Min Active Risk uses the historical macro class covariance matrix to direct cash where it reduces annualized tracking error variance the most."))
                       (strategyDescProportional . ,(G_ "Proportional allocates cash in proportion to each underweight class's positive currency deficit at V + C."))
                       (portfolioLbl . ,(G_ "Portfolio"))
                       (maxShortfallLbl . ,(G_ "Max Rel. Shortfall"))
                       (rmseLbl . ,(G_ "RMSE Drift"))
                       (activeRiskLbl . ,(G_ "Active Risk"))
                       (exactCashLbl . ,(G_ "Buy-only cash for exact target"))
                       (monthsApproxLbl . ,(G_ "contributions"))
                       (alreadyBalanced . ,(G_ "Portfolio is already at or within target tolerance."))
                       (totalLbl . ,(G_ "Total"))))))
         (json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (strat-options
          (append
           (list (cons "waterfill-relative" (G_ "Relative Water-Filling (Equalize Funding Ratio)"))
                 (cons "waterfill-l2" (G_ "Absolute Water-Filling (Min % pts Error)")))
           (if has-cov?
               (list (cons "min-active-risk" (G_ "Min Active Risk (Covariance-Weighted)")))
               '())
           (list (cons "proportional" (G_ "Proportional to Target Deficit")))))
         (strategy-select-html
          (string-concatenate
           (map (lambda (pair)
                  (let ((k (car pair))
                        (lbl (cdr pair)))
                    (string-append
                     "<option value='" k "'"
                     (if (string=? k cur-strat) " selected='selected'" "")
                     ">" (gnc:html-string-sanitize lbl) "</option>\n")))
                strat-options)))
         (opt-target-list (vector->list opt-targets))
         (has-matched-target-src?
          (any (lambda (ot) (equal? (assoc-ref ot 'key) cur-target-src))
               opt-target-list))
         (target-select-html
          (if (null? opt-target-list)
              ""
              (string-append
               "<label class='aa-contrib-ctrl'>"
               (gnc:html-string-sanitize (G_ "Target Weights"))
               " <select id='" wid "-target-src'>\n"
               "<option value='configured'"
               (if (not has-matched-target-src?) " selected='selected'" "")
               ">"
               (gnc:html-string-sanitize (G_ "Configured Targets")) "</option>\n"
               (string-concatenate
                (map (lambda (ot)
                       (let ((k (assoc-ref ot 'key))
                             (lbl (assoc-ref ot 'label)))
                         (string-append
                          "<option value='" (gnc:html-string-sanitize k) "'"
                          (if (equal? k cur-target-src) " selected='selected'" "")
                          ">"
                          (gnc:html-string-sanitize lbl) "</option>\n")))
                     opt-target-list))
               "</select></label>\n")))
         (rows-html
          (string-concatenate
           (map
            (lambda (i)
              (let* ((mname (vector-ref names-vec i))
                     (cur-v (vector-ref actuals-vec i))
                     (cur-w (* 100.0 (vector-ref cur-w-vec i)))
                     (tgt-w (* 100.0 (vector-ref tgt-w-vec i)))
                     (amt (vector-ref amounts-vec i))
                     (pcash (* 100.0 (vector-ref pct-cash-vec i)))
                     (new-v (vector-ref new-vals-vec i))
                     (new-w (* 100.0 (vector-ref new-w-vec i)))
                     (rem-pp (- new-w tgt-w))
                     (rem-rel (if (> tgt-w 1e-6)
                                  (* 100.0 (/ (- new-w tgt-w) tgt-w))
                                  0.0))
                     (pp-cls (cond ((> rem-pp 0.005) " aa-pos")
                                   ((< rem-pp -0.005) " aa-neg")
                                   (else "")))
                     (subs (vector->list (vector-ref sub-accounts-vec i)))
                     (has-subs? (pair? subs))
                     (macro-row-html
                      (string-append
                       "<tr class='aa-contrib-macro" (if has-subs? " aa-has-kids" "") "'"
                       " data-macro-idx='" (number->string i) "'>"
                       "<td>"
                       (if has-subs? "<span class='aa-alloc-caret'>&#9656;</span> " "")
                       (gnc:html-string-sanitize mname) "</td>"
                       "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency cur-v))) "</td>"
                       "<td class='aa-num'>" (format #f "~,2f%" cur-w) "</td>"
                       "<td class='aa-num'>" (format #f "~,2f%" tgt-w) "</td>"
                       "<td class='aa-num aa-contrib-amt'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency amt))) "</td>"
                       "<td class='aa-num'>" (format #f "~,1f%" pcash) "</td>"
                       "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency new-v))) "</td>"
                       "<td class='aa-num'>" (format #f "~,2f%" new-w) "</td>"
                       "<td class='aa-num" pp-cls "'>" (gnc:html-string-sanitize (format-signed-pct rem-pp 2)) "</td>"
                       "<td class='aa-num" pp-cls "'>" (if (> tgt-w 1e-6) (gnc:html-string-sanitize (format-signed-pct rem-rel 2)) "—") "</td>"
                       "</tr>\n"))
                     (subs-html
                      (string-concatenate
                       (map
                        (lambda (sub)
                          (let* ((sact (assoc-ref sub 'actualVal))
                                 (samt (assoc-ref sub 'amount))
                                 (snew (assoc-ref sub 'newVal))
                                 (spct-m (* 100.0 (assoc-ref sub 'normWeight)))
                                 (spct-c (if (> cash 1e-9) (* 100.0 (/ samt cash)) 0.0)))
                            (string-append
                             "<tr class='aa-contrib-sub' data-macro-idx='" (number->string i) "' style='display:none;'>"
                             "<td style='padding-left:24px;'>&#8627; " (gnc:html-string-sanitize (assoc-ref sub 'name)) "</td>"
                             "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency sact))) "</td>"
                             "<td class='aa-num'>—</td>"
                             "<td class='aa-num'>" (format #f "~,1f% macro" spct-m) "</td>"
                             "<td class='aa-num aa-contrib-amt'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency samt))) "</td>"
                             "<td class='aa-num'>" (format #f "~,1f%" spct-c) "</td>"
                             "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency snew))) "</td>"
                             "<td class='aa-num'>—</td>"
                             "<td class='aa-num'>—</td>"
                             "<td class='aa-num'>—</td>"
                             "</tr>\n")))
                        subs))))
                (string-append macro-row-html subs-html)))
            (iota n))))
         (summary-text
          (string-append
           (format #f "~a: ~a -> ~a"
                   (G_ "Portfolio")
                   (gnc:monetary->string (float->monetary report-currency total-before))
                   (gnc:monetary->string (float->monetary report-currency total-after)))
           (format #f "  |  ~a: ~,1f% -> ~,1f%"
                   (G_ "Max Rel. Shortfall")
                   (* 100.0 (assoc-ref before-m 'maxRelShortfall))
                   (* 100.0 (assoc-ref after-m 'maxRelShortfall)))
           (format #f "  |  ~a: ~,2f pp -> ~,2f pp"
                   (G_ "RMSE Drift")
                   (* 100.0 (assoc-ref before-m 'rmse))
                   (* 100.0 (assoc-ref after-m 'rmse)))
           (if (and (assoc-ref before-m 'activeRiskAnn)
                    (assoc-ref after-m 'activeRiskAnn))
               (format #f "  |  ~a: ~,2f% -> ~,2f%"
                       (G_ "Active Risk")
                       (* 100.0 (assoc-ref before-m 'activeRiskAnn))
                       (* 100.0 (assoc-ref after-m 'activeRiskAnn)))
               "")
           (format #f "  |  ~a: ~a"
                   (G_ "Buy-only cash for exact target")
                   (gnc:monetary->string (float->monetary report-currency exact-cash)))))
         (js-script
          (string-append
           "(function() {\n"
           "var assetAllocContribData = " json-str ";\n"
           "// END_ASSET_ALLOC_CONTRIB_DATA\n"
           "var D = assetAllocContribData;\n"
           "var wid = '" wid "';\n"
           "var n = D.names.length;\n"
           "var subOpen = {};\n"
           "for (var i = 0; i < n; i++) subOpen[i] = false;\n"
           "var hasIntl = (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function');\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var absV = Math.abs(v);\n"
           "  if (hasIntl) {\n"
           "    try { return sign + absV.toLocaleString(undefined, {style:'currency', currency:D.currencyIso}); } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + absV.toFixed(2);\n"
           "}\n"
           "function fmtSignedPct(v, dec) {\n"
           "  var eps = 0.5 / Math.pow(10, dec);\n"
           "  var c = Math.abs(v) < eps ? 0.0 : v;\n"
           "  return (c > 0.0 ? '+' : '') + c.toFixed(dec) + '%';\n"
           "}\n"
           "function normTargetArr(arr) {\n"
           "  var k = arr.length, out = new Array(k), s = 0.0;\n"
           "  for (var i = 0; i < k; i++) { out[i] = Math.max(0.0, arr[i] || 0.0); s += out[i]; }\n"
           "  if (s > 1e-9) for (var i = 0; i < k; i++) out[i] /= s;\n"
           "  return out;\n"
           "}\n"
           "function sumArr(a) { var s = 0.0; for (var i = 0; i < a.length; i++) s += a[i]; return s; }\n"
           "function fixResidual(out, active, cash) {\n"
           "  if (!active.length) return out;\n"
           "  var rem = cash - sumArr(out), best = active[0];\n"
           "  for (var k = 1; k < active.length; k++) if (out[active[k]] > out[best]) best = active[k];\n"
           "  out[best] = Math.max(0.0, out[best] + rem);\n"
           "  return out;\n"
           "}\n"
           "function exactRebalanceCash(v, t) {\n"
           "  var vTot = sumArr(v), maxR = -1e18, hasA = false;\n"
           "  for (var i = 0; i < t.length; i++) if (t[i] > 1e-9) { hasA = true; maxR = Math.max(maxR, v[i] / t[i]); }\n"
           "  return hasA ? Math.max(0.0, maxR - vTot) : 0.0;\n"
           "}\n"
           "function waterfillRelativeMasked(v, t, cash, active) {\n"
           "  var kLen = v.length, out = new Array(kLen); for (var i = 0; i < kLen; i++) out[i] = 0.0;\n"
           "  if (!kLen || cash <= 1e-9 || !active.length) return out;\n"
           "  var vNew = sumArr(v) + cash;\n"
           "  if (vNew <= 1e-9) {\n"
           "    var subT = 0.0; for (var k = 0; k < active.length; k++) subT += t[active[k]];\n"
           "    for (var k = 0; k < active.length; k++) out[active[k]] = cash * (subT > 1e-9 ? t[active[k]] / subT : 1.0 / active.length);\n"
           "    return fixResidual(out, active, cash);\n"
           "  }\n"
           "  var items = active.map(function(i) { var T = t[i] * vNew; return { i: i, v: v[i], T: T, r: v[i] / T }; });\n"
           "  items.sort(function(a, b) { return a.r - b.r; });\n"
           "  var cumT = 0.0, cumV = 0.0, tau = 0.0;\n"
           "  for (var k = 0; k < items.length; k++) {\n"
           "    cumT += items[k].T; cumV += items[k].v; tau = (cash + cumV) / cumT;\n"
           "    if (k === items.length - 1 || tau <= items[k + 1].r + 1e-12) break;\n"
           "  }\n"
           "  for (var k = 0; k < items.length; k++) out[items[k].i] = Math.max(0.0, tau * items[k].T - items[k].v);\n"
           "  return fixResidual(out, active, cash);\n"
           "}\n"
           "function waterfillL2Masked(v, t, cash, active) {\n"
           "  var kLen = v.length, out = new Array(kLen); for (var i = 0; i < kLen; i++) out[i] = 0.0;\n"
           "  if (!kLen || cash <= 1e-9 || !active.length) return out;\n"
           "  var vNew = sumArr(v) + cash;\n"
           "  if (vNew <= 1e-9) {\n"
           "    var subT = 0.0; for (var k = 0; k < active.length; k++) subT += t[active[k]];\n"
           "    for (var k = 0; k < active.length; k++) out[active[k]] = cash * (subT > 1e-9 ? t[active[k]] / subT : 1.0 / active.length);\n"
           "    return fixResidual(out, active, cash);\n"
           "  }\n"
           "  var items = active.map(function(i) { return { i: i, d: t[i] * vNew - v[i] }; });\n"
           "  items.sort(function(a, b) { return b.d - a.d; });\n"
           "  var cumD = 0.0, lam = 0.0;\n"
           "  for (var k = 0; k < items.length; k++) {\n"
           "    cumD += items[k].d; lam = (cumD - cash) / (k + 1);\n"
           "    if (k === items.length - 1 || lam >= items[k + 1].d - 1e-12) break;\n"
           "  }\n"
           "  for (var k = 0; k < items.length; k++) out[items[k].i] = Math.max(0.0, items[k].d - lam);\n"
           "  return fixResidual(out, active, cash);\n"
           "}\n"
           "function proportionalMasked(v, t, cash, active) {\n"
           "  var kLen = v.length, out = new Array(kLen); for (var i = 0; i < kLen; i++) out[i] = 0.0;\n"
           "  if (!kLen || cash <= 1e-9 || !active.length) return out;\n"
           "  var vNew = sumArr(v) + cash;\n"
           "  var subT = 0.0; for (var k = 0; k < active.length; k++) subT += t[active[k]];\n"
           "  if (vNew <= 1e-9) {\n"
           "    for (var k = 0; k < active.length; k++) out[active[k]] = cash * (subT > 1e-9 ? t[active[k]] / subT : 1.0 / active.length);\n"
           "    return fixResidual(out, active, cash);\n"
           "  }\n"
           "  var defs = active.map(function(i) { return Math.max(0.0, t[i] * vNew - v[i]); }), sDef = sumArr(defs);\n"
           "  if (sDef > 1e-9) for (var k = 0; k < active.length; k++) out[active[k]] = cash * defs[k] / sDef;\n"
           "  else for (var k = 0; k < active.length; k++) out[active[k]] = cash * (subT > 1e-9 ? t[active[k]] / subT : 1.0 / active.length);\n"
           "  return fixResidual(out, active, cash);\n"
           "}\n"
           "function clampVal(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }\n"
           "function projectSimplexBounds(v, lo, hi) {\n"
           "  var k = v.length, low = v[0] - hi[0], high = v[0] - lo[0];\n"
           "  for (var i = 1; i < k; i++) { low = Math.min(low, v[i] - hi[i]); high = Math.max(high, v[i] - lo[i]); }\n"
           "  low -= 1.0; high += 1.0; var mid = 0.0;\n"
           "  for (var it = 0; it < 60; it++) {\n"
           "    mid = 0.5 * (low + high); var s = 0.0;\n"
           "    for (var i = 0; i < k; i++) s += clampVal(v[i] - mid, lo[i], hi[i]);\n"
           "    if (s > 1.0) low = mid; else high = mid;\n"
           "  }\n"
           "  var out = new Array(k), tot = 0.0;\n"
           "  for (var i = 0; i < k; i++) { out[i] = clampVal(v[i] - mid, lo[i], hi[i]); tot += out[i]; }\n"
           "  var rem = 1.0 - tot;\n"
           "  for (var i = 0; i < k && Math.abs(rem) > 1e-12; i++) {\n"
           "    var cand = clampVal(out[i] + rem, lo[i], hi[i]); rem -= (cand - out[i]); out[i] = cand;\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function minActiveRiskMasked(v, t, covRaw, cash, active) {\n"
           "  var kLen = v.length, vNew = sumArr(v) + cash;\n"
           "  if (!D.hasCov || !covRaw || covRaw.length !== kLen || cash <= 1e-9 || vNew <= 1e-9 || !active.length) return waterfillRelativeMasked(v, t, cash, active);\n"
           "  var isAct = new Array(kLen); for (var i = 0; i < kLen; i++) isAct[i] = false;\n"
           "  for (var k = 0; k < active.length; k++) isAct[active[k]] = true;\n"
           "  var tr = 0.0; for (var i = 0; i < kLen; i++) tr += covRaw[i][i];\n"
           "  var eps = 1e-10 * Math.max(1e-8, tr / Math.max(1, kLen)), cov = new Array(kLen);\n"
           "  for (var i = 0; i < kLen; i++) { cov[i] = new Array(kLen); for (var j = 0; j < kLen; j++) cov[i][j] = 0.5 * (covRaw[i][j] + covRaw[j][i]) + (i === j ? eps : 0.0); }\n"
           "  var alpha = cash / vNew, u = new Array(kLen), lo = new Array(kLen), hi = new Array(kLen);\n"
           "  for (var i = 0; i < kLen; i++) { u[i] = v[i] / vNew - t[i]; lo[i] = 0.0; hi[i] = isAct[i] ? 1.0 : 0.0; }\n"
           "  var c0 = waterfillRelativeMasked(v, t, cash, active), x = new Array(kLen);\n"
           "  for (var i = 0; i < kLen; i++) x[i] = c0[i] / cash;\n"
           "  x = projectSimplexBounds(x, lo, hi);\n"
           "  function objGrad(xk) {\n"
           "    var diff = new Array(kLen), f = 0.0, g = new Array(kLen);\n"
           "    for (var i = 0; i < kLen; i++) diff[i] = u[i] + alpha * xk[i];\n"
           "    for (var i = 0; i < kLen; i++) { var s = 0.0; for (var j = 0; j < kLen; j++) s += cov[i][j] * diff[j]; f += 0.5 * diff[i] * s; g[i] = alpha * s; }\n"
           "    return { f: f, grad: g };\n"
           "  }\n"
           "  var initStep = 2.0 / Math.max(1e-12, alpha * alpha * Math.max(1e-12, tr)), step = initStep;\n"
           "  for (var it = 0; it < 400; it++) {\n"
           "    var og = objGrad(x), f = og.f, grad = og.grad, gn = 0.0;\n"
           "    for (var i = 0; i < kLen; i++) gn += grad[i] * grad[i];\n"
           "    if (Math.sqrt(gn) < 1e-15) break;\n"
           "    var aStep = step, acc = false;\n"
           "    for (var bt = 0; bt < 30; bt++) {\n"
           "      var nextV = new Array(kLen); for (var i = 0; i < kLen; i++) nextV[i] = x[i] - aStep * grad[i];\n"
           "      var cand = projectSimplexBounds(nextV, lo, hi), fc = objGrad(cand).f, lin = 0.0, diffInf = 0.0;\n"
           "      for (var i = 0; i < kLen; i++) { lin += grad[i] * (cand[i] - x[i]); diffInf = Math.max(diffInf, Math.abs(cand[i] - x[i])); }\n"
           "      if (fc - f <= 1e-4 * lin || fc - f < -1e-15) {\n"
           "        x = cand; acc = true;\n"
           "        if (diffInf < 1e-10) { it = 400; break; }\n"
           "        step = Math.min(initStep * 8.0, aStep * 1.25); break;\n"
           "      }\n"
           "      aStep *= 0.5;\n"
           "    }\n"
           "    if (!acc) break;\n"
           "  }\n"
           "  var out = new Array(kLen); for (var i = 0; i < kLen; i++) out[i] = cash * Math.max(0.0, x[i]);\n"
           "  return fixResidual(out, active, cash);\n"
           "}\n"
           "function runMasked(strat, v, t, cash, covRaw, active) {\n"
           "  if (strat === 'waterfill-l2') return waterfillL2Masked(v, t, cash, active);\n"
           "  if (strat === 'min-active-risk' && covRaw) return minActiveRiskMasked(v, t, covRaw, cash, active);\n"
           "  if (strat === 'proportional') return proportionalMasked(v, t, cash, active);\n"
           "  return waterfillRelativeMasked(v, t, cash, active);\n"
           "}\n"
           "function solveWithMinOrder(strat, v, t, cash, minOrd, covRaw) {\n"
           "  var kLen = v.length, elig = new Array(kLen), active = [];\n"
           "  for (var i = 0; i < kLen; i++) { elig[i] = t[i] > 1e-9; if (elig[i]) active.push(i); }\n"
           "  if (!active.length || cash <= 1e-9) { var z = new Array(kLen); for (var i = 0; i < kLen; i++) z[i] = 0.0; return z; }\n"
           "  if (minOrd <= 1e-6) return runMasked(strat, v, t, cash, covRaw, active);\n"
           "  var vNew = sumArr(v) + cash;\n"
           "  if (cash < minOrd) {\n"
           "    var out = new Array(kLen); for (var i = 0; i < kLen; i++) out[i] = 0.0;\n"
           "    var best = active[0], bestR = vNew > 1e-9 ? v[best] / (t[best] * vNew) : -t[best];\n"
           "    for (var k = 1; k < active.length; k++) {\n"
           "      var idx = active[k], r = vNew > 1e-9 ? v[idx] / (t[idx] * vNew) : -t[idx];\n"
           "      if (r < bestR) { bestR = r; best = idx; }\n"
           "    }\n"
           "    out[best] = cash; return out;\n"
           "  }\n"
           "  for (;;) {\n"
           "    var act = []; for (var i = 0; i < kLen; i++) if (elig[i]) act.push(i);\n"
           "    var amts = runMasked(strat, v, t, cash, covRaw, act);\n"
           "    var drop = -1, minAmt = 1e18;\n"
           "    for (var k = 0; k < act.length; k++) {\n"
           "      var idx = act[k];\n"
           "      if (amts[idx] > 1e-6 && amts[idx] < minOrd - 1e-6 && amts[idx] < minAmt) { minAmt = amts[idx]; drop = idx; }\n"
           "    }\n"
           "    if (drop < 0 || act.length <= 1) return amts;\n"
           "    elig[drop] = false;\n"
           "  }\n"
           "}\n"
           "function allocateSubJS(subs, strat, macroCash, minOrd) {\n"
           "  if (!subs || !subs.length) return [];\n"
           "  var sv = subs.map(function(s) { return s.actualVal; });\n"
           "  var st = normTargetArr(subs.map(function(s) { return s.targetPct / 100.0; }));\n"
           "  var subStrat = (strat === 'min-active-risk') ? 'waterfill-relative' : strat;\n"
           "  return solveWithMinOrder(subStrat, sv, st, macroCash, minOrd, null);\n"
           "}\n"
           "function driftMetrics(w, t) {\n"
           "  var maxR = 0.0, sSq = 0.0, ar = null;\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    var d = w[i] - t[i]; sSq += d * d;\n"
           "    if (t[i] > 1e-9) maxR = Math.max(maxR, Math.max(0.0, (t[i] - w[i]) / t[i]));\n"
           "  }\n"
           "  if (D.hasCov && D.covMatrix && D.covMatrix.length === n && D.periodsPerYear > 0) {\n"
           "    var q = 0.0;\n"
           "    for (var i = 0; i < n; i++) for (var j = 0; j < n; j++) q += (w[i] - t[i]) * D.covMatrix[i][j] * (w[j] - t[j]);\n"
           "    ar = Math.sqrt(Math.max(0.0, D.periodsPerYear * q));\n"
           "  }\n"
           "  return { maxRelShortfall: maxR, rmse: Math.sqrt(sSq / Math.max(1, n)), activeRiskAnn: ar };\n"
           "}\n"
           "function getSelectedTargets() {\n"
           "  var sel = document.getElementById(wid + '-target-src');\n"
           "  var key = sel ? sel.value : 'configured';\n"
           "  if (key !== 'configured' && D.optTargets) {\n"
           "    for (var i = 0; i < D.optTargets.length; i++) if (D.optTargets[i].key === key) return normTargetArr(D.optTargets[i].weights);\n"
           "  }\n"
           "  return normTargetArr(D.configuredTargets);\n"
           "}\n"
           "function updateSubToggleLabel() {\n"
           "  var btn = document.getElementById(wid + '-toggle-subs');\n"
           "  if (!btn) return;\n"
           "  var allOpen = true;\n"
           "  for (var i = 0; i < n; i++) if (D.subAccounts[i] && D.subAccounts[i].length && !subOpen[i]) { allOpen = false; break; }\n"
           "  btn.textContent = allOpen ? D.labels.collapseSubs : D.labels.expandSubs;\n"
           "}\n"
           "function updateUI() {\n"
           "  var cashEl = document.getElementById(wid + '-cash');\n"
           "  var minEl = document.getElementById(wid + '-min-order');\n"
           "  var stratEl = document.getElementById(wid + '-strategy');\n"
           "  if (!cashEl || !stratEl) return;\n"
           "  var rawCash = parseFloat((cashEl.value || '').replace(',', '.'));\n"
           "  var cash = (!isNaN(rawCash) && rawCash > 0.0) ? rawCash : 0.0;\n"
           "  var rawMin = minEl ? parseFloat((minEl.value || '0').replace(',', '.')) : 0.0;\n"
           "  var minOrd = (!isNaN(rawMin) && rawMin > 0.0) ? rawMin : 0.0;\n"
           "  var strat = stratEl.value || 'waterfill-relative';\n"
           "  var t = getSelectedTargets(), v = D.actuals;\n"
           "  var amts = solveWithMinOrder(strat, v, t, cash, minOrd, D.covMatrix);\n"
           "  var vBefore = sumArr(v), vAfter = vBefore + cash, exCash = exactRebalanceCash(v, t);\n"
           "  var curW = new Array(n), newW = new Array(n), newV = new Array(n);\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    newV[i] = v[i] + amts[i];\n"
           "    curW[i] = Math.abs(vBefore) > 1e-9 ? v[i] / vBefore : 0.0;\n"
           "    newW[i] = Math.abs(vAfter) > 1e-9 ? newV[i] / vAfter : 0.0;\n"
           "  }\n"
           "  var descEl = document.getElementById(wid + '-desc');\n"
           "  if (descEl) {\n"
           "    if (strat === 'waterfill-l2') descEl.textContent = D.labels.strategyDescWaterfillL2;\n"
           "    else if (strat === 'min-active-risk') descEl.textContent = D.labels.strategyDescMinActiveRisk;\n"
           "    else if (strat === 'proportional') descEl.textContent = D.labels.strategyDescProportional;\n"
           "    else descEl.textContent = D.labels.strategyDescWaterfillRelative;\n"
           "  }\n"
           "  var bm = driftMetrics(curW, t), am = driftMetrics(newW, t);\n"
           "  var sumEl = document.getElementById(wid + '-summary');\n"
           "  if (sumEl) {\n"
           "    var parts = [\n"
           "      D.labels.portfolioLbl + ': ' + fmtCur(vBefore) + ' -> ' + fmtCur(vAfter),\n"
           "      D.labels.maxShortfallLbl + ': ' + (bm.maxRelShortfall * 100.0).toFixed(1) + '% -> ' + (am.maxRelShortfall * 100.0).toFixed(1) + '%',\n"
           "      D.labels.rmseLbl + ': ' + (bm.rmse * 100.0).toFixed(2) + ' pp -> ' + (am.rmse * 100.0).toFixed(2) + ' pp'\n"
           "    ];\n"
           "    if (bm.activeRiskAnn !== null && am.activeRiskAnn !== null) {\n"
           "      parts.push(D.labels.activeRiskLbl + ': ' + (bm.activeRiskAnn * 100.0).toFixed(2) + '% -> ' + (am.activeRiskAnn * 100.0).toFixed(2) + '%');\n"
           "    }\n"
           "    if (exCash <= 0.01) parts.push(D.labels.alreadyBalanced);\n"
           "    else {\n"
           "      var exTxt = D.labels.exactCashLbl + ': ' + fmtCur(exCash);\n"
           "      if (cash > 1e-6 && cash < exCash - 0.01) exTxt += ' (~' + (exCash / cash).toFixed(1) + ' ' + D.labels.monthsApproxLbl + ')';\n"
           "      parts.push(exTxt);\n"
           "    }\n"
           "    sumEl.textContent = parts.join('  |  ');\n"
           "  }\n"
           "  var tbl = document.getElementById(wid + '-tbl');\n"
           "  if (!tbl) return;\n"
           "  var tbody = tbl.querySelector('tbody'), tfoot = tbl.querySelector('tfoot');\n"
           "  if (tbody) {\n"
           "    tbody.innerHTML = '';\n"
           "    for (var i = 0; i < n; i++) {\n"
           "      (function(idx) {\n"
           "        var subs = D.subAccounts[idx] || [];\n"
           "        var hasSubs = subs.length > 0;\n"
           "        var tr = document.createElement('tr');\n"
           "        tr.className = 'aa-contrib-macro' + (hasSubs ? ' aa-has-kids' : '');\n"
           "        if (hasSubs) {\n"
           "          tr.onclick = function() { subOpen[idx] = !subOpen[idx]; updateUI(); };\n"
           "        }\n"
           "        var pctC = cash > 1e-9 ? (100.0 * amts[idx] / cash) : 0.0;\n"
           "        var curP = curW[idx] * 100.0, tgtP = t[idx] * 100.0, newP = newW[idx] * 100.0;\n"
           "        var remPP = newP - tgtP, remRel = tgtP > 1e-6 ? 100.0 * remPP / tgtP : 0.0;\n"
           "        var cls = remPP > 0.005 ? ' aa-pos' : (remPP < -0.005 ? ' aa-neg' : '');\n"
           "        var barW = Math.min(100.0, Math.max(0.0, pctC)).toFixed(1);\n"
           "        var nameHtml = (hasSubs ? '<span class=\"aa-alloc-caret\">' + (subOpen[idx] ? '\\u25be' : '\\u25b8') + '</span> ' : '');\n"
           "        var td0 = document.createElement('td'); td0.innerHTML = nameHtml; var spN = document.createElement('span'); spN.textContent = D.names[idx]; td0.appendChild(spN); tr.appendChild(td0);\n"
           "        var cells = [\n"
           "          { txt: fmtCur(v[idx]), cls: 'aa-num' },\n"
           "          { txt: curP.toFixed(2) + '%', cls: 'aa-num' },\n"
           "          { txt: tgtP.toFixed(2) + '%', cls: 'aa-num' },\n"
           "          { txt: fmtCur(amts[idx]), cls: 'aa-num aa-contrib-amt' },\n"
           "          { html: '<span class=\"aa-cbar-wrap\"><span class=\"aa-cbar-fill\" style=\"width:' + barW + '%\"></span></span> ' + pctC.toFixed(1) + '%', cls: 'aa-num' },\n"
           "          { txt: fmtCur(newV[idx]), cls: 'aa-num' },\n"
           "          { txt: newP.toFixed(2) + '%', cls: 'aa-num' },\n"
           "          { txt: fmtSignedPct(remPP, 2), cls: 'aa-num' + cls },\n"
           "          { txt: tgtP > 1e-6 ? fmtSignedPct(remRel, 2) : '—', cls: 'aa-num' + cls }\n"
           "        ];\n"
           "        for (var c = 0; c < cells.length; c++) {\n"
           "          var td = document.createElement('td');\n"
           "          if (cells[c].cls) td.className = cells[c].cls;\n"
           "          if (cells[c].html !== undefined) td.innerHTML = cells[c].html; else td.textContent = cells[c].txt;\n"
           "          tr.appendChild(td);\n"
           "        }\n"
           "        tbody.appendChild(tr);\n"
           "        if (hasSubs) {\n"
           "          var sAmts = allocateSubJS(subs, strat, amts[idx], minOrd);\n"
           "          for (var j = 0; j < subs.length; j++) {\n"
           "            var s = subs[j], sAmt = sAmts[j] || 0.0, sNew = s.actualVal + sAmt;\n"
           "            var sPctC = cash > 1e-9 ? (100.0 * sAmt / cash) : 0.0;\n"
           "            var strTr = document.createElement('tr');\n"
           "            strTr.className = 'aa-contrib-sub';\n"
           "            strTr.style.display = subOpen[idx] ? '' : 'none';\n"
           "            var std0 = document.createElement('td'); std0.style.paddingLeft = '24px'; std0.textContent = '\\u21b3 ' + s.name; strTr.appendChild(std0);\n"
           "            var sCells = [\n"
           "              { txt: fmtCur(s.actualVal), cls: 'aa-num' },\n"
           "              { txt: '—', cls: 'aa-num' },\n"
           "              { txt: (s.normWeight * 100.0).toFixed(1) + '% macro', cls: 'aa-num' },\n"
           "              { txt: fmtCur(sAmt), cls: 'aa-num aa-contrib-amt' },\n"
           "              { txt: sPctC.toFixed(1) + '%', cls: 'aa-num' },\n"
           "              { txt: fmtCur(sNew), cls: 'aa-num' },\n"
           "              { txt: '—', cls: 'aa-num' }, { txt: '—', cls: 'aa-num' }, { txt: '—', cls: 'aa-num' }\n"
           "            ];\n"
           "            for (var sc = 0; sc < sCells.length; sc++) {\n"
           "              var std = document.createElement('td'); std.className = sCells[sc].cls; std.textContent = sCells[sc].txt; strTr.appendChild(std);\n"
           "            }\n"
           "            tbody.appendChild(strTr);\n"
           "          }\n"
           "        }\n"
           "      })(i);\n"
           "    }\n"
           "  }\n"
           "  if (tfoot) {\n"
           "    tfoot.innerHTML = '';\n"
           "    var ftr = document.createElement('tr');\n"
           "    ftr.className = 'aa-contrib-total';\n"
           "    var fVals = [D.labels.totalLbl, fmtCur(vBefore), '100.00%', '100.00%', fmtCur(cash), (cash > 1e-9 ? '100.0%' : '0.0%'), fmtCur(vAfter), '100.00%', '0.00%', '0.00%'];\n"
           "    for (var c = 0; c < fVals.length; c++) {\n"
           "      var ftd = document.createElement('td');\n"
           "      if (c > 0) ftd.className = 'aa-num';\n"
           "      ftd.textContent = fVals[c];\n"
           "      ftr.appendChild(ftd);\n"
           "    }\n"
           "    tfoot.appendChild(ftr);\n"
           "  }\n"
           "  updateSubToggleLabel();\n"
           "}\n"
           "var card = document.getElementById(wid + '-card');\n"
           (js-report-option-sync-snippet)
           "function syncContribOptions() {\n"
           "  if (!D.optionMeta) return;\n"
           "  var cashEl = document.getElementById(wid + '-cash');\n"
           "  var minEl = document.getElementById(wid + '-min-order');\n"
           "  var stratEl = document.getElementById(wid + '-strategy');\n"
           "  var tgtEl = document.getElementById(wid + '-target-src');\n"
           "  var updates = [];\n"
           "  if (cashEl) {\n"
           "    var rc = parseFloat((cashEl.value || '').replace(',', '.'));\n"
           "    updates.push({ section: D.optionMeta.section, name: D.optionMeta.cashName, value: (!isNaN(rc) && rc > 0.0) ? rc : 0.0 });\n"
           "  }\n"
           "  if (minEl) {\n"
           "    var rm = parseFloat((minEl.value || '0').replace(',', '.'));\n"
           "    updates.push({ section: D.optionMeta.section, name: D.optionMeta.minOrderName, value: (!isNaN(rm) && rm > 0.0) ? rm : 0.0 });\n"
           "  }\n"
           "  if (stratEl && stratEl.value) updates.push({ section: D.optionMeta.section, name: D.optionMeta.strategyName, value: stratEl.value });\n"
           "  if (tgtEl && tgtEl.value) updates.push({ section: D.optionMeta.section, name: D.optionMeta.targetSourceName, value: tgtEl.value });\n"
           "  syncReportOptions(D.reportId, updates);\n"
           "}\n"
           "if (card) {\n"
           "  var cashEl = document.getElementById(wid + '-cash');\n"
           "  var minEl = document.getElementById(wid + '-min-order');\n"
           "  var stratEl = document.getElementById(wid + '-strategy');\n"
           "  var tgtEl = document.getElementById(wid + '-target-src');\n"
           "  var subBtn = document.getElementById(wid + '-toggle-subs');\n"
           "  if (cashEl) { cashEl.oninput = function() { updateUI(); syncContribOptions(); }; cashEl.onchange = function() { updateUI(); syncContribOptions(); }; }\n"
           "  if (minEl) { minEl.oninput = function() { updateUI(); syncContribOptions(); }; minEl.onchange = function() { updateUI(); syncContribOptions(); }; }\n"
           "  if (stratEl) stratEl.onchange = function() { updateUI(); syncContribOptions(); };\n"
           "  if (tgtEl) tgtEl.onchange = function() { updateUI(); syncContribOptions(); };\n"
           "  if (subBtn) subBtn.onclick = function() {\n"
           "    var anyClosed = false;\n"
           "    for (var i = 0; i < n; i++) if (D.subAccounts[i] && D.subAccounts[i].length && !subOpen[i]) { anyClosed = true; break; }\n"
           "    for (var i = 0; i < n; i++) subOpen[i] = anyClosed;\n"
           "    updateUI();\n"
           "  };\n"
           "  var pBtns = card.querySelectorAll('[data-aa-preset]');\n"
           "  for (var i = 0; i < pBtns.length; i++) {\n"
           "    pBtns[i].onclick = function() {\n"
           "      var p = this.getAttribute('data-aa-preset');\n"
           "      var t = getSelectedTargets(), vTot = sumArr(D.actuals);\n"
           "      var val = 0.0;\n"
           "      if (p === 'exact') val = exactRebalanceCash(D.actuals, t);\n"
           "      else if (p === 'clear') val = 0.0;\n"
           "      else val = Math.max(0.0, vTot * parseFloat(p));\n"
           "      if (cashEl) cashEl.value = val.toFixed(2);\n"
           "      updateUI();\n"
           "      syncContribOptions();\n"
           "    };\n"
           "  }\n"
           "}\n"
           "updateUI();\n"
           "if (typeof window !== 'undefined' && typeof window.addEventListener === 'function') {\n"
           "  window.addEventListener('aa-opt-strategies-updated', function(ev) {\n"
           "    if (!ev || !ev.detail || !ev.detail.strategies || !D.optTargets) return;\n"
           "    var namesArr = ev.detail.names || [], stratsArr = ev.detail.strategies;\n"
           "    var selEl = document.getElementById(wid + '-target-src');\n"
           "    var incomingKeys = {};\n"
           "    var wByName = function(st) {\n"
           "      var m = {};\n"
           "      for (var j = 0; j < namesArr.length && st.weights && j < st.weights.length; j++) m[namesArr[j]] = st.weights[j];\n"
           "      return m;\n"
           "    };\n"
           "    for (var s = 0; s < stratsArr.length; s++) {\n"
           "      var st = stratsArr[s];\n"
           "      if (!st || !st.key) continue;\n"
           "      incomingKeys[st.key] = true;\n"
           "      var mapN = wByName(st);\n"
           "      var nextW = new Array(n);\n"
           "      for (var i = 0; i < n; i++) nextW[i] = mapN.hasOwnProperty(D.names[i]) ? mapN[D.names[i]] : 0.0;\n"
           "      var matchedT = null;\n"
           "      for (var t = 0; t < D.optTargets.length; t++) {\n"
           "        if (D.optTargets[t].key === st.key) { matchedT = D.optTargets[t]; break; }\n"
           "      }\n"
           "      if (matchedT) {\n"
           "        matchedT.weights = nextW;\n"
           "        if (st.label) matchedT.label = st.label;\n"
           "      } else {\n"
           "        D.optTargets.push({ key: st.key, label: st.label || st.key, weights: nextW });\n"
           "      }\n"
           "      if (selEl) {\n"
           "        var optEl = null;\n"
           "        for (var oi = 0; oi < selEl.options.length; oi++) {\n"
           "          if (selEl.options[oi].value === st.key) { optEl = selEl.options[oi]; break; }\n"
           "        }\n"
           "        if (!optEl) {\n"
           "          optEl = document.createElement('option');\n"
           "          optEl.value = st.key;\n"
           "          selEl.appendChild(optEl);\n"
           "        }\n"
           "        optEl.textContent = st.label || st.key;\n"
           "      }\n"
           "    }\n"
           "    for (var ti = D.optTargets.length - 1; ti >= 0; ti--) {\n"
           "      if (!incomingKeys[D.optTargets[ti].key]) D.optTargets.splice(ti, 1);\n"
           "    }\n"
           "    if (selEl) {\n"
           "      var prevVal = selEl.value;\n"
           "      for (var oi = selEl.options.length - 1; oi >= 0; oi--) {\n"
           "        var ov = selEl.options[oi].value;\n"
           "        if (ov && ov !== 'configured' && !incomingKeys[ov]) selEl.remove(oi);\n"
           "      }\n"
           "      if (prevVal && prevVal !== 'configured' && !incomingKeys[prevVal]) {\n"
           "        selEl.value = 'configured';\n"
           "        updateUI();\n"
           "        syncContribOptions();\n"
           "      } else if (selEl.value && selEl.value !== 'configured') {\n"
           "        updateUI();\n"
           "      }\n"
           "    }\n"
           "  });\n"
           "}\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      "<style type='text/css'>\n"
      ".aa-contrib-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin:10px 0 18px 0; box-sizing:border-box; }\n"
      ".aa-contrib-controls { display:flex; flex-wrap:wrap; gap:10px; align-items:center; justify-content:space-between; margin-bottom:8px; }\n"
      ".aa-contrib-left { display:flex; flex-wrap:wrap; gap:10px; align-items:center; }\n"
      ".aa-contrib-ctrl { font-size:0.88em; color:#334155; display:inline-flex; align-items:center; gap:5px; }\n"
      ".aa-contrib-ctrl select { padding:3px 6px; border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; }\n"
      ".aa-contrib-cash-input { width:115px; padding:3px 6px; border:1px solid #2563eb; border-radius:3px; text-align:right; font-weight:600; background:#ffffff; }\n"
      ".aa-contrib-min-input { width:90px; padding:3px 6px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; background:#ffffff; }\n"
      ".aa-contrib-presets { display:inline-flex; flex-wrap:wrap; gap:4px; }\n"
      ".aa-contrib-presets button, .aa-contrib-subbtn { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#334155; padding:3px 8px; font-size:0.82em; cursor:pointer; }\n"
      ".aa-contrib-presets button:hover, .aa-contrib-subbtn:hover { background:#eff6ff; border-color:#93c5fd; }\n"
      ".aa-contrib-presets button.accent { background:#eef6ff; border-color:#2563eb; color:#1d4ed8; font-weight:600; }\n"
      ".aa-contrib-desc { font-size:0.84em; color:#475569; margin-bottom:6px; }\n"
      ".aa-contrib-summary { font-size:0.85em; color:#1e293b; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; padding:6px 9px; margin-bottom:8px; }\n"
      ".aa-contrib-tbl { width:100%; border-collapse:collapse; font-size:0.86em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".aa-contrib-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".aa-contrib-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".aa-contrib-tbl th.aa-num, .aa-contrib-tbl td.aa-num { text-align:right; white-space:nowrap; }\n"
      ".aa-contrib-macro { font-weight:500; }\n"
      ".aa-contrib-sub { background:#fafaf9; color:#475569; font-size:0.94em; }\n"
      ".aa-contrib-amt { font-weight:600; color:#1d4ed8; }\n"
      ".aa-contrib-total td { font-weight:600; background:#f8fafc; border-top:1px solid #cbd5e1; }\n"
      ".aa-cbar-wrap { display:inline-block; width:46px; height:8px; background:#e2e8f0; border-radius:4px; overflow:hidden; vertical-align:middle; }\n"
      ".aa-cbar-fill { display:block; height:100%; background:#2563eb; }\n"
      "</style>\n"
      "<div class='aa-contrib-card' id='" wid "-card' style='width:" width-css ";'>\n"
      "  <div class='aa-contrib-controls'>\n"
      "    <div class='aa-contrib-left'>\n"
      "      <label class='aa-contrib-ctrl'>" (gnc:html-string-sanitize (format #f (G_ "Contribution Cash (~a)") cur-iso))
      " <input type='number' class='aa-contrib-cash-input' id='" wid "-cash' min='0' step='any' value='" (format #f "~,2f" cash) "' /></label>\n"
      "      <label class='aa-contrib-ctrl'>" (gnc:html-string-sanitize (format #f (G_ "Min Order (~a)") cur-iso))
      " <input type='number' class='aa-contrib-min-input' id='" wid "-min-order' min='0' step='any' value='" (format #f "~,2f" min-order) "' /></label>\n"
      "      <div class='aa-contrib-presets'>\n"
      "        <button type='button' data-aa-preset='0.01'>+1%</button>\n"
      "        <button type='button' data-aa-preset='0.02'>+2%</button>\n"
      "        <button type='button' data-aa-preset='0.05'>+5%</button>\n"
      "        <button type='button' data-aa-preset='0.10'>+10%</button>\n"
      "        <button type='button' class='accent' data-aa-preset='exact'>" (gnc:html-string-sanitize (G_ "Exact Rebalance")) "</button>\n"
      "        <button type='button' data-aa-preset='clear'>" (gnc:html-string-sanitize (G_ "Clear")) "</button>\n"
      "      </div>\n"
      "    </div>\n"
      "    <div class='aa-contrib-left'>\n"
      "      <label class='aa-contrib-ctrl'>" (gnc:html-string-sanitize (G_ "Strategy"))
      " <select id='" wid "-strategy'>\n" strategy-select-html "</select></label>\n"
      target-select-html
      (if has-any-subs?
          (string-append "      <button type='button' class='aa-contrib-subbtn' id='" wid "-toggle-subs'>"
                         (gnc:html-string-sanitize (G_ "Expand Sub-Orders")) "</button>\n")
          "")
      "    </div>\n"
      "  </div>\n"
      "  <div class='aa-contrib-desc' id='" wid "-desc'>"
      (gnc:html-string-sanitize
       (cond
        ((string=? cur-strat "waterfill-l2")
         (G_ "Absolute Water-Filling projects onto the non-negative simplex to minimize Euclidean (L2 / percentage-point RMSE) deviation across all macro classes."))
        ((string=? cur-strat "min-active-risk")
         (G_ "Min Active Risk uses the historical macro class covariance matrix to direct cash where it reduces annualized tracking error variance the most."))
        ((string=? cur-strat "proportional")
         (G_ "Proportional allocates cash in proportion to each underweight class's positive currency deficit at V + C."))
        (else
         (G_ "Relative Water-Filling equalizes the post-contribution funding ratio (Actual / Target) across the most underweight macro classes first — minimizing worst relative shortfall, chi-squared drift, and KL divergence without selling."))))
      "</div>\n"
      "  <div class='aa-contrib-summary' id='" wid "-summary'>"
      (gnc:html-string-sanitize summary-text)
      "</div>\n"
      "  <div style='overflow-x:auto;'>\n"
      "    <table class='aa-contrib-tbl' id='" wid "-tbl'>\n"
      "      <thead><tr>"
      "<th>" (gnc:html-string-sanitize (G_ "Macro Class")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Current Value")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Current %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Target %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Contribution")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "% of Cash")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "New Value")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "New %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Remaining Diff (% pts)")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Remaining Diff vs Target")) "</th>"
      "</tr></thead>\n"
      "      <tbody>\n" rows-html "      </tbody>\n"
      "      <tfoot><tr class='aa-contrib-total'>"
      "<td>" (gnc:html-string-sanitize (G_ "Total")) "</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency total-before))) "</td>"
      "<td class='aa-num'>100.00%</td><td class='aa-num'>100.00%</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency cash))) "</td>"
      "<td class='aa-num'>" (if (> cash 1e-9) "100.0%" "0.0%") "</td>"
      "<td class='aa-num'>" (gnc:html-string-sanitize (gnc:monetary->string (float->monetary report-currency total-after))) "</td>"
      "<td class='aa-num'>100.00%</td><td class='aa-num'>0.00%</td><td class='aa-num'>0.00%</td>"
      "</tr></tfoot>\n"
      "    </table>\n"
      "  </div>\n"
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (lookback-option->years sym)
  (case sym
    ((auto-10y 10y) 10)
    ((5y) 5)
    ((3y) 3)
    ((1y) 1)
    (else #f)))

(define (collect-macro-constituents macro-node target-curr-code acct-end-val acct->direct)
  (let* ((accts (macro-universe-accts macro-node))
         (raw-entries
          (filter-map
           (lambda (a)
             (let* ((comm (xaccAccountGetCommodity a))
                    (spec (and comm (gnc:commodity->history-spec comm target-curr-code))))
               (and spec
                    (list spec
                          (max 0.0 (acct-end-val a))
                          (max 0.0 (or (hash-ref acct->direct a) 0.0))))))
           accts)))
    (if (null? raw-entries)
        '()
        (let* ((val-sum (fold + 0.0 (map cadr raw-entries)))
               (tgt-sum (fold + 0.0 (map caddr raw-entries)))
               (grouped (make-hash-table))
               (order '()))
          (for-each
           (lambda (item)
             (let* ((spec (car item))
                    (w (cond ((> val-sum 1e-6) (cadr item))
                             ((> tgt-sum 1e-6) (caddr item))
                             (else 1.0))))
               (when (> w 0.0)
                 (unless (hash-ref grouped spec)
                   (set! order (cons spec order)))
                 (hash-set! grouped spec (+ (or (hash-ref grouped spec) 0.0) w)))))
           raw-entries)
          (map (lambda (s) (cons s (hash-ref grouped s)))
               (reverse order))))))

(define (extend-opt-dates-list dates-list interval start-t64 to-t64)
  (if (or (null? dates-list) (>= start-t64 (car dates-list)))
      dates-list
      (let* ((opt-interval (if (memq interval '(DayDelta WeekDelta TwoWeekDelta))
                               'MonthDelta
                               interval))
             (raw (dedupe-sorted-numbers
                   (map gnc:time64-end-day-time
                        (gnc:make-date-list
                         (time64-midday start-t64)
                         (time64-midday to-t64)
                         (gnc:deltasym-to-delta opt-interval)))))
             (with-end (cond
                        ((null? raw) (list start-t64 to-t64))
                        ((< (last raw) to-t64) (append raw (list to-t64)))
                        (else raw))))
        (if (< (length with-end) (length dates-list))
            dates-list
            with-end))))

(define (compute-macro-optimization-context root active-macro-nodes dates-list
                                            report-currency exchange-fn
                                            opt-min-w-pct opt-max-w-pct
                                            opt-fallback-rf-pct
                                            opt-cov-estimator opt-bl-view-pct
                                            opt-history-lookback opt-proxy-brl-cdi?
                                            interval acct-end-val acct->direct)
  (if (< (length active-macro-nodes) 2)
      `((result . ((ok . #f)
                   (reason . insufficient-macros)
                   (message . ,(G_ "Configure at least 2 macro classes to compute portfolio optimization strategies."))))
        (excludedMacros . ())
        (cdiNeedsFetch . #f)
        (historyNeedsFetch . #f)
        (cacheDir . "")
        (fromIso . "")
        (toIso . "")
        (fetchStartIso . "")
        (optFromIso . "")
        (optToIso . "")
        (targetCurrency . "BRL")
        (fetchSpecs . ("CDI"))
        (macroProvenance . ())
        (macrosTargetSum . 0.0)
        (macrosActualSum . 0.0))
      (let* ((iso-date (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
             (target-curr-code (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
             (lookback-years (lookback-option->years opt-history-lookback))
             (rep-from-t64 (car dates-list))
             (rep-to-t64 (last dates-list))
             (rep-from-iso (gnc-print-time64 rep-from-t64 iso-date))
             (rep-to-iso (gnc-print-time64 rep-to-t64 iso-date))
             (today-iso (gnc-print-time64 (gnc:get-today) iso-date))
             (fetch-start-t64 (if lookback-years
                                  (min rep-from-t64 (subtract-years-time64 rep-to-t64 lookback-years))
                                  rep-from-t64))
             (fetch-start-iso (gnc-print-time64 fetch-start-t64 iso-date))
             (cache-dir (gnc:benchmark-cache-dir))
             (cdi-path (string-append cache-dir "/CDI.csv"))
             (cdi-meta (gnc:read-benchmark-cache-meta cdi-path))
             (cdi-f-start (assoc-ref cdi-meta 'fetchedStart))
             (cdi-f-end (assoc-ref cdi-meta 'fetchedEnd))
             (cdi-rows (or (assoc-ref cdi-meta 'rows) '()))
             (cdi-needs-fetch?
              (gnc:benchmark-needs-fetch? cdi-f-start cdi-f-end
                                          (if lookback-years fetch-start-iso rep-from-iso)
                                          rep-to-iso today-iso))
             (macro-constituents-map
              (map (lambda (m)
                     (cons m (collect-macro-constituents m target-curr-code acct-end-val acct->direct)))
                   active-macro-nodes))
             (market-specs
              (delete-duplicates
               (filter string?
                       (append-map (lambda (p) (map car (cdr p)))
                                   macro-constituents-map))
               string=?))
             (fetch-specs (cons "CDI" market-specs))
             (history-needs-fetch? cdi-needs-fetch?)
             (earliest-market-iso #f))
        (when lookback-years
          (for-each
           (lambda (spec)
             (let* ((key (gnc:benchmark-spec->key spec))
                    (meta (if key
                              (gnc:read-benchmark-cache-meta (string-append cache-dir "/" key ".csv"))
                              '((rows . ()))))
                    (f-start (assoc-ref meta 'fetchedStart))
                    (f-end (assoc-ref meta 'fetchedEnd))
                    (rows (or (assoc-ref meta 'rows) '()))
                    (earliest (or (assoc-ref meta 'earliestAvailable)
                                  (and (pair? rows) (caar rows)))))
               (when (gnc:benchmark-needs-fetch? f-start f-end fetch-start-iso rep-to-iso today-iso)
                 (set! history-needs-fetch? #t))
               (when (and (string? earliest) (pair? rows))
                 (when (or (not earliest-market-iso) (string<? earliest earliest-market-iso))
                   (set! earliest-market-iso earliest)))
               ;; Check FX cache when a cached Yahoo ticker uses a foreign currency.
               (when (and (string-prefix? "YAHOO:" spec) (assoc-ref meta 'currency))
                 (let ((nc (string-upcase (assoc-ref meta 'currency))))
                   (unless (string=? nc target-curr-code)
                     (let* ((fx-spec (string-append "FX:" nc ":" target-curr-code))
                            (fx-key (gnc:benchmark-spec->key fx-spec))
                            (fx-meta (gnc:read-benchmark-cache-meta
                                      (string-append cache-dir "/" fx-key ".csv"))))
                       (when (gnc:benchmark-needs-fetch?
                              (assoc-ref fx-meta 'fetchedStart)
                              (assoc-ref fx-meta 'fetchedEnd)
                              fetch-start-iso rep-to-iso today-iso)
                         (set! history-needs-fetch? #t))))))))
           market-specs))

        (let* ((use-extended? (and lookback-years
                                   earliest-market-iso
                                   (string<? earliest-market-iso rep-from-iso)))
               (opt-start-t64
                (if use-extended?
                    (max fetch-start-t64
                         (min rep-from-t64
                              (or (iso-date->start-time64 earliest-market-iso) fetch-start-t64)))
                    rep-from-t64))
               (opt-dates-list
                (if (and use-extended? (< opt-start-t64 rep-from-t64))
                    (extend-opt-dates-list dates-list interval opt-start-t64 rep-to-t64)
                    dates-list))
               (opt-date-isos (map (cut gnc-print-time64 <> iso-date) opt-dates-list))
               (opt-from-iso (car opt-date-isos))
               (opt-to-iso (last opt-date-isos))
               (return-accts
                (if root
                    (filter (lambda (a)
                              (memv (xaccAccountGetType a)
                                    (list ACCT-TYPE-INCOME ACCT-TYPE-EXPENSE)))
                            (gnc-account-get-descendants root))
                    '()))
               (return-acct-set (let ((h (make-hash-table)))
                                  (for-each (cut hash-set! h <> #t) return-accts)
                                  h))
               (included '())
               (excluded '())
               (prov-list '()))
          (for-each
           (lambda (pair)
             (let* ((m (car pair))
                    (const-entries (cdr pair)))
               (call-with-values
                   (lambda ()
                     (gnc:compute-account-set-twr-series
                      (macro-universe-accts m) opt-dates-list report-currency
                      exchange-fn return-acct-set))
                 (lambda (gnc-twr gnc-act)
                   (if (and lookback-years (pair? const-entries))
                       (call-with-values
                           (lambda ()
                             (gnc:stitch-macro-twr-with-backfill
                              gnc-twr gnc-act const-entries opt-date-isos
                              cache-dir target-curr-code cdi-rows opt-proxy-brl-cdi?))
                         (lambda (st-twr st-act prov)
                           (let ((tot-p (+ (assoc-ref prov 'gncPeriods)
                                           (assoc-ref prov 'backfillPeriods))))
                             (set! prov-list (cons (cons (macro-name m) prov) prov-list))
                             (if (and st-twr (>= tot-p 2))
                                 (set! included (cons (list m st-twr st-act) included))
                                 (set! excluded (cons (macro-name m) excluded))))))
                       (begin
                         (set! prov-list
                           (cons (cons (macro-name m)
                                       `((gncPeriods . ,(if gnc-twr (- (length opt-dates-list) 1) 0))
                                         (backfillPeriods . 0)
                                         (usedCdiProxy . #f)
                                         (specsUsed . ())
                                         (earliestDate . ,opt-from-iso)))
                                 prov-list))
                         (if gnc-twr
                             (set! included (cons (list m gnc-twr gnc-act) included))
                             (set! excluded (cons (macro-name m) excluded)))))))))
           macro-constituents-map)
          (set! included (reverse included))
          (set! excluded (reverse excluded))
          (set! prov-list (reverse prov-list))
          (let* ((cdi-series (gnc:compute-cdi-return-series cdi-rows opt-date-isos))
                 (inc-macros (map car included))
                 (tgt-raw (map macro-effective inc-macros))
                 (act-raw (map macro-actual-pct inc-macros))
                 (tgt-sum (fold + 0.0 tgt-raw))
                 (act-sum (fold + 0.0 act-raw))
                 (n-inc (length inc-macros))
                 (unif (if (> n-inc 0) (/ 1.0 n-inc) 1.0))
                 (cur-tgt-norm
                  (if (> tgt-sum 1e-6)
                      (map (lambda (v) (/ v tgt-sum)) tgt-raw)
                      (make-list n-inc unif)))
                 (cur-act-norm
                  (if (> act-sum 1e-6)
                      (map (lambda (v) (/ v act-sum)) act-raw)
                      (make-list n-inc unif)))
                 (min-w-list
                  (map (lambda (m)
                         (/ (or (macro-opt-min m) opt-min-w-pct) 100.0))
                       inc-macros))
                 (max-w-list
                  (map (lambda (m)
                         (/ (or (macro-opt-max m) opt-max-w-pct) 100.0))
                       inc-macros))
                 (res (gnc:portfolio-optimize-macro-classes
                       (map macro-name inc-macros)
                       (map cadr included)
                       (map caddr included)
                       opt-dates-list
                       cdi-series
                       (/ opt-fallback-rf-pct 100.0)
                       min-w-list
                       max-w-list
                       cur-tgt-norm
                       cur-act-norm
                       #:cov-estimator opt-cov-estimator
                       #:bl-view-weight (/ opt-bl-view-pct 100.0))))
            `((result . ,res)
              (excludedMacros . ,excluded)
              (cdiNeedsFetch . ,cdi-needs-fetch?)
              (historyNeedsFetch . ,history-needs-fetch?)
              (cacheDir . ,cache-dir)
              (fromIso . ,rep-from-iso)
              (toIso . ,rep-to-iso)
              (fetchStartIso . ,fetch-start-iso)
              (optFromIso . ,opt-from-iso)
              (optToIso . ,opt-to-iso)
              (targetCurrency . ,target-curr-code)
              (fetchSpecs . ,fetch-specs)
              (macroProvenance . ,prov-list)
              (macrosTargetSum . ,tgt-sum)
              (macrosActualSum . ,act-sum)))))))

(define (asset-allocation-renderer report-obj export-type)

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

         (alloc-str (get-option pagename-allocation optname-target-allocations))
         (account-levels (get-option pagename-allocation optname-levels))
         (contrib-cash (get-option pagename-allocation optname-contribution-cash))
         (contrib-strategy (get-option pagename-allocation optname-contribution-strategy))
         (contrib-target-source (get-option pagename-allocation optname-contribution-target-source))
         (alloc-target-source (get-option pagename-allocation optname-alloc-target-source))
         (contrib-min-order (get-option pagename-allocation optname-contribution-min-order))
         (band-abs-pp (get-option pagename-allocation optname-band-abs-pp))
         (band-rel-pct (get-option pagename-allocation optname-band-rel-pct))
         (macro-classes-str (get-option pagename-macro-classes optname-macro-classes))
         (report-id (and report-obj (gnc:report-id report-obj)))

         (show-fullname? (get-option gnc:pagename-display optname-fullname))
         (show-pie-chart? (get-option gnc:pagename-display optname-show-pie-chart))
         (show-time-chart? (get-option gnc:pagename-display optname-show-time-chart))
         (show-drift-series? (get-option gnc:pagename-display optname-show-drift-series))
         (show-table? (get-option gnc:pagename-display optname-show-table))
         (show-contribution? (get-option gnc:pagename-display optname-show-contribution))
         (show-optimization? (get-option gnc:pagename-display optname-show-optimization))
         (opt-min-w-pct (get-option pagename-optimization optname-opt-min-weight))
         (opt-max-w-pct (get-option pagename-optimization optname-opt-max-weight))
         (opt-fallback-rf-pct (get-option pagename-optimization optname-opt-fallback-rf))
         (opt-cov-estimator (get-option pagename-optimization optname-opt-cov-estimator))
         (opt-bl-view-pct (get-option pagename-optimization optname-opt-bl-view-weight))
         (opt-history-lookback (get-option pagename-optimization optname-opt-history-lookback))
         (opt-proxy-brl-cdi? (get-option pagename-optimization optname-opt-proxy-brl-cdi))
         (opt-hidden-chart-macros (get-option pagename-optimization optname-opt-hidden-chart-macros))
         (opt-selected-frontier (get-option pagename-optimization optname-opt-selected-frontier))
         (chart-filter-mode (get-option gnc:pagename-display optname-chart-filter-mode))
         (chart-top-n (get-option gnc:pagename-display optname-chart-top-n))
         (chart-min-pct (get-option gnc:pagename-display optname-chart-min-pct))
         (height (get-option gnc:pagename-display optname-plot-height))
         (width (get-option gnc:pagename-display optname-plot-width))
         (line-width (get-option gnc:pagename-display optname-line-width))
         (y-grid (get-option gnc:pagename-display optname-y-grid))

         (root (gnc-get-current-root-account))
         (guid->acct (build-guid-account-table root))
         (document (gnc:make-html-document)))

    (define tree-depth
      (if (eq? account-levels 'all)
          (max 1 (gnc:get-current-account-tree-depth))
          account-levels))

    (define acct->name
      (if show-fullname? gnc-account-get-full-name xaccAccountGetName))

    (call-with-values
        (lambda () (parse-allocations-string alloc-str guid->acct))
      (lambda (acct->direct acct->macro total-direct missing-count)
        (let ((all-nodes (build-allocation-tree root acct->direct))
              (macro-specs (parse-macro-classes-string macro-classes-str)))
          (call-with-values
              (lambda () (build-macro-nodes root macro-specs acct->direct acct->macro))
            (lambda (all-macro-nodes outside-macros-direct outside-macros-has-target? acct->eff-macro)
              (let* ((total-allocation
                      (+ outside-macros-direct
                         (fold + 0.0 (map macro-effective all-macro-nodes))))
                     (exceeded-macros
                      (filter (lambda (m)
                                (let ((exp (macro-explicit-target m)))
                                  (and (number? exp)
                                       (> (macro-accounts-sum m)
                                          (+ exp 0.01)))))
                              all-macro-nodes)))
                (cond
                 ((> missing-count 0)
                  (gnc:html-document-add-object!
                   document
                   (gnc:html-make-generic-warning
                    report-title (gnc:report-id report-obj)
                    (G_ "Missing target accounts")
                    (G_ "One or more configured target accounts no longer exist in this book. Please update Report Options."))))

                 ((or (> outside-macros-direct 1e-6) outside-macros-has-target?)
                  (let* ((outside-nodes
                          (filter (lambda (n)
                                    (and (node-has-direct? n)
                                         (not (hash-ref acct->eff-macro
                                                        (gncAccountGetGUID (node-acct n))))))
                                  all-nodes))
                         (details
                          (if (null? outside-nodes)
                              (format #f "~,2f%" outside-macros-direct)
                              (string-join
                               (map (lambda (n)
                                      (format #f "~a (~,2f%)"
                                              (acct->name (node-acct n))
                                              (node-direct n)))
                                    outside-nodes)
                               ", "))))
                    (gnc:html-document-add-object!
                     document
                     (gnc:html-make-generic-warning
                      report-title (gnc:report-id report-obj)
                      (G_ "Target accounts must belong to a Macro Class")
                      (format #f
                              (G_ "Standalone account target allocations outside Macro Classes are not allowed (~a). Please assign every targeted account to a Macro Class in Report Options.")
                              details)))))

                 ((<= total-allocation 1e-6)
                  (gnc:html-document-add-object!
                   document
                   (gnc:html-make-generic-warning
                    report-title (gnc:report-id report-obj)
                    (G_ "No target allocations configured")
                    (G_ "Open Report Options (Macro Classes and Allocation tabs) to define Macro Classes so their target percentages sum to 100%."))))

                 ((pair? exceeded-macros)
                  (let ((details
                         (string-join
                          (map (lambda (m)
                                 (format #f (G_ "~a: accounts sum ~,2f% exceeds target ~,2f%")
                                         (macro-name m)
                                         (macro-accounts-sum m)
                                         (macro-explicit-target m)))
                               exceeded-macros)
                          "; ")))
                    (gnc:html-document-add-object!
                     document
                     (gnc:html-make-generic-warning
                      report-title (gnc:report-id report-obj)
                      (G_ "Macro class target exceeded")
                      (format #f
                              (G_ "The sum of direct account targets inside a macro class must not exceed the macro class target (~a). Please adjust the percentages in Report Options.")
                              details)))))

                 ((> (abs (- total-allocation 100.0)) 0.01)
                  (let ((diff (- total-allocation 100.0)))
                    (gnc:html-document-add-object!
                     document
                     (gnc:html-make-generic-warning
                      report-title (gnc:report-id report-obj)
                      (G_ "Target allocations must sum to 100%")
                      (format #f
                              (G_ "The total target allocation across Macro Classes is ~,2f% (difference: ~a). Please adjust the percentages in Report Options so they equal 100.00%.")
                              total-allocation
                              (format-signed-pct diff 2))))))

                 ((<= to-date-t64 from-date-t64)
                  (gnc:html-document-add-object!
                   document
                   (gnc:html-make-generic-warning
                    report-title (gnc:report-id report-obj)
                    (G_ "Invalid dates")
                    (G_ "Start date must be earlier than End date."))))

                 (else
                  (let* ((table-nodes all-nodes)
                         (active-macro-nodes
                          (filter (lambda (m)
                                    (or (macro-has-target? m)
                                        (pair? (macro-assigned-accts m))))
                                  all-macro-nodes))
                         (any-macro-assigned?
                          (any (lambda (n) (hash-ref acct->macro (node-acct n)))
                               table-nodes))
                         (all-universe-accts
                          (delete-duplicates
                           (append
                            (append-map node-universe-accts all-nodes)
                            (append-map macro-universe-accts
                                        (filter macro-has-target?
                                                active-macro-nodes)))
                           (lambda (a b)
                             (string=? (gncAccountGetGUID a) (gncAccountGetGUID b)))))
                         (all-valuation-accts
                          (delete-duplicates
                           (append all-universe-accts
                                   (append-map macro-universe-accts active-macro-nodes))
                           (lambda (a b)
                             (string=? (gncAccountGetGUID a) (gncAccountGetGUID b)))))
                 (raw-dates (dedupe-sorted-numbers
                             (map gnc:time64-end-day-time
                                  (gnc:make-date-list
                                   (time64-midday from-date-t64)
                                   (time64-midday to-date-t64)
                                   (gnc:deltasym-to-delta interval)))))
                 (dates-list
                  (cond
                   ((null? raw-dates) (list from-date-t64 to-date-t64))
                   ((< (last raw-dates) to-date-t64) (append raw-dates (list to-date-t64)))
                   (else raw-dates)))
                 (date-string-list (map qof-print-date dates-list))
                 (commodity-list (gnc:accounts-get-commodities
                                  all-valuation-accts report-currency))
                 (exchange-fn (gnc:case-exchange-time-fn
                               price-source report-currency
                               commodity-list to-date-t64
                               5 15))
                 (acct->val-series (make-hash-table))
                 (num-dates (length dates-list)))

            (gnc:report-percent-done 20)
            (for-each
             (lambda (acct)
               (let* ((bals (gnc:account-get-balances-at-dates acct dates-list))
                      (vals (map (lambda (bal d)
                                   (exact->inexact
                                    (gnc:gnc-monetary-amount
                                     (exchange-fn bal report-currency d))))
                                 bals dates-list)))
                 (hash-set! acct->val-series acct vals)))
             all-valuation-accts)

            (gnc:report-percent-done 60)
            (let* ((total-val-series
                    (sum-number-lists
                     (map (cut hash-ref acct->val-series <>) all-universe-accts)
                     num-dates))
                   (total-end-val (last total-val-series)))

              (for-each
               (lambda (node)
                 (let* ((vals (sum-number-lists
                               (map (cut hash-ref acct->val-series <>)
                                    (node-universe-accts node))
                               num-dates))
                        (pcts (map (lambda (v tot)
                                     (if (> (abs tot) 1e-9) (/ v tot) 0.0))
                                   vals total-val-series))
                        (actual-val (last vals))
                        (effective (node-effective node))
                        (target-val (* total-end-val (/ effective 100.0)))
                        (diff-val (- actual-val target-val))
                        (actual-pct (* 100.0 (last pcts)))
                        (diff-pct-pts (- actual-pct effective))
                        (rel-diff-pct (if (> (abs target-val) 1e-9)
                                          (* 100.0 (/ diff-val target-val))
                                          0.0)))
                   (set-node-val-series! node vals)
                   (set-node-actual-pct-series! node pcts)
                   (set-node-target-val! node target-val)
                   (set-node-actual-val! node actual-val)
                   (set-node-diff-val! node diff-val)
                   (set-node-actual-pct! node actual-pct)
                   (set-node-diff-pct-pts! node diff-pct-pts)
                   (set-node-rel-diff-pct! node rel-diff-pct)))
               table-nodes)

              (for-each
               (lambda (m)
                 (let* ((vals (sum-number-lists
                               (map (cut hash-ref acct->val-series <>)
                                    (macro-universe-accts m))
                               num-dates))
                        (pcts (map (lambda (v tot)
                                     (if (> (abs tot) 1e-9) (/ v tot) 0.0))
                                   vals total-val-series))
                        (actual-val (last vals))
                        (effective (macro-effective m))
                        (target-val (* total-end-val (/ effective 100.0)))
                        (diff-val (- actual-val target-val))
                        (actual-pct (* 100.0 (last pcts)))
                        (diff-pct-pts (- actual-pct effective))
                        (rel-diff-pct (if (> (abs target-val) 1e-9)
                                          (* 100.0 (/ diff-val target-val))
                                          0.0)))
                   (set-macro-val-series! m vals)
                   (set-macro-actual-pct-series! m pcts)
                   (set-macro-target-val! m target-val)
                   (set-macro-actual-val! m actual-val)
                   (set-macro-diff-val! m diff-val)
                   (set-macro-actual-pct! m actual-pct)
                   (set-macro-diff-pct-pts! m diff-pct-pts)
                   (set-macro-rel-diff-pct! m rel-diff-pct)))
               active-macro-nodes)

              (gnc:report-percent-done 80)

              (cond
               ((every (lambda (v) (< (abs v) 1e-6)) total-val-series)
                (gnc:html-document-add-object!
                 document
                 (gnc:html-make-empty-data-warning
                  report-title (gnc:report-id report-obj))))

               (else
                (let* ((depth-nodes
                        (filter (lambda (n) (<= (node-depth n) tree-depth))
                                all-nodes))
                       (chart-candidates-raw
                        (filter (lambda (n)
                                  (not (and (not (node-has-direct? n))
                                            (>= (node-effective n) 99.99))))
                                depth-nodes))
                       (chart-candidates
                        (if (null? chart-candidates-raw)
                            depth-nodes
                            chart-candidates-raw))
                       (node-chart-score
                        (lambda (n)
                          (max (node-effective n) (node-actual-pct n))))
                       (sorted-candidates
                        (stable-sort
                         chart-candidates
                         (lambda (a b)
                           (let ((sa (node-chart-score a))
                                 (sb (node-chart-score b)))
                             (if (> (abs (- sa sb)) 1e-6)
                                 (> sa sb)
                                 (> (node-effective a) (node-effective b)))))))
                       (chart-nodes
                        (case chart-filter-mode
                          ((top-n)
                           (let ((n-lim (max 1 (inexact->exact (round chart-top-n)))))
                             (take sorted-candidates
                                   (min n-lim (length sorted-candidates)))))
                          ((min-pct)
                           (filter (lambda (n)
                                     (>= (node-chart-score n)
                                         (- chart-min-pct 1e-6)))
                                   sorted-candidates))
                          (else sorted-candidates)))
                       (macro-chart-score
                        (lambda (m)
                          (max (macro-effective m) (macro-actual-pct m))))
                       (chart-macro-candidates
                        (filter (lambda (m) (< (macro-effective m) 99.99))
                                active-macro-nodes))
                       (chart-macro-nodes
                        (stable-sort
                         (if (null? chart-nodes)
                             chart-macro-candidates
                             (filter (lambda (m) (> (macro-chart-score m) 10.0))
                                     chart-macro-candidates))
                         (lambda (a b)
                           (> (macro-chart-score a) (macro-chart-score b)))))
                       ;; Unified chart plot entries: (label target-val actual-val diff-val
                       ;;                              effective actual-pct diff-pct-pts pct-series)
                       (chart-plot-entries
                        (append
                         (map (lambda (n)
                                (list (acct->name (node-acct n))
                                      (node-target-val n)
                                      (node-actual-val n)
                                      (node-diff-val n)
                                      (node-effective n)
                                      (node-actual-pct n)
                                      (node-diff-pct-pts n)
                                      (node-actual-pct-series n)))
                              chart-nodes)
                         (map (lambda (m)
                                (list (string-append (G_ "[Macro] ") (macro-name m))
                                      (macro-target-val m)
                                      (macro-actual-val m)
                                      (macro-diff-val m)
                                      (macro-effective m)
                                      (macro-actual-pct m)
                                      (macro-diff-pct-pts m)
                                      (macro-actual-pct-series m)))
                              chart-macro-nodes)))
                       (filter-subtitle
                        (and (< (length chart-nodes) (length chart-candidates))
                             (case chart-filter-mode
                               ((top-n)
                                (format #f
                                        (G_ "Showing top ~a of ~a allocations")
                                        (length chart-nodes)
                                        (length chart-candidates)))
                               ((min-pct)
                                (format #f
                                        (G_ "Showing ~a of ~a allocations (>= ~,1f%)")
                                        (length chart-nodes)
                                        (length chart-candidates)
                                        chart-min-pct))
                               (else #f))))
                       (acct-end-val
                        (lambda (acct)
                          (let ((series (hash-ref acct->val-series acct)))
                            (if series (last series) 0.0))))
                       (opt-ctx
                        (and (or show-optimization? show-contribution? show-drift-series?
                                 (and show-table? (not (eq? alloc-target-source 'configured))))
                             (pair? active-macro-nodes)
                             (compute-macro-optimization-context
                              root active-macro-nodes dates-list
                              report-currency exchange-fn
                              opt-min-w-pct opt-max-w-pct opt-fallback-rf-pct
                              opt-cov-estimator opt-bl-view-pct
                              opt-history-lookback opt-proxy-brl-cdi?
                              interval acct-end-val acct->direct)))
                       (opt-res (and opt-ctx
                                     (augment-opt-result-with-selected-frontier
                                      (assoc-ref opt-ctx 'result)
                                      opt-selected-frontier)))
                       (macro-tree-data
                        (build-macro-alloc-tree-data
                         active-macro-nodes acct->direct acct->eff-macro
                         acct-end-val total-end-val acct->name))
                       (contrib-ctx
                        (and show-contribution?
                             (pair? active-macro-nodes)
                             (build-contribution-context
                              active-macro-nodes outside-macros-direct
                              total-end-val contrib-cash contrib-min-order
                              contrib-strategy contrib-target-source opt-res macro-tree-data))))

                  (when (and (not (eq? export-type 'csv))
                             (pair? active-macro-nodes)
                             (not (string-null? (string-trim-both (or macro-classes-str "")))))
                    (gnc:save-book-macro-classes! root macro-classes-str alloc-str))

                  ;; 1. Interactive recursive drill-down Pie Chart (Actual + Target dual rings, Account Tree + Macro Classes)
                  (when show-pie-chart?
                    (let* ((account-pie-tree
                            (build-account-pie-tree root acct->direct acct->eff-macro
                                                    acct-end-val total-end-val
                                                    total-allocation acct->name))
                           (has-macros? (pair? active-macro-nodes))
                           (macro-pie-tree
                            (if has-macros?
                                (build-macro-pie-tree root guid->acct active-macro-nodes
                                                      acct->direct acct->eff-macro
                                                      acct-end-val total-end-val
                                                      total-allocation acct->name)
                                account-pie-tree)))
                      (gnc:html-document-add-object!
                       document
                       (make-interactive-pie-widget
                        report-title (last dates-list) report-currency
                        width height total-end-val
                        has-macros? macro-pie-tree account-pie-tree))))

                  ;; Empty over-time chart selection notice when min-% threshold excludes all accounts and no macro > 10%
                  (when (and (null? chart-plot-entries)
                             show-time-chart?)
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup/attr
                       "p"
                       "style='margin:8px 0;padding:8px 12px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;'"
                       (format #f
                               (G_ "No accounts meet the chart filter threshold (>= ~,1f%). All target accounts are listed in the table below.")
                               chart-min-pct)))))

                  ;; 2. Hierarchical Macro Class -> Component Account Allocations tree-table
                  (when (and show-table? (pair? macro-tree-data))
                    (gnc:html-document-add-object!
                     document
                     (make-macro-allocation-tree-table-widget
                      (symbol->string (gensym "alloctbl"))
                      report-title (last dates-list) report-currency
                      width total-end-val total-allocation
                      macro-tree-data band-abs-pp band-rel-pct
                      report-id opt-res alloc-target-source)))

                  ;; 2c. Macro Class Contribution Planner
                  (when contrib-ctx
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup "h3" (G_ "Macro Class Contribution Planner"))))
                    (gnc:html-document-add-object!
                     document
                     (make-contribution-allocator-widget
                      (symbol->string (gensym "alloccontrib"))
                      report-currency width contrib-ctx report-id)))

                  ;; 2d. Macro Class Portfolio Optimization
                  (when (and show-optimization? opt-ctx)
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup "h3" (G_ "Macro Class Portfolio Optimization"))))
                    (let* ((excluded-macros (assoc-ref opt-ctx 'excludedMacros))
                           (cdi-needs-fetch? (assoc-ref opt-ctx 'cdiNeedsFetch))
                           (history-needs-fetch? (assoc-ref opt-ctx 'historyNeedsFetch))
                           (cache-dir (assoc-ref opt-ctx 'cacheDir))
                           (from-iso (assoc-ref opt-ctx 'fromIso))
                           (to-iso (assoc-ref opt-ctx 'toIso))
                           (fetch-start-iso (or (assoc-ref opt-ctx 'fetchStartIso) from-iso))
                           (opt-from-iso (or (assoc-ref opt-ctx 'optFromIso) from-iso))
                           (opt-to-iso (or (assoc-ref opt-ctx 'optToIso) to-iso))
                           (target-curr (or (assoc-ref opt-ctx 'targetCurrency) "BRL"))
                           (fetch-specs (or (assoc-ref opt-ctx 'fetchSpecs) '("CDI")))
                           (macro-prov (or (assoc-ref opt-ctx 'macroProvenance) '()))
                           (total-bf-periods
                            (fold (lambda (p acc)
                                    (+ acc (or (assoc-ref (cdr p) 'backfillPeriods) 0)))
                                  0 macro-prov))
                           (macros-tgt-sum (assoc-ref opt-ctx 'macrosTargetSum))
                           (macros-act-sum (assoc-ref opt-ctx 'macrosActualSum)))
                      (when (and (not (eq? export-type 'csv))
                                 (>= (length active-macro-nodes) 2))
                        (let* ((fetch-url
                                (gnc:make-report-action-anchor
                                 report-obj
                                 (lambda ()
                                   (let ((msg (gnc:run-benchmark-fetch
                                               cache-dir fetch-start-iso to-iso fetch-specs
                                               #:target-currency target-curr)))
                                     (hashv-set! *cdi-fetch-status*
                                                 (gnc:report-id report-obj)
                                                 msg)))))
                               (last-status (hashv-ref *cdi-fetch-status*
                                                       (gnc:report-id report-obj)))
                               (rf-msg
                                (if (and opt-res (assoc-ref opt-res 'ok))
                                    (let ((rf-pct (* 100.0 (assoc-ref opt-res 'rfAnnual)))
                                          (nper (assoc-ref opt-res 'numPeriods))
                                          (cov-est (assoc-ref opt-res 'covEstimator))
                                          (sh-lam (or (assoc-ref opt-res 'shrinkageLambda) 0.0))
                                          (bl-vw (or (assoc-ref opt-res 'blViewWeight) 0.35)))
                                      (string-append
                                       (format #f (G_ "Window: ~a..~a (~a, ~a periods)")
                                               opt-from-iso opt-to-iso target-curr nper)
                                       (if (> total-bf-periods 0)
                                           (G_ " [extended via ticker cache]")
                                           "")
                                       " | "
                                       (if (equal? (assoc-ref opt-res 'rfSource) "cdi")
                                           (if cdi-needs-fetch?
                                               (format #f (G_ "CDI: ~,2f% p.a. (cache partially outdated)")
                                                       rf-pct)
                                               (format #f (G_ "CDI: ~,2f% p.a.")
                                                       rf-pct))
                                           (format #f (G_ "Fallback Rf = ~,2f% p.a. (CDI cache unavailable)")
                                                   rf-pct))
                                       (if (equal? cov-est "ledoit-wolf")
                                           (format #f (G_ " | Cov: Ledoit-Wolf (lambda = ~,2f)") sh-lam)
                                           (G_ " | Cov: Sample"))
                                       (format #f (G_ " | BL Prior: ~,0f% Target / ~,0f% Hist")
                                               (* 100.0 (- 1.0 bl-vw)) (* 100.0 bl-vw))
                                       (if history-needs-fetch?
                                           (format #f (G_ " | Ticker/CDI cache incomplete for ~a..~a")
                                                   fetch-start-iso to-iso)
                                           "")))
                                    (if history-needs-fetch?
                                        (format #f (G_ "Market ticker / CDI cache missing or outdated for ~a..~a.")
                                                fetch-start-iso to-iso)
                                        (G_ "Market ticker / CDI cache up to date for this period."))))
                               (full-msg (if last-status
                                             (string-append last-status " — " rf-msg)
                                             rf-msg)))
                          (gnc:html-document-add-object!
                           document
                           (gnc:make-html-text
                            (gnc:html-markup/attr
                             "div"
                             "style='margin:6px 0 8px 0;padding:6px 10px;background:#f5f5f5;border:1px solid #ddd;border-radius:4px;font-size:0.9em;'"
                             (gnc:html-markup/attr
                              "a"
                              (format #f "href=~s style='display:inline-block;padding:4px 10px;background:#0074D9;color:#ffffff;text-decoration:none;border-radius:3px;font-weight:bold;margin-right:10px;'"
                                      fetch-url)
                              (gnc:html-string-sanitize (G_ "Fetch / Update CDI & Market History")))
                             (gnc:html-markup/attr
                              "span" "style='color:#333333;'"
                              (gnc:html-string-sanitize full-msg)))))))

                      (if (or (not opt-res) (not (assoc-ref opt-res 'ok)))
                          (gnc:html-document-add-object!
                           document
                           (gnc:make-html-text
                            (gnc:html-markup/attr
                             "p"
                             "style='margin:6px 0;padding:8px 12px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;'"
                             (gnc:html-string-sanitize
                              (or (and opt-res (assoc-ref opt-res 'message))
                                  (G_ "Insufficient data for portfolio optimization."))))))
                          (let* ((notes '())
                                 (opt-names (vector->list (assoc-ref opt-res 'names)))
                                 (strategies (vector->list (assoc-ref opt-res 'strategies)))
                                 (cur-target (assoc-ref opt-res 'currentTarget))
                                 (cur-actual (assoc-ref opt-res 'currentActual))
                                 (macro-stats (vector->list (assoc-ref opt-res 'macroStats)))
                                 (corr-mat (vector->list (assoc-ref opt-res 'corrMatrix))))
                            (when (> total-bf-periods 0)
                              (let ((prov-summary
                                     (string-join
                                      (map (lambda (p)
                                             (let* ((mname (car p))
                                                    (info (cdr p))
                                                    (gp (or (assoc-ref info 'gncPeriods) 0))
                                                    (bp (or (assoc-ref info 'backfillPeriods) 0))
                                                    (cdi? (assoc-ref info 'usedCdiProxy))
                                                    (specs (or (assoc-ref info 'specsUsed) '()))
                                                    (src-parts
                                                     (append
                                                      (if (> gp 0) (list (format #f "~ap GnuCash" gp)) '())
                                                      (if (> bp 0) (list (format #f "~ap ticker~a" bp
                                                                                 (cond ((and (pair? specs) cdi?)
                                                                                        (format #f " (~a+CDI)" (string-join specs "/")))
                                                                                       ((pair? specs)
                                                                                        (format #f " (~a)" (string-join specs "/")))
                                                                                       (cdi? " (CDI)" )
                                                                                       (else ""))))
                                                          '()))))
                                               (format #f "~a: ~a" mname
                                                       (if (pair? src-parts) (string-join src-parts " + ") "—"))))
                                           macro-prov)
                                      "; ")))
                                (set! notes
                                  (cons (format #f (G_ "History backfill (~a): ~a.")
                                                target-curr prov-summary)
                                        notes))))
                            (when (pair? excluded-macros)
                              (set! notes
                                (cons (format #f (G_ "Excluded macro classes without historical returns: ~a.")
                                              (string-join excluded-macros ", "))
                                      notes)))
                            (when (< macros-tgt-sum 99.9)
                              (set! notes
                                (cons (format #f (G_ "Note: included macro classes cover ~,1f% of target portfolio (~,1f% actual); weights shown are normalized to 100% of those macro classes.")
                                              macros-tgt-sum macros-act-sum)
                                      notes)))
                            (when (assoc-ref opt-res 'negativeExcess)
                              (set! notes
                                (cons (G_ "Note: all macro classes underperformed the risk-free rate in this period; Max Sharpe reflects minimum negative excess return per unit risk.")
                                      notes)))
                            (when (assoc-ref opt-res 'boundsAdjusted)
                              (set! notes
                                (cons (G_ "Note: configured Min/Max weight bounds were infeasible for this number of macro classes and were reset to 0%–100%.")
                                      notes)))
                            (when (assoc-ref opt-res 'usedFullPeriodFallback)
                              (set! notes
                                (cons (G_ "Note: fewer than 3 overlapping active periods existed across all macro classes; full selected interval was used.")
                                      notes)))
                            (when (pair? notes)
                              (gnc:html-document-add-object!
                               document
                               (gnc:make-html-text
                                (gnc:html-markup/attr
                                 "p"
                                 "style='margin:4px 0 8px 0;padding:6px 10px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;font-size:0.88em;'"
                                 (gnc:html-string-sanitize (string-join (reverse notes) " "))))))

                            (let ((opt-wid (symbol->string (gensym "allocopt"))))
                              (gnc:html-document-add-object!
                               document
                               (make-optimization-frontier-widget
                                opt-wid report-title width height opt-res
                                report-id macro-specs opt-hidden-chart-macros))

                              (let ((otable (gnc:make-html-table))
                                    (all-cols (append (list cur-target cur-actual) strategies)))
                                (gnc:html-table-set-style!
                                 otable "table"
                                 'attribute (list "id" (string-append opt-wid "-strat-tbl"))
                                 'attribute (list "border" 0)
                                 'attribute (list "cellspacing" 0)
                                 'attribute (list "cellpadding" 4))
                              (gnc:html-table-set-col-headers!
                               otable
                               (append
                                (list (G_ "Macro Class")
                                      (G_ "Current Target")
                                      (G_ "Current Actual"))
                                (map (cut assoc-ref <> 'label) strategies)))
                              (for-each
                               (lambda (idx mname)
                                 (gnc:html-table-append-row!
                                  otable
                                  (cons mname
                                        (map (lambda (col)
                                               (let ((wvec (assoc-ref col 'weights)))
                                                 (gnc:make-html-table-cell/markup
                                                  "number-cell"
                                                  (format #f "~,2f%" (* 100.0 (vector-ref wvec idx))))))
                                             all-cols))))
                               (iota (length opt-names))
                               opt-names)
                              (gnc:html-table-append-row/markup!
                               otable "grand-total"
                               (cons (gnc:make-html-table-cell/markup "total-label-cell" (G_ "Total"))
                                     (map (lambda (_)
                                            (gnc:make-html-table-cell/markup "total-number-cell" "100.00%"))
                                          all-cols)))
                              (for-each
                               (lambda (row-spec)
                                 (let ((row-lbl (car row-spec))
                                       (field (cadr row-spec))
                                       (fmt-fn (caddr row-spec)))
                                   (gnc:html-table-append-row!
                                    otable
                                    (cons (gnc:make-html-table-cell/markup "total-label-cell" row-lbl)
                                          (map (lambda (col)
                                                 (gnc:make-html-table-cell/markup
                                                  "number-cell"
                                                  (fmt-fn (assoc-ref col field))))
                                               all-cols)))))
                               (list
                                (list (G_ "Expected Return (% p.a.)") 'annReturn
                                      (lambda (v) (format #f "~,2f%" (* 100.0 v))))
                                (list (G_ "Volatility (% p.a.)") 'annVol
                                      (lambda (v) (format #f "~,2f%" (* 100.0 v))))
                                (list (G_ "Sharpe Ratio (vs CDI)") 'sharpe
                                      (lambda (v) (format #f "~,2f" v)))
                                (list (G_ "Diversification Ratio") 'divRatio
                                      (lambda (v) (format #f "~,2f" v)))))
                              (gnc:html-document-add-object! document otable)

                              (gnc:html-document-add-object!
                               document
                               (gnc:make-html-text
                                (gnc:html-markup "h4" (G_ "Risk Contribution (% of Portfolio Variance)"))))
                              (let ((rtable (gnc:make-html-table)))
                                (gnc:html-table-set-style!
                                 rtable "table"
                                 'attribute (list "id" (string-append opt-wid "-risk-tbl"))
                                 'attribute (list "border" 0)
                                 'attribute (list "cellspacing" 0)
                                 'attribute (list "cellpadding" 4))
                                (gnc:html-table-set-col-headers!
                                 rtable
                                 (append
                                  (list (G_ "Macro Class")
                                        (G_ "Current Target")
                                        (G_ "Current Actual"))
                                  (map (cut assoc-ref <> 'label) strategies)))
                                (for-each
                                 (lambda (idx mname)
                                   (gnc:html-table-append-row!
                                    rtable
                                    (cons mname
                                          (map (lambda (col)
                                                 (let ((rcvec (assoc-ref col 'riskContrib)))
                                                   (gnc:make-html-table-cell/markup
                                                    "number-cell"
                                                    (format #f "~,2f%" (* 100.0 (vector-ref rcvec idx))))))
                                               all-cols))))
                                 (iota (length opt-names))
                                 opt-names)
                                (gnc:html-table-append-row/markup!
                                 rtable "grand-total"
                                 (cons (gnc:make-html-table-cell/markup "total-label-cell" (G_ "Total"))
                                       (map (lambda (_)
                                              (gnc:make-html-table-cell/markup "total-number-cell" "100.00%"))
                                            all-cols)))
                                (gnc:html-document-add-object! document rtable))))

                            (gnc:html-document-add-object!
                             document
                             (gnc:make-html-text
                              (gnc:html-markup "h4" (G_ "Macro Class Historical Performance &amp; Correlations"))))
                            (let ((ctable (gnc:make-html-table)))
                              (gnc:html-table-set-style!
                               ctable "table"
                               'attribute (list "border" 0)
                               'attribute (list "cellspacing" 0)
                               'attribute (list "cellpadding" 4))
                              (gnc:html-table-set-col-headers!
                               ctable
                               (append
                                (list (G_ "Macro Class")
                                      (G_ "Return (% p.a.)")
                                      (G_ "Volatility (% p.a.)")
                                      (G_ "Sharpe (vs CDI)"))
                                (map (lambda (n) (format #f (G_ "Corr: ~a") n)) opt-names)))
                              (for-each
                               (lambda (ms crow)
                                 (gnc:html-table-append-row!
                                  ctable
                                  (append
                                   (list
                                    (assoc-ref ms 'name)
                                    (gnc:make-html-table-cell/markup
                                     "number-cell"
                                     (format #f "~,2f%" (* 100.0 (assoc-ref ms 'annReturn))))
                                    (gnc:make-html-table-cell/markup
                                     "number-cell"
                                     (format #f "~,2f%" (* 100.0 (assoc-ref ms 'annVol))))
                                    (gnc:make-html-table-cell/markup
                                     "number-cell"
                                     (format #f "~,2f" (assoc-ref ms 'sharpe))))
                                   (map (lambda (cval)
                                          (gnc:make-html-table-cell/markup
                                           "number-cell"
                                           (format #f "~,2f" cval)))
                                        (vector->list crow)))))
                               macro-stats
                               corr-mat)
                              (gnc:html-document-add-object! document ctable))))))

                  ;; 3. Over-time line chart: solid Actual % vs dashed Target % with matching color
                  (when (and show-time-chart?
                             (or (pair? chart-plot-entries)
                                 (and show-drift-series? (pair? active-macro-nodes))))
                    (let ((line-chart (gnc:make-html-chart))
                          (colors (gnc:assign-colors (max 1 (length chart-plot-entries)))))
                      (gnc:html-chart-set-type! line-chart 'line)
                      (gnc:html-chart-set-title!
                       line-chart
                       (cons (format #f (G_ "~a — Allocation Over Time") report-title)
                             (cons (gnc-date-interval-format from-date-t64 to-date-t64)
                                   (if filter-subtitle
                                       (list filter-subtitle)
                                       '()))))
                      (gnc:html-chart-set-width! line-chart width)
                      (gnc:html-chart-set-height! line-chart height)
                      (gnc:html-chart-set-format-style! line-chart "percent")
                      (gnc:html-chart-set-currency-iso!
                       line-chart (gnc-commodity-get-mnemonic report-currency))
                      (gnc:html-chart-set-currency-symbol!
                       line-chart (gnc-commodity-get-nice-symbol report-currency))
                      (gnc:html-chart-set-y-axis-label! line-chart (G_ "Allocation (%)"))
                      (gnc:html-chart-set!
                       line-chart '(options scales yAxes (0) ticks beginAtZero) #t)
                      (gnc:html-chart-set-data-labels! line-chart date-string-list)
                      (gnc:html-chart-set-grid?! line-chart y-grid)
                      (gnc:html-chart-set-tooltip-mode! line-chart 'index)
                      (gnc:html-chart-set-tooltip-non-zero-only! line-chart #f)

                      (for-each
                       (lambda (e color)
                         (let ((label (list-ref e 0))
                               (effective (list-ref e 4))
                               (pct-series (list-ref e 7)))
                           (gnc:html-chart-add-data-series!
                            line-chart
                            label
                            pct-series
                            color
                            'fill #f
                            'borderWidth line-width)
                           (gnc:html-chart-add-data-series!
                            line-chart
                            (format #f (G_ "~a (Target)") label)
                            (make-list num-dates (/ effective 100.0))
                            color
                            'fill #f
                            'borderWidth line-width
                            'borderDash '(6 4)
                            'pointRadius 0)))
                       chart-plot-entries
                       colors)

                      (when (and show-drift-series? (pair? active-macro-nodes))
                        (let* ((macro-pcts (map macro-actual-pct-series active-macro-nodes))
                               (macro-tgts (map (lambda (m) (/ (macro-effective m) 100.0))
                                                active-macro-nodes))
                               (cov-ok? (and opt-res
                                             (assoc-ref opt-res 'ok)
                                             (equal? (vector->list (assoc-ref opt-res 'names))
                                                     (map macro-name active-macro-nodes))))
                               (cov-for-te (and cov-ok? (assoc-ref opt-res 'covMatrix)))
                               (ppy-for-te (if cov-ok?
                                               (assoc-ref opt-res 'periodsPerYear)
                                               12.0))
                               (drift-res (gnc:compute-historical-drift-series
                                           macro-pcts macro-tgts cov-for-te ppy-for-te))
                               (turnover-series (assoc-ref drift-res 'turnoverDrift))
                               (te-series (assoc-ref drift-res 'trackingError)))
                          (when (pair? turnover-series)
                            (gnc:html-chart-add-data-series!
                             line-chart
                             (G_ "Portfolio Drift (Turnover %)")
                             turnover-series
                             "#1e293b"
                             'fill #f
                             'borderWidth (+ line-width 0.5)
                             'borderDash '(2 2)))
                          (when (pair? te-series)
                            (gnc:html-chart-add-data-series!
                             line-chart
                             (G_ "Tracking Error (% p.a.)")
                             te-series
                             "#b91c1c"
                             'fill #f
                             'borderWidth line-width
                             'borderDash '(4 3)))))

                      (gnc:html-document-add-object! document line-chart)))

                  ;; 4. CSV export
                  (when (eq? export-type 'csv)
                    (let* ((flat-alloc-rows (flatten-alloc-tree-rows macro-tree-data))
                           (alloc-csv-rows
                            (if (null? flat-alloc-rows)
                                '()
                                (cons
                                 (list (G_ "Level")
                                       (G_ "Macro Class")
                                       (G_ "Account")
                                       (G_ "Target (% Portfolio)")
                                       (G_ "Target (% of Macro)")
                                       (G_ "Target Value")
                                       (G_ "Actual Value")
                                       (G_ "Actual (% Portfolio)")
                                       (G_ "Actual (% of Macro)")
                                       (G_ "Difference")
                                       (G_ "Diff (% pts)")
                                       (G_ "Diff vs Target (%)"))
                                 (append
                                  (map (lambda (row)
                                         (let* ((rtype (assoc-ref row 'rowType))
                                                (lvl (case rtype
                                                       ((macro) (G_ "Macro"))
                                                       ((flexible) (G_ "Flexible"))
                                                       (else (G_ "Account"))))
                                                (mname (assoc-ref row 'macroName))
                                                (aname (if (eq? rtype 'macro)
                                                           ""
                                                           (assoc-ref row 'fullName)))
                                                (has-tgt? (assoc-ref row 'hasTarget))
                                                (is-flex? (assoc-ref row 'isFlex))
                                                (tgt-val (assoc-ref row 'targetVal)))
                                           (list lvl
                                                 mname
                                                 aname
                                                 (if has-tgt? (assoc-ref row 'targetPct) "")
                                                 (if has-tgt? (assoc-ref row 'targetPctOfMacro) "")
                                                 (if has-tgt? tgt-val "")
                                                 (assoc-ref row 'actualVal)
                                                 (assoc-ref row 'actualPct)
                                                 (assoc-ref row 'actualPctOfMacro)
                                                 (if (and has-tgt? (not is-flex?)) (assoc-ref row 'diffVal) "")
                                                 (if (and has-tgt? (not is-flex?)) (assoc-ref row 'diffPctPts) "")
                                                 (if (and has-tgt? (not is-flex?) (> (abs tgt-val) 1e-9))
                                                     (assoc-ref row 'relDiffPct)
                                                     ""))))
                                       flat-alloc-rows)
                                  (list
                                   (list (G_ "Total")
                                         (G_ "Total Portfolio")
                                         ""
                                         total-allocation
                                         100.0
                                         total-end-val
                                         total-end-val
                                         100.0
                                         100.0
                                         0.0
                                         0.0
                                         0.0))))))
                           (contrib-csv-rows
                            (if (or (not contrib-ctx) (<= contrib-cash 1e-6))
                                '()
                                (let* ((alloc (assoc-ref contrib-ctx 'alloc))
                                       (c-names (vector->list (assoc-ref contrib-ctx 'names)))
                                       (c-actuals (assoc-ref contrib-ctx 'actuals))
                                       (c-subs (assoc-ref contrib-ctx 'subAccounts))
                                       (c-cur-w (assoc-ref alloc 'curWeights))
                                       (c-tgt-w (assoc-ref alloc 'targetWeights))
                                       (c-amts (assoc-ref alloc 'amounts))
                                       (c-pct-c (assoc-ref alloc 'pctOfCash))
                                       (c-new-v (assoc-ref alloc 'newValues))
                                       (c-new-w (assoc-ref alloc 'newWeights))
                                       (c-tot-b (assoc-ref alloc 'totalBefore))
                                       (c-tot-a (assoc-ref alloc 'totalAfter))
                                       (c-cash (assoc-ref alloc 'cash))
                                       (c-strat (assoc-ref alloc 'strategy)))
                                  (append
                                   (if (null? alloc-csv-rows) '() (list '()))
                                   (list
                                    (list (format #f (G_ "Macro Class Contribution Plan (~a)") c-strat)
                                          (G_ "Current Value")
                                          (G_ "Current (%)")
                                          (G_ "Target (%)")
                                          (G_ "Contribution")
                                          (G_ "% of Cash")
                                          (G_ "New Value")
                                          (G_ "New (%)")
                                          (G_ "Remaining Diff (% pts)")
                                          (G_ "Remaining Diff vs Target (%)")))
                                   (append-map
                                    (lambda (idx cname)
                                      (let* ((tw (* 100.0 (vector-ref c-tgt-w idx)))
                                             (nw (* 100.0 (vector-ref c-new-w idx)))
                                             (rem-pp (- nw tw))
                                             (rem-rel (if (> tw 1e-6) (* 100.0 (/ rem-pp tw)) 0.0))
                                             (macro-line
                                              (list cname
                                                    (vector-ref c-actuals idx)
                                                    (* 100.0 (vector-ref c-cur-w idx))
                                                    tw
                                                    (vector-ref c-amts idx)
                                                    (* 100.0 (vector-ref c-pct-c idx))
                                                    (vector-ref c-new-v idx)
                                                    nw
                                                    rem-pp
                                                    rem-rel))
                                             (sub-lines
                                              (map
                                               (lambda (sub)
                                                 (let ((samt (assoc-ref sub 'amount)))
                                                   (list (string-append "  -> " (assoc-ref sub 'fullName))
                                                         (assoc-ref sub 'actualVal)
                                                         ""
                                                         (* 100.0 (assoc-ref sub 'normWeight))
                                                         samt
                                                         (if (> c-cash 1e-9) (* 100.0 (/ samt c-cash)) 0.0)
                                                         (assoc-ref sub 'newVal)
                                                         "" "" "")))
                                               (vector->list (vector-ref c-subs idx)))))
                                        (cons macro-line sub-lines)))
                                    (iota (length c-names))
                                    c-names)
                                   (list
                                    (list (G_ "Total")
                                          c-tot-b
                                          100.0
                                          100.0
                                          c-cash
                                          100.0
                                          c-tot-a
                                          100.0
                                          0.0
                                          0.0))))))
                           (opt-csv-rows
                            (if (or (not opt-res) (not (assoc-ref opt-res 'ok)))
                                '()
                                (let* ((opt-names (vector->list (assoc-ref opt-res 'names)))
                                       (strategies (vector->list (assoc-ref opt-res 'strategies)))
                                       (cur-target (assoc-ref opt-res 'currentTarget))
                                       (cur-actual (assoc-ref opt-res 'currentActual))
                                       (all-cols (append (list cur-target cur-actual) strategies)))
                                  (append
                                   (if (null? alloc-csv-rows) '() (list '()))
                                   (list
                                    (append
                                     (list (G_ "Macro Class Optimization")
                                           (G_ "Current Target (%)")
                                           (G_ "Current Actual (%)"))
                                     (map (lambda (s)
                                            (string-append (assoc-ref s 'label) " (%)"))
                                          strategies)))
                                   (map (lambda (idx mname)
                                          (cons mname
                                                (map (lambda (col)
                                                       (* 100.0 (vector-ref (assoc-ref col 'weights) idx)))
                                                     all-cols)))
                                        (iota (length opt-names))
                                        opt-names)
                                   (list
                                    (cons (G_ "Expected Return (% p.a.)")
                                          (map (lambda (col) (* 100.0 (assoc-ref col 'annReturn))) all-cols))
                                    (cons (G_ "Volatility (% p.a.)")
                                          (map (lambda (col) (* 100.0 (assoc-ref col 'annVol))) all-cols))
                                    (cons (G_ "Sharpe Ratio (vs CDI)")
                                          (map (lambda (col) (assoc-ref col 'sharpe)) all-cols))
                                    (cons (G_ "Diversification Ratio")
                                          (map (lambda (col) (assoc-ref col 'divRatio)) all-cols))
                                    '()
                                    (append
                                     (list (G_ "Risk Contribution (% of Variance)")
                                           (G_ "Current Target (%)")
                                           (G_ "Current Actual (%)"))
                                     (map (lambda (s)
                                            (string-append (assoc-ref s 'label) " (%)"))
                                          strategies)))
                                   (map (lambda (idx mname)
                                          (cons mname
                                                (map (lambda (col)
                                                       (* 100.0 (vector-ref (assoc-ref col 'riskContrib) idx)))
                                                     all-cols)))
                                        (iota (length opt-names))
                                        opt-names)
                                   (list
                                    (cons (G_ "Total")
                                          (map (lambda (_) 100.0) all-cols))))))))
                      (gnc:html-document-set-export-string
                       document
                       (gnc:lists->csv (append alloc-csv-rows contrib-csv-rows opt-csv-rows))))))))))))))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid asset-allocation-uuid
 'menu-path (list gnc:menuname-investments)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (asset-allocation-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (asset-allocation-renderer report-obj #f)))
