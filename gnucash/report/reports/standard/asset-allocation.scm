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
  (N_ "Compare target vs actual asset allocation across macro classes and accounts"))

(define pagename-allocation (N_ "Allocation"))
(define optname-target-allocations (N_ "Target Allocations"))
(define optname-contribution-cash (N_ "Contribution Cash Amount"))
(define optname-contribution-strategy (N_ "Contribution Strategy"))
(define optname-contribution-target-source (N_ "Contribution Target Source"))
(define optname-alloc-target-source (N_ "Allocation Table Target Source"))
(define optname-contribution-min-order (N_ "Contribution Minimum Order"))
(define optname-band-abs-pp (N_ "Rebalance Band (% pts)"))
(define optname-band-rel-pct (N_ "Rebalance Band (% of Target)"))
(define optname-sim-contrib-cash (N_ "Next Contribution Cash"))

(define pagename-macro-classes (N_ "Macro Classes"))
(define optname-macro-classes (N_ "Macro Classes"))

(define pagename-correlations (N_ "Correlations"))
(define optname-show-correlations (N_ "Show correlations table"))
(define optname-show-lookthrough (N_ "Show Brazil look-through exposure"))
(define optname-show-risk-contrib (N_ "Show risk contribution (Target vs Actual)"))
(define optname-opt-cov-estimator (N_ "Covariance estimator"))
(define optname-opt-history-lookback (N_ "History Lookback"))
(define optname-opt-proxy-brl-cdi (N_ "Proxy BRL cash/fixed accounts with CDI"))

(define *cdi-fetch-status* (make-hash-table))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-stepsize (N_ "Step Size"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))

(define optname-fullname (N_ "Show long account names"))
(define optname-show-table (N_ "Show table"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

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
  (make-macro-node name parent-name explicit-target opt-min opt-max
                   direct-accounts-sum accounts-sum accounts-has-target?
                   effective has-target?
                   assigned-accts own-covered-accts universe-accts child-nodes
                   val-series actual-pct-series
                   target-val actual-val diff-val
                   actual-pct diff-pct-pts rel-diff-pct)
  macro-node?
  (name macro-name)
  (parent-name macro-parent-name)
  (explicit-target macro-explicit-target)
  (opt-min macro-opt-min)
  (opt-max macro-opt-max)
  (direct-accounts-sum macro-direct-accounts-sum)
  (accounts-sum macro-accounts-sum set-macro-accounts-sum!)
  (accounts-has-target? macro-accounts-has-target? set-macro-accounts-has-target?!)
  (effective macro-effective set-macro-effective!)
  (has-target? macro-has-target? set-macro-has-target?!)
  (assigned-accts macro-assigned-accts)
  (own-covered-accts macro-own-covered-accts)
  (universe-accts macro-universe-accts set-macro-universe-accts!)
  (child-nodes macro-child-nodes set-macro-child-nodes!)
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

    (gnc-register-number-range-option options
      pagename-allocation optname-band-abs-pp
      "e" (N_ "Absolute tolerance band (+/- percentage points from target) before flagging out-of-band drift. Set 0 to disable.")
      5.0 0.0 50.0 0.5)

    (gnc-register-number-range-option options
      pagename-allocation optname-band-rel-pct
      "f" (N_ "Relative tolerance band (+/- % of target weight) before flagging out-of-band drift. Set 0 to disable.")
      25.0 0.0 100.0 1.0)

    (gnc-register-number-range-option options
      pagename-allocation optname-sim-contrib-cash
      "g" (N_ "Optional cash amount to simulate allocating across your custom target without selling.")
      0.0 0.0 1000000000.0 100.0)

    ;; Macro Classes tab
    (gnc-register-macro-classes-option options
      pagename-macro-classes optname-macro-classes
      "a"
      (N_ "Define required top-level macro classes and optional target percentages (leave empty to inherit sum of assigned accounts; enter 0 for an explicit 0% target). Macro classes must sum to 100%.")
      "")

    ;; Correlations tab
    (gnc-register-multichoice-option options
      pagename-correlations optname-opt-cov-estimator
      "a" (N_ "Estimation method used for historical volatility and correlations.")
      "pairwise"
      (list
       (vector 'pairwise (G_ "Pairwise Sample (Exact, Recommended)"))
       (vector 'sample (G_ "Common-Window Sample"))
       (vector 'ledoit-wolf (G_ "Ledoit-Wolf Shrinkage (Common Window)"))))

    (gnc-register-multichoice-option options
      pagename-correlations optname-opt-history-lookback
      "b" (N_ "Historical lookback horizon used for macro class correlations. Extends short GnuCash account histories using cached underlying ticker and Tesouro Direto histories (converted to Report Currency).")
      "auto-10y"
      (list
       (vector 'auto-10y (G_ "Auto (10Y -> 5Y -> 3Y -> 1Y fallback)"))
       (vector '10y (G_ "10 Years"))
       (vector '5y (G_ "5 Years"))
       (vector '3y (G_ "3 Years"))
       (vector '1y (G_ "1 Year"))
       (vector 'report-period (G_ "Report Date Interval Only"))))

    (gnc-register-simple-boolean-option options
      pagename-correlations optname-opt-proxy-brl-cdi
      "c" (N_ "When extending BRL cash/bank accounts without a market ticker beyond their GnuCash history, proxy their historical return using cached CDI.")
      #t)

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
      gnc:pagename-display optname-show-table
      "d" (N_ "Display the macro class & account allocation table?") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-lookthrough
      "d1" (N_ "Display effective Brazil look-through exposure (Currency, Indexer, Jurisdiction) comparing Actual vs. Target.") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-risk-contrib
      "d2" (N_ "Display variance/volatility risk contribution and Diversification Ratio comparing Actual vs. Target (no Sharpe).") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-correlations
      "d3" (N_ "Compute and display historical performance & correlation matrix across macro classes.") #t)

    (gnc:options-add-plot-size!
     options gnc:pagename-display
     optname-plot-width optname-plot-height "e"
     (cons 'percent 100.0) (cons 'pixels 450.0))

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

(define* (augment-opt-result-with-brazil-hedge opt-res root active-macro-nodes acct-end-val report-currency
                                            #:optional (group-bounds '()))
  "Append the Brazil Tail-Risk Hedge strategy (solved over Macro Classes using account
risk/custody classification and saved FX & Risk preferences) to opt-res."
  (if (or (not opt-res) (not (assoc-ref opt-res 'ok)) (null? active-macro-nodes))
      opt-res
      (let* ((opt-names (vector->list (assoc-ref opt-res 'names)))
             (n (length opt-names))
             (rep-iso (string-upcase (or (and report-currency (gnc-commodity-get-mnemonic report-currency)) "BRL")))
             (prefs (and root (not (null? root)) (gnc:load-book-brazil-hedge-prefs root)))
             (ovr-str (or (and prefs (assoc-ref prefs 'factorOverrides)) ""))
             (name->node (map (lambda (m) (cons (macro-name m) m)) active-macro-nodes))
             (sleeve-vecs (make-vector n #f))
             (cur-w (make-vector n 0.0)))
        (do ((j 0 (1+ j))) ((>= j n))
          (let* ((mname (list-ref opt-names j))
                 (mnode (assoc-ref name->node mname))
                 (accts (if mnode (macro-universe-accts mnode) '()))
                 (sv (make-vector 10 0.0))
                 (mval (if mnode (max 0.0 (exact->inexact (macro-actual-val mnode))) 0.0))
                 (tot-ac 0.0))
            (vector-set! cur-w j mval)
            (for-each
             (lambda (a)
               (let ((av (max 0.0 (exact->inexact (acct-end-val a)))))
                 (when (> av 1e-6)
                   (let* ((cls (gnc:classify-account-brazil-risk a report-currency ovr-str))
                          (idx (gnc:brazil-sleeve-index (list-ref cls 0) (list-ref cls 1)
                                                        (list-ref cls 2) (list-ref cls 3) rep-iso)))
                     (set! tot-ac (+ tot-ac av))
                     (vector-set! sv idx (+ (vector-ref sv idx) av))))))
             accts)
            (when (<= tot-ac 1e-6)
              (if (pair? accts)
                  (begin
                    (for-each
                     (lambda (a)
                       (let* ((cls (gnc:classify-account-brazil-risk a report-currency ovr-str))
                              (idx (gnc:brazil-sleeve-index (list-ref cls 0) (list-ref cls 1)
                                                            (list-ref cls 2) (list-ref cls 3) rep-iso)))
                         (set! tot-ac (+ tot-ac 1.0))
                         (vector-set! sv idx (+ (vector-ref sv idx) 1.0))))
                     accts))
                  (begin
                    (vector-set! sv (gnc:classify-macro-name-brazil-sleeve mname) 1.0)
                    (set! tot-ac 1.0))))
            (when (> tot-ac 1e-6)
              (do ((i 0 (1+ i))) ((>= i 10))
                (vector-set! sv i (/ (vector-ref sv i) tot-ac))))
            (vector-set! sleeve-vecs j sv)))
        (let* ((sol (gnc:compute-macro-brazil-hedge-weights
                     sleeve-vecs cur-w
                     (assoc-ref opt-res 'minWeights)
                     (assoc-ref opt-res 'maxWeights)
                     prefs
                     group-bounds))
               (w-vec (assoc-ref sol 'weights))
               (metrics (gnc:portfolio-metrics
                         w-vec
                         (assoc-ref opt-res 'muPeriod)
                         (assoc-ref opt-res 'rfPeriod)
                         (assoc-ref opt-res 'covMatrix)
                         (assoc-ref opt-res 'periodsPerYear)))
               (hedge-strat
                `((key . "brazil-tail-hedge")
                  (label . ,(G_ "Brazil Tail-Risk Hedge"))
                  ,@metrics))
               (orig-strats
                (filter (lambda (st)
                          (not (equal? (assoc-ref st 'key) "brazil-tail-hedge")))
                        (vector->list (assoc-ref opt-res 'strategies))))
               (new-strats (list->vector (append orig-strats (list hedge-strat)))))
          (map (lambda (p)
                 (if (eq? (car p) 'strategies)
                     (cons 'strategies new-strats)
                     p))
               opt-res)))))

(define (parse-allocations-string raw guid->acct)
  (let ((acct->direct (make-hash-table))
        (acct->macro (make-hash-table))
        (total 0.0)
        (missing-count 0)
        (valid-tokens-rev '()))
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
                           (set! valid-tokens-rev (cons trimmed valid-tokens-rev))
                           (when has-val?
                             (set! total (+ total val))
                             (hash-set! acct->direct acct
                                        (+ (or (hash-ref acct->direct acct) 0.0) val)))
                           (unless (string-null? macro-name)
                             (hash-set! acct->macro acct macro-name)))
                         (set! missing-count (+ missing-count 1))))))))))
       (string-split raw #\;)))
    (values acct->direct acct->macro total missing-count
            (string-join (reverse valid-tokens-rev) ";"))))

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
                                  (parse-opt-bound-pct (list-ref parts 2))))
                    (parent-raw (and (>= (length parts) 4)
                                     (string-trim-both
                                      (unescape-alloc-token (list-ref parts 3)))))
                    (parent (and parent-raw (not (string-null? parent-raw)) parent-raw)))
               (unless (or (string-null? name) (hash-ref seen name))
                 (hash-set! seen name #t)
                 (set! entries
                   (cons (list name explicit opt-min opt-max parent)
                         entries)))))))
       (string-split raw #\;)))
    (reverse entries)))

(define (dedupe-accounts accts)
  (delete-duplicates
   accts
   (lambda (a b)
     (string=? (gncAccountGetGUID a) (gncAccountGetGUID b)))))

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
             (opt-max (list-ref spec 3))
             (parent (list-ref spec 4)))
         (unless (hash-ref macro-table name)
           ;; entry: (list explicit direct-sum direct-has-tgt? assigned-rev covered-rev opt-min opt-max parent)
           (hash-set! macro-table name (list explicit 0.0 #f '() '() opt-min opt-max parent))
           (set! ordered-names (cons name ordered-names)))))
     macro-specs)

    ;; Strip accidental dropdown prefix ("↳ ") if a saved allocation references an existing macro class
    (define (resolve-macro-name raw)
      (if (or (not raw) (string-null? raw))
          #f
          (if (hash-ref macro-table raw)
              raw
              (let ((stripped
                     (let loop ((s (string-trim-both raw)))
                       (if (and (> (string-length s) 0)
                                (char=? (string-ref s 0) #\x21b3))
                           (loop (string-trim-both (substring s 1)))
                           s))))
                (if (and (not (string-null? stripped))
                         (hash-ref macro-table stripped))
                    stripped
                    raw)))))

    ;; Walk account tree top-down tracking nearest macro class per account (no double-counting).
    (define (walk acct inherited-macro)
      (let* ((own-macro-raw (hash-ref acct->macro acct))
             (own-macro (resolve-macro-name own-macro-raw))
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
                (hash-set! macro-table eff-macro (list #f 0.0 #f '() '() #f #f #f))
                (set! ordered-names (cons eff-macro ordered-names)))
              (let* ((entry (hash-ref macro-table eff-macro))
                     (explicit (list-ref entry 0))
                     (cur-sum (list-ref entry 1))
                     (cur-has-tgt? (list-ref entry 2))
                     (assigned-rev (list-ref entry 3))
                     (covered-rev (list-ref entry 4))
                     (opt-min (list-ref entry 5))
                     (opt-max (list-ref entry 6))
                     (parent (list-ref entry 7))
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
                                 opt-max
                                 parent)))))
        (for-each (cut walk <> eff-macro)
                  (gnc-account-get-children-sorted acct))))

    (when root
      (for-each (cut walk <> #f)
                (gnc-account-get-children-sorted root)))

    (let* ((nodes
            (map
             (lambda (name)
               (let* ((entry (hash-ref macro-table name))
                      (explicit (list-ref entry 0))
                      (direct-sum (list-ref entry 1))
                      (direct-has-target? (list-ref entry 2))
                      (assigned-accts (reverse (list-ref entry 3)))
                      (covered-accts (reverse (list-ref entry 4)))
                      (opt-min (list-ref entry 5))
                      (opt-max (list-ref entry 6))
                      (parent (list-ref entry 7))
                      (has-target? (or (number? explicit) direct-has-target?))
                      (effective (cond ((number? explicit) explicit)
                                       (direct-has-target? direct-sum)
                                       (else 0.0))))
                 (make-macro-node name parent explicit opt-min opt-max
                                  direct-sum direct-sum direct-has-target?
                                  effective has-target?
                                  assigned-accts covered-accts covered-accts '()
                                  '() '() 0.0 0.0 0.0 0.0 0.0 0.0)))
             (reverse ordered-names)))
           (name->node (make-hash-table))
           (children-tbl (make-hash-table))
           (root-nodes '())
           (hierarchy-errors '()))
      (for-each (lambda (m) (hash-set! name->node (macro-name m) m)) nodes)

      (define (creates-cycle? m pname)
        (let loop ((cur pname) (seen (list (macro-name m))))
          (cond
           ((not cur) #f)
           ((member cur seen) #t)
           (else
            (let ((pm (hash-ref name->node cur)))
              (if pm
                  (loop (macro-parent-name pm) (cons cur seen))
                  #f))))))

      (for-each
       (lambda (m)
         (let ((pname (macro-parent-name m)))
           (cond
            ((not pname)
             (set! root-nodes (cons m root-nodes)))
            ((not (hash-ref name->node pname))
             (set! hierarchy-errors
               (cons (format #f (G_ "Macro Class \"~a\" references missing parent \"~a\"")
                             (macro-name m) pname)
                     hierarchy-errors))
             (set! root-nodes (cons m root-nodes)))
            ((creates-cycle? m pname)
             (set! hierarchy-errors
               (cons (format #f (G_ "Cyclic parent relationship involving Macro Class \"~a\" and \"~a\"")
                             (macro-name m) pname)
                     hierarchy-errors))
             (set! root-nodes (cons m root-nodes)))
            (else
             (hash-set! children-tbl pname
                        (cons m (or (hash-ref children-tbl pname) '())))))))
       nodes)
      (set! root-nodes (reverse root-nodes))

      (let ((visited (make-hash-table)))
        (define (rollup! m)
          (let ((mname (macro-name m)))
            (unless (hash-ref visited mname)
              (hash-set! visited mname #t)
              (let ((kids (reverse (or (hash-ref children-tbl mname) '()))))
                (set-macro-child-nodes! m kids)
                (for-each rollup! kids)
                (let* ((kids-eff-sum (fold + 0.0 (map macro-effective kids)))
                       (kids-has-tgt? (any macro-has-target? kids))
                       (direct-sum (macro-direct-accounts-sum m))
                       (direct-has-tgt? (macro-accounts-has-target? m))
                       (sub-items-sum (+ kids-eff-sum direct-sum))
                       (has-sub-tgts? (or kids-has-tgt? direct-has-tgt?))
                       (exp (macro-explicit-target m))
                       (eff (cond ((number? exp) exp)
                                  (has-sub-tgts? sub-items-sum)
                                  (else 0.0)))
                       (has-tgt? (or (number? exp) has-sub-tgts?))
                       (all-accts (dedupe-accounts
                                   (append (macro-own-covered-accts m)
                                           (append-map macro-universe-accts kids)))))
                  (set-macro-accounts-sum! m sub-items-sum)
                  (set-macro-accounts-has-target?! m has-sub-tgts?)
                  (set-macro-effective! m eff)
                  (set-macro-has-target?! m has-tgt?)
                  (set-macro-universe-accts! m all-accts))))))
        (for-each rollup! root-nodes))

      (values
       nodes
       root-nodes
       outside-macros-direct
       outside-macros-has-target?
       acct->eff-macro
       (reverse hierarchy-errors)))))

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

(define (build-macro-acct-rows acct parent-id depth acct-depth id-box allowed-fn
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
                  child my-id (+ depth 1) (+ acct-depth 1) id-box allowed-fn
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
        (if (and (> acct-depth 1)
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

(define (macro-active? m)
  (or (macro-has-target? m)
      (pair? (macro-assigned-accts m))
      (any macro-active? (macro-child-nodes m))))

(define (build-opt-leaves-and-groups active-root-nodes)
  "Flatten active Macro Class tree into optimization leaves plus parent group constraint specs."
  (let ((leaves-rev '())
        (groups-rev '())
        (leaf-names-of (make-hash-table)))
    (define (walk m)
      (let* ((kids (filter macro-active? (macro-child-nodes m)))
             (mname (macro-name m)))
        (if (null? kids)
            (begin
              (set! leaves-rev (cons m leaves-rev))
              (hash-set! leaf-names-of mname (list mname))
              (list mname))
            (let* ((kid-leaf-names (append-map walk kids))
                   (own-cov (macro-own-covered-accts m))
                   (direct-sum (macro-direct-accounts-sum m))
                   (has-hybrid? (or (pair? own-cov) (> direct-sum 1e-6)))
                   (all-leaf-names
                    (if has-hybrid?
                        (let* ((dname (format #f (G_ "~a (Direct)") mname))
                               (kids-eff (fold + 0.0 (map macro-effective kids)))
                               (rem-eff (max direct-sum (max 0.0 (- (macro-effective m) kids-eff))))
                               (dnode (make-macro-node
                                       dname mname rem-eff #f #f
                                       direct-sum direct-sum (macro-accounts-has-target? m)
                                       rem-eff (or (macro-accounts-has-target? m) (> rem-eff 1e-6))
                                       (macro-assigned-accts m) own-cov own-cov '()
                                       '() '() 0.0 0.0 0.0 0.0 0.0 0.0)))
                          (set! leaves-rev (cons dnode leaves-rev))
                          (append kid-leaf-names (list dname)))
                        kid-leaf-names)))
              (hash-set! leaf-names-of mname all-leaf-names)
              (set! groups-rev
                (cons `((name . ,mname)
                        (parent . ,(macro-parent-name m))
                        (leafNames . ,all-leaf-names)
                        (optMin . ,(macro-opt-min m))
                        (optMax . ,(macro-opt-max m)))
                      groups-rev))
              all-leaf-names))))
    (for-each walk active-root-nodes)
    (values (reverse leaves-rev) (reverse groups-rev) leaf-names-of)))

(define (build-macro-alloc-tree-data active-root-nodes acct->direct acct->eff-macro
                                     acct-end-val total-end-val acct->name leaf-names-of)
  (let ((id-box (list 0)))
    (define (build-macro-row m parent-id depth parent-eff parent-actual)
      (let* ((mname (macro-name m))
             (mid (string-append "m-" (number->string (let ((k (car id-box)))
                                                        (set-car! id-box (+ k 1))
                                                        k))))
             (macro-eff (macro-effective m))
             (macro-actual (macro-actual-val m))
             (active-kids (filter macro-active? (macro-child-nodes m)))
             (child-macro-rows
              (map (lambda (c) (build-macro-row c mid (+ depth 1) macro-eff macro-actual))
                   active-kids))
             (allowed-fn
              (lambda (x)
                (equal? (hash-ref acct->eff-macro (gncAccountGetGUID x)) mname)))
             (member-rows
              (filter-map
               (lambda (a)
                 (build-macro-acct-rows
                  a mid (+ depth 1) 1 id-box allowed-fn mname macro-eff macro-actual
                  acct->direct acct-end-val total-end-val acct->name))
               (macro-assigned-accts m)))
             (kids-tgt-sum (fold + 0.0 (map (cut assoc-ref <> 'targetPct) child-macro-rows)))
             (members-tgt-sum (fold + 0.0 (map (cut assoc-ref <> 'targetPct) member-rows)))
             (any-member-has-target?
              (or (any (cut assoc-ref <> 'hasTarget) child-macro-rows)
                  (any (cut assoc-ref <> 'hasTarget) member-rows)))
             (slack-pct (max 0.0 (- macro-eff (+ kids-tgt-sum members-tgt-sum))))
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
                       (depth . ,(+ depth 1))
                       (name . ,(G_ "Unassigned Target (Flexible)"))
                       (fullName . ,(G_ "Unassigned Target (Flexible)"))
                       (macroName . ,mname)
                       (leafNames . ())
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
             (non-macro-kids
              (sort-alloc-tree-rows
               (if flex-row (cons flex-row member-rows) member-rows)))
             (final-children (append child-macro-rows non-macro-kids))
             (tgt-of-parent (if (and parent-id (> parent-eff 1e-6))
                                (* 100.0 (/ macro-eff parent-eff))
                                100.0))
             (act-of-parent (if (and parent-id (> (abs parent-actual) 1e-9))
                                (* 100.0 (/ macro-actual parent-actual))
                                100.0))
             (lnames (or (and leaf-names-of (hash-ref leaf-names-of mname))
                         (list mname))))
        `((id . ,mid)
          (parentId . ,parent-id)
          (rowType . macro)
          (depth . ,depth)
          (name . ,mname)
          (fullName . ,mname)
          (macroName . ,mname)
          (leafNames . ,lnames)
          (isSubMacro . ,(if parent-id #t #f))
          (isParentMacro . ,(if (pair? child-macro-rows) #t #f))
          (assignedCount . ,(length (macro-assigned-accts m)))
          (childMacroCount . ,(length child-macro-rows))
          (explicitTarget . ,(macro-explicit-target m))
          (accountsSum . ,(macro-accounts-sum m))
          (accountsHasTarget . ,(macro-accounts-has-target? m))
          (isFlex . #f)
          (hasTarget . ,(macro-has-target? m))
          (targetPct . ,macro-eff)
          (targetPctOfMacro . ,tgt-of-parent)
          (targetVal . ,(macro-target-val m))
          (actualVal . ,macro-actual)
          (actualPct . ,(macro-actual-pct m))
          (actualPctOfMacro . ,act-of-parent)
          (diffVal . ,(macro-diff-val m))
          (diffPctPts . ,(macro-diff-pct-pts m))
          (relDiffPct . ,(macro-rel-diff-pct m))
          (children . ,final-children))))
    (map (lambda (m) (build-macro-row m #f 0 100.0 total-end-val))
         active-root-nodes)))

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

(define* (make-macro-allocation-tree-table-widget wid report-title end-date report-currency
                                                  width total-end-val total-allocation
                                                  macro-tree-data band-abs-pp band-rel-pct
                                                  report-id opt-res alloc-target-source
                                                  #:optional (sim-leaves '()) (sim-cash 0.0))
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
          (let ((tgt-by-id (make-hash-table)))
            (lambda (row)
              (let* ((rid (assoc-ref row 'id))
                     (pid (assoc-ref row 'parentId))
                     (is-macro? (eq? (assoc-ref row 'rowType) 'macro))
                     (is-sub-macro? (eq? (assoc-ref row 'isSubMacro) #t))
                     (is-flex? (assoc-ref row 'isFlex))
                     (cfg-has-tgt? (assoc-ref row 'hasTarget))
                     (cfg-tgt-pct (assoc-ref row 'targetPct))
                     (cfg-tgt-pct-m (assoc-ref row 'targetPctOfMacro))
                     (act-val (assoc-ref row 'actualVal))
                     (act-pct (assoc-ref row 'actualPct))
                     (mname (assoc-ref row 'macroName))
                     (lnames (or (assoc-ref row 'leafNames) (list mname))))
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
                           (macro-tgt
                            (if is-macro?
                                (fold (lambda (ln acc) (+ acc (or (assoc-ref wbm ln) 0.0)))
                                      0.0 lnames)
                                (or (assoc-ref wbm (format #f (G_ "~a (Direct)") mname))
                                    (assoc-ref wbm mname)
                                    0.0)))
                           (parent-tgt (and pid (hash-ref tgt-by-id pid)))
                           (eff-has-tgt? (or is-macro? cfg-has-tgt?))
                           (eff-tgt-pct
                            (cond (is-macro? macro-tgt)
                                  (cfg-has-tgt? (* macro-tgt (/ cfg-tgt-pct-m 100.0)))
                                  (else 0.0)))
                           (eff-tgt-pct-m
                            (cond ((and is-macro? (not is-sub-macro?)) 100.0)
                                  (is-sub-macro?
                                   (if (and parent-tgt (> parent-tgt 1e-6))
                                       (* 100.0 (/ eff-tgt-pct parent-tgt))
                                       0.0))
                                  (cfg-has-tgt? cfg-tgt-pct-m)
                                  (else 0.0)))
                           (eff-tgt-val (* total-end-val (/ eff-tgt-pct 100.0)))
                           (eff-diff-val (- act-val eff-tgt-val))
                           (eff-diff-pp (- act-pct eff-tgt-pct))
                           (has-rel-base? (and eff-has-tgt? (not is-flex?) (> (abs eff-tgt-val) 1e-9)))
                           (eff-rel-diff (if has-rel-base?
                                             (* 100.0 (/ eff-diff-val eff-tgt-val))
                                             0.0)))
                      (when rid (hash-set! tgt-by-id rid eff-tgt-pct))
                      `((hasTgt . ,eff-has-tgt?)
                        (tgtPct . ,eff-tgt-pct)
                        (tgtPctM . ,eff-tgt-pct-m)
                        (tgtVal . ,eff-tgt-val)
                        (diffVal . ,eff-diff-val)
                        (diffPp . ,eff-diff-pp)
                        (relDiff . ,eff-rel-diff)
                        (hasRelBase . ,has-rel-base?))))))))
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
                           (let ((wbm (assoc-ref matched-opt 'weightsByMacro))
                                 (lnames (or (assoc-ref m 'leafNames)
                                             (list (assoc-ref m 'macroName)))))
                             (fold (lambda (ln acc) (+ acc (or (assoc-ref wbm ln) 0.0)))
                                   0.0 lnames)))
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
                    (parentId . ,(or (assoc-ref row 'parentId) #f))
                    (macroName . ,(assoc-ref row 'macroName))
                    (leafNames . ,(list->vector (or (assoc-ref row 'leafNames) '())))
                    (isMacro . ,(if (eq? (assoc-ref row 'rowType) 'macro) #t #f))
                    (isSubMacro . ,(if (assoc-ref row 'isSubMacro) #t #f))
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
            (simCashOptionName . ,optname-sim-contrib-cash)
            (initialSimCash . ,(max 0.0 (exact->inexact (or sim-cash 0.0))))
            (simLeaves . ,(list->vector (or sim-leaves '())))
            (currencyIso . ,cur-iso)
            (currencySymbol . ,cur-sym)
            (totalEndVal . ,total-end-val)
            (totalAllocation . ,total-allocation)
            (initialTargetSource . ,effective-target-src)
            (optTargets . ,(list->vector opt-targets))
            (rows . ,rows-payload)
            (labels . ((macroWord . ,(G_ "macro"))
                       (parentWord . ,(G_ "parent"))
                       (totalPortfolio . ,(G_ "Total Portfolio"))
                       (outOfBandLbl . ,(G_ "Out of Band"))
                       (maxDrift . ,(G_ "Max Drift"))
                       (allocStatus . ,(G_ "Allocation Status"))
                       (allInBand . ,(G_ "All In Band"))
                       (toRebalance . ,(G_ "to Rebalance"))
                       (balancedLbl . ,(G_ "Balanced"))
                       (minNewCash . ,(G_ "No-sell new cash"))
                       (absDriftSum . ,(G_ "Total abs drift"))
                       (targetSum . ,(G_ "Target sum"))
                       (bandLbl . ,(G_ "Band"))))))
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
                     (is-sub-macro? (eq? (assoc-ref row 'isSubMacro) #t))
                     (is-root-macro? (and is-macro? (not is-sub-macro?)))
                     (badge-html
                      (let ((sub-badge
                             (if is-sub-macro?
                                 (string-append " <span class='aa-badge aa-badge-macro'>"
                                                (gnc:html-string-sanitize (G_ "Sub-Macro"))
                                                "</span>")
                                 ""))
                            (acct-badge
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
                              (else ""))))
                        (string-append sub-badge acct-badge)))
                     (tgt-pct-html
                      (cond
                       ((not has-tgt?) "—")
                       (is-root-macro? (format #f "~,2f%" tgt-pct))
                       (else
                        (string-append
                         (format #f "~,2f%" tgt-pct)
                         " <span class='aa-sub-pct'>("
                         (format #f "~,1f%" tgt-pct-m)
                         " " (gnc:html-string-sanitize (if is-sub-macro? (G_ "parent") (G_ "macro")))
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
                     (bullet-html
                      (if is-flex?
                          ""
                          (let* ((b-act (max 0.0 (min 100.0 (if is-root-macro? act-pct act-pct-m))))
                                 (b-tgt (max 0.0 (min 100.0 (if is-root-macro? tgt-pct tgt-pct-m))))
                                 (b-half (if has-tgt?
                                             (max (if (> band-abs-pp 1e-6) band-abs-pp 0.0)
                                                  (if (> band-rel-pct 1e-6) (* b-tgt (/ band-rel-pct 100.0)) 0.0))
                                             0.0))
                                 (b-lo (max 0.0 (- b-tgt b-half)))
                                 (b-hi (min 100.0 (+ b-tgt b-half)))
                                 (fill-col (case band-st
                                             ((over) "#d97706")
                                             ((under) "#dc2626")
                                             ((ok) "#16a34a")
                                             (else "#2563eb"))))
                            (string-append
                             "<span class='aa-bullet'>"
                             (if (and has-tgt? (> b-half 1e-6))
                                 (format #f "<span class='aa-bullet-band' style='left:~,2f%;width:~,2f%;'></span>"
                                         b-lo (max 0.0 (- b-hi b-lo)))
                                 "<span class='aa-bullet-band' style='display:none;'></span>")
                             (format #f "<span class='aa-bullet-fill' style='width:~,2f%;background:~a;'></span>"
                                     b-act fill-col)
                             (if has-tgt?
                                 (format #f "<span class='aa-bullet-tgt' style='left:~,2f%;'></span>" b-tgt)
                                 "<span class='aa-bullet-tgt' style='display:none;'></span>")
                             "</span>"))))
                     (act-pct-html
                      (string-append
                       (cond
                        (is-flex? "—")
                        (is-root-macro? (format #f "~,2f%" act-pct))
                        (else
                         (string-append
                          (format #f "~,2f%" act-pct)
                          " <span class='aa-sub-pct'>("
                          (format #f "~,1f%" act-pct-m)
                          " " (gnc:html-string-sanitize (if is-sub-macro? (G_ "parent") (G_ "macro")))
                          ")</span>")))
                       bullet-html))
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
                 " data-is-root-macro='" (if is-root-macro? "1" "0") "'"
                 " data-macro-name='" (gnc:html-string-sanitize (assoc-ref row 'name)) "'"
                 " data-act-val='" (format #f "~,4f" act-val) "'"
                 " data-act-pct='" (format #f "~,4f" act-pct) "'"
                 " data-tgt-pct='" (format #f "~,4f" tgt-pct) "'"
                 " data-act-pct-m='" (format #f "~,4f" act-pct-m) "'"
                 " data-tgt-pct-m='" (format #f "~,4f" tgt-pct-m) "'"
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
           "  var oobCnt = 0, rootTgtCnt = 0, maxDrift = 0.0, maxDriftName = '', absDriftSum = 0.0, tgtSumPct = 0.0, minNewCash = 0.0;\n"
           "  var totVal = Number(D.totalEndVal) || 0.0;\n"
           "  for (var i = 0; i < rows.length; i++) {\n"
           "    var r = rows[i], st = evalBand(r, absB, relB);\n"
           "    r.setAttribute('data-band-status', st);\n"
           "    var isRoot = (r.getAttribute('data-is-root-macro') === '1');\n"
           "    var hasTgt = (r.getAttribute('data-has-tgt') === '1');\n"
           "    var isFlex = (r.getAttribute('data-is-flex') === '1');\n"
           "    var dp = parseFloat(r.getAttribute('data-diff-pp') || '0');\n"
           "    if (isRoot && hasTgt && !isFlex) {\n"
           "      rootTgtCnt++;\n"
           "      var tpRoot = parseFloat(r.getAttribute('data-tgt-pct') || '0');\n"
           "      tgtSumPct += tpRoot;\n"
           "      var ad = Math.abs(dp);\n"
           "      absDriftSum += ad;\n"
           "      if (ad > maxDrift) { maxDrift = ad; maxDriftName = r.getAttribute('data-macro-name') || ''; }\n"
           "      if (st === 'over' || st === 'under') oobCnt++;\n"
           "      if (tpRoot > 1e-4) {\n"
           "        var avRoot = parseFloat(r.getAttribute('data-act-val') || '0');\n"
           "        var needTot = avRoot / (tpRoot / 100.0);\n"
           "        if (needTot - totVal > minNewCash) minNewCash = needTot - totVal;\n"
           "      }\n"
           "    }\n"
           "    var cell = r.querySelector('.aa-band-cell');\n"
           "    if (cell) {\n"
           "      if (st === 'ok') cell.innerHTML = '<span class=\"aa-band aa-band-ok\"></span>';\n"
           "      else if (st === 'over') cell.innerHTML = '<span class=\"aa-band aa-band-over\"></span>';\n"
           "      else if (st === 'under') cell.innerHTML = '<span class=\"aa-band aa-band-under\"></span>';\n"
           "      else cell.textContent = '—';\n"
           "      var sp = cell.querySelector('.aa-band');\n"
           "      if (sp) sp.textContent = LBL[st];\n"
           "    }\n"
           "    var bWrap = r.querySelector('.aa-bullet');\n"
           "    if (bWrap && !isFlex) {\n"
           "      var bAct = Math.max(0.0, Math.min(100.0, parseFloat(r.getAttribute(isRoot ? 'data-act-pct' : 'data-act-pct-m') || '0')));\n"
           "      var bTgt = Math.max(0.0, Math.min(100.0, parseFloat(r.getAttribute(isRoot ? 'data-tgt-pct' : 'data-tgt-pct-m') || '0')));\n"
           "      var bHalf = hasTgt ? Math.max(absB > 1e-6 ? absB : 0.0, relB > 1e-6 ? bTgt * (relB / 100.0) : 0.0) : 0.0;\n"
           "      var bLo = Math.max(0.0, bTgt - bHalf), bHi = Math.min(100.0, bTgt + bHalf);\n"
           "      var fEl = bWrap.querySelector('.aa-bullet-fill');\n"
           "      var tEl = bWrap.querySelector('.aa-bullet-tgt');\n"
           "      var bdEl = bWrap.querySelector('.aa-bullet-band');\n"
           "      if (fEl) { fEl.style.width = bAct.toFixed(2) + '%'; fEl.style.background = st === 'over' ? '#d97706' : (st === 'under' ? '#dc2626' : (st === 'ok' ? '#16a34a' : '#2563eb')); }\n"
           "      if (tEl) { tEl.style.display = hasTgt ? '' : 'none'; if (hasTgt) tEl.style.left = bTgt.toFixed(2) + '%'; }\n"
           "      if (bdEl) { bdEl.style.display = (hasTgt && bHalf > 1e-6) ? '' : 'none'; if (hasTgt && bHalf > 1e-6) { bdEl.style.left = bLo.toFixed(2) + '%'; bdEl.style.width = Math.max(0.0, bHi - bLo).toFixed(2) + '%'; } }\n"
           "    }\n"
           "  }\n"
           "  var oobBtn = document.getElementById('" wid "-oob-btn');\n"
           "  if (oobBtn) {\n"
           "    oobBtn.textContent = LBL.oobPrefix + ' (' + oobCnt + ')';\n"
           "    oobBtn.classList.toggle('active', oobOnly);\n"
           "  }\n"
           "  var kTot = document.getElementById('" wid "-kpi-total');\n"
           "  if (kTot) {\n"
           "    kTot.textContent = fmtCur(totVal);\n"
           "    var kTotS = document.getElementById('" wid "-kpi-total-sub');\n"
           "    if (kTotS) kTotS.textContent = (D.labels.targetSum || 'Target sum') + ': ' + tgtSumPct.toFixed(1) + '%';\n"
           "  }\n"
           "  var kOob = document.getElementById('" wid "-kpi-oob');\n"
           "  if (kOob) {\n"
           "    kOob.textContent = oobCnt + ' / ' + rootTgtCnt;\n"
           "    kOob.className = 'aa-kpi-val ' + (oobCnt > 0 ? 'aa-neg' : 'aa-pos');\n"
           "    var kOobS = document.getElementById('" wid "-kpi-oob-sub');\n"
           "    if (kOobS) kOobS.textContent = (D.labels.bandLbl || 'Band') + ': ±' + absB.toFixed(1) + ' pp / ±' + relB.toFixed(0) + '%';\n"
           "  }\n"
           "  var kDrf = document.getElementById('" wid "-kpi-drift');\n"
           "  if (kDrf) {\n"
           "    kDrf.textContent = rootTgtCnt > 0 ? (maxDrift.toFixed(2) + ' pp' + (maxDriftName ? ' (' + maxDriftName + ')' : '')) : '—';\n"
           "    var kDrfS = document.getElementById('" wid "-kpi-drift-sub');\n"
           "    if (kDrfS) kDrfS.textContent = (D.labels.absDriftSum || 'Total abs drift') + ': ' + (absDriftSum * 0.5).toFixed(2) + ' pp';\n"
           "  }\n"
           "  var kSt = document.getElementById('" wid "-kpi-status');\n"
           "  if (kSt) {\n"
           "    kSt.textContent = oobCnt === 0 ? (D.labels.allInBand || 'All In Band') : (oobCnt + ' ' + (D.labels.toRebalance || 'to Rebalance'));\n"
           "    kSt.className = 'aa-kpi-val ' + (oobCnt > 0 ? 'aa-neg' : 'aa-pos');\n"
           "    var kStS = document.getElementById('" wid "-kpi-status-sub');\n"
           "    if (kStS) kStS.textContent = minNewCash > 1.0 ? ((D.labels.minNewCash || 'No-sell new cash') + ': ' + fmtCur(minNewCash)) : (D.labels.balancedLbl || 'Balanced');\n"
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
           "  var tgtByRowId = {};\n"
           "  function sumLeafWeights(lnames, fallbackName) {\n"
           "    if (!wbm) return 0.0;\n"
           "    if (lnames && lnames.length) {\n"
           "      var s = 0.0;\n"
           "      for (var k = 0; k < lnames.length; k++) if (wbm.hasOwnProperty(lnames[k])) s += wbm[lnames[k]];\n"
           "      return s;\n"
           "    }\n"
           "    return wbm.hasOwnProperty(fallbackName) ? wbm[fallbackName] : 0.0;\n"
           "  }\n"
           "  for (var i = 0; i < rows.length && D.rows && i < D.rows.length; i++) {\n"
           "    var r = rows[i], rData = D.rows[i];\n"
           "    var effHasTgt = rData.cfgHasTgt, effTgtPct = rData.cfgTgtPct, effTgtPctM = rData.cfgTgtPctM;\n"
           "    var isRootMacro = rData.isMacro && !rData.isSubMacro;\n"
           "    if (wbm) {\n"
           "      if (rData.isMacro) {\n"
           "        effHasTgt = true;\n"
           "        effTgtPct = sumLeafWeights(rData.leafNames, rData.macroName);\n"
           "        if (isRootMacro) { effTgtPctM = 100.0; }\n"
           "        else {\n"
           "          var pTgt = (rData.parentId && tgtByRowId.hasOwnProperty(rData.parentId)) ? tgtByRowId[rData.parentId] : 0.0;\n"
           "          effTgtPctM = pTgt > 1e-6 ? (100.0 * effTgtPct / pTgt) : 0.0;\n"
           "        }\n"
           "      } else if (rData.cfgHasTgt) {\n"
           "        var dKey = rData.macroName + ' (Direct)';\n"
           "        var mTgt = wbm.hasOwnProperty(dKey) ? wbm[dKey] : (wbm.hasOwnProperty(rData.macroName) ? wbm[rData.macroName] : 0.0);\n"
           "        effHasTgt = true;\n"
           "        effTgtPctM = rData.cfgTgtPctM;\n"
           "        effTgtPct = mTgt * (effTgtPctM / 100.0);\n"
           "      } else {\n"
           "        effHasTgt = false; effTgtPct = 0.0; effTgtPctM = 0.0;\n"
           "      }\n"
           "    }\n"
           "    if (rData.id) tgtByRowId[rData.id] = effTgtPct;\n"
           "    var effTgtVal = totalEndVal * (effTgtPct / 100.0);\n"
           "    var effDiffVal = rData.actualVal - effTgtVal;\n"
           "    var effDiffPp = rData.actualPct - effTgtPct;\n"
           "    var hasRelBase = (effHasTgt && !rData.isFlex && Math.abs(effTgtVal) > 1e-9);\n"
           "    var effRelDiff = hasRelBase ? (100.0 * effDiffVal / effTgtVal) : 0.0;\n"
           "    r.setAttribute('data-has-tgt', effHasTgt ? '1' : '0');\n"
           "    r.setAttribute('data-tgt-pct', effTgtPct.toFixed(4));\n"
           "    r.setAttribute('data-tgt-pct-m', effTgtPctM.toFixed(4));\n"
           "    r.setAttribute('data-diff-pp', effDiffPp.toFixed(4));\n"
           "    r.setAttribute('data-rel-diff', effRelDiff.toFixed(4));\n"
           "    var tds = r.querySelectorAll('td');\n"
           "    if (tds.length >= 9) {\n"
           "      if (!effHasTgt) tds[1].textContent = '—';\n"
           "      else if (isRootMacro) tds[1].textContent = effTgtPct.toFixed(2) + '%';\n"
           "      else {\n"
           "        tds[1].innerHTML = effTgtPct.toFixed(2) + \"% <span class='aa-sub-pct'></span>\";\n"
           "        var subSp = tds[1].querySelector('.aa-sub-pct');\n"
           "        var subLbl = rData.isSubMacro ? (D.labels.parentWord || D.labels.macroWord) : D.labels.macroWord;\n"
           "        if (subSp) subSp.textContent = '(' + effTgtPctM.toFixed(1) + '% ' + subLbl + ')';\n"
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
           "      for (var i = 0; i < D.rows.length; i++) {\n"
           "        if (D.rows[i].isMacro && !D.rows[i].isSubMacro) fTgtPct += sumLeafWeights(D.rows[i].leafNames, D.rows[i].macroName);\n"
           "      }\n"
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
           (if (pair? opt-targets)
               (string-append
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
                "}\n")
               "")
           "refreshBands();\n"
           "syncVisibility();\n"
           "function simAllocWaterfillRel(v, t, cash) {\n"
           "  var n = v.length, out = [], elig = [], i;\n"
           "  for (i = 0; i < n; i++) { out.push(0.0); if (t[i] > 1e-6) elig.push(i); }\n"
           "  if (!elig.length || cash <= 1e-6) return out;\n"
           "  var tSum = 0.0; for (i = 0; i < elig.length; i++) tSum += t[elig[i]];\n"
           "  if (tSum <= 1e-9) return out;\n"
           "  var tn = []; for (i = 0; i < n; i++) tn.push(t[i] > 1e-6 ? t[i] / tSum : 0.0);\n"
           "  var lo = 0.0, hi = 0.0;\n"
           "  for (i = 0; i < elig.length; i++) {\n"
           "    var idx = elig[i], r = v[idx] / tn[idx];\n"
           "    if (i === 0 || r < lo) lo = r;\n"
           "    var h = (v[idx] + cash) / tn[idx]; if (h > hi) hi = h;\n"
           "  }\n"
           "  for (var it = 0; it < 64; it++) {\n"
           "    var mid = 0.5 * (lo + hi), s = 0.0;\n"
           "    for (i = 0; i < elig.length; i++) { var k = elig[i], d = mid * tn[k] - v[k]; if (d > 0.0) s += d; }\n"
           "    if (s < cash) lo = mid; else hi = mid;\n"
           "  }\n"
           "  var lam = 0.5 * (lo + hi), used = 0.0;\n"
           "  for (i = 0; i < elig.length; i++) { var k2 = elig[i], d2 = Math.max(0.0, lam * tn[k2] - v[k2]); out[k2] = d2; used += d2; }\n"
           "  if (used > 1e-9) { var sc = cash / used; for (i = 0; i < elig.length; i++) out[elig[i]] *= sc; }\n"
           "  return out;\n"
           "}\n"
           "function simAllocWaterfillL2(v, t, cash) {\n"
           "  var n = v.length, out = [], elig = [], i, totV = 0.0;\n"
           "  for (i = 0; i < n; i++) { out.push(0.0); totV += v[i]; if (t[i] > 1e-6) elig.push(i); }\n"
           "  if (!elig.length || cash <= 1e-6) return out;\n"
           "  var tSum = 0.0; for (i = 0; i < elig.length; i++) tSum += t[elig[i]];\n"
           "  if (tSum <= 1e-9) return out;\n"
           "  var vAfter = totV + cash, tgt = [];\n"
           "  for (i = 0; i < n; i++) tgt.push(t[i] > 1e-6 ? (t[i] / tSum) * vAfter : 0.0);\n"
           "  var lo = -vAfter, hi = vAfter;\n"
           "  for (var it = 0; it < 64; it++) {\n"
           "    var mid = 0.5 * (lo + hi), s = 0.0;\n"
           "    for (i = 0; i < elig.length; i++) { var k = elig[i], d = Math.max(0.0, tgt[k] - mid - v[k]); s += d; }\n"
           "    if (s > cash) lo = mid; else hi = mid;\n"
           "  }\n"
           "  var lam = 0.5 * (lo + hi), used = 0.0;\n"
           "  for (i = 0; i < elig.length; i++) { var k2 = elig[i], d2 = Math.max(0.0, tgt[k2] - lam - v[k2]); out[k2] = d2; used += d2; }\n"
           "  if (used > 1e-9) { var sc = cash / used; for (i = 0; i < elig.length; i++) out[elig[i]] *= sc; }\n"
           "  return out;\n"
           "}\n"
           "function simAllocProportional(v, t, cash) {\n"
           "  var n = v.length, out = [], defs = [], totV = 0.0, tSum = 0.0, i;\n"
           "  for (i = 0; i < n; i++) { out.push(0.0); defs.push(0.0); totV += v[i]; if (t[i] > 1e-6) tSum += t[i]; }\n"
           "  if (tSum <= 1e-9 || cash <= 1e-6) return out;\n"
           "  var vAfter = totV + cash, dSum = 0.0;\n"
           "  for (i = 0; i < n; i++) {\n"
           "    if (t[i] > 1e-6) { var d = Math.max(0.0, (t[i] / tSum) * vAfter - v[i]); defs[i] = d; dSum += d; }\n"
           "  }\n"
           "  if (dSum > 1e-9) {\n"
           "    for (i = 0; i < n; i++) out[i] = cash * (defs[i] / dSum);\n"
           "  } else {\n"
           "    for (i = 0; i < n; i++) if (t[i] > 1e-6) out[i] = cash * (t[i] / tSum);\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function renderSim() {\n"
           "  var cashEl = document.getElementById('" wid "-sim-cash');\n"
           "  var stratEl = document.getElementById('" wid "-sim-strat');\n"
           "  var panel = document.getElementById('" wid "-sim-panel');\n"
           "  var tbodySim = document.getElementById('" wid "-sim-tbody');\n"
           "  var sumEl = document.getElementById('" wid "-sim-summary');\n"
           "  if (!panel || !tbodySim) return;\n"
           "  var cash = cashEl ? Math.max(0.0, parseFloat((cashEl.value || '0').replace(',', '.')) || 0.0) : 0.0;\n"
           "  var leaves = D.simLeaves || [];\n"
           "  if (cash <= 1e-6 || !leaves.length) { panel.style.display = 'none'; tbodySim.innerHTML = ''; return; }\n"
           "  panel.style.display = '';\n"
           "  var strat = stratEl ? stratEl.value : 'waterfill-relative';\n"
           "  var v = [], t = [], vTot = 0.0, tTot = 0.0, i;\n"
           "  for (i = 0; i < leaves.length; i++) {\n"
           "    var lv = Math.max(0.0, Number(leaves[i].actualVal) || 0.0);\n"
           "    var lt = Math.max(0.0, Number(leaves[i].targetPct) || 0.0);\n"
           "    v.push(lv); t.push(lt); vTot += lv; tTot += lt;\n"
           "  }\n"
           "  var amts = strat === 'proportional' ? simAllocProportional(v, t, cash) : (strat === 'waterfill-l2' ? simAllocWaterfillL2(v, t, cash) : simAllocWaterfillRel(v, t, cash));\n"
           "  var vAfter = vTot + cash, driftBef = 0.0, driftAft = 0.0;\n"
           "  for (i = 0; i < leaves.length; i++) {\n"
           "    var tw = tTot > 1e-9 ? (100.0 * t[i] / tTot) : 0.0;\n"
           "    var w0 = vTot > 1e-9 ? (100.0 * v[i] / vTot) : 0.0;\n"
           "    var w1 = vAfter > 1e-9 ? (100.0 * (v[i] + amts[i]) / vAfter) : 0.0;\n"
           "    if (Math.abs(w0 - tw) > driftBef) driftBef = Math.abs(w0 - tw);\n"
           "    if (Math.abs(w1 - tw) > driftAft) driftAft = Math.abs(w1 - tw);\n"
           "  }\n"
           "  if (sumEl) {\n"
           "    sumEl.textContent = 'New Total: ' + fmtCur(vAfter) + '  |  Max Drift: ' + driftBef.toFixed(2) + ' pp -> ' + driftAft.toFixed(2) + ' pp  |  No sells';\n"
           "  }\n"
           "  var order = [];\n"
           "  for (i = 0; i < leaves.length; i++) if (amts[i] > 0.005) order.push(i);\n"
           "  order.sort(function(a, b) { return amts[b] - amts[a]; });\n"
           "  tbodySim.innerHTML = '';\n"
           "  for (var oi = 0; oi < order.length; oi++) {\n"
           "    var idx = order[oi], lf = leaves[idx], amt = amts[idx];\n"
           "    var tw2 = tTot > 1e-9 ? (100.0 * t[idx] / tTot) : 0.0;\n"
           "    var w02 = vTot > 1e-9 ? (100.0 * v[idx] / vTot) : 0.0;\n"
           "    var w12 = vAfter > 1e-9 ? (100.0 * (v[idx] + amt) / vAfter) : 0.0;\n"
           "    var tr = document.createElement('tr'); tr.className = 'aa-sim-macro';\n"
           "    var td0 = document.createElement('td'); td0.textContent = lf.parent ? (lf.parent + ' > ' + lf.name) : lf.name;\n"
           "    var td1 = document.createElement('td'); td1.className = 'aa-num'; td1.textContent = fmtCur(amt);\n"
           "    var td2 = document.createElement('td'); td2.className = 'aa-num'; td2.textContent = (100.0 * amt / cash).toFixed(1) + '%';\n"
           "    var td3 = document.createElement('td'); td3.className = 'aa-num'; td3.textContent = w02.toFixed(2) + '% -> ' + w12.toFixed(2) + '%  (target ' + tw2.toFixed(2) + '%)';\n"
           "    tr.appendChild(td0); tr.appendChild(td1); tr.appendChild(td2); tr.appendChild(td3);\n"
           "    tbodySim.appendChild(tr);\n"
           "    var subs = lf.subs || [];\n"
           "    if (subs.length) {\n"
           "      var sv = [], st = [];\n"
           "      for (var si = 0; si < subs.length; si++) { sv.push(Math.max(0.0, Number(subs[si].actualVal) || 0.0)); st.push(Math.max(0.0, Number(subs[si].targetPct) || 0.0)); }\n"
           "      var samts = simAllocWaterfillRel(sv, st, amt);\n"
           "      for (var si2 = 0; si2 < subs.length; si2++) {\n"
           "        if (samts[si2] <= 0.005) continue;\n"
           "        var str = document.createElement('tr'); str.className = 'aa-sim-sub';\n"
           "        var std0 = document.createElement('td'); std0.textContent = '\\u21b3 ' + subs[si2].name;\n"
           "        var std1 = document.createElement('td'); std1.className = 'aa-num'; std1.textContent = fmtCur(samts[si2]);\n"
           "        var std2 = document.createElement('td'); std2.className = 'aa-num'; std2.textContent = (100.0 * samts[si2] / cash).toFixed(1) + '%';\n"
           "        var std3 = document.createElement('td'); std3.className = 'aa-num'; std3.textContent = fmtCur(sv[si2]) + ' -> ' + fmtCur(sv[si2] + samts[si2]);\n"
           "        str.appendChild(std0); str.appendChild(std1); str.appendChild(std2); str.appendChild(std3);\n"
           "        tbodySim.appendChild(str);\n"
           "      }\n"
           "    }\n"
           "  }\n"
           "}\n"
           "var simCashEl = document.getElementById('" wid "-sim-cash');\n"
           "var simStratEl = document.getElementById('" wid "-sim-strat');\n"
           "if (simCashEl) {\n"
           "  simCashEl.oninput = renderSim;\n"
           "  simCashEl.onchange = function() {\n"
           "    renderSim();\n"
           "    var val = Math.max(0.0, parseFloat((this.value || '0').replace(',', '.')) || 0.0);\n"
           "    if (D.simCashOptionName) syncReportOptions(reportId, [{ section: OPT_SEC, name: D.simCashOptionName, value: val }]);\n"
           "  };\n"
           "}\n"
           "if (simStratEl) simStratEl.onchange = renderSim;\n"
           "renderSim();\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      "<style type='text/css'>\n"
      ".aa-alloc-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin:10px 0 18px 0; box-sizing:border-box; }\n"
      ".aa-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin:8px 0 12px 0; box-sizing:border-box; }\n"
      ".aa-kpi-card { flex:1 1 180px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".aa-kpi-lbl { font-size:0.74em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".aa-kpi-val { font-size:1.12em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".aa-kpi-sub { font-size:0.78em; color:#475569; }\n"
      ".aa-bullet { display:block; position:relative; width:92px; height:6px; margin:3px 0 0 auto; background:#e2e8f0; border-radius:3px; overflow:visible; }\n"
      ".aa-bullet-band { position:absolute; top:-1px; height:8px; background:rgba(15,23,42,0.12); border-radius:2px; }\n"
      ".aa-bullet-fill { position:absolute; left:0; top:0; height:6px; border-radius:3px; }\n"
      ".aa-bullet-tgt { position:absolute; top:-2px; width:2px; height:10px; background:#0f172a; margin-left:-1px; border-radius:1px; }\n"
      ".aa-alloc-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:8px; }\n"
      ".aa-alloc-title { font-weight:600; font-size:1.0em; color:#1f2937; }\n"
      ".aa-alloc-hint { font-size:0.84em; color:#4b5563; font-style:italic; }\n"
      ".aa-alloc-actions { display:flex; gap:6px; align-items:center; flex-wrap:wrap; }\n"
      ".aa-alloc-actions button { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.84em; font-weight:600; cursor:pointer; }\n"
      ".aa-alloc-actions button:hover { background:#eff6ff; border-color:#93c5fd; }\n"
      ".aa-alloc-actions button.active { background:#1d4ed8; border-color:#1e40af; color:#ffffff; font-weight:600; }\n"
      ".aa-band-lbl { font-size:0.82em; color:#334155; display:inline-flex; align-items:center; gap:4px; }\n"
      ".aa-alloc-select { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 6px; font-size:0.95em; }\n"
      ".aa-band-input { width:56px; padding:2px 4px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; }\n"
      ".aa-band { display:inline-block; padding:1px 7px; border-radius:10px; font-size:0.80em; font-weight:600; }\n"
      ".aa-band-ok { background:#dcfce7; color:#166534; border:1px solid #86efac; }\n"
      ".aa-band-over { background:#fef3c7; color:#92400e; border:1px solid #fcd34d; }\n"
      ".aa-band-under { background:#fee2e2; color:#991b1b; border:1px solid #fca5a5; }\n"
      ".aa-alloc-tbl, .aa-corr-tbl { width:100%; border-collapse:collapse; font-size:0.88em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".aa-alloc-tbl th, .aa-corr-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".aa-alloc-tbl td, .aa-corr-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".aa-alloc-tbl th.aa-num, .aa-alloc-tbl td.aa-num, .aa-corr-tbl th.aa-num, .aa-corr-tbl td.aa-num { text-align:right; white-space:nowrap; }\n"
      ".aa-alloc-macro { font-weight:600; background:#f8fafc; color:#0f172a; }\n"
      ".aa-has-kids { cursor:pointer; }\n"
      ".aa-has-kids:hover { background:#eff6ff; }\n"
      ".aa-alloc-child { color:#334155; }\n"
      ".aa-alloc-flex { color:#64748b; font-style:italic; }\n"
      ".aa-alloc-caret { display:inline-block; width:12px; color:#1d4ed8; font-weight:bold; }\n"
      ".aa-alloc-leaf-dot { display:inline-block; width:12px; color:#94a3b8; }\n"
      ".aa-sub-pct { font-size:0.86em; color:#64748b; }\n"
      ".aa-alloc-total td { font-weight:600; background:#f1f5f9; border-top:2px solid #cbd5e1; }\n"
      ".aa-badge { display:inline-block; margin-left:5px; padding:1px 5px; border-radius:3px; font-size:0.78em; vertical-align:middle; }\n"
      ".aa-badge-macro { background:#e0f2fe; color:#0369a1; border:1px solid #bae6fd; }\n"
      ".aa-badge-flex { background:#f1f5f9; color:#475569; border:1px solid #cbd5e1; }\n"
      ".aa-pos { color:#15803d; }\n"
      ".aa-neg { color:#b91c1c; }\n"
      ".aa-sim-input { width:84px; padding:2px 5px; border:1px solid #cbd5e1; border-radius:3px; text-align:right; }\n"
      ".aa-sim-panel { margin-top:10px; padding:10px 12px; background:#f8fafc; border:1px solid #cbd5e1; border-radius:5px; }\n"
      ".aa-sim-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:6px; }\n"
      ".aa-sim-title { font-weight:600; font-size:0.92em; color:#0f172a; }\n"
      ".aa-sim-summary { font-size:0.82em; color:#334155; margin-bottom:6px; }\n"
      ".aa-sim-tbl { width:100%; border-collapse:collapse; font-size:0.85em; background:#ffffff; border:1px solid #e2e8f0; }\n"
      ".aa-sim-tbl th { background:#f1f5f9; color:#334155; text-align:left; padding:5px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".aa-sim-tbl td { padding:4px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".aa-sim-tbl th.aa-num, .aa-sim-tbl td.aa-num { text-align:right; white-space:nowrap; }\n"
      ".aa-sim-macro td { font-weight:600; background:#f8fafc; }\n"
      ".aa-sim-sub td:first-child { padding-left:22px; color:#475569; }\n"
      ".aa-lt-grid { display:grid; grid-template-columns:repeat(auto-fit,minmax(250px,1fr)); gap:14px; }\n"
      ".aa-lt-box { background:#ffffff; border:1px solid #e2e8f0; border-radius:5px; padding:10px 12px; }\n"
      ".aa-lt-box-title { font-size:0.82em; font-weight:700; color:#334155; text-transform:uppercase; margin-bottom:8px; letter-spacing:0.02em; }\n"
      ".aa-lt-row { margin-bottom:8px; }\n"
      ".aa-lt-row:last-child { margin-bottom:0; }\n"
      ".aa-lt-row-hdr { display:flex; justify-content:space-between; font-size:0.83em; color:#0f172a; margin-bottom:3px; gap:6px; }\n"
      ".aa-lt-bar { position:relative; height:8px; background:#e2e8f0; border-radius:4px; overflow:visible; }\n"
      ".aa-lt-fill { position:absolute; left:0; top:0; height:8px; border-radius:4px; }\n"
      ".aa-lt-tgt { position:absolute; top:-2px; width:2px; height:12px; background:#0f172a; margin-left:-1px; border-radius:1px; }\n"
      ".aa-lt-foot { margin-top:10px; font-size:0.83em; color:#334155; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; padding:6px 10px; }\n"
      ".aa-rc-kpis { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:10px; }\n"
      ".aa-rc-kpi { flex:1 1 180px; background:#ffffff; border:1px solid #e2e8f0; border-radius:5px; padding:8px 10px; }\n"
      ".aa-rc-bar { display:inline-block; vertical-align:middle; width:56px; height:6px; background:#e2e8f0; border-radius:3px; margin-right:6px; overflow:hidden; }\n"
      ".aa-rc-bar > span { display:block; height:6px; border-radius:3px; }\n"
      "</style>\n"
      "<div class='aa-kpi-grid' id='" wid "-kpis' style='width:" width-css ";'>\n"
      "  <div class='aa-kpi-card'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Total Portfolio")) "</div>"
      "<div class='aa-kpi-val' id='" wid "-kpi-total'></div><div class='aa-kpi-sub' id='" wid "-kpi-total-sub'></div></div>\n"
      "  <div class='aa-kpi-card'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Out of Band")) "</div>"
      "<div class='aa-kpi-val' id='" wid "-kpi-oob'></div><div class='aa-kpi-sub' id='" wid "-kpi-oob-sub'></div></div>\n"
      "  <div class='aa-kpi-card'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Max Drift")) "</div>"
      "<div class='aa-kpi-val' id='" wid "-kpi-drift'></div><div class='aa-kpi-sub' id='" wid "-kpi-drift-sub'></div></div>\n"
      "  <div class='aa-kpi-card'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Allocation Status")) "</div>"
      "<div class='aa-kpi-val' id='" wid "-kpi-status'></div><div class='aa-kpi-sub' id='" wid "-kpi-status-sub'></div></div>\n"
      "</div>\n"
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
      "      <label class='aa-band-lbl'>" (gnc:html-string-sanitize (G_ "Next Contribution"))
      " <input type='number' class='aa-sim-input' id='" wid "-sim-cash' min='0' step='100' value='"
      (if (> (exact->inexact (or sim-cash 0.0)) 1e-6) (format #f "~,2f" (exact->inexact sim-cash)) "0")
      "' /></label>\n"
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
      "      </tr></tfoot>\n"
      "    </table>\n"
      "  </div>\n"
      "  <div class='aa-sim-panel' id='" wid "-sim-panel' style='display:none;'>\n"
      "    <div class='aa-sim-hdr'>\n"
      "      <span class='aa-sim-title'>" (gnc:html-string-sanitize (G_ "Next Contribution Simulator")) "</span>\n"
      "      <select id='" wid "-sim-strat' class='aa-alloc-select'>\n"
      "        <option value='waterfill-relative' selected='selected'>" (gnc:html-string-sanitize (G_ "Relative Drift (Recommended)")) "</option>\n"
      "        <option value='proportional'>" (gnc:html-string-sanitize (G_ "Proportional")) "</option>\n"
      "        <option value='waterfill-l2'>" (gnc:html-string-sanitize (G_ "Absolute pp")) "</option>\n"
      "      </select>\n"
      "    </div>\n"
      "    <div class='aa-sim-summary' id='" wid "-sim-summary'></div>\n"
      "    <div style='overflow-x:auto;'>\n"
      "      <table class='aa-sim-tbl' id='" wid "-sim-tbl'>\n"
      "        <thead><tr>"
      "<th>" (gnc:html-string-sanitize (G_ "Macro Class / Account")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Contribution")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "% of Cash")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Weight (Current -> New | Target)")) "</th>"
      "</tr></thead>\n"
      "        <tbody id='" wid "-sim-tbody'></tbody>\n"
      "      </table>\n"
      "    </div>\n"
      "  </div>\n"
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (make-brazil-lookthrough-widget lt-data width-css has-overrides?)
  (let* ((render-dim
          (lambda (title items color-fn)
            (string-append
             "<div class='aa-lt-box'>\n"
             "  <div class='aa-lt-box-title'>" (gnc:html-string-sanitize title) "</div>\n"
             (string-concatenate
              (map (lambda (it)
                     (let* ((lbl (assoc-ref it 'label))
                            (ap (assoc-ref it 'actualPct))
                            (tp (assoc-ref it 'targetPct))
                            (dp (assoc-ref it 'diffPp))
                            (fill-w (max 0.0 (min 100.0 ap)))
                            (tgt-x (max 0.0 (min 100.0 tp)))
                            (col (color-fn (assoc-ref it 'key)))
                            (dp-cls (cond ((> dp 1.0) " aa-pos")
                                          ((< dp -1.0) " aa-neg")
                                          (else ""))))
                       (string-append
                        "<div class='aa-lt-row'>\n"
                        "  <div class='aa-lt-row-hdr'>"
                        "<span><strong>" (gnc:html-string-sanitize lbl) "</strong></span>"
                        "<span>" (format #f "~,1f% / ~,1f%" ap tp)
                        " <span class='" dp-cls "'>(" (gnc:html-string-sanitize (format-signed-pct dp 1)) " pp)</span></span>"
                        "</div>\n"
                        "  <div class='aa-lt-bar'>"
                        (format #f "<span class='aa-lt-fill' style='width:~,2f%;background:~a;'></span>" fill-w col)
                        (format #f "<span class='aa-lt-tgt' style='left:~,2f%;'></span>" tgt-x)
                        "</div>\n"
                        "</div>\n")))
                   items))
             "</div>\n")))
         (br-act (or (assoc-ref lt-data 'brazilTotalActualPct) 0.0))
         (br-tgt (or (assoc-ref lt-data 'brazilTotalTargetPct) 0.0))
         (off-act (or (assoc-ref lt-data 'offshoreActualPct) 0.0))
         (off-tgt (or (assoc-ref lt-data 'offshoreTargetPct) 0.0)))
    (gnc:make-html-text
     (string-append
      "<div class='aa-alloc-card' id='aa-lookthrough-card' style='width:" width-css ";'>\n"
      "  <div class='aa-alloc-hdr'>\n"
      "    <span class='aa-alloc-title'>"
      (gnc:html-string-sanitize (G_ "Effective Exposure (Brazil Look-Through: Actual vs. Target)"))
      "</span>\n"
      "    <span class='aa-alloc-hint'>"
      (gnc:html-string-sanitize (G_ "Bar = Actual | Black marker = Target"))
      "</span>\n"
      "  </div>\n"
      "  <div class='aa-lt-grid'>\n"
      (render-dim (G_ "Currency") (or (assoc-ref lt-data 'currency) '())
                  (lambda (k) (case k ((brl) "#0284c7") ((usd) "#16a34a") (else "#7c3aed"))))
      (render-dim (G_ "Indexer") (or (assoc-ref lt-data 'indexer) '())
                  (lambda (k) (case k
                                ((cdi) "#0d9488")
                                ((ipca) "#2563eb")
                                ((pre) "#6366f1")
                                ((rv-br) "#d97706")
                                ((rf-usd) "#16a34a")
                                ((rv-ext) "#15803d")
                                (else "#a16207"))))
      (render-dim (G_ "Jurisdiction") (or (assoc-ref lt-data 'jurisdiction) '())
                  (lambda (k) (case k
                                ((br-local) "#0369a1")
                                ((br-b3-fx) "#d97706")
                                (else "#15803d"))))
      "  </div>\n"
      "  <div class='aa-lt-foot'>"
      (gnc:html-string-sanitize
       (format #f (G_ "Brazil Total (Local + B3 FX): Actual ~,1f% vs Target ~,1f%  |  Offshore / Self-Custody: Actual ~,1f% vs Target ~,1f%~a")
               br-act br-tgt off-act off-tgt
               (if has-overrides?
                   (G_ "  |  Overrides applied from FX & Risk Scenarios")
                   (G_ "  |  Tip: customize accounts in FX Attribution & Risk Scenarios"))))
      "</div>\n"
      "</div>\n"))))

(define (make-risk-contribution-widget rc-data width-css)
  (let* ((act (assoc-ref rc-data 'actual))
         (tgt (assoc-ref rc-data 'target))
         (rows (vector->list (or (assoc-ref rc-data 'rows) '#())))
         (n (length rows))
         (psd-adj? (assoc-ref rc-data 'psdAdjusted))
         (act-vol (* 100.0 (assoc-ref act 'annVol)))
         (tgt-vol (* 100.0 (assoc-ref tgt 'annVol)))
         (act-dr (assoc-ref act 'divRatio))
         (tgt-dr (assoc-ref tgt 'divRatio))
         (tgt-ben (assoc-ref tgt 'divBenefitPct))
         (top-name (assoc-ref tgt 'topDriverName))
         (top-rk (assoc-ref tgt 'topDriverRiskPct))
         (top-wt (assoc-ref tgt 'topDriverWeightPct))
         (tgt-bets (assoc-ref tgt 'effectiveBets))
         (rows-html
          (string-concatenate
           (map (lambda (r)
                  (let* ((nm (assoc-ref r 'name))
                         (vol (* 100.0 (assoc-ref r 'annVol)))
                         (wa (* 100.0 (assoc-ref r 'actualWeight)))
                         (ra (* 100.0 (assoc-ref r 'actualRiskContrib)))
                         (wt (* 100.0 (assoc-ref r 'targetWeight)))
                         (rt (* 100.0 (assoc-ref r 'targetRiskContrib)))
                         (rw (assoc-ref r 'riskToWeightTarget))
                         (conc? (and (>= rw 1.5) (>= rt 20.0)))
                         (bar-col (cond (conc? "#dc2626")
                                        ((>= rw 1.2) "#d97706")
                                        (else "#2563eb"))))
                    (string-append
                     "<tr>"
                     "<td><strong>" (gnc:html-string-sanitize nm) "</strong></td>"
                     "<td class='aa-num'>" (format #f "~,2f%" vol) "</td>"
                     "<td class='aa-num'>" (format #f "~,2f%" wa) "</td>"
                     "<td class='aa-num'>" (format #f "~,2f%" ra) "</td>"
                     "<td class='aa-num'>" (format #f "~,2f%" wt) "</td>"
                     "<td class='aa-num'>"
                     (format #f "<span class='aa-rc-bar'><span style='width:~,1f%;background:~a;'></span></span>~,2f%"
                             (max 0.0 (min 100.0 rt)) bar-col rt)
                     "</td>"
                     "<td class='aa-num'>"
                     (if (> wt 0.01)
                         (if conc?
                             (format #f "<span class='aa-band aa-band-under'>~,2fx</span>" rw)
                             (format #f "~,2fx" rw))
                         "—")
                     "</td>"
                     "</tr>\n")))
                rows))))
    (gnc:make-html-text
     (string-append
      "<div class='aa-alloc-card' id='aa-risk-contrib-card' style='width:" width-css ";'>\n"
      "  <div class='aa-alloc-hdr'>\n"
      "    <span class='aa-alloc-title'>" (gnc:html-string-sanitize (G_ "Risk Contribution: Current vs. Target")) "</span>\n"
      "    <span class='aa-alloc-hint'>"
      (gnc:html-string-sanitize
       (if psd-adj?
           (G_ "Variance share by macro class (covariance regularized for pairwise overlap)")
           (G_ "Variance share by macro class")))
      "</span>\n"
      "  </div>\n"
      "  <div class='aa-rc-kpis'>\n"
      "    <div class='aa-rc-kpi'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Portfolio Volatility (% p.a.)")) "</div>"
      "<div class='aa-kpi-val'>" (format #f "~,2f% / ~,2f%" act-vol tgt-vol) "</div>"
      "<div class='aa-kpi-sub'>" (gnc:html-string-sanitize (G_ "Actual / Target")) "</div></div>\n"
      "    <div class='aa-rc-kpi'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Diversification Ratio")) "</div>"
      "<div class='aa-kpi-val'>" (format #f "~,2fx / ~,2fx" act-dr tgt-dr) "</div>"
      "<div class='aa-kpi-sub'>" (gnc:html-string-sanitize (format #f (G_ "Target vol reduction: ~,1f%") tgt-ben)) "</div></div>\n"
      "    <div class='aa-rc-kpi'><div class='aa-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Top Target Risk Driver")) "</div>"
      "<div class='aa-kpi-val'>" (gnc:html-string-sanitize (format #f "~a (~,1f%)" top-name top-rk)) "</div>"
      "<div class='aa-kpi-sub'>" (gnc:html-string-sanitize (format #f (G_ "From ~,1f% weight | Effective bets: ~,1f / ~a") top-wt tgt-bets n)) "</div></div>\n"
      "  </div>\n"
      "  <div style='overflow-x:auto;'>\n"
      "    <table class='aa-corr-tbl' id='aa-risk-tbl'>\n"
      "      <thead><tr>"
      "<th>" (gnc:html-string-sanitize (G_ "Macro Class")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Vol (% p.a.)")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Actual Weight")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Actual Risk %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Target Weight")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Target Risk %")) "</th>"
      "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Risk / Weight (Target)")) "</th>"
      "</tr></thead>\n"
      "      <tbody>\n" rows-html "      </tbody>\n"
      "    </table>\n"
      "  </div>\n"
      "</div>\n"))))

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
         (parent-groups-vec (or (assoc-ref opt-result 'allParentGroups) #()))
         (parent-groups-list (vector->list parent-groups-vec))
         (hidden-macros (parse-hidden-chart-macros hidden-chart-macros-str))
         (payload
          `((reportId . ,(if (integer? report-id) report-id #f))
            (macroOptionSection . ,pagename-macro-classes)
            (macroOptionName . ,optname-macro-classes)
            (hiddenChartOptionSection . "Optimization")
            (hiddenChartOptionName . "Hidden Chart Macro Classes")
            (hiddenChartMacros . ,(list->vector hidden-macros))
            (selectedFrontierOptionSection . "Optimization")
            (selectedFrontierOptionName . "Selected Frontier Point")
            (macroSpecs . ,(list->vector
                            (map (lambda (m)
                                   `((name . ,(list-ref m 0))
                                     (targetPct . ,(or (list-ref m 1) #f))
                                     (optMin . ,(or (list-ref m 2) #f))
                                     (optMax . ,(or (list-ref m 3) #f))
                                     (parent . ,(or (list-ref m 4) #f))))
                                 (or macro-specs '()))))
            (parentGroups . ,parent-groups-vec)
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
                       (errMinGtMax . ,(G_ "Min % cannot exceed Max % for a macro class or parent group."))
                       (errChildMinGtGroupMax . ,(G_ "Children Min % sum exceeds Parent Max %."))
                       (errChildMaxLtGroupMin . ,(G_ "Children Max % sum is below Parent Min %."))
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
          (let* ((name->idx (make-hash-table))
                 (spec-parent (make-hash-table))
                 (gname->pair (make-hash-table))
                 (emitted-leaf (make-hash-table))
                 (emitted-grp (make-hash-table))
                 (out '()))
            (do ((i 0 (1+ i))) ((>= i (vector-length names-vec)))
              (hash-set! name->idx (vector-ref names-vec i) i))
            (for-each (lambda (ms)
                        (hash-set! spec-parent (list-ref ms 0) (list-ref ms 4)))
                      (or macro-specs '()))
            (for-each (lambda (g gi)
                        (hash-set! gname->pair (assoc-ref g 'name) (cons gi g)))
                      parent-groups-list
                      (iota (length parent-groups-list)))
            (define (emit-leaf idx depth)
              (unless (hash-ref emitted-leaf idx)
                (hash-set! emitted-leaf idx #t)
                (let* ((mname (vector-ref names-vec idx))
                       (lo-pct (* 100.0 (vector-ref min-w-vec idx)))
                       (hi-pct (* 100.0 (vector-ref max-w-vec idx)))
                       (pad-px (+ 4 (* depth 16))))
                  (set! out
                    (cons
                     (string-append
                      "<tr>"
                      "<td class='aa-b-name' style='padding-left:" (number->string pad-px) "px;'>"
                      (if (> depth 0) "&#8627; " "")
                      (gnc:html-string-sanitize mname) "</td>"
                      "<td class='aa-b-cell'><input type='number' class='aa-bound-input' data-bound='min' data-idx='"
                      (number->string idx) "' min='0' max='100' step='1' value='"
                      (format #f "~,1f" lo-pct) "' /></td>"
                      "<td class='aa-b-cell'><input type='number' class='aa-bound-input' data-bound='max' data-idx='"
                      (number->string idx) "' min='0' max='100' step='1' value='"
                      (format #f "~,1f" hi-pct) "' /></td>"
                      "</tr>\n")
                     out)))))
            (define (emit-group g gi depth)
              (unless (hash-ref emitted-grp gi)
                (hash-set! emitted-grp gi #t)
                (let* ((gname (assoc-ref g 'name))
                       (ex-min (assoc-ref g 'explicitMin))
                       (ex-max (assoc-ref g 'explicitMax))
                       (min-str (if (number? ex-min) (format #f "~,1f" ex-min) ""))
                       (max-str (if (number? ex-max) (format #f "~,1f" ex-max) ""))
                       (pad-px (+ 4 (* depth 16)))
                       (child-groups
                        (filter (lambda (gp) (equal? (assoc-ref (cdr gp) 'parent) gname))
                                (map cons (iota (length parent-groups-list)) parent-groups-list)))
                       (g-indices (vector->list (assoc-ref g 'indices)))
                       (direct-leaves
                        (filter (lambda (li)
                                  (let ((lname (vector-ref names-vec li)))
                                    (or (equal? (hash-ref spec-parent lname) gname)
                                        (equal? lname (format #f (G_ "~a (Direct)") gname)))))
                                g-indices)))
                  (set! out
                    (cons
                     (string-append
                      "<tr class='aa-b-group'>"
                      "<td class='aa-b-name' style='padding-left:" (number->string pad-px) "px;'>"
                      (if (> depth 0) "&#8627; " "")
                      (gnc:html-string-sanitize gname)
                      " <span class='aa-badge aa-badge-macro'>" (gnc:html-string-sanitize (G_ "Group")) "</span></td>"
                      "<td class='aa-b-cell'><input type='number' class='aa-bound-input aa-gbound-input' data-group-bound='min' data-gidx='"
                      (number->string gi) "' min='0' max='100' step='1' placeholder='—' value='"
                      min-str "' /></td>"
                      "<td class='aa-b-cell'><input type='number' class='aa-bound-input aa-gbound-input' data-group-bound='max' data-gidx='"
                      (number->string gi) "' min='0' max='100' step='1' placeholder='—' value='"
                      max-str "' /></td>"
                      "</tr>\n")
                     out))
                  (for-each (lambda (cgp) (emit-group (cdr cgp) (car cgp) (+ depth 1))) child-groups)
                  (for-each (lambda (li) (emit-leaf li (+ depth 1))) direct-leaves)
                  (for-each (lambda (li) (emit-leaf li (+ depth 1))) g-indices))))
            (for-each (lambda (g gi)
                        (let ((pname (assoc-ref g 'parent)))
                          (when (or (not pname) (not (hash-ref gname->pair pname)))
                            (emit-group g gi 0))))
                      parent-groups-list
                      (iota (length parent-groups-list)))
            (do ((i 0 (1+ i))) ((>= i (vector-length names-vec)))
              (emit-leaf i 0))
            (string-concatenate (reverse out))))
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
           "function projectTreeSimplex(v, lo, hi, groups) {\n"
           "  var grps = groups || [], k = v.length;\n"
           "  if (!grps.length || k <= 0) return projectCappedSimplex(v, lo, hi);\n"
           "  function maxViol(w) {\n"
           "    var vs = 0.0, vb = 0.0;\n"
           "    for (var i = 0; i < k; i++) { vs += w[i]; vb = Math.max(vb, lo[i] - w[i], w[i] - hi[i]); }\n"
           "    var vm = Math.max(Math.abs(vs - 1.0), vb);\n"
           "    for (var gi = 0; gi < grps.length; gi++) {\n"
           "      var g = grps[gi], gs = 0.0;\n"
           "      for (var p = 0; p < g.indices.length; p++) gs += w[g.indices[p]];\n"
           "      vm = Math.max(vm, g.minWeight - gs, gs - g.maxWeight);\n"
           "    }\n"
           "    return vm;\n"
           "  }\n"
           "  function projSlab(y, idxs, gLo, gHi) {\n"
           "    var out = y.slice(0), gs = 0.0, m = idxs.length;\n"
           "    for (var p = 0; p < m; p++) gs += y[idxs[p]];\n"
           "    if (m > 0 && (gs < gLo || gs > gHi)) {\n"
           "      var delta = (clampVal(gs, gLo, gHi) - gs) / m;\n"
           "      for (var p = 0; p < m; p++) out[idxs[p]] += delta;\n"
           "    }\n"
           "    return out;\n"
           "  }\n"
           "  var p0 = new Array(k), pgs = new Array(grps.length), x = v.slice(0);\n"
           "  for (var i = 0; i < k; i++) p0[i] = 0.0;\n"
           "  for (var gi = 0; gi < grps.length; gi++) { pgs[gi] = new Array(k); for (var i = 0; i < k; i++) pgs[gi][i] = 0.0; }\n"
           "  var bestX = projectCappedSimplex(v, lo, hi), bestV = 1e30;\n"
           "  for (var cyc = 0; cyc < 150; cyc++) {\n"
           "    var xPrev = x.slice(0);\n"
           "    var y0 = vecAddScaled(x, 1.0, p0);\n"
           "    var x0 = projectCappedSimplex(y0, lo, hi);\n"
           "    p0 = vecAddScaled(y0, -1.0, x0);\n"
           "    x = x0;\n"
           "    for (var gi = 0; gi < grps.length; gi++) {\n"
           "      var g = grps[gi], yg = vecAddScaled(x, 1.0, pgs[gi]);\n"
           "      var xg = projSlab(yg, g.indices, g.minWeight, g.maxWeight);\n"
           "      pgs[gi] = vecAddScaled(yg, -1.0, xg);\n"
           "      x = xg;\n"
           "    }\n"
           "    var c0 = projectCappedSimplex(x, lo, hi);\n"
           "    var vx = maxViol(x), vc0 = maxViol(c0), ch = vc0 <= vx + 1e-10 ? c0 : x, vl = Math.min(vx, vc0);\n"
           "    if (vl < bestV) { bestV = vl; bestX = ch; }\n"
           "    if (vl < 1e-8 && vecLinfDiff(x, xPrev) < 1e-9) break;\n"
           "  }\n"
           "  return bestX;\n"
           "}\n"
           "function buildGroupState(w, grps) {\n"
           "  var k = w.length, list = grps || [], mG = list.length;\n"
           "  var gLo = new Array(mG), gHi = new Array(mG), gSum = new Array(mG), memOf = new Array(k);\n"
           "  for (var i = 0; i < k; i++) memOf[i] = [];\n"
           "  for (var gi = 0; gi < mG; gi++) {\n"
           "    var g = list[gi], s = 0.0;\n"
           "    gLo[gi] = g.minWeight; gHi[gi] = g.maxWeight;\n"
           "    for (var p = 0; p < g.indices.length; p++) { var idx = g.indices[p]; s += w[idx]; memOf[idx].push(gi); }\n"
           "    gSum[gi] = s;\n"
           "  }\n"
           "  return { mG: mG, gLo: gLo, gHi: gHi, gSum: gSum, memOf: memOf };\n"
           "}\n"
           "function pairTransferCap(i, j, dBox, gs) {\n"
           "  if (!gs || gs.mG === 0) return dBox;\n"
           "  var cap = dBox, gi = gs.memOf[i], gj = gs.memOf[j];\n"
           "  for (var p = 0; p < gi.length; p++) { var g = gi[p]; if (gj.indexOf(g) < 0) cap = Math.min(cap, gs.gHi[g] - gs.gSum[g]); }\n"
           "  for (var p = 0; p < gj.length; p++) { var g = gj[p]; if (gi.indexOf(g) < 0) cap = Math.min(cap, gs.gSum[g] - gs.gLo[g]); }\n"
           "  return Math.max(0.0, cap);\n"
           "}\n"
           "function applyPairGroupDelta(i, j, d, gs) {\n"
           "  if (!gs || gs.mG === 0) return;\n"
           "  var gi = gs.memOf[i], gj = gs.memOf[j];\n"
           "  for (var p = 0; p < gi.length; p++) { var g = gi[p]; if (gj.indexOf(g) < 0) gs.gSum[g] += d; }\n"
           "  for (var p = 0; p < gj.length; p++) { var g = gj[p]; if (gi.indexOf(g) < 0) gs.gSum[g] -= d; }\n"
           "}\n"
           "function uniformW(k) { var w = new Array(k); for (var i = 0; i < k; i++) w[i] = 1.0 / k; return w; }\n"
           "function covDiagMin(m) { var mn = null; for (var i = 0; i < m.length; i++) { var d = Math.max(1e-12, m[i][i]); if (mn === null || d < mn) mn = d; } return Math.max(1e-12, mn || 1e-12); }\n"
           "function maximizeLinearBox(mu, lo, hi, grps) {\n"
           "  var k = mu.length;\n"
           "  if (!grps || !grps.length) {\n"
           "    var w = new Array(k), rem = 1.0, idxs = new Array(k);\n"
           "    for (var i = 0; i < k; i++) { w[i] = lo[i]; rem -= lo[i]; idxs[i] = i; }\n"
           "    idxs.sort(function(a, b) { return mu[b] - mu[a]; });\n"
           "    rem = Math.max(0.0, rem);\n"
           "    for (var m = 0; m < k && rem > 1e-15; m++) {\n"
           "      var idx = idxs[m], cap = Math.max(0.0, hi[idx] - w[idx]), add = Math.min(rem, cap);\n"
           "      w[idx] += add; rem -= add;\n"
           "    }\n"
           "    return projectCappedSimplex(w, lo, hi);\n"
           "  }\n"
           "  var w = projectTreeSimplex(uniformW(k), lo, hi, grps), gs = buildGroupState(w, grps);\n"
           "  for (var it = 0; it < 20 * k * k; it++) {\n"
           "    var bi = -1, bj = -1, bd = 0.0, bgain = 1e-13;\n"
           "    for (var i = 0; i < k; i++) {\n"
           "      var hiR = hi[i] - w[i]; if (hiR <= 1e-12) continue;\n"
           "      for (var j = 0; j < k; j++) {\n"
           "        if (i === j || mu[i] - mu[j] <= 1e-12) continue;\n"
           "        var d = pairTransferCap(i, j, Math.min(hiR, w[j] - lo[j]), gs);\n"
           "        var g = d * (mu[i] - mu[j]);\n"
           "        if (d > 1e-12 && g > bgain) { bgain = g; bi = i; bj = j; bd = d; }\n"
           "      }\n"
           "    }\n"
           "    if (bi < 0) break;\n"
           "    w[bi] += bd; w[bj] -= bd; applyPairGroupDelta(bi, bj, bd, gs);\n"
           "  }\n"
           "  return projectTreeSimplex(w, lo, hi, grps);\n"
           "}\n"
           "function smoMinimizeQP(mu, covRaw, gamma, lo, hi, grps) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length, hasGrps = !!(grps && grps.length);\n"
           "  if (k <= 1) return uniformW(k);\n"
           "  var w = projectTreeSimplex(uniformW(k), lo, hi, grps), gs = buildGroupState(w, grps), g = new Array(k);\n"
           "  function refreshGrad() {\n"
           "    var sw = matVecMul(cov, w);\n"
           "    for (var i = 0; i < k; i++) g[i] = sw[i] - gamma * mu[i];\n"
           "  }\n"
           "  var tol = 1e-13 * Math.max(1.0, matTrace(cov), Math.abs(gamma) * vecL2(mu));\n"
           "  refreshGrad();\n"
           "  for (var it = 0; it < 3000; it++) {\n"
           "    if (it > 0 && (it % 250) === 0) refreshGrad();\n"
           "    if (!hasGrps) {\n"
           "      var bi = -1, bj = -1, minG = 1e30, maxG = -1e30;\n"
           "      for (var i = 0; i < k; i++) {\n"
           "        if (w[i] < hi[i] - 1e-12 && g[i] < minG) { minG = g[i]; bi = i; }\n"
           "        if (w[i] > lo[i] + 1e-12 && g[i] > maxG) { maxG = g[i]; bj = i; }\n"
           "      }\n"
           "      if (bi < 0 || bj < 0 || bi === bj || (maxG - minG) <= tol) break;\n"
           "      var denom = Math.max(1e-18, cov[bi][bi] + cov[bj][bj] - 2.0 * cov[bi][bj]);\n"
           "      var dMax = Math.min(hi[bi] - w[bi], w[bj] - lo[bj]);\n"
           "      var d = clampVal((maxG - minG) / denom, 0.0, dMax);\n"
           "      if (d <= 1e-15) break;\n"
           "      w[bi] += d; w[bj] -= d;\n"
           "      for (var m = 0; m < k; m++) g[m] += d * (cov[m][bi] - cov[m][bj]);\n"
           "    } else {\n"
           "      var bi = -1, bj = -1, bd = 0.0, bgain = 0.0;\n"
           "      for (var i = 0; i < k; i++) {\n"
           "        var hiR = hi[i] - w[i]; if (hiR <= 1e-12) continue;\n"
           "        for (var j = 0; j < k; j++) {\n"
           "          var gd = g[j] - g[i]; if (i === j || gd <= tol) continue;\n"
           "          var dMax = pairTransferCap(i, j, Math.min(hiR, w[j] - lo[j]), gs);\n"
           "          if (dMax <= 1e-12) continue;\n"
           "          var denom = Math.max(1e-18, cov[i][i] + cov[j][j] - 2.0 * cov[i][j]);\n"
           "          var d = clampVal(gd / denom, 0.0, dMax), gain = d * gd - 0.5 * d * d * denom;\n"
           "          if (d > 1e-15 && gain > bgain) { bgain = gain; bi = i; bj = j; bd = d; }\n"
           "        }\n"
           "      }\n"
           "      if (bi < 0 || bd <= 1e-15) break;\n"
           "      w[bi] += bd; w[bj] -= bd; applyPairGroupDelta(bi, bj, bd, gs);\n"
           "      for (var m = 0; m < k; m++) g[m] += bd * (cov[m][bi] - cov[m][bj]);\n"
           "    }\n"
           "  }\n"
           "  return projectTreeSimplex(w, lo, hi, grps);\n"
           "}\n"
           "function optMinVariance(covRaw, lo, hi, grps) {\n"
           "  var k = covRaw.length, z = new Array(k); for (var i = 0; i < k; i++) z[i] = 0.0;\n"
           "  return smoMinimizeQP(z, covRaw, 0.0, lo, hi, grps);\n"
           "}\n"
           "function optGamma(mu, covRaw, gamma, lo, hi, grps) {\n"
           "  return smoMinimizeQP(mu, covRaw, gamma, lo, hi, grps);\n"
           "}\n"
           "function optRatioMax(a, covRaw, lo, hi, grps) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  function evalR(w) { return vecDot(a, w) / Math.sqrt(Math.max(1e-18, quadForm(cov, w))); }\n"
           "  function negGrad(w) {\n"
           "    var sw = matVecMul(cov, w), e = vecDot(a, w), v = Math.max(1e-18, vecDot(w, sw)), s = Math.sqrt(v), v32 = v * s;\n"
           "    var g = new Array(k);\n"
           "    for (var i = 0; i < k; i++) g[i] = -(v * a[i] - e * sw[i]) / v32;\n"
           "    return { f: -e / s, grad: g };\n"
           "  }\n"
           "  function runFrom(w0) {\n"
           "    var w = projectTreeSimplex(w0, lo, hi, grps), alpha = 0.5;\n"
           "    for (var it = 0; it < 800; it++) {\n"
           "      var res = negGrad(w), f = res.f, grad = res.grad, gn = vecL2(grad);\n"
           "      if (gn < 1e-15) break;\n"
           "      var dir = new Array(k); for (var i = 0; i < k; i++) dir[i] = grad[i] / gn;\n"
           "      var aStep = alpha, accepted = false;\n"
           "      for (var bt = 0; bt < 35; bt++) {\n"
           "        var cand = projectTreeSimplex(vecAddScaled(w, -aStep, dir), lo, hi, grps);\n"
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
           "  var wMV = optMinVariance(cov, lo, hi, grps), mx = Math.max(1e-12, vecL2(a)), sc = new Array(k);\n"
           "  for (var i = 0; i < k; i++) sc[i] = 1000.0 * a[i] / mx;\n"
           "  var cands = [projectTreeSimplex(sc, lo, hi, grps), projectTreeSimplex(uniformW(k), lo, hi, grps), wMV];\n"
           "  for (var i = 0; i < k; i++) { var u = new Array(k); for (var j = 0; j < k; j++) u[j] = (i === j) ? 1000.0 : 0.0; cands.push(projectTreeSimplex(u, lo, hi, grps)); }\n"
           "  var pos = []; for (var i = 0; i < cands.length; i++) if (vecDot(a, cands[i]) > 1e-12) pos.push(cands[i]);\n"
           "  var starts = pos.length ? pos : cands, best = cands[0], bestR = evalR(best);\n"
           "  var allCands = cands.slice(0);\n"
           "  for (var i = 0; i < Math.min(4, starts.length); i++) allCands.push(runFrom(starts[i]));\n"
           "  for (var i = 0; i < allCands.length; i++) { var r = evalR(allCands[i]); if (r > bestR) { bestR = r; best = allCands[i]; } }\n"
           "  return best;\n"
           "}\n"
           "function optMaxSharpe(mu, rf, covRaw, lo, hi, grps) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length;\n"
           "  if (k <= 1) return uniformW(k);\n"
           "  var exc = new Array(k); for (var i = 0; i < k; i++) exc[i] = mu[i] - rf;\n"
           "  var wRatio = optRatioMax(exc, cov, lo, hi, grps);\n"
           "  var wMaxRet = maximizeLinearBox(mu, lo, hi, grps);\n"
           "  function evalSh(w) { return (vecDot(w, mu) - rf) / Math.sqrt(Math.max(1e-18, quadForm(cov, w))); }\n"
           "  if (vecDot(wMaxRet, mu) - rf <= 1e-12) return wRatio;\n"
           "  var eRat = vecDot(wRatio, mu) - rf;\n"
           "  var w = (eRat > 1e-12 && evalSh(wRatio) > evalSh(wMaxRet)) ? wRatio : wMaxRet;\n"
           "  for (var it = 0; it < 25; it++) {\n"
           "    var e = vecDot(w, mu) - rf, v = Math.max(1e-18, quadForm(cov, w));\n"
           "    if (e <= 1e-12) break;\n"
           "    var wNext = smoMinimizeQP(mu, cov, v / e, lo, hi, grps);\n"
           "    if (vecLinfDiff(wNext, w) < 1e-10) { w = wNext; break; }\n"
           "    w = wNext;\n"
           "  }\n"
           "  var best = wRatio;\n"
           "  if (evalSh(wMaxRet) > evalSh(best)) best = wMaxRet;\n"
           "  if (evalSh(w) > evalSh(best)) best = w;\n"
           "  return best;\n"
           "}\n"
           "function optMaxDiv(covRaw, lo, hi, grps) {\n"
           "  var cov = regularizeCov(covRaw), k = cov.length, vols = new Array(k);\n"
           "  for (var i = 0; i < k; i++) vols[i] = Math.sqrt(Math.max(1e-14, cov[i][i]));\n"
           "  return optRatioMax(vols, cov, lo, hi, grps);\n"
           "}\n"
           "function optRiskParity(covRaw, lo, hi, grps) {\n"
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
           "  if (inB && grps && grps.length) {\n"
           "    for (var gi = 0; gi < grps.length; gi++) {\n"
           "      var gs = 0.0; for (var p = 0; p < grps[gi].indices.length; p++) gs += wErc[grps[gi].indices[p]];\n"
           "      if (gs < grps[gi].minWeight - 1e-9 || gs > grps[gi].maxWeight + 1e-9) { inB = false; break; }\n"
           "    }\n"
           "  }\n"
           "  if (inB) return projectTreeSimplex(wErc, lo, hi, grps);\n"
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
           "  var w = projectTreeSimplex(wErc, lo, hi, grps), alpha = 0.25;\n"
           "  for (var it = 0; it < 500; it++) {\n"
           "    var res = rcGrad(w), f = res.f, grad = res.grad, gn = vecL2(grad);\n"
           "    if (gn < 1e-15) break;\n"
           "    var dir = new Array(k); for (var i = 0; i < k; i++) dir[i] = grad[i] / gn;\n"
           "    var aStep = alpha, accepted = false;\n"
           "    for (var bt = 0; bt < 35; bt++) {\n"
           "      var cand = projectTreeSimplex(vecAddScaled(w, -aStep, dir), lo, hi, grps);\n"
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
           "function optHRP(covRaw, lo, hi, grps) {\n"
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
           "  return (grps && grps.length) ? projectTreeSimplex(weights, lo, hi, grps) : weights;\n"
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
           "function computeFrontierJS(mu, covRaw, lo, hi, P, rfP, wSharpeOpt, grps) {\n"
           "  var cov = regularizeCov(covRaw);\n"
           "  var wMin = optMinVariance(cov, lo, hi, grps), mMin = metricsFor(wMin, mu, rfP, cov, P);\n"
           "  var wMax = maximizeLinearBox(mu, lo, hi, grps), mMax = metricsFor(wMax, mu, rfP, cov, P);\n"
           "  var spread = vecDot(wMax, mu) - vecDot(wMin, mu);\n"
           "  if (spread <= 1e-10) return [{ annVol: mMin.annVol, annReturn: mMin.annReturn, sharpe: mMin.sharpe, weights: mMin.weights }];\n"
           "  var varMin = Math.max(1e-14, quadForm(cov, wMin)), varMax = Math.max(varMin, quadForm(cov, wMax));\n"
           "  var gLo = 0.01 * varMin / spread, gHi = 50.0 * Math.max(varMax, 10.0 * varMin) / spread;\n"
           "  var numGrid = 24, logR = gLo > 0.0 ? Math.log(gHi / gLo) : 0.0;\n"
           "  var wSh = wSharpeOpt || optMaxSharpe(mu, rfP, cov, lo, hi, grps), mSh = metricsFor(wSh, mu, rfP, cov, P);\n"
           "  var shExc = vecDot(wSh, mu) - rfP;\n"
           "  var plist = [{ g: 0.0, keep: true, m: mMin }];\n"
           "  if (shExc > 1e-12) plist.push({ g: Math.max(1e-18, quadForm(cov, wSh)) / shExc, keep: true, m: mSh });\n"
           "  for (var k = 0; k < numGrid; k++) {\n"
           "    var gk = gLo * Math.exp(logR * (k / (numGrid - 1)));\n"
           "    plist.push({ g: gk, keep: false, m: metricsFor(smoMinimizeQP(mu, cov, gk, lo, hi, grps), mu, rfP, cov, P) });\n"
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
           "    var nEntry = { g: bestG, keep: false, m: metricsFor(smoMinimizeQP(mu, cov, bestG, lo, hi, grps), mu, rfP, cov, P) };\n"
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
           "    } else if (st && st.key === 'brazil-tail-hedge') {\n"
           "      datasets.push({ label: st.label, data: [pt(st.annVol, st.annReturn, st)], showLine: false, backgroundColor: '#0f766e', borderColor: '#115e59', borderWidth: 3, pointStyle: 'triangle', pointRadius: 8, pointHoverRadius: 10 });\n"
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
           "var parentGroups = D.parentGroups || [];\n"
           "function readBounds() {\n"
           "  var card = document.getElementById(wid + '-card');\n"
           "  var lo = new Array(n), hi = new Array(n);\n"
           "  var minInputs = card.querySelectorAll(\"[data-bound='min']\");\n"
           "  var maxInputs = card.querySelectorAll(\"[data-bound='max']\");\n"
           "  for (var i = 0; i < minInputs.length; i++) {\n"
           "    var idx = parseInt(minInputs[i].getAttribute('data-idx'), 10);\n"
           "    if (!isNaN(idx) && idx >= 0 && idx < n) lo[idx] = parseFloat(minInputs[i].value);\n"
           "  }\n"
           "  for (var i = 0; i < maxInputs.length; i++) {\n"
           "    var idx = parseInt(maxInputs[i].getAttribute('data-idx'), 10);\n"
           "    if (!isNaN(idx) && idx >= 0 && idx < n) hi[idx] = parseFloat(maxInputs[i].value);\n"
           "  }\n"
           "  var gLo = new Array(parentGroups.length), gHi = new Array(parentGroups.length);\n"
           "  var gMinInputs = card.querySelectorAll(\"[data-group-bound='min']\");\n"
           "  var gMaxInputs = card.querySelectorAll(\"[data-group-bound='max']\");\n"
           "  for (var i = 0; i < gMinInputs.length; i++) {\n"
           "    var gi = parseInt(gMinInputs[i].getAttribute('data-gidx'), 10);\n"
           "    if (!isNaN(gi) && gi >= 0 && gi < parentGroups.length) {\n"
           "      var sv = String(gMinInputs[i].value || '').trim();\n"
           "      gLo[gi] = sv === '' ? null : parseFloat(sv);\n"
           "    }\n"
           "  }\n"
           "  for (var i = 0; i < gMaxInputs.length; i++) {\n"
           "    var gi = parseInt(gMaxInputs[i].getAttribute('data-gidx'), 10);\n"
           "    if (!isNaN(gi) && gi >= 0 && gi < parentGroups.length) {\n"
           "      var sv = String(gMaxInputs[i].value || '').trim();\n"
           "      gHi[gi] = sv === '' ? null : parseFloat(sv);\n"
           "    }\n"
           "  }\n"
           "  return { loPct: lo, hiPct: hi, gLoPct: gLo, gHiPct: gHi };\n"
           "}\n"
           "function buildActiveGroups(gLoPct, gHiPct) {\n"
           "  var out = [];\n"
           "  for (var gi = 0; gi < parentGroups.length; gi++) {\n"
           "    var pg = parentGroups[gi], minV = gLoPct ? gLoPct[gi] : null, maxV = gHiPct ? gHiPct[gi] : null;\n"
           "    if ((minV !== null && !isNaN(minV)) || (maxV !== null && !isNaN(maxV))) {\n"
           "      out.push({\n"
           "        indices: pg.indices,\n"
           "        minWeight: (minV !== null && !isNaN(minV)) ? (minV / 100.0) : 0.0,\n"
           "        maxWeight: (maxV !== null && !isNaN(maxV)) ? (maxV / 100.0) : 1.0\n"
           "      });\n"
           "    }\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function validateBounds(loPct, hiPct, gLoPct, gHiPct) {\n"
           "  var sumLo = 0.0, sumHi = 0.0;\n"
           "  for (var i = 0; i < n; i++) {\n"
           "    if (isNaN(loPct[i]) || isNaN(hiPct[i]) || loPct[i] < 0 || hiPct[i] > 100) return { ok: false, msg: D.labels.errRange };\n"
           "    if (loPct[i] > hiPct[i] + 1e-6) return { ok: false, msg: D.labels.errMinGtMax };\n"
           "    sumLo += loPct[i]; sumHi += hiPct[i];\n"
           "  }\n"
           "  if (sumLo > 100.01) return { ok: false, msg: D.labels.errSumMin };\n"
           "  if (sumHi < 99.99) return { ok: false, msg: D.labels.errSumMax };\n"
           "  for (var gi = 0; gi < parentGroups.length; gi++) {\n"
           "    var pg = parentGroups[gi], gmin = gLoPct ? gLoPct[gi] : null, gmax = gHiPct ? gHiPct[gi] : null;\n"
           "    if (gmin !== null && (isNaN(gmin) || gmin < 0 || gmin > 100)) return { ok: false, msg: D.labels.errRange };\n"
           "    if (gmax !== null && (isNaN(gmax) || gmax < 0 || gmax > 100)) return { ok: false, msg: D.labels.errRange };\n"
           "    if (gmin !== null && gmax !== null && gmin > gmax + 1e-6) return { ok: false, msg: D.labels.errMinGtMax };\n"
           "    var cLo = 0.0, cHi = 0.0;\n"
           "    for (var p = 0; p < pg.indices.length; p++) { var li = pg.indices[p]; cLo += loPct[li]; cHi += hiPct[li]; }\n"
           "    if (gmax !== null && cLo > gmax + 0.01) return { ok: false, msg: D.labels.errChildMinGtGroupMax || D.labels.errMinGtMax };\n"
           "    if (gmin !== null && cHi < gmin - 0.01) return { ok: false, msg: D.labels.errChildMaxLtGroupMin || D.labels.errMinGtMax };\n"
           "  }\n"
           "  return { ok: true, msg: D.labels.sumLabel + ': ' + sumLo.toFixed(1) + '% / ' + sumHi.toFixed(1) + '%' };\n"
           "}\n"
           "function showStatus() {\n"
           "  var b = readBounds(), v = validateBounds(b.loPct, b.hiPct, b.gLoPct, b.gHiPct);\n"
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
           "function serializeMacroSpecs(loPct, hiPct, gLoPct, gHiPct) {\n"
           "  if (!D.macroSpecs || !D.macroSpecs.length) return null;\n"
           "  var idxByName = {}, gByName = {};\n"
           "  for (var i = 0; i < D.names.length; i++) idxByName[D.names[i]] = i;\n"
           "  for (var gi = 0; gi < parentGroups.length; gi++) gByName[parentGroups[gi].name] = gi;\n"
           "  var tokens = [];\n"
           "  for (var j = 0; j < D.macroSpecs.length; j++) {\n"
           "    var ms = D.macroSpecs[j];\n"
           "    var idx = idxByName.hasOwnProperty(ms.name) ? idxByName[ms.name] : -1;\n"
           "    var gidx = gByName.hasOwnProperty(ms.name) ? gByName[ms.name] : -1;\n"
           "    var minV = idx >= 0 ? loPct[idx] : (gidx >= 0 && gLoPct ? gLoPct[gidx] : ms.optMin);\n"
           "    var maxV = idx >= 0 ? hiPct[idx] : (gidx >= 0 && gHiPct ? gHiPct[gidx] : ms.optMax);\n"
           "    var minOk = typeof minV === 'number' && !isNaN(minV) && minV >= 0 && minV <= 100;\n"
           "    var maxOk = typeof maxV === 'number' && !isNaN(maxV) && maxV >= 0 && maxV <= 100;\n"
           "    var hasPar = typeof ms.parent === 'string' && ms.parent.length > 0;\n"
           "    var tgtStr = (typeof ms.targetPct === 'number' && !isNaN(ms.targetPct) && ms.targetPct >= 0) ? Number(ms.targetPct).toFixed(2) : '';\n"
           "    var rhs = (minOk || maxOk || hasPar) ? (tgtStr + '|' + (minOk ? minV.toFixed(1) : '') + '|' + (maxOk ? maxV.toFixed(1) : '') + (hasPar ? ('|' + escapeMacroToken(ms.parent)) : '')) : tgtStr;\n"
           "    tokens.push(escapeMacroToken(ms.name) + '=' + rhs);\n"
           "  }\n"
           "  return tokens.join(';');\n"
           "}\n"
           "function syncMacroBounds() {\n"
           "  var b = showStatus(); if (!b) return;\n"
           "  var serialized = serializeMacroSpecs(b.loPct, b.hiPct, b.gLoPct, b.gHiPct);\n"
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
           "  var grps = buildActiveGroups(b.gLoPct, b.gHiPct);\n"
           "  var mu = D.muPeriod, rf = D.rfPeriod, cov = D.covMatrix, P = D.periodsPerYear;\n"
           "  var wrap = function(orig, w) { var m = metricsFor(w, mu, rf, cov, P); m.key = orig.key; m.label = orig.label; return m; };\n"
           "  var strats = [], wSh = null;\n"
           "  for (var s = 0; s < baseStrategies.length; s++) {\n"
           "    var orig = baseStrategies[s];\n"
           "    if (orig.key === 'min-variance') strats.push(wrap(orig, optMinVariance(cov, lo, hi, grps)));\n"
           "    else if (orig.key === 'max-sharpe') { wSh = optMaxSharpe(mu, rf, cov, lo, hi, grps); strats.push(wrap(orig, wSh)); }\n"
           "    else if (orig.key === 'risk-parity') strats.push(wrap(orig, optRiskParity(cov, lo, hi, grps)));\n"
           "    else if (orig.key === 'hrp') strats.push(wrap(orig, optHRP(cov, lo, hi, grps)));\n"
           "    else if (orig.key === 'max-div') strats.push(wrap(orig, optMaxDiv(cov, lo, hi, grps)));\n"
           "    else if (orig.key === 'black-litterman') strats.push(wrap(orig, optMaxSharpe(D.muBLPeriod || mu, rf, cov, lo, hi, grps)));\n"
           "    else if (orig.key === 'brazil-tail-hedge') strats.push(wrap(orig, projectTreeSimplex(orig.weights, lo, hi, grps)));\n"
           "    else strats.push(orig);\n"
           "  }\n"
           "  baseStrats = strats;\n"
           "  var frontier = computeFrontierJS(mu, cov, lo, hi, P, rf, wSh, grps);\n"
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
           "function setBoundsInputs(loArr, hiArr, gReset) {\n"
           "  var card = document.getElementById(wid + '-card');\n"
           "  var minInputs = card.querySelectorAll(\"[data-bound='min']\");\n"
           "  var maxInputs = card.querySelectorAll(\"[data-bound='max']\");\n"
           "  for (var i = 0; i < minInputs.length; i++) {\n"
           "    var idx = parseInt(minInputs[i].getAttribute('data-idx'), 10);\n"
           "    if (!isNaN(idx) && idx >= 0 && idx < n) minInputs[i].value = (loArr[idx] * 100.0).toFixed(1);\n"
           "  }\n"
           "  for (var i = 0; i < maxInputs.length; i++) {\n"
           "    var idx = parseInt(maxInputs[i].getAttribute('data-idx'), 10);\n"
           "    if (!isNaN(idx) && idx >= 0 && idx < n) maxInputs[i].value = (hiArr[idx] * 100.0).toFixed(1);\n"
           "  }\n"
           "  var gMinInputs = card.querySelectorAll(\"[data-group-bound='min']\");\n"
           "  var gMaxInputs = card.querySelectorAll(\"[data-group-bound='max']\");\n"
           "  for (var i = 0; i < gMinInputs.length; i++) {\n"
           "    var gi = parseInt(gMinInputs[i].getAttribute('data-gidx'), 10);\n"
           "    var pg = (!isNaN(gi) && gi >= 0 && gi < parentGroups.length) ? parentGroups[gi] : null;\n"
           "    gMinInputs[i].value = (gReset === 'clear' || !pg || pg.explicitMin === null || pg.explicitMin === false || typeof pg.explicitMin !== 'number') ? '' : pg.explicitMin.toFixed(1);\n"
           "  }\n"
           "  for (var i = 0; i < gMaxInputs.length; i++) {\n"
           "    var gi = parseInt(gMaxInputs[i].getAttribute('data-gidx'), 10);\n"
           "    var pg = (!isNaN(gi) && gi >= 0 && gi < parentGroups.length) ? parentGroups[gi] : null;\n"
           "    gMaxInputs[i].value = (gReset === 'clear' || !pg || pg.explicitMax === null || pg.explicitMax === false || typeof pg.explicitMax !== 'number') ? '' : pg.explicitMax.toFixed(1);\n"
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
           "  if (rstBtn) rstBtn.onclick = function() { setBoundsInputs(D.minWeights, D.maxWeights, 'reset'); recalculate(); syncMacroBounds(); };\n"
           "  var unBtn = document.getElementById(wid + '-unconstr');\n"
           "  if (unBtn) unBtn.onclick = function() {\n"
           "    var z = new Array(n), o = new Array(n); for (var i = 0; i < n; i++) { z[i] = 0.0; o[i] = 1.0; }\n"
           "    setBoundsInputs(z, o, 'clear'); recalculate(); syncMacroBounds();\n"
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
           "var cmlAndLabelsPlugin = {\n"
           "  beforeDatasetsDraw: function(chart) {\n"
           "    if (!chart || !chart.chartArea || !chart.scales) return;\n"
           "    var xSc = chart.scales['x-axis-1'], ySc = chart.scales['y-axis-1'];\n"
           "    if (!xSc || !ySc || !currentStrats) return;\n"
           "    var ms = null;\n"
           "    for (var s = 0; s < currentStrats.length; s++) {\n"
           "      if (currentStrats[s] && currentStrats[s].key === 'max-sharpe') { ms = currentStrats[s]; break; }\n"
           "    }\n"
           "    if (!ms || ms.annVol <= 1e-6 || ms.annReturn <= D.rfAnnual) return;\n"
           "    var rfY = D.rfAnnual * 100.0, msX = ms.annVol * 100.0, msY = ms.annReturn * 100.0;\n"
           "    var endX = Math.min(xSc.max, msX * 1.25);\n"
           "    if (endX <= 0.0) return;\n"
           "    var slope = (msY - rfY) / msX;\n"
           "    var endY = rfY + slope * endX;\n"
           "    var ca = chart.chartArea, ctx = chart.ctx;\n"
           "    ctx.save();\n"
           "    ctx.beginPath(); ctx.rect(ca.left, ca.top, ca.right - ca.left, ca.bottom - ca.top); ctx.clip();\n"
           "    ctx.setLineDash([5, 4]); ctx.strokeStyle = 'rgba(37, 99, 235, 0.55)'; ctx.lineWidth = 1.6;\n"
           "    ctx.beginPath();\n"
           "    ctx.moveTo(xSc.getPixelForValue(0.0), ySc.getPixelForValue(rfY));\n"
           "    ctx.lineTo(xSc.getPixelForValue(endX), ySc.getPixelForValue(endY));\n"
           "    ctx.stroke();\n"
           "    ctx.setLineDash([]);\n"
           "    var lx = xSc.getPixelForValue(Math.min(endX * 0.96, endX));\n"
           "    var ly = ySc.getPixelForValue(rfY + slope * Math.min(endX * 0.96, endX));\n"
           "    ctx.font = 'bold 10px sans-serif'; ctx.fillStyle = '#1d4ed8';\n"
           "    ctx.fillText('CML', Math.max(ca.left + 4, Math.min(ca.right - 28, lx - 14)), Math.max(ca.top + 12, Math.min(ca.bottom - 4, ly - 6)));\n"
           "    ctx.restore();\n"
           "  },\n"
           "  afterDatasetsDraw: function(chart) {\n"
           "    if (!chart || !chart.chartArea || !chart.data || !chart.data.datasets) return;\n"
           "    var ca = chart.chartArea, ctx = chart.ctx;\n"
           "    var keyMap = { 'min-variance': 'Min Vol', 'max-sharpe': 'Max Sharpe', 'risk-parity': 'Risk Parity', 'frontier-point': 'Selected', 'brazil-tail-hedge': 'Tail Hedge' };\n"
           "    var cands = [];\n"
           "    function pushPt(dsIdx, lbl, prio) {\n"
           "      if (!isDatasetVisible(dsIdx)) return;\n"
           "      var meta = chart.getDatasetMeta(dsIdx);\n"
           "      if (!meta || meta.hidden || !meta.data || !meta.data.length || !meta.data[0]._view) return;\n"
           "      var v = meta.data[0]._view;\n"
           "      cands.push({ x: v.x, y: v.y, lbl: lbl, prio: prio });\n"
           "    }\n"
           "    pushPt(1, (D.rfSource === 'cdi') ? 'CDI' : 'Rf', 1);\n"
           "    if (D.currentTarget) pushPt(3, 'Target', 2);\n"
           "    if (D.currentActual) pushPt(4, 'Current', 2);\n"
           "    if (currentStrats) {\n"
           "      for (var s = 0; s < currentStrats.length; s++) {\n"
           "        var st = currentStrats[s];\n"
           "        if (st && keyMap[st.key]) pushPt(5 + s, keyMap[st.key], st.key === 'frontier-point' ? 0 : 1);\n"
           "      }\n"
           "    }\n"
           "    cands.sort(function(a, b) { return a.prio - b.prio; });\n"
           "    var placed = [];\n"
           "    ctx.save();\n"
           "    ctx.font = 'bold 10px sans-serif'; ctx.textBaseline = 'middle';\n"
           "    for (var i = 0; i < cands.length; i++) {\n"
           "      var c = cands[i], tw = ctx.measureText(c.lbl).width, th = 12;\n"
           "      var offsets = [[8, -8], [8, 10], [-tw - 8, -8], [-tw - 8, 10], [8, -20], [-tw - 8, -20]];\n"
           "      var chosen = null;\n"
           "      for (var oi = 0; oi < offsets.length; oi++) {\n"
           "        var tx = c.x + offsets[oi][0], ty = c.y + offsets[oi][1];\n"
           "        if (tx < ca.left + 2 || tx + tw > ca.right - 2 || ty - th / 2 < ca.top + 2 || ty + th / 2 > ca.bottom - 2) continue;\n"
           "        var box = { l: tx - 2, r: tx + tw + 2, t: ty - th / 2 - 1, b: ty + th / 2 + 1 };\n"
           "        var hit = false;\n"
           "        for (var pi = 0; pi < placed.length; pi++) {\n"
           "          var p = placed[pi];\n"
           "          if (!(box.r < p.l || box.l > p.r || box.b < p.t || box.t > p.b)) { hit = true; break; }\n"
           "        }\n"
           "        if (!hit) { chosen = { tx: tx, ty: ty, box: box }; break; }\n"
           "      }\n"
           "      if (chosen) {\n"
           "        placed.push(chosen.box);\n"
           "        ctx.lineWidth = 3; ctx.strokeStyle = 'rgba(255, 253, 246, 0.92)';\n"
           "        ctx.strokeText(c.lbl, chosen.tx, chosen.ty);\n"
           "        ctx.fillStyle = '#0f172a';\n"
           "        ctx.fillText(c.lbl, chosen.tx, chosen.ty);\n"
           "      }\n"
           "    }\n"
           "    ctx.restore();\n"
           "  }\n"
           "};\n"
           "optChart = new Chart(canvas.getContext('2d'), {\n"
           "  type: 'scatter',\n"
           "  plugins: [cmlAndLabelsPlugin],\n"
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
           "      backgroundColor: 'rgba(15, 23, 42, 0.92)',\n"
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
           "            var wp = [];\n"
           "            for (var k = 0; k < D.names.length; k++) {\n"
           "              var wk = Number(p.meta.weights[k]) || 0;\n"
           "              if (wk > 0.0005) wp.push({ n: D.names[k], w: wk });\n"
           "            }\n"
           "            wp.sort(function(a, b) { return b.w - a.w; });\n"
           "            if (wp.length) {\n"
           "              lines.push(D.labels.weightsLbl + ':');\n"
           "              for (var wi = 0; wi < wp.length; wi += 2) {\n"
           "                var seg = wp[wi].n + ' ' + (wp[wi].w * 100.0).toFixed(1) + '%';\n"
           "                if (wi + 1 < wp.length) seg += '  |  ' + wp[wi + 1].n + ' ' + (wp[wi + 1].w * 100.0).toFixed(1) + '%';\n"
           "                lines.push('  ' + seg);\n"
           "              }\n"
           "            }\n"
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
      ".aa-bounds-actions button { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.86em; font-weight:600; cursor:pointer; }\n"
      ".aa-bounds-actions button.primary { background:#1d4ed8; border-color:#1e40af; color:#ffffff; font-weight:600; }\n"
      ".aa-bounds-actions button:disabled { opacity:0.5; cursor:not-allowed; }\n"
      ".aa-bounds-tbl { width:auto; border-collapse:collapse; font-size:0.86em; }\n"
      ".aa-bounds-tbl th { text-align:left; padding:3px 10px 3px 4px; color:#475569; border-bottom:1px solid #e2e8f0; }\n"
      ".aa-bounds-tbl td { padding:3px 10px 3px 4px; }\n"
      ".aa-b-group td { font-weight:600; background:#f8fafc; }\n"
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

(define (find-tree-row-by-macro-name rows mname)
  (let loop ((rest rows))
    (if (null? rest)
        #f
        (let ((r (car rest)))
          (if (and (eq? (assoc-ref r 'rowType) 'macro)
                   (equal? (assoc-ref r 'macroName) mname))
              r
              (or (find-tree-row-by-macro-name (or (assoc-ref r 'children) '()) mname)
                  (loop (cdr rest))))))))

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
            (lambda (idx mname)
              (let* ((mrow (find-tree-row-by-macro-name macro-tree-data mname))
                     (leaves (if mrow (extract-targeted-leaf-accounts mrow) '()))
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
      ".aa-pos { color:#15803d; }\n"
      ".aa-neg { color:#b91c1c; }\n"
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
      "      </tr></tfoot>\n"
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

(define* (compute-macro-optimization-context root active-macro-nodes dates-list
                                            report-currency exchange-fn
                                            opt-min-w-pct opt-max-w-pct
                                            opt-fallback-rf-pct
                                            opt-cov-estimator opt-bl-view-pct
                                            opt-history-lookback opt-proxy-brl-cdi?
                                            interval acct-end-val acct->direct
                                            #:optional (parent-group-specs '()))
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
                 (leaf-idx-tbl
                  (let ((h (make-hash-table)))
                    (for-each (lambda (m i) (hash-set! h (macro-name m) i))
                              inc-macros (iota n-inc))
                    h))
                 (all-parent-groups-list
                  (filter-map
                   (lambda (pg)
                     (let* ((idxs (filter-map (lambda (ln) (hash-ref leaf-idx-tbl ln))
                                              (or (assoc-ref pg 'leafNames) '())))
                            (omin (assoc-ref pg 'optMin))
                            (omax (assoc-ref pg 'optMax)))
                       (and (pair? idxs)
                            `((name . ,(assoc-ref pg 'name))
                              (parent . ,(or (assoc-ref pg 'parent) #f))
                              (indices . ,(list->vector idxs))
                              (leafNames . ,(list->vector (or (assoc-ref pg 'leafNames) '())))
                              (explicitMin . ,(or omin #f))
                              (explicitMax . ,(or omax #f))
                              (minWeight . ,(if (number? omin) (/ omin 100.0) 0.0))
                              (maxWeight . ,(if (number? omax) (/ omax 100.0) 1.0))
                              (hasExplicitBound . ,(if (or (number? omin) (number? omax)) #t #f))))))
                   (or parent-group-specs '())))
                 (active-group-bounds
                  (filter (lambda (g) (assoc-ref g 'hasExplicitBound))
                          all-parent-groups-list))
                 (res-raw (if (memq opt-cov-estimator '(sample ledoit-wolf))
                              (gnc:portfolio-optimize-macro-classes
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
                               #:bl-view-weight (/ opt-bl-view-pct 100.0)
                               #:group-bounds active-group-bounds)
                              (gnc:compute-pairwise-macro-correlations
                               (map macro-name inc-macros)
                               (map cadr included)
                               (map caddr included)
                               opt-dates-list)))
                 (res (if (and res-raw (assoc-ref res-raw 'ok))
                          (cons (cons 'allParentGroups (list->vector all-parent-groups-list))
                                res-raw)
                          res-raw)))
            `((result . ,res)
              (activeGroupBounds . ,active-group-bounds)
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
         (band-abs-pp (get-option pagename-allocation optname-band-abs-pp))
         (band-rel-pct (get-option pagename-allocation optname-band-rel-pct))
         (sim-cash (max 0.0 (exact->inexact (or (get-option pagename-allocation optname-sim-contrib-cash) 0.0))))
         (macro-classes-str (get-option pagename-macro-classes optname-macro-classes))
         (report-id (and report-obj (gnc:report-id report-obj)))

         (show-fullname? (get-option gnc:pagename-display optname-fullname))
         (show-table? (get-option gnc:pagename-display optname-show-table))
         (show-lookthrough? (get-option gnc:pagename-display optname-show-lookthrough))
         (show-risk-contrib? (get-option gnc:pagename-display optname-show-risk-contrib))
         (show-correlations? (get-option gnc:pagename-display optname-show-correlations))
         (opt-cov-estimator (get-option pagename-correlations optname-opt-cov-estimator))
         (opt-history-lookback (get-option pagename-correlations optname-opt-history-lookback))
         (opt-proxy-brl-cdi? (get-option pagename-correlations optname-opt-proxy-brl-cdi))
         (width (get-option gnc:pagename-display optname-plot-width))

         (root (gnc-get-current-root-account))
         (guid->acct (build-guid-account-table root))
         (document (gnc:make-html-document)))

    (define acct->name
      (if show-fullname? gnc-account-get-full-name xaccAccountGetName))

    (call-with-values
        (lambda () (parse-allocations-string alloc-str guid->acct))
      (lambda (acct->direct acct->macro total-direct missing-count clean-alloc-str)
        (let ((all-nodes (build-allocation-tree root acct->direct))
              (macro-specs (parse-macro-classes-string macro-classes-str)))
          (call-with-values
              (lambda () (build-macro-nodes root macro-specs acct->direct acct->macro))
            (lambda (all-macro-nodes root-macro-nodes outside-macros-direct
                                     outside-macros-has-target? acct->eff-macro hierarchy-errors)
              (let* ((total-allocation
                      (+ outside-macros-direct
                         (fold + 0.0 (map macro-effective root-macro-nodes))))
                     (exceeded-macros
                      (filter (lambda (m)
                                (let ((exp (macro-explicit-target m)))
                                  (and (number? exp)
                                       (> (macro-accounts-sum m)
                                          (+ exp 0.01)))))
                              all-macro-nodes)))
                (cond
                 ((pair? hierarchy-errors)
                  (gnc:html-document-add-object!
                   document
                   (gnc:html-make-generic-warning
                    report-title (gnc:report-id report-obj)
                    (G_ "Invalid Macro Class hierarchy")
                    (string-join hierarchy-errors "; "))))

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
                                 (format #f (G_ "~a: sub-items (child macro classes and direct accounts) sum ~,2f% exceeds target ~,2f%")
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
                              (G_ "The sum of child macro classes and direct account targets inside a macro class must not exceed its target (~a). Please adjust the percentages in Report Options.")
                              details)))))

                 ((> (abs (- total-allocation 100.0)) 0.01)
                  (let* ((diff (- total-allocation 100.0))
                         (base-msg
                          (format #f
                                  (G_ "The total target allocation across Macro Classes is ~,2f% (difference: ~a). Please adjust the percentages in Report Options so they equal 100.00%.")
                                  total-allocation
                                  (format-signed-pct diff 2)))
                         (full-msg
                          (if (> missing-count 0)
                              (string-append
                               base-msg " "
                               (format #f
                                       (G_ "(Note: ~a deleted account reference(s) in Target Allocations were automatically ignored; open Report Options and click OK/Apply to clean them up.)")
                                       missing-count))
                              base-msg)))
                    (gnc:html-document-add-object!
                     document
                     (gnc:html-make-generic-warning
                      report-title (gnc:report-id report-obj)
                      (G_ "Target allocations must sum to 100%")
                      full-msg))))

                 ((<= to-date-t64 from-date-t64)
                  (gnc:html-document-add-object!
                   document
                   (gnc:html-make-generic-warning
                    report-title (gnc:report-id report-obj)
                    (G_ "Invalid dates")
                    (G_ "Start date must be earlier than End date."))))

                 (else
                  (let* ((table-nodes all-nodes)
                         (active-root-nodes (filter macro-active? root-macro-nodes))
                         (active-macro-nodes (filter macro-active? all-macro-nodes)))
                    (call-with-values
                        (lambda () (build-opt-leaves-and-groups active-root-nodes))
                      (lambda (opt-leaf-nodes parent-group-specs leaf-names-of)
                        (let* ((all-valuation-nodes
                                (delete-duplicates (append active-macro-nodes opt-leaf-nodes) eq?))
                               (any-macro-assigned?
                                (any (lambda (n) (hash-ref acct->macro (node-acct n)))
                                     table-nodes))
                               (all-universe-accts
                                (delete-duplicates
                                 (append
                                  (append-map node-universe-accts all-nodes)
                                  (append-map macro-universe-accts
                                              (filter macro-has-target?
                                                      active-root-nodes)))
                                 (lambda (a b)
                                   (string=? (gncAccountGetGUID a) (gncAccountGetGUID b)))))
                               (all-valuation-accts
                                (delete-duplicates
                                 (append all-universe-accts
                                         (append-map macro-universe-accts all-valuation-nodes))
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
               all-valuation-nodes)

              (gnc:report-percent-done 80)

              (cond
               ((every (lambda (v) (< (abs v) 1e-6)) total-val-series)
                (gnc:html-document-add-object!
                 document
                 (gnc:html-make-empty-data-warning
                  report-title (gnc:report-id report-obj))))

               (else
                (let* ((acct-end-val
                        (lambda (acct)
                          (let ((series (hash-ref acct->val-series acct)))
                            (if series (last series) 0.0))))
                       (opt-ctx
                        (and (or show-correlations? show-risk-contrib?)
                             (pair? opt-leaf-nodes)
                             (compute-macro-optimization-context
                              root opt-leaf-nodes dates-list
                              report-currency exchange-fn
                              0.0 100.0 10.5
                              opt-cov-estimator 35.0
                              opt-history-lookback opt-proxy-brl-cdi?
                              interval acct-end-val acct->direct parent-group-specs)))
                       (opt-res (and opt-ctx (assoc-ref opt-ctx 'result)))
                       (width-css (case (car width)
                                    ((percent) (format #f "~a%" (cdr width)))
                                    ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
                                    (else "100%")))
                       (br-prefs (and root (not (null? root)) (gnc:load-book-brazil-hedge-prefs root)))
                       (br-ovr-str (or (and br-prefs (assoc-ref br-prefs 'factorOverrides)) ""))
                       (has-br-overrides? (not (string-null? (string-trim-both br-ovr-str))))
                       (sim-leaves-data
                        (map (lambda (m)
                               (let* ((accts (macro-universe-accts m))
                                      (subs (filter-map
                                             (lambda (a)
                                               (let ((dt (hash-ref acct->direct a)))
                                                 (and (number? dt) (> dt 1e-6)
                                                      `((name . ,(acct->name a))
                                                        (actualVal . ,(max 0.0 (exact->inexact (acct-end-val a))))
                                                        (targetPct . ,(exact->inexact dt))))))
                                             accts)))
                                 `((name . ,(macro-name m))
                                   (parent . ,(or (macro-parent-name m) ""))
                                   (actualVal . ,(max 0.0 (exact->inexact (macro-actual-val m))))
                                   (targetPct . ,(max 0.0 (exact->inexact (macro-effective m))))
                                   (subs . ,(list->vector subs)))))
                             opt-leaf-nodes))
                       (lt-leaf-entries
                        (map (lambda (m)
                               (let* ((accts (macro-universe-accts m))
                                      (accts-info
                                       (map (lambda (a)
                                              (list a
                                                    (max 0.0 (exact->inexact (acct-end-val a)))
                                                    (max 0.0 (exact->inexact (or (hash-ref acct->direct a) 0.0)))))
                                            accts)))
                                 `((name . ,(macro-name m))
                                   (targetPct . ,(max 0.0 (exact->inexact (macro-effective m))))
                                   (actualVal . ,(max 0.0 (exact->inexact (macro-actual-val m))))
                                   (accounts . ,accts-info))))
                             opt-leaf-nodes))
                       (lookthrough-data
                        (and (pair? lt-leaf-entries)
                             (gnc:compute-brazil-lookthrough-actual-vs-target
                              lt-leaf-entries report-currency br-ovr-str)))
                       (risk-contrib-data
                        (and opt-res (assoc-ref opt-res 'ok)
                             (let* ((opt-names (vector->list (assoc-ref opt-res 'names)))
                                    (mstats (vector->list (assoc-ref opt-res 'macroStats)))
                                    (ann-vols (map (lambda (ms) (or (assoc-ref ms 'annVol) 0.0)) mstats))
                                    (cmat (assoc-ref opt-res 'corrMatrix))
                                    (name->node (map (lambda (m) (cons (macro-name m) m)) opt-leaf-nodes))
                                    (act-w (map (lambda (nm)
                                                  (let ((nd (assoc-ref name->node nm)))
                                                    (if nd (max 0.0 (exact->inexact (macro-actual-pct nd))) 0.0)))
                                                opt-names))
                                    (tgt-w (map (lambda (nm)
                                                  (let ((nd (assoc-ref name->node nm)))
                                                    (if nd (max 0.0 (exact->inexact (macro-effective nd))) 0.0)))
                                                opt-names)))
                               (gnc:compute-target-vs-actual-risk-contrib
                                opt-names ann-vols cmat act-w tgt-w))))
                       (macro-tree-data
                        (build-macro-alloc-tree-data
                         active-root-nodes acct->direct acct->eff-macro
                         acct-end-val total-end-val acct->name leaf-names-of)))

                  (when (and (not (eq? export-type 'csv))
                             (pair? active-macro-nodes)
                             (not (string-null? (string-trim-both (or macro-classes-str "")))))
                    (gnc:save-book-macro-classes! root macro-classes-str clean-alloc-str))

                  (when (and (> missing-count 0) (not (eq? export-type 'csv)))
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup/attr
                       "p"
                       "style='margin:4px 0 8px 0;padding:6px 10px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;font-size:0.88em;'"
                       (gnc:html-string-sanitize
                        (format #f
                                (G_ "Note: ~a deleted account reference(s) in Target Allocations were ignored. Open Report Options and click OK/Apply to permanently remove stale references.")
                                missing-count))))))

                  ;; 1 & 2. KPI strip + Hierarchical Macro Class -> Component Account Allocations tree-table + Next Contribution Simulator
                  (when (and show-table? (pair? macro-tree-data))
                    (gnc:html-document-add-object!
                     document
                     (make-macro-allocation-tree-table-widget
                      (symbol->string (gensym "alloctbl"))
                      report-title (last dates-list) report-currency
                      width total-end-val total-allocation
                      macro-tree-data band-abs-pp band-rel-pct
                      report-id #f 'configured sim-leaves-data sim-cash)))

                  ;; 3. Brazil Look-Through Effective Exposure (Actual vs. Target)
                  (when (and show-lookthrough? lookthrough-data (not (eq? export-type 'csv)))
                    (gnc:html-document-add-object!
                     document
                     (make-brazil-lookthrough-widget lookthrough-data width-css has-br-overrides?)))

                  ;; 4. Risk Contribution: Current vs. Target (No Sharpe)
                  (when (and show-risk-contrib? risk-contrib-data (assoc-ref risk-contrib-data 'ok)
                             (not (eq? export-type 'csv)))
                    (gnc:html-document-add-object!
                     document
                     (make-risk-contribution-widget risk-contrib-data width-css)))

                  ;; 5. Macro Class Historical Performance & Correlations
                  (when (and show-correlations? opt-ctx (not (eq? export-type 'csv)))
                    (let* ((excluded-macros (assoc-ref opt-ctx 'excludedMacros))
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
                           (width-css (case (car width)
                                        ((percent) (format #f "~a%" (cdr width)))
                                        ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
                                        (else "100%")))
                           (corr-banner-html
                            (if (< (length opt-leaf-nodes) 2)
                                ""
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
                                       (info-msg
                                        (if (and opt-res (assoc-ref opt-res 'ok))
                                            (let ((nper (assoc-ref opt-res 'numPeriods))
                                                  (cov-est (assoc-ref opt-res 'covEstimator))
                                                  (sh-lam (or (assoc-ref opt-res 'shrinkageLambda) 0.0))
                                                  (min-ov (or (assoc-ref opt-res 'minOverlap) (assoc-ref opt-res 'numPeriods)))
                                                  (max-ov (or (assoc-ref opt-res 'maxOverlap) (assoc-ref opt-res 'numPeriods))))
                                              (string-append
                                               (if (equal? cov-est "pairwise")
                                                   (if (= min-ov max-ov)
                                                       (format #f (G_ "Window: ~a..~a (~a, Pairwise Sample, ~a periods)")
                                                               opt-from-iso opt-to-iso target-curr max-ov)
                                                       (format #f (G_ "Window: ~a..~a (~a, Pairwise Sample, ~a–~a periods)")
                                                               opt-from-iso opt-to-iso target-curr min-ov max-ov))
                                                   (format #f (G_ "Window: ~a..~a (~a, ~a periods)")
                                                           opt-from-iso opt-to-iso target-curr nper))
                                               (if (> total-bf-periods 0)
                                                   (G_ " [extended via ticker cache]")
                                                   "")
                                               (cond
                                                ((equal? cov-est "pairwise") "")
                                                ((equal? cov-est "ledoit-wolf")
                                                 (format #f (G_ " | Cov: Ledoit-Wolf (lambda = ~,2f)") sh-lam))
                                                (else (G_ " | Cov: Sample")))
                                               (if history-needs-fetch?
                                                   (format #f (G_ " | Market cache incomplete for ~a..~a")
                                                           fetch-start-iso to-iso)
                                                   "")))
                                            (if history-needs-fetch?
                                                (format #f (G_ "Market ticker cache missing or outdated for ~a..~a.")
                                                        fetch-start-iso to-iso)
                                                (G_ "Market ticker cache up to date for this period."))))
                                       (full-msg (if last-status
                                                     (string-append last-status " — " info-msg)
                                                     info-msg)))
                                  (string-append
                                   "<div style='margin:0 0 8px 0;padding:6px 10px;background:#f8fafc;border:1px solid #e2e8f0;border-radius:4px;font-size:0.86em;'>"
                                   "<a href='" fetch-url "' style='display:inline-block;padding:3px 9px;background:#1d4ed8;color:#ffffff;text-decoration:none;border-radius:3px;font-weight:600;margin-right:10px;'>"
                                   (gnc:html-string-sanitize (G_ "Fetch / Update Market History"))
                                   "</a>"
                                   "<span style='color:#334155;'>"
                                   (gnc:html-string-sanitize full-msg)
                                   "</span></div>\n")))))
                      (gnc:html-document-add-object!
                       document
                       (gnc:make-html-text
                        (string-append
                         "<div class='aa-alloc-card' style='width:" width-css ";'>\n"
                         "  <div class='aa-alloc-hdr'>\n"
                         "    <span class='aa-alloc-title'>"
                         (gnc:html-string-sanitize (G_ "Macro Class Historical Performance & Correlations"))
                         "</span>\n"
                         "  </div>\n"
                         corr-banner-html)))
                      (if (or (not opt-res) (not (assoc-ref opt-res 'ok)))
                          (gnc:html-document-add-object!
                           document
                           (gnc:make-html-text
                            (gnc:html-markup/attr
                             "p"
                             "style='margin:6px 0;padding:8px 12px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;'"
                             (gnc:html-string-sanitize
                              (or (and opt-res (assoc-ref opt-res 'message))
                                  (G_ "Insufficient data for macro class correlations."))))))
                          (let* ((notes '())
                                 (opt-names (vector->list (assoc-ref opt-res 'names)))
                                 (macro-stats (vector->list (assoc-ref opt-res 'macroStats)))
                                 (corr-mat (vector->list (assoc-ref opt-res 'corrMatrix)))
                                 (pair-counts (and (assoc-ref opt-res 'pairCounts)
                                                   (vector->list (assoc-ref opt-res 'pairCounts))))
                                 (cov-est (assoc-ref opt-res 'covEstimator))
                                 (min-ov (or (assoc-ref opt-res 'minOverlap) (assoc-ref opt-res 'numPeriods) 0)))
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
                                                                                       (cdi? " (CDI)")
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
                            (when (assoc-ref opt-res 'usedFullPeriodFallback)
                              (set! notes
                                (cons (G_ "Note: fewer than 3 overlapping active periods existed across all macro classes; full selected interval was used.")
                                      notes)))
                            (when (and (equal? cov-est "pairwise") (< min-ov 12))
                              (set! notes
                                (cons (G_ "Note: pairs marked (Np) or — have fewer than 12 (or fewer than 3) overlapping active periods.")
                                      notes)))
                            (when (pair? notes)
                              (gnc:html-document-add-object!
                               document
                               (gnc:make-html-text
                                (gnc:html-markup/attr
                                 "p"
                                 "style='margin:4px 0 8px 0;padding:6px 10px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;font-size:0.86em;'"
                                 (gnc:html-string-sanitize (string-join (reverse notes) " "))))))
                            (let ((hdr-html
                                   (string-append
                                    "<th>" (gnc:html-string-sanitize (G_ "Macro Class")) "</th>"
                                    "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Return (% p.a.)")) "</th>"
                                    "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Volatility (% p.a.)")) "</th>"
                                    "<th class='aa-num'>" (gnc:html-string-sanitize (G_ "Periods")) "</th>"
                                    (string-concatenate
                                     (map (lambda (n)
                                            (string-append "<th class='aa-num'>"
                                                           (gnc:html-string-sanitize (format #f (G_ "Corr: ~a") n))
                                                           "</th>"))
                                          opt-names))))
                                  (rows-corr-html
                                   (string-concatenate
                                    (map (lambda (ms crow ri)
                                           (let ((rname (assoc-ref ms 'name))
                                                 (r-act (or (assoc-ref ms 'activePeriods) 0)))
                                             (string-append
                                              "<tr>"
                                              "<td><strong>" (gnc:html-string-sanitize rname) "</strong></td>"
                                              "<td class='aa-num'>" (format #f "~,2f%" (* 100.0 (assoc-ref ms 'annReturn))) "</td>"
                                              "<td class='aa-num'>" (format #f "~,2f%" (* 100.0 (assoc-ref ms 'annVol))) "</td>"
                                              "<td class='aa-num'>" (number->string r-act) "</td>"
                                              (string-concatenate
                                               (map (lambda (cval ci)
                                                      (let* ((cname (list-ref opt-names ci))
                                                             (cnt (if pair-counts
                                                                      (vector-ref (list-ref pair-counts ri) ci)
                                                                      (or (assoc-ref opt-res 'numPeriods) 0))))
                                                        (if (not (number? cval))
                                                            (let ((tip (gnc:html-string-sanitize
                                                                        (format #f (G_ "~a vs ~a: insufficient overlap (~a overlapping periods)")
                                                                                rname cname cnt))))
                                                              (format #f "<td class='aa-num' style='background:#f8fafc;color:#94a3b8;' title='~a'>—</td>"
                                                                      tip))
                                                            (let* ((bg (cond
                                                                        ((= ri ci) "#f1f5f9")
                                                                        ((<= cval 0.20) "#dcfce7")
                                                                        ((>= cval 0.85) "#fee2e2")
                                                                        ((>= cval 0.70) "#fef3c7")
                                                                        (else "#ffffff")))
                                                                   (tip (gnc:html-string-sanitize
                                                                         (format #f (G_ "~a vs ~a: r = ~,2f (~a overlapping periods)")
                                                                                 rname cname cval cnt)))
                                                                   (badge (if (and (not (= ri ci)) (number? cnt) (< cnt 12))
                                                                              (format #f " <span style='font-size:0.78em;color:#64748b;'>(~ap)</span>" cnt)
                                                                              "")))
                                                              (format #f "<td class='aa-num' style='background:~a;' title='~a'>~,2f~a</td>"
                                                                      bg tip cval badge)))))
                                                    (vector->list crow)
                                                    (iota (vector-length crow))))
                                              "</tr>\n")))
                                         macro-stats
                                         corr-mat
                                         (iota (length macro-stats))))))
                              (gnc:html-document-add-object!
                               document
                               (gnc:make-html-text
                                (string-append
                                 "  <div style='overflow-x:auto;'>\n"
                                 "    <table class='aa-corr-tbl' id='aa-corr-tbl'>\n"
                                 "      <thead><tr>" hdr-html "</tr></thead>\n"
                                 "      <tbody>\n" rows-corr-html "      </tbody>\n"
                                 "    </table>\n"
                                 "  </div>\n"))))))
                      (gnc:html-document-add-object!
                       document (gnc:make-html-text "</div>\n"))))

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
                                                (lvl (cond ((and (eq? rtype 'macro)
                                                                 (eq? (assoc-ref row 'isSubMacro) #t))
                                                            (G_ "Sub-Macro"))
                                                           ((eq? rtype 'macro) (G_ "Macro"))
                                                           ((eq? rtype 'flexible) (G_ "Flexible"))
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
                           (corr-csv-rows
                            (if (or (not opt-res) (not (assoc-ref opt-res 'ok)))
                                '()
                                (let* ((opt-names (vector->list (assoc-ref opt-res 'names)))
                                       (macro-stats (vector->list (assoc-ref opt-res 'macroStats)))
                                       (corr-mat (vector->list (assoc-ref opt-res 'corrMatrix))))
                                  (append
                                   (if (null? alloc-csv-rows) '() (list '()))
                                   (list
                                    (append
                                     (list (G_ "Macro Class")
                                           (G_ "Return (% p.a.)")
                                           (G_ "Volatility (% p.a.)")
                                           (G_ "Periods"))
                                     (map (lambda (n) (format #f (G_ "Corr: ~a") n))
                                          opt-names)))
                                   (map (lambda (ms crow)
                                          (append
                                           (list (assoc-ref ms 'name)
                                                 (* 100.0 (assoc-ref ms 'annReturn))
                                                 (* 100.0 (assoc-ref ms 'annVol))
                                                 (or (assoc-ref ms 'activePeriods) 0))
                                           (map (lambda (cval) (if (number? cval) cval ""))
                                                (vector->list crow))))
                                        macro-stats
                                        corr-mat)))))
                           (lt-csv-rows
                            (if (not lookthrough-data)
                                '()
                                (append
                                 (list '()
                                       (list (G_ "Dimension") (G_ "Bucket")
                                             (G_ "Actual (%)") (G_ "Target (%)") (G_ "Diff (% pts)")))
                                 (append-map
                                  (lambda (dim-pair)
                                    (let ((dlbl (car dim-pair))
                                          (items (cdr dim-pair)))
                                      (map (lambda (it)
                                             (list dlbl
                                                   (assoc-ref it 'label)
                                                   (assoc-ref it 'actualPct)
                                                   (assoc-ref it 'targetPct)
                                                   (assoc-ref it 'diffPp)))
                                           items)))
                                  (list (cons (G_ "Currency") (or (assoc-ref lookthrough-data 'currency) '()))
                                        (cons (G_ "Indexer") (or (assoc-ref lookthrough-data 'indexer) '()))
                                        (cons (G_ "Jurisdiction") (or (assoc-ref lookthrough-data 'jurisdiction) '())))))))
                           (rc-csv-rows
                            (if (or (not risk-contrib-data) (not (assoc-ref risk-contrib-data 'ok)))
                                '()
                                (append
                                 (list '()
                                       (list (G_ "Risk Contribution") (G_ "Vol (% p.a.)")
                                             (G_ "Actual Weight (%)") (G_ "Actual Risk (%)")
                                             (G_ "Target Weight (%)") (G_ "Target Risk (%)")
                                             (G_ "Risk / Weight (Target)")))
                                 (map (lambda (r)
                                        (list (assoc-ref r 'name)
                                              (* 100.0 (assoc-ref r 'annVol))
                                              (* 100.0 (assoc-ref r 'actualWeight))
                                              (* 100.0 (assoc-ref r 'actualRiskContrib))
                                              (* 100.0 (assoc-ref r 'targetWeight))
                                              (* 100.0 (assoc-ref r 'targetRiskContrib))
                                              (assoc-ref r 'riskToWeightTarget)))
                                      (vector->list (assoc-ref risk-contrib-data 'rows))))))
                           (sim-csv-rows
                            (if (or (<= sim-cash 1e-6) (null? sim-leaves-data))
                                '()
                                (let* ((vals (map (lambda (lf) (assoc-ref lf 'actualVal)) sim-leaves-data))
                                       (tgts (map (lambda (lf) (assoc-ref lf 'targetPct)) sim-leaves-data))
                                       (amts (gnc:allocate-contribution-waterfill-relative vals tgts sim-cash)))
                                  (append
                                   (list '()
                                         (list (G_ "Next Contribution") (G_ "Macro Class / Account")
                                               (G_ "Contribution") (G_ "% of Cash")))
                                   (append-map
                                    (lambda (lf idx)
                                      (let ((amt (vector-ref amts idx)))
                                        (if (<= amt 0.005)
                                            '()
                                            (let* ((nm (assoc-ref lf 'name))
                                                   (subs (vector->list (assoc-ref lf 'subs)))
                                                   (mline (list (G_ "Macro") nm amt (* 100.0 (/ amt sim-cash))))
                                                   (slines
                                                    (if (null? subs)
                                                        '()
                                                        (let ((samts (gnc:allocate-sub-accounts
                                                                      'waterfill-relative
                                                                      (map (lambda (s) (assoc-ref s 'actualVal)) subs)
                                                                      (map (lambda (s) (assoc-ref s 'targetPct)) subs)
                                                                      amt 0.0)))
                                                          (filter-map
                                                           (lambda (s si)
                                                             (let ((sa (vector-ref samts si)))
                                                               (and (> sa 0.005)
                                                                    (list (G_ "Account")
                                                                          (string-append "  -> " (assoc-ref s 'name))
                                                                          sa (* 100.0 (/ sa sim-cash))))))
                                                           subs (iota (length subs)))))))
                                              (cons mline slines)))))
                                    sim-leaves-data (iota (length sim-leaves-data))))))))
                      (gnc:html-document-set-export-string
                       document
                       (gnc:lists->csv (append alloc-csv-rows sim-csv-rows lt-csv-rows rc-csv-rows corr-csv-rows)))))))))))))))))))))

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
