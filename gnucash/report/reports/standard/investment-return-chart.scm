;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; investment-return-chart.scm : Display a Time-Weighted Return (TWR)
;; line chart for investment accounts over time.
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
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-module (gnucash reports standard investment-return-chart))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (gnucash json builder))
(use-modules (gnucash json parser))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))
(use-modules (ice-9 popen))
(use-modules (ice-9 rdelim))

(export investment-return-chart-uuid)

(define investment-return-chart-uuid "7c4f2a9b1e6d4a83b5c09d2e3f1a6b48")

(define reportname (N_ "Investment Return Over Time"))
(define menuname (N_ "Investment Return Chart"))
(define menutip
  (N_ "Shows a chart with the Time-Weighted Return (TWR) of investments over time"))

(define investment-account-types
  (list ACCT-TYPE-ASSET ACCT-TYPE-BANK ACCT-TYPE-STOCK ACCT-TYPE-MUTUAL))

(define return-account-types
  (list ACCT-TYPE-INCOME ACCT-TYPE-EXPENSE))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-stepsize (N_ "Step Size"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))

(define optname-accounts (N_ "Accounts"))
(define optname-group-by-macros (N_ "Group by Asset Allocation Macro Classes"))
(define optname-levels (N_ "Levels of Subaccounts"))
(define optname-return-accounts (N_ "Income/Expense Accounts in Return"))

(define optname-fullname (N_ "Show long account names"))
(define optname-show-total (N_ "Show Consolidated Portfolio"))
(define optname-show-table (N_ "Show table"))
(define optname-show-summary (N_ "Show risk and return summary"))
(define optname-show-drawdown (N_ "Show drawdown chart"))
(define optname-rolling-window (N_ "Rolling return window"))
(define optname-show-heatmap (N_ "Show monthly returns heatmap"))
(define optname-show-attribution (N_ "Show return attribution"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))
(define optname-line-width (N_ "Line Width"))
(define opthelp-line-width (N_ "Set line width in pixels."))
(define optname-y-grid (N_ "Grid"))
(define optname-tooltip-indexed (N_ "Show a grouped (indexed) tooltip"))
(define optname-tooltip-non-zero-only (N_ "Show only non-zero values in a tooltip"))

(define pagename-benchmarks (N_ "Benchmarks"))
(define optname-show-cdi (N_ "Show CDI"))
(define optname-show-ipca (N_ "Show IPCA"))
(define optname-show-ibov (N_ "Show IBOVESPA"))
(define optname-show-sp500 (N_ "Show S&P 500 (BRL)"))
(define optname-custom-tickers (N_ "Custom Yahoo Finance Tickers"))
(define optname-real-return (N_ "Adjust returns for IPCA (Real)"))

(define *benchmark-fetch-status* (make-hash-table))

(define (options-generator)
  (let* ((options (gnc-new-optiondb)))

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

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-accounts
      "a"
      (N_ "Report on these accounts, if chosen account level allows.")
      (gnc:filter-accountlist-type
       investment-account-types
       (gnc-account-get-descendants-sorted (gnc-get-current-root-account)))
      investment-account-types)

    (gnc-register-simple-boolean-option options
      gnc:pagename-accounts optname-group-by-macros
      "b"
      (N_ "Group and compare Time-Weighted Return curves by the Macro Classes configured in the Asset Allocation report.")
      #f)

    (gnc:options-add-account-levels!
     options gnc:pagename-accounts optname-levels "c"
     (N_ "Maximum number of levels in the account tree displayed.")
     2)

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-return-accounts
      "d"
      (N_ "Income and expense accounts whose transactions count toward investment return. Deselected income and expense accounts are treated as external cash flows (deposits or withdrawals).")
      (gnc:filter-accountlist-type
       return-account-types
       (gnc-account-get-descendants-sorted (gnc-get-current-root-account)))
      return-account-types)

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-fullname
      "a" (N_ "Show the full account name in legend?") #f)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-total
      "b" (N_ "Show a consolidated value-weighted portfolio return series?") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-table
      "c" (N_ "Display a table of the selected data.") #f)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-summary
      "c1"
      (N_ "Display a risk and return summary table (CAGR, MWRR/XIRR, Volatility, Sharpe, Sortino, % of CDI, Alpha/Beta, Max Drawdown).")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-drawdown
      "c2"
      (N_ "Display an underwater drawdown chart (% below historical peak).")
      #t)

    (gnc-register-multichoice-option options
      gnc:pagename-display optname-rolling-window
      "c3"
      (N_ "Display a rolling trailing return chart over the selected window.")
      "12m"
      (list (vector 'none (N_ "None"))
            (vector '6m (N_ "6 Months"))
            (vector '12m (N_ "12 Months"))
            (vector '24m (N_ "24 Months"))))

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-heatmap
      "c4"
      (N_ "Display a monthly calendar-year returns heatmap table (available on Monthly or finer step sizes).")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-attribution
      "c5"
      (N_ "Decompose the consolidated portfolio return across accounts or macro classes using Carino multi-period attribution (requires 2 or more series).")
      #t)

    (gnc:options-add-plot-size!
     options gnc:pagename-display
     optname-plot-width optname-plot-height "d"
     (cons 'percent 100.0) (cons 'percent 100.0))

    (gnc-register-number-range-option options
      gnc:pagename-display optname-line-width
      "e" opthelp-line-width
      1.5 0.5 5 0.1)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-y-grid
      "f" (N_ "Add grid lines.") #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-tooltip-indexed
      "t1"
      (N_ "Show all items, along the x-axis, in a grouped tooltip. Otherwise - only a single entry, as per cursor's nearest proximity.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-tooltip-non-zero-only
      "t2" (N_ "Show only non-zero values in a tooltip.") #f)

    ;; Benchmarks tab
    (gnc-register-simple-boolean-option options
      pagename-benchmarks optname-show-cdi
      "a" (N_ "Overlay cumulative CDI return (fetched from BCB SGS) on the chart.") #f)

    (gnc-register-simple-boolean-option options
      pagename-benchmarks optname-show-ipca
      "a2" (N_ "Overlay cumulative IPCA inflation (fetched from BCB SGS) on the chart.") #f)

    (gnc-register-simple-boolean-option options
      pagename-benchmarks optname-show-ibov
      "b" (N_ "Overlay IBOVESPA (^BVSP) cumulative return on the chart.") #f)

    (gnc-register-simple-boolean-option options
      pagename-benchmarks optname-show-sp500
      "c" (N_ "Overlay S&P 500 converted to BRL (^GSPC * USDBRL=X) cumulative return on the chart.") #f)

    (gnc-register-string-option options
      pagename-benchmarks optname-custom-tickers
      "d"
      (N_ "Comma-separated Yahoo Finance tickers to compare (e.g. DIVO11.SA, BOVA11.SA).")
      "")

    (gnc-register-simple-boolean-option options
      pagename-benchmarks optname-real-return
      "e"
      (N_ "Deflate returns by cached IPCA inflation to display real (above-inflation) returns.")
      #f)

    (gnc:options-set-default-section options gnc:pagename-general)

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

(define (sanitize-ticker ticker)
  (string-map
   (lambda (c)
     (if (or (and (char>=? c #\A) (char<=? c #\Z))
             (and (char>=? c #\a) (char<=? c #\z))
             (and (char>=? c #\0) (char<=? c #\9))
             (memv c '(#\. #\_ #\-)))
         c
         #\_))
   ticker))

(define (read-all-from-port port)
  (let loop ((lines '()))
    (let ((line (read-line port 'concat)))
      (if (eof-object? line)
          (string-concatenate-reverse lines)
          (loop (cons line lines))))))

(define (read-benchmark-cache cache-path)
  (if (not (file-exists? cache-path))
      (list #f #f '())
      (call-with-input-file cache-path
        (lambda (port)
          (let loop ((f-start #f) (f-end #f) (rows '()))
            (let ((line (read-line port)))
              (cond
               ((eof-object? line)
                (list f-start f-end
                      (sort rows (lambda (a b) (string<? (car a) (car b))))))
               (else
                (let ((trimmed (string-trim-both line)))
                  (cond
                   ((string-prefix? "# fetched:" trimmed)
                    (let* ((range-str (string-trim-both
                                       (substring trimmed (string-length "# fetched:"))))
                           (sep (string-contains range-str "..")))
                      (if sep
                          (loop (substring range-str 0 sep)
                                (substring range-str (+ sep 2))
                                rows)
                          (loop f-start f-end rows))))
                   ((or (string-null? trimmed)
                        (string-prefix? "#" trimmed)
                        (string=? trimmed "date,value"))
                    (loop f-start f-end rows))
                   (else
                    (let ((comma (string-index trimmed #\,)))
                      (if comma
                          (let ((d (string-trim-both (substring trimmed 0 comma)))
                                (v (string->number
                                    (string-trim-both (substring trimmed (1+ comma))))))
                            (if (and (not (string-null? d)) v)
                                (loop f-start f-end (cons (cons d v) rows))
                                (loop f-start f-end rows)))
                          (loop f-start f-end rows))))))))))))))

(define (benchmark-needs-fetch? f-start f-end from-iso to-iso today-iso)
  (let ((eff-end (if (string<=? to-iso today-iso) to-iso today-iso)))
    (and (string<=? from-iso eff-end)
         (or (not f-start)
             (not f-end)
             (string>? f-start from-iso)
             (string<? f-end eff-end)))))

(define (compute-cdi-return-series rows date-isos)
  (if (null? rows)
      #f
      (let* ((t0-iso (car date-isos))
             (tn-iso (last date-isos))
             (active-rows (filter (lambda (r)
                                    (and (string>? (car r) t0-iso)
                                         (string<=? (car r) tn-iso)))
                                  rows)))
        (if (and (null? active-rows) (string<? t0-iso tn-iso))
            #f
            (let loop ((dates date-isos)
                       (rs active-rows)
                       (factor 1.0)
                       (acc '()))
              (if (null? dates)
                  (reverse acc)
                  (let ((d-iso (car dates)))
                    (let inner ((rs rs) (f factor))
                      (if (and (pair? rs) (string<=? (caar rs) d-iso))
                          (inner (cdr rs) (* f (+ 1.0 (/ (exact->inexact (cdar rs)) 100.0))))
                          (loop (cdr dates) rs f (cons (- f 1.0) acc)))))))))))

(define (compute-price-benchmark-series rows date-isos)
  (if (null? rows)
      #f
      (let* ((t0-iso (car date-isos))
             (tn-iso (last date-isos))
             (prior (filter (lambda (r) (string<=? (car r) t0-iso)) rows))
             (in-range (filter (lambda (r)
                                 (and (string>? (car r) t0-iso)
                                      (string<=? (car r) tn-iso)))
                               rows))
             (base-row (cond
                        ((pair? prior) (last prior))
                        ((pair? in-range) (car in-range))
                        (else #f))))
        (if (or (not base-row) (<= (cdr base-row) 0.0))
            #f
            (let ((base (exact->inexact (cdr base-row))))
              (let loop ((dates date-isos)
                         (rs rows)
                         (curr-price #f)
                         (acc '()))
                (if (null? dates)
                    (reverse acc)
                    (let ((d-iso (car dates)))
                      (let inner ((rs rs) (p curr-price))
                        (if (and (pair? rs) (string<=? (caar rs) d-iso))
                            (inner (cdr rs) (exact->inexact (cdar rs)))
                            (let ((ret (if p (- (/ p base) 1.0) 0.0)))
                              (loop (cdr dates) rs p (cons ret acc)))))))))))))

(define (read-trimmed-first-line path)
  (and (file-exists? path)
       (call-with-input-file path
         (lambda (port)
           (let ((line (read-line port)))
             (and (string? line)
                  (let ((trimmed (string-trim-both line)))
                    (and (not (string-null? trimmed)) trimmed))))))))

(define (resolve-benchmark-python)
  (let* ((env-py (getenv "GNC_BENCHMARK_PYTHON"))
         (local-venv-py (gnc-build-scm-path "gnucash/reports/support/.venv/bin/python"))
         (configured-py (read-trimmed-first-line
                         (gnc-build-scm-path "gnucash/reports/support/benchmark-python.txt"))))
    (cond
     ((and env-py (not (string-null? env-py)) (file-exists? env-py)) env-py)
     ((file-exists? local-venv-py) local-venv-py)
     ((and configured-py (file-exists? configured-py)) configured-py)
     (else "python3"))))

(define (run-benchmark-fetch cache-dir from-iso to-iso specs)
  (let ((script-path (gnc-build-scm-path "gnucash/reports/support/benchmark-fetch.py"))
        (python-exe (resolve-benchmark-python)))
    (if (not (file-exists? script-path))
        (format #f (G_ "Fetcher script not found: ~a") script-path)
        (catch #t
          (lambda ()
            (let* ((port (apply open-pipe* OPEN_READ
                                python-exe script-path
                                "--cache-dir" cache-dir
                                "--start" from-iso
                                "--end" to-iso
                                specs))
                   (output (read-all-from-port port))
                   (status (close-pipe port))
                   (exit-code (status:exit-val status)))
              (if (and exit-code (zero? exit-code))
                  (let* ((parsed (json-string->scm output))
                         (raw-results (assoc-ref parsed "results"))
                         (results (cond
                                   ((vector? raw-results) (vector->list raw-results))
                                   ((list? raw-results) raw-results)
                                   (else '()))))
                    (string-join
                     (map (lambda (item)
                            (let ((spec (or (assoc-ref item "spec") "?"))
                                  (st (or (assoc-ref item "status") "?"))
                                  (err (assoc-ref item "error")))
                              (cond
                               ((equal? st "error")
                                (format #f "~a: ~a (~a)" spec (G_ "error") (or err "")))
                               ((equal? st "cached")
                                (format #f "~a: ~a" spec (G_ "up to date")))
                               (else
                                (format #f "~a: ~a (+~a)" spec (G_ "updated")
                                        (or (assoc-ref item "added") 0))))))
                          results)
                     " | "))
                  (format #f (G_ "Fetch failed (exit ~a): ~a") exit-code output))))
          (lambda (key . args)
            (format #f (G_ "Fetch error: ~a ~a") key args))))))

(define (irc-valid-real? x)
  (and (number? x) (real? x) (not (nan? x)) (not (inf? x))))

(define (irc-float->monetary currency val)
  (let ((scu (max 1 (gnc-commodity-get-fraction currency))))
    (gnc:make-gnc-monetary currency
                           (/ (inexact->exact (round (* val scu))) scu))))

(define (irc-hex->rgba hex alpha)
  (if (and (string? hex) (= (string-length hex) 7) (char=? (string-ref hex 0) #\#))
      (let ((r (string->number (substring hex 1 3) 16))
            (g (string->number (substring hex 3 5) 16))
            (b (string->number (substring hex 5 7) 16)))
        (if (and r g b)
            (format #f "rgba(~a,~a,~a,~,2f)" r g b alpha)
            "rgba(100,100,100,0.12)"))
      "rgba(100,100,100,0.12)"))

(define* (irc-fmt-pct val #:optional (bound-check? #t))
  (if (and (irc-valid-real? val)
           (or (not bound-check?) (<= (abs val) 99.99)))
      (format #f "~,2f%" (* 100.0 val))
      "—"))

(define (irc-fmt-ratio val)
  (if (and (irc-valid-real? val) (<= (abs val) 999.99))
      (format #f "~,2f" val)
      "—"))

(define (irc-fmt-pct-cdi val)
  (if (and (irc-valid-real? val) (<= (abs val) 999.99))
      (format #f "~,1f%" (* 100.0 val))
      "—"))

(define (irc-fmt-recovery dd-info iso-fmt)
  (let ((max-dd (or (assoc-ref dd-info 'max-drawdown) 0.0)))
    (if (>= max-dd -1e-9)
        "—"
        (let ((dur (or (assoc-ref dd-info 'duration-days) 0))
              (rec? (assoc-ref dd-info 'recovered?))
              (rec-date (assoc-ref dd-info 'recovery-date)))
          (if (and rec? rec-date)
              (format #f "~ad (rec. ~a)" dur (gnc-print-time64 rec-date iso-fmt))
              (format #f "~ad (unrecovered)" dur))))))

(define (irc-deflate-xirr-cfs xirr-cfs ipca-rows t0 iso-fmt)
  (if (or (null? xirr-cfs) (null? ipca-rows))
      #f
      (let* ((raw-dates (dedupe-sorted-numbers (sort (cons t0 (map car xirr-cfs)) <)))
             (date-isos (map (cut gnc-print-time64 <> iso-fmt) raw-dates))
             (pi-series (gnc:compute-ipca-return-series ipca-rows date-isos)))
        (if (not pi-series)
            #f
            (let ((pi-by-date (make-hash-table)))
              (for-each (cut hashv-set! pi-by-date <> <>) raw-dates pi-series)
              (let ((adj-cfs
                     (map (lambda (cf)
                            (let* ((d (car cf))
                                   (amt (cdr cf))
                                   (pi (or (hashv-ref pi-by-date d) 0.0))
                                   (deflator (max 1e-12 (+ 1.0 pi))))
                              (cons d (/ amt deflator))))
                          xirr-cfs)))
                (gnc:compute-xirr adj-cfs)))))))

(define (irc-heatmap-cell val scale-max bold?)
  (let* ((weight-css (if bold? "font-weight:bold;" ""))
         (base-css (string-append "text-align:right;padding:4px 6px;border:1px solid #e5e5e5;"
                                  weight-css)))
    (if (not (irc-valid-real? val))
        (let ((cell (gnc:make-html-table-cell "—")))
          (gnc:html-table-cell-set-style!
           cell "td" 'attribute (list "style" (string-append base-css "background:#f7f7f7;color:#999999;")))
          cell)
        (let* ((intensity (min 1.0 (/ (abs val) (max 1e-6 scale-max))))
               (alpha (+ 0.10 (* 0.45 intensity)))
               (colors-css
                (cond
                 ((> val 0.00005)
                  (format #f "background:rgba(46,160,67,~,2f);color:#114b1f;" alpha))
                 ((< val -0.00005)
                  (format #f "background:rgba(215,58,73,~,2f);color:#7a111a;" alpha))
                 (else
                  "background:#f9f9f9;color:#333333;")))
               (cell (gnc:make-html-table-cell (format #f "~,2f%" (* 100.0 val)))))
          (gnc:html-table-cell-set-style!
           cell "td" 'attribute (list "style" (string-append base-css colors-css)))
          cell))))

(define (irc-attrib-signed-pct-cell val)
  (if (not (irc-valid-real? val))
      (gnc:make-html-table-cell/markup "number-cell" "—")
      (let* ((pct (* 100.0 val))
             (clean (if (< (abs pct) 0.005) 0.0 pct))
             (sign (if (> clean 0.0) "+" ""))
             (color (cond ((> clean 0.005) "#114b1f")
                          ((< clean -0.005) "#7a111a")
                          (else "#333333")))
             (cell (gnc:make-html-table-cell (format #f "~a~,2f%" sign clean))))
        (gnc:html-table-cell-set-style!
         cell "td" 'attribute
         (list "style" (format #f "text-align:right;font-weight:bold;color:~a;" color)))
        cell)))

(define (investment-return-renderer report-obj export-type)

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

         (accounts (get-option gnc:pagename-accounts optname-accounts))
         (group-by-macros? (get-option gnc:pagename-accounts optname-group-by-macros))
         (account-levels (get-option gnc:pagename-accounts optname-levels))
         (return-accounts (get-option gnc:pagename-accounts optname-return-accounts))

         (show-fullname? (get-option gnc:pagename-display optname-fullname))
         (show-total? (get-option gnc:pagename-display optname-show-total))
         (show-table? (get-option gnc:pagename-display optname-show-table))
         (show-summary? (get-option gnc:pagename-display optname-show-summary))
         (show-drawdown? (get-option gnc:pagename-display optname-show-drawdown))
         (rolling-window (get-option gnc:pagename-display optname-rolling-window))
         (show-heatmap? (get-option gnc:pagename-display optname-show-heatmap))
         (show-attribution? (get-option gnc:pagename-display optname-show-attribution))
         (height (get-option gnc:pagename-display optname-plot-height))
         (width (get-option gnc:pagename-display optname-plot-width))
         (line-width (get-option gnc:pagename-display optname-line-width))
         (y-grid (get-option gnc:pagename-display optname-y-grid))
         (tooltip-indexed (get-option gnc:pagename-display optname-tooltip-indexed))
         (tooltip-non-zero-only (get-option gnc:pagename-display optname-tooltip-non-zero-only))

         (show-cdi? (get-option pagename-benchmarks optname-show-cdi))
         (show-ipca? (get-option pagename-benchmarks optname-show-ipca))
         (show-ibov? (get-option pagename-benchmarks optname-show-ibov))
         (show-sp500? (get-option pagename-benchmarks optname-show-sp500))
         (custom-tickers-str (get-option pagename-benchmarks optname-custom-tickers))
         (real-return? (get-option pagename-benchmarks optname-real-return))
         (custom-tickers
          (delete-duplicates
           (filter (negate string-null?)
                   (map string-trim-both
                        (string-split (or custom-tickers-str "") #\,)))
           string=?))
         (enabled-benchmarks
          (delete-duplicates
           (append
            (if show-cdi? (list (list "CDI" "CDI" "CDI" 'cdi)) '())
            (if show-ipca? (list (list "IPCA" "IPCA" "IPCA" 'ipca)) '())
            (if show-ibov? (list (list "IBOVESPA" "IBOVESPA" "IBOVESPA" 'price)) '())
            (if show-sp500?
                (list (list "SP500_BRL" "SP500_BRL" (G_ "S&P 500 (BRL)") 'price))
                '())
            (map (lambda (t)
                   (list (string-append "YAHOO:" t)
                         (string-append "YAHOO_" (sanitize-ticker t))
                         t
                         'price))
                 custom-tickers))
           (lambda (a b) (string=? (cadr a) (cadr b)))))

         (root-acct (gnc-get-current-root-account))
         (saved-macros (and group-by-macros?
                            (gnc:load-book-macro-classes root-acct)))
         (macro-groups (if saved-macros
                           (gnc:resolve-macro-class-account-groups
                            root-acct
                            (car saved-macros)
                            (cdr saved-macros)
                            investment-account-types)
                           '()))
         (macro-grouping-active? (and group-by-macros? (pair? macro-groups)))
         (macro-fallback? (and group-by-macros? (null? macro-groups)))

         (document (gnc:make-html-document))
         (chart (gnc:make-html-chart)))

    (define (show-acct? a)
      (member a accounts))

    (define (investment-acct? a)
      (member (xaccAccountGetType a) investment-account-types))

    (define tree-depth
      (if (eq? account-levels 'all)
          (gnc:get-current-account-tree-depth)
          account-levels))

    (define acct->name
      (if show-fullname? gnc-account-get-full-name xaccAccountGetName))

    (cond
     ((and (not macro-grouping-active?) (null? accounts) (null? enabled-benchmarks))
      (gnc:html-document-add-object!
       document
       (gnc:html-make-no-account-warning
        report-title (gnc:report-id report-obj))))

     ((<= to-date-t64 from-date-t64)
      (gnc:html-document-add-object!
       document
       (gnc:html-make-generic-warning
        report-title (gnc:report-id report-obj)
        (G_ "Invalid dates")
        (G_ "Start date must be earlier than End date"))))

     (else
      (let* ((all-candidate-accounts
              (if macro-grouping-active?
                  (delete-duplicates (append-map cdr macro-groups) equal?)
                  (if (null? accounts)
                      '()
                      (gnc-accounts-and-all-descendants accounts))))
             (commodity-list (gnc:accounts-get-commodities
                              all-candidate-accounts
                              report-currency))
             (exchange-fn (gnc:case-exchange-time-fn
                           price-source report-currency
                           commodity-list to-date-t64
                           5 15))
             (dates-list (dedupe-sorted-numbers
                          (map gnc:time64-end-day-time
                               (gnc:make-date-list
                                (time64-midday from-date-t64)
                                (time64-midday to-date-t64)
                                (gnc:deltasym-to-delta interval)))))
             (iso-date (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
             (date-isos (map (cut gnc-print-time64 <> iso-date) dates-list))
             (from-iso (car date-isos))
             (to-iso (last date-isos))
             (today-iso (gnc-print-time64 (gnc:get-today) iso-date))
             (cache-dir (gnc:benchmark-cache-dir))
             (date-string-list (map qof-print-date dates-list))
             (topl-accounts (filter
                             (lambda (a)
                               (or (investment-acct? a)
                                   (any show-acct? (gnc-account-get-descendants a))))
                             (gnc-account-get-children-sorted
                              (gnc-get-current-root-account))))
             (return-acct-set (let ((h (make-hash-table)))
                                (for-each (cut hash-set! h <> #t) return-accounts)
                                h))
             (work-done 0)
             (work-to-do 0))

        (define (collector->report-currency-amount c date)
          (gnc:gnc-monetary-amount
           (gnc:sum-collector-commodity
            c report-currency
            (lambda (a b) (exchange-fn a b date)))))

        ;; Resolve all accounts represented by a parent or leaf node.
        ;; When a parent has selected descendants, expand only those selected
        ;; descendants; when no descendant is selected, include all investment
        ;; descendants so selecting a parent node computes its value-weighted
        ;; subtree return.
        (define (expand-account-subtree acct)
          (let ((selected-descendants
                 (filter show-acct? (gnc-account-get-descendants acct))))
            (delete-duplicates
             (if (pair? selected-descendants)
                 (cons acct (append-map expand-account-subtree selected-descendants))
                 (cons acct (filter investment-acct?
                                    (gnc-account-get-descendants acct))))
             equal?)))

        ;; Compute Time-Weighted Return (TWR) series over dates-list for
        ;; account-set. Because market values and external cash flows are
        ;; summed across account-set (and internal transfers cancel), a
        ;; parent's return equals the value-weighted return of its children.
        ;; On dates with external cash flows, pre-cash-flow holdings are
        ;; valued at the cash-flow date's price (plus any standalone
        ;; income/expense transactions on that date) so stale or trade-vs-EOD
        ;; price differences do not distort returns on large deposits.
        (define (compute-twr-series account-set)
          (let ((t0 (car dates-list))
                (tn (last dates-list))
                (acct-set (make-hash-table))
                (seen-txns (make-hash-table))
                (cf-by-date (make-hash-table))
                (pre-ie-by-date (make-hash-table))
                (post-ie-by-date (make-hash-table)))
            (for-each (cut hash-set! acct-set <> #t) account-set)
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
                      (let* ((trans-curr (xaccTransGetCurrency trans))
                             (splits (xaccTransGetSplitList trans))
                             (cf-date (gnc:time64-end-day-time tx-date)))
                        (let loop-s ((rest splits) (va 0) (has-amt? #f) (ve 0))
                          (if (null? rest)
                              (when has-amt?
                                (let* ((same-sign? (or (and (> va 0) (> ve 0))
                                                       (and (< va 0) (< ve 0))))
                                       (cf-raw (if (or (zero? ve) same-sign?) 0 (- ve)))
                                       (ie-raw (if (zero? cf-raw) va (- va cf-raw)))
                                       (conv-amt
                                        (lambda (amt)
                                          (let ((mon (gnc:make-gnc-monetary trans-curr amt)))
                                            (gnc-numeric-convert
                                             (gnc:gnc-monetary-amount
                                              (exchange-fn mon report-currency cf-date))
                                             (gnc-commodity-get-fraction report-currency)
                                             GNC-RND-ROUND)))))
                                  (when (not (zero? cf-raw))
                                    (let ((cf-conv (conv-amt cf-raw)))
                                      (hashv-set! cf-by-date cf-date
                                                  (+ (or (hashv-ref cf-by-date cf-date) 0)
                                                     cf-conv))))
                                  (when (not (zero? ie-raw))
                                    (let ((ie-conv (conv-amt ie-raw))
                                          (target-tbl (if (> cf-raw 0)
                                                          post-ie-by-date
                                                          pre-ie-by-date)))
                                      (hashv-set! target-tbl cf-date
                                                  (+ (or (hashv-ref target-tbl cf-date) 0)
                                                     ie-conv))))))
                              (let* ((s (car rest))
                                     (sa (xaccSplitGetAccount s)))
                                (cond
                                 ((null? sa)
                                  (loop-s (cdr rest) va has-amt? ve))
                                 ((hash-ref acct-set sa)
                                  (if (zero? (xaccSplitGetAmount s))
                                      (loop-s (cdr rest) va has-amt? ve)
                                      (loop-s (cdr rest)
                                              (+ va (xaccSplitGetValue s))
                                              #t
                                              ve)))
                                 ((or (eqv? (xaccAccountGetType sa) ACCT-TYPE-TRADING)
                                      (hash-ref return-acct-set sa))
                                  (loop-s (cdr rest) va has-amt? ve))
                                 (else
                                  (loop-s (cdr rest) va has-amt?
                                          (+ ve (xaccSplitGetValue s))))))))))))
                (xaccAccountGetSplits acc)))
             account-set)

            (let* ((cf-dates (sort (hash-map->list (lambda (k v) k) cf-by-date) <))
                   (v-pre-by-date (make-hash-table))
                   (pre-zero-by-date (make-hash-table))
                   (eval-dates (dedupe-sorted-numbers
                                (sort (append dates-list cf-dates) <)))
                   (account-monetaries
                    (map
                     (lambda (acc)
                       (let ((comm (xaccAccountGetCommodity acc)))
                         (gnc:account-accumulate-at-dates
                          acc eval-dates
                          #:split->elt (lambda (s)
                                         (gnc:make-gnc-monetary
                                          comm (xaccSplitGetNoclosingBalance s)))
                          #:nosplit->elt (gnc:make-gnc-monetary comm 0))))
                     account-set))
                   (date-collectors
                    (apply map gnc:monetaries-add account-monetaries))
                   (zero-holdings-list
                    (map gnc-commodity-collector-allzero? date-collectors))
                   (values-list
                    (map collector->report-currency-amount
                         date-collectors eval-dates)))
              (when (pair? cf-dates)
                (let* ((pre-dates (map (lambda (d) (- (gnc:time64-start-day-time d) 1))
                                       cf-dates))
                       (pre-monetaries
                        (map
                         (lambda (acc)
                           (let ((comm (xaccAccountGetCommodity acc)))
                             (gnc:account-accumulate-at-dates
                              acc pre-dates
                              #:split->elt (lambda (s)
                                             (gnc:make-gnc-monetary
                                              comm (xaccSplitGetNoclosingBalance s)))
                              #:nosplit->elt (gnc:make-gnc-monetary comm 0))))
                         account-set))
                       (pre-collectors (apply map gnc:monetaries-add pre-monetaries))
                       (pre-zeros (map gnc-commodity-collector-allzero? pre-collectors))
                       (pre-values (map collector->report-currency-amount
                                        pre-collectors cf-dates)))
                  (for-each (cut hashv-set! v-pre-by-date <> <>) cf-dates pre-values)
                  (for-each (cut hashv-set! pre-zero-by-date <> <>) cf-dates pre-zeros)))
              (if (every zero? values-list)
                  #f
                  (let ((twr-by-date (make-hash-table)))
                    (hashv-set! twr-by-date (car eval-dates) 0.0)
                    (let loop ((dates (cdr eval-dates))
                               (vals (cdr values-list))
                               (zero-holds (cdr zero-holdings-list))
                               (v-prev (exact->inexact (car values-list)))
                               (growth 1.0))
                      (unless (null? dates)
                        (let* ((d (car dates))
                               (v (exact->inexact (car vals)))
                               (zero-hold? (car zero-holds))
                               (cf (exact->inexact (or (hashv-ref cf-by-date d) 0)))
                               (pre-ie (exact->inexact (or (hashv-ref pre-ie-by-date d) 0)))
                               (post-ie (exact->inexact (or (hashv-ref post-ie-by-date d) 0)))
                               (v-pre (exact->inexact (or (hashv-ref v-pre-by-date d) 0)))
                               (pre-zero? (hashv-ref pre-zero-by-date d))
                               (factor
                                (cond
                                 ((zero? cf)
                                  (cond
                                   ((and (> v-prev 0.0) (> v 0.0)) (/ v v-prev))
                                   ((and (> v-prev 0.0) (or zero-hold? (< v 0.0))) 0.0)
                                   (else 1.0)))
                                 ((and (> v-prev 0.0) zero-hold? (< cf 0.0))
                                  (max 0.0 (/ (- cf) v-prev)))
                                 ((> v-prev 0.0)
                                  (if (and (<= (+ v-pre pre-ie) 0.0)
                                           (> cf 0.0)
                                           (> (+ v-pre cf pre-ie post-ie) 0.0))
                                      (let ((f-pre (max 0.0 (/ v-pre v-prev)))
                                            (base-post (+ v-pre cf)))
                                        (* f-pre
                                           (max 0.0
                                                (/ (+ base-post pre-ie post-ie)
                                                   base-post))))
                                      (let* ((f-pre (max 0.0 (/ (+ v-pre pre-ie) v-prev)))
                                             (base-post (+ v-pre pre-ie cf))
                                             (f-post (if (and (not (zero? post-ie))
                                                              (> base-post 0.0))
                                                         (max 0.0 (/ (+ base-post post-ie)
                                                                     base-post))
                                                         1.0)))
                                        (* f-pre f-post))))
                                 ((and pre-zero? (> cf 0.0))
                                  (let ((total-ie (+ pre-ie post-ie)))
                                    (if (not (zero? total-ie))
                                        (max 0.0 (/ (+ cf total-ie) cf))
                                        1.0)))
                                 ((and (not (zero? post-ie)) (> (+ v-pre cf) 0.0))
                                  (let ((base-post (+ v-pre cf)))
                                    (max 0.0 (/ (+ base-post post-ie) base-post))))
                                 (else 1.0)))
                               (next-v-prev
                                (cond
                                 ((and (zero? cf) (> v-prev 0.0) (= v 0.0) (not zero-hold?))
                                  v-prev)
                                 ((and (not (zero? cf)) (<= v-prev 0.0) pre-zero? (> cf 0.0))
                                  (let ((basis (+ cf pre-ie post-ie)))
                                    (if (> basis 0.0) basis v)))
                                 (else v)))
                               (new-growth (* growth (max 0.0 factor))))
                          (hashv-set! twr-by-date d (- new-growth 1.0))
                          (loop (cdr dates) (cdr vals) (cdr zero-holds)
                                next-v-prev new-growth))))
                    (let ((twr-series (map (cut hashv-ref twr-by-date <>) dates-list))
                          (val-by-date (make-hash-table)))
                      (for-each (cut hashv-set! val-by-date <> <>)
                                eval-dates values-list)
                      (let* ((v0 (exact->inexact
                                  (or (hashv-ref val-by-date t0)
                                      (car values-list))))
                             (vn (exact->inexact
                                  (or (hashv-ref val-by-date tn)
                                      (last values-list))))
                             (cf-pairs
                              (filter-map
                               (lambda (d)
                                 (let ((amt (exact->inexact
                                             (or (hashv-ref cf-by-date d) 0))))
                                   (and (not (zero? amt))
                                        (cons d amt))))
                               cf-dates))
                             (net-cf (fold (lambda (p acc) (+ acc (cdr p)))
                                           0.0 cf-pairs))
                             (net-invested (+ v0 net-cf))
                             (total-profit (- vn net-invested))
                             (xirr-cfs
                              (append
                               (if (> (abs v0) 1e-9)
                                   (list (cons t0 (- v0)))
                                   '())
                               (map (lambda (p) (cons (car p) (- (cdr p))))
                                    cf-pairs)
                               (if (> (abs vn) 1e-9)
                                   (list (cons tn vn))
                                   '())))
                             (values-at-dates
                              (map (lambda (d)
                                     (exact->inexact
                                      (or (hashv-ref val-by-date d) 0.0)))
                                   dates-list))
                             (xirr (gnc:compute-xirr xirr-cfs)))
                        (cons twr-series
                              `((v0 . ,v0)
                                (vn . ,vn)
                                (net-invested . ,net-invested)
                                (total-profit . ,total-profit)
                                (values-at-dates . ,values-at-dates)
                                (xirr . ,xirr)
                                (xirr-cfs . ,xirr-cfs))))))))))

        (define (count-accounts current-depth accts)
          (fold
           (lambda (a sum)
             (+ sum 1
                (if (and (>= current-depth tree-depth) (show-acct? a))
                    0
                    (count-accounts (1+ current-depth)
                                    (gnc-account-get-children a)))))
           0 accts))

        (define (traverse-accounts current-depth accts)
          (let ((res '()))
            (for-each
             (lambda (a)
               (set! work-done (1+ work-done))
               (gnc:report-percent-done
                (min 80 (+ 20 (* 55 (/ work-done (max 1 work-to-do))))))
               (cond
                ((>= current-depth tree-depth)
                 (if (show-acct? a)
                     (let* ((target-accts (expand-account-subtree a))
                            (bundle (compute-twr-series target-accts)))
                       (when bundle
                         (set! res (cons (list a target-accts (car bundle) (cdr bundle))
                                         res))))
                     (set! res
                       (append (reverse (traverse-accounts
                                         (1+ current-depth)
                                         (gnc-account-get-children-sorted a)))
                               res))))
                (else
                 (when (show-acct? a)
                   (let* ((children (gnc-account-get-children a))
                          (selected-descendants
                           (filter show-acct? (gnc-account-get-descendants a)))
                          (target-accts
                           (if (and (null? selected-descendants) (pair? children))
                               (expand-account-subtree a)
                               (list a)))
                          (bundle (compute-twr-series target-accts)))
                     (when bundle
                       (set! res (cons (list a target-accts (car bundle) (cdr bundle))
                                       res)))))
                 (set! res
                   (append (reverse (traverse-accounts
                                     (1+ current-depth)
                                     (gnc-account-get-children-sorted a)))
                           res)))))
             accts)
            (reverse res)))

        (gnc:report-percent-done 15)
        (set! work-to-do (count-accounts 1 topl-accounts))
        (let* ((series-entries
                (cond
                 (macro-grouping-active?
                  (filter-map
                   (lambda (mg)
                     (let* ((mname (car mg))
                            (maccts (cdr mg))
                            (bundle (compute-twr-series maccts)))
                       (and bundle
                            (list 'macro #f mname (car bundle) maccts (cdr bundle)))))
                   macro-groups))
                 ((null? accounts) '())
                 (else
                  (map (lambda (e)
                         (list 'account (car e) (acct->name (car e))
                               (caddr e) (cadr e) (cadddr e)))
                       (traverse-accounts 1 topl-accounts)))))
               (total-accts
                (if (> (length series-entries) 1)
                    (delete-duplicates
                     (append-map (cut list-ref <> 4) series-entries)
                     equal?)
                    '()))
               (raw-total-bundle
                (and (pair? total-accts)
                     (compute-twr-series total-accts)))
               (portfolio-entries
                (if (and show-total? raw-total-bundle)
                    (append series-entries
                            (list (list 'total #f (G_ "Total Portfolio")
                                        (car raw-total-bundle) total-accts (cdr raw-total-bundle))))
                    series-entries))
               (missing-benchmarks '())
               (benchmark-entries
                (filter-map
                 (lambda (b)
                   (let* ((key (cadr b))
                          (label (caddr b))
                          (kind (cadddr b))
                          (cache-path (string-append cache-dir "/" key ".csv"))
                          (cached (read-benchmark-cache cache-path))
                          (f-start (car cached))
                          (f-end (cadr cached))
                          (rows (caddr cached))
                          (series (cond
                                   ((eq? kind 'cdi)
                                    (compute-cdi-return-series rows date-isos))
                                   ((eq? kind 'ipca)
                                    (gnc:compute-ipca-return-series rows date-isos))
                                   (else
                                    (compute-price-benchmark-series rows date-isos)))))
                     (when (benchmark-needs-fetch? f-start f-end from-iso to-iso today-iso)
                       (set! missing-benchmarks (cons label missing-benchmarks)))
                     (and series (list 'benchmark #f label series '()
                                       `((bench-kind . ,kind)
                                         (rows . ,rows))))))
                 enabled-benchmarks))
               (ipca-cache-data
                (let* ((ipca-path (string-append cache-dir "/IPCA.csv"))
                       (cached (read-benchmark-cache ipca-path))
                       (f-start (car cached))
                       (f-end (cadr cached))
                       (rows (caddr cached))
                       (series (gnc:compute-ipca-return-series rows date-isos)))
                  (when (and real-return?
                             (benchmark-needs-fetch? f-start f-end from-iso to-iso today-iso)
                             (not (member "IPCA" missing-benchmarks)))
                    (set! missing-benchmarks (cons "IPCA" missing-benchmarks)))
                  (list rows series)))
               (ipca-rows (car ipca-cache-data))
               (ipca-series (cadr ipca-cache-data))
               (has-ipca? (pair? ipca-series))
               (real-active? (and real-return? has-ipca?))
               (nom-entries (append portfolio-entries benchmark-entries))
               (all-data
                (if (not real-active?)
                    nom-entries
                    (let ((t0 (car dates-list)))
                      (map (lambda (entry)
                             (let* ((kind (car entry))
                                    (series (cadddr entry))
                                    (meta (list-ref entry 5))
                                    (defl-series (gnc:deflate-twr-series series ipca-series))
                                    (new-meta
                                     (if (eq? kind 'benchmark)
                                         meta
                                         (let* ((cfs (or (assoc-ref meta 'xirr-cfs) '()))
                                                (real-xirr (irc-deflate-xirr-cfs
                                                            cfs ipca-rows t0 iso-date)))
                                           (assq-set! (list-copy meta) 'xirr real-xirr)))))
                               (list (car entry) (cadr entry) (caddr entry)
                                     defl-series (list-ref entry 4) new-meta)))
                           nom-entries))))
               (banner-benchmarks
                (delete-duplicates
                 (append (map car enabled-benchmarks)
                         (if real-return? (list "IPCA") '()))
                 string=?)))
          (gnc:report-percent-done 85)

          (when (and macro-fallback? (not (eq? export-type 'csv)))
            (gnc:html-document-add-object!
             document
             (gnc:make-html-text
              (gnc:html-markup/attr
               "div"
               "style='margin-bottom:8px;padding:6px 10px;background:#fff8e1;border:1px solid #ffe082;border-radius:4px;font-size:0.9em;color:#5d4037;'"
               (G_ "No Asset Allocation Macro Classes found for this book. Open and configure the Asset Allocation report first - displaying selected accounts instead.")))))

          (when (and (pair? banner-benchmarks) (not (eq? export-type 'csv)))
            (let* ((fetch-specs banner-benchmarks)
                   (fetch-url (gnc:make-report-action-anchor
                               report-obj
                               (lambda ()
                                 (let ((msg (run-benchmark-fetch
                                             cache-dir from-iso to-iso fetch-specs)))
                                   (hashv-set! *benchmark-fetch-status*
                                               (gnc:report-id report-obj)
                                               msg)))))
                   (last-status (hashv-ref *benchmark-fetch-status*
                                           (gnc:report-id report-obj)))
                   (cache-summary
                    (if (null? missing-benchmarks)
                        (G_ "All selected benchmarks cached for this period.")
                        (format #f (G_ "Missing cached data for: ~a")
                                (string-join (reverse missing-benchmarks) ", "))))
                   (real-fallback-note
                    (if (and real-return? (not real-active?))
                        (G_ " - displaying nominal returns until IPCA is fetched")
                        ""))
                   (status-text (if last-status
                                    (string-append last-status " — " cache-summary real-fallback-note)
                                    (string-append cache-summary real-fallback-note))))
              (gnc:html-document-add-object!
               document
               (gnc:make-html-text
                (gnc:html-markup/attr
                 "div"
                 "style='margin-bottom:8px;padding:6px 10px;background:#f5f5f5;border:1px solid #ddd;border-radius:4px;font-size:0.9em;'"
                 (gnc:html-markup/attr
                  "a"
                  (format #f "href=~s style='display:inline-block;padding:4px 10px;background:#0074D9;color:#ffffff;text-decoration:none;border-radius:3px;font-weight:bold;margin-right:10px;'"
                          fetch-url)
                  (G_ "Fetch / Update Benchmarks"))
                 (gnc:html-markup/attr "span" "style='color:#333333;'" status-text))))))

          (cond
           ((null? all-data)
            (gnc:html-document-add-object!
             document
             (gnc:html-make-empty-data-warning
              report-title (gnc:report-id report-obj))))

           (else
            (let* ((series-names (map caddr all-data))
                   (series-values (map cadddr all-data))
                   (list-of-rows (apply zip series-values))
                   (series-colors (gnc:assign-colors (length all-data)))
                   (cdi-entry
                    (or (find (lambda (e)
                                (and (eq? (car e) 'benchmark)
                                     (eq? (assoc-ref (list-ref e 5) 'bench-kind) 'cdi)))
                              all-data)
                        #f))
                   (raw-rf-series
                    (or (and cdi-entry (cadddr cdi-entry))
                        (let* ((cdi-path (string-append cache-dir "/CDI.csv"))
                               (cdi-cached (read-benchmark-cache cdi-path))
                               (cdi-rows (caddr cdi-cached)))
                          (and (pair? cdi-rows)
                               (let ((nom-cdi (compute-cdi-return-series cdi-rows date-isos)))
                                 (if (and nom-cdi real-active?)
                                     (gnc:deflate-twr-series nom-cdi ipca-series)
                                     nom-cdi))))))
                   (rf-series raw-rf-series)
                   (market-bench-entry
                    (or (find (lambda (e) (string=? (caddr e) "IBOVESPA"))
                              all-data)
                        (find (lambda (e) (string=? (caddr e) (G_ "S&P 500 (BRL)")))
                              all-data)
                        (find (lambda (e)
                                (and (eq? (car e) 'benchmark)
                                     (eq? (assoc-ref (list-ref e 5) 'bench-kind) 'price)))
                              all-data)))
                   (market-bench-label (and market-bench-entry (caddr market-bench-entry)))
                   (market-bench-series (and market-bench-entry (cadddr market-bench-entry)))
                   (metrics-list
                    (map (lambda (entry)
                           (gnc:compute-return-risk-metrics
                            (cadddr entry) dates-list rf-series market-bench-series))
                         all-data))
                   (main-px
                    (if (and (pair? height) (eq? (car height) 'pixels))
                        (max 280 (inexact->exact (round (cdr height))))
                        (max 360 (inexact->exact (round (* 5.0 (if (pair? height) (cdr height) 100.0)))))))
                   (sub-px (max 280 (inexact->exact (round (* 0.68 main-px)))))
                   (irc-wid (symbol->string (gensym "irc")))
                   (capture-chart-js
                    (lambda (kind)
                      (string-append
                       "</div>\n<script type='text/javascript'>(function(){"
                       "window.__ircCharts=window.__ircCharts||{};"
                       "var cv=document.querySelector(\"[data-irc-wid='" irc-wid "'][data-irc-chart='" kind "'] canvas\");"
                       "if(cv&&typeof Chart==='function'&&Chart.instances){"
                       "var ks=Object.keys(Chart.instances);"
                       "for(var i=0;i<ks.length;i++){var ci=Chart.instances[ks[i]];"
                       "if(ci&&ci.canvas===cv){window.__ircCharts['" irc-wid ":" kind "']=ci;break;}}"
                       "}"
                       "})();</script>\n"))))

              (gnc:html-chart-set-type! chart 'line)
              (gnc:html-chart-set-title!
               chart (list (if real-active?
                               (string-append report-title (G_ " (Real / IPCA)"))
                               report-title)
                           (gnc-date-interval-format from-date-t64 to-date-t64)))
              (gnc:html-chart-set-width! chart width)
              (gnc:html-chart-set-height! chart (cons 'pixels main-px))
              (gnc:html-chart-set-tooltip-mode!
               chart (if tooltip-indexed 'index 'point))
              (gnc:html-chart-set-tooltip-non-zero-only!
               chart tooltip-non-zero-only)
              (gnc:html-chart-set-tooltip-caretpadding-from-prefs!
               chart #t tooltip-indexed)
              (gnc:html-chart-set-data-labels! chart date-string-list)
              (gnc:html-chart-set-y-axis-label!
               chart (if real-active? (G_ "Real Return (%)") (G_ "Return (%)")))
              (gnc:html-chart-set-grid?! chart y-grid)
              (gnc:html-chart-set! chart '(options scales yAxes (0) gridLines zeroLineColor) "#64748b")
              (gnc:html-chart-set! chart '(options scales yAxes (0) gridLines zeroLineWidth) 1.6)
              (gnc:html-chart-set-format-style! chart "percent")
              (gnc:html-chart-set-currency-iso!
               chart (gnc-commodity-get-mnemonic report-currency))
              (gnc:html-chart-set-currency-symbol!
               chart (gnc-commodity-get-nice-symbol report-currency))

              (for-each
               (lambda (entry label color)
                 (let* ((kind (car entry))
                        (acct (cadr entry))
                        (twr (cadddr entry))
                        (urls (cond
                               ((not (eq? kind 'account)) #f)
                               ((or (null? (gnc-account-get-children acct))
                                    (>= tree-depth 6))
                                (gnc:account-anchor-text acct))
                               (else
                                (gnc:make-report-anchor
                                 investment-return-chart-uuid report-obj
                                 (list
                                  (list gnc:pagename-accounts optname-accounts
                                        (cons acct (gnc-account-get-children acct)))
                                  (list gnc:pagename-accounts optname-levels
                                        (1+ tree-depth))
                                  (list gnc:pagename-general
                                        gnc:optname-reportname
                                        (acct->name acct))))))))
                   (cond
                    ((eq? kind 'benchmark)
                     (gnc:html-chart-add-data-series!
                      chart label twr color
                      'fill #f
                      'borderWidth line-width
                      'borderDash '(6 4)))
                    (urls
                     (gnc:html-chart-add-data-series!
                      chart label twr color
                      'fill #f
                      'borderWidth line-width
                      'urls urls))
                    (else
                     (gnc:html-chart-add-data-series!
                      chart label twr color
                      'fill #f
                      'borderWidth line-width)))))
               all-data
               series-names
               series-colors)

              (gnc:report-percent-done 95)
              (let ((has-total-or-bench?
                     (any (lambda (e) (memq (car e) '(total benchmark))) all-data))
                    (has-acct-or-macro?
                     (any (lambda (e) (memq (car e) '(account macro))) all-data)))
                (unless (eq? export-type 'csv)
                  (gnc:html-document-add-object!
                   document
                   (gnc:make-html-text
                    (string-append
                     "<style type='text/css'>\n"
                     ".irc-ctrlbar { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; border:1px solid #d9dee3; background:#fffdf6; border-radius:6px; padding:8px 12px; margin:8px 0 12px 0; font-family:sans-serif; font-size:0.85em; }\n"
                     ".irc-bar-grp { display:flex; flex-wrap:wrap; align-items:center; gap:6px; }\n"
                     ".irc-bar-lbl { font-weight:600; color:#475569; margin-right:2px; }\n"
                     ".irc-btn-group { display:inline-flex; border:1px solid #cbd5e1; border-radius:4px; overflow:hidden; background:#ffffff; }\n"
                     ".irc-btn-group button { border:none; border-right:1px solid #cbd5e1; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.88em; font-weight:600; cursor:pointer; }\n"
                     ".irc-btn-group button:last-child { border-right:none; }\n"
                     ".irc-btn-group button:hover { background:#eff6ff; }\n"
                     ".irc-btn-group button.active { background:#1d4ed8; color:#ffffff; }\n"
                     ".irc-btn-group button:disabled { opacity:0.45; cursor:not-allowed; }\n"
                     ".irc-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; margin-bottom:14px; box-sizing:border-box; }\n"
                     ".irc-card > div { position:relative; }\n"
                     "#risk-return-summary-table, #return-attribution-table { border:1px solid #e5e7eb; background:#ffffff; font-family:sans-serif; }\n"
                     "#risk-return-summary-table th, #return-attribution-table th { background:#f8fafc; color:#334155; border-bottom:1px solid #cbd5e1; padding:6px 8px; white-space:nowrap; }\n"
                     "#risk-return-summary-table th.irc-sort-hdr { cursor:pointer; user-select:none; }\n"
                     "#risk-return-summary-table th.irc-sort-hdr:hover { background:#eff6ff; }\n"
                     "#risk-return-summary-table td, #return-attribution-table td { border-bottom:1px solid #f1f5f9; padding:5px 8px; }\n"
                     ".irc-pos { color:#15803d; font-weight:600; }\n"
                     ".irc-neg { color:#b91c1c; font-weight:600; }\n"
                     "</style>\n"
                     "<div class='irc-ctrlbar' id='" irc-wid "-ctrlbar'>\n"
                     "  <div class='irc-bar-grp'>\n"
                     "    <span class='irc-bar-lbl'>" (gnc:html-string-sanitize (G_ "Window:")) "</span>\n"
                     "    <div class='irc-btn-group'>\n"
                     "      <button type='button' data-irc-range='6m'>6M</button>\n"
                     "      <button type='button' data-irc-range='1y'>1Y</button>\n"
                     "      <button type='button' data-irc-range='3y'>3Y</button>\n"
                     "      <button type='button' data-irc-range='5y'>5Y</button>\n"
                     "      <button type='button' data-irc-range='ytd'>YTD</button>\n"
                     "      <button type='button' data-irc-range='all' class='active'>" (gnc:html-string-sanitize (G_ "All")) "</button>\n"
                     "    </div>\n"
                     "  </div>\n"
                     "  <div class='irc-bar-grp'>\n"
                     "    <div class='irc-btn-group'>\n"
                     "      <button type='button' id='" irc-wid "-mode-real'"
                     (if real-active? " class='active'" "")
                     (if has-ipca? "" " disabled='disabled'") ">"
                     (gnc:html-string-sanitize (G_ "Real (IPCA)")) "</button>\n"
                     "      <button type='button' id='" irc-wid "-mode-nom'"
                     (if real-active? "" " class='active'") ">"
                     (gnc:html-string-sanitize (G_ "Nominal")) "</button>\n"
                     "    </div>\n"
                     (if (and has-total-or-bench? has-acct-or-macro?)
                         (string-append
                          "    <div class='irc-btn-group'>\n"
                          "      <button type='button' data-irc-series='all' class='active'>"
                          (gnc:html-string-sanitize (G_ "All Series")) "</button>\n"
                          "      <button type='button' data-irc-series='focus'>"
                          (gnc:html-string-sanitize (G_ "Total + Benchmarks")) "</button>\n"
                          "    </div>\n")
                         "")
                     "  </div>\n"
                     "</div>\n"
                     "<div class='irc-card' data-irc-wid='" irc-wid "' data-irc-chart='main'>\n"))))
                (gnc:html-document-add-object! document chart)
                (unless (eq? export-type 'csv)
                  (gnc:html-document-add-object!
                   document (gnc:make-html-text (capture-chart-js "main"))))

                (when (and show-drawdown? (not (eq? export-type 'csv)))
                  (let* ((dd-chart (gnc:make-html-chart))
                         (dd-height (cons 'pixels sub-px)))
                    (gnc:html-chart-set-type! dd-chart 'line)
                    (gnc:html-chart-set-title!
                     dd-chart (list (G_ "Underwater Drawdown")
                                    (gnc-date-interval-format from-date-t64 to-date-t64)))
                    (gnc:html-chart-set-width! dd-chart width)
                    (gnc:html-chart-set-height! dd-chart dd-height)
                    (gnc:html-chart-set-tooltip-mode!
                     dd-chart (if tooltip-indexed 'index 'point))
                    (gnc:html-chart-set-tooltip-non-zero-only!
                     dd-chart tooltip-non-zero-only)
                    (gnc:html-chart-set-tooltip-caretpadding-from-prefs!
                     dd-chart #t tooltip-indexed)
                    (gnc:html-chart-set-data-labels! dd-chart date-string-list)
                    (gnc:html-chart-set-y-axis-label! dd-chart (G_ "Drawdown (%)"))
                    (gnc:html-chart-set-grid?! dd-chart y-grid)
                    (gnc:html-chart-set-format-style! dd-chart "percent")
                    (gnc:html-chart-set-currency-iso!
                     dd-chart (gnc-commodity-get-mnemonic report-currency))
                    (gnc:html-chart-set-currency-symbol!
                     dd-chart (gnc-commodity-get-nice-symbol report-currency))
                    (gnc:html-chart-set! dd-chart '(options scales yAxes (0) ticks max) 0)
                    (for-each
                     (lambda (entry label color metrics)
                       (let* ((kind (car entry))
                              (dd-info (assoc-ref metrics 'drawdown))
                              (dd-series (assoc-ref dd-info 'series)))
                         (if (eq? kind 'benchmark)
                             (gnc:html-chart-add-data-series!
                              dd-chart label dd-series color
                              'fill #f
                              'borderWidth line-width
                              'borderDash '(6 4))
                             (gnc:html-chart-add-data-series!
                              dd-chart label dd-series color
                              'fill "origin"
                              'backgroundColor (irc-hex->rgba color 0.12)
                              'borderWidth line-width))))
                     all-data
                     series-names
                     series-colors
                     metrics-list)
                    (gnc:html-document-add-object!
                     document (gnc:make-html-text
                               (string-append "<div class='irc-card' data-irc-wid='" irc-wid "' data-irc-chart='dd'>\n")))
                    (gnc:html-document-add-object! document dd-chart)
                    (gnc:html-document-add-object!
                     document (gnc:make-html-text (capture-chart-js "dd")))))

                (let ((window-months
                       (case rolling-window
                         ((6m) 6)
                         ((12m) 12)
                         ((24m) 24)
                         (else #f))))
                  (when (and window-months (not (eq? export-type 'csv)))
                    (let* ((rolling-entries
                            (filter-map
                             (lambda (entry label color)
                               (let ((r (gnc:compute-rolling-return-series
                                         (cadddr entry) dates-list window-months)))
                                 (and r (list entry label color (car r) (cdr r)))))
                             all-data
                             series-names
                             series-colors)))
                      (when (pair? rolling-entries)
                        (let* ((roll-dates (cadddr (car rolling-entries)))
                               (roll-date-strs (map qof-print-date roll-dates))
                               (roll-chart (gnc:make-html-chart))
                               (roll-height (cons 'pixels sub-px)))
                          (gnc:html-chart-set-type! roll-chart 'line)
                          (gnc:html-chart-set-title!
                           roll-chart
                           (list (format #f (G_ "Rolling ~a-Month Return~a")
                                         window-months
                                         (if real-active? (G_ " (Real / IPCA)") ""))
                                 (gnc-date-interval-format from-date-t64 to-date-t64)))
                          (gnc:html-chart-set-width! roll-chart width)
                          (gnc:html-chart-set-height! roll-chart roll-height)
                          (gnc:html-chart-set-tooltip-mode!
                           roll-chart (if tooltip-indexed 'index 'point))
                          (gnc:html-chart-set-tooltip-non-zero-only!
                           roll-chart tooltip-non-zero-only)
                          (gnc:html-chart-set-tooltip-caretpadding-from-prefs!
                           roll-chart #t tooltip-indexed)
                          (gnc:html-chart-set-data-labels! roll-chart roll-date-strs)
                          (gnc:html-chart-set-y-axis-label!
                           roll-chart (if real-active?
                                          (G_ "Real Rolling Return (%)")
                                          (G_ "Rolling Return (%)")))
                          (gnc:html-chart-set-grid?! roll-chart y-grid)
                          (gnc:html-chart-set! roll-chart '(options scales yAxes (0) gridLines zeroLineColor) "#64748b")
                          (gnc:html-chart-set! roll-chart '(options scales yAxes (0) gridLines zeroLineWidth) 1.6)
                          (gnc:html-chart-set-format-style! roll-chart "percent")
                          (gnc:html-chart-set-currency-iso!
                           roll-chart (gnc-commodity-get-mnemonic report-currency))
                          (gnc:html-chart-set-currency-symbol!
                           roll-chart (gnc-commodity-get-nice-symbol report-currency))
                          (for-each
                           (lambda (re)
                             (let* ((entry (car re))
                                    (label (cadr re))
                                    (color (caddr re))
                                    (rvals (list-ref re 4))
                                    (rlen (length roll-dates)))
                               (when (= (length rvals) rlen)
                                 (if (eq? (car entry) 'benchmark)
                                     (gnc:html-chart-add-data-series!
                                      roll-chart label rvals color
                                      'fill #f
                                      'borderWidth line-width
                                      'borderDash '(6 4))
                                     (gnc:html-chart-add-data-series!
                                      roll-chart label rvals color
                                      'fill #f
                                      'borderWidth line-width)))))
                           rolling-entries)
                          (gnc:html-document-add-object!
                           document (gnc:make-html-text
                                     (string-append "<div class='irc-card' data-irc-wid='" irc-wid "' data-irc-chart='roll'>\n")))
                          (gnc:html-document-add-object! document roll-chart)
                          (gnc:html-document-add-object!
                           document (gnc:make-html-text (capture-chart-js "roll")))))))))

              (when show-table?
                (let ((table (gnc:make-html-table)))
                  (gnc:html-table-set-style!
                   table "table"
                   'attribute (list "border" 0)
                   'attribute (list "cellspacing" 0)
                   'attribute (list "cellpadding" 4))
                  (gnc:html-table-set-col-headers!
                   table (cons (G_ "Date") series-names))
                  (for-each
                   (lambda (date row)
                     (gnc:html-table-append-row!
                      table
                      (cons date
                            (map (lambda (val)
                                   (gnc:make-html-table-cell/markup
                                    "number-cell"
                                    (format #f "~,2f%" (* 100.0 val))))
                                 row))))
                   date-string-list
                   list-of-rows)
                  (gnc:html-document-add-object! document table)))

              (when (and show-summary? (not (eq? export-type 'csv)))
                (let ((summary-table (gnc:make-html-table))
                      (base-headers
                       (list (G_ "Series")
                             (G_ "TWR")
                             (G_ "CAGR")
                             (G_ "MWRR (XIRR)")
                             (G_ "Net Invested")
                             (G_ "Total Profit")
                             (G_ "Volatility (Ann.)")
                             (G_ "Sharpe")
                             (G_ "Sortino")
                             (G_ "% of CDI")))
                      (bench-headers
                       (if market-bench-label
                           (list (format #f (G_ "Beta (vs ~a)") market-bench-label)
                                 (G_ "Alpha (Ann.)"))
                           '()))
                      (tail-headers
                       (list (G_ "Max Drawdown")
                             (G_ "Drawdown Recovery"))))
                  (gnc:html-document-add-object!
                   document
                   (gnc:make-html-text
                    (gnc:html-markup/attr
                     "h3"
                     "style='margin-top:16px;margin-bottom:6px;'"
                     (G_ "Risk and Return Summary"))))
                  (gnc:html-table-set-style!
                   summary-table "table"
                   'attribute (list "id" "risk-return-summary-table")
                   'attribute (list "border" 0)
                   'attribute (list "cellspacing" 0)
                   'attribute (list "cellpadding" 5)
                   'attribute (list "style" "border-collapse:collapse;font-size:0.92em;margin-bottom:6px;width:100%;"))
                  (gnc:html-table-set-col-headers!
                   summary-table (append base-headers bench-headers tail-headers))
                  (for-each
                   (lambda (entry label metrics)
                     (let* ((kind (car entry))
                            (meta (list-ref entry 5))
                            (is-port-total? (eq? kind 'total))
                            (bench? (eq? kind 'benchmark))
                            (lbl-tag (if is-port-total? "total-label-cell" "text-cell"))
                            (num-tag (if is-port-total? "total-number-cell" "number-cell"))
                            (num-cell (lambda (s)
                                        (gnc:make-html-table-cell/markup num-tag s)))
                            (mon-cell (lambda (v)
                                        (if (and (not bench?) (irc-valid-real? v))
                                            (gnc:make-html-table-cell/markup
                                             num-tag
                                             (irc-float->monetary report-currency v))
                                            (gnc:make-html-table-cell/markup num-tag "—"))))
                            (xirr (and (not bench?) (assoc-ref meta 'xirr)))
                            (net-inv (and (not bench?) (assoc-ref meta 'net-invested)))
                            (profit (and (not bench?) (assoc-ref meta 'total-profit)))
                            (dd-info (assoc-ref metrics 'drawdown))
                            (row-cells
                             (append
                              (list
                               (gnc:make-html-table-cell/markup lbl-tag label)
                               (num-cell (irc-fmt-pct (assoc-ref metrics 'total-return) #f))
                               (num-cell (irc-fmt-pct (assoc-ref metrics 'cagr)))
                               (num-cell (if bench? "—" (irc-fmt-pct xirr)))
                               (mon-cell net-inv)
                               (mon-cell profit)
                               (num-cell (irc-fmt-pct (assoc-ref metrics 'volatility)))
                               (num-cell (irc-fmt-ratio (assoc-ref metrics 'sharpe)))
                               (num-cell (irc-fmt-ratio (assoc-ref metrics 'sortino)))
                               (num-cell (irc-fmt-pct-cdi (assoc-ref metrics 'pct-of-cdi))))
                              (if market-bench-label
                                  (list
                                   (num-cell (irc-fmt-ratio (assoc-ref metrics 'beta)))
                                   (num-cell (irc-fmt-pct (assoc-ref metrics 'alpha))))
                                  '())
                              (list
                               (num-cell (irc-fmt-pct (assoc-ref metrics 'max-drawdown) #f))
                               (gnc:make-html-table-cell/markup
                                lbl-tag
                                (irc-fmt-recovery dd-info iso-date))))))
                       (gnc:html-table-append-row! summary-table row-cells)))
                   all-data
                   series-names
                   metrics-list)
                  (gnc:html-document-add-object! document summary-table)
                  (let ((basis-note (if real-active?
                                        (G_ "Return basis: Real (IPCA-adjusted); Net Invested and Total Profit in nominal currency | ")
                                        ""))
                        (rf-note (if rf-series
                                     (G_ "Risk-free rate: CDI (cached)")
                                     (G_ "Risk-free rate: 0.00% (CDI not cached for this period)")))
                        (bench-note (if market-bench-label
                                        (format #f (G_ " | Beta and Alpha computed against ~a.")
                                                market-bench-label)
                                        ""))
                        (cf-note (G_ " | Net Invested = Starting Value + Net External Cash Flows; Total Profit = Ending Value - Net Invested.")))
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup/attr
                       "div"
                       "style='font-size:0.84em;color:#555555;margin-bottom:12px;'"
                       (string-append basis-note rf-note bench-note cf-note)))))))

              (when (and show-heatmap?
                         (not (eq? export-type 'csv))
                         (memq interval '(DayDelta WeekDelta TwoWeekDelta MonthDelta)))
                (let* ((hm-entry
                        (or (find (lambda (e) (eq? (car e) 'total)) all-data)
                            (find (lambda (e) (eq? (car e) 'account)) all-data)
                            (car all-data)))
                       (hm-label (caddr hm-entry))
                       (hm-matrix (gnc:compute-monthly-returns-matrix
                                   (cadddr hm-entry) dates-list))
                       (cdi-matrix (and rf-series
                                        (gnc:compute-monthly-returns-matrix
                                         rf-series dates-list)))
                       (cdi-by-year
                        (let ((h (make-hash-table)))
                          (when cdi-matrix
                            (for-each
                             (lambda (row)
                               (hashv-set! h (assoc-ref row 'year)
                                           (assoc-ref row 'annual)))
                             cdi-matrix))
                          h)))
                  (when (pair? hm-matrix)
                    (gnc:html-document-add-object!
                     document
                     (gnc:make-html-text
                      (gnc:html-markup/attr
                       "h3"
                       "style='margin-top:16px;margin-bottom:6px;'"
                       (format #f (G_ "Monthly Returns Heatmap - ~a~a")
                               hm-label
                               (if real-active? (G_ " (Real / IPCA)") "")))))
                    (let ((hm-table (gnc:make-html-table))
                          (headers
                           (append
                            (list (G_ "Year")
                                  (G_ "Jan") (G_ "Feb") (G_ "Mar") (G_ "Apr")
                                  (G_ "May") (G_ "Jun") (G_ "Jul") (G_ "Aug")
                                  (G_ "Sep") (G_ "Oct") (G_ "Nov") (G_ "Dec")
                                  (G_ "Year Total"))
                            (if rf-series
                                (list (G_ "CDI") (G_ "vs CDI"))
                                '()))))
                      (gnc:html-table-set-style!
                       hm-table "table"
                       'attribute (list "id" "monthly-returns-heatmap-table")
                       'attribute (list "border" 0)
                       'attribute (list "cellspacing" 0)
                       'attribute (list "cellpadding" 4)
                       'attribute (list "style" "border-collapse:collapse;font-size:0.88em;margin-bottom:14px;width:100%;"))
                      (gnc:html-table-set-col-headers! hm-table headers)
                      (for-each
                       (lambda (yrow)
                         (let* ((yr (assoc-ref yrow 'year))
                                (months (assoc-ref yrow 'months))
                                (ann (assoc-ref yrow 'annual))
                                (cdi-ann (and rf-series (hashv-ref cdi-by-year yr)))
                                (vs-cdi (and ann cdi-ann (- ann cdi-ann)))
                                (yr-cell (gnc:make-html-table-cell
                                          (number->string yr)))
                                (m-cells (map (lambda (v) (irc-heatmap-cell v 0.05 #f))
                                              months))
                                (ann-cell (irc-heatmap-cell ann 0.20 #t))
                                (extra-cells
                                 (if rf-series
                                     (list
                                      (let ((c (gnc:make-html-table-cell
                                                (irc-fmt-pct cdi-ann #f))))
                                        (gnc:html-table-cell-set-style!
                                         c "td" 'attribute
                                         (list "style" "text-align:right;padding:4px 6px;border:1px solid #e5e5e5;background:#f7f7f7;"))
                                        c)
                                      (irc-heatmap-cell vs-cdi 0.20 #t))
                                     '())))
                           (gnc:html-table-cell-set-style!
                            yr-cell "td" 'attribute
                            (list "style" "font-weight:bold;padding:4px 6px;border:1px solid #e5e5e5;background:#f5f5f5;"))
                           (gnc:html-table-append-row!
                            hm-table
                            (append (list yr-cell) m-cells (list ann-cell) extra-cells))))
                       hm-matrix)
                      (gnc:html-document-add-object! document hm-table)))))

              (when (and show-attribution?
                         (not (eq? export-type 'csv))
                         raw-total-bundle)
                (let* ((sleeve-entries
                        (filter (lambda (e) (memq (car e) '(account macro)))
                                all-data))
                       (eff-total-twr
                        (let ((raw-twr (car raw-total-bundle)))
                          (if real-active?
                              (gnc:deflate-twr-series raw-twr ipca-series)
                              raw-twr)))
                       (attrib-res
                        (and (>= (length sleeve-entries) 2)
                             (gnc:compute-return-attribution
                              (map caddr sleeve-entries)
                              (map cadddr sleeve-entries)
                              (map (lambda (e)
                                     (or (assoc-ref (list-ref e 5) 'values-at-dates)
                                         (make-list (length dates-list) 0.0)))
                                   sleeve-entries)
                              (map (lambda (e)
                                     (or (assoc-ref (list-ref e 5) 'total-profit) 0.0))
                                   sleeve-entries)
                              eff-total-twr))))
                  (when attrib-res
                    (let* ((sleeves (assoc-ref attrib-res 'sleeves))
                           (tot-ret (assoc-ref attrib-res 'totalReturn))
                           (residual (assoc-ref attrib-res 'residual))
                           (tot-profit (assoc-ref attrib-res 'totalProfit))
                           (atbl (gnc:make-html-table))
                           (sleeve-col-title
                            (if macro-grouping-active?
                                (G_ "Macro Class")
                                (G_ "Account"))))
                      (gnc:html-document-add-object!
                       document
                       (gnc:make-html-text
                        (gnc:html-markup/attr
                         "h3"
                         "style='margin-top:16px;margin-bottom:6px;'"
                         (format #f (G_ "Performance Attribution (Return Contribution)~a")
                                 (if real-active? (G_ " (Real / IPCA)") "")))))
                      (gnc:html-table-set-style!
                       atbl "table"
                       'attribute (list "id" "return-attribution-table")
                       'attribute (list "border" 0)
                       'attribute (list "cellspacing" 0)
                       'attribute (list "cellpadding" 5)
                       'attribute (list "style" "border-collapse:collapse;font-size:0.92em;margin-bottom:6px;width:100%;"))
                      (gnc:html-table-set-col-headers!
                       atbl
                       (list sleeve-col-title
                             (G_ "Avg Weight")
                             (G_ "End Weight")
                             (G_ "Sleeve TWR")
                             (G_ "Return Contribution")
                             (G_ "Share of Return")
                             (G_ "Total Profit")))
                      (for-each
                       (lambda (sl)
                         (let* ((sname (assoc-ref sl 'name))
                                (avg-w (assoc-ref sl 'avgWeight))
                                (end-w (assoc-ref sl 'endWeight))
                                (stwr (assoc-ref sl 'sleeveTwr))
                                (contrib (assoc-ref sl 'contribution))
                                (share (assoc-ref sl 'shareOfReturn))
                                (profit (assoc-ref sl 'profit)))
                           (gnc:html-table-append-row!
                            atbl
                            (list
                             (gnc:make-html-table-cell/markup "text-cell" sname)
                             (gnc:make-html-table-cell/markup "number-cell" (irc-fmt-pct avg-w #f))
                             (gnc:make-html-table-cell/markup "number-cell" (irc-fmt-pct end-w #f))
                             (gnc:make-html-table-cell/markup "number-cell" (irc-fmt-pct stwr #f))
                             (irc-attrib-signed-pct-cell contrib)
                             (gnc:make-html-table-cell/markup "number-cell" (irc-fmt-pct share #f))
                             (gnc:make-html-table-cell/markup
                              "number-cell"
                              (irc-float->monetary report-currency profit))))))
                       sleeves)
                      (when (>= (abs residual) 0.0005)
                        (let ((res-share (if (> (abs tot-ret) 1e-6)
                                             (/ residual tot-ret)
                                             #f)))
                          (gnc:html-table-append-row!
                           atbl
                           (list
                            (gnc:make-html-table-cell/markup
                             "text-cell" (G_ "Intra-period Timing"))
                            (gnc:make-html-table-cell/markup "number-cell" "—")
                            (gnc:make-html-table-cell/markup "number-cell" "—")
                            (gnc:make-html-table-cell/markup "number-cell" "—")
                            (irc-attrib-signed-pct-cell residual)
                            (gnc:make-html-table-cell/markup
                             "number-cell" (irc-fmt-pct res-share #f))
                            (gnc:make-html-table-cell/markup "number-cell" "—")))))
                      (gnc:html-table-append-row/markup!
                       atbl "grand-total"
                       (list
                        (gnc:make-html-table-cell/markup
                         "total-label-cell" (G_ "Total Portfolio"))
                        (gnc:make-html-table-cell/markup "total-number-cell" "100.00%")
                        (gnc:make-html-table-cell/markup "total-number-cell" "100.00%")
                        (gnc:make-html-table-cell/markup
                         "total-number-cell" (irc-fmt-pct tot-ret #f))
                        (gnc:make-html-table-cell/markup
                         "total-number-cell" (irc-fmt-pct tot-ret #f))
                        (gnc:make-html-table-cell/markup
                         "total-number-cell"
                         (if (> (abs tot-ret) 1e-6) "100.00%" "—"))
                        (gnc:make-html-table-cell/markup
                         "total-number-cell"
                         (irc-float->monetary report-currency tot-profit))))
                      (gnc:html-document-add-object! document atbl)
                      (gnc:html-document-add-object!
                       document
                       (gnc:make-html-text
                        (gnc:html-markup/attr
                         "div"
                         "style='font-size:0.84em;color:#555555;margin-bottom:12px;'"
                         (G_ "Multi-period additive attribution computed using Carino (1999) logarithmic linking over evaluation intervals."))))))))

              (unless (eq? export-type 'csv)
                (let* ((roll-m (case rolling-window ((6m) 6) ((12m) 12) ((24m) 24) (else 0)))
                       (series-json
                        (list->vector
                         (map (lambda (nentry label)
                                (let* ((kind (symbol->string (car nentry)))
                                       (nom-s (cadddr nentry))
                                       (real-s (if has-ipca?
                                                   (gnc:deflate-twr-series nom-s ipca-series)
                                                   #f)))
                                  `((label . ,label)
                                    (kind . ,kind)
                                    (nomTwr . ,(list->vector nom-s))
                                    (realTwr . ,(if real-s (list->vector real-s) #f)))))
                              nom-entries series-names)))
                       (ui-payload
                        `((wid . ,irc-wid)
                          (reportId . ,(if (integer? (gnc:report-id report-obj)) (gnc:report-id report-obj) #f))
                          (optSectionBench . ,pagename-benchmarks)
                          (optRealName . ,optname-real-return)
                          (baseTitle . ,report-title)
                          (realSuffix . ,(G_ " (Real / IPCA)"))
                          (realYAxis . ,(G_ "Real Return (%)"))
                          (nomYAxis . ,(G_ "Return (%)"))
                          (hasIpca . ,(if has-ipca? #t #f))
                          (initialReal . ,(if real-active? #t #f))
                          (rollingMonths . ,roll-m)
                          (dateLabels . ,(list->vector date-string-list))
                          (dateIsos . ,(list->vector date-isos))
                          (series . ,series-json)))
                       (ui-json (gnc:substring-replace
                                 (scm->json-string ui-payload #:pretty #f)
                                 "</" "<\\/"))
                       (ui-js
                        (string-append
                         "<script type='text/javascript'>\n"
                         "(function() {\n"
                         "var investmentReturnUiData = " ui-json ";\n"
                         "// END_INVESTMENT_RETURN_UI_DATA\n"
                         "var D = investmentReturnUiData;\n"
                         "var ctrlBar = document.getElementById(D.wid + '-ctrlbar') || document.querySelector('.irc-ctrlbar');\n"
                         "var realMode = !!D.initialReal && !!D.hasIpca;\n"
                         "var activeRange = 'all';\n"
                         "var seriesFilter = 'all';\n"
                         "function findChartFor(kind) {\n"
                         "  if (window.__ircCharts && window.__ircCharts[D.wid + ':' + kind]) return window.__ircCharts[D.wid + ':' + kind];\n"
                         "  var wrap = document.querySelector(\"[data-irc-wid='\" + D.wid + \"'][data-irc-chart='\" + kind + \"'] canvas\");\n"
                         "  if (!wrap || typeof Chart !== 'function' || !Chart.instances) return null;\n"
                         "  var keys = Object.keys(Chart.instances);\n"
                         "  for (var i = 0; i < keys.length; i++) {\n"
                         "    var ci = Chart.instances[keys[i]];\n"
                         "    if (ci && ci.canvas === wrap) return ci;\n"
                         "  }\n"
                         "  return null;\n"
                         "}\n"
                         "function parseIsoDays(s) {\n"
                         "  var p = String(s || '').split('-');\n"
                         "  if (p.length !== 3) return 0;\n"
                         "  return Date.UTC(parseInt(p[0], 10), parseInt(p[1], 10) - 1, parseInt(p[2], 10)) / 86400000;\n"
                         "}\n"
                         "function rangeStartIndex(rangeKey) {\n"
                         "  var isos = D.dateIsos || [];\n"
                         "  if (isos.length <= 1 || rangeKey === 'all') return 0;\n"
                         "  var endIso = isos[isos.length - 1];\n"
                         "  if (rangeKey === 'ytd') {\n"
                         "    var yr = endIso.slice(0, 4);\n"
                         "    for (var i = 0; i < isos.length; i++) if (isos[i].slice(0, 4) === yr) return i > 0 ? i - 1 : 0;\n"
                         "    return 0;\n"
                         "  }\n"
                         "  var daysMap = { '6m': 183, '1y': 365, '3y': 1096, '5y': 1826 };\n"
                         "  var span = daysMap[rangeKey] || 0;\n"
                         "  if (!span) return 0;\n"
                         "  var cutoff = parseIsoDays(endIso) - span;\n"
                         "  for (var i = 0; i < isos.length; i++) if (parseIsoDays(isos[i]) >= cutoff) return i;\n"
                         "  return 0;\n"
                         "}\n"
                         "function rebase(arr, i0) {\n"
                         "  var base = Number(arr[i0]) || 0;\n"
                         "  var denom = Math.abs(1 + base) > 1e-9 ? (1 + base) : 1.0;\n"
                         "  var out = [];\n"
                         "  for (var i = i0; i < arr.length; i++) out.push((1 + (Number(arr[i]) || 0)) / denom - 1);\n"
                         "  return out;\n"
                         "}\n"
                         "function computeDrawdown(reb) {\n"
                         "  var peak = 1.0, out = [];\n"
                         "  for (var i = 0; i < reb.length; i++) {\n"
                         "    var lv = 1.0 + (Number(reb[i]) || 0);\n"
                         "    if (lv > peak) peak = lv;\n"
                         "    out.push(peak > 1e-9 ? (lv / peak - 1.0) : 0.0);\n"
                         "  }\n"
                         "  return out;\n"
                         "}\n"
                         "function computeRolling(src, isos, months, minIso) {\n"
                         "  var outLabels = [], outVals = [], dDays = isos.map(parseIsoDays), targetDays = months * 30.4375;\n"
                         "  var j = 0;\n"
                         "  for (var i = 0; i < src.length; i++) {\n"
                         "    if (dDays[i] - dDays[0] < targetDays - 5) continue;\n"
                         "    while (j < i && dDays[i] - dDays[j + 1] >= targetDays - 5) j++;\n"
                         "    if (isos[i] < minIso) continue;\n"
                         "    var d0 = 1.0 + (Number(src[j]) || 0), d1 = 1.0 + (Number(src[i]) || 0);\n"
                         "    outLabels.push(D.dateLabels[i]);\n"
                         "    outVals.push(Math.abs(d0) > 1e-9 ? (d1 / d0 - 1.0) : 0.0);\n"
                         "  }\n"
                         "  return { labels: outLabels, vals: outVals };\n"
                         "}\n"
                         "function applySeriesVisibility(ch) {\n"
                         "  if (!ch || !ch.data || !ch.data.datasets) return;\n"
                         "  var hideSl = (seriesFilter === 'focus');\n"
                         "  for (var i = 0; i < D.series.length && i < ch.data.datasets.length; i++) {\n"
                         "    var k = D.series[i].kind;\n"
                         "    var meta = ch.getDatasetMeta(i);\n"
                         "    if (meta) meta.hidden = (hideSl && (k === 'account' || k === 'macro')) ? true : null;\n"
                         "  }\n"
                         "}\n"
                         "function syncCharts() {\n"
                         "  var i0 = rangeStartIndex(activeRange);\n"
                         "  var lbls = (D.dateLabels || []).slice(i0);\n"
                         "  var minIso = (D.dateIsos && D.dateIsos[i0]) ? D.dateIsos[i0] : '';\n"
                         "  var mCh = findChartFor('main'), dCh = findChartFor('dd'), rCh = findChartFor('roll');\n"
                         "  var rLabelsSet = false;\n"
                         "  for (var si = 0; si < D.series.length; si++) {\n"
                         "    var s = D.series[si];\n"
                         "    var src = (realMode && D.hasIpca && Array.isArray(s.realTwr)) ? s.realTwr : s.nomTwr;\n"
                         "    var reb = rebase(src, i0);\n"
                         "    if (mCh && mCh.data.datasets[si]) mCh.data.datasets[si].data = reb;\n"
                         "    if (dCh && dCh.data.datasets[si]) dCh.data.datasets[si].data = computeDrawdown(reb);\n"
                         "    if (rCh && D.rollingMonths > 0 && rCh.data.datasets[si]) {\n"
                         "      var rr = computeRolling(src, D.dateIsos, D.rollingMonths, minIso);\n"
                         "      if (!rLabelsSet) { rCh.data.labels = rr.labels; rLabelsSet = true; }\n"
                         "      rCh.data.datasets[si].data = rr.vals;\n"
                         "    }\n"
                         "  }\n"
                         "  if (mCh) {\n"
                         "    mCh.data.labels = lbls;\n"
                         "    if (mCh.options && mCh.options.title && Array.isArray(mCh.options.title.text)) {\n"
                         "      mCh.options.title.text[0] = D.baseTitle + (realMode ? D.realSuffix : '');\n"
                         "      if (lbls.length) mCh.options.title.text[1] = lbls[0] + ' - ' + lbls[lbls.length - 1];\n"
                         "    }\n"
                         "    if (mCh.options && mCh.options.scales && mCh.options.scales.yAxes && mCh.options.scales.yAxes[0] && mCh.options.scales.yAxes[0].scaleLabel) {\n"
                         "      mCh.options.scales.yAxes[0].scaleLabel.labelString = realMode ? D.realYAxis : D.nomYAxis;\n"
                         "    }\n"
                         "    applySeriesVisibility(mCh); mCh.update();\n"
                         "  }\n"
                         "  if (dCh) {\n"
                         "    dCh.data.labels = lbls;\n"
                         "    if (dCh.options && dCh.options.title && Array.isArray(dCh.options.title.text) && lbls.length) {\n"
                         "      dCh.options.title.text[1] = lbls[0] + ' - ' + lbls[lbls.length - 1];\n"
                         "    }\n"
                         "    applySeriesVisibility(dCh); dCh.update();\n"
                         "  }\n"
                         "  if (rCh) {\n"
                         "    if (rCh.options && rCh.options.title && Array.isArray(rCh.options.title.text) && rCh.data.labels && rCh.data.labels.length) {\n"
                         "      rCh.options.title.text[1] = rCh.data.labels[0] + ' - ' + rCh.data.labels[rCh.data.labels.length - 1];\n"
                         "    }\n"
                         "    applySeriesVisibility(rCh); rCh.update();\n"
                         "  }\n"
                         "}\n"
                         "function postRealOption(val) {\n"
                         "  if (typeof D.reportId !== 'number') return;\n"
                         "  if (!window.webkit || !window.webkit.messageHandlers || !window.webkit.messageHandlers.gncReportOption) return;\n"
                         "  window.webkit.messageHandlers.gncReportOption.postMessage(JSON.stringify({\n"
                         "    reportId: D.reportId,\n"
                         "    updates: [{ section: D.optSectionBench, name: D.optRealName, value: !!val }]\n"
                         "  }));\n"
                         "}\n"
                         "if (ctrlBar) {\n"
                         "  var rBtns = ctrlBar.querySelectorAll('[data-irc-range]');\n"
                         "  for (var i = 0; i < rBtns.length; i++) {\n"
                         "    rBtns[i].onclick = function() {\n"
                         "      for (var j = 0; j < rBtns.length; j++) rBtns[j].classList.remove('active');\n"
                         "      this.classList.add('active'); activeRange = this.getAttribute('data-irc-range'); syncCharts();\n"
                         "    };\n"
                         "  }\n"
                         "  var sBtns = ctrlBar.querySelectorAll('[data-irc-series]');\n"
                         "  for (var i = 0; i < sBtns.length; i++) {\n"
                         "    sBtns[i].onclick = function() {\n"
                         "      for (var j = 0; j < sBtns.length; j++) sBtns[j].classList.remove('active');\n"
                         "      this.classList.add('active'); seriesFilter = this.getAttribute('data-irc-series'); syncCharts();\n"
                         "    };\n"
                         "  }\n"
                         "  var mr = ctrlBar.querySelector(\"[id$='-mode-real']\");\n"
                         "  var mn = ctrlBar.querySelector(\"[id$='-mode-nom']\");\n"
                         "  if (mr && mn) {\n"
                         "    mr.onclick = function() { if (!D.hasIpca) return; realMode = true; mr.classList.add('active'); mn.classList.remove('active'); syncCharts(); postRealOption(true); };\n"
                         "    mn.onclick = function() { realMode = false; mn.classList.add('active'); mr.classList.remove('active'); syncCharts(); postRealOption(false); };\n"
                         "  }\n"
                         "}\n"
                         "var sumTbl = document.getElementById('risk-return-summary-table');\n"
                         "if (sumTbl) {\n"
                         "  var ths = sumTbl.querySelectorAll('thead th, tr:first-child th');\n"
                         "  var tbRows = sumTbl.querySelectorAll('tbody tr');\n"
                         "  function parseCellVal(txt) {\n"
                         "    var s = String(txt || '').replace(/[\\s\\u00a0]/g, '').replace(/[^0-9,.-]/g, '');\n"
                         "    if (!s || s === '-') return NaN;\n"
                         "    if (s.indexOf(',') >= 0 && s.indexOf('.') >= 0) {\n"
                         "      if (s.lastIndexOf(',') > s.lastIndexOf('.')) s = s.replace(/\\./g, '').replace(',', '.');\n"
                         "      else s = s.replace(/,/g, '');\n"
                         "    } else if (s.indexOf(',') >= 0) s = s.replace(',', '.');\n"
                         "    return parseFloat(s);\n"
                         "  }\n"
                         "  var colorCols = { 'TWR':1, 'CAGR':1, 'MWRR (XIRR)':1, 'Total Profit':1, 'Alpha (Ann.)':1, 'Max Drawdown':-1 };\n"
                         "  for (var ci = 0; ci < ths.length; ci++) {\n"
                         "    var hdrTxt = (ths[ci].textContent || '').replace(/[\\u25b2\\u25bc]/g, '').trim();\n"
                         "    var mode = colorCols[hdrTxt] || 0;\n"
                         "    if (mode !== 0) {\n"
                         "      for (var ri = 0; ri < tbRows.length; ri++) {\n"
                         "        var td = tbRows[ri].children[ci];\n"
                         "        if (!td) continue;\n"
                         "        var nv = parseCellVal(td.textContent);\n"
                         "        if (isNaN(nv)) continue;\n"
                         "        if (mode === -1) { if (nv < -0.005) td.classList.add('irc-neg'); }\n"
                         "        else if (nv > 0.005) td.classList.add('irc-pos');\n"
                         "        else if (nv < -0.005) td.classList.add('irc-neg');\n"
                         "      }\n"
                         "    }\n"
                         "    (function(colIdx, thEl) {\n"
                         "      thEl.classList.add('irc-sort-hdr');\n"
                         "      thEl.setAttribute('data-base-lbl', thEl.textContent);\n"
                         "      thEl.onclick = function() {\n"
                         "        var cur = thEl.getAttribute('data-sort-dir') || 'none';\n"
                         "        var next = (cur === 'desc') ? 'asc' : 'desc';\n"
                         "        for (var k = 0; k < ths.length; k++) {\n"
                         "          ths[k].setAttribute('data-sort-dir', 'none');\n"
                         "          ths[k].textContent = ths[k].getAttribute('data-base-lbl');\n"
                         "        }\n"
                         "        thEl.setAttribute('data-sort-dir', next);\n"
                         "        thEl.textContent = thEl.getAttribute('data-base-lbl') + (next === 'asc' ? ' \\u25b2' : ' \\u25bc');\n"
                         "        var tbody = sumTbl.querySelector('tbody');\n"
                         "        if (!tbody) return;\n"
                         "        var arr = Array.prototype.slice.call(tbody.querySelectorAll('tr'));\n"
                         "        arr.sort(function(a, b) {\n"
                         "          var at = a.children[colIdx] ? a.children[colIdx].textContent : '';\n"
                         "          var bt = b.children[colIdx] ? b.children[colIdx].textContent : '';\n"
                         "          var an = parseCellVal(at), bn = parseCellVal(bt);\n"
                         "          var cmp = (!isNaN(an) && !isNaN(bn)) ? (an - bn) : String(at).localeCompare(String(bt));\n"
                         "          return next === 'asc' ? cmp : -cmp;\n"
                         "        });\n"
                         "        arr.forEach(function(r) { tbody.appendChild(r); });\n"
                         "      };\n"
                         "    })(ci, ths[ci]);\n"
                         "  }\n"
                         "}\n"
                         "})();\n"
                         "</script>\n")))
                  (gnc:html-document-add-object! document (gnc:make-html-text ui-js))))

              (when (eq? export-type 'csv)
                (gnc:html-document-set-export-string
                 document
                 (gnc:lists->csv
                  (cons (cons (G_ "Date") series-names)
                        (map (lambda (d-iso row)
                               (cons d-iso
                                     (map (lambda (val)
                                            (/ (round (* val 1000000.0)) 10000.0))
                                          row)))
                             date-isos
                             list-of-rows))))))))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid investment-return-chart-uuid
 'menu-path (list gnc:menuname-investments)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (investment-return-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (investment-return-renderer report-obj #f)))
