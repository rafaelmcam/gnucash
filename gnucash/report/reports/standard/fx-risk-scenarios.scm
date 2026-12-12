;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; fx-risk-scenarios.scm : FX Attribution, Effective Look-Through
;; Exposure, 10Y Stress Scenarios & Tail Risk (VaR/CVaR) report.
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

(define-module (gnucash reports standard fx-risk-scenarios))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))

(export fx-risk-scenarios-uuid)

(define fx-risk-scenarios-uuid "d7a42f8e91c34b60a5d8e2f1c4b9073a")

(define reportname (N_ "FX Attribution & Risk Scenarios"))
(define menuname (N_ "FX Attribution & Risk Scenarios"))
(define menutip
  (N_ "Decompose local asset vs FX returns, compute look-through currency/factor exposure, VaR/CVaR, and stress test scenarios"))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))
(define optname-accounts (N_ "Investment & Cash Accounts"))

(define pagename-risk (N_ "FX & Risk"))
(define optname-confidence (N_ "VaR Confidence Level"))
(define optname-use-backfill (N_ "Use 10Y Ticker/CDI Backfill for Stress & VaR"))
(define optname-factor-overrides (N_ "Account Factor / FX Overrides"))
(define optname-shock-br-rv (N_ "Custom Shock: BR Equities (%)"))
(define optname-shock-usd-global (N_ "Custom Shock: Global USD Equities (%)"))
(define optname-shock-fx-usd (N_ "Custom Shock: FX USD/BRL (%)"))
(define optname-shock-br-rf (N_ "Custom Shock: BR RF IPCA/Pre (%)"))
(define optname-shock-crypto-gold (N_ "Custom Shock: Crypto & Gold (%)"))
(define optname-hedge-max-loss (N_ "Hedge Target: Max BR Crisis Loss (%)"))
(define optname-hedge-min-offshore (N_ "Hedge Target: Min Offshore / Self-Custody (%)"))
(define optname-hedge-max-defensive (N_ "Hedge Target: Max Defensive / FX Cap (%)"))
(define optname-hedge-monthly-contrib (N_ "Hedge Transition: Monthly Contribution"))
(define optname-hedge-profile (N_ "Hedge Target: Active Shield Profile"))
(define optname-hedge-lens (N_ "Hedge Target: Evaluation Lens"))
(define optname-hedge-include-extreme (N_ "Hedge Target: Include Sovereign Extreme Tail"))

(define optname-show-fx (N_ "Show FX Attribution"))
(define optname-show-lookthrough (N_ "Show Effective Look-Through Exposure"))
(define optname-show-stress (N_ "Show Stress Tests & Tail Risk"))
(define optname-show-br-tail (N_ "Show Brazil Tail Risk & Sovereign Stress"))
(define optname-show-hedge-planner (N_ "Show Brazil Tail-Risk Hedge Planner"))
(define optname-show-zero (N_ "Show Zero-Balance Accounts"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

(define *fx-risk-fetch-status* (make-hash-table))

(define risk-account-types
  (list ACCT-TYPE-ASSET
        ACCT-TYPE-BANK
        ACCT-TYPE-CASH
        ACCT-TYPE-STOCK
        ACCT-TYPE-MUTUAL))

(define valid-factors
  '(brl-cdi brl-ipca brl-pre brl-rv usd-rf usd-global eur-other-fx crypto-gold))

(define valid-custodies
  '(br-local br-b3-fx offshore self-custody))

(define valid-durations
  '(na short medium long))

(define *usd-rf-syms*
  '("SGOV" "BIL" "SHV" "IB01" "IBTA" "TFLO" "USFR" "BOXX" "VGSH" "SHY" "IEF" "TLT" "USDB"))

(define *usd-etf-prefixes*
  '("IVVB" "WRLD" "SPXI" "NASD" "USAL" "ACWI" "TECK" "UTEC"
    "SPXB" "USTK" "BNDX" "DOLA" "B500" "CHIP"))

(define *eur-etf-prefixes*
  '("EURP" "EURA"))

(define *crypto-gold-syms*
  '("BTC" "ETH" "SOL" "ADA" "XRP" "BNB" "DOGE" "LTC" "AVAX" "LINK"
    "DOT" "POL" "HASH" "QBTC" "QETH" "GOLD" "IAU" "GLD" "SGOL"))

(define inv-income-keywords
  '("dividend" "interest" "juros" "provento" "rendimento" "jcp" "cupom"
    "yield" "aluguel" "bonific" "ganho" "capital gain" "lucro" "fii"
    "renda fixa" "selic" "cdb"))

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

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "b")

    (gnc:options-add-price-source!
     options gnc:pagename-general optname-price-source "c" 'pricedb-before)

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-accounts "a"
      (N_ "Investment, fund, stock, and cash accounts included in FX attribution, look-through exposure, and risk scenarios.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             risk-account-types (gnc-account-get-descendants-sorted root))
            '()))
      risk-account-types)

    ;; FX & Risk tab
    (gnc-register-multichoice-option options
      pagename-risk optname-confidence "a"
      (N_ "Confidence level for Historical, Parametric, and Cornish-Fisher VaR / CVaR.")
      "95"
      (list
       (vector '95 (G_ "95%"))
       (vector '99 (G_ "99%"))))

    (gnc-register-simple-boolean-option options
      pagename-risk optname-use-backfill "b"
      (N_ "Extend account monthly return history up to 10 years using cached ticker and CDI benchmarks for stress replays and VaR.")
      #t)

    (gnc-register-string-option options
      pagename-risk optname-factor-overrides "c"
      (N_ "Semicolon-separated GUID=factor|currency|custody|duration overrides (factors: brl-cdi, brl-ipca, brl-pre, brl-rv, usd-rf, usd-global, eur-other-fx, crypto-gold; custody: br-local, br-b3-fx, offshore, self-custody; duration: na, short, medium, long).")
      "")

    (gnc-register-number-range-option options
      pagename-risk optname-shock-br-rv "d"
      (N_ "Custom stress shock applied to BRL Equities / FIIs (%).")
      -30.0 -90.0 100.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-shock-usd-global "e"
      (N_ "Custom stress shock applied to Global / USD Equities in foreign currency (%).")
      -20.0 -90.0 100.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-shock-fx-usd "f"
      (N_ "Custom FX shock applied to non-report currency exposures (positive = BRL depreciation) (%).")
      20.0 -60.0 150.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-shock-br-rf "g"
      (N_ "Custom stress shock applied to BRL Fixed Income IPCA+ and Prefixado (%).")
      -10.0 -60.0 60.0 2.5)

    (gnc-register-number-range-option options
      pagename-risk optname-shock-crypto-gold "h"
      (N_ "Custom stress shock applied to Crypto & Gold assets (%).")
      -35.0 -90.0 100.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-hedge-max-loss "i"
      (N_ "Target floor for worst-case Brazil crisis portfolio loss (%).")
      -10.0 -40.0 0.0 2.5)

    (gnc-register-number-range-option options
      pagename-risk optname-hedge-min-offshore "j"
      (N_ "Minimum share held in Offshore or Self-Custody assets (%).")
      20.0 0.0 75.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-hedge-max-defensive "k"
      (N_ "Maximum total allocation across B3 FX, Offshore, and Crypto/Gold (%).")
      50.0 10.0 85.0 5.0)

    (gnc-register-number-range-option options
      pagename-risk optname-hedge-monthly-contrib "l"
      (N_ "Monthly contribution used to estimate zero-tax transition months into underweight defensive sleeves.")
      5000.0 0.0 1000000.0 500.0)

    (gnc-register-multichoice-option options
      pagename-risk optname-hedge-profile "m"
      (N_ "Active shield profile synced to Asset Allocation's Brazil Tail-Risk Hedge strategy.")
      "custom"
      (list
       (vector 'custom (G_ "Custom Protection Target"))
       (vector 'moderate (G_ "Moderate Shield (Fiscal & FX)"))
       (vector 'strong (G_ "Strong Shield (Fiscal + Global)"))
       (vector 'extreme (G_ "Extreme Shield (Sovereign & Offshore)"))))

    (gnc-register-multichoice-option options
      pagename-risk optname-hedge-lens "n"
      (N_ "Evaluation lens used for Custom Protection Target and Asset Allocation Hedge target.")
      "real"
      (list
       (vector 'real (G_ "BRL Real (post-IPCA)"))
       (vector 'usd (G_ "USD Purchasing Power"))))

    (gnc-register-simple-boolean-option options
      pagename-risk optname-hedge-include-extreme "o"
      (N_ "Include Sovereign Haircut & Capital Controls scenario in Custom Protection Target?")
      #f)

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-fx "a"
      (N_ "Display the FX vs Local Return Attribution chart and table?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-lookthrough "b"
      (N_ "Display the Effective Look-Through Factor & Currency Exposure panel?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-stress "c"
      (N_ "Display Tail Risk (VaR/CVaR) and Parametric + Historical 10Y Stress Scenarios?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-br-tail "d"
      (N_ "Display the Brazil Systemic Tail Risk, Sovereign Stress & Jurisdiction Breakdown panel?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-hedge-planner "e"
      (N_ "Display the Brazil Tail-Risk Hedge Planner & Zero-Tax Transition panel?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-zero "f"
      (N_ "Include zero-balance accounts with no period activity?")
      #f)

    (gnc:options-add-plot-size!
     options gnc:pagename-display optname-plot-width optname-plot-height "g"
     (cons 'percent 100.0) (cons 'pixels 340.0))

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

(define (parse-factor-overrides raw-str)
  (let ((tbl (make-hash-table)))
    (when (string? raw-str)
      (for-each
       (lambda (tok)
         (let ((trimmed (string-trim-both tok)))
           (unless (string-null? trimmed)
             (let ((eq-idx (string-index trimmed #\=)))
               (when (and eq-idx (> eq-idx 0))
                 (let* ((guid (string-trim-both (substring trimmed 0 eq-idx)))
                        (rhs (string-trim-both (substring trimmed (1+ eq-idx))))
                        (parts (string-split rhs #\|))
                        (clean (lambda (idx)
                                 (if (< idx (length parts))
                                     (string-trim-both (list-ref parts idx))
                                     "")))
                        (fac-str (string-downcase (clean 0)))
                        (curr-str (string-upcase (clean 1)))
                        (cust-str (string-downcase (clean 2)))
                        (dur-str (string-downcase (clean 3)))
                        (fac-sym (and (not (string-null? fac-str)) (string->symbol fac-str)))
                        (cust-sym (and (not (string-null? cust-str)) (string->symbol cust-str)))
                        (dur-sym (and (not (string-null? dur-str)) (string->symbol dur-str))))
                   (when (and (not (string-null? guid))
                              fac-sym
                              (memq fac-sym valid-factors))
                     (hash-set! tbl guid
                                (list fac-sym
                                      (if (string-null? curr-str) #f curr-str)
                                      (if (and cust-sym (memq cust-sym valid-custodies)) cust-sym #f)
                                      (if (and dur-sym (memq dur-sym valid-durations)) dur-sym #f))))))))))
       (string-split raw-str #\;)))
    tbl))

(define (symbol-digits-suffix? sym suffix)
  (and (>= (string-length sym) (+ 4 (string-length suffix)))
       (string-suffix? suffix sym)))

(define (classify-account-risk-profile acct report-currency override-tbl)
  (gnc:classify-account-brazil-risk acct report-currency override-tbl))

(define (subtract-years-midday t years)
  (let ((tm (gnc-localtime t)))
    (set-tm:year tm (- (tm:year tm) years))
    (set-tm:hour tm 12)
    (set-tm:min tm 0)
    (set-tm:sec tm 0)
    (gnc-mktime tm)))

(define (cap-list-tail lst max-len)
  (let ((len (length lst)))
    (if (<= len max-len) lst (list-tail lst (- len max-len)))))

(define (date-iso->day-num-simple d-iso)
  (if (or (not (string? d-iso)) (< (string-length d-iso) 10))
      #f
      (let ((y (string->number (substring d-iso 0 4)))
            (m (string->number (substring d-iso 5 7)))
            (d (string->number (substring d-iso 8 10))))
        (and (integer? y) (integer? m) (integer? d)
             (let* ((y0 (if (<= m 2) (- y 1) y))
                    (era (floor/ y0 400))
                    (yoe (- y0 (* era 400)))
                    (mp (+ m (if (> m 2) -3 9)))
                    (doy (+ (quotient (+ (* 153 mp) 2) 5) d -1))
                    (doe (+ (* yoe 365) (quotient yoe 4) (- (quotient yoe 100)) doy)))
               (+ (* era 146097) doe -719468))))))

(define (lookup-cache-fx-at-or-before rows target-day max-stale)
  "Look up latest positive FX rate from sorted cache (iso . rate) rows on or
before target-day within max-stale calendar days."
  (if (or (null? rows) (not target-day))
      #f
      (let loop ((rest rows) (best #f) (best-dn #f))
        (if (null? rest)
            (and best best-dn (<= (- target-day best-dn) max-stale) best)
            (let* ((r (car rest))
                   (dn (date-iso->day-num-simple (car r)))
                   (v (exact->inexact (cdr r))))
              (if (and dn (> v 1e-12) (<= dn target-day)
                       (or (not best-dn) (>= dn best-dn)))
                  (loop (cdr rest) v dn)
                  (loop (cdr rest) best best-dn)))))))

(define (pricedb-fx-at-or-before pricedb exp-comm rep-comm target-t64)
  "Return (best-t64 . best-rate) for latest positive pricedb quote on or before
target-t64, checking both direct exp->rep and inverse rep->exp pairs."
  (if (or (not pricedb) (null? pricedb)
          (not exp-comm) (null? exp-comm)
          (not rep-comm) (null? rep-comm))
      #f
      (let ((best-t #f)
            (best-r #f))
        (define (scan-list plist inv?)
          (when (list? plist)
            (for-each
             (lambda (p)
               (let* ((pt (gnc-price-get-time64 p))
                      (raw-v (exact->inexact (gnc-price-get-value p)))
                      (rate (if inv?
                                (if (> raw-v 1e-12) (/ 1.0 raw-v) 0.0)
                                raw-v)))
                 (when (and (<= pt target-t64)
                            (> rate 1e-12)
                            (or (not best-t) (> pt best-t)))
                   (set! best-t pt)
                   (set! best-r rate))))
             plist)))
        (scan-list (gnc-pricedb-get-prices pricedb exp-comm rep-comm) #f)
        (scan-list (gnc-pricedb-get-prices pricedb rep-comm exp-comm) #t)
        (and best-t best-r (cons best-t best-r)))))

(define (lookup-fx-return exposure-curr report-currency from-t64 to-t64
                          comm-table pricedb _exchange-fn cache-dir)
  (let* ((exp-up (string-upcase (or exposure-curr "BRL")))
         (rep-up (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
         (now-end (gnc:time64-end-day-time (current-time)))
         (eff-to (min to-t64 now-end))
         (eff-from (min from-t64 eff-to)))
    (if (string=? exp-up rep-up)
        0.0
        (let* ((exp-comm (and comm-table (not (null? comm-table))
                              (gnc-commodity-table-lookup comm-table "CURRENCY" exp-up)))
               (p0 (pricedb-fx-at-or-before pricedb exp-comm report-currency eff-from))
               (p1 (pricedb-fx-at-or-before pricedb exp-comm report-currency eff-to))
               (stale-sec (* 35 86400))
               (pdb-fresh? (and p0 p1
                                (<= (- eff-from (car p0)) stale-sec)
                                (<= (- eff-to (car p1)) stale-sec))))
          (if pdb-fresh?
              (- (/ (cdr p1) (cdr p0)) 1.0)
              (let* ((iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
                     (spec (string-append "FX:" exp-up ":" rep-up))
                     (key (gnc:benchmark-spec->key spec))
                     (cache-path (and key (string-append cache-dir "/" key ".csv")))
                     (meta (and cache-path (gnc:read-benchmark-cache-meta cache-path)))
                     (rows (or (and meta (assoc-ref meta 'rows)) '()))
                     (d0 (date-iso->day-num-simple (gnc-print-time64 eff-from iso-fmt)))
                     (d1 (date-iso->day-num-simple (gnc-print-time64 eff-to iso-fmt)))
                     (c0 (lookup-cache-fx-at-or-before rows d0 45))
                     (c1 (lookup-cache-fx-at-or-before rows d1 45)))
                (cond
                 ((and c0 c1 (> c0 1e-12) (> c1 1e-12))
                  (- (/ c1 c0) 1.0))
                 ((and p0 p1 (> (cdr p0) 1e-12) (> (cdr p1) 1e-12))
                  (- (/ (cdr p1) (cdr p0)) 1.0))
                 (else 0.0))))))))

(define (txn-has-inv-income-split? trans inv-income-acct-set)
  (and inv-income-acct-set
       (any (lambda (s)
              (let ((sa (xaccSplitGetAccount s)))
                (and sa (not (null? sa))
                     (hash-ref inv-income-acct-set sa))))
            (xaccTransGetSplitList trans))))

(define (recover-start-value-if-unpriced acc start-mon start-v report-currency exchange-fn from-t64 pricedb)
  (let ((start-qty (exact->inexact (gnc:gnc-monetary-amount start-mon)))
        (comm (xaccAccountGetCommodity acc)))
    (if (or (<= (abs start-qty) 1e-9)
            (> (abs start-v) 1e-6)
            (not comm) (null? comm)
            (gnc-commodity-equiv comm report-currency))
        (cons start-v #f)
        (let ((last-td #f)
              (last-unit-p #f))
          (for-each
           (lambda (split)
             (let* ((trans (xaccSplitGetParent split))
                    (td (xaccTransGetDate trans)))
               (when (and (not (xaccTransGetIsClosingTxn trans))
                          (<= td from-t64)
                          (or (not last-td) (>= td last-td)))
                 (let ((amt (exact->inexact (xaccSplitGetAmount split))))
                   (when (> (abs amt) 1e-12)
                     (let* ((tc (xaccTransGetCurrency trans))
                            (val-rc (exact->inexact
                                     (gnc:gnc-monetary-amount
                                      (exchange-fn (gnc:make-gnc-monetary tc (xaccSplitGetValue split))
                                                   report-currency
                                                   (gnc:time64-end-day-time td))))))
                       (when (> (abs val-rc) 1e-9)
                         (set! last-td td)
                         (set! last-unit-p (/ (abs val-rc) (abs amt))))))))))
           (xaccAccountGetSplits acc))
          (when (not last-unit-p)
            (when (and pricedb (not (null? pricedb)))
              (let ((early-t #f))
                (for-each
                 (lambda (p)
                   (let ((pt (gnc-price-get-time64 p))
                         (pv (exact->inexact (gnc-price-get-value p))))
                     (when (and (> pv 1e-12)
                                (or (not early-t) (< pt early-t)))
                       (let ((rc-v (exact->inexact
                                    (gnc:gnc-monetary-amount
                                     (exchange-fn (gnc:make-gnc-monetary comm 1)
                                                  report-currency pt)))))
                         (when (> (abs rc-v) 1e-9)
                           (set! early-t pt)
                           (set! last-unit-p rc-v))))))
                 (or (gnc-pricedb-get-prices pricedb comm report-currency) '())))))
          (if last-unit-p
              (cons (* start-qty last-unit-p) #t)
              (cons start-v #f))))))

(define (compute-account-period-summary acc report-currency exchange-fn from-t64 to-t64
                                        inv-income-acct-set pricedb)
  (let* ((bals (gnc:account-get-balances-at-dates acc (list from-t64 to-t64)))
         (start-mon (and (>= (length bals) 1) (list-ref bals 0)))
         (raw-start-v (if start-mon
                          (exact->inexact
                           (gnc:gnc-monetary-amount
                            (exchange-fn start-mon report-currency from-t64)))
                          0.0))
         (rec-start (if start-mon
                        (recover-start-value-if-unpriced
                         acc start-mon raw-start-v report-currency exchange-fn from-t64 pricedb)
                        (cons raw-start-v #f)))
         (start-v (car rec-start))
         (end-mon (and (>= (length bals) 2) (list-ref bals 1)))
         (raw-end-v (if end-mon
                        (exact->inexact
                         (gnc:gnc-monetary-amount
                          (exchange-fn end-mon report-currency to-t64)))
                        0.0))
         (rec-end (if end-mon
                      (recover-start-value-if-unpriced
                       acc end-mon raw-end-v report-currency exchange-fn to-t64 pricedb)
                      (cons raw-end-v #f)))
         (end-v (car rec-end))
         (now-end (gnc:time64-end-day-time (current-time)))
         (flow-pairs '())
         (max-td from-t64))
    (for-each
     (lambda (split)
       (let* ((trans (xaccSplitGetParent split))
              (td (xaccTransGetDate trans)))
         (when (and (not (xaccTransGetIsClosingTxn trans))
                    (> td from-t64)
                    (<= td to-t64)
                    (not (txn-has-inv-income-split? trans inv-income-acct-set)))
           (let* ((tc (xaccTransGetCurrency trans))
                  (val-rc (exact->inexact
                           (gnc:gnc-monetary-amount
                            (exchange-fn (gnc:make-gnc-monetary tc (xaccSplitGetValue split))
                                         report-currency
                                         (gnc:time64-end-day-time td))))))
             (when (> td max-td)
               (set! max-td td))
             (set! flow-pairs (cons (cons td val-rc) flow-pairs))))))
     (xaccAccountGetSplits acc))
    (let* ((eff-end (max (+ from-t64 86400) (max max-td (min to-t64 now-end))))
           (span (max 86400.0 (exact->inexact (- eff-end from-t64))))
           (net-flow (fold (lambda (p a) (+ a (cdr p))) 0.0 flow-pairs))
           (weighted-flow
            (fold (lambda (p a)
                    (let ((w (max 0.0 (min 1.0 (/ (exact->inexact (- eff-end (car p))) span)))))
                      (+ a (* w (cdr p)))))
                  0.0 flow-pairs))
           (pnl (- end-v start-v net-flow))
           (denom-w (+ start-v weighted-flow))
           (denom-half (+ start-v (* 0.5 net-flow)))
           (denom (if (> denom-w 1e-6) denom-w denom-half))
           (period-ret (if (> (abs denom) 1e-6) (/ pnl denom) 0.0)))
      (list start-v end-v net-flow period-ret))))

(define (fx-risk-finite? x)
  (and (number? x) (real? x) (not (nan? x)) (not (inf? x))))

(define (compute-portfolio-10y-returns accounts pos-end-weights report-currency
                                     exchange-fn to-date-t64 use-backfill? cache-dir income-acct-set)
  (let* ((iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
         (ten-y-start (gnc:time64-start-day-time (subtract-years-midday to-date-t64 10)))
         (raw-dates (gnc:make-date-list ten-y-start to-date-t64 (gnc:deltasym-to-delta 'MonthDelta)))
         (dates (cap-list-tail raw-dates 121))
         (date-isos (map (lambda (d) (gnc-print-time64 d iso-fmt)) dates))
         (d-len (length date-isos))
         (p-len (max 0 (- d-len 1)))
         (rep-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
         (fetch-disabled? (equal? (getenv "GNC_BENCHMARK_FETCH_DISABLE") "1"))
         (cdi-rows '()))
    (when (and use-backfill? (>= p-len 2))
      (let ((specs '("CDI")))
        (for-each
         (lambda (item)
           (let* ((acc (car item))
                  (exp-curr (cddr item))
                  (comm (xaccAccountGetCommodity acc))
                  (sp (and comm (gnc:commodity->history-spec comm rep-iso))))
             (when (and (or (string? sp) (eq? sp 'brl-cash))
                        (string? sp)
                        (not (member sp specs)))
               (set! specs (cons sp specs)))
             (when (and (string? exp-curr) (not (string=? (string-upcase exp-curr) rep-iso)))
               (let ((fx-sp (string-append "FX:" (string-upcase exp-curr) ":" rep-iso)))
                 (unless (member fx-sp specs)
                   (set! specs (cons fx-sp specs)))))))
         pos-end-weights)
        (when (and (not fetch-disabled?) (>= (length date-isos) 2))
          (let* ((f-iso (car date-isos))
                 (t-iso (last date-isos))
                 (today-iso (gnc-print-time64 (current-time) iso-fmt))
                 (missing
                  (filter
                   (lambda (sp)
                     (let* ((k (gnc:benchmark-spec->key sp))
                            (cp (and k (string-append cache-dir "/" k ".csv")))
                            (meta (and cp (gnc:read-benchmark-cache-meta cp)))
                            (f-start (and meta (assoc-ref meta 'first-date)))
                            (f-end (and meta (assoc-ref meta 'last-date)))
                            (attempted? (hash-ref *fx-risk-fetch-status* (cons sp t-iso))))
                       (and (not attempted?)
                            (gnc:benchmark-needs-fetch? f-start f-end f-iso t-iso today-iso))))
                   specs)))
            (when (pair? missing)
              (for-each (lambda (sp) (hash-set! *fx-risk-fetch-status* (cons sp t-iso) #t)) missing)
              (gnc:run-benchmark-fetch cache-dir f-iso t-iso missing #:target-currency rep-iso))))
        (let* ((cdi-key (gnc:benchmark-spec->key "CDI"))
               (cdi-path (and cdi-key (string-append cache-dir "/" cdi-key ".csv")))
               (cdi-meta (and cdi-path (gnc:read-benchmark-cache-meta cdi-path))))
          (set! cdi-rows (or (and cdi-meta (assoc-ref cdi-meta 'rows)) '())))))

    (if (< p-len 2)
        (values '() '())
        (let* ((active-items
                (filter (lambda (it) (> (cadr it) 1e-6)) pos-end-weights))
               (tot-w (fold (lambda (it a) (+ a (cadr it))) 0.0 active-items))
               (acct-ret-vecs
                (filter-map
                 (lambda (it)
                   (let* ((acc (car it))
                          (w (if (> tot-w 1e-9) (/ (cadr it) tot-w) 0.0))
                          (comm (xaccAccountGetCommodity acc))
                          (sp (and comm (gnc:commodity->history-spec comm rep-iso))))
                     (call-with-values
                         (lambda ()
                           (gnc:compute-account-set-twr-series
                            (list acc) dates report-currency exchange-fn income-acct-set))
                       (lambda (g-twr g-act)
                         (call-with-values
                             (lambda ()
                               (if (and use-backfill? sp)
                                   (gnc:stitch-macro-twr-with-backfill
                                    g-twr g-act (list (cons sp 1.0)) date-isos cache-dir
                                    rep-iso cdi-rows #t)
                                   (values g-twr g-act '())))
                           (lambda (f-twr f-act _prov)
                             (if (not (and f-twr f-act (>= (length f-twr) 2)))
                                 #f
                                 (let ((tvec (list->vector f-twr))
                                       (avec (list->vector f-act))
                                       (rvec (make-vector p-len #f)))
                                   (let loop ((p 0))
                                     (when (< p p-len)
                                       (when (and (vector-ref avec p) (vector-ref avec (1+ p)))
                                         (let ((t0 (+ 1.0 (exact->inexact (vector-ref tvec p))))
                                               (t1 (+ 1.0 (exact->inexact (vector-ref tvec (1+ p))))))
                                           (when (and (> t0 1e-9) (fx-risk-finite? t1))
                                             (vector-set! rvec p (- (/ t1 t0) 1.0)))))
                                       (loop (1+ p))))
                                   (cons w rvec)))))))))
                 active-items)))
          (let loop ((p (- p-len 1)) (started? #f) (first-p 0) (acc-r '()) (acc-d '()))
                 (if (< p 0)
                     (if (null? acc-r)
                         (values '() '())
                         (values (cons (list-ref date-isos first-p) acc-d)
                                 acc-r))
                     (let* ((w-sum 0.0)
                            (wr-sum 0.0))
                       (for-each
                        (lambda (wr)
                          (let ((r (vector-ref (cdr wr) p)))
                            (when (number? r)
                              (set! w-sum (+ w-sum (car wr)))
                              (set! wr-sum (+ wr-sum (* (car wr) r))))))
                        acct-ret-vecs)
                       (if (>= w-sum 0.50)
                           (loop (- p 1) #t p
                                 (cons (/ wr-sum w-sum) acc-r)
                                 (cons (list-ref date-isos (1+ p)) acc-d))
                           (if started?
                               (values (cons (list-ref date-isos first-p) acc-d) acc-r)
                               (loop (- p 1) #f first-p acc-r acc-d))))))))))

(define (build-fx-risk-widget wid report-currency width height payload)
  (let* ((width-css
          (case (car width)
            ((percent) (format #f "~a%" (cdr width)))
            ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
            (else "100%")))
         (chart-px
          (max 240
               (if (eq? (car height) 'pixels)
                   (inexact->exact (round (cdr height)))
                   320)))
         (json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (js-script
          (string-append
           "(function() {\n"
           "var fxRiskScenariosData = " json-str ";\n"
           "// END_FX_RISK_SCENARIOS_DATA\n"
           "var D = fxRiskScenariosData;\n"
           "var wid = '" wid "';\n"
           "var fChart = null, cChart = null, fxChart = null, sChart = null, brChart = null, hChart = null;\n"
           "var latestRows = [], latestTotEnd = 0;\n"
           "var brLens = 'real';\n"
           "var selectedHedgeId = (D.hedgeConfig && D.hedgeConfig.selectedProfile) ? D.hedgeConfig.selectedProfile : 'custom';\n"
           "var hedgeCfg = D.hedgeConfig ? { selectedProfile: selectedHedgeId, lens: D.hedgeConfig.lens || 'real', maxLossPct: D.hedgeConfig.maxLossPct, minOffshorePct: D.hedgeConfig.minOffshorePct, maxDefensivePct: D.hedgeConfig.maxDefensivePct, includeExtreme: !!D.hedgeConfig.includeExtreme, monthlyContrib: D.hedgeConfig.monthlyContrib || 5000 } : { selectedProfile: 'custom', lens: 'real', maxLossPct: -10, minOffshorePct: 20, maxDefensivePct: 50, includeExtreme: false, monthlyContrib: 5000 };\n"
           "var overrides = {};\n"
           "if (Array.isArray(D.initialOverrides)) {\n"
           "  for (var i = 0; i < D.initialOverrides.length; i++) {\n"
           "    var o = D.initialOverrides[i];\n"
           "    if (o && o.guid && o.factor) overrides[o.guid] = { factor: o.factor, currency: o.currency || 'BRL', custody: o.custody || '', durationBucket: o.duration || '' };\n"
           "  }\n"
           "}\n"
           "var customShocks = { brRv: D.customShocks.brRv, usdGlobal: D.customShocks.usdGlobal, fxUsd: D.customShocks.fxUsd, brRf: D.customShocks.brRf, cryptoGold: D.customShocks.cryptoGold };\n"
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
           "function fmtPct(v, d) {\n"
           "  if (v === null || v === undefined || !isFinite(v)) return '—';\n"
           "  return v.toFixed(d === undefined ? 2 : d) + '%';\n"
           "}\n"
           "function serializeOverrides() {\n"
           "  var parts = [];\n"
           "  for (var g in overrides) {\n"
           "    if (Object.prototype.hasOwnProperty.call(overrides, g) && overrides[g] && overrides[g].factor) {\n"
           "      var og = overrides[g];\n"
           "      parts.push(g + '=' + og.factor + '|' + (og.currency || D.currencyIso) + '|' + (og.custody || 'br-local') + '|' + (og.durationBucket || 'na'));\n"
           "    }\n"
           "  }\n"
           "  return parts.join(';');\n"
           "}\n"
           "function getEffPos(p) {\n"
           "  var o = overrides[p.guid];\n"
           "  var fac = o ? o.factor : p.factor;\n"
           "  var curr = o ? o.currency : p.exposureCurrency;\n"
           "  var cust = (o && o.custody) ? o.custody : (p.custody || 'br-local');\n"
           "  var dur = (o && o.durationBucket) ? o.durationBucket : (p.durationBucket || 'na');\n"
           "  if (fac !== 'brl-ipca' && fac !== 'brl-pre') dur = 'na';\n"
           "  else if (dur === 'na') dur = 'medium';\n"
           "  var rTot = p.totalReturn, rFx = p.fxReturn, rLoc = p.localReturn, rCross = p.crossReturn;\n"
           "  var locPnl = p.localPnl, fxPnl = p.fxPnl, crossPnl = p.crossPnl;\n"
           "  if (o && o.currency && o.currency !== p.exposureCurrency) {\n"
           "    rFx = (D.fxRatesByCurrency && typeof D.fxRatesByCurrency[curr] === 'number') ? D.fxRatesByCurrency[curr] : 0;\n"
           "    rLoc = Math.abs(1 + rFx) > 1e-9 ? ((1 + rTot) / (1 + rFx) - 1) : rTot;\n"
           "    rCross = rLoc * rFx;\n"
           "    var baseCap = Math.abs(rTot) > 1e-6 ? (p.totalPnl / rTot) : Math.max(0, p.startValue + 0.5 * p.netFlow);\n"
           "    locPnl = baseCap * rLoc;\n"
           "    fxPnl = baseCap * rFx;\n"
           "    crossPnl = p.totalPnl - locPnl - fxPnl;\n"
           "  }\n"
           "  return {\n"
           "    guid: p.guid, fullName: p.fullName, ticker: p.ticker,\n"
           "    factor: fac, exposureCurrency: curr, custody: cust, durationBucket: dur,\n"
           "    startValue: p.startValue, endValue: p.endValue, netFlow: p.netFlow,\n"
           "    totalPnl: p.totalPnl, localPnl: locPnl, fxPnl: fxPnl, crossPnl: crossPnl,\n"
           "    totalReturn: rTot, localReturn: rLoc, fxReturn: rFx, crossReturn: rCross\n"
           "  };\n"
           "}\n"
           "function computeParametricShocks(rows) {\n"
           "  var tot = 0;\n"
           "  for (var i = 0; i < rows.length; i++) tot += rows[i].endValue;\n"
           "  function evalScen(id, lbl, fn) {\n"
           "    var imp = 0, bAbs = -1, bName = '—';\n"
           "    for (var i = 0; i < rows.length; i++) {\n"
           "      var p = rows[i], x = p.endValue * fn(p.factor, p.exposureCurrency);\n"
           "      imp += x;\n"
           "      if (Math.abs(x) > bAbs) { bAbs = Math.abs(x); bName = p.fullName; }\n"
           "    }\n"
           "    return { id: id, label: lbl, category: 'parametric', portfolioImpact: imp, portfolioReturnPct: Math.abs(tot) > 1e-6 ? 100 * imp / tot : 0, postShockValue: tot + imp, topDriver: bAbs > 1e-6 ? bName : '—' };\n"
           "  }\n"
           "  var eqMap = { 'brl-rv': -0.30, 'usd-rf': 0.0, 'usd-global': -0.30, 'eur-other-fx': -0.30, 'crypto-gold': -0.40, 'brl-ipca': -0.05, 'brl-pre': -0.03, 'brl-cdi': 0 };\n"
           "  var brMap = { 'brl-rv': -0.35, 'brl-ipca': -0.12, 'brl-pre': -0.10, 'brl-cdi': 0.01, 'usd-rf': 0.25, 'usd-global': 0.20, 'eur-other-fx': 0.20, 'crypto-gold': 0.15 };\n"
           "  var rtMap = { 'brl-pre': -0.12, 'brl-ipca': -0.08, 'brl-rv': -0.18, 'usd-rf': -0.02, 'usd-global': -0.20, 'eur-other-fx': -0.18, 'crypto-gold': -0.50, 'brl-cdi': 0.02 };\n"
           "  var cvMap = { 'brl-rv': -0.38, 'usd-rf': 0.15, 'usd-global': -0.15, 'eur-other-fx': -0.15, 'brl-ipca': -0.08, 'brl-pre': -0.04, 'brl-cdi': 0, 'crypto-gold': -0.25 };\n"
           "  return [\n"
           "    evalScen('custom', D.scenLabels['custom'], function(f, c) {\n"
           "      var ra = 0;\n"
           "      if (f === 'brl-rv') ra = customShocks.brRv;\n"
           "      else if (f === 'usd-global' || f === 'eur-other-fx') ra = customShocks.usdGlobal;\n"
           "      else if (f === 'brl-ipca' || f === 'brl-pre') ra = customShocks.brRf;\n"
           "      else if (f === 'crypto-gold') ra = customShocks.cryptoGold;\n"
           "      var rfx = (c === D.currencyIso) ? 0 : customShocks.fxUsd;\n"
           "      return (1 + ra) * (1 + rfx) - 1;\n"
           "    }),\n"
           "    evalScen('equity-crash-30', D.scenLabels['equity-crash-30'], function(f) { return eqMap[f] || 0; }),\n"
           "    evalScen('br-crisis', D.scenLabels['br-crisis'], function(f) { return brMap[f] || 0; }),\n"
           "    evalScen('fx-usd-up-20', D.scenLabels['fx-usd-up-20'], function(f, c) { return c === D.currencyIso ? 0 : 0.20; }),\n"
           "    evalScen('fx-usd-down-20', D.scenLabels['fx-usd-down-20'], function(f, c) { return c === D.currencyIso ? 0 : -0.20; }),\n"
           "    evalScen('rates-2022', D.scenLabels['rates-2022'], function(f) { return rtMap[f] || 0; }),\n"
           "    evalScen('covid-2020-param', D.scenLabels['covid-2020-param'], function(f) { return cvMap[f] || 0; })\n"
           "  ];\n"
           "}\n"
           "function computeBrazilTailRisk(rows) {\n"
           "  function clamp(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }\n"
           "  function effDur(f, d) {\n"
           "    if (f !== 'brl-ipca' && f !== 'brl-pre') return 0;\n"
           "    if (d === 'short') return 2.0; if (d === 'long') return 11.0; return 5.0;\n"
           "  }\n"
           "  function hmBucket(f, cust) {\n"
           "    if (cust === 'br-b3-fx') return (f === 'usd-rf') ? 'br-b3-fx-rf' : 'br-b3-fx-rv';\n"
           "    if (f === 'usd-rf') return 'offshore-usd-rf';\n"
           "    if (f === 'usd-global' || f === 'eur-other-fx') return 'offshore-eq';\n"
           "    if (f === 'crypto-gold') return 'offshore-crypto-gold';\n"
           "    if (f === 'brl-ipca') return 'br-local-ipca';\n"
           "    if (f === 'brl-pre') return 'br-local-pre';\n"
           "    if (f === 'brl-rv') return 'br-local-rv';\n"
           "    return 'br-local-cdi';\n"
           "  }\n"
           "  var tot = 0, brlVal = 0, sovVal = 0, b3FxVal = 0, b3RfVal = 0, b3RvVal = 0, offVal = 0, selfVal = 0, offRfVal = 0, offRvVal = 0, offCgVal = 0, longDurVal = 0;\n"
           "  for (var i = 0; i < rows.length; i++) {\n"
           "    var p = rows[i], v = p.endValue;\n"
           "    tot += v;\n"
           "    if (p.exposureCurrency === D.currencyIso) brlVal += v;\n"
           "    if (p.custody === 'br-b3-fx') {\n"
           "      b3FxVal += v;\n"
           "      if (p.factor === 'usd-rf') b3RfVal += v; else b3RvVal += v;\n"
           "    } else if (p.custody === 'offshore') {\n"
           "      offVal += v;\n"
           "      if (p.factor === 'usd-rf') offRfVal += v;\n"
           "      else if (p.factor === 'crypto-gold') offCgVal += v;\n"
           "      else offRvVal += v;\n"
           "    } else if (p.custody === 'self-custody') {\n"
           "      selfVal += v;\n"
           "      if (p.factor === 'crypto-gold') offCgVal += v;\n"
           "      else if (p.factor === 'usd-rf') offRfVal += v;\n"
           "      else offRvVal += v;\n"
           "    } else sovVal += v;\n"
           "    if ((p.factor === 'brl-ipca' || p.factor === 'brl-pre') && p.durationBucket === 'long') longDurVal += v;\n"
           "  }\n"
           "  function pct(x) { return Math.abs(tot) > 1e-6 ? 100 * x / tot : 0; }\n"
           "  var brlPct = pct(brlVal), sovPct = pct(sovVal), b3Pct = pct(b3FxVal);\n"
           "  var b3RfPct = pct(b3RfVal), b3RvPct = pct(b3RvVal);\n"
           "  var jurBrPct = sovPct + b3Pct, offPct = pct(offVal + selfVal), offRfPct = pct(offRfVal), offRvPct = pct(offRvVal), offCgPct = pct(offCgVal), longPct = pct(longDurVal);\n"
           "  var score = clamp(0.35 * brlPct + 0.30 * sovPct + 0.25 * jurBrPct + 0.10 * longPct, 0, 100);\n"
           "  var buckets = ['br-local-cdi','br-local-ipca','br-local-pre','br-local-rv','br-b3-fx-rf','br-b3-fx-rv','offshore-usd-rf','offshore-eq','offshore-crypto-gold'];\n"
           "  function evalBr(id, fxUsd, ipca, yBps, b3Hc, fn) {\n"
           "    var imp = 0, gGain = 0, gLoss = 0, bAbs = -1, bName = '—', bktMap = {};\n"
           "    for (var i = 0; i < rows.length; i++) {\n"
           "      var p = rows[i], r = fn(p.factor, p.exposureCurrency, p.custody, effDur(p.factor, p.durationBucket));\n"
           "      var x = p.endValue * r, bk = hmBucket(p.factor, p.custody);\n"
           "      imp += x;\n"
           "      if (x >= 0) gGain += x; else gLoss += x;\n"
           "      bktMap[bk] = (bktMap[bk] || 0) + x;\n"
           "      if (Math.abs(x) > bAbs) { bAbs = Math.abs(x); bName = p.fullName; }\n"
           "    }\n"
           "    var postNom = tot + imp, nomPct = pct(imp);\n"
           "    var realPost = Math.abs(1 + ipca) > 1e-9 ? postNom / (1 + ipca) : postNom;\n"
           "    var realPct = Math.abs(tot) > 1e-6 ? 100 * (realPost / tot - 1) : 0;\n"
           "    var usdPost = Math.abs(1 + fxUsd) > 1e-9 ? postNom / (1 + fxUsd) : postNom;\n"
           "    var usdPct = Math.abs(tot) > 1e-6 ? 100 * (usdPost / tot - 1) : 0;\n"
           "    var hedgeOff = gLoss < -1e-6 ? Math.min(100, 100 * gGain / Math.abs(gLoss)) : 100;\n"
           "    var bContribs = {};\n"
           "    for (var bi = 0; bi < buckets.length; bi++) bContribs[buckets[bi]] = pct(bktMap[buckets[bi]] || 0);\n"
           "    return { id: id, label: D.brScenLabels[id] || id, desc: D.brScenDescs[id] || '', fxUsdShock: fxUsd, ipcaShock: ipca, yieldShockBps: yBps, b3HaircutPct: b3Hc * 100, nominalImpact: imp, nominalReturnPct: nomPct, postNominalValue: postNom, realImpact: realPost - tot, realReturnPct: realPct, usdPowerReturnPct: usdPct, hedgeOffsetPct: hedgeOff, topDriver: bAbs > 1e-6 ? bName : '—', bucketContributions: bContribs };\n"
           "  }\n"
           "  var scs = [\n"
           "    evalBr('br-fiscal-dominance', 0.40, 0.12, 450, 0, function(f, c, cu, ed) {\n"
           "      if (f === 'brl-cdi') return 0.02;\n"
           "      if (f === 'brl-ipca') return clamp(-0.045 * ed, -0.65, 0.25);\n"
           "      if (f === 'brl-pre') return clamp(-0.055 * ed, -0.65, 0.25);\n"
           "      if (f === 'brl-rv') return -0.40;\n"
           "      if (f === 'usd-rf') return 1.02 * 1.40 - 1;\n"
           "      if (f === 'usd-global' || f === 'eur-other-fx') return 0.95 * 1.40 - 1;\n"
           "      if (f === 'crypto-gold') return 1.05 * 1.40 - 1;\n"
           "      return 0;\n"
           "    }),\n"
           "    evalBr('br-stagflation', 0.25, 0.16, 250, 0, function(f, c, cu, ed) {\n"
           "      if (f === 'brl-cdi') return 0.13;\n"
           "      if (f === 'brl-ipca') return 1.16 * clamp(1.0 - 0.025 * ed, 0.35, 1.25) - 1;\n"
           "      if (f === 'brl-pre') return clamp(-0.040 * ed, -0.60, 0.20);\n"
           "      if (f === 'brl-rv') return -0.22;\n"
           "      if (f === 'usd-rf') return 1.03 * 1.25 - 1;\n"
           "      if (f === 'usd-global' || f === 'eur-other-fx') return 0.95 * 1.25 - 1;\n"
           "      if (f === 'crypto-gold') return 1.10 * 1.25 - 1;\n"
           "      return 0;\n"
           "    }),\n"
           "    evalBr('br-acute-political', 0.20, 0.03, 200, 0, function(f, c, cu, ed) {\n"
           "      if (f === 'brl-cdi') return 0.005;\n"
           "      if (f === 'brl-ipca') return clamp(-0.020 * ed, -0.50, 0.20);\n"
           "      if (f === 'brl-pre') return clamp(-0.025 * ed, -0.55, 0.20);\n"
           "      if (f === 'brl-rv') return -0.25;\n"
           "      if (f === 'usd-rf') return 1.01 * 1.20 - 1;\n"
           "      if (f === 'usd-global' || f === 'eur-other-fx') return 0.20;\n"
           "      if (f === 'crypto-gold') return 1.02 * 1.20 - 1;\n"
           "      return 0;\n"
           "    }),\n"
           "    evalBr('br-perfect-storm', 0.35, 0.10, 350, 0, function(f, c, cu, ed) {\n"
           "      if (f === 'brl-cdi') return 0.01;\n"
           "      if (f === 'brl-ipca') return clamp(-0.035 * ed, -0.60, 0.20);\n"
           "      if (f === 'brl-pre') return clamp(-0.045 * ed, -0.65, 0.20);\n"
           "      if (f === 'brl-rv') return -0.45;\n"
           "      if (f === 'usd-rf') return 1.04 * 1.35 - 1;\n"
           "      if (f === 'usd-global' || f === 'eur-other-fx') return 0.70 * 1.35 - 1;\n"
           "      if (f === 'crypto-gold') return 0.90 * 1.35 - 1;\n"
           "      return 0;\n"
           "    }),\n"
           "    evalBr('br-sovereign-confiscation', 0.80, 0.35, 600, 0.35, function(f, c, cu, ed) {\n"
           "      var re = 0;\n"
           "      if (f === 'brl-cdi') re = -0.25;\n"
           "      else if (f === 'brl-ipca') re = clamp(-0.35 - 0.040 * ed, -0.75, 0);\n"
           "      else if (f === 'brl-pre') re = -0.55;\n"
           "      else if (f === 'brl-rv') re = -0.60;\n"
           "      else if (f === 'usd-rf') re = 1.03 * 1.80 - 1;\n"
           "      else if (f === 'usd-global' || f === 'eur-other-fx') re = 0.95 * 1.80 - 1;\n"
           "      else if (f === 'crypto-gold') re = 1.10 * 1.80 - 1;\n"
           "      if (cu === 'br-b3-fx' || (cu === 'br-local' && c !== D.currencyIso)) return (1 + re) * 0.65 - 1;\n"
           "      return re;\n"
           "    })\n"
           "  ];\n"
           "  return { totalValue: tot, riskScore: score, brlCurrencyPct: brlPct, sovereignBrPct: sovPct, b3DollarizedPct: b3Pct, b3FxRfPct: b3RfPct, b3FxRvPct: b3RvPct, jurisdictionBrPct: jurBrPct, offshoreProtectedPct: offPct, offshoreRfPct: offRfPct, offshoreRvPct: offRvPct, offshoreCryptoGoldPct: offCgPct, longDurationBrPct: longPct, fiscalHedgeOffsetPct: scs[0].hedgeOffsetPct, scenarios: scs };\n"
           "}\n"
           "function renderAll() {\n"
           "  var rawPos = D.fxAttribution.positions || [];\n"
           "  var rows = [], visRows = [];\n"
           "  var fMap = {}, ltMap = {}, cMap = {};\n"
           "  var ltOrder = ['brl-cdi','brl-ipca','brl-pre','brl-rv','br-b3-fx-rf','br-b3-fx-rv','offshore-usd-rf','offshore-eq','offshore-crypto-gold','usd-rf','usd-global','eur-other-fx','crypto-gold'];\n"
           "  function ltBucket(f, cust) {\n"
           "    if (cust === 'br-b3-fx') return (f === 'usd-rf') ? 'br-b3-fx-rf' : 'br-b3-fx-rv';\n"
           "    if (cust === 'offshore' || cust === 'self-custody') {\n"
           "      if (f === 'usd-rf') return 'offshore-usd-rf';\n"
           "      if (f === 'crypto-gold') return 'offshore-crypto-gold';\n"
           "      return 'offshore-eq';\n"
           "    }\n"
           "    return f;\n"
           "  }\n"
           "  var totEnd = 0, foreignEnd = 0, usdEnd = 0;\n"
           "  var totPnl = 0, totLoc = 0, totFx = 0, totCross = 0, totStart = 0, totFlow = 0, totCap = 0;\n"
           "  for (var i = 0; i < rawPos.length; i++) {\n"
           "    var ep = getEffPos(rawPos[i]);\n"
           "    rows.push(ep);\n"
           "    totEnd += ep.endValue; totStart += ep.startValue; totFlow += ep.netFlow;\n"
           "    totPnl += ep.totalPnl; totLoc += ep.localPnl; totFx += ep.fxPnl; totCross += ep.crossPnl;\n"
           "    totCap += Math.max(0, ep.startValue + 0.5 * ep.netFlow);\n"
           "    if (ep.exposureCurrency !== D.currencyIso) foreignEnd += ep.endValue;\n"
           "    if (ep.exposureCurrency === 'USD') usdEnd += ep.endValue;\n"
           "    fMap[ep.factor] = (fMap[ep.factor] || 0) + ep.endValue;\n"
           "    var lb = ltBucket(ep.factor, ep.custody);\n"
           "    ltMap[lb] = (ltMap[lb] || 0) + ep.endValue;\n"
           "    cMap[ep.exposureCurrency] = (cMap[ep.exposureCurrency] || 0) + ep.endValue;\n"
           "    if (D.showZero || Math.abs(ep.endValue) > 1e-4 || Math.abs(ep.startValue) > 1e-4 || Math.abs(ep.totalPnl) > 1e-4) visRows.push(ep);\n"
           "  }\n"
           "  var fxPct = Math.abs(totEnd) > 1e-6 ? 100 * foreignEnd / totEnd : 0;\n"
           "  var usdPct = Math.abs(totEnd) > 1e-6 ? 100 * usdEnd / totEnd : 0;\n"
           "  var b3RfPct = Math.abs(totEnd) > 1e-6 ? 100 * (ltMap['br-b3-fx-rf'] || 0) / totEnd : 0;\n"
           "  var b3RvPct = Math.abs(totEnd) > 1e-6 ? 100 * (ltMap['br-b3-fx-rv'] || 0) / totEnd : 0;\n"
           "  var offRfPct = Math.abs(totEnd) > 1e-6 ? 100 * (ltMap['offshore-usd-rf'] || 0) / totEnd : 0;\n"
           "  var offRvPct = Math.abs(totEnd) > 1e-6 ? 100 * (ltMap['offshore-eq'] || 0) / totEnd : 0;\n"
           "  var pTotR = totCap > 1e-6 ? 100 * totPnl / totCap : 0;\n"
           "  var pLocR = totCap > 1e-6 ? 100 * totLoc / totCap : 0;\n"
           "  var pFxR = totCap > 1e-6 ? 100 * totFx / totCap : 0;\n"
           "  var tr = D.tailRisk || {};\n"
           "  var kpiHost = el('kpis');\n"
           "  if (kpiHost) {\n"
           "    var confPct = Math.round((tr.confidence || 0.95) * 100);\n"
           "    var cards = [\n"
           "      { lbl: D.labels.kpiEndVal, val: fmtCur(totEnd), sub: D.labels.foreignExp + ': ' + fmtPct(fxPct, 1) + ' (B3 RF/RV ' + fmtPct(b3RfPct, 1) + '/' + fmtPct(b3RvPct, 1) + ' | Offsh. ' + fmtPct(offRfPct, 1) + '/' + fmtPct(offRvPct, 1) + ')' },\n"
           "      { lbl: D.labels.kpiTotPnl, val: fmtCur(totPnl), cls: totPnl >= 0 ? 'fxr-pos' : 'fxr-neg', sub: D.labels.periodRet + ': ' + fmtPct(pTotR, 2) },\n"
           "      { lbl: D.labels.kpiLocalFx, val: fmtCur(totLoc) + ' / ' + fmtCur(totFx), sub: D.labels.localCol + ': ' + fmtPct(pLocR, 2) + ' | FX: ' + fmtPct(pFxR, 2) },\n"
           "      { lbl: D.labels.kpiVar + ' (' + confPct + '%)', val: tr.hasEnoughData ? fmtPct(100 * tr.histVar, 2) : '—', cls: 'fxr-neg', sub: 'CVaR: ' + (tr.hasEnoughData ? fmtPct(100 * tr.histCvar, 2) : '—') + ' | Vol: ' + (tr.hasEnoughData ? fmtPct(100 * tr.annualizedVol, 1) : '—') },\n"
           "      { lbl: D.labels.kpiMaxDd, val: tr.hasEnoughData ? fmtPct(100 * tr.maxDrawdown, 2) : '—', cls: 'fxr-neg', sub: tr.hasEnoughData ? (tr.numPeriods + ' ' + D.labels.monthsSuffix) : D.labels.needMoreMonths }\n"
           "    ];\n"
           "    kpiHost.innerHTML = '';\n"
           "    for (var i = 0; i < cards.length; i++) {\n"
           "      var c = cards[i], d = document.createElement('div'); d.className = 'fxr-kpi';\n"
           "      var l = document.createElement('div'); l.className = 'fxr-kpi-lbl'; l.textContent = c.lbl;\n"
           "      var v = document.createElement('div'); v.className = 'fxr-kpi-val' + (c.cls ? ' ' + c.cls : ''); v.textContent = c.val;\n"
           "      var s = document.createElement('div'); s.className = 'fxr-kpi-sub'; s.textContent = c.sub;\n"
           "      d.appendChild(l); d.appendChild(v); d.appendChild(s); kpiHost.appendChild(d);\n"
           "    }\n"
           "  }\n"
           "  var fcCv = el('factor-canvas');\n"
           "  if (typeof Chart === 'function' && fcCv) {\n"
           "    if (fChart) { fChart.destroy(); fChart = null; }\n"
           "    var fLbls = [], fVals = [], fCols = ['#0f766e','#0284c7','#7c3aed','#16a34a','#0891b2','#f59e0b','#0d9488','#2563eb','#ca8a04','#0d9488','#2563eb','#ea580c','#ca8a04'];\n"
           "    var fBg = [];\n"
           "    for (var i = 0; i < ltOrder.length; i++) {\n"
           "      var lk = ltOrder[i], fv = ltMap[lk] || 0;\n"
           "      if (Math.abs(fv) > 1e-4) { fLbls.push((D.ltBucketLabels && D.ltBucketLabels[lk]) || D.factorLabels[lk] || lk); fVals.push(fv); fBg.push(fCols[i % fCols.length]); }\n"
           "    }\n"
           "    fChart = new Chart(fcCv.getContext('2d'), {\n"
           "      type: 'horizontalBar',\n"
           "      data: { labels: fLbls, datasets: [{ label: D.labels.endVal, data: fVals, backgroundColor: fBg }] },\n"
           "      options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, legend: { display: false }, tooltips: { callbacks: { label: function(it) { var w = totEnd > 1e-6 ? 100 * it.xLabel / totEnd : 0; return fmtCur(it.xLabel) + ' (' + fmtPct(w, 1) + ')'; } } }, scales: { xAxes: [{ ticks: { callback: function(v) { return fmtCur(v); } } }] } }\n"
           "    });\n"
           "  }\n"
           "  var crCv = el('currency-canvas');\n"
           "  if (typeof Chart === 'function' && crCv) {\n"
           "    if (cChart) { cChart.destroy(); cChart = null; }\n"
           "    var cKeys = []; for (var ck in cMap) if (Object.prototype.hasOwnProperty.call(cMap, ck) && Math.abs(cMap[ck]) > 1e-4) cKeys.push(ck);\n"
           "    cKeys.sort(function(a,b) { return cMap[b] - cMap[a]; });\n"
           "    var cVals = [], cCols = ['#0f766e','#2563eb','#d97706','#7c3aed','#dc2626','#0891b2'];\n"
           "    for (var i = 0; i < cKeys.length; i++) cVals.push(cMap[cKeys[i]]);\n"
           "    cChart = new Chart(crCv.getContext('2d'), {\n"
           "      type: 'doughnut',\n"
           "      data: { labels: cKeys, datasets: [{ data: cVals, backgroundColor: cCols.slice(0, cKeys.length) }] },\n"
           "      options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, tooltips: { callbacks: { label: function(it, data) { var v = data.datasets[0].data[it.index]; var w = totEnd > 1e-6 ? 100 * v / totEnd : 0; return data.labels[it.index] + ': ' + fmtCur(v) + ' (' + fmtPct(w, 1) + ')'; } } } }\n"
           "    });\n"
           "  }\n"
           "  var ltHost = el('lookthrough-table');\n"
           "  if (ltHost) {\n"
           "    ltHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.account, D.labels.tickerCol, D.labels.factorCol, D.labels.expCurrCol, D.labels.custodyCol, D.labels.durationCol, D.labels.endVal, D.labels.weightCol];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 5) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < visRows.length; i++) {\n"
           "      (function(ep) {\n"
           "        var tr = document.createElement('tr');\n"
           "        var tdA = document.createElement('td'); tdA.textContent = ep.fullName; tr.appendChild(tdA);\n"
           "        var tdT = document.createElement('td'); tdT.textContent = ep.ticker; tr.appendChild(tdT);\n"
           "        var tdF = document.createElement('td');\n"
           "        var selF = document.createElement('select'); selF.className = 'fxr-select';\n"
           "        for (var fk in D.factorLabels) {\n"
           "          if (!Object.prototype.hasOwnProperty.call(D.factorLabels, fk)) continue;\n"
           "          var opt = document.createElement('option'); opt.value = fk; opt.textContent = D.factorLabels[fk];\n"
           "          if (fk === ep.factor) opt.selected = true; selF.appendChild(opt);\n"
           "        }\n"
           "        tdF.appendChild(selF); tr.appendChild(tdF);\n"
           "        var tdC = document.createElement('td');\n"
           "        var selC = document.createElement('select'); selC.className = 'fxr-select';\n"
           "        for (var ci = 0; ci < D.currencyChoices.length; ci++) {\n"
           "          var cc = D.currencyChoices[ci], optC = document.createElement('option'); optC.value = cc; optC.textContent = cc;\n"
           "          if (cc === ep.exposureCurrency) optC.selected = true; selC.appendChild(optC);\n"
           "        }\n"
           "        tdC.appendChild(selC); tr.appendChild(tdC);\n"
           "        var tdCu = document.createElement('td');\n"
           "        var selCu = document.createElement('select'); selCu.className = 'fxr-select';\n"
           "        for (var ck in D.custodyLabels) {\n"
           "          if (!Object.prototype.hasOwnProperty.call(D.custodyLabels, ck)) continue;\n"
           "          var optCu = document.createElement('option'); optCu.value = ck; optCu.textContent = D.custodyLabels[ck];\n"
           "          if (ck === ep.custody) optCu.selected = true; selCu.appendChild(optCu);\n"
           "        }\n"
           "        tdCu.appendChild(selCu); tr.appendChild(tdCu);\n"
           "        var tdD = document.createElement('td');\n"
           "        var selD = document.createElement('select'); selD.className = 'fxr-select';\n"
           "        for (var dk in D.durationLabels) {\n"
           "          if (!Object.prototype.hasOwnProperty.call(D.durationLabels, dk)) continue;\n"
           "          var optD = document.createElement('option'); optD.value = dk; optD.textContent = D.durationLabels[dk];\n"
           "          if (dk === ep.durationBucket) optD.selected = true; selD.appendChild(optD);\n"
           "        }\n"
           "        selD.disabled = (ep.factor !== 'brl-ipca' && ep.factor !== 'brl-pre');\n"
           "        function onChg() {\n"
           "          var needsDur = (selF.value === 'brl-ipca' || selF.value === 'brl-pre');\n"
           "          if (!needsDur) selD.value = 'na';\n"
           "          else if (selD.value === 'na') selD.value = 'medium';\n"
           "          selD.disabled = !needsDur;\n"
           "          overrides[ep.guid] = { factor: selF.value, currency: selC.value, custody: selCu.value, durationBucket: selD.value };\n"
           "          syncReportOptions(D.reportId, [{ section: D.optSectionRisk, name: D.optOverridesName, value: serializeOverrides() }]);\n"
           "          renderAll();\n"
           "        }\n"
           "        selF.onchange = onChg; selC.onchange = onChg; selCu.onchange = onChg; selD.onchange = onChg;\n"
           "        tdD.appendChild(selD); tr.appendChild(tdD);\n"
           "        var w = Math.abs(totEnd) > 1e-6 ? 100 * ep.endValue / totEnd : 0;\n"
           "        var vals = [fmtCur(ep.endValue), fmtPct(w, 1)];\n"
           "        for (var c = 0; c < vals.length; c++) { var td = document.createElement('td'); td.className = 'fxr-num'; td.textContent = vals[c]; tr.appendChild(td); }\n"
           "        tbody.appendChild(tr);\n"
           "      })(visRows[i]);\n"
           "    }\n"
           "    tbl.appendChild(tbody); ltHost.appendChild(tbl);\n"
           "  }\n"
           "  var fxCv = el('fx-canvas');\n"
           "  if (typeof Chart === 'function' && fxCv) {\n"
           "    if (fxChart) { fxChart.destroy(); fxChart = null; }\n"
           "    var aLbls = [], aLoc = [], aFx = [], aCross = [];\n"
           "    for (var i = 0; i < visRows.length; i++) {\n"
           "      var r = visRows[i]; aLbls.push(r.fullName.split('.').slice(-2).join('.'));\n"
           "      aLoc.push(r.localPnl); aFx.push(r.fxPnl); aCross.push(r.crossPnl);\n"
           "    }\n"
           "    fxChart = new Chart(fxCv.getContext('2d'), {\n"
           "      type: 'horizontalBar',\n"
           "      data: { labels: aLbls, datasets: [\n"
           "        { label: D.labels.localCol, data: aLoc, backgroundColor: '#16a34a', stack: 'fx' },\n"
           "        { label: D.labels.fxCol, data: aFx, backgroundColor: '#2563eb', stack: 'fx' },\n"
           "        { label: D.labels.crossCol, data: aCross, backgroundColor: '#94a3b8', stack: 'fx' }\n"
           "      ] },\n"
           "      options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, tooltips: { mode: 'index', intersect: false, callbacks: { label: function(it, d) { return d.datasets[it.datasetIndex].label + ': ' + fmtCur(it.xLabel); } } }, scales: { xAxes: [{ stacked: true, ticks: { callback: function(v) { return fmtCur(v); } } }], yAxes: [{ stacked: true }] } }\n"
           "    });\n"
           "  }\n"
           "  var fxHost = el('fx-table');\n"
           "  if (fxHost) {\n"
           "    fxHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.account, D.labels.expCurrCol, D.labels.startVal, D.labels.netFlow, D.labels.endVal, D.labels.localRetCol, D.labels.fxRetCol, D.labels.totRetCol, D.labels.localCol, D.labels.fxCol, D.labels.crossCol, D.labels.totPnlCol];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 1) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < visRows.length; i++) {\n"
           "      var r = visRows[i], tr = document.createElement('tr');\n"
           "      var fTag = r.custody === 'br-b3-fx' ? (r.exposureCurrency + (r.factor === 'usd-rf' ? ' (B3 RF)' : ' (B3 RV)')) : ((r.custody === 'offshore' || r.custody === 'self-custody') ? (r.exposureCurrency + (r.factor === 'usd-rf' ? ' (Offsh. RF)' : (r.factor === 'crypto-gold' ? ' (Offsh. Cr/Au)' : ' (Offsh. RV)'))) : r.exposureCurrency);\n"
           "      var cells = [r.fullName, fTag, fmtCur(r.startValue), fmtCur(r.netFlow), fmtCur(r.endValue), fmtPct(100*r.localReturn, 2), fmtPct(100*r.fxReturn, 2), fmtPct(100*r.totalReturn, 2), fmtCur(r.localPnl), fmtCur(r.fxPnl), fmtCur(r.crossPnl), fmtCur(r.totalPnl)];\n"
           "      for (var c = 0; c < cells.length; c++) { var td = document.createElement('td'); if (c > 1) td.className = 'fxr-num'; td.textContent = cells[c]; tr.appendChild(td); }\n"
           "      tbody.appendChild(tr);\n"
           "    }\n"
           "    tbl.appendChild(tbody);\n"
           "    var tfoot = document.createElement('tfoot'), fr = document.createElement('tr'); fr.className = 'fxr-tot';\n"
           "    var fcells = [D.labels.total, '', fmtCur(totStart), fmtCur(totFlow), fmtCur(totEnd), fmtPct(pLocR, 2), fmtPct(pFxR, 2), fmtPct(pTotR, 2), fmtCur(totLoc), fmtCur(totFx), fmtCur(totCross), fmtCur(totPnl)];\n"
           "    for (var c = 0; c < fcells.length; c++) { var td = document.createElement('td'); if (c > 1) td.className = 'fxr-num'; td.textContent = fcells[c]; fr.appendChild(td); }\n"
           "    tfoot.appendChild(fr); tbl.appendChild(tfoot); fxHost.appendChild(tbl);\n"
           "  }\n"
           "  var trHost = el('tail-risk-box');\n"
           "  if (trHost) {\n"
           "    trHost.innerHTML = '';\n"
           "    if (!tr.hasEnoughData) {\n"
           "      var p = document.createElement('p'); p.className = 'fxr-note'; p.textContent = D.labels.needMoreMonths; trHost.appendChild(p);\n"
           "    } else {\n"
           "      var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "      var hdrs = [D.labels.monthsObs, D.labels.annVol, 'Hist VaR (' + confPct + '%)', 'Hist CVaR (' + confPct + '%)', 'Param VaR (' + confPct + '%)', 'Cornish-Fisher VaR', D.labels.worstMo, D.labels.bestMo, D.labels.kpiMaxDd, D.labels.skewKurt];\n"
           "      var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "      for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "      thead.appendChild(hr); tbl.appendChild(thead);\n"
           "      var tbody = document.createElement('tbody'), row = document.createElement('tr');\n"
           "      var vs = [String(tr.numPeriods), fmtPct(100*tr.annualizedVol, 2), fmtPct(100*tr.histVar, 2), fmtPct(100*tr.histCvar, 2), fmtPct(100*tr.paramVar, 2), fmtPct(100*tr.cfVar, 2), fmtPct(100*tr.worstPeriod, 2), fmtPct(100*tr.bestPeriod, 2), fmtPct(100*tr.maxDrawdown, 2), tr.skewness.toFixed(2) + ' / ' + tr.excessKurtosis.toFixed(2)];\n"
           "      for (var c = 0; c < vs.length; c++) { var td = document.createElement('td'); td.className = 'fxr-num'; td.textContent = vs[c]; row.appendChild(td); }\n"
           "      tbody.appendChild(row); tbl.appendChild(tbody); trHost.appendChild(tbl);\n"
           "    }\n"
           "  }\n"
           "  latestRows = rows;\n"
           "  latestTotEnd = totEnd;\n"
           "  renderStress();\n"
           "  renderBrazilTail();\n"
           "  renderHedgePlanner();\n"
           "}\n"
           "function renderStress() {\n"
           "  var scList = computeParametricShocks(latestRows).concat(D.stress.historical || []);\n"
           "  var cust = scList.length && scList[0].id === 'custom' ? scList[0] : null;\n"
           "  var sumHost = el('custom-summary');\n"
           "  if (sumHost && cust) {\n"
           "    sumHost.innerHTML = '';\n"
           "    var titleEl = document.createElement('strong');\n"
           "    titleEl.textContent = cust.label + ':';\n"
           "    sumHost.appendChild(titleEl);\n"
           "    var valsEl = document.createElement('span');\n"
           "    valsEl.className = 'fxr-custom-vals';\n"
           "    var cls = cust.portfolioImpact >= 0 ? 'fxr-pos' : 'fxr-neg';\n"
           "    function addMetric(lblTxt, valTxt, valCls) {\n"
           "      var item = document.createElement('span');\n"
           "      item.textContent = lblTxt + ': ';\n"
           "      var v = document.createElement('strong');\n"
           "      if (valCls) v.className = valCls;\n"
           "      v.textContent = valTxt;\n"
           "      item.appendChild(v);\n"
           "      valsEl.appendChild(item);\n"
           "    }\n"
           "    addMetric(D.labels.impactCol, fmtCur(cust.portfolioImpact), cls);\n"
           "    addMetric(D.labels.retImpactCol, fmtPct(cust.portfolioReturnPct, 2), cls);\n"
           "    addMetric(D.labels.postValCol, fmtCur(cust.postShockValue), '');\n"
           "    addMetric(D.labels.driverCol, cust.topDriver, '');\n"
           "    sumHost.appendChild(valsEl);\n"
           "  }\n"
           "  var stCv = el('stress-canvas');\n"
           "  if (typeof Chart === 'function' && stCv) {\n"
           "    var sLbls = [], sVals = [], sCols = [];\n"
           "    for (var i = 0; i < scList.length; i++) {\n"
           "      sLbls.push(scList[i].label); sVals.push(scList[i].portfolioImpact);\n"
           "      if (scList[i].id === 'custom') {\n"
           "        sCols.push(scList[i].portfolioImpact >= 0 ? '#16a34a' : '#4f46e5');\n"
           "      } else {\n"
           "        sCols.push(scList[i].portfolioImpact >= 0 ? '#16a34a' : (scList[i].category === 'historical' ? '#b45309' : '#dc2626'));\n"
           "      }\n"
           "    }\n"
           "    if (sChart) {\n"
           "      sChart.data.labels = sLbls;\n"
           "      sChart.data.datasets[0].data = sVals;\n"
           "      sChart.data.datasets[0].backgroundColor = sCols;\n"
           "      sChart.update(0);\n"
           "    } else {\n"
           "      sChart = new Chart(stCv.getContext('2d'), {\n"
           "        type: 'horizontalBar',\n"
           "        data: { labels: sLbls, datasets: [{ label: D.labels.impactCol, data: sVals, backgroundColor: sCols }] },\n"
           "        options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, legend: { display: false }, tooltips: { callbacks: { label: function(it) { var pct = latestTotEnd > 1e-6 ? 100 * it.xLabel / latestTotEnd : 0; return fmtCur(it.xLabel) + ' (' + fmtPct(pct, 2) + ')'; } } }, scales: { xAxes: [{ ticks: { callback: function(v) { return fmtCur(v); } } }] } }\n"
           "      });\n"
           "    }\n"
           "  }\n"
           "  var stHost = el('stress-table');\n"
           "  if (stHost) {\n"
           "    stHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.scenarioCol, D.labels.catCol, D.labels.impactCol, D.labels.retImpactCol, D.labels.postValCol, D.labels.driverCol];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 1 && h < 5) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < scList.length; i++) {\n"
           "      var s = scList[i], trw = document.createElement('tr');\n"
           "      if (s.id === 'custom') trw.className = 'fxr-custom-row';\n"
           "      var cells = [s.label, s.category === 'historical' ? D.labels.catHist : D.labels.catParam, fmtCur(s.portfolioImpact), fmtPct(s.portfolioReturnPct, 2), fmtCur(s.postShockValue), s.topDriver];\n"
           "      for (var c = 0; c < cells.length; c++) {\n"
           "        var td = document.createElement('td');\n"
           "        if (c > 1 && c < 5) td.className = 'fxr-num' + (c === 2 || c === 3 ? (s.portfolioImpact >= 0 ? ' fxr-pos' : ' fxr-neg') : '');\n"
           "        td.textContent = cells[c]; trw.appendChild(td);\n"
           "      }\n"
           "      tbody.appendChild(trw);\n"
           "    }\n"
           "    tbl.appendChild(tbody); stHost.appendChild(tbl);\n"
           "  }\n"
           "}\n"
           "function renderBrazilTail() {\n"
           "  var br = computeBrazilTailRisk(latestRows);\n"
           "  var brScs = br.scenarios || [];\n"
           "  var kHost = el('br-tail-kpis');\n"
           "  if (kHost) {\n"
           "    var scLvl = br.riskScore >= 70 ? D.labels.riskHigh : (br.riskScore >= 40 ? D.labels.riskMed : D.labels.riskLow);\n"
           "    var scCls = br.riskScore >= 70 ? 'fxr-neg' : (br.riskScore >= 40 ? '' : 'fxr-pos');\n"
           "    var bCards = [\n"
           "      { lbl: D.labels.brRiskScore, val: br.riskScore.toFixed(0) + ' / 100', cls: scCls, sub: scLvl + ' | ' + D.labels.longRf + ': ' + fmtPct(br.longDurationBrPct, 1) },\n"
           "      { lbl: D.labels.brCurrencyExp, val: fmtPct(br.brlCurrencyPct, 1), sub: D.labels.brCurrencySub },\n"
           "      { lbl: D.labels.brJurisdiction, val: fmtPct(br.jurisdictionBrPct, 1), cls: br.jurisdictionBrPct > 75 ? 'fxr-neg' : '', sub: D.labels.brLocalShort + ': ' + fmtPct(br.sovereignBrPct, 1) + ' | B3 FX RF/RV: ' + fmtPct(br.b3FxRfPct, 1) + ' / ' + fmtPct(br.b3FxRvPct, 1) },\n"
           "      { lbl: D.labels.brOffshoreProt, val: fmtPct(br.offshoreProtectedPct, 1), cls: br.offshoreProtectedPct >= 20 ? 'fxr-pos' : '', sub: 'Offsh. RF/RV: ' + fmtPct(br.offshoreRfPct, 1) + ' / ' + fmtPct(br.offshoreRvPct, 1) },\n"
           "      { lbl: D.labels.brHedgeOffset, val: fmtPct(br.fiscalHedgeOffsetPct, 0), sub: D.labels.brHedgeSub }\n"
           "    ];\n"
           "    kHost.innerHTML = '';\n"
           "    for (var i = 0; i < bCards.length; i++) {\n"
           "      var c = bCards[i], d = document.createElement('div'); d.className = 'fxr-kpi';\n"
           "      var l = document.createElement('div'); l.className = 'fxr-kpi-lbl'; l.textContent = c.lbl;\n"
           "      var v = document.createElement('div'); v.className = 'fxr-kpi-val' + (c.cls ? ' ' + c.cls : ''); v.textContent = c.val;\n"
           "      var s = document.createElement('div'); s.className = 'fxr-kpi-sub'; s.textContent = c.sub;\n"
           "      d.appendChild(l); d.appendChild(v); d.appendChild(s); kHost.appendChild(d);\n"
           "    }\n"
           "  }\n"
           "  var lensHost = el('br-lens-bar');\n"
           "  if (lensHost) {\n"
           "    lensHost.innerHTML = '';\n"
           "    var lensLbl = document.createElement('span'); lensLbl.className = 'fxr-lens-lbl'; lensLbl.textContent = D.labels.lensLabel + ':';\n"
           "    lensHost.appendChild(lensLbl);\n"
           "    var lenses = [\n"
           "      { id: 'nominal', lbl: D.labels.lensNom },\n"
           "      { id: 'real', lbl: D.labels.lensReal },\n"
           "      { id: 'usd', lbl: D.labels.lensUsd }\n"
           "    ];\n"
           "    for (var li = 0; li < lenses.length; li++) {\n"
           "      (function(ln) {\n"
           "        var btn = document.createElement('button'); btn.type = 'button';\n"
           "        btn.className = 'fxr-lens-btn' + (brLens === ln.id ? ' active' : '');\n"
           "        btn.textContent = ln.lbl;\n"
           "        btn.onclick = function() { brLens = ln.id; renderBrazilTail(); };\n"
           "        lensHost.appendChild(btn);\n"
           "      })(lenses[li]);\n"
           "    }\n"
           "  }\n"
           "  function lensPct(sc) {\n"
           "    if (brLens === 'nominal') return sc.nominalReturnPct;\n"
           "    if (brLens === 'usd') return sc.usdPowerReturnPct;\n"
           "    return sc.realReturnPct;\n"
           "  }\n"
           "  var brCv = el('br-tail-canvas');\n"
           "  if (typeof Chart === 'function' && brCv) {\n"
           "    var bLbls = [], bVals = [], bCols = [];\n"
           "    for (var i = 0; i < brScs.length; i++) {\n"
           "      var pv = lensPct(brScs[i]);\n"
           "      bLbls.push(brScs[i].label);\n"
           "      bVals.push(pv);\n"
           "      bCols.push(pv >= 0 ? '#16a34a' : (brScs[i].id === 'br-sovereign-confiscation' ? '#7f1d1d' : '#dc2626'));\n"
           "    }\n"
           "    if (brChart) {\n"
           "      brChart.data.labels = bLbls;\n"
           "      brChart.data.datasets[0].data = bVals;\n"
           "      brChart.data.datasets[0].backgroundColor = bCols;\n"
           "      brChart.update(0);\n"
           "    } else {\n"
           "      brChart = new Chart(brCv.getContext('2d'), {\n"
           "        type: 'horizontalBar',\n"
           "        data: { labels: bLbls, datasets: [{ label: D.labels.retImpactCol, data: bVals, backgroundColor: bCols }] },\n"
           "        options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, legend: { display: false }, tooltips: { callbacks: { label: function(it) { var curBr = computeBrazilTailRisk(latestRows).scenarios; var sc = curBr[it.index]; if (!sc) return fmtPct(it.xLabel, 2); return 'Nom: ' + fmtPct(sc.nominalReturnPct, 1) + ' (' + fmtCur(sc.nominalImpact) + ') | Real: ' + fmtPct(sc.realReturnPct, 1) + ' | USD: ' + fmtPct(sc.usdPowerReturnPct, 1); } } }, scales: { xAxes: [{ ticks: { callback: function(v) { return fmtPct(v, 0); } } }] } }\n"
           "      });\n"
           "    }\n"
           "  }\n"
           "  var btHost = el('br-tail-table');\n"
           "  if (btHost) {\n"
           "    btHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.scenarioCol, D.labels.fxIpcaCol, D.labels.nomImpactCol, D.labels.nomPctCol, D.labels.realPctCol, D.labels.usdPctCol, D.labels.hedgeCol, D.labels.driverCol];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 1 && h < 7) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < brScs.length; i++) {\n"
           "      var s = brScs[i], trw = document.createElement('tr');\n"
           "      if (s.id === 'br-sovereign-confiscation') trw.className = 'fxr-br-extreme';\n"
           "      var fxIpca = 'FX +' + Math.round(s.fxUsdShock * 100) + '% / IPCA ' + Math.round(s.ipcaShock * 100) + '%';\n"
           "      var cells = [s.label, fxIpca, fmtCur(s.nominalImpact), fmtPct(s.nominalReturnPct, 2), fmtPct(s.realReturnPct, 2), fmtPct(s.usdPowerReturnPct, 2), fmtPct(s.hedgeOffsetPct, 0), s.topDriver];\n"
           "      var nums = [s.nominalImpact, s.nominalReturnPct, s.realReturnPct, s.usdPowerReturnPct];\n"
           "      for (var c = 0; c < cells.length; c++) {\n"
           "        var td = document.createElement('td');\n"
           "        if (c > 1 && c < 7) {\n"
           "          var cls = 'fxr-num';\n"
           "          if (c >= 2 && c <= 5) cls += (nums[c - 2] >= 0 ? ' fxr-pos' : ' fxr-neg');\n"
           "          td.className = cls;\n"
           "        }\n"
           "        td.textContent = cells[c]; trw.appendChild(td);\n"
           "      }\n"
           "      tbody.appendChild(trw);\n"
           "    }\n"
           "    tbl.appendChild(tbody); btHost.appendChild(tbl);\n"
           "    var noteP = document.createElement('p'); noteP.className = 'fxr-note'; noteP.style.marginTop = '8px'; noteP.textContent = D.labels.brJurisdictionNote;\n"
           "    btHost.appendChild(noteP);\n"
           "  }\n"
           "  var hmHost = el('br-tail-heatmap');\n"
           "  if (hmHost) {\n"
           "    hmHost.innerHTML = '';\n"
           "    var bOrder = ['br-local-cdi','br-local-ipca','br-local-pre','br-local-rv','br-b3-fx-rf','br-b3-fx-rv','offshore-usd-rf','offshore-eq','offshore-crypto-gold'];\n"
           "    var activeBkts = [];\n"
           "    for (var bi = 0; bi < bOrder.length; bi++) {\n"
           "      var bk = bOrder[bi], hasAny = false;\n"
           "      for (var si = 0; si < brScs.length; si++) {\n"
           "        if (Math.abs((brScs[si].bucketContributions && brScs[si].bucketContributions[bk]) || 0) > 1e-4) { hasAny = true; break; }\n"
           "      }\n"
           "      if (hasAny) activeBkts.push(bk);\n"
           "    }\n"
           "    if (activeBkts.length > 0) {\n"
           "      var hmTitle = document.createElement('div'); hmTitle.className = 'fxr-hm-title'; hmTitle.textContent = D.labels.brHeatmapTitle;\n"
           "      hmHost.appendChild(hmTitle);\n"
           "      var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "      var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "      var th0 = document.createElement('th'); th0.textContent = D.labels.scenarioCol; hr.appendChild(th0);\n"
           "      for (var bi = 0; bi < activeBkts.length; bi++) { var th = document.createElement('th'); th.className = 'fxr-num'; th.textContent = D.brBucketLabels[activeBkts[bi]] || activeBkts[bi]; hr.appendChild(th); }\n"
           "      thead.appendChild(hr); tbl.appendChild(thead);\n"
           "      var tbody = document.createElement('tbody');\n"
           "      for (var si = 0; si < brScs.length; si++) {\n"
           "        var sc = brScs[si], trw = document.createElement('tr');\n"
           "        var tdN = document.createElement('td'); tdN.textContent = sc.label; trw.appendChild(tdN);\n"
           "        for (var bi = 0; bi < activeBkts.length; bi++) {\n"
           "          var v = (sc.bucketContributions && sc.bucketContributions[activeBkts[bi]]) || 0;\n"
           "          var td = document.createElement('td'); td.className = 'fxr-num fxr-hm-cell';\n"
           "          td.textContent = (v >= 0 ? '+' : '') + v.toFixed(1) + '%';\n"
           "          if (v > 0.05) { td.style.background = v >= 5 ? '#bbf7d0' : '#dcfce7'; td.style.color = '#166534'; }\n"
           "          else if (v < -0.05) { td.style.background = v <= -5 ? '#fecaca' : '#fee2e2'; td.style.color = '#7f1d1d'; }\n"
           "          else { td.style.background = '#f8fafc'; td.style.color = '#64748b'; }\n"
           "          trw.appendChild(td);\n"
           "        }\n"
           "        tbody.appendChild(trw);\n"
           "      }\n"
           "      tbl.appendChild(tbody); hmHost.appendChild(tbl);\n"
           "    }\n"
           "  }\n"
           "}\n"
           "function computeResilienceScore(wCR, wCU, extU, offP) {\n"
           "  function clamp(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }\n"
           "  var sCR = 35 * clamp((wCR + 35) / 35, 0, 1);\n"
           "  var sCU = 25 * clamp((wCU + 40) / 40, 0, 1);\n"
           "  var sEx = 20 * clamp((extU + 60) / 50, 0, 1);\n"
           "  var sOf = 20 * clamp(offP / 45, 0, 1);\n"
           "  var sc = clamp(sCR + sCU + sEx + sOf, 0, 100);\n"
           "  var gr = sc >= 85 ? 'A+' : (sc >= 75 ? 'A' : (sc >= 62 ? 'B' : (sc >= 48 ? 'C' : (sc >= 32 ? 'D' : 'F'))));\n"
           "  return { score: sc, grade: gr, coreRealPts: sCR, coreUsdPts: sCU, extremePts: sEx, offshorePts: sOf };\n"
           "}\n"
           "function computeBrazilHedgePlan(rows, cfg) {\n"
           "  function clamp(x, lo, hi) { return Math.max(lo, Math.min(hi, x)); }\n"
           "  var slIds = ['br-local-cdi','br-local-ipca-short','br-local-ipca-long','br-local-pre','br-local-rv','br-b3-fx-rf','br-b3-fx-rv','offshore-usd-rf','offshore-eq','offshore-crypto-gold'];\n"
           "  var m = 10;\n"
           "  var carryVec = [11.0, 11.5, 12.0, 12.0, 13.5, 7.3, 10.8, 7.5, 11.2, 8.5];\n"
           "  var scenDefs = [\n"
           "    { id: 'br-fiscal-dominance', fx: 0.40, ipca: 0.12, r: [0.02, -0.09, -0.36, -0.275, -0.40, 0.428, 0.33, 0.428, 0.33, 0.47] },\n"
           "    { id: 'br-stagflation', fx: 0.25, ipca: 0.16, r: [0.13, 0.102, -0.072, -0.20, -0.22, 0.2875, 0.1875, 0.2875, 0.1875, 0.375] },\n"
           "    { id: 'br-acute-political', fx: 0.20, ipca: 0.03, r: [0.005, -0.04, -0.16, -0.125, -0.25, 0.212, 0.20, 0.212, 0.20, 0.224] },\n"
           "    { id: 'br-perfect-storm', fx: 0.35, ipca: 0.10, r: [0.01, -0.07, -0.28, -0.225, -0.45, 0.404, -0.055, 0.404, -0.055, 0.215] },\n"
           "    { id: 'br-sovereign-confiscation', fx: 0.80, ipca: 0.35, r: [-0.25, -0.43, -0.67, -0.55, -0.60, 0.2051, 0.1115, 0.854, 0.71, 0.98] }\n"
           "  ];\n"
           "  function slIdx(p) {\n"
           "    if (p.custody === 'br-b3-fx') return (p.factor === 'usd-rf') ? 5 : 6;\n"
           "    if (p.custody === 'offshore' || p.custody === 'self-custody') {\n"
           "      if (p.factor === 'usd-rf') return 7;\n"
           "      if (p.factor === 'crypto-gold') return 9;\n"
           "      return 8;\n"
           "    }\n"
           "    if (p.factor === 'brl-ipca') return p.durationBucket === 'short' ? 1 : 2;\n"
           "    if (p.factor === 'brl-pre') return 3;\n"
           "    if (p.factor === 'brl-rv') return 4;\n"
           "    if (p.exposureCurrency !== D.currencyIso) return (p.factor === 'usd-rf') ? 5 : 6;\n"
           "    return 0;\n"
           "  }\n"
           "  var valVec = [0,0,0,0,0,0,0,0,0,0], totVal = 0;\n"
           "  for (var i = 0; i < rows.length; i++) {\n"
           "    var mv = Math.max(0, rows[i].endValue || 0), idx = slIdx(rows[i]);\n"
           "    totVal += mv; valVec[idx] += mv;\n"
           "  }\n"
           "  var w0 = [];\n"
           "  for (var i = 0; i < m; i++) w0.push(totVal > 1e-6 ? valVec[i] / totVal : (i === 0 ? 1 : 0));\n"
           "  function vecCarry(w) { var s = 0; for (var i = 0; i < m; i++) s += w[i] * carryVec[i]; return s; }\n"
           "  var baseCarry = vecCarry(w0);\n"
           "  function offSum(w) { return w[7] + w[8] + w[9]; }\n"
           "  function defSum(w) { return w[5] + w[6] + w[7] + w[8] + w[9]; }\n"
           "  function scenMetrics(w, sc) {\n"
           "    var nr = 0; for (var i = 0; i < m; i++) nr += w[i] * sc.r[i];\n"
           "    var pn = 1 + nr;\n"
           "    return { id: sc.id, nominalReturnPct: 100 * nr, realReturnPct: 100 * (pn / (1 + sc.ipca) - 1), usdPowerReturnPct: 100 * (pn / (1 + sc.fx) - 1) };\n"
           "  }\n"
           "  function worstAndAvg(w, lens, incExt) {\n"
           "    var lim = incExt ? 5 : 4, wv = 1e9, av = 0;\n"
           "    for (var s = 0; s < lim; s++) {\n"
           "      var sm = scenMetrics(w, scenDefs[s]);\n"
           "      var v = lens === 'usd' ? sm.usdPowerReturnPct : (lens === 'nominal' ? sm.nominalReturnPct : sm.realReturnPct);\n"
           "      if (v < wv) wv = v; av += v;\n"
           "    }\n"
           "    return { worst: wv, avg: av / lim };\n"
           "  }\n"
           "  function evalProf(id, lbl, w, lens, maxLoss, minOff, incExt) {\n"
           "    var scs = [], wCR = 1e9, wCU = 1e9, wAR = 1e9, wAU = 1e9;\n"
           "    for (var s = 0; s < 5; s++) {\n"
           "      var sm = scenMetrics(w, scenDefs[s]); scs.push(sm);\n"
           "      if (s < 4) { if (sm.realReturnPct < wCR) wCR = sm.realReturnPct; if (sm.usdPowerReturnPct < wCU) wCU = sm.usdPowerReturnPct; }\n"
           "      if (sm.realReturnPct < wAR) wAR = sm.realReturnPct; if (sm.usdPowerReturnPct < wAU) wAU = sm.usdPowerReturnPct;\n"
           "    }\n"
           "    var b3RfP = 100 * w[5], b3RvP = 100 * w[6], b3P = b3RfP + b3RvP;\n"
           "    var offRfP = 100 * w[7], offRvP = 100 * w[8], offCgP = 100 * w[9], offP = offRfP + offRvP + offCgP, expC = vecCarry(w), l1 = 0;\n"
           "    var wuT = 0, vuC = 0, wkT = 0, vkC = 0, hasBuy = false, wts = {}, dts = {}, dvs = {}, ms = {};\n"
           "    for (var i = 0; i < m; i++) {\n"
           "      var k = slIds[i], wi = w[i], dw = wi - w0[i]; l1 += Math.abs(dw);\n"
           "      wts[k] = 100 * wi; dts[k] = 100 * dw; dvs[k] = totVal * dw;\n"
           "      if (dw > 1e-4) { hasBuy = true; wuT += wi; vuC += valVec[i]; }\n"
           "      if (dw >= -1e-4 && wi > 1e-4) { wkT += wi; vkC += valVec[i]; }\n"
           "    }\n"
           "    var mc = Math.max(0, cfg.monthlyContrib || 0), cNeed = 0;\n"
           "    if (hasBuy && totVal > 1e-6) {\n"
           "      if (wkT > 1e-6 && wkT < 0.99) cNeed = Math.max(0, (wkT * totVal - vkC) / (1 - wkT));\n"
           "      else if (wuT > 1e-6 && wuT < 0.9999) cNeed = Math.max(0, (wuT * totVal - vuC) / (1 - wuT));\n"
           "    }\n"
           "    var mNeed = (mc > 1e-6 && cNeed > 1e-4) ? Math.ceil(cNeed / mc) : 0;\n"
           "    var buys = [], bSum = 0;\n"
           "    for (var i = 0; i < m; i++) { var b = Math.max(0, w[i] * (totVal + cNeed) - valVec[i]); buys.push(b); bSum += b; }\n"
           "    for (var i = 0; i < m; i++) { ms[slIds[i]] = (cNeed > 1e-4 && bSum > 1e-6) ? (mc * buys[i] / bSum) : 0; }\n"
           "    var wa = worstAndAvg(w, lens, incExt);\n"
           "    var res = computeResilienceScore(wCR, wCU, scs[4].usdPowerReturnPct, offP);\n"
           "    var alignPct = clamp(100 - 50 * l1, 0, 100);\n"
           "    return { id: id, label: lbl, targetMet: (offP + 1e-3 >= minOff) && (wa.worst + 1e-3 >= maxLoss), weights: wts, deltas: dts, deltaValues: dvs, monthlySplit: ms, contribNeeded: cNeed, monthsToTarget: mNeed, turnoverPct: 50 * l1, alignmentPct: alignPct, resilienceScore: res.score, resilienceGrade: res.grade, resilienceBreakdown: res, expectedCarryPct: expC, carryDragPct: expC - baseCarry, offshoreProtectedPct: offP, offshoreRfPct: offRfP, offshoreRvPct: offRvP, offshoreCryptoGoldPct: offCgP, b3DollarizedPct: b3P, b3FxRfPct: b3RfP, b3FxRvPct: b3RvP, defensivePct: offP + b3P, worstCoreRealPct: wCR, worstCoreUsdPct: wCU, worstAllRealPct: wAR, worstAllUsdPct: wAU, extremeRealPct: scs[4].realReturnPct, extremeUsdPct: scs[4].usdPowerReturnPct, scenarioReturns: scs };\n"
           "  }\n"
           "  function solveHedge(id, lbl, lens, maxLoss, minOffPct, maxDefPct, incExt) {\n"
           "    var minOff = clamp(minOffPct / 100, 0, 0.85), maxDef = Math.max(minOff, clamp(maxDefPct / 100, 0.10, 0.90));\n"
           "    var maxCry = Math.max(w0[9], 0.15), w = w0.slice();\n"
           "    for (var k = 0; k < 160; k++) {\n"
           "      var step = k < 120 ? 0.01 : 0.0025;\n"
           "      var curOff = offSum(w), curDef = defSum(w), offGap = Math.max(0, minOff - curOff);\n"
           "      var wa = worstAndAvg(w, lens, incExt), wRet = wa.worst, aRet = wa.avg, curCarry = vecCarry(w);\n"
           "      var lossGap = Math.max(0, maxLoss - wRet);\n"
           "      if (offGap <= 1e-4 && lossGap <= 1e-4) break;\n"
           "      var bSc = -1e18, bFr = -1, bTo = -1, bDl = 0;\n"
           "      for (var fr = 0; fr < m; fr++) {\n"
           "        if (w[fr] <= 1e-6) continue;\n"
           "        var dl = Math.min(step, w[fr]);\n"
           "        for (var to = 0; to < m; to++) {\n"
           "          if (fr === to) continue;\n"
           "          if (to === 9 && w[9] + dl > maxCry + 1e-6) continue;\n"
           "          if (to >= 5 && fr < 5 && curDef + dl > maxDef + 1e-6) continue;\n"
           "          if (fr >= 7 && to < 7 && curOff - dl < minOff - 1e-6) continue;\n"
           "          if (offGap > 1e-4 && !(to >= 7 && fr < 7)) continue;\n"
           "          w[fr] -= dl; w[to] += dl;\n"
           "          var wa2 = worstAndAvg(w, lens, incExt), off2 = offSum(w), c2 = vecCarry(w);\n"
           "          var cPen = Math.max(0, curCarry - c2);\n"
           "          var ok = (offGap > 1e-4) ? (off2 > curOff + 1e-6) : (wa2.worst > wRet + 1e-6);\n"
           "          var sc = (offGap > 1e-4) ? (10 * (off2 - curOff) + (wa2.worst - wRet) - 0.12 * cPen) : ((wa2.worst - wRet) + 0.20 * (wa2.avg - aRet) - 0.15 * cPen);\n"
           "          if (ok && sc > bSc) { bSc = sc; bFr = fr; bTo = to; bDl = dl; }\n"
           "          w[fr] += dl; w[to] -= dl;\n"
           "        }\n"
           "      }\n"
           "      if (bFr >= 0) { w[bFr] = Math.max(0, w[bFr] - bDl); w[bTo] += bDl; } else break;\n"
           "    }\n"
           "    return evalProf(id, lbl, w, lens, maxLoss, minOff * 100, incExt);\n"
           "  }\n"
           "  var slv = [];\n"
           "  for (var i = 0; i < m; i++) slv.push({ id: slIds[i], currentValue: valVec[i], currentWeightPct: 100 * w0[i], expectedCarryPct: carryVec[i] });\n"
           "  return {\n"
           "    totalValue: totVal, baseCarryPct: baseCarry, sleeves: slv,\n"
           "    profiles: [\n"
           "      evalProf('current', D.hedgeProfLabels.current, w0, cfg.lens, cfg.maxLossPct, cfg.minOffshorePct, cfg.includeExtreme),\n"
           "      solveHedge('moderate', D.hedgeProfLabels.moderate, 'real', -10.0, 15.0, 40.0, false),\n"
           "      solveHedge('strong', D.hedgeProfLabels.strong, 'real', -5.0, 25.0, 55.0, false),\n"
           "      solveHedge('extreme', D.hedgeProfLabels.extreme, 'usd', -25.0, 45.0, 70.0, true),\n"
           "      solveHedge('custom', D.hedgeProfLabels.custom, cfg.lens, cfg.maxLossPct, cfg.minOffshorePct, cfg.maxDefensivePct, cfg.includeExtreme)\n"
           "    ]\n"
           "  };\n"
           "}\n"
           "function renderHedgePlanner() {\n"
           "  var plan = computeBrazilHedgePlan(latestRows, hedgeCfg);\n"
           "  var profs = plan.profiles || [], slv = plan.sleeves || [];\n"
           "  var curP = profs[0], selP = profs[4] || profs[0];\n"
           "  for (var i = 0; i < profs.length; i++) if (profs[i].id === selectedHedgeId) { selP = profs[i]; break; }\n"
           "  function gradeClass(gr) {\n"
           "    if (gr === 'A+' || gr === 'A') return 'fxr-grade-a';\n"
           "    if (gr === 'B') return 'fxr-grade-b';\n"
           "    if (gr === 'C') return 'fxr-grade-c';\n"
           "    if (gr === 'D') return 'fxr-grade-d';\n"
           "    return 'fxr-grade-f';\n"
           "  }\n"
           "  var scHost = el('hedge-scorecard');\n"
           "  if (scHost && curP && selP) {\n"
           "    scHost.innerHTML = '';\n"
           "    function buildCard(titleTxt, pObj, isRec) {\n"
           "      var col = document.createElement('div'); col.className = 'fxr-sc-col';\n"
           "      var top = document.createElement('div'); top.className = 'fxr-sc-top';\n"
           "      var tEl = document.createElement('div'); tEl.className = 'fxr-sc-lbl'; tEl.textContent = titleTxt; top.appendChild(tEl);\n"
           "      var bdg = document.createElement('span'); bdg.className = 'fxr-grade-badge ' + gradeClass(pObj.resilienceGrade); bdg.textContent = pObj.resilienceGrade;\n"
           "      var scVal = document.createElement('span'); scVal.className = 'fxr-sc-num'; scVal.textContent = Math.round(pObj.resilienceScore) + ' / 100';\n"
           "      var rowG = document.createElement('div'); rowG.className = 'fxr-sc-grade-row'; rowG.appendChild(bdg); rowG.appendChild(scVal);\n"
           "      col.appendChild(top); col.appendChild(rowG);\n"
           "      var trk = document.createElement('div'); trk.className = 'fxr-bar-track';\n"
           "      var fl = document.createElement('div'); fl.className = 'fxr-bar-fill ' + gradeClass(pObj.resilienceGrade); fl.style.width = Math.max(3, Math.min(100, pObj.resilienceScore)).toFixed(0) + '%';\n"
           "      trk.appendChild(fl); col.appendChild(trk);\n"
           "      var bd = pObj.resilienceBreakdown || {};\n"
           "      var subs = [\n"
           "        [D.labels.subCoreReal, bd.coreRealPts || 0, 35],\n"
           "        [D.labels.subCoreUsd, bd.coreUsdPts || 0, 25],\n"
           "        [D.labels.subExtreme, bd.extremePts || 0, 20],\n"
           "        [D.labels.subOffshore, bd.offshorePts || 0, 20]\n"
           "      ];\n"
           "      var subGrid = document.createElement('div'); subGrid.className = 'fxr-subgrid';\n"
           "      for (var si = 0; si < subs.length; si++) {\n"
           "        var item = document.createElement('div'); item.className = 'fxr-subitem';\n"
           "        item.textContent = subs[si][0] + ': ' + subs[si][1].toFixed(0) + '/' + subs[si][2];\n"
           "        subGrid.appendChild(item);\n"
           "      }\n"
           "      col.appendChild(subGrid);\n"
           "      if (isRec) {\n"
           "        var nt = document.createElement('div'); nt.className = 'fxr-sync-tag'; nt.textContent = D.labels.syncedAssetAlloc;\n"
           "        col.appendChild(nt);\n"
           "      }\n"
           "      return col;\n"
           "    }\n"
           "    scHost.appendChild(buildCard(D.labels.curResilienceTitle, curP, false));\n"
           "    var mid = document.createElement('div'); mid.className = 'fxr-sc-mid';\n"
           "    var dPts = selP.resilienceScore - curP.resilienceScore;\n"
           "    var m1 = document.createElement('div'); m1.className = 'fxr-sc-delta ' + (dPts >= 0 ? 'fxr-pos' : 'fxr-neg'); m1.textContent = (dPts >= 0 ? '+' : '') + dPts.toFixed(0) + ' pts';\n"
           "    var m2 = document.createElement('div'); m2.className = 'fxr-sc-lbl'; m2.textContent = D.labels.alignLabel + ': ' + fmtPct(selP.alignmentPct, 1);\n"
           "    var m3 = document.createElement('div'); m3.className = 'fxr-sc-sub'; m3.textContent = D.labels.hedgeCarryDrag + ': ' + fmtPct(selP.carryDragPct, 2);\n"
           "    mid.appendChild(m1); mid.appendChild(m2); mid.appendChild(m3);\n"
           "    scHost.appendChild(mid);\n"
           "    scHost.appendChild(buildCard(D.labels.recResilienceTitle + ' (' + selP.label + ')', selP, true));\n"
           "  }\n"
           "  var sumHost = el('hedge-summary');\n"
           "  if (sumHost && curP && selP) {\n"
           "    sumHost.innerHTML = '';\n"
           "    var badge = document.createElement('span');\n"
           "    badge.className = 'fxr-badge ' + (selP.targetMet ? 'fxr-badge-ok' : 'fxr-badge-warn');\n"
           "    badge.textContent = selP.label + ': ' + (selP.targetMet ? D.labels.hedgeMet : D.labels.hedgeBestCap);\n"
           "    sumHost.appendChild(badge);\n"
           "    var mets = [\n"
           "      D.labels.hedgeWorstReal + ': ' + fmtPct(curP.worstCoreRealPct, 1) + ' -> ' + fmtPct(selP.worstCoreRealPct, 1),\n"
           "      D.labels.hedgeExtremeUsd + ': ' + fmtPct(curP.extremeUsdPct, 1) + ' -> ' + fmtPct(selP.extremeUsdPct, 1),\n"
           "      D.labels.brOffshoreProt + ': ' + fmtPct(curP.offshoreProtectedPct, 1) + ' -> ' + fmtPct(selP.offshoreProtectedPct, 1),\n"
           "      D.labels.hedgeCarryDrag + ': ' + fmtPct(selP.carryDragPct, 2),\n"
           "      D.labels.hedgeMonths + ': ' + (selP.monthsToTarget > 0 ? (selP.monthsToTarget + 'm') : '0m')\n"
           "    ];\n"
           "    for (var mi = 0; mi < mets.length; mi++) { var sp = document.createElement('span'); sp.className = 'fxr-hedge-stat'; sp.textContent = mets[mi]; sumHost.appendChild(sp); }\n"
           "  }\n"
           "  var pHost = el('hedge-profiles-table');\n"
           "  if (pHost) {\n"
           "    pHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.hedgeProfileCol, D.labels.gradeCol, D.labels.hedgeWorstReal, D.labels.hedgeWorstUsd, D.labels.hedgeExtremeUsd, D.labels.hedgeOffshoreCol, D.labels.hedgeB3Col, D.labels.hedgeCarryDrag, D.labels.hedgeTurnover, D.labels.hedgeMonths];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 0) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < profs.length; i++) {\n"
           "      (function(pr) {\n"
           "        var trw = document.createElement('tr');\n"
           "        trw.style.cursor = 'pointer';\n"
           "        if (pr.id === selP.id) trw.className = 'fxr-hedge-sel';\n"
           "        trw.onclick = function() {\n"
           "          selectedHedgeId = pr.id;\n"
           "          if (pr.id !== 'current') {\n"
           "            hedgeCfg.selectedProfile = pr.id;\n"
           "            syncReportOptions(D.reportId, [{ section: D.optSectionRisk, name: D.hedgeOptNames.profile, value: pr.id }]);\n"
           "          }\n"
           "          renderHedgePlanner();\n"
           "        };\n"
           "        var grStr = pr.resilienceGrade + ' (' + Math.round(pr.resilienceScore) + '/100)';\n"
           "        var offStr = fmtPct(pr.offshoreProtectedPct, 1) + ' (' + fmtPct(pr.offshoreRfPct, 0) + '/' + fmtPct(pr.offshoreRvPct, 0) + ')';\n"
           "        var b3Str = fmtPct(pr.b3DollarizedPct, 1) + ' (' + fmtPct(pr.b3FxRfPct, 0) + '/' + fmtPct(pr.b3FxRvPct, 0) + ')';\n"
           "        var cells = [pr.label, grStr, fmtPct(pr.worstCoreRealPct, 1), fmtPct(pr.worstCoreUsdPct, 1), fmtPct(pr.extremeUsdPct, 1), offStr, b3Str, fmtPct(pr.carryDragPct, 2), fmtPct(pr.turnoverPct, 1), pr.id === 'current' ? '—' : (pr.monthsToTarget > 0 ? (pr.monthsToTarget + 'm') : '0m')];\n"
           "        for (var c = 0; c < cells.length; c++) { var td = document.createElement('td'); if (c > 0) td.className = 'fxr-num'; td.textContent = cells[c]; trw.appendChild(td); }\n"
           "        tbody.appendChild(trw);\n"
           "      })(profs[i]);\n"
           "    }\n"
           "    tbl.appendChild(tbody); pHost.appendChild(tbl);\n"
           "  }\n"
           "  var hCv = el('hedge-canvas');\n"
           "  if (typeof Chart === 'function' && hCv && curP && selP) {\n"
           "    var useUsd = (hedgeCfg.lens === 'usd');\n"
           "    var hLbls = [], cVals = [], sVals = [];\n"
           "    for (var si = 0; si < selP.scenarioReturns.length; si++) {\n"
           "      var cs = curP.scenarioReturns[si], ss = selP.scenarioReturns[si];\n"
           "      hLbls.push(D.brScenLabels[ss.id] || ss.id);\n"
           "      cVals.push(useUsd ? cs.usdPowerReturnPct : cs.realReturnPct);\n"
           "      sVals.push(useUsd ? ss.usdPowerReturnPct : ss.realReturnPct);\n"
           "    }\n"
           "    if (hChart) {\n"
           "      hChart.data.labels = hLbls;\n"
           "      hChart.data.datasets[0].label = curP.label;\n"
           "      hChart.data.datasets[0].data = cVals;\n"
           "      hChart.data.datasets[1].label = selP.label;\n"
           "      hChart.data.datasets[1].data = sVals;\n"
           "      hChart.update(0);\n"
           "    } else {\n"
           "      hChart = new Chart(hCv.getContext('2d'), {\n"
           "        type: 'horizontalBar',\n"
           "        data: { labels: hLbls, datasets: [\n"
           "          { label: curP.label, data: cVals, backgroundColor: '#94a3b8' },\n"
           "          { label: selP.label, data: sVals, backgroundColor: '#0f766e' }\n"
           "        ] },\n"
           "        options: { responsive: true, maintainAspectRatio: false, animation: { duration: 120 }, tooltips: { mode: 'index', intersect: false, callbacks: { label: function(it, d) { return d.datasets[it.datasetIndex].label + ': ' + fmtPct(it.xLabel, 1); } } }, scales: { xAxes: [{ ticks: { callback: function(v) { return fmtPct(v, 0); } } }] } }\n"
           "      });\n"
           "    }\n"
           "  }\n"
           "  var dHost = el('hedge-delta-table');\n"
           "  if (dHost && selP) {\n"
           "    dHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'fxr-tbl';\n"
           "    var hdrs = [D.labels.sleeveCol, D.labels.curWeightCol, D.labels.sugWeightCol, D.labels.deltaPctCol, D.labels.deltaValCol, D.labels.monthlyBuyCol];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 0) th.className = 'fxr-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < slv.length; i++) {\n"
           "      var sl = slv[i], k = sl.id, sugW = selP.weights[k] || 0, dw = selP.deltas[k] || 0, dv = selP.deltaValues[k] || 0, mb = selP.monthlySplit[k] || 0;\n"
           "      if (sl.currentWeightPct < 0.05 && sugW < 0.05) continue;\n"
           "      var trw = document.createElement('tr');\n"
           "      var cells = [D.sleeveLabels[k] || k, fmtPct(sl.currentWeightPct, 1), fmtPct(sugW, 1), (dw >= 0 ? '+' : '') + fmtPct(dw, 1), fmtCur(dv), mb > 0.5 ? fmtCur(mb) : '—'];\n"
           "      for (var c = 0; c < cells.length; c++) {\n"
           "        var td = document.createElement('td');\n"
           "        var cls = c > 0 ? 'fxr-num' : '';\n"
           "        if (c === 3 || c === 4) cls += (dw > 0.05 ? ' fxr-pos' : (dw < -0.05 ? ' fxr-neg' : ''));\n"
           "        td.className = cls; td.textContent = cells[c]; trw.appendChild(td);\n"
           "      }\n"
           "      tbody.appendChild(trw);\n"
           "    }\n"
           "    tbl.appendChild(tbody); dHost.appendChild(tbl);\n"
           "    var np = document.createElement('p'); np.className = 'fxr-note'; np.style.marginTop = '8px';\n"
           "    np.textContent = selP.contribNeeded > 1 ? (D.labels.zeroTaxPrefix + ': ' + fmtCur(selP.contribNeeded) + ' (' + selP.monthsToTarget + ' ' + D.labels.monthsSuffix + ' @ ' + fmtCur(hedgeCfg.monthlyContrib || 0) + '/m)') : D.labels.zeroTaxMet;\n"
           "    dHost.appendChild(np);\n"
           "  }\n"
           "}\n"
           "var hedgeHost = el('hedge-controls');\n"
           "if (hedgeHost) {\n"
           "  var row1 = document.createElement('div'); row1.className = 'fxr-ctls'; row1.style.marginBottom = '8px';\n"
           "  var lBox = document.createElement('div'); lBox.className = 'fxr-ctl';\n"
           "  var lSp = document.createElement('span'); lSp.textContent = D.labels.lensLabel;\n"
           "  var lSel = document.createElement('select'); lSel.className = 'fxr-select';\n"
           "  var optR = document.createElement('option'); optR.value = 'real'; optR.textContent = D.labels.lensReal; if (hedgeCfg.lens !== 'usd') optR.selected = true;\n"
           "  var optU = document.createElement('option'); optU.value = 'usd'; optU.textContent = D.labels.lensUsd; if (hedgeCfg.lens === 'usd') optU.selected = true;\n"
           "  lSel.appendChild(optR); lSel.appendChild(optU);\n"
           "  lSel.onchange = function() {\n"
           "    hedgeCfg.lens = lSel.value; hedgeCfg.selectedProfile = 'custom'; selectedHedgeId = 'custom';\n"
           "    syncReportOptions(D.reportId, [\n"
           "      { section: D.optSectionRisk, name: D.hedgeOptNames.lens, value: lSel.value },\n"
           "      { section: D.optSectionRisk, name: D.hedgeOptNames.profile, value: 'custom' }\n"
           "    ]);\n"
           "    renderHedgePlanner();\n"
           "  };\n"
           "  lBox.appendChild(lSp); lBox.appendChild(lSel); row1.appendChild(lBox);\n"
           "  var mBox = document.createElement('div'); mBox.className = 'fxr-ctl';\n"
           "  var mSp = document.createElement('span'); mSp.textContent = D.labels.monthlyBuyCol;\n"
           "  var mInp = document.createElement('input'); mInp.type = 'number'; mInp.className = 'fxr-select'; mInp.min = '0'; mInp.step = '500'; mInp.value = String(hedgeCfg.monthlyContrib || 5000);\n"
           "  function applyMc() { var v = parseFloat(mInp.value); if (!isNaN(v) && v >= 0) { hedgeCfg.monthlyContrib = v; renderHedgePlanner(); } }\n"
           "  mInp.oninput = applyMc; mInp.onchange = function() { applyMc(); syncReportOptions(D.reportId, [{ section: D.optSectionRisk, name: D.hedgeOptNames.monthlyContrib, value: hedgeCfg.monthlyContrib }]); };\n"
           "  mBox.appendChild(mSp); mBox.appendChild(mInp); row1.appendChild(mBox);\n"
           "  var eBox = document.createElement('div'); eBox.className = 'fxr-ctl';\n"
           "  var eSp = document.createElement('span'); eSp.textContent = D.labels.includeExtLbl;\n"
           "  var eInp = document.createElement('input'); eInp.type = 'checkbox'; eInp.checked = !!hedgeCfg.includeExtreme; eInp.style.width = '18px'; eInp.style.height = '18px';\n"
           "  eInp.onchange = function() {\n"
           "    hedgeCfg.includeExtreme = !!eInp.checked; hedgeCfg.selectedProfile = 'custom'; selectedHedgeId = 'custom';\n"
           "    syncReportOptions(D.reportId, [\n"
           "      { section: D.optSectionRisk, name: D.hedgeOptNames.includeExtreme, value: hedgeCfg.includeExtreme },\n"
           "      { section: D.optSectionRisk, name: D.hedgeOptNames.profile, value: 'custom' }\n"
           "    ]);\n"
           "    renderHedgePlanner();\n"
           "  };\n"
           "  eBox.appendChild(eSp); eBox.appendChild(eInp); row1.appendChild(eBox);\n"
           "  hedgeHost.appendChild(row1);\n"
           "  var hSpecs = [\n"
           "    { key: 'maxLossPct', opt: D.hedgeOptNames.maxLoss, lbl: D.labels.targetMaxLoss, min: -40, max: 0, step: 2.5 },\n"
           "    { key: 'minOffshorePct', opt: D.hedgeOptNames.minOffshore, lbl: D.labels.targetMinOff, min: 0, max: 75, step: 5 },\n"
           "    { key: 'maxDefensivePct', opt: D.hedgeOptNames.maxDefensive, lbl: D.labels.targetMaxDef, min: 10, max: 85, step: 5 }\n"
           "  ];\n"
           "  var row2 = document.createElement('div'); row2.className = 'fxr-ctls';\n"
           "  for (var i = 0; i < hSpecs.length; i++) {\n"
           "    (function(sp) {\n"
           "      var box = document.createElement('div'); box.className = 'fxr-ctl';\n"
           "      var t = document.createElement('span');\n"
           "      function updH() { t.textContent = sp.lbl + ': ' + Number(hedgeCfg[sp.key]).toFixed(1) + '%'; }\n"
           "      updH();\n"
           "      var inp = document.createElement('input'); inp.type = 'range'; inp.min = sp.min; inp.max = sp.max; inp.step = sp.step; inp.value = hedgeCfg[sp.key];\n"
           "      function applyH() { var v = parseFloat(inp.value); if (isNaN(v)) return; hedgeCfg[sp.key] = v; hedgeCfg.selectedProfile = 'custom'; selectedHedgeId = 'custom'; updH(); renderHedgePlanner(); }\n"
           "      inp.oninput = applyH;\n"
           "      inp.onchange = function() { applyH(); syncReportOptions(D.reportId, [{ section: D.optSectionRisk, name: sp.opt, value: parseFloat(inp.value) }, { section: D.optSectionRisk, name: D.hedgeOptNames.profile, value: 'custom' }]); };\n"
           "      box.appendChild(t); box.appendChild(inp); row2.appendChild(box);\n"
           "    })(hSpecs[i]);\n"
           "  }\n"
           "  hedgeHost.appendChild(row2);\n"
           "}\n"
           "var shockHost = el('custom-controls');\n"
           "if (shockHost) {\n"
           "  var specs = [\n"
           "    { key: 'brRv', opt: D.optNames.brRv, lbl: D.labels.shBrRv, min: -90, max: 100, step: 5 },\n"
           "    { key: 'usdGlobal', opt: D.optNames.usdGlobal, lbl: D.labels.shUsdGl, min: -90, max: 100, step: 5 },\n"
           "    { key: 'fxUsd', opt: D.optNames.fxUsd, lbl: D.labels.shFxUsd, min: -60, max: 150, step: 5 },\n"
           "    { key: 'brRf', opt: D.optNames.brRf, lbl: D.labels.shBrRf, min: -60, max: 60, step: 2.5 },\n"
           "    { key: 'cryptoGold', opt: D.optNames.cryptoGold, lbl: D.labels.shCrypto, min: -90, max: 100, step: 5 }\n"
           "  ];\n"
           "  for (var i = 0; i < specs.length; i++) {\n"
           "    (function(sp) {\n"
           "      var box = document.createElement('div'); box.className = 'fxr-ctl';\n"
           "      var t = document.createElement('span');\n"
           "      function updText() { t.textContent = sp.lbl + ': ' + (customShocks[sp.key] * 100).toFixed(1) + '%'; }\n"
           "      updText();\n"
           "      var inp = document.createElement('input'); inp.type = 'range'; inp.min = sp.min; inp.max = sp.max; inp.step = sp.step; inp.value = (customShocks[sp.key] * 100);\n"
           "      function applyVal() {\n"
           "        var v = parseFloat(inp.value);\n"
           "        if (isNaN(v)) return;\n"
           "        customShocks[sp.key] = v / 100;\n"
           "        updText();\n"
           "        renderStress();\n"
           "      }\n"
           "      inp.oninput = applyVal;\n"
           "      inp.onchange = function() { applyVal(); syncReportOptions(D.reportId, [{ section: D.optSectionRisk, name: sp.opt, value: parseFloat(inp.value) }]); };\n"
           "      box.appendChild(t); box.appendChild(inp); shockHost.appendChild(box);\n"
           "    })(specs[i]);\n"
           "  }\n"
           "}\n"
           "renderAll();\n"
           "})();\n"))
         (show-fx? (assoc-ref payload 'showFx))
         (show-lt? (assoc-ref payload 'showLookthrough))
         (show-stress? (assoc-ref payload 'showStress))
         (show-br-tail? (assoc-ref payload 'showBrTail))
         (show-hedge? (assoc-ref payload 'showHedgePlanner)))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".fxr-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 18px 0; }\n"
      ".fxr-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".fxr-kpi { flex:1 1 180px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".fxr-kpi-lbl { font-size:0.78em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".fxr-kpi-val { font-size:1.18em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".fxr-kpi-sub { font-size:0.80em; color:#475569; }\n"
      ".fxr-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".fxr-title { font-weight:600; font-size:1.03em; color:#0f172a; margin-bottom:10px; }\n"
      ".fxr-flex { display:flex; flex-wrap:wrap; gap:14px; margin-bottom:10px; }\n"
      ".fxr-pane { flex:1 1 320px; min-width:280px; position:relative; height:" (number->string chart-px) "px; }\n"
      ".fxr-custom-box { margin:10px 0 12px 0; padding:10px 12px; background:#f8fafc; border:1px solid #cbd5e1; border-left:4px solid #4f46e5; border-radius:4px; }\n"
      ".fxr-custom-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:8px; font-size:0.90em; color:#0f172a; }\n"
      ".fxr-custom-vals { display:flex; flex-wrap:wrap; gap:14px; font-size:0.92em; color:#334155; }\n"
      ".fxr-ctls { display:flex; flex-wrap:wrap; gap:12px; margin:0; padding:0; }\n"
      ".fxr-ctl { flex:1 1 190px; display:flex; flex-direction:column; gap:3px; font-size:0.82em; color:#334155; font-weight:600; }\n"
      ".fxr-ctl input[type='range'] { width:100%; cursor:pointer; }\n"
      ".fxr-custom-row td { background:#eef2ff; font-weight:600; }\n"
      ".fxr-br-card { border-top:4px solid #b45309; }\n"
      ".fxr-lens-bar { display:flex; flex-wrap:wrap; align-items:center; gap:8px; margin:8px 0 10px 0; }\n"
      ".fxr-lens-lbl { font-size:0.84em; font-weight:600; color:#475569; }\n"
      ".fxr-lens-btn { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.82em; font-weight:600; cursor:pointer; }\n"
      ".fxr-lens-btn.active { background:#1e293b; color:#ffffff; border-color:#1e293b; }\n"
      ".fxr-br-extreme td { background:#fef2f2; font-weight:600; }\n"
      ".fxr-hm-title { font-weight:600; font-size:0.92em; color:#334155; margin:14px 0 4px 0; }\n"
      ".fxr-hm-cell { font-weight:600; }\n"
      ".fxr-hedge-card { border-top:4px solid #0f766e; }\n"
      ".fxr-hedge-box { margin:8px 0 12px 0; padding:10px 12px; background:#f8fafc; border:1px solid #cbd5e1; border-radius:4px; }\n"
      ".fxr-hedge-sum { display:flex; flex-wrap:wrap; align-items:center; gap:12px; margin-bottom:10px; padding:8px 10px; background:#f1f5f9; border-radius:4px; font-size:0.88em; }\n"
      ".fxr-hedge-stat { color:#1e293b; font-weight:600; }\n"
      ".fxr-badge { padding:3px 8px; border-radius:4px; font-weight:700; font-size:0.88em; }\n"
      ".fxr-badge-ok { background:#dcfce7; color:#166534; }\n"
      ".fxr-badge-warn { background:#fef3c7; color:#92400e; }\n"
      ".fxr-hedge-sel td { background:#ecfdf5; font-weight:600; }\n"
      ".fxr-scorecard { display:flex; flex-wrap:wrap; gap:12px; margin:8px 0 12px 0; padding:12px; background:#ffffff; border:1px solid #cbd5e1; border-radius:6px; align-items:stretch; }\n"
      ".fxr-sc-col { flex:1 1 260px; padding:8px 10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; }\n"
      ".fxr-sc-mid { flex:0 0 170px; display:flex; flex-direction:column; justify-content:center; align-items:center; text-align:center; gap:4px; padding:6px; }\n"
      ".fxr-sc-lbl { font-size:0.79em; font-weight:700; text-transform:uppercase; color:#475569; }\n"
      ".fxr-sc-sub { font-size:0.78em; color:#64748b; }\n"
      ".fxr-sc-delta { font-size:1.35em; font-weight:800; }\n"
      ".fxr-sc-grade-row { display:flex; align-items:center; gap:10px; margin:6px 0; }\n"
      ".fxr-grade-badge { display:inline-block; min-width:34px; text-align:center; padding:4px 9px; border-radius:5px; font-size:1.15em; font-weight:800; color:#ffffff; }\n"
      ".fxr-grade-a { background:#15803d; }\n"
      ".fxr-grade-b { background:#0284c7; }\n"
      ".fxr-grade-c { background:#ca8a04; }\n"
      ".fxr-grade-d { background:#ea580c; }\n"
      ".fxr-grade-f { background:#b91c1c; }\n"
      ".fxr-sc-num { font-size:1.15em; font-weight:700; color:#0f172a; }\n"
      ".fxr-bar-track { height:8px; width:100%; background:#e2e8f0; border-radius:4px; overflow:hidden; margin-bottom:8px; }\n"
      ".fxr-bar-fill { height:100%; border-radius:4px; }\n"
      ".fxr-subgrid { display:flex; flex-wrap:wrap; gap:6px 12px; font-size:0.78em; color:#334155; }\n"
      ".fxr-sync-tag { margin-top:6px; font-size:0.76em; font-weight:600; color:#0f766e; }\n"
      ".fxr-tbl { width:100%; border-collapse:collapse; font-size:0.84em; background:#ffffff; border:1px solid #e5e7eb; margin-top:8px; }\n"
      ".fxr-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".fxr-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".fxr-tbl th.fxr-num, .fxr-tbl td.fxr-num { text-align:right; white-space:nowrap; }\n"
      ".fxr-tot td { font-weight:600; background:#f1f5f9; border-top:2px solid #cbd5e1; }\n"
      ".fxr-select { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 5px; font-size:0.95em; }\n"
      ".fxr-note { padding:8px 10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; color:#475569; font-size:0.88em; }\n"
      ".fxr-pos { color:#15803d; }\n"
      ".fxr-neg { color:#b91c1c; }\n"
      "</style>\n"
      "<div class='fxr-wrap' id='" wid "-wrap' style='width:" width-css ";'>\n"
      "  <div class='fxr-kpi-grid' id='" wid "-kpis'></div>\n"
      (if show-lt?
          (string-append
           "  <div class='fxr-card'>\n"
           "    <div class='fxr-title'>" (gnc:html-string-sanitize (G_ "Effective Look-Through Exposure (Factor & Currency)")) "</div>\n"
           "    <div class='fxr-flex'>\n"
           "      <div class='fxr-pane'><canvas id='" wid "-factor-canvas'></canvas></div>\n"
           "      <div class='fxr-pane'><canvas id='" wid "-currency-canvas'></canvas></div>\n"
           "    </div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-lookthrough-table'></div>\n"
           "  </div>\n")
          "")
      (if show-fx?
          (string-append
           "  <div class='fxr-card'>\n"
           "    <div class='fxr-title'>" (gnc:html-string-sanitize (G_ "FX vs Local Asset Return Attribution")) "</div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;margin-bottom:10px;'><canvas id='" wid "-fx-canvas'></canvas></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-fx-table'></div>\n"
           "  </div>\n")
          "")
      (if show-stress?
          (string-append
           "  <div class='fxr-card'>\n"
           "    <div class='fxr-title'>" (gnc:html-string-sanitize (G_ "Tail Risk (VaR / CVaR) & Stress Testing Scenarios")) "</div>\n"
           "    <div id='" wid "-tail-risk-box'></div>\n"
           "    <div class='fxr-custom-box'>\n"
           "      <div class='fxr-custom-hdr' id='" wid "-custom-summary'></div>\n"
           "      <div class='fxr-ctls' id='" wid "-custom-controls'></div>\n"
           "    </div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;margin-bottom:10px;'><canvas id='" wid "-stress-canvas'></canvas></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-stress-table'></div>\n"
           "  </div>\n")
          "")
      (if show-br-tail?
          (string-append
           "  <div class='fxr-card fxr-br-card'>\n"
           "    <div class='fxr-title'>" (gnc:html-string-sanitize (G_ "Brazil Tail Risk, Sovereign Stress & Custody Exposure")) "</div>\n"
           "    <div class='fxr-kpi-grid' id='" wid "-br-tail-kpis'></div>\n"
           "    <div class='fxr-lens-bar' id='" wid "-br-lens-bar'></div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;margin-bottom:10px;'><canvas id='" wid "-br-tail-canvas'></canvas></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-br-tail-table'></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-br-tail-heatmap'></div>\n"
           "  </div>\n")
          "")
      (if show-hedge?
          (string-append
           "  <div class='fxr-card fxr-hedge-card'>\n"
           "    <div class='fxr-title'>" (gnc:html-string-sanitize (G_ "Brazil Tail-Risk Hedge Planner & Zero-Tax Transition")) "</div>\n"
           "    <div class='fxr-scorecard' id='" wid "-hedge-scorecard'></div>\n"
           "    <div class='fxr-hedge-box' id='" wid "-hedge-controls'></div>\n"
           "    <div class='fxr-hedge-sum' id='" wid "-hedge-summary'></div>\n"
           "    <div style='overflow-x:auto;margin-bottom:12px;' id='" wid "-hedge-profiles-table'></div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;margin-bottom:12px;'><canvas id='" wid "-hedge-canvas'></canvas></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-hedge-delta-table'></div>\n"
           "  </div>\n")
          "")
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (fx-risk-scenarios-renderer report-obj export-type)
  (define (get-option section name)
    (gnc-optiondb-lookup-value (gnc:report-options report-obj) section name))

  (gnc:report-starting reportname)
  (let* ((to-date-t64 (gnc:time64-end-day-time
                       (gnc:date-option-absolute-time
                        (get-option gnc:pagename-general optname-to-date))))
         (from-date-t64 (gnc:time64-start-day-time
                         (gnc:date-option-absolute-time
                          (get-option gnc:pagename-general optname-from-date))))
         (report-currency (get-option gnc:pagename-general optname-report-currency))
         (price-source (get-option gnc:pagename-general optname-price-source))
         (report-title (get-option gnc:pagename-general gnc:optname-reportname))
         (report-id (and report-obj (gnc:report-id report-obj)))

         (accounts (or (get-option gnc:pagename-accounts optname-accounts) '()))

         (conf-sym (get-option pagename-risk optname-confidence))
         (conf-num (if (eq? conf-sym '99) 0.99 0.95))
         (use-backfill? (get-option pagename-risk optname-use-backfill))
         (overrides-str (get-option pagename-risk optname-factor-overrides))
         (sh-br-rv (/ (exact->inexact (get-option pagename-risk optname-shock-br-rv)) 100.0))
         (sh-usd-gl (/ (exact->inexact (get-option pagename-risk optname-shock-usd-global)) 100.0))
         (sh-fx-usd (/ (exact->inexact (get-option pagename-risk optname-shock-fx-usd)) 100.0))
         (sh-br-rf (/ (exact->inexact (get-option pagename-risk optname-shock-br-rf)) 100.0))
         (sh-cry (/ (exact->inexact (get-option pagename-risk optname-shock-crypto-gold)) 100.0))
         (hg-max-loss (exact->inexact (get-option pagename-risk optname-hedge-max-loss)))
         (hg-min-off (exact->inexact (get-option pagename-risk optname-hedge-min-offshore)))
         (hg-max-def (exact->inexact (get-option pagename-risk optname-hedge-max-defensive)))
         (hg-monthly (exact->inexact (get-option pagename-risk optname-hedge-monthly-contrib)))
         (hg-profile (let ((p (get-option pagename-risk optname-hedge-profile)))
                       (if (symbol? p) (symbol->string p) (or p "custom"))))
         (hg-lens (let ((l (get-option pagename-risk optname-hedge-lens)))
                    (if (symbol? l) (symbol->string l) (or l "real"))))
         (hg-inc-ext? (get-option pagename-risk optname-hedge-include-extreme))

         (show-fx? (get-option gnc:pagename-display optname-show-fx))
         (show-lt? (get-option gnc:pagename-display optname-show-lookthrough))
         (show-stress? (get-option gnc:pagename-display optname-show-stress))
         (show-br-tail? (get-option gnc:pagename-display optname-show-br-tail))
         (show-hedge? (get-option gnc:pagename-display optname-show-hedge-planner))
         (show-zero? (get-option gnc:pagename-display optname-show-zero))
         (width (get-option gnc:pagename-display optname-plot-width))
         (height (get-option gnc:pagename-display optname-plot-height))

         (root (gnc-get-current-root-account))
         (book (gnc-get-current-book))
         (comm-table (and book (not (null? book)) (gnc-commodity-table-get-table book)))
         (pricedb (and book (not (null? book)) (gnc-pricedb-get-db book)))
         (document (gnc:make-html-document)))

    (cond
     ((null? accounts)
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
      (let* ((override-tbl (parse-factor-overrides overrides-str))
             (cache-dir (gnc:benchmark-cache-dir))
             (commodity-list
              (gnc:accounts-get-commodities
               (if (and root (not (null? root))) (gnc-account-get-descendants root) accounts)
               report-currency))
             (exchange-fn
              (gnc:case-exchange-time-fn
               price-source report-currency commodity-list to-date-t64 5 15))
             (rep-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
             (inv-income-acct-set
              (let ((h (make-hash-table)))
                (when (and root (not (null? root)))
                  (for-each (lambda (a)
                              (when (acct-matches-keywords? a inv-income-keywords)
                                (hash-set! h a #t)))
                            (gnc:filter-accountlist-type
                             (list ACCT-TYPE-INCOME)
                             (gnc-account-get-descendants root))))
                h))
             (acct-class-list
              (map (lambda (acc)
                     (cons acc (classify-account-risk-profile acc report-currency override-tbl)))
                   accounts))
             (fx-cache (make-hash-table))
             (iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
             (raw-positions '())
             (stress-positions '())
             (weight-items '()))

        ;; Pre-fetch FX specs before lookup-fx-return so cache exists on first run
        (when (and use-backfill?
                   (not (equal? (getenv "GNC_BENCHMARK_FETCH_DISABLE") "1")))
          (let* ((eff-to (min to-date-t64 (gnc:time64-end-day-time (current-time))))
                 (eff-from (min from-date-t64 eff-to))
                 (ten-y-start (gnc:time64-start-day-time (subtract-years-midday eff-to 10)))
                 (f-iso (gnc-print-time64 (min eff-from ten-y-start) iso-fmt))
                 (t-iso (gnc-print-time64 eff-to iso-fmt))
                 (today-iso (gnc-print-time64 (current-time) iso-fmt))
                 (cand-currs (if (string=? rep-iso "BRL") '("USD" "EUR") '()))
                 (fx-specs '()))
            (for-each (lambda (it)
                        (let ((ec (string-upcase (or (list-ref it 2) rep-iso))))
                          (unless (or (string=? ec rep-iso) (member ec cand-currs))
                            (set! cand-currs (cons ec cand-currs)))))
                      acct-class-list)
            (for-each (lambda (ec)
                        (unless (string=? ec rep-iso)
                          (let ((sp (string-append "FX:" ec ":" rep-iso)))
                            (unless (member sp fx-specs)
                              (set! fx-specs (cons sp fx-specs))))))
                      cand-currs)
            (let ((missing
                   (filter
                    (lambda (sp)
                      (let* ((k (gnc:benchmark-spec->key sp))
                             (cp (and k (string-append cache-dir "/" k ".csv")))
                             (meta (and cp (gnc:read-benchmark-cache-meta cp)))
                             (f-start (and meta (assoc-ref meta 'first-date)))
                             (f-end (and meta (assoc-ref meta 'last-date)))
                             (attempted? (hash-ref *fx-risk-fetch-status* (cons sp t-iso))))
                        (and (not attempted?)
                             (gnc:benchmark-needs-fetch? f-start f-end f-iso t-iso today-iso))))
                    fx-specs)))
              (when (pair? missing)
                (for-each (lambda (sp) (hash-set! *fx-risk-fetch-status* (cons sp t-iso) #t)) missing)
                (gnc:run-benchmark-fetch cache-dir f-iso t-iso missing #:target-currency rep-iso)))))

        (gnc:report-percent-done 25)
        (for-each
         (lambda (item)
           (let* ((acc (list-ref item 0))
                  (fac (list-ref item 1))
                  (exp-curr (list-ref item 2))
                  (cust (list-ref item 3))
                  (dur (list-ref item 4))
                  (fx-r (or (hash-ref fx-cache exp-curr)
                            (let ((r (lookup-fx-return exp-curr report-currency
                                                       from-date-t64 to-date-t64
                                                       comm-table pricedb exchange-fn cache-dir)))
                              (hash-set! fx-cache exp-curr r)
                              r)))
                  (summ (compute-account-period-summary
                         acc report-currency exchange-fn from-date-t64 to-date-t64
                         inv-income-acct-set pricedb))
                  (start-v (list-ref summ 0))
                  (end-v (list-ref summ 1))
                  (net-flow (list-ref summ 2))
                  (tot-r (list-ref summ 3))
                  (comm (xaccAccountGetCommodity acc))
                  (ticker (or (and comm (gnc-commodity-get-mnemonic comm)) ""))
                  (guid (gncAccountGetGUID acc))
                  (fname (gnc-account-get-full-name acc)))
             (set! raw-positions
               (cons `((guid . ,guid)
                       (fullName . ,fname)
                       (ticker . ,ticker)
                       (exposureCurrency . ,exp-curr)
                       (factor . ,fac)
                       (custody . ,(symbol->string cust))
                       (durationBucket . ,(symbol->string dur))
                       (startValue . ,start-v)
                       (endValue . ,end-v)
                       (netFlow . ,net-flow)
                       (totalReturn . ,tot-r)
                       (fxReturn . ,fx-r))
                     raw-positions))
             (set! stress-positions
               (cons `((guid . ,guid)
                       (fullName . ,fname)
                       (ticker . ,ticker)
                       (exposureCurrency . ,exp-curr)
                       (factor . ,fac)
                       (custody . ,(symbol->string cust))
                       (durationBucket . ,(symbol->string dur))
                       (marketValue . ,end-v))
                     stress-positions))
             (set! weight-items (cons (cons acc (cons end-v exp-curr)) weight-items))))
         acct-class-list)
        (set! raw-positions (reverse raw-positions))
        (set! stress-positions (reverse stress-positions))
        (set! weight-items (reverse weight-items))

        (gnc:report-percent-done 60)
        (let* ((fx-attr (gnc:compute-fx-attribution raw-positions))
               (lookthrough (gnc:compute-effective-exposure stress-positions rep-iso))
               (custom-shocks `((brRv . ,sh-br-rv)
                                (usdGlobal . ,sh-usd-gl)
                                (fxUsd . ,sh-fx-usd)
                                (brRf . ,sh-br-rf)
                                (cryptoGold . ,sh-cry))))
          (call-with-values
              (lambda ()
                (compute-portfolio-10y-returns
                 accounts weight-items report-currency exchange-fn
                 to-date-t64 use-backfill? cache-dir inv-income-acct-set))
            (lambda (hist-dates hist-rets)
              (let* ((tail-risk (gnc:compute-tail-risk-metrics hist-rets 12.0 conf-num))
                     (stress (gnc:compute-stress-scenarios
                              stress-positions rep-iso hist-dates hist-rets custom-shocks))
                     (br-tail (gnc:compute-brazil-tail-risk stress-positions rep-iso))
                     (hedge-cfg `((selectedProfile . ,hg-profile)
                                  (lens . ,hg-lens)
                                  (maxLossPct . ,hg-max-loss)
                                  (minOffshorePct . ,hg-min-off)
                                  (maxDefensivePct . ,hg-max-def)
                                  (includeExtreme . ,(if hg-inc-ext? #t #f))
                                  (monthlyContrib . ,hg-monthly)
                                  (factorOverrides . ,overrides-str)))
                     (hedge-plan (gnc:compute-brazil-hedge-plan stress-positions rep-iso hedge-cfg))
                     (_saved-prefs (when (and (not (eq? export-type 'csv)) root (not (null? root)))
                                     (gnc:save-book-brazil-hedge-prefs! root hedge-cfg)))
                     (override-json
                      (list->vector
                       (map (lambda (kv)
                              (let ((ov (cdr kv)))
                                `((guid . ,(car kv))
                                  (factor . ,(symbol->string (list-ref ov 0)))
                                  (currency . ,(or (list-ref ov 1) rep-iso))
                                  (custody . ,(if (list-ref ov 2) (symbol->string (list-ref ov 2)) ""))
                                  (duration . ,(if (list-ref ov 3) (symbol->string (list-ref ov 3)) "")))))
                            (hash-map->list cons override-tbl))))
                     (curr-choices-list
                      (let ((cs (list rep-iso "USD" "EUR" "GBP" "CHF" "JPY")))
                        (for-each (lambda (c)
                                    (let ((u (assoc-ref c 'currency)))
                                      (unless (member u cs)
                                        (set! cs (append cs (list u))))))
                                  (assoc-ref lookthrough 'currencies))
                        cs))
                     (curr-choices (list->vector curr-choices-list))
                     (fx-rates-alist
                      (map (lambda (cc)
                             (let ((r (or (hash-ref fx-cache cc)
                                          (let ((v (lookup-fx-return
                                                    cc report-currency from-date-t64 to-date-t64
                                                    comm-table pricedb exchange-fn cache-dir)))
                                            (hash-set! fx-cache cc v)
                                            v))))
                               (cons cc r)))
                           curr-choices-list))
                     (payload
                      `((reportId . ,report-id)
                        (currencyIso . ,rep-iso)
                        (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
                        (fxRatesByCurrency . ,fx-rates-alist)
                        (showFx . ,(if show-fx? #t #f))
                        (showLookthrough . ,(if show-lt? #t #f))
                        (showStress . ,(if show-stress? #t #f))
                        (showBrTail . ,(if show-br-tail? #t #f))
                        (showHedgePlanner . ,(if show-hedge? #t #f))
                        (showZero . ,(if show-zero? #t #f))
                        (optSectionRisk . ,pagename-risk)
                        (optOverridesName . ,optname-factor-overrides)
                        (hedgeConfig . ,hedge-cfg)
                        (hedgeOptNames . ((maxLoss . ,optname-hedge-max-loss)
                                          (minOffshore . ,optname-hedge-min-offshore)
                                          (maxDefensive . ,optname-hedge-max-defensive)
                                          (monthlyContrib . ,optname-hedge-monthly-contrib)
                                          (profile . ,optname-hedge-profile)
                                          (lens . ,optname-hedge-lens)
                                          (includeExtreme . ,optname-hedge-include-extreme)))
                        (optNames . ((brRv . ,optname-shock-br-rv)
                                     (usdGlobal . ,optname-shock-usd-global)
                                     (fxUsd . ,optname-shock-fx-usd)
                                     (brRf . ,optname-shock-br-rf)
                                     (cryptoGold . ,optname-shock-crypto-gold)))
                        (customShocks . ,custom-shocks)
                        (initialOverrides . ,override-json)
                        (currencyChoices . ,curr-choices)
                        (fxAttribution . ((positions . ,(list->vector (assoc-ref fx-attr 'positions)))
                                          (totals . ,(assoc-ref fx-attr 'totals))))
                        (lookthrough . ((factors . ,(list->vector (assoc-ref lookthrough 'factors)))
                                        (currencies . ,(list->vector (assoc-ref lookthrough 'currencies)))
                                        (totalValue . ,(assoc-ref lookthrough 'totalValue))
                                        (foreignCurrencyPct . ,(assoc-ref lookthrough 'foreignCurrencyPct))
                                        (usdLookthroughPct . ,(assoc-ref lookthrough 'usdLookthroughPct))
                                        (foreignBreakdown . ,(list->vector (or (assoc-ref lookthrough 'foreignBreakdown) '())))
                                        (b3FxRfPct . ,(assoc-ref lookthrough 'b3FxRfPct))
                                        (b3FxRvPct . ,(assoc-ref lookthrough 'b3FxRvPct))
                                        (offshoreRfPct . ,(assoc-ref lookthrough 'offshoreRfPct))
                                        (offshoreRvPct . ,(assoc-ref lookthrough 'offshoreRvPct))))
                        (tailRisk . ,tail-risk)
                        (brazilTailRisk . ((totalValue . ,(assoc-ref br-tail 'totalValue))
                                           (riskScore . ,(assoc-ref br-tail 'riskScore))
                                           (brlCurrencyPct . ,(assoc-ref br-tail 'brlCurrencyPct))
                                           (sovereignBrPct . ,(assoc-ref br-tail 'sovereignBrPct))
                                           (b3DollarizedPct . ,(assoc-ref br-tail 'b3DollarizedPct))
                                           (b3FxRfPct . ,(assoc-ref br-tail 'b3FxRfPct))
                                           (b3FxRvPct . ,(assoc-ref br-tail 'b3FxRvPct))
                                           (jurisdictionBrPct . ,(assoc-ref br-tail 'jurisdictionBrPct))
                                           (offshorePct . ,(assoc-ref br-tail 'offshorePct))
                                           (selfCustodyPct . ,(assoc-ref br-tail 'selfCustodyPct))
                                           (offshoreProtectedPct . ,(assoc-ref br-tail 'offshoreProtectedPct))
                                           (offshoreRfPct . ,(assoc-ref br-tail 'offshoreRfPct))
                                           (offshoreRvPct . ,(assoc-ref br-tail 'offshoreRvPct))
                                           (offshoreCryptoGoldPct . ,(assoc-ref br-tail 'offshoreCryptoGoldPct))
                                           (usdRfPct . ,(assoc-ref br-tail 'usdRfPct))
                                           (longDurationBrPct . ,(assoc-ref br-tail 'longDurationBrPct))
                                           (fiscalHedgeOffsetPct . ,(assoc-ref br-tail 'fiscalHedgeOffsetPct))
                                           (custodyBreakdown . ,(list->vector (assoc-ref br-tail 'custodyBreakdown)))
                                           (scenarios . ,(list->vector (assoc-ref br-tail 'scenarios)))))
                        (brazilHedgePlan . ((totalValue . ,(assoc-ref hedge-plan 'totalValue))
                                            (baseCarryPct . ,(assoc-ref hedge-plan 'baseCarryPct))
                                            (monthlyContrib . ,(assoc-ref hedge-plan 'monthlyContrib))
                                            (sleeves . ,(list->vector (assoc-ref hedge-plan 'sleeves)))
                                            (profiles . ,(list->vector
                                                          (map (lambda (pr)
                                                                 (map (lambda (kv)
                                                                        (if (eq? (car kv) 'scenarioReturns)
                                                                            (cons 'scenarioReturns (list->vector (cdr kv)))
                                                                            kv))
                                                                      pr))
                                                               (assoc-ref hedge-plan 'profiles))))))
                        (hedgeProfLabels . ((current . ,(G_ "Current Portfolio"))
                                            (moderate . ,(G_ "Moderate Shield (Fiscal & FX)"))
                                            (strong . ,(G_ "Strong Shield (Fiscal + Global)"))
                                            (extreme . ,(G_ "Extreme Shield (Sovereign & Offshore)"))
                                            (custom . ,(G_ "Custom Protection Target"))))
                        (sleeveLabels . ((br-local-cdi . ,(G_ "BR Local CDI / Selic"))
                                         (br-local-ipca-short . ,(G_ "BR Local IPCA+ Short (<3y)"))
                                         (br-local-ipca-long . ,(G_ "BR Local IPCA+ Med/Long"))
                                         (br-local-pre . ,(G_ "BR Local Fixed Rate (Pre)"))
                                         (br-local-rv . ,(G_ "BR Local Equities / FIIs"))
                                         (br-b3-fx-rf . ,(G_ "Exterior B3 — Renda Fixa USD (USDB11 / BDR RF)"))
                                         (br-b3-fx-rv . ,(G_ "Exterior B3 — Renda Variável (WRLD11 / IVVB11 / BDR)"))
                                         (offshore-usd-rf . ,(G_ "Exterior Jurisdicional — Renda Fixa USD / T-Bills"))
                                         (offshore-eq . ,(G_ "Exterior Jurisdicional — Renda Variável Global"))
                                         (offshore-crypto-gold . ,(G_ "Offshore / Self-Custody Crypto & Gold"))))
                        (ltBucketLabels . ((brl-cdi . ,(G_ "BR Local — CDI / Selic"))
                                           (brl-ipca . ,(G_ "BR Local — IPCA+"))
                                           (brl-pre . ,(G_ "BR Local — Prefixado"))
                                           (brl-rv . ,(G_ "BR Local — Renda Variável"))
                                           (br-b3-fx-rf . ,(G_ "Exterior B3 — Renda Fixa USD"))
                                           (br-b3-fx-rv . ,(G_ "Exterior B3 — Renda Variável"))
                                           (offshore-usd-rf . ,(G_ "Exterior Jurisdicional — Renda Fixa USD"))
                                           (offshore-eq . ,(G_ "Exterior Jurisdicional — Renda Variável"))
                                           (offshore-crypto-gold . ,(G_ "Offshore / Self-Custody Crypto & Ouro"))))
                        (stress . ((parametric . ,(list->vector (assoc-ref stress 'parametric)))
                                   (historical . ,(list->vector (assoc-ref stress 'historical)))
                                   (totalValue . ,(assoc-ref stress 'totalValue))))
                        (factorLabels . ((brl-cdi . ,(G_ "BRL Floating (CDI / Selic)"))
                                         (brl-ipca . ,(G_ "BRL Inflation (IPCA+)"))
                                         (brl-pre . ,(G_ "BRL Fixed Rate (Pre)"))
                                         (brl-rv . ,(G_ "BRL Equities & FIIs"))
                                         (usd-rf . ,(G_ "USD Fixed Income / T-Bills"))
                                         (usd-global . ,(G_ "USD / Global Equities"))
                                         (eur-other-fx . ,(G_ "EUR / Other FX"))
                                         (crypto-gold . ,(G_ "Crypto & Gold"))))
                        (custodyLabels . ((br-local . ,(G_ "BR Local"))
                                          (br-b3-fx . ,(G_ "BR-B3 (FX)"))
                                          (offshore . ,(G_ "Offshore"))
                                          (self-custody . ,(G_ "Self-Custody"))))
                        (durationLabels . ((na . "—")
                                           (short . ,(G_ "Short (<3y)"))
                                           (medium . ,(G_ "Medium (3-7y)"))
                                           (long . ,(G_ "Long (>7y)"))))
                        (brScenLabels . ((br-fiscal-dominance . ,(G_ "BR Fiscal Dominance & Public Debt Stress"))
                                         (br-stagflation . ,(G_ "BR Stagflation & IPCA Surge"))
                                         (br-acute-political . ,(G_ "Acute Political / Fiscal Shock (Joesley Style)"))
                                         (br-perfect-storm . ,(G_ "Perfect Storm: Global Risk-Off + BR Flight"))
                                         (br-sovereign-confiscation . ,(G_ "Extreme Tail: Sovereign Haircut & Capital Controls"))))
                        (brScenDescs . ((br-fiscal-dominance . ,(G_ "FX +40%, IPCA 12%, +450bps"))
                                        (br-stagflation . ,(G_ "FX +25%, IPCA 16%, +250bps"))
                                        (br-acute-political . ,(G_ "FX +20%, RV -25%, +200bps"))
                                        (br-perfect-storm . ,(G_ "FX +35%, Global Eq -30%, +350bps"))
                                        (br-sovereign-confiscation . ,(G_ "FX +80%, IPCA 35%, B3 FX -35% Haircut"))))
                        (brBucketLabels . ((br-local-cdi . ,(G_ "BR CDI"))
                                           (br-local-ipca . ,(G_ "BR IPCA+"))
                                           (br-local-pre . ,(G_ "BR Pre"))
                                           (br-local-rv . ,(G_ "BR RV"))
                                           (br-b3-fx-rf . ,(G_ "B3 FX RF"))
                                           (br-b3-fx-rv . ,(G_ "B3 FX RV"))
                                           (offshore-usd-rf . ,(G_ "Offsh. RF"))
                                           (offshore-eq . ,(G_ "Offsh. RV"))
                                           (offshore-crypto-gold . ,(G_ "Crypto/Gold"))))
                        (scenLabels . ((equity-crash-30 . ,(G_ "Global & BR Equities Crash (-30%)"))
                                       (br-crisis . ,(G_ "Brazil Local Crisis (RV -35%, FX +25%, Rates +300bps)"))
                                       (fx-usd-up-20 . ,(G_ "FX Shock: Foreign Currencies +20% (BRL Depreciation)"))
                                       (fx-usd-down-20 . ,(G_ "FX Shock: Foreign Currencies -20% (BRL Appreciation)"))
                                       (rates-2022 . ,(G_ "Inflation & Rate Hike Shock (2022 Style)"))
                                       (covid-2020-param . ,(G_ "Global Liquidity Crash (COVID Mar/2020 Style)"))
                                       (custom . ,(G_ "Custom Shock Scenario"))))
                        (labels . ((kpiEndVal . ,(G_ "Portfolio Value"))
                                   (foreignExp . ,(G_ "Foreign Exp."))
                                   (kpiTotPnl . ,(G_ "Period P&L"))
                                   (periodRet . ,(G_ "Period Return"))
                                   (kpiLocalFx . ,(G_ "Local vs FX P&L"))
                                   (localCol . ,(G_ "Local P&L"))
                                   (fxCol . ,(G_ "FX P&L"))
                                   (crossCol . ,(G_ "Cross Effect"))
                                   (kpiVar . ,(G_ "Hist VaR"))
                                   (kpiMaxDd . ,(G_ "10Y Max Drawdown"))
                                   (monthsSuffix . ,(G_ "months"))
                                   (needMoreMonths . ,(G_ "At least 2 monthly return observations are needed to compute VaR/CVaR and historical replays."))
                                   (account . ,(G_ "Account"))
                                   (tickerCol . ,(G_ "Ticker"))
                                   (factorCol . ,(G_ "Risk Factor"))
                                   (expCurrCol . ,(G_ "Effective Currency"))
                                   (custodyCol . ,(G_ "Custody / Jurisd."))
                                   (durationCol . ,(G_ "Duration"))
                                   (endVal . ,(G_ "End Value"))
                                   (startVal . ,(G_ "Start Value"))
                                   (netFlow . ,(G_ "Net Flow"))
                                   (weightCol . ,(G_ "Weight"))
                                   (localRetCol . ,(G_ "Local %"))
                                   (fxRetCol . ,(G_ "FX %"))
                                   (totRetCol . ,(G_ "Total %"))
                                   (totPnlCol . ,(G_ "Total P&L"))
                                   (total . ,(G_ "Total"))
                                   (monthsObs . ,(G_ "Months"))
                                   (annVol . ,(G_ "Ann. Vol"))
                                   (worstMo . ,(G_ "Worst Month"))
                                   (bestMo . ,(G_ "Best Month"))
                                   (skewKurt . ,(G_ "Skew / Kurt"))
                                   (scenarioCol . ,(G_ "Stress Scenario"))
                                   (catCol . ,(G_ "Type"))
                                   (catParam . ,(G_ "Parametric"))
                                   (catHist . ,(G_ "10Y Historical"))
                                   (impactCol . ,(G_ "Portfolio Impact"))
                                   (retImpactCol . ,(G_ "Impact %"))
                                   (postValCol . ,(G_ "Post-Shock Value"))
                                   (driverCol . ,(G_ "Top Driver / Window"))
                                   (shBrRv . ,(G_ "BR Equities"))
                                   (shUsdGl . ,(G_ "Global USD Eq."))
                                   (shFxUsd . ,(G_ "FX Foreign/BRL"))
                                   (shBrRf . ,(G_ "BR RF IPCA/Pre"))
                                   (shCrypto . ,(G_ "Crypto & Gold"))
                                   (brRiskScore . ,(G_ "Brazil Risk Score"))
                                   (riskLow . ,(G_ "Low Risk"))
                                   (riskMed . ,(G_ "Moderate Risk"))
                                   (riskHigh . ,(G_ "High Concentration"))
                                   (longRf . ,(G_ "Long BR RF"))
                                   (brCurrencyExp . ,(G_ "BRL Currency Exp."))
                                   (brCurrencySub . ,(G_ "Direct BRL nominal & real exposure"))
                                   (brJurisdiction . ,(G_ "BR Jurisdiction Total"))
                                   (brLocalShort . ,(G_ "Local"))
                                   (brOffshoreProt . ,(G_ "Offshore / Self-Custody"))
                                   (brOffshoreSub . ,(G_ "Exempt from local capital controls"))
                                   (brHedgeOffset . ,(G_ "Fiscal Hedge Offset"))
                                   (brHedgeSub . ,(G_ "FX/Gold gains vs BR asset loss"))
                                   (lensLabel . ,(G_ "Impact Lens"))
                                   (lensNom . ,(G_ "BRL Nominal"))
                                   (lensReal . ,(G_ "BRL Real (post-IPCA)"))
                                   (lensUsd . ,(G_ "USD Purchasing Power"))
                                   (fxIpcaCol . ,(G_ "FX / IPCA"))
                                   (nomImpactCol . ,(G_ "Nominal Impact"))
                                   (nomPctCol . ,(G_ "Nominal %"))
                                   (realPctCol . ,(G_ "Real % (post-IPCA)"))
                                   (usdPctCol . ,(G_ "USD Power %"))
                                   (hedgeCol . ,(G_ "Hedge Offset"))
                                   (brHeatmapTitle . ,(G_ "Scenario x Factor / Custody Contribution (% of Portfolio)"))
                                   (brJurisdictionNote . ,(G_ "Note: In Extreme Tail (Sovereign Haircut & Capital Controls), dollarized assets domiciled in Brazil (BR-B3 FX, e.g. IVVB11/WRLD11) receive a -35% jurisdictional/conversion haircut relative to Offshore or Self-Custody assets."))
                                   (hedgeMet . ,(G_ "Target Met"))
                                   (hedgeBestCap . ,(G_ "Best Possible Under Cap"))
                                   (hedgeWorstReal . ,(G_ "Worst BR Real"))
                                   (hedgeWorstUsd . ,(G_ "Worst BR USD"))
                                   (hedgeExtremeUsd . ,(G_ "Extreme Tail USD"))
                                   (hedgeOffshoreCol . ,(G_ "Offshore+Self %"))
                                   (hedgeB3Col . ,(G_ "B3 FX %"))
                                   (hedgeCarryDrag . ,(G_ "Carry Drag p.a."))
                                   (hedgeTurnover . ,(G_ "Turnover %"))
                                   (hedgeMonths . ,(G_ "Zero-Tax Months"))
                                   (hedgeProfileCol . ,(G_ "Shield Profile (click to inspect)"))
                                   (sleeveCol . ,(G_ "Asset Sleeve / Custody"))
                                   (curWeightCol . ,(G_ "Current %"))
                                   (sugWeightCol . ,(G_ "Suggested %"))
                                   (deltaPctCol . ,(G_ "Delta %"))
                                   (deltaValCol . ,(G_ "Delta Value"))
                                   (monthlyBuyCol . ,(G_ "Monthly Contrib"))
                                   (includeExtLbl . ,(G_ "Include Sovereign Extreme Tail"))
                                   (targetMaxLoss . ,(G_ "Max BR Loss Floor"))
                                   (targetMinOff . ,(G_ "Min Offshore+Self"))
                                   (targetMaxDef . ,(G_ "Max Defensive Cap"))
                                   (zeroTaxPrefix . ,(G_ "Zero-Tax Transition: Direct 100% of new contributions to underweight sleeves for"))
                                   (zeroTaxMet . ,(G_ "Zero-Tax Transition: Portfolio already meets or requires no new net contributions."))
                                   (gradeCol . ,(G_ "Resilience"))
                                   (curResilienceTitle . ,(G_ "Current Allocation Resilience"))
                                   (recResilienceTitle . ,(G_ "Recommended Allocation"))
                                   (alignLabel . ,(G_ "Alignment"))
                                   (subCoreReal . ,(G_ "BR Real"))
                                   (subCoreUsd . ,(G_ "BR USD"))
                                   (subExtreme . ,(G_ "Extreme Tail"))
                                   (subOffshore . ,(G_ "Offshore"))
                                   (syncedAssetAlloc . ,(G_ "Available in Asset Allocation -> Brazil Tail-Risk Hedge")))))))

                (gnc:html-document-add-object!
                 document
                 (build-fx-risk-widget
                  (symbol->string (gensym "fxr"))
                  report-currency width height payload))

                (when (eq? export-type 'csv)
                  (let* ((lt-hdr (list (G_ "Effective Exposure") (G_ "Value") (G_ "Weight (%)")))
                         (lt-rows
                          (append
                           (map (lambda (f)
                                  (list (assoc-ref f 'factor)
                                        (assoc-ref f 'value)
                                        (assoc-ref f 'weightPct)))
                                (assoc-ref lookthrough 'factors))
                           (map (lambda (c)
                                  (list (string-append "Currency:" (assoc-ref c 'currency))
                                        (assoc-ref c 'value)
                                        (assoc-ref c 'weightPct)))
                                (assoc-ref lookthrough 'currencies))))
                         (fx-hdr (list '()
                                       (list (G_ "FX Attribution Account") (G_ "Exposure Currency")
                                             (G_ "Start Value") (G_ "Net Flow") (G_ "End Value")
                                             (G_ "Local Return") (G_ "FX Return") (G_ "Total Return")
                                             (G_ "Local P&L") (G_ "FX P&L") (G_ "Cross P&L") (G_ "Total P&L"))))
                         (fx-rows
                          (map (lambda (p)
                                 (list (assoc-ref p 'fullName)
                                       (assoc-ref p 'exposureCurrency)
                                       (assoc-ref p 'startValue)
                                       (assoc-ref p 'netFlow)
                                       (assoc-ref p 'endValue)
                                       (assoc-ref p 'localReturn)
                                       (assoc-ref p 'fxReturn)
                                       (assoc-ref p 'totalReturn)
                                       (assoc-ref p 'localPnl)
                                       (assoc-ref p 'fxPnl)
                                       (assoc-ref p 'crossPnl)
                                       (assoc-ref p 'totalPnl)))
                               (assoc-ref fx-attr 'positions)))
                         (tr-hdr (list '()
                                       (list (G_ "Tail Risk Metric") (G_ "Value"))))
                         (tr-rows
                          (list (list "Confidence" (assoc-ref tail-risk 'confidence))
                                (list "Observations" (assoc-ref tail-risk 'numPeriods))
                                (list "Annualized Vol" (assoc-ref tail-risk 'annualizedVol))
                                (list "Historical VaR" (assoc-ref tail-risk 'histVar))
                                (list "Historical CVaR" (assoc-ref tail-risk 'histCvar))
                                (list "Parametric VaR" (assoc-ref tail-risk 'paramVar))
                                (list "Cornish-Fisher VaR" (assoc-ref tail-risk 'cfVar))
                                (list "Max Drawdown" (assoc-ref tail-risk 'maxDrawdown))))
                         (st-hdr (list '()
                                       (list (G_ "Stress Scenario") (G_ "Category")
                                             (G_ "Portfolio Impact") (G_ "Impact (%)")
                                             (G_ "Post-Shock Value") (G_ "Top Driver"))))
                         (st-rows
                          (map (lambda (s)
                                 (list (assoc-ref s 'label)
                                       (assoc-ref s 'category)
                                       (assoc-ref s 'portfolioImpact)
                                       (assoc-ref s 'portfolioReturnPct)
                                       (assoc-ref s 'postShockValue)
                                       (assoc-ref s 'topDriver)))
                               (append (assoc-ref stress 'parametric)
                                       (assoc-ref stress 'historical))))
                         (bt-hdr (list '()
                                       (list (G_ "Brazil Tail Risk Scenario") (G_ "FX Shock")
                                             (G_ "IPCA Shock") (G_ "Nominal Impact") (G_ "Nominal (%)")
                                             (G_ "Real (%)") (G_ "USD Power (%)") (G_ "Hedge Offset (%)")
                                             (G_ "Top Driver"))))
                         (bt-rows
                          (map (lambda (s)
                                 (list (assoc-ref s 'label)
                                       (assoc-ref s 'fxUsdShock)
                                       (assoc-ref s 'ipcaShock)
                                       (assoc-ref s 'nominalImpact)
                                       (assoc-ref s 'nominalReturnPct)
                                       (assoc-ref s 'realReturnPct)
                                       (assoc-ref s 'usdPowerReturnPct)
                                       (assoc-ref s 'hedgeOffsetPct)
                                       (assoc-ref s 'topDriver)))
                               (assoc-ref br-tail 'scenarios)))
                         (hp-hdr (list '()
                                       (list (G_ "Brazil Hedge Profile") (G_ "Resilience Grade")
                                             (G_ "Resilience Score") (G_ "Target Met")
                                             (G_ "Worst BR Real (%)") (G_ "Worst BR USD (%)")
                                             (G_ "Extreme Tail USD (%)") (G_ "Offshore Total (%)")
                                             (G_ "Offshore RF (%)") (G_ "Offshore RV (%)")
                                             (G_ "B3 FX Total (%)") (G_ "B3 FX RF (%)")
                                             (G_ "B3 FX RV (%)") (G_ "Carry Drag (%)")
                                             (G_ "Turnover (%)") (G_ "Zero-Tax Months"))))
                         (hp-rows
                          (map (lambda (pr)
                                 (list (assoc-ref pr 'label)
                                       (assoc-ref pr 'resilienceGrade)
                                       (assoc-ref pr 'resilienceScore)
                                       (if (assoc-ref pr 'targetMet) "YES" "NO")
                                       (assoc-ref pr 'worstCoreRealPct)
                                       (assoc-ref pr 'worstCoreUsdPct)
                                       (assoc-ref pr 'extremeUsdPct)
                                       (assoc-ref pr 'offshoreProtectedPct)
                                       (assoc-ref pr 'offshoreRfPct)
                                       (assoc-ref pr 'offshoreRvPct)
                                       (assoc-ref pr 'b3DollarizedPct)
                                       (assoc-ref pr 'b3FxRfPct)
                                       (assoc-ref pr 'b3FxRvPct)
                                       (assoc-ref pr 'carryDragPct)
                                       (assoc-ref pr 'turnoverPct)
                                       (assoc-ref pr 'monthsToTarget)))
                               (assoc-ref hedge-plan 'profiles))))
                    (gnc:html-document-set-export-string
                     document
                     (gnc:lists->csv
                      (append (list lt-hdr) lt-rows
                              fx-hdr fx-rows
                              tr-hdr tr-rows
                              st-hdr st-rows
                              bt-hdr bt-rows
                              hp-hdr hp-rows))))))))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid fx-risk-scenarios-uuid
 'menu-path (list gnc:menuname-investments)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (fx-risk-scenarios-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (fx-risk-scenarios-renderer report-obj #f)))
