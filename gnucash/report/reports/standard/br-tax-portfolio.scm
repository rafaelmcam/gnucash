;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; br-tax-portfolio.scm : Brazilian Tax Rules (DARF / Lei 14.754),
;; Bens e Direitos Snapshot, and After-Tax Portfolio Net Worth report.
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

(define-module (gnucash reports standard br-tax-portfolio))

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

(export br-tax-portfolio-uuid)

(define br-tax-portfolio-uuid "c4e91a6b7d284f039e51a2c8d6f03b74")

(define reportname (N_ "BR Tax, DARF & After-Tax Portfolio"))
(define menuname (N_ "BR Tax & After-Tax Portfolio"))
(define menutip
  (N_ "Compute Brazilian monthly DARF, loss carry-forwards, IRPF Bens e Direitos cost basis, and After-Tax Portfolio valuation"))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))

(define optname-accounts (N_ "Investment & Cash Accounts"))
(define optname-fee-accounts (N_ "Brokerage & Fee Expense Accounts"))

(define pagename-tax (N_ "BR Tax Rules"))
(define optname-init-rv-loss (N_ "Initial RV Common Loss Carry-Forward"))
(define optname-init-fii-loss (N_ "Initial FII Loss Carry-Forward"))
(define optname-init-foreign-loss (N_ "Initial Foreign Loss Carry-Forward"))
(define optname-stock-exempt-limit (N_ "BR Stocks Monthly Exemption Limit"))
(define optname-crypto-exempt-limit (N_ "Crypto Monthly Exemption Limit"))
(define optname-bucket-overrides (N_ "Account Tax Bucket Overrides"))

(define optname-show-after-tax (N_ "Show After-Tax Portfolio & Latent IR"))
(define optname-show-darf (N_ "Show Monthly DARF & Loss Carry-Forward"))
(define optname-show-bens (N_ "Show Bens e Direitos (IRPF Snapshot)"))
(define optname-show-zero (N_ "Show Zero-Balance Accounts"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

(define tax-account-types
  (list ACCT-TYPE-ASSET
        ACCT-TYPE-BANK
        ACCT-TYPE-CASH
        ACCT-TYPE-STOCK
        ACCT-TYPE-MUTUAL))

(define fee-keywords
  '("corretagem" "emolumento" "custodia" "custódia" "brokerage" "brokage"
    "broker" "commission" "comissao" "comissão" "investment fee"
    "investment-fee" "taxa b3" "taxas b3" "clearing"))

(define valid-buckets
  '(br-stock br-etf br-etf-rf br-bdr br-fii crypto foreign br-rf br-rf-exempt
    br-pgbl br-pgbl-prog br-vgbl cash))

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
      (N_ "Asset, bank, cash, stock, and fund accounts included in tax, cost-basis, and after-tax calculations.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             tax-account-types (gnc-account-get-descendants-sorted root))
            '()))
      tax-account-types)

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-fee-accounts "b"
      (N_ "Expense accounts whose brokerage/clearing fees adjust acquisition cost basis and net disposal proceeds (expense splits in multi-split security transactions are also included automatically).")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (filter (lambda (a) (acct-matches-keywords? a fee-keywords))
                    (gnc:filter-accountlist-type
                     (list ACCT-TYPE-EXPENSE)
                     (gnc-account-get-descendants-sorted root)))
            '()))
      (list ACCT-TYPE-EXPENSE))

    ;; BR Tax Rules tab
    (gnc-register-number-range-option options
      pagename-tax optname-init-rv-loss "a"
      (N_ "Prior accumulated common Variable Income loss carry-forward (BR Stocks, ETFs, BDRs).")
      0.0 0.0 1E9 100.0)

    (gnc-register-number-range-option options
      pagename-tax optname-init-fii-loss "b"
      (N_ "Prior accumulated FII loss carry-forward (compensates only FII gains at 20%).")
      0.0 0.0 1E9 100.0)

    (gnc-register-number-range-option options
      pagename-tax optname-init-foreign-loss "c"
      (N_ "Prior accumulated Foreign financial investment loss carry-forward (Lei 14.754).")
      0.0 0.0 1E9 100.0)

    (gnc-register-number-range-option options
      pagename-tax optname-stock-exempt-limit "d"
      (N_ "Monthly gross sales exemption threshold for common BR Stocks (default R$ 20,000).")
      20000.0 0.0 1E9 1000.0)

    (gnc-register-number-range-option options
      pagename-tax optname-crypto-exempt-limit "e"
      (N_ "Monthly gross sales exemption threshold for Crypto assets (default R$ 35,000).")
      35000.0 0.0 1E9 1000.0)

    (gnc-register-string-option options
      pagename-tax optname-bucket-overrides "f"
      (N_ "Semicolon-separated GUID=bucket overrides (br-stock, br-etf, br-etf-rf, br-bdr, br-fii, crypto, foreign, br-rf, br-rf-exempt, br-pgbl, br-pgbl-prog, br-vgbl, cash).")
      "")

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-after-tax "a"
      (N_ "Display the After-Tax Portfolio valuation, latent IR, and bucket breakdown?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-darf "b"
      (N_ "Display the Monthly DARF, loss carry-forward, and annual Foreign DAA tables?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-bens "c"
      (N_ "Display the IRPF Bens e Direitos weighted-average cost-basis snapshot table?")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-zero "d"
      (N_ "Include zero-balance accounts in the After-Tax and Bens e Direitos tables?")
      #f)

    (gnc:options-add-plot-size!
     options gnc:pagename-display optname-plot-width optname-plot-height "e"
     (cons 'percent 100.0) (cons 'pixels 380.0))

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

(define (parse-bucket-overrides raw-str)
  (let ((tbl (make-hash-table)))
    (when (string? raw-str)
      (for-each
       (lambda (tok)
         (let ((trimmed (string-trim-both tok)))
           (unless (string-null? trimmed)
             (let ((eq-idx (string-index trimmed #\=)))
               (when (and eq-idx (> eq-idx 0))
                 (let* ((guid (string-trim-both (substring trimmed 0 eq-idx)))
                        (bstr (string-downcase (string-trim-both (substring trimmed (1+ eq-idx)))))
                        (bsym (string->symbol bstr)))
                   (when (and (not (string-null? guid))
                              (memq bsym valid-buckets))
                     (hash-set! tbl guid bsym))))))))
       (string-split raw-str #\;)))
    tbl))

(define (build-acct-macro-map root)
  (let ((tbl (make-hash-table)))
    (catch #t
      (lambda ()
        (let* ((loaded (and root (not (null? root)) (gnc:load-book-macro-classes root)))
               (mc-str (and loaded (car loaded)))
               (al-str (and loaded (cdr loaded)))
               (groups (and mc-str
                            (gnc:resolve-macro-class-account-groups
                             root mc-str al-str tax-account-types))))
          (when groups
            (for-each
             (lambda (grp)
               (let ((mname (car grp)))
                 (for-each (cut hash-set! tbl <> mname) (cdr grp))))
             groups))))
      (lambda _ #f))
    tbl))

(define (symbol-digits-suffix? sym suffix)
  (and (>= (string-length sym) (+ 4 (string-length suffix)))
       (string-suffix? suffix sym)))

(define *br-etf-rf-prefixes*
  '("IMAB" "IRFM" "FIXA" "B5P2" "IB5M" "B5MB" "DEBB" "LFTS" "LFTB"
    "NTNS" "IDKA" "CDBR" "PACB" "USDB"))

(define *br-etf-rv-prefixes*
  '("BOVA" "IVVB" "SMAL" "IBOV" "XBOV" "DIVO" "FIND" "MATB" "SPXI"
    "WRLD" "HASH" "QBTC" "GOLD" "USAL" "NASD" "BOVV" "BOVB" "UTEC"
    "TECK" "XINA" "EURP" "NDIV" "NSDV" "TECB" "ACWI" "SPXB" "BOVX"))

(define (classify-tax-bucket acct report-currency override-tbl acct->macro)
  (let* ((guid (gncAccountGetGUID acct))
         (ovr (hash-ref override-tbl guid)))
    (if ovr
        ovr
        (let* ((comm (xaccAccountGetCommodity acct))
               (ns (string-downcase (string-trim-both (or (and comm (gnc-commodity-get-namespace comm)) ""))))
               (sym (string-upcase (string-trim-both (or (and comm (gnc-commodity-get-mnemonic comm)) ""))))
               (sym-base (let ((dot-idx (string-index sym #\.)))
                           (if dot-idx (substring sym 0 dot-idx) sym)))
               (cfname (string-downcase (or (and comm (gnc-commodity-get-fullname comm)) "")))
               (nm (string-downcase (or (xaccAccountGetName acct) "")))
               (fnm (string-downcase (or (gnc-account-get-full-name acct) "")))
               (mname (string-downcase (or (hash-ref acct->macro acct) "")))
               (blob (string-append nm " " fnm " " cfname " " ns " " mname))
               (rep-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
               (is-curr? (and comm (gnc-commodity-is-currency comm)))
               (crypto-syms '("BTC" "ETH" "SOL" "ADA" "XRP" "BNB" "DOGE" "LTC" "AVAX" "LINK" "DOT" "POL")))
          (cond
           ;; 1. Crypto
           ((or (member sym-base crypto-syms)
                (string-contains blob "crypto")
                (string-contains blob "cripto")
                (string-contains blob "bitcoin")
                (string-contains blob "ethereum"))
            'crypto)
           ;; 1b. Previdencia Privada (PGBL / VGBL) before Fixed Income keywords
           ((string-contains blob "pgbl")
            (if (any (cut string-contains blob <>) '("progressiv" "prog "))
                'br-pgbl-prog
                'br-pgbl))
           ((string-contains blob "vgbl")
            'br-vgbl)
           ;; 2. Exempt Fixed Income
           ((any (cut string-contains blob <>)
                 '("lci" "lca" "cri" "cra" "poupanca" "poupança" "incentivada" "isento" "isenta"))
            'br-rf-exempt)
           ;; 2b. BR Fixed Income ETFs (IRRF at source, no DARF) before Regressive RF
           ((or (any (cut string-prefix? <> sym-base) *br-etf-rf-prefixes*)
                (and (or (string=? ns "b3") (string=? ns "bvmf") (string=? ns "bovespa")
                         (string-suffix? ".SA" sym)
                         (string-contains blob "etf"))
                     (string-contains blob "etf")
                     (any (cut string-contains blob <>)
                          '("renda fixa" "fixed income" "ima-b" "imab" "irf-m" "irfm"
                            "tesouro" "selic" "debenture" "debênture"))))
            'br-etf-rf)
           ;; 3. Regressive Fixed Income
           ((or (string=? ns "tesouro direto")
                (any (cut string-contains blob <>)
                     '("tesouro" "selic" "cdb" "rdb" "lft" "ltn" "ntn" "renda fixa"
                       "ipca+" "prefixado" "pre-fixado" "debenture" "debênture")))
            'br-rf)
           ;; 4. BDRs
           ((or (string=? ns "bdr")
                (string-contains blob "bdr")
                (any (cut symbol-digits-suffix? sym-base <>) '("32" "33" "34" "35" "39")))
            'br-bdr)
           ;; 5. BR Variable Income ETFs (15% DARF)
           ((and (or (string=? ns "b3") (string=? ns "bvmf") (string=? ns "bovespa")
                     (string-suffix? ".SA" sym)
                     (string-contains blob "etf")
                     (any (cut string-prefix? <> sym-base) *br-etf-rv-prefixes*))
                 (not (string-contains blob "fii"))
                 (not (string-contains blob "imobil"))
                 (or (string-contains blob "etf")
                     (any (cut string-prefix? <> sym-base) *br-etf-rv-prefixes*)))
            'br-etf)
           ;; 6. FIIs
           ((or (string=? ns "fii")
                (string-contains blob "fii")
                (string-contains blob "imobil")
                (and (or (string=? ns "b3") (string=? ns "bvmf") (string-suffix? ".SA" sym))
                     (symbol-digits-suffix? sym-base "11")))
            'br-fii)
           ;; 7. Cash / Bank in report or foreign currency without RF keywords
           (is-curr?
            (if (or (not comm) (gnc-commodity-equiv comm report-currency) (string=? sym rep-iso))
                'cash
                'foreign))
           ;; 8. BR Stocks
           ((or (member ns '("b3" "bvmf" "bovespa" "bmf"))
                (string-suffix? ".SA" sym)
                (any (cut string-contains blob <>) '("acoes" "ações" "acao" "ação")))
            'br-stock)
           ;; 9. Foreign securities
           ((or (member ns '("nasdaq" "nyse" "amex" "arca" "nyse arca" "us" "usa" "lse" "irish" "etf"))
                (string-contains blob "exterior")
                (string-contains blob "offshore")
                (string-contains blob "global")
                (not (string=? rep-iso "BRL")))
            'foreign)
           (else 'br-stock))))))

(define (bucket->rfb-code bucket)
  (case bucket
    ((br-stock br-bdr) (G_ "03 / 01 (Ações / BDR)"))
    ((br-fii) (G_ "07 / 03 (FII)"))
    ((br-etf) (G_ "07 / 09 (ETF Renda Variável)"))
    ((br-etf-rf) (G_ "07 / 09 (ETF Renda Fixa)"))
    ((br-rf) (G_ "04 / 02 (Renda Fixa)"))
    ((br-rf-exempt) (G_ "04 / 03 (RF Isenta)"))
    ((br-pgbl br-pgbl-prog) (G_ "Não declarar (Pag. Efet. Cód. 36)"))
    ((br-vgbl) (G_ "99 / 06 (VGBL)"))
    ((crypto) (G_ "08 / 01 (Cripto)"))
    ((foreign) (G_ "03 / 01 (Exterior Lei 14.754)"))
    (else (G_ "06 / 01 (Depósito / Caixa)"))))

(define (consume-fifo-lots! lots-cell redeem-qty)
  "Consume redeem-qty from FIFO list of (buy-t64 qty cost) in lots-cell.
Returns total cost basis consumed."
  (let loop ((rem (max 0.0 redeem-qty)) (ls (car lots-cell)) (cost-acc 0.0) (kept '()))
    (cond
     ((null? ls)
      (set-car! lots-cell (reverse kept))
      cost-acc)
     ((<= rem 1e-9)
      (set-car! lots-cell (append (reverse kept) ls))
      cost-acc)
     (else
      (let* ((lot (car ls))
             (dt (car lot))
             (lq (cadr lot))
             (lc (caddr lot)))
        (if (<= lq (+ rem 1e-9))
            (loop (- rem lq) (cdr ls) (+ cost-acc lc) kept)
            (let* ((frac (/ rem lq))
                   (part-cost (* lc frac))
                   (rem-lot (list dt (- lq rem) (- lc part-cost))))
              (loop 0.0 (cdr ls) (+ cost-acc part-cost) (cons rem-lot kept)))))))))

(define (scale-fifo-lots! lots-cell ratio)
  (set-car! lots-cell
            (map (lambda (l)
                   (list (car l) (* (cadr l) ratio) (caddr l)))
                 (car lots-cell))))

(define (process-account-tax-history acc bucket report-currency exchange-fn
                                     fee-acct-set from-t64 to-t64)
  "Replay non-closing splits on acc chronologically up to to-t64, returning
(values position-alist disposals-list)."
  (let* ((iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
         (comm (xaccAccountGetCommodity acc))
         (is-curr? (and comm (gnc-commodity-is-currency comm)))
         (is-fifo-cost? (memq bucket '(br-rf br-rf-exempt br-pgbl br-pgbl-prog br-vgbl)))
         (is-no-darf? (memq bucket '(br-rf br-rf-exempt br-pgbl br-pgbl-prog br-vgbl br-etf-rf)))
         (is-cash? (eq? bucket 'cash))
         (raw-splits
          (filter (lambda (s)
                    (let* ((tr (xaccSplitGetParent s))
                           (td (xaccTransGetDate tr)))
                      (and (not (xaccTransGetIsClosingTxn tr))
                           (<= td to-t64))))
                  (xaccAccountGetSplits acc)))
         (sorted-splits
          (stable-sort raw-splits
                       (lambda (a b)
                         (< (xaccTransGetDate (xaccSplitGetParent a))
                            (xaccTransGetDate (xaccSplitGetParent b))))))
         (qty 0.0)
         (cost 0.0)
         (lots-cell (list '()))
         (start-cost-captured? #f)
         (start-cost 0.0)
         (period-contrib 0.0)
         (disposals '()))

    (define (conv-trans-amt trans raw-amt td)
      (let ((tc (xaccTransGetCurrency trans)))
        (exact->inexact
         (gnc:gnc-monetary-amount
          (exchange-fn (gnc:make-gnc-monetary tc raw-amt)
                       report-currency
                       (gnc:time64-end-day-time td))))))

    (define (txn-fees-in-rc trans td split-val-rc)
      (let* ((splits (xaccTransGetSplitList trans))
             (multi-split? (> (length splits) 2))
             (raw-fees
              (fold (lambda (s acc-f)
                      (let ((sa (xaccSplitGetAccount s)))
                        (if (and sa (not (null? sa))
                                 (or (hash-ref fee-acct-set sa)
                                     (and (not is-curr?)
                                          multi-split?
                                          (eqv? (xaccAccountGetType sa) ACCT-TYPE-EXPENSE))))
                            (+ acc-f (max 0.0 (conv-trans-amt trans (xaccSplitGetValue s) td)))
                            acc-f)))
                    0.0
                    splits)))
        (if (<= raw-fees 1e-12)
            0.0
            (let ((total-sec-val
                   (fold (lambda (s acc-v)
                           (let* ((sa (xaccSplitGetAccount s))
                                  (sc (and sa (not (null? sa)) (xaccAccountGetCommodity sa))))
                             (if (and sc (not (gnc-commodity-is-currency sc))
                                      (> (abs (exact->inexact (xaccSplitGetAmount s))) 1e-12))
                                 (+ acc-v (abs (conv-trans-amt trans (xaccSplitGetValue s) td)))
                                 acc-v)))
                         0.0
                         splits)))
              (if (> total-sec-val 1e-9)
                  (* raw-fees (/ (abs split-val-rc) total-sec-val))
                  raw-fees)))))

    (define (txn-has-income-split? trans)
      (any (lambda (s)
             (let ((sa (xaccSplitGetAccount s)))
               (and sa (not (null? sa))
                    (eqv? (xaccAccountGetType sa) ACCT-TYPE-INCOME))))
           (xaccTransGetSplitList trans)))

    (for-each
     (lambda (split)
       (let* ((trans (xaccSplitGetParent split))
              (td (xaccTransGetDate trans)))
         (when (and (not start-cost-captured?) (> td from-t64))
           (set! start-cost cost)
           (set! start-cost-captured? #t))
         (let* ((amt-num (exact->inexact (xaccSplitGetAmount split)))
                (val-rc (conv-trans-amt trans (xaccSplitGetValue split) td)))
           (cond
            ;; Ignore zero-share lot scrub splits
            ((<= (abs amt-num) 1e-12) #f)
            ;; Cash account: track principal/balance directly
            (is-cash?
             (when (and (> amt-num 1e-9) (not (txn-has-income-split? trans))
                        (>= td from-t64) (<= td to-t64))
               (set! period-contrib (+ period-contrib (max 0.0 val-rc))))
             (set! qty (+ qty amt-num))
             (set! cost (+ cost val-rc)))
            ;; Currency-based Fixed Income / Previdencia (CDB / Tesouro / PGBL / VGBL in report currency)
            ((and is-curr? is-fifo-cost?)
             (cond
              ((> amt-num 1e-9)
               ;; Income yield split does NOT add to cost basis or periodContributions
               (unless (txn-has-income-split? trans)
                 (when (and (>= td from-t64) (<= td to-t64))
                   (set! period-contrib (+ period-contrib (max 0.0 val-rc))))
                 (set! qty (+ qty amt-num))
                 (set! cost (+ cost val-rc))
                 (set-car! lots-cell (append (car lots-cell) (list (list td amt-num val-rc))))))
              ((< amt-num -1e-9)
               (let* ((red-q (min qty (abs amt-num)))
                      (used-c (consume-fifo-lots! lots-cell red-q)))
                 (set! qty (max 0.0 (- qty red-q)))
                 (set! cost (max 0.0 (- cost used-c)))
                 (when (<= qty 1e-9)
                   (set! qty 0.0)
                   (set! cost 0.0)
                   (set-car! lots-cell '()))))))
            ;; Security / Stock / ETF / FII / Crypto / Foreign / Mutual fund account
            (else
             (cond
              ;; Stock split / reverse split (val == 0)
              ((<= (abs val-rc) 1e-9)
               (let ((new-q (max 0.0 (+ qty amt-num))))
                 (when (> qty 1e-9)
                   (scale-fifo-lots! lots-cell (/ new-q qty)))
                 (set! qty new-q)))
              ;; Buy / acquisition
              ((> amt-num 1e-9)
               (let* ((fees (txn-fees-in-rc trans td val-rc))
                      (tot-c (+ (max 0.0 val-rc) fees)))
                 (when (and (>= td from-t64) (<= td to-t64))
                   (set! period-contrib (+ period-contrib tot-c)))
                 (set! qty (+ qty amt-num))
                 (set! cost (+ cost tot-c))
                 (set-car! lots-cell (append (car lots-cell) (list (list td amt-num tot-c))))))
              ;; Sale / disposal
              ((< amt-num -1e-9)
               (let* ((sold-q (abs amt-num))
                      (frac (if (> qty 1e-9) (min 1.0 (/ sold-q qty)) 0.0))
                      (fifo-c (consume-fifo-lots! lots-cell sold-q))
                      (wac-c (* cost frac))
                      (sold-cost (if is-fifo-cost? fifo-c wac-c))
                      (gross-p (abs val-rc))
                      (fees (txn-fees-in-rc trans td val-rc))
                      (net-p (- gross-p fees))
                      (gain (- net-p sold-cost)))
                 (set! qty (max 0.0 (- qty sold-q)))
                 (set! cost (max 0.0 (- cost sold-cost)))
                 (when (<= qty 1e-9)
                   (set! qty 0.0)
                   (set! cost 0.0)
                   (set-car! lots-cell '()))
                 (when (and (>= td from-t64) (<= td to-t64) (not is-no-darf?))
                   (let* ((d-iso (gnc-print-time64 td iso-fmt))
                          (ym (if (>= (string-length d-iso) 7) (substring d-iso 0 7) ""))
                          (yr (if (>= (string-length d-iso) 4) (substring d-iso 0 4) "")))
                     (set! disposals
                       (cons `((date . ,d-iso)
                               (ym . ,ym)
                               (year . ,yr)
                               (bucket . ,bucket)
                               (account . ,(gnc-account-get-full-name acc))
                               (grossProceeds . ,gross-p)
                               (netProceeds . ,net-p)
                               (costBasis . ,sold-cost)
                               (gain . ,gain))
                             disposals))))))))))))
     sorted-splits)

    (unless start-cost-captured?
      (set! start-cost cost))

    (let* ((end-bal-list (gnc:account-get-balances-at-dates acc (list to-t64)))
           (end-mkt (if (null? end-bal-list)
                        0.0
                        (exact->inexact
                         (gnc:gnc-monetary-amount
                          (exchange-fn (car end-bal-list) report-currency to-t64)))))
           (start-bal-list (if is-cash?
                               (gnc:account-get-balances-at-dates acc (list from-t64))
                               '()))
           (final-start-cost (if (and is-cash? (pair? start-bal-list))
                                 (exact->inexact
                                  (gnc:gnc-monetary-amount
                                   (exchange-fn (car start-bal-list) report-currency from-t64)))
                                 start-cost))
           (final-cost (if is-cash? end-mkt cost))
           (ticker (or (and comm (gnc-commodity-get-mnemonic comm)) ""))
           (curr-iso (or (and comm
                              (if (gnc-commodity-is-currency comm)
                                  (gnc-commodity-get-mnemonic comm)
                                  (gnc-commodity-get-mnemonic report-currency)))
                         "BRL")))
      (values
       `((guid . ,(gncAccountGetGUID acc))
         (fullName . ,(gnc-account-get-full-name acc))
         (ticker . ,ticker)
         (currency . ,curr-iso)
         (rfbCode . ,(bucket->rfb-code bucket))
         (bucket . ,bucket)
         (qty . ,qty)
         (startCostBasis . ,final-start-cost)
         (costBasis . ,final-cost)
         (marketValue . ,end-mkt)
         (periodContributions . ,period-contrib)
         (lots . ,(car lots-cell)))
       (reverse disposals)))))

(define (build-br-tax-widget wid report-currency width height payload)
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
           "var brTaxPortfolioData = " json-str ";\n"
           "// END_BR_TAX_PORTFOLIO_DATA\n"
           "var D = brTaxPortfolioData;\n"
           "var wid = '" wid "';\n"
           "var bChart = null;\n"
           "var overrides = {};\n"
           "if (Array.isArray(D.initialOverrides)) {\n"
           "  for (var i = 0; i < D.initialOverrides.length; i++) {\n"
           "    var o = D.initialOverrides[i];\n"
           "    if (o && o.guid && o.bucket) overrides[o.guid] = o.bucket;\n"
           "  }\n"
           "}\n"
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
           "function fmtQty(v) { return Math.abs(v) < 1e-6 ? '0' : v.toFixed(2); }\n"
           "function rfRegRate(days) {\n"
           "  if (days <= 180) return 0.225;\n"
           "  if (days <= 360) return 0.200;\n"
           "  if (days <= 720) return 0.175;\n"
           "  return 0.150;\n"
           "}\n"
           "function prevRegRate(days) {\n"
           "  if (days <= 730) return 0.350;\n"
           "  if (days <= 1460) return 0.300;\n"
           "  if (days <= 2190) return 0.250;\n"
           "  if (days <= 2920) return 0.200;\n"
           "  if (days <= 3650) return 0.150;\n"
           "  return 0.100;\n"
           "}\n"
           "function isPgblBucket(b) { return b === 'br-pgbl' || b === 'br-pgbl-prog'; }\n"
           "function cryptoProgTax(g) {\n"
           "  if (g <= 0) return 0;\n"
           "  var b1 = Math.min(g, 5000000);\n"
           "  var b2 = Math.max(0, Math.min(g - 5000000, 5000000));\n"
           "  var b3 = Math.max(0, Math.min(g - 10000000, 20000000));\n"
           "  var b4 = Math.max(0, g - 30000000);\n"
           "  return 0.15 * b1 + 0.175 * b2 + 0.20 * b3 + 0.225 * b4;\n"
           "}\n"
           "function calcFifoRegTax(p, rateFn, floorDays, fullMkt) {\n"
           "  var mkt = p.marketValue, cost = p.costBasis, ug = mkt - cost;\n"
           "  var lots = p.lotsJson || [];\n"
           "  var totW = 0;\n"
           "  for (var i = 0; i < lots.length; i++) totW += (lots[i].qty > 1e-9 ? lots[i].qty : Math.max(0, lots[i].cost));\n"
           "  var floorRate = rateFn(floorDays);\n"
           "  var denom = fullMkt ? Math.max(0, mkt) : Math.max(0, ug);\n"
           "  if (!lots.length || totW <= 1e-9) {\n"
           "    return { tx: floorRate * denom, ratePct: 100 * floorRate, daysToMin: null };\n"
           "  }\n"
           "  var tx = 0, minD = null;\n"
           "  for (var i = 0; i < lots.length; i++) {\n"
           "    var l = lots[i], w = (l.qty > 1e-9 ? l.qty : Math.max(0, l.cost));\n"
           "    var lmkt = mkt * w / totW;\n"
           "    var lbase = fullMkt ? Math.max(0, lmkt) : Math.max(0, lmkt - l.cost);\n"
           "    tx += rateFn(l.days) * lbase;\n"
           "    if (minD === null || l.days < minD) minD = l.days;\n"
           "  }\n"
           "  var ratePct = denom > 1e-6 ? 100 * tx / denom : (minD !== null ? 100 * rateFn(minD) : 100 * floorRate);\n"
           "  var daysToMin = minD !== null ? Math.max(0, floorDays - minD) : null;\n"
           "  return { tx: tx, ratePct: ratePct, daysToMin: daysToMin };\n"
           "}\n"
           "function evalPositionTax(p) {\n"
           "  var b = overrides[p.guid] || p.bucket;\n"
           "  var mkt = p.marketValue, cost = p.costBasis, ug = mkt - cost;\n"
           "  var tx = 0, ratePct = 0, days15 = null, minRatePct = null;\n"
           "  if (b === 'cash' || b === 'br-rf-exempt') { tx = 0; ratePct = 0; }\n"
           "  else if (b === 'br-fii') { tx = 0.20 * Math.max(0, ug); ratePct = 20.0; }\n"
           "  else if (b === 'crypto') { var pg = Math.max(0, ug); tx = cryptoProgTax(pg); ratePct = pg > 1e-6 ? 100 * tx / pg : 15.0; }\n"
           "  else if (b === 'br-rf') { var r = calcFifoRegTax(p, rfRegRate, 721, false); tx = r.tx; ratePct = r.ratePct; days15 = r.daysToMin; minRatePct = 15; }\n"
           "  else if (b === 'br-pgbl') { var r = calcFifoRegTax(p, prevRegRate, 3651, true); tx = r.tx; ratePct = r.ratePct; days15 = r.daysToMin; minRatePct = 10; }\n"
           "  else if (b === 'br-pgbl-prog') { tx = 0.275 * Math.max(0, mkt); ratePct = 27.5; }\n"
           "  else if (b === 'br-vgbl') { var r = calcFifoRegTax(p, prevRegRate, 3651, false); tx = r.tx; ratePct = r.ratePct; days15 = r.daysToMin; minRatePct = 10; }\n"
           "  else { tx = 0.15 * Math.max(0, ug); ratePct = 15.0; }\n"
           "  var atv = mkt - tx;\n"
           "  var drag = mkt > 1e-6 ? 100 * tx / mkt : 0;\n"
           "  return { bucket: b, latentTax: tx, afterTaxValue: atv, effectiveRatePct: ratePct, sellTaxDragPct: drag, daysTo15Pct: days15, minRatePct: minRatePct, excludeFromBens: isPgblBucket(b), rfbCode: D.bucketRfbMap[b] || p.rfbCode };\n"
           "}\n"
           "function serializeOverrides() {\n"
           "  var parts = [];\n"
           "  for (var g in overrides) { if (Object.prototype.hasOwnProperty.call(overrides, g) && overrides[g]) parts.push(g + '=' + overrides[g]); }\n"
           "  return parts.join(';');\n"
           "}\n"
           "function renderAfterTax() {\n"
           "  var positions = D.afterTax.positions || [];\n"
           "  var gross = 0, totCost = 0, totTax = 0;\n"
           "  var bMap = {}, bOrder = [];\n"
           "  var rows = [];\n"
           "  for (var i = 0; i < positions.length; i++) {\n"
           "    var p = positions[i];\n"
           "    if (!D.showZero && Math.abs(p.marketValue) <= 1e-4 && Math.abs(p.costBasis) <= 1e-4) continue;\n"
           "    var ev = evalPositionTax(p);\n"
           "    gross += p.marketValue; totCost += p.costBasis; totTax += ev.latentTax;\n"
           "    if (!bMap[ev.bucket]) { bMap[ev.bucket] = { atv: 0, tax: 0 }; bOrder.push(ev.bucket); }\n"
           "    bMap[ev.bucket].atv += ev.afterTaxValue; bMap[ev.bucket].tax += ev.latentTax;\n"
           "    rows.push({ p: p, ev: ev });\n"
           "  }\n"
           "  var atvTot = gross - totTax, dragTot = gross > 1e-6 ? 100 * totTax / gross : 0;\n"
           "  var kpiHost = el('kpis');\n"
           "  if (kpiHost) {\n"
           "    var dtot = D.darf.totals, dloss = D.darf.endingLosses;\n"
           "    var cards = [\n"
           "      { lbl: D.labels.kpiGross, val: fmtCur(gross), sub: D.labels.costBasis + ': ' + fmtCur(totCost) },\n"
           "      { lbl: D.labels.kpiLatentTax, val: fmtCur(totTax), cls: 'brt-neg', sub: D.labels.taxDrag + ': ' + fmtPct(dragTot, 2) },\n"
           "      { lbl: D.labels.kpiAfterTax, val: fmtCur(atvTot), cls: 'brt-pos', sub: D.labels.unrealized + ': ' + fmtCur(gross - totCost) },\n"
           "      { lbl: D.labels.kpiDarfTotal, val: fmtCur(dtot.totalDarf + dtot.totalForeignDaa), sub: 'DARF: ' + fmtCur(dtot.totalDarf) + ' | DAA Ext.: ' + fmtCur(dtot.totalForeignDaa) },\n"
           "      { lbl: D.labels.kpiLossPool, val: fmtCur(dloss.rvCommon + dloss.fii + dloss.foreign), sub: 'RV: ' + fmtCur(dloss.rvCommon) + ' | FII: ' + fmtCur(dloss.fii) + ' | Ext: ' + fmtCur(dloss.foreign) }\n"
           "    ];\n"
           "    kpiHost.innerHTML = '';\n"
           "    for (var i = 0; i < cards.length; i++) {\n"
           "      var c = cards[i], d = document.createElement('div'); d.className = 'brt-kpi';\n"
           "      var l = document.createElement('div'); l.className = 'brt-kpi-lbl'; l.textContent = c.lbl;\n"
           "      var v = document.createElement('div'); v.className = 'brt-kpi-val' + (c.cls ? ' ' + c.cls : ''); v.textContent = c.val;\n"
           "      var s = document.createElement('div'); s.className = 'brt-kpi-sub'; s.textContent = c.sub;\n"
           "      d.appendChild(l); d.appendChild(v); d.appendChild(s); kpiHost.appendChild(d);\n"
           "    }\n"
           "  }\n"
           "  var cv = el('bucket-canvas');\n"
           "  if (typeof Chart === 'function' && cv) {\n"
           "    if (bChart) { bChart.destroy(); bChart = null; }\n"
           "    var bLbls = [], bAtv = [], bTax = [];\n"
           "    for (var i = 0; i < bOrder.length; i++) {\n"
           "      var bk = bOrder[i];\n"
           "      bLbls.push(D.bucketLabels[bk] || bk);\n"
           "      bAtv.push(bMap[bk].atv); bTax.push(bMap[bk].tax);\n"
           "    }\n"
           "    bChart = new Chart(cv.getContext('2d'), {\n"
           "      type: 'horizontalBar',\n"
           "      data: { labels: bLbls, datasets: [\n"
           "        { label: D.labels.afterTaxVal, data: bAtv, backgroundColor: '#16a34a', stack: 'st' },\n"
           "        { label: D.labels.latentIr, data: bTax, backgroundColor: '#dc2626', stack: 'st' }\n"
           "      ] },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false, animation: { duration: 150 },\n"
           "        tooltips: { mode: 'index', intersect: false, callbacks: { label: function(it, data) { return data.datasets[it.datasetIndex].label + ': ' + fmtCur(it.xLabel); } } },\n"
           "        scales: { xAxes: [{ stacked: true, ticks: { callback: function(v) { return fmtCur(v); } } }], yAxes: [{ stacked: true }] }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "  var tblHost = el('after-tax-table');\n"
           "  if (tblHost) {\n"
           "    tblHost.innerHTML = '';\n"
           "    var tbl = document.createElement('table'); tbl.className = 'brt-tbl';\n"
           "    var hdrs = [D.labels.account, D.labels.bucketCol, D.labels.costBasis, D.labels.mktVal, D.labels.unrealized, D.labels.ratePct, D.labels.latentIr, D.labels.afterTaxVal, D.labels.dragPct, D.labels.days15];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 1) th.className = 'brt-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < rows.length; i++) {\n"
           "      (function(item) {\n"
           "        var p = item.p, ev = item.ev, tr = document.createElement('tr');\n"
           "        var tdA = document.createElement('td'); tdA.textContent = p.fullName; tr.appendChild(tdA);\n"
           "        var tdB = document.createElement('td');\n"
           "        var sel = document.createElement('select'); sel.className = 'brt-select';\n"
           "        for (var bKey in D.bucketLabels) {\n"
           "          if (!Object.prototype.hasOwnProperty.call(D.bucketLabels, bKey)) continue;\n"
           "          var opt = document.createElement('option'); opt.value = bKey; opt.textContent = D.bucketLabels[bKey];\n"
           "          if (bKey === ev.bucket) opt.selected = true;\n"
           "          sel.appendChild(opt);\n"
           "        }\n"
           "        sel.onchange = function() {\n"
           "          overrides[p.guid] = sel.value;\n"
           "          syncReportOptions(D.reportId, [{ section: D.optSectionTax, name: D.optOverridesName, value: serializeOverrides() }]);\n"
           "          renderAfterTax();\n"
           "          renderBens();\n"
           "        };\n"
           "        tdB.appendChild(sel); tr.appendChild(tdB);\n"
           "        var ug = p.marketValue - p.costBasis;\n"
           "        var vals = [fmtCur(p.costBasis), fmtCur(p.marketValue), fmtCur(ug), fmtPct(ev.effectiveRatePct, 1), fmtCur(ev.latentTax), fmtCur(ev.afterTaxValue), fmtPct(ev.sellTaxDragPct, 2), ev.daysTo15Pct === null ? '—' : (ev.daysTo15Pct === 0 ? ((ev.minRatePct || 15) + '% OK') : ev.daysTo15Pct + 'd')];\n"
           "        for (var c = 0; c < vals.length; c++) { var td = document.createElement('td'); td.className = 'brt-num'; td.textContent = vals[c]; tr.appendChild(td); }\n"
           "        tbody.appendChild(tr);\n"
           "      })(rows[i]);\n"
           "    }\n"
           "    tbl.appendChild(tbody);\n"
           "    var tfoot = document.createElement('tfoot'), fr = document.createElement('tr'); fr.className = 'brt-tot';\n"
           "    var fcells = [D.labels.total, '', fmtCur(totCost), fmtCur(gross), fmtCur(gross - totCost), '', fmtCur(totTax), fmtCur(atvTot), fmtPct(dragTot, 2), ''];\n"
           "    for (var c = 0; c < fcells.length; c++) { var td = document.createElement('td'); if (c > 1) td.className = 'brt-num'; td.textContent = fcells[c]; fr.appendChild(td); }\n"
           "    tfoot.appendChild(fr); tbl.appendChild(tfoot);\n"
           "    tblHost.appendChild(tbl);\n"
           "  }\n"
           "}\n"
           "function renderDarf() {\n"
           "  var host = el('darf-table'); if (!host) return;\n"
           "  var ms = D.darf.months || [], fyrs = D.darf.foreignYears || [];\n"
           "  host.innerHTML = '';\n"
           "  if (!ms.length && !fyrs.length) {\n"
           "    var p = document.createElement('p'); p.className = 'brt-note'; p.textContent = D.labels.noDisposals; host.appendChild(p); return;\n"
           "  }\n"
           "  if (ms.length) {\n"
           "    var tbl = document.createElement('table'); tbl.className = 'brt-tbl';\n"
           "    var hdrs = [D.labels.monthCol, D.labels.stkSales, D.labels.stkGain, D.labels.etfGain, D.labels.rvLossEnd, D.labels.darfRv, D.labels.fiiGain, D.labels.fiiLossEnd, D.labels.darfFii, D.labels.crySales, D.labels.darfCry, D.labels.darfTot];\n"
           "    var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "    for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 0) th.className = 'brt-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "    thead.appendChild(hr); tbl.appendChild(thead);\n"
           "    var tbody = document.createElement('tbody');\n"
           "    for (var i = 0; i < ms.length; i++) {\n"
           "      var m = ms[i], tr = document.createElement('tr');\n"
           "      var cells = [m.ym, fmtCur(m.stockSales) + (m.stockExempt ? ' [' + D.labels.exemptTag + ']' : ''), fmtCur(m.stockGain), fmtCur(m.etfBdrGain), fmtCur(m.rvLossEnd), fmtCur(m.darfRv), fmtCur(m.fiiGain), fmtCur(m.fiiLossEnd), fmtCur(m.darfFii), fmtCur(m.cryptoSales) + (m.cryptoExempt ? ' [' + D.labels.exemptTag + ']' : ''), fmtCur(m.darfCrypto), fmtCur(m.darfTotal) + (m.belowDarfMin ? ' (<R$10)' : '')];\n"
           "      for (var c = 0; c < cells.length; c++) { var td = document.createElement('td'); if (c > 0) td.className = 'brt-num'; td.textContent = cells[c]; tr.appendChild(td); }\n"
           "      tbody.appendChild(tr);\n"
           "    }\n"
           "    tbl.appendChild(tbody); host.appendChild(tbl);\n"
           "  }\n"
           "  if (fyrs.length) {\n"
           "    var h4 = document.createElement('h4'); h4.className = 'brt-subhdr'; h4.textContent = D.labels.foreignTitle; host.appendChild(h4);\n"
           "    var ft = document.createElement('table'); ft.className = 'brt-tbl';\n"
           "    var fhdrs = [D.labels.yearCol, D.labels.salesCol, D.labels.netGainCol, D.labels.lossUsedCol, D.labels.lossEndCol, D.labels.daaTaxCol];\n"
           "    var fth = document.createElement('thead'), fhr = document.createElement('tr');\n"
           "    for (var h = 0; h < fhdrs.length; h++) { var th = document.createElement('th'); if (h > 0) th.className = 'brt-num'; th.textContent = fhdrs[h]; fhr.appendChild(th); }\n"
           "    fth.appendChild(fhr); ft.appendChild(fth);\n"
           "    var ftb = document.createElement('tbody');\n"
           "    for (var i = 0; i < fyrs.length; i++) {\n"
           "      var fy = fyrs[i], tr = document.createElement('tr');\n"
           "      var fc = [fy.year, fmtCur(fy.sales), fmtCur(fy.netGain), fmtCur(fy.lossUsed), fmtCur(fy.lossEnd), fmtCur(fy.daaTax)];\n"
           "      for (var c = 0; c < fc.length; c++) { var td = document.createElement('td'); if (c > 0) td.className = 'brt-num'; td.textContent = fc[c]; tr.appendChild(td); }\n"
           "      ftb.appendChild(tr);\n"
           "    }\n"
           "    ft.appendChild(ftb); host.appendChild(ft);\n"
           "  }\n"
           "}\n"
           "function renderBens() {\n"
           "  var host = el('bens-table'); if (!host) return;\n"
           "  var positions = D.afterTax.positions || [];\n"
           "  host.innerHTML = '';\n"
           "  var tbl = document.createElement('table'); tbl.className = 'brt-tbl';\n"
           "  var hdrs = [D.labels.rfbCol, D.labels.account, D.labels.tickerCol, D.labels.qtyCol, D.labels.avgCostCol, D.labels.startCostCol, D.labels.endCostCol, D.labels.mktVal];\n"
           "  var thead = document.createElement('thead'), hr = document.createElement('tr');\n"
           "  for (var h = 0; h < hdrs.length; h++) { var th = document.createElement('th'); if (h > 2) th.className = 'brt-num'; th.textContent = hdrs[h]; hr.appendChild(th); }\n"
           "  thead.appendChild(hr); tbl.appendChild(thead);\n"
           "  var tbody = document.createElement('tbody');\n"
           "  var totS = 0, totE = 0, totM = 0;\n"
           "  var pgblSkipped = [];\n"
           "  for (var i = 0; i < positions.length; i++) {\n"
           "    var p = positions[i];\n"
           "    var b = overrides[p.guid] || p.bucket;\n"
           "    var pContrib = p.periodContributions || 0;\n"
           "    if (isPgblBucket(b)) {\n"
           "      if (D.showZero || Math.abs(p.marketValue) > 1e-4 || Math.abs(pContrib) > 1e-4) pgblSkipped.push({ p: p, bucket: b, contrib: pContrib });\n"
           "      continue;\n"
           "    }\n"
           "    if (!D.showZero && Math.abs(p.marketValue) <= 1e-4 && Math.abs(p.costBasis) <= 1e-4 && Math.abs(p.startCostBasis) <= 1e-4) continue;\n"
           "    var rfb = D.bucketRfbMap[b] || p.rfbCode;\n"
           "    var avgC = p.qty > 1e-6 ? p.costBasis / p.qty : 0;\n"
           "    totS += p.startCostBasis; totE += p.costBasis; totM += p.marketValue;\n"
           "    var tr = document.createElement('tr');\n"
           "    var cells = [rfb, p.fullName, p.ticker, fmtQty(p.qty), avgC > 0 ? fmtCur(avgC) : '—', fmtCur(p.startCostBasis), fmtCur(p.costBasis), fmtCur(p.marketValue)];\n"
           "    for (var c = 0; c < cells.length; c++) { var td = document.createElement('td'); if (c > 2) td.className = 'brt-num'; td.textContent = cells[c]; tr.appendChild(td); }\n"
           "    tbody.appendChild(tr);\n"
           "  }\n"
           "  tbl.appendChild(tbody);\n"
           "  var tfoot = document.createElement('tfoot'), fr = document.createElement('tr'); fr.className = 'brt-tot';\n"
           "  var fcells = [D.labels.total, '', '', '', '', fmtCur(totS), fmtCur(totE), fmtCur(totM)];\n"
           "  for (var c = 0; c < fcells.length; c++) { var td = document.createElement('td'); if (c > 2) td.className = 'brt-num'; td.textContent = fcells[c]; fr.appendChild(td); }\n"
           "  tfoot.appendChild(fr); tbl.appendChild(tfoot);\n"
           "  host.appendChild(tbl);\n"
           "  if (pgblSkipped.length) {\n"
           "    var note = document.createElement('div'); note.className = 'brt-note'; note.style.marginTop = '10px';\n"
           "    var msg = D.labels.pgblBensNote;\n"
           "    var parts = [], totC = 0;\n"
           "    for (var j = 0; j < pgblSkipped.length; j++) {\n"
           "      totC += pgblSkipped[j].contrib;\n"
           "      parts.push(pgblSkipped[j].p.fullName + ' (' + D.labels.periodContribCol + ': ' + fmtCur(pgblSkipped[j].contrib) + ')');\n"
           "    }\n"
           "    note.textContent = msg + ' ' + parts.join('; ') + ' | ' + D.labels.total + ': ' + fmtCur(totC);\n"
           "    host.appendChild(note);\n"
           "  }\n"
           "}\n"
           "renderAfterTax();\n"
           "renderDarf();\n"
           "renderBens();\n"
           "})();\n"))
         (show-at? (assoc-ref payload 'showAfterTax))
         (show-darf? (assoc-ref payload 'showDarf))
         (show-bens? (assoc-ref payload 'showBens)))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".brt-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 18px 0; }\n"
      ".brt-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".brt-kpi { flex:1 1 180px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".brt-kpi-lbl { font-size:0.78em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".brt-kpi-val { font-size:1.20em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".brt-kpi-sub { font-size:0.80em; color:#475569; }\n"
      ".brt-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".brt-title { font-weight:600; font-size:1.03em; color:#0f172a; margin-bottom:10px; }\n"
      ".brt-subhdr { margin:14px 0 6px 0; font-size:0.95em; color:#1e293b; }\n"
      ".brt-tbl { width:100%; border-collapse:collapse; font-size:0.84em; background:#ffffff; border:1px solid #e5e7eb; margin-top:8px; }\n"
      ".brt-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; }\n"
      ".brt-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".brt-tbl th.brt-num, .brt-tbl td.brt-num { text-align:right; white-space:nowrap; }\n"
      ".brt-tot td { font-weight:600; background:#f1f5f9; border-top:2px solid #cbd5e1; }\n"
      ".brt-select { border:1px solid #cbd5e1; border-radius:3px; background:#ffffff; color:#1f2937; padding:2px 5px; font-size:0.95em; }\n"
      ".brt-note { padding:8px 10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; color:#475569; font-size:0.88em; }\n"
      ".brt-pos { color:#15803d; }\n"
      ".brt-neg { color:#b91c1c; }\n"
      "</style>\n"
      "<div class='brt-wrap' id='" wid "-wrap' style='width:" width-css ";'>\n"
      "  <div class='brt-kpi-grid' id='" wid "-kpis'></div>\n"
      (if show-at?
          (string-append
           "  <div class='brt-card'>\n"
           "    <div class='brt-title'>" (gnc:html-string-sanitize (G_ "After-Tax Portfolio & Latent IR")) "</div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;margin-bottom:10px;'><canvas id='" wid "-bucket-canvas'></canvas></div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-after-tax-table'></div>\n"
           "  </div>\n")
          "")
      (if show-darf?
          (string-append
           "  <div class='brt-card'>\n"
           "    <div class='brt-title'>" (gnc:html-string-sanitize (G_ "Monthly DARF, Loss Carry-Forward & Foreign DAA")) "</div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-darf-table'></div>\n"
           "  </div>\n")
          "")
      (if show-bens?
          (string-append
           "  <div class='brt-card'>\n"
           "    <div class='brt-title'>" (gnc:html-string-sanitize (G_ "IRPF Bens e Direitos — Cost Basis Snapshot")) "</div>\n"
           "    <div style='overflow-x:auto;' id='" wid "-bens-table'></div>\n"
           "  </div>\n")
          "")
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (br-tax-portfolio-renderer report-obj export-type)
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
         (fee-accts (or (get-option gnc:pagename-accounts optname-fee-accounts) '()))

         (init-rv-loss (get-option pagename-tax optname-init-rv-loss))
         (init-fii-loss (get-option pagename-tax optname-init-fii-loss))
         (init-for-loss (get-option pagename-tax optname-init-foreign-loss))
         (stock-limit (get-option pagename-tax optname-stock-exempt-limit))
         (crypto-limit (get-option pagename-tax optname-crypto-exempt-limit))
         (overrides-str (get-option pagename-tax optname-bucket-overrides))

         (show-at? (get-option gnc:pagename-display optname-show-after-tax))
         (show-darf? (get-option gnc:pagename-display optname-show-darf))
         (show-bens? (get-option gnc:pagename-display optname-show-bens))
         (show-zero? (get-option gnc:pagename-display optname-show-zero))
         (width (get-option gnc:pagename-display optname-plot-width))
         (height (get-option gnc:pagename-display optname-plot-height))

         (root (gnc-get-current-root-account))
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
      (let* ((override-tbl (parse-bucket-overrides overrides-str))
             (acct->macro (build-acct-macro-map root))
             (fee-acct-set (let ((h (make-hash-table)))
                             (for-each (cut hash-set! h <> #t) fee-accts)
                             h))
             (commodity-list
              (gnc:accounts-get-commodities
               (if (and root (not (null? root))) (gnc-account-get-descendants root) accounts)
               report-currency))
             (exchange-fn
              (gnc:case-exchange-time-fn
               price-source report-currency commodity-list to-date-t64 5 15))
             (pos-list '())
             (all-disposals '()))

        (gnc:report-percent-done 25)
        (for-each
         (lambda (acc)
           (let ((bucket (classify-tax-bucket acc report-currency override-tbl acct->macro)))
             (call-with-values
                 (lambda ()
                   (process-account-tax-history
                    acc bucket report-currency exchange-fn fee-acct-set
                    from-date-t64 to-date-t64))
               (lambda (pos disps)
                 (set! pos-list (cons pos pos-list))
                 (set! all-disposals (append disps all-disposals))))))
         accounts)
        (set! pos-list (reverse pos-list))
        (set! all-disposals
          (stable-sort all-disposals
                       (lambda (a b)
                         (string<? (assoc-ref a 'date) (assoc-ref b 'date)))))

        (gnc:report-percent-done 70)
        (let* ((after-tax (gnc:compute-after-tax-position pos-list to-date-t64))
               (darf (gnc:compute-br-monthly-darf
                      all-disposals init-rv-loss init-fii-loss init-for-loss
                      #:stock-exempt-limit stock-limit
                      #:crypto-exempt-limit crypto-limit))
               (curr-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
               (override-json
                (list->vector
                 (map (lambda (kv)
                        `((guid . ,(car kv))
                          (bucket . ,(symbol->string (cdr kv)))))
                      (hash-map->list cons override-tbl))))
               (payload
                `((reportId . ,report-id)
                  (currencyIso . ,curr-iso)
                  (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
                  (showAfterTax . ,(if show-at? #t #f))
                  (showDarf . ,(if show-darf? #t #f))
                  (showBens . ,(if show-bens? #t #f))
                  (showZero . ,(if show-zero? #t #f))
                  (optSectionTax . ,pagename-tax)
                  (optOverridesName . ,optname-bucket-overrides)
                  (initialOverrides . ,override-json)
                  (afterTax . ((positions . ,(list->vector (assoc-ref after-tax 'positions)))
                               (buckets . ,(list->vector (assoc-ref after-tax 'buckets)))
                               (totals . ,(assoc-ref after-tax 'totals))))
                  (darf . ((months . ,(list->vector (assoc-ref darf 'months)))
                           (foreignYears . ,(list->vector (assoc-ref darf 'foreignYears)))
                           (endingLosses . ,(assoc-ref darf 'endingLosses))
                           (totals . ,(assoc-ref darf 'totals))))
                  (bucketLabels . ((br-stock . ,(G_ "BR Stocks (15% / 20k ex.)"))
                                   (br-etf . ,(G_ "BR ETF Variable (15% DARF)"))
                                   (br-etf-rf . ,(G_ "BR ETF Fixed Income (15% IRRF, no DARF)"))
                                   (br-bdr . ,(G_ "BR BDR (15%)"))
                                   (br-fii . ,(G_ "BR FII (20%)"))
                                   (crypto . ,(G_ "Crypto (35k ex.)"))
                                   (foreign . ,(G_ "Foreign (15% Lei 14.754)"))
                                   (br-rf . ,(G_ "Fixed Income (Regressive)"))
                                   (br-rf-exempt . ,(G_ "RF Exempt (LCI/LCA)"))
                                   (br-pgbl . ,(G_ "PGBL Regressive (35%->10% on Total)"))
                                   (br-pgbl-prog . ,(G_ "PGBL Progressive (27.5% on Total)"))
                                   (br-vgbl . ,(G_ "VGBL Regressive (35%->10% on Gain)"))
                                   (cash . ,(G_ "Cash / Bank (0%)"))))
                  (bucketRfbMap . ,(map (lambda (b) (cons b (bucket->rfb-code b)))
                                        valid-buckets))
                  (labels . ((kpiGross . ,(G_ "Gross Portfolio Value"))
                             (kpiLatentTax . ,(G_ "Latent IR"))
                             (kpiAfterTax . ,(G_ "After-Tax Net Worth"))
                             (kpiDarfTotal . ,(G_ "Period Tax Due"))
                             (kpiLossPool . ,(G_ "Loss Carry-Forward"))
                             (costBasis . ,(G_ "Cost Basis"))
                             (taxDrag . ,(G_ "Tax Drag"))
                             (unrealized . ,(G_ "Unrealized"))
                             (account . ,(G_ "Account"))
                             (bucketCol . ,(G_ "Tax Bucket"))
                             (mktVal . ,(G_ "Market Value"))
                             (ratePct . ,(G_ "IR Rate"))
                             (latentIr . ,(G_ "Latent IR"))
                             (afterTaxVal . ,(G_ "After-Tax Value"))
                             (dragPct . ,(G_ "Sell Drag"))
                             (days15 . ,(G_ "To Min IR"))
                             (total . ,(G_ "Total"))
                             (pgblBensNote . ,(G_ "PGBL accounts are not declared in Bens e Direitos. Declare deductible contributions made in the period under Pagamentos Efetuados (Code 36):"))
                             (periodContribCol . ,(G_ "Period Contributions"))
                             (noDisposals . ,(G_ "No taxable variable-income, FII, crypto, or foreign disposals recorded in this date interval."))
                             (monthCol . ,(G_ "Month"))
                             (stkSales . ,(G_ "BR Stock Sales"))
                             (stkGain . ,(G_ "Stock Gain"))
                             (etfGain . ,(G_ "ETF/BDR Gain"))
                             (rvLossEnd . ,(G_ "RV Loss Pool"))
                             (darfRv . ,(G_ "DARF RV"))
                             (fiiGain . ,(G_ "FII Gain"))
                             (fiiLossEnd . ,(G_ "FII Loss Pool"))
                             (darfFii . ,(G_ "DARF FII"))
                             (crySales . ,(G_ "Crypto Sales"))
                             (darfCry . ,(G_ "DARF Crypto"))
                             (darfTot . ,(G_ "Total DARF"))
                             (exemptTag . ,(G_ "Exempt"))
                             (foreignTitle . ,(G_ "Annual Foreign Disposals (Lei 14.754 / DAA 15%)"))
                             (yearCol . ,(G_ "Year"))
                             (salesCol . ,(G_ "Gross Sales"))
                             (netGainCol . ,(G_ "Net Gain/Loss"))
                             (lossUsedCol . ,(G_ "Loss Used"))
                             (lossEndCol . ,(G_ "Loss End"))
                             (daaTaxCol . ,(G_ "DAA Tax (15%)"))
                             (rfbCol . ,(G_ "RFB Group / Code"))
                             (tickerCol . ,(G_ "Ticker"))
                             (qtyCol . ,(G_ "Qty"))
                             (avgCostCol . ,(G_ "Avg Cost"))
                             (startCostCol . ,(G_ "Cost (Start)"))
                             (endCostCol . ,(G_ "Cost (End)")))))))

          (gnc:html-document-add-object!
           document
           (build-br-tax-widget
            (symbol->string (gensym "brt"))
            report-currency width height payload))

          (when (eq? export-type 'csv)
            (let* ((at-hdr (list (G_ "Account") (G_ "Bucket") (G_ "Cost Basis")
                                 (G_ "Market Value") (G_ "Unrealized Gain")
                                 (G_ "Effective IR (%)") (G_ "Latent IR")
                                 (G_ "After-Tax Value") (G_ "Sell Tax Drag (%)")))
                   (at-rows
                    (map (lambda (p)
                           (list (assoc-ref p 'fullName)
                                 (assoc-ref p 'bucket)
                                 (assoc-ref p 'costBasis)
                                 (assoc-ref p 'marketValue)
                                 (assoc-ref p 'unrealizedGain)
                                 (assoc-ref p 'effectiveRatePct)
                                 (assoc-ref p 'latentTax)
                                 (assoc-ref p 'afterTaxValue)
                                 (assoc-ref p 'sellTaxDragPct)))
                         (assoc-ref after-tax 'positions)))
                   (d-hdr (list '()
                                (list (G_ "Month") (G_ "BR Stock Sales") (G_ "Stock Gain")
                                      (G_ "ETF/BDR Gain") (G_ "RV Loss End") (G_ "DARF RV")
                                      (G_ "FII Gain") (G_ "FII Loss End") (G_ "DARF FII")
                                      (G_ "Crypto Sales") (G_ "DARF Crypto") (G_ "Total DARF"))))
                   (d-rows
                    (map (lambda (m)
                           (list (assoc-ref m 'ym)
                                 (assoc-ref m 'stockSales)
                                 (assoc-ref m 'stockGain)
                                 (assoc-ref m 'etfBdrGain)
                                 (assoc-ref m 'rvLossEnd)
                                 (assoc-ref m 'darfRv)
                                 (assoc-ref m 'fiiGain)
                                 (assoc-ref m 'fiiLossEnd)
                                 (assoc-ref m 'darfFii)
                                 (assoc-ref m 'cryptoSales)
                                 (assoc-ref m 'darfCrypto)
                                 (assoc-ref m 'darfTotal)))
                         (assoc-ref darf 'months)))
                   (fy-hdr (list '()
                                 (list (G_ "Foreign Year") (G_ "Gross Sales")
                                       (G_ "Net Gain/Loss") (G_ "Loss Used")
                                       (G_ "Loss End") (G_ "DAA Tax (15%)"))))
                   (fy-rows
                    (map (lambda (fy)
                           (list (assoc-ref fy 'year)
                                 (assoc-ref fy 'sales)
                                 (assoc-ref fy 'netGain)
                                 (assoc-ref fy 'lossUsed)
                                 (assoc-ref fy 'lossEnd)
                                 (assoc-ref fy 'daaTax)))
                         (assoc-ref darf 'foreignYears)))
                   (bd-hdr (list '()
                                 (list (G_ "RFB Group / Code") (G_ "Account") (G_ "Ticker")
                                       (G_ "Currency") (G_ "Qty") (G_ "Cost Basis (Start)")
                                       (G_ "Cost Basis (End)") (G_ "Market Value"))))
                   (bd-positions
                    (filter (lambda (p) (not (assoc-ref p 'excludeFromBens)))
                            (assoc-ref after-tax 'positions)))
                   (bd-rows
                    (map (lambda (p)
                           (list (assoc-ref p 'rfbCode)
                                 (assoc-ref p 'fullName)
                                 (assoc-ref p 'ticker)
                                 (assoc-ref p 'currency)
                                 (assoc-ref p 'qty)
                                 (assoc-ref p 'startCostBasis)
                                 (assoc-ref p 'costBasis)
                                 (assoc-ref p 'marketValue)))
                         bd-positions))
                   (pgbl-positions
                    (filter (cut assoc-ref <> 'excludeFromBens)
                            (assoc-ref after-tax 'positions)))
                   (pgbl-extra
                    (if (null? pgbl-positions)
                        '()
                        (cons '()
                              (cons (list (G_ "Pagamentos Efetuados (Code 36 - PGBL)")
                                          (G_ "Bucket")
                                          (G_ "Period Contributions")
                                          (G_ "Market Value"))
                                    (map (lambda (p)
                                           (list (assoc-ref p 'fullName)
                                                 (assoc-ref p 'bucket)
                                                 (assoc-ref p 'periodContributions)
                                                 (assoc-ref p 'marketValue)))
                                         pgbl-positions))))))
              (gnc:html-document-set-export-string
               document
               (gnc:lists->csv
                (append (list at-hdr) at-rows
                        d-hdr d-rows
                        fy-hdr fy-rows
                        bd-hdr bd-rows
                        pgbl-extra)))))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid br-tax-portfolio-uuid
 'menu-path (list gnc:menuname-investments)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (br-tax-portfolio-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (br-tax-portfolio-renderer report-obj #f)))
