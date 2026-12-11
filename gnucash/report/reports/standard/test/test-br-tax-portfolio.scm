;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; test-br-tax-portfolio.scm: Tests for BR Tax, DARF & After-Tax
;; Portfolio report and shared tax/lot math APIs.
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
(use-modules (gnucash reports standard br-tax-portfolio))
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
  (test-begin "test-br-tax-portfolio")
  (qof-date-format-set QOF-DATE-FORMAT-ISO)
  (br-tax-rules-unit-test)
  (br-tax-portfolio-e2e-test)
  (br-tax-brokerage-fees-test)
  (br-tax-edge-cases-test)
  (test-end "test-br-tax-portfolio"))

(define (set-option! options section name value)
  (if (gnc-lookup-option (gnc:optiondb options) section name)
      (gnc-set-option (gnc:optiondb options) section name value)
      (test-assert (format #f "wrong-option ~a ~a" section name) #f)))

(define (teardown)
  (gnc-clear-current-session))

(define (extract-brt-data-json html-str)
  (let* ((marker "var brTaxPortfolioData = ")
         (idx (string-contains html-str marker)))
    (and idx
         (let* ((json-start (+ idx (string-length marker)))
                (json-end (string-contains html-str "\n// END_BR_TAX_PORTFOLIO_DATA" json-start)))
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

(define (br-tax-rules-unit-test)
  (test-group "br-tax-rules-unit"
    ;; 1. Fixed Income Regressive IR Brackets
    (test-assert "RF <= 180d is 22.5%" (near? (gnc:br-rf-regressive-rate 90) 0.225 1e-9))
    (test-assert "RF = 180d is 22.5%" (near? (gnc:br-rf-regressive-rate 180) 0.225 1e-9))
    (test-assert "RF = 181d is 20.0%" (near? (gnc:br-rf-regressive-rate 181) 0.200 1e-9))
    (test-assert "RF = 360d is 20.0%" (near? (gnc:br-rf-regressive-rate 360) 0.200 1e-9))
    (test-assert "RF = 361d is 17.5%" (near? (gnc:br-rf-regressive-rate 361) 0.175 1e-9))
    (test-assert "RF = 720d is 17.5%" (near? (gnc:br-rf-regressive-rate 720) 0.175 1e-9))
    (test-assert "RF > 720d is 15.0%" (near? (gnc:br-rf-regressive-rate 721) 0.150 1e-9))

    ;; 1b. Pension (PGBL/VGBL) Regressive IR Brackets (Lei 11.053/2004)
    (test-assert "Prev <= 730d is 35.0%" (near? (gnc:br-prev-regressive-rate 730) 0.350 1e-9))
    (test-assert "Prev = 731d is 30.0%" (near? (gnc:br-prev-regressive-rate 731) 0.300 1e-9))
    (test-assert "Prev = 1460d is 30.0%" (near? (gnc:br-prev-regressive-rate 1460) 0.300 1e-9))
    (test-assert "Prev = 1461d is 25.0%" (near? (gnc:br-prev-regressive-rate 1461) 0.250 1e-9))
    (test-assert "Prev = 2190d is 25.0%" (near? (gnc:br-prev-regressive-rate 2190) 0.250 1e-9))
    (test-assert "Prev = 2191d is 20.0%" (near? (gnc:br-prev-regressive-rate 2191) 0.200 1e-9))
    (test-assert "Prev = 2920d is 20.0%" (near? (gnc:br-prev-regressive-rate 2920) 0.200 1e-9))
    (test-assert "Prev = 2921d is 15.0%" (near? (gnc:br-prev-regressive-rate 2921) 0.150 1e-9))
    (test-assert "Prev = 3650d is 15.0%" (near? (gnc:br-prev-regressive-rate 3650) 0.150 1e-9))
    (test-assert "Prev > 3650d is 10.0%" (near? (gnc:br-prev-regressive-rate 3651) 0.100 1e-9))

    ;; 2. Crypto GCAP Progressive Brackets
    (test-assert "Crypto gain <= 0 pays 0" (near? (gnc:br-crypto-progressive-tax -500.0) 0.0 1e-9))
    (test-assert "Crypto gain 100k pays 15k (15%)" (near? (gnc:br-crypto-progressive-tax 100000.0) 15000.0 1e-6))
    (test-assert "Crypto gain 6M crosses 17.5% bracket (5M*15% + 1M*17.5% = 925k)"
      (near? (gnc:br-crypto-progressive-tax 6000000.0) 925000.0 1e-4))

    ;; 3. Monthly DARF + Loss Pools Isolation + 20k Stock Exemption Preservation + Foreign DAA
    (let* ((disposals
            (list
             ;; Month 2025-01: Stock loss -1000 + FII loss -500 + Foreign Year 2024 loss -2000
             '((date . "2024-05-10") (ym . "2024-05") (year . "2024")
               (bucket . foreign) (grossProceeds . 8000.0) (netProceeds . 8000.0)
               (costBasis . 10000.0) (gain . -2000.0))
             '((date . "2025-01-10") (ym . "2025-01") (year . "2025")
               (bucket . br-stock) (grossProceeds . 10000.0) (netProceeds . 10000.0)
               (costBasis . 11000.0) (gain . -1000.0))
             '((date . "2025-01-15") (ym . "2025-01") (year . "2025")
               (bucket . br-fii) (grossProceeds . 5000.0) (netProceeds . 5000.0)
               (costBasis . 5500.0) (gain . -500.0))
             ;; Month 2025-02: BR Stock sales <= 20k (+2000 gain EXEMPT, must NOT eat rv-loss=1000!),
             ;; plus ETF gain +1500 (no exemption, uses rv-loss 1000 => taxable 500 => DARF RV 75.00)
             '((date . "2025-02-05") (ym . "2025-02") (year . "2025")
               (bucket . br-stock) (grossProceeds . 15000.0) (netProceeds . 15000.0)
               (costBasis . 13000.0) (gain . 2000.0))
             '((date . "2025-02-20") (ym . "2025-02") (year . "2025")
               (bucket . br-etf) (grossProceeds . 12000.0) (netProceeds . 12000.0)
               (costBasis . 10500.0) (gain . 1500.0))
             ;; BR Fixed Income ETF disposal (+2000 gain): IRRF at source, must NOT affect DARF or rv-loss pool!
             '((date . "2025-02-22") (ym . "2025-02") (year . "2025")
               (bucket . br-etf-rf) (grossProceeds . 10000.0) (netProceeds . 10000.0)
               (costBasis . 8000.0) (gain . 2000.0))
             ;; Month 2025-03: FII gain +800 (uses fii-loss 500 => taxable 300 => DARF FII 60.00)
             ;; + Crypto sale 40k > 35k (+4000 gain => 600.00)
             ;; + Foreign Year 2025 gain +5000 (uses 2024 loss 2000 => taxable 3000 => DAA 450.00)
             '((date . "2025-03-10") (ym . "2025-03") (year . "2025")
               (bucket . br-fii) (grossProceeds . 10000.0) (netProceeds . 10000.0)
               (costBasis . 9200.0) (gain . 800.0))
             '((date . "2025-03-15") (ym . "2025-03") (year . "2025")
               (bucket . crypto) (grossProceeds . 40000.0) (netProceeds . 40000.0)
               (costBasis . 36000.0) (gain . 4000.0))
             '((date . "2025-03-20") (ym . "2025-03") (year . "2025")
               (bucket . foreign) (grossProceeds . 25000.0) (netProceeds . 25000.0)
               (costBasis . 20000.0) (gain . 5000.0))))
           (res (gnc:compute-br-monthly-darf disposals 0.0 0.0 0.0))
           (months (assoc-ref res 'months))
           (m1 (list-ref months 0))
           (m2 (list-ref months 1))
           (m3 (list-ref months 2))
           (fyrs (assoc-ref res 'foreignYears))
           (tots (assoc-ref res 'totals)))
      (test-equal "3 DARF months generated" 3 (length months))
      (test-assert "M1 accumulates RV loss 1000 and FII loss 500 with 0 DARF"
        (and (near? (assoc-ref m1 'rvLossEnd) 1000.0 1e-6)
             (near? (assoc-ref m1 'fiiLossEnd) 500.0 1e-6)
             (near? (assoc-ref m1 'darfTotal) 0.0 1e-6)))
      (test-assert "M2 Stock <= 20k is exempt and ETF +1500 uses RV loss 1000 -> DARF RV = 75"
        (and (assoc-ref m2 'stockExempt)
             (near? (assoc-ref m2 'rvLossUsed) 1000.0 1e-6)
             (near? (assoc-ref m2 'rvLossEnd) 0.0 1e-6)
             (near? (assoc-ref m2 'darfRv) 75.0 1e-6)))
      (test-assert "M3 FII uses FII loss 500 -> DARF FII = 60, Crypto DARF = 600"
        (and (near? (assoc-ref m3 'fiiLossUsed) 500.0 1e-6)
             (near? (assoc-ref m3 'darfFii) 60.0 1e-6)
             (near? (assoc-ref m3 'darfCrypto) 600.0 1e-6)
             (near? (assoc-ref m3 'darfTotal) 660.0 1e-6)))
      (test-equal "2 Foreign tax years" 2 (length fyrs))
      (test-assert "Foreign Year 2025 uses 2024 loss 2000 -> DAA Tax = 450"
        (and (near? (assoc-ref (cadr fyrs) 'lossUsed) 2000.0 1e-6)
             (near? (assoc-ref (cadr fyrs) 'daaTax) 450.0 1e-6)))
      (test-assert "Totals match (DARF 735, DAA 450, Exempt 2000)"
        (and (near? (assoc-ref tots 'totalDarf) 735.0 1e-6)
             (near? (assoc-ref tots 'totalForeignDaa) 450.0 1e-6)
             (near? (assoc-ref tots 'totalExemptGain) 2000.0 1e-6))))

    ;; 4. After-Tax Position: RF FIFO regressive lots + exempt LCI + FII + Stock
    (let* ((as-of (gnc-dmy2time64 01 06 2025))
           (t-800d (- as-of (* 800 86400)))
           (t-100d (- as-of (* 100 86400)))
           ;; RF asset with 2 equal-qty lots: 800d lot (cost 1000, mkt 1100 -> 15%*100=15)
           ;; + 100d lot (cost 1000, mkt 1100 -> 22.5%*100=22.5) => total latent IR = 37.50
           (positions
            (list
             `((guid . "g-rf") (fullName . "Assets:Selic") (ticker . "LFT")
               (currency . "BRL") (rfbCode . "04 / 02") (bucket . br-rf)
               (qty . 2.0) (startCostBasis . 1000.0) (costBasis . 2000.0) (marketValue . 2200.0)
               (lots . ,(list (list t-800d 1.0 1000.0) (list t-100d 1.0 1000.0))))
             '((guid . "g-lci") (fullName . "Assets:LCI") (ticker . "LCI")
               (currency . "BRL") (rfbCode . "04 / 03") (bucket . br-rf-exempt)
               (qty . 1000.0) (startCostBasis . 1000.0) (costBasis . 1000.0) (marketValue . 1200.0)
               (lots . ()))
             '((guid . "g-fii") (fullName . "Assets:HGLG11") (ticker . "HGLG11")
               (currency . "BRL") (rfbCode . "07 / 03") (bucket . br-fii)
               (qty . 10.0) (startCostBasis . 1000.0) (costBasis . 1000.0) (marketValue . 1300.0)
               (lots . ()))))
           (at (gnc:compute-after-tax-position positions as-of))
           (evals (assoc-ref at 'positions))
           (tots (assoc-ref at 'totals)))
      (test-assert "RF FIFO blends 15% and 22.5% => latentTax = 37.50, daysTo15Pct = 621"
        (and (near? (assoc-ref (list-ref evals 0) 'latentTax) 37.50 1e-4)
             (= (assoc-ref (list-ref evals 0) 'daysTo15Pct) 621)))
      (test-assert "LCI is exempt (latentTax = 0.0)"
        (near? (assoc-ref (list-ref evals 1) 'latentTax) 0.0 1e-6))
      (test-assert "HGLG11 FII taxes unrealized 300 at 20% = 60.0"
        (near? (assoc-ref (list-ref evals 2) 'latentTax) 60.0 1e-6))
      (test-assert "Portfolio Totals match (Gross 4700, Latent IR 97.50, After-Tax 4602.50)"
        (and (near? (assoc-ref tots 'grossMarketValue) 4700.0 1e-4)
             (near? (assoc-ref tots 'totalLatentTax) 97.50 1e-4)
             (near? (assoc-ref tots 'afterTaxNetWorth) 4602.50 1e-4))))

    ;; 5. After-Tax Position: PGBL Regressive (on total), PGBL Progressive (27.5% on total), VGBL Regressive (on gain)
    (let* ((as-of (gnc-dmy2time64 01 06 2025))
           (t-3700d (- as-of (* 3700 86400)))
           (t-100d (- as-of (* 100 86400)))
           (positions
            (list
             `((guid . "g-pgbl") (fullName . "Assets:PGBL") (ticker . "BRL")
               (currency . "BRL") (rfbCode . "") (bucket . br-pgbl)
               (qty . 2000.0) (startCostBasis . 1000.0) (costBasis . 2000.0) (marketValue . 3000.0)
               (periodContributions . 1000.0)
               (lots . ,(list (list t-3700d 1000.0 1000.0) (list t-100d 1000.0 1000.0))))
             '((guid . "g-pgbl-p") (fullName . "Assets:PGBL Prog") (ticker . "BRL")
               (currency . "BRL") (rfbCode . "") (bucket . br-pgbl-prog)
               (qty . 1000.0) (startCostBasis . 1000.0) (costBasis . 1000.0) (marketValue . 2000.0)
               (lots . ()))
             `((guid . "g-vgbl") (fullName . "Assets:VGBL") (ticker . "BRL")
               (currency . "BRL") (rfbCode . "99 / 06") (bucket . br-vgbl)
               (qty . 2000.0) (startCostBasis . 2000.0) (costBasis . 2000.0) (marketValue . 3000.0)
               (lots . ,(list (list t-3700d 1000.0 1000.0) (list t-100d 1000.0 1000.0))))))
           (at (gnc:compute-after-tax-position positions as-of))
           (evals (assoc-ref at 'positions))
           (p-pgbl (list-ref evals 0))
           (p-prog (list-ref evals 1))
           (p-vgbl (list-ref evals 2)))
      ;; PGBL: 1500*10% + 1500*35% = 675 on full 3000; excluded from Bens; daysTo15Pct=3551; minRatePct=10
      (test-assert "PGBL Regressive taxes total market value (150+525=675) and excludes from Bens"
        (and (near? (assoc-ref p-pgbl 'latentTax) 675.0 1e-4)
             (near? (assoc-ref p-pgbl 'afterTaxValue) 2325.0 1e-4)
             (= (assoc-ref p-pgbl 'daysTo15Pct) 3551)
             (= (assoc-ref p-pgbl 'minRatePct) 10)
             (eq? (assoc-ref p-pgbl 'excludeFromBens) #t)
             (near? (assoc-ref p-pgbl 'periodContributions) 1000.0 1e-4)))
      ;; PGBL Progressive: 27.5% of total 2000 = 550; excluded from Bens
      (test-assert "PGBL Progressive taxes 27.5% of total market value (550) and excludes from Bens"
        (and (near? (assoc-ref p-prog 'latentTax) 550.0 1e-4)
             (near? (assoc-ref p-prog 'effectiveRatePct) 27.5 1e-4)
             (eq? (assoc-ref p-prog 'excludeFromBens) #t)))
      ;; VGBL: 500*10% + 500*35% = 225 on unrealized gain 1000; INCLUDED in Bens
      (test-assert "VGBL Regressive taxes gain only (50+175=225) and remains in Bens"
        (and (near? (assoc-ref p-vgbl 'latentTax) 225.0 1e-4)
             (= (assoc-ref p-vgbl 'daysTo15Pct) 3551)
             (= (assoc-ref p-vgbl 'minRatePct) 10)
             (eq? (assoc-ref p-vgbl 'excludeFromBens) #f))))))

(define (br-tax-portfolio-e2e-test)
  (test-group-with-cleanup "br-tax-portfolio-e2e"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "PETR4" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "IVVB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "IMAB11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "HGLG11" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "TesouroSelic" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "LCI Banco" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "VWRAL" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Previdencia PGBL" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Previdencia VGBL" (list (cons 'type ACCT-TYPE-ASSET)))
                            (list "Rendimento Prev" (list (cons 'type ACCT-TYPE-INCOME)))
                            (list "Corretagem" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (PETR (gnc-commodity-new book "Petrobras" "B3" "PETR4" "" 1))
           (IVVB (gnc-commodity-new book "iShares SP500" "B3" "IVVB11" "" 1))
           (IMAB (gnc-commodity-new book "Itau IMA-B" "B3" "IMAB11" "" 1))
           (HGLG (gnc-commodity-new book "CSHG Logistica" "FII" "HGLG11" "" 1))
           (SELIC (gnc-commodity-new book "Tesouro Selic 2029" "Tesouro Direto" "LFT2029" "" 1))
           (VWRA (gnc-commodity-new book "Vanguard FTSE" "NASDAQ" "VWRA" "" 1))
           (bank (cdr (assoc "Bank" accounts)))
           (petr (cdr (assoc "PETR4" accounts)))
           (ivvb (cdr (assoc "IVVB11" accounts)))
           (imab (cdr (assoc "IMAB11" accounts)))
           (hglg (cdr (assoc "HGLG11" accounts)))
           (selic (cdr (assoc "TesouroSelic" accounts)))
           (lci (cdr (assoc "LCI Banco" accounts)))
           (vwra (cdr (assoc "VWRAL" accounts)))
           (pgbl (cdr (assoc "Previdencia PGBL" accounts)))
           (vgbl (cdr (assoc "Previdencia VGBL" accounts)))
           (prev-inc (cdr (assoc "Rendimento Prev" accounts)))
           (fee (cdr (assoc "Corretagem" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list PETR IVVB IMAB HGLG SELIC VWRA))
      (xaccAccountSetCommodity petr PETR)
      (xaccAccountSetCommodity ivvb IVVB)
      (xaccAccountSetCommodity imab IMAB)
      (xaccAccountSetCommodity hglg HGLG)
      (xaccAccountSetCommodity selic SELIC)
      (xaccAccountSetCommodity vwra VWRA)

      ;; 2014-01-01 (>3650d before 2025-06-30): old PGBL contribution (10% bracket)
      (env-transfer env 01 01 2014 equity pgbl 1000)

      ;; 2023-01-01 (>720d before 2025-06-30): seed bank + buy initial positions
      (env-transfer env 01 01 2023 equity bank 100000)
      (env-transfer env 02 01 2023 bank lci 5000)
      (env-transfer env 02 01 2023 bank vgbl 2000)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -1010 -1010) (vector petr 1000 100) (vector fee 10 10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -1000 -1000) (vector selic 1000 10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -2000 -2000) (vector ivvb 2000 20))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -2000 -2000) (vector imab 2000 20))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -1000 -1000) (vector hglg 1000 10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 02 01 2023
       (list (vector bank -2000 -2000) (vector vwra 2000 20))
       #:pricedb? #f)

      ;; 2025-02-10: PETR4 exempt sale <= 20k (sell 50 shares @ 15 = 750, fee 5 => net 745; WAC cost = 1010 * 0.5 = 505; gain = +240)
      ;; Plus IVVB11 sale <= 20k (NOT exempt! sell 10 shares @ 150 = 1500; cost = 1000; gain = +500 -> DARF RV 75.00)
      (env-create-multisplit-transaction
       env 10 02 2025
       (list (vector bank 745 745) (vector fee 5 5) (vector petr -750 -50))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 02 2025
       (list (vector bank 1500 1500) (vector ivvb -1500 -10))
       #:pricedb? #f)
      ;; IMAB11 (Fixed Income ETF): sell 10 shares @ 120 = 1200, cost 1000 => +200 gain (IRRF at source, 0 DARF)
      (env-create-multisplit-transaction
       env 18 02 2025
       (list (vector bank 1200 1200) (vector imab -1200 -10))
       #:pricedb? #f)

      ;; 2025-03-10: HGLG11 sale (sell 5 shares @ 120 = 600; cost = 500; gain = +100 -> DARF FII 20.00)
      ;; + VWRA foreign sale (sell 10 shares @ 130 = 1300; cost = 1000; gain = +300 -> DAA 45.00)
      ;; + Recent Selic buy (cost 1000 for 10 shares, <180d before 2025-06-30 => 22.5% bracket!)
      (env-create-multisplit-transaction
       env 10 03 2025
       (list (vector bank 600 600) (vector hglg -600 -5))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 03 2025
       (list (vector bank 1300 1300) (vector vwra -1300 -10))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 20 03 2025
       (list (vector bank -1000 -1000) (vector selic 1000 10))
       #:pricedb? #f)
      ;; 2025-02-01 PGBL contribution (<730d => 35%) + 2025-03-15 PGBL/VGBL income yields (not costBasis/contributions)
      (env-transfer env 01 02 2025 bank pgbl 1000)
      (env-transfer env 15 03 2025 prev-inc pgbl 400)
      (env-transfer env 15 03 2025 prev-inc vgbl 400)

      ;; Closing market prices on 2025-06-30
      (gnc-pricedb-create USD PETR  (gnc-dmy2time64 30 06 2025) 20)
      (gnc-pricedb-create USD IVVB  (gnc-dmy2time64 30 06 2025) 160)
      (gnc-pricedb-create USD IMAB  (gnc-dmy2time64 30 06 2025) 130)
      (gnc-pricedb-create USD HGLG  (gnc-dmy2time64 30 06 2025) 140)
      (gnc-pricedb-create USD SELIC (gnc-dmy2time64 30 06 2025) 120)
      (gnc-pricedb-create USD VWRA  (gnc-dmy2time64 30 06 2025) 150)

      (let ((options (gnc:make-report-options br-tax-portfolio-uuid)))
        (set-option! options "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! options "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 30 06 2025)))
        (set-option! options "General" "Price Source" 'pricedb-before)
        (set-option! options "Accounts" "Investment & Cash Accounts"
                     (list bank petr ivvb imab hglg selic lci vwra pgbl vgbl))
        (set-option! options "Accounts" "Brokerage & Fee Expense Accounts" (list fee))

        (let* ((html (gnc:options->render br-tax-portfolio-uuid options
                                          "test-br-tax-portfolio" "e2e"))
               (sxml (gnc:options->sxml br-tax-portfolio-uuid options
                                        "test-br-tax-portfolio" "e2e"
                                        #:strip-tag "script"))
               (data (extract-brt-data-json html))
               (darf (assoc-ref data "darf"))
               (months (vector->list (assoc-ref darf "months")))
               (fyrs (vector->list (assoc-ref darf "foreignYears")))
               (tots (assoc-ref darf "totals"))
               (at-pos (vector->list (assoc-ref (assoc-ref data "afterTax") "positions")))
               (find-pos (lambda (nm)
                           (find (lambda (p) (string-contains (assoc-ref p "fullName") nm))
                                 at-pos)))
               (petr-p (find-pos "PETR4"))
               (ivvb-p (find-pos "IVVB11"))
               (imab-p (find-pos "IMAB11"))
               (hglg-p (find-pos "HGLG11"))
               (selic-p (find-pos "TesouroSelic"))
               (lci-p (find-pos "LCI Banco"))
               (vwra-p (find-pos "VWRAL"))
               (pgbl-p (find-pos "Previdencia PGBL"))
               (vgbl-p (find-pos "Previdencia VGBL")))
          (test-assert "XHTML parses cleanly" sxml)
          (test-assert "Embedded brTaxPortfolioData JSON is present" data)
          (test-equal "PETR4 classified as br-stock" "br-stock" (assoc-ref petr-p "bucket"))
          (test-equal "IVVB11 classified as br-etf" "br-etf" (assoc-ref ivvb-p "bucket"))
          (test-equal "IMAB11 classified as br-etf-rf" "br-etf-rf" (assoc-ref imab-p "bucket"))
          (test-equal "HGLG11 classified as br-fii" "br-fii" (assoc-ref hglg-p "bucket"))
          (test-equal "TesouroSelic classified as br-rf" "br-rf" (assoc-ref selic-p "bucket"))
          (test-equal "LCI Banco classified as br-rf-exempt" "br-rf-exempt" (assoc-ref lci-p "bucket"))
          (test-equal "VWRAL classified as foreign" "foreign" (assoc-ref vwra-p "bucket"))
          (test-equal "Previdencia PGBL classified as br-pgbl" "br-pgbl" (assoc-ref pgbl-p "bucket"))
          (test-equal "Previdencia VGBL classified as br-vgbl" "br-vgbl" (assoc-ref vgbl-p "bucket"))

          (test-assert "IMAB11 WAC cost basis (1000) and 15% latent IR (45.0), RF ETF code"
            (and (near? (assoc-ref imab-p "costBasis") 1000.0 1e-4)
                 (near? (assoc-ref imab-p "latentTax") 45.0 1e-4)
                 (equal? "07 / 09 (ETF Renda Fixa)" (assoc-ref imab-p "rfbCode"))))

          ;; PETR4: startCostBasis 1010 -> end costBasis 505, mkt 50*20=1000 => gain 495 => latent IR 74.25
          (test-assert "PETR4 WAC cost basis (1010 start -> 505 end) and 15% latent IR (74.25)"
            (and (near? (assoc-ref petr-p "startCostBasis") 1010.0 1e-4)
                 (near? (assoc-ref petr-p "costBasis") 505.0 1e-4)
                 (near? (assoc-ref petr-p "latentTax") 74.25 1e-4)))

          ;; TesouroSelic: 10 shares @ 100 (>720d -> 15% * 200 = 30) + 10 shares @ 100 (<180d -> 22.5% * 200 = 45) => 75.00
          (test-assert "TesouroSelic blends 2023 lot (15%) and 2025 lot (22.5%) => 75.00"
            (near? (assoc-ref selic-p "latentTax") 75.0 1e-4))
          (test-assert "LCI has 0 latent IR"
            (near? (assoc-ref lci-p "latentTax") 0.0 1e-6))

          ;; Previdencia PGBL: 2014 lot (1000 cost -> 1200 mkt @ 10% = 120) + Feb 2025 lot (1000 cost -> 1200 mkt @ 35% = 420) => 540.0
          ;; Income yield (+400) does NOT add to costBasis (2000) or periodContributions (1000); excluded from Bens e Direitos
          (test-assert "PGBL FIFO taxes full mkt (120+420=540), tracks 2025 contrib (1000), and excludes from Bens"
            (and (near? (assoc-ref pgbl-p "costBasis") 2000.0 1e-4)
                 (near? (assoc-ref pgbl-p "marketValue") 2400.0 1e-4)
                 (near? (assoc-ref pgbl-p "periodContributions") 1000.0 1e-4)
                 (near? (assoc-ref pgbl-p "latentTax") 540.0 1e-4)
                 (eq? (assoc-ref pgbl-p "excludeFromBens") #t)))

          ;; Previdencia VGBL: 2023 lot (910d <= 1460d => 30%) on 400 gain = 120.0, stays in Bens e Direitos
          (test-assert "VGBL FIFO taxes gain only (30% of 400 = 120) and remains in Bens"
            (and (near? (assoc-ref vgbl-p "costBasis") 2000.0 1e-4)
                 (near? (assoc-ref vgbl-p "marketValue") 2400.0 1e-4)
                 (near? (assoc-ref vgbl-p "periodContributions") 0.0 1e-4)
                 (near? (assoc-ref vgbl-p "latentTax") 120.0 1e-4)
                 (eq? (assoc-ref vgbl-p "excludeFromBens") #f)))

          ;; Monthly DARF: Feb has PETR4 exempt (+240) & IVVB11 taxable (+500 -> 75.00 DARF); Mar has HGLG11 (+100 -> 20.00 DARF)
          (test-equal "2 DARF months (Feb & Mar 2025)" 2 (length months))
          (test-assert "Feb DARF: PETR4 exempt and DARF RV = 75.00"
            (and (assoc-ref (list-ref months 0) "stockExempt")
                 (near? (assoc-ref (list-ref months 0) "darfRv") 75.0 1e-4)))
          (test-assert "Mar DARF FII = 20.00, Foreign DAA = 45.00, Total DARF = 95.00"
            (and (near? (assoc-ref (list-ref months 1) "darfFii") 20.0 1e-4)
                 (near? (assoc-ref tots "totalDarf") 95.0 1e-4)
                 (near? (assoc-ref tots "totalForeignDaa") 45.0 1e-4)
                 (= 1 (length fyrs)))))

        ;; Bucket override test: override IVVB11 -> br-fii (20%), PGBL -> br-pgbl-prog (27.5% on 2400 = 660), IMAB11 -> br-etf (+30 DARF RV in Feb)
        (set-option! options "BR Tax Rules" "Account Tax Bucket Overrides"
                     (format #f "~a=br-fii;~a=br-pgbl-prog;~a=br-etf"
                             (gncAccountGetGUID ivvb)
                             (gncAccountGetGUID pgbl)
                             (gncAccountGetGUID imab)))
        (let* ((html-ov (gnc:options->render br-tax-portfolio-uuid options
                                             "test-br-tax-portfolio" "e2e-override"))
               (data-ov (extract-brt-data-json html-ov))
               (ov-months (vector->list (assoc-ref (assoc-ref data-ov "darf") "months")))
               (ov-pos (vector->list (assoc-ref (assoc-ref data-ov "afterTax") "positions")))
               (ivvb-ov (find (lambda (p) (string-contains (assoc-ref p "fullName") "IVVB11")) ov-pos))
               (imab-ov (find (lambda (p) (string-contains (assoc-ref p "fullName") "IMAB11")) ov-pos))
               (pgbl-ov (find (lambda (p) (string-contains (assoc-ref p "fullName") "Previdencia PGBL")) ov-pos)))
          (test-equal "Override reclassifies IVVB11 to br-fii (20% tax = 120.0)"
            "br-fii" (assoc-ref ivvb-ov "bucket"))
          (test-assert "Overridden IVVB11 latent IR = 20% of 600 = 120"
            (near? (assoc-ref ivvb-ov "latentTax") 120.0 1e-4))
          (test-assert "Override reclassifies IMAB11 to br-etf (darfRv = 30.0) while IVVB11->FII moves to darfFii = 100.0"
            (and (equal? "br-etf" (assoc-ref imab-ov "bucket"))
                 (near? (assoc-ref (list-ref ov-months 0) "darfRv") 30.0 1e-4)
                 (near? (assoc-ref (list-ref ov-months 0) "darfFii") 100.0 1e-4)))
          (test-assert "Override reclassifies PGBL to br-pgbl-prog (27.5% on 2400 = 660) and excludes from Bens"
            (and (equal? "br-pgbl-prog" (assoc-ref pgbl-ov "bucket"))
                 (near? (assoc-ref pgbl-ov "latentTax") 660.0 1e-4)
                 (eq? (assoc-ref pgbl-ov "excludeFromBens") #t))))

        ;; CSV Export verification
        (let* ((template (gnc:find-report-template br-tax-portfolio-uuid))
               (rid (gnc:make-report br-tax-portfolio-uuid options))
               (robj (gnc-report-find rid))
               (doc ((gnc:report-template-export-thunk template) robj 'csv))
               (csv (gnc:html-document-export-string doc))
               (bd-start (string-contains csv "RFB Group / Code"))
               (pgbl-start (and bd-start (string-contains csv "Pagamentos Efetuados" bd-start)))
               (bd-slice (and bd-start pgbl-start (substring csv bd-start pgbl-start)))
               (pgbl-slice (and pgbl-start (substring csv pgbl-start))))
          (test-assert "CSV export contains After-Tax, DARF, Foreign DAA, Bens e Direitos, and PGBL sections"
            (and (string? csv)
                 (string-contains csv "Latent IR")
                 (string-contains csv "DARF RV")
                 (string-contains csv "Foreign Year")
                 bd-slice
                 pgbl-slice
                 (string-contains csv "PETR4")))
          (test-assert "CSV Bens e Direitos excludes PGBL and includes VGBL (99 / 06)"
            (and bd-slice
                 (not (string-contains bd-slice "Previdencia PGBL"))
                 (string-contains bd-slice "Previdencia VGBL")
                 (string-contains bd-slice "99 / 06 (VGBL)")))
          (test-assert "CSV Pagamentos Efetuados section lists PGBL contributions"
            (and pgbl-slice
                 (string-contains pgbl-slice "Previdencia PGBL")
                 (string-contains pgbl-slice "1000"))))))
    (teardown)))

(define (br-tax-edge-cases-test)
  (test-group-with-cleanup "br-tax-edge-cases"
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
      ;; 1. No accounts selected renders warning cleanly
      (let ((opts-empty (gnc:make-report-options br-tax-portfolio-uuid)))
        (set-option! opts-empty "Accounts" "Investment & Cash Accounts" '())
        (let ((sxml (gnc:options->sxml br-tax-portfolio-uuid opts-empty
                                      "test-br-tax-portfolio" "no-acct"
                                      #:strip-tag "script")))
          (test-assert "Empty account selection renders cleanly" sxml)))

      ;; 2. Invalid date range renders warning cleanly
      (let ((opts-bad (gnc:make-report-options br-tax-portfolio-uuid)))
        (set-option! opts-bad "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 06 2025)))
        (set-option! opts-bad "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (let ((sxml (gnc:options->sxml br-tax-portfolio-uuid opts-bad
                                      "test-br-tax-portfolio" "bad-dates"
                                      #:strip-tag "script")))
          (test-assert "Invalid date range shows warning"
            (string-contains (sxml->text sxml) "Start date must be earlier"))))

      ;; 3. Zero disposals renders cleanly with 0 DARF
      (env-transfer env 01 01 2025 equity bank 5000)
      (let ((opts-nodisp (gnc:make-report-options br-tax-portfolio-uuid)))
        (set-option! opts-nodisp "General" "Start Date"
                     (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! opts-nodisp "General" "End Date"
                     (cons 'absolute (gnc-dmy2time64 31 03 2025)))
        (set-option! opts-nodisp "Accounts" "Investment & Cash Accounts" (list bank))
        (let* ((html (gnc:options->render br-tax-portfolio-uuid opts-nodisp
                                          "test-br-tax-portfolio" "no-disp"))
               (data (extract-brt-data-json html)))
          (test-assert "Zero disposals yields 0 DARF cleanly"
            (near? (assoc-ref (assoc-ref (assoc-ref data "darf") "totals") "totalDarf") 0.0 1e-6)))))
    (teardown)))

(define (br-tax-brokerage-fees-test)
  (test-group-with-cleanup "br-tax-brokerage-fees"
    (let* ((env (create-test-env))
           (book (gnc-get-current-book))
           (accounts (env-create-account-structure-alist
                      env
                      (list "Root"
                            (list (cons 'type ACCT-TYPE-ASSET))
                            (list "Bank" (list (cons 'type ACCT-TYPE-BANK)))
                            (list "VALE3" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "PETR4" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "VALE3_DON" (list (cons 'type ACCT-TYPE-STOCK)))
                            (list "Brokage Fees" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Charity Donation" (list (cons 'type ACCT-TYPE-EXPENSE)))
                            (list "Equity" (list (cons 'type ACCT-TYPE-EQUITY))))))
           (USD (gnc-default-report-currency))
           (comm-table (gnc-commodity-table-get-table book))
           (VALE (gnc-commodity-new book "Vale" "B3" "VALE3" "" 1))
           (PETR (gnc-commodity-new book "Petrobras" "B3" "PETR4" "" 1))
           (bank (cdr (assoc "Bank" accounts)))
           (vale (cdr (assoc "VALE3" accounts)))
           (petr (cdr (assoc "PETR4" accounts)))
           (vdon (cdr (assoc "VALE3_DON" accounts)))
           (brok (cdr (assoc "Brokage Fees" accounts)))
           (char (cdr (assoc "Charity Donation" accounts)))
           (equity (cdr (assoc "Equity" accounts))))
      (for-each (cut gnc-commodity-table-insert comm-table <>) (list VALE PETR))
      (xaccAccountSetCommodity vale VALE)
      (xaccAccountSetCommodity petr PETR)
      (xaccAccountSetCommodity vdon VALE)

      (env-transfer env 01 01 2025 equity bank 50000)

      ;; 1. Single-ticker purchase with "Brokage Fees" (1000 + 15 fee = 1015 cost basis)
      (env-create-multisplit-transaction
       env 05 01 2025
       (list (vector bank -1015 -1015) (vector vale 1000 100) (vector brok 15 15))
       #:pricedb? #f)

      ;; 2. Consolidated multi-ticker Nota de Corretagem: PETR4 (1000) + VALE3 (2000) + Brokage Fees (30) => +10 / +20
      (env-create-multisplit-transaction
       env 10 01 2025
       (list (vector bank -3030 -3030)
             (vector petr 1000 50)
             (vector vale 2000 200)
             (vector brok 30 30))
       #:pricedb? #f)

      ;; 3. 2-split stock donation (1000 buy, then 2-split VALE3_DON -500 -> Charity Donation +500): NOT a brokerage fee
      (env-create-multisplit-transaction
       env 02 01 2025
       (list (vector bank -1000 -1000) (vector vdon 1000 20))
       #:pricedb? #f)
      (env-create-multisplit-transaction
       env 15 01 2025
       (list (vector vdon -500 -10) (vector char 500 500))
       #:pricedb? #f)

      (gnc-pricedb-create USD VALE (gnc-dmy2time64 31 01 2025) 12)
      (gnc-pricedb-create USD PETR (gnc-dmy2time64 31 01 2025) 25)

      ;; Verify default options auto-select "Brokage Fees" and do NOT select "Charity Donation"
      (let* ((def-opts (gnc:make-report-options br-tax-portfolio-uuid))
             (fee-def (gnc-optiondb-lookup-value
                       (gnc:optiondb def-opts)
                       gnc:pagename-accounts "Brokerage & Fee Expense Accounts")))
        (test-assert "Default fee accounts option auto-includes 'Brokage Fees'"
          (member brok fee-def))
        (test-assert "Default fee accounts option excludes unrelated 'Charity Donation'"
          (not (member char fee-def))))

      ;; Render with empty fee-accounts option to prove automatic multi-split expense split detection
      (let ((opts (gnc:make-report-options br-tax-portfolio-uuid)))
        (set-option! opts "General" "Start Date" (cons 'absolute (gnc-dmy2time64 01 01 2025)))
        (set-option! opts "General" "End Date" (cons 'absolute (gnc-dmy2time64 31 01 2025)))
        (set-option! opts "General" "Price Source" 'pricedb-before)
        (set-option! opts "Accounts" "Investment & Cash Accounts" (list bank vale petr vdon))
        (set-option! opts "Accounts" "Brokerage & Fee Expense Accounts" '())

        (let* ((html (gnc:options->render br-tax-portfolio-uuid opts
                                          "test-br-tax-portfolio" "brok-fees"))
               (data (extract-brt-data-json html))
               (at-pos (vector->list (assoc-ref (assoc-ref data "afterTax") "positions")))
               (vale-p (find (lambda (p) (string-contains (assoc-ref p "fullName") "VALE3") ) at-pos))
               (petr-p (find (lambda (p) (string-contains (assoc-ref p "fullName") "PETR4")) at-pos))
               (darf-tots (assoc-ref (assoc-ref data "darf") "totals"))
               (ending-losses (assoc-ref (assoc-ref data "darf") "endingLosses")))
          ;; Find exact "Root.VALE3" (not VALE3_DON)
          (let ((vale-exact (find (lambda (p) (string-suffix? ".VALE3" (assoc-ref p "fullName"))) at-pos)))
            (test-assert "PETR4 gets proportional fee (+10) in multi-ticker txn => costBasis = 1010.0"
              (near? (assoc-ref petr-p "costBasis") 1010.0 1e-4))
            (test-assert "VALE3 includes both single (1015) and proportional multi-ticker (2020) fees => 3035.0"
              (near? (assoc-ref vale-exact "costBasis") 3035.0 1e-4))
            (test-assert "2-split Charity Donation does NOT deduct +500 as brokerage fee (rvCommon loss = 0)"
              (and (near? (assoc-ref ending-losses "rvCommon") 0.0 1e-4)
                   (near? (assoc-ref darf-tots "totalRealizedGain") 0.0 1e-4)))))))
    (teardown)))
