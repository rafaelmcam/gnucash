;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; real-cost-of-living.scm : Real Cost of Living (IPCA-Deflated
;; Expenses), Lifestyle Creep Detector & Budget Mix Report.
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

(define-module (gnucash reports standard real-cost-of-living))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash json parser))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (ice-9 format))

(export real-cost-of-living-uuid)

(define real-cost-of-living-uuid "d4e8a1c39f2b4750a6c8e1d9b3f52014")

(define reportname (N_ "Real Cost of Living & Lifestyle Creep (IPCA)"))
(define menuname (N_ "Real Cost of Living & Lifestyle Creep (IPCA)"))
(define menutip
  (N_ "IPCA-deflated expense tracking by category, lifestyle creep detector, and Essential vs Lifestyle vs Savings budget mix"))

(define optname-from-date (N_ "Start Date"))
(define optname-to-date (N_ "End Date"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))
(define optname-adjust-ipca (N_ "Adjust expenses for IPCA (Real)"))
(define optname-cmp-mode (N_ "Comparison Window"))
(define optname-creep-thr (N_ "Lifestyle Creep Threshold (% real)"))
(define optname-min-spend (N_ "Minimum Monthly Spend (Noise Floor)"))
(define optname-acct-depth (N_ "Account Depth"))
(define optname-inc-invest (N_ "Include Investment Income"))

(define optname-expense-accounts (N_ "Expense Accounts"))
(define optname-income-accounts (N_ "Income Accounts"))

(define pagename-budget (N_ "Budget Mix"))
(define optname-tgt-essential (N_ "Target Essential (%)"))
(define optname-tgt-lifestyle (N_ "Target Lifestyle (%)"))
(define optname-tgt-savings (N_ "Target Savings (%)"))
(define optname-bucket-overrides (N_ "Category Bucket Overrides JSON"))

(define optname-show-trend (N_ "Show Real vs Nominal Trend Chart"))
(define optname-show-mix (N_ "Show Budget Mix Chart"))
(define optname-show-table (N_ "Show Lifestyle Creep Table"))
(define optname-show-cat-inflation (N_ "Show Category Price & Inflation Analysis"))
(define optname-plot-width (N_ "Plot Width"))
(define optname-plot-height (N_ "Plot Height"))

(define *ipca-fetch-status* (make-hash-table))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Date & Classification Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (time64->ym-pair t64)
  (let ((bdt (gnc-localtime t64)))
    (cons (+ 1900 (tm:year bdt))
          (+ 1 (tm:mon bdt)))))

(define (add-ym-months y m delta)
  (let loop ((ny y) (nm (+ m delta)))
    (cond
     ((<= nm 0) (loop (- ny 1) (+ nm 12)))
     ((> nm 12) (loop (+ ny 1) (- nm 12)))
     (else (cons ny nm)))))

(define (ym-pair->str ym)
  (format #f "~4,'0d-~2,'0d" (car ym) (cdr ym)))

(define (days-in-month y m)
  (cond
   ((memv m '(1 3 5 7 8 10 12)) 31)
   ((memv m '(4 6 9 11)) 30)
   ((= m 2)
    (if (and (zero? (modulo y 4))
             (or (not (zero? (modulo y 100)))
                 (zero? (modulo y 400))))
        29 28))
   (else 30)))

(define (ym-end-iso ym)
  (format #f "~4,'0d-~2,'0d-~2,'0d"
          (car ym) (cdr ym) (days-in-month (car ym) (cdr ym))))

(define (build-ym-range start-ym end-ym)
  (let loop ((cur start-ym) (acc '()))
    (if (or (> (car cur) (car end-ym))
            (and (= (car cur) (car end-ym))
                 (> (cdr cur) (cdr end-ym))))
        (reverse acc)
        (loop (add-ym-months (car cur) (cdr cur) 1)
              (cons cur acc)))))

(define (acct-text-blob acc)
  (string-downcase
   (string-append (or (xaccAccountGetName acc) "")
                  " "
                  (or (gnc-account-get-full-name acc) ""))))

(define (blob-has-any? blob keywords)
  (any (lambda (kw) (string-contains blob kw)) keywords))

(define *payroll-tax-keywords*
  '("inss" "rpps" "cpss" "pss" "irrf" "irpf"
    "imposto de renda" "retido na fonte"))

(define *exclude-expense-keywords*
  (append *payroll-tax-keywords*
          '("corretagem" "emolumento" "custodia" "custódia"
            "brokerage" "brokage" "commission" "clearing")))

(define *lifestyle-keywords*
  '("restaurante" "restaurant" "dining" "ifood" "delivery" "lazer" "leisure"
    "entertain" "viag" "travel" "hotel" "turism" "vestuar" "vestuár" "roupa"
    "cloth" "shopping" "assinatura" "subscrip" "stream" "netflix" "spotify"
    "academia" "gym" "hobby" "hobbies" "presente" "gift" "estetica" "estética"
    "beleza" "beauty" "bar" "bebida" "eletron" "eletrôn" "games" "jogos"
    "cinema" "cultura" "pet" "cafe" "café"))

(define *essential-keywords*
  '("aluguel" "rent" "moradia" "housing" "condomin" "condomín" "iptu" "ipva"
    "energia" "luz" "electric" "agua" "água" "water" "gas" "gás" "internet"
    "telefon" "celular" "mercado" "supermerc" "grocer" "aliment" "food"
    "saude" "saúde" "health" "medic" "médic" "farmac" "farmác" "pharm"
    "plano de saude" "plano de saúde" "odonto" "hospital" "educac" "educaç"
    "escola" "school" "faculdade" "universid" "transport" "combust" "fuel"
    "uber" "estacion" "seguro" "insur" "manutenc" "manutenç" "utilit"
    "impost" "tax"))

(define (is-payroll-tax-account? acc)
  (blob-has-any? (acct-text-blob acc) *payroll-tax-keywords*))

(define (classify-expense-bucket acc)
  (let ((blob (acct-text-blob acc)))
    (cond
     ((blob-has-any? blob *exclude-expense-keywords*) "exclude")
     ((blob-has-any? blob *lifestyle-keywords*) "lifestyle")
     ((blob-has-any? blob *essential-keywords*) "essential")
     (else "essential"))))

(define (classify-income-kind acc)
  (let ((blob (acct-text-blob acc)))
    (cond
     ((blob-has-any? blob '("divid" "jcp" "juros" "interest" "rendiment" "provent"
                            "cupom" "coupon" "yield" "fii" "selic" "cdb" "lci" "lca"
                            "tesouro" "renda fixa" "ganho" "gain" "lucro" "profit"
                            "capital" "resgate" "venda" "acao" "ação" "acoes" "ações"
                            "etf" "bdr" "stock" "fund" "fundo" "previd" "pgbl" "vgbl"
                            "cripto" "crypto" "ouro" "gold" "cambial" "fx"
                            "invest" "corretora" "broker"))
      'investment)
     ((blob-has-any? blob '("reembolso" "reimburs" "estorno" "refund" "cashback"
                            "restitui" "devolu" "presente" "gift" "sale" "ajuste"
                            "adjust" "opening" "saldo inicial"))
      'non-recurring)
     (else 'active))))

(define (parse-overrides-json raw)
  (if (or (not (string? raw)) (string-null? (string-trim-both raw)))
      '()
      (catch #t
        (lambda ()
          (let ((parsed (json-string->scm raw)))
            (if (list? parsed) parsed '())))
        (lambda _ '()))))

(define (account-at-depth acc depth-opt root)
  (if (eq? depth-opt 'all)
      acc
      (let ((max-d (cond
                    ((eq? depth-opt '1) 1)
                    ((eq? depth-opt '2) 2)
                    ((eq? depth-opt '3) 3)
                    ((eq? depth-opt '4) 4)
                    (else 99))))
        (let loop ((cur acc))
          (let ((d (gnc-account-get-current-depth cur))
                (par (gnc-account-get-parent cur)))
            (if (or (<= d max-d) (not par) (null? par) (equal? par root))
                cur
                (loop par)))))))

(define (make-palette-color idx)
  (let ((colors #("#2563eb" "#dc2626" "#16a34a" "#d97706" "#7c3aed"
                  "#0891b2" "#db2777" "#4f46e5" "#65a30d" "#ea580c")))
    (vector-ref colors (modulo idx (vector-length colors)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Options
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (options-generator)
  (let ((options (gnc-new-optiondb)))
    ;; General tab
    (gnc:options-add-date-interval!
     options gnc:pagename-general optname-from-date optname-to-date "a")

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "b")

    (gnc:options-add-price-source!
     options gnc:pagename-general optname-price-source "c" 'pricedb-nearest)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-adjust-ipca "d"
      (N_ "Deflate historical expenses and income to end-date constant purchasing power using cached IPCA (BCB series 433).")
      #t)

    (gnc-register-multichoice-option options
      gnc:pagename-general optname-cmp-mode "e"
      (N_ "Windows compared to detect lifestyle creep.")
      "auto-12m-or-half"
      (list
       (vector 'auto-12m-or-half (G_ "Auto (Last 12M vs Prev 12M, or Halves)"))
       (vector 'last-12m-vs-prev-12m (G_ "Last 12M vs Previous 12M"))
       (vector 'first-half-vs-second-half (G_ "First Half vs Second Half"))))

    (gnc-register-number-range-option options
      gnc:pagename-general optname-creep-thr "f"
      (N_ "Minimum real (above-IPCA) growth percentage to flag a category as Lifestyle Creep.")
      10.0 1.0 100.0 1.0)

    (gnc-register-number-range-option options
      gnc:pagename-general optname-min-spend "g"
      (N_ "Minimum recent monthly real spend to trigger Creep / Watch / New alerts (filters tiny noise categories).")
      100.0 0.0 1E6 25.0)

    (gnc-register-multichoice-option options
      gnc:pagename-general optname-acct-depth "h"
      (N_ "Account tree depth used to group expense categories.")
      "all"
      (list
       (vector 'all (G_ "All (Leaf Accounts)"))
       (vector '1 (G_ "Level 1"))
       (vector '2 (G_ "Level 2"))
       (vector '3 (G_ "Level 3"))
       (vector '4 (G_ "Level 4"))))

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-inc-invest "i"
      (N_ "Include dividends, interest, and capital gains income when computing Net Income and Savings Rate.")
      #f)

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-expense-accounts "a"
      (N_ "Expense accounts analyzed for real cost of living and lifestyle creep.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-EXPENSE)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-EXPENSE))

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-income-accounts "b"
      (N_ "Income accounts used to compute net active income, budget mix shares, and savings rate.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-INCOME)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-INCOME))

    ;; Budget Mix tab
    (gnc-register-number-range-option options
      pagename-budget optname-tgt-essential "a"
      (N_ "Target share of net income for Essential expenses (%).")
      50.0 0.0 100.0 1.0)

    (gnc-register-number-range-option options
      pagename-budget optname-tgt-lifestyle "b"
      (N_ "Target share of net income for Lifestyle / discretionary expenses (%).")
      30.0 0.0 100.0 1.0)

    (gnc-register-number-range-option options
      pagename-budget optname-tgt-savings "c"
      (N_ "Target share of net income saved / invested (%).")
      20.0 0.0 100.0 1.0)

    (gnc-register-string-option options
      pagename-budget optname-bucket-overrides "d"
      (N_ "Persisted JSON overrides mapping expense category full names to essential, lifestyle, or exclude.")
      "")

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-trend "a"
      (N_ "Show interactive Real vs Nominal monthly expense trend chart.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-mix "b"
      (N_ "Show Essential vs Lifestyle vs Savings budget mix chart and summary.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-table "c"
      (N_ "Show sortable Lifestyle Creep category table with live bucket reclassification.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-cat-inflation "d"
      (N_ "Show per-category cost over time with frequency-adjusted average purchase price and implicit inflation analysis.")
      #t)

    (gnc:options-add-plot-size!
     options gnc:pagename-display optname-plot-width optname-plot-height "e"
     (cons 'percent 100.0) (cons 'pixels 360.0))

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Interactive HTML + Chart.js Widget
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (make-rcl-widget wid payload report-currency width-css chart-px
                         show-trend? show-mix? show-table? show-cat-infl?)
  (let* ((json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (analysis (assoc-ref payload 'analysis))
         (has-ipca? (assoc-ref analysis 'hasIpca))
         (def-real? (assoc-ref payload 'defaultRealMode))
         (js-script
          (string-append
           "(function() {\n"
           "var realCostOfLivingData = " json-str ";\n"
           "// END_REAL_COST_OF_LIVING_DATA\n"
           "var D = realCostOfLivingData;\n"
           "var wid = '" wid "';\n"
           "var A = D.analysis || {};\n"
           "var isReal = !!D.defaultRealMode && !!A.hasIpca;\n"
           "var trendMode = 'total';\n"
           "var mixMode = 'pct';\n"
           "var catFilter = 'all';\n"
           "var selectedCat = '__basket__';\n"
           "var catMode = 'index';\n"
           "var creepThr = Number(A.creepThresholdPct) || 10.0;\n"
           "var minSpend = Number(A.minMonthlySpend) || 100.0;\n"
           "var buckets = {};\n"
           "var baseBuckets = {};\n"
           "(A.categories || []).forEach(function(c) {\n"
           "  buckets[c.name] = c.bucket || 'essential';\n"
           "  baseBuckets[c.name] = c.defaultBucket || c.bucket || 'essential';\n"
           "});\n"
           "var trendChart = null;\n"
           "var mixChart = null;\n"
           "var catChart = null;\n"
           "var saveTimer = null;\n"
           "function el(id) { return document.getElementById(wid + '-' + id); }\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var av = Math.abs(Number(v) || 0);\n"
           "  if (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function') {\n"
           "    try { return sign + av.toLocaleString(undefined, { style:'currency', currency:D.currencyIso }); } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + av.toFixed(2);\n"
           "}\n"
           "function fmtPct(v, signed) {\n"
           "  var n = Number(v) || 0;\n"
           "  var p = (signed && n > 0.005) ? '+' : '';\n"
           "  return p + n.toFixed(1) + '%';\n"
           "}\n"
           "function escHtml(s) {\n"
           "  return String(s === null || s === undefined ? '' : s)\n"
           "    .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/\"/g, '&quot;');\n"
           "}\n"
           "function cleanNumArr(arr) {\n"
           "  return (arr || []).map(function(v) {\n"
           "    return (typeof v === 'number' && isFinite(v)) ? v : null;\n"
           "  });\n"
           "}\n"
           "function smooth3m(arr) {\n"
           "  var out = [];\n"
           "  for (var i = 0; i < arr.length; i++) {\n"
           "    var s = 0, cnt = 0;\n"
           "    for (var j = Math.max(0, i - 2); j <= i; j++) {\n"
           "      var v = arr[j];\n"
           "      if (typeof v === 'number' && isFinite(v)) { s += v; cnt++; }\n"
           "    }\n"
           "    out.push(cnt > 0 ? s / cnt : null);\n"
           "  }\n"
           "  return out;\n"
           "}\n"
           "function winMean(arr, i0, i1) {\n"
           "  var len = i1 - i0;\n"
           "  if (len <= 0) return 0;\n"
           "  var s = 0; for (var i = i0; i < i1; i++) s += Number(arr[i]) || 0;\n"
           "  return s / len;\n"
           "}\n"
           "function mixShares(ess, life, inc) {\n"
           "  var tot = ess + life, sav = Math.max(0, inc - tot);\n"
           "  var denom = inc > 1e-6 ? Math.max(inc, tot) : tot;\n"
           "  if (denom <= 1e-6) return [0, 0, 0];\n"
           "  return [100 * ess / denom, 100 * life / denom, 100 * sav / denom];\n"
           "}\n"
           "function syncOverrides() {\n"
           "  if (typeof D.reportId !== 'number') return;\n"
           "  if (!window.webkit || !window.webkit.messageHandlers || !window.webkit.messageHandlers.gncReportOption) return;\n"
           "  var ovr = {};\n"
           "  Object.keys(buckets).forEach(function(nm) {\n"
           "    if (buckets[nm] !== baseBuckets[nm]) ovr[nm] = buckets[nm];\n"
           "  });\n"
           "  var ovrStr = JSON.stringify(ovr);\n"
           "  if (saveTimer) clearTimeout(saveTimer);\n"
           "  saveTimer = setTimeout(function() {\n"
           "    window.webkit.messageHandlers.gncReportOption.postMessage(JSON.stringify({\n"
           "      reportId: D.reportId,\n"
           "      updates: [\n"
           "        { section: D.optSectionBudget, name: D.optOverridesName, value: ovrStr },\n"
           "        { section: D.optSectionGeneral, name: D.optCreepThrName, value: creepThr }\n"
           "      ]\n"
           "    }));\n"
           "  }, 350);\n"
           "}\n"
           "function recalc() {\n"
           "  var N = Number(A.periodCount) || 0;\n"
           "  var fMid = A.ipcaFactors || [];\n"
           "  var bIdx = A.baseWindowIndices || [0, N];\n"
           "  var rIdx = A.recentWindowIndices || [0, N];\n"
           "  var b0 = bIdx[0], b1 = bIdx[1], r0 = rIdx[0], r1 = rIdx[1];\n"
           "  var totNom = new Array(N).fill(0), totReal = new Array(N).fill(0);\n"
           "  var essNom = new Array(N).fill(0), essReal = new Array(N).fill(0);\n"
           "  var lifeNom = new Array(N).fill(0), lifeReal = new Array(N).fill(0);\n"
           "  var incNom = (A.incomeNomByPeriod || []).slice(), incReal = (A.incomeRealByPeriod || []).slice();\n"
           "  var cats = (A.categories || []).map(function(c) {\n"
           "    var bkt = buckets[c.name] || c.bucket || 'essential';\n"
           "    var cn = c.nominalByPeriod || [], cr = c.realByPeriod || [];\n"
           "    if (bkt !== 'exclude') {\n"
           "      for (var k = 0; k < N; k++) {\n"
           "        var nv = Number(cn[k]) || 0, rv = Number(cr[k]) || 0;\n"
           "        totNom[k] += nv; totReal[k] += rv;\n"
           "        if (bkt === 'lifestyle') { lifeNom[k] += nv; lifeReal[k] += rv; }\n"
           "        else { essNom[k] += nv; essReal[k] += rv; }\n"
           "      }\n"
           "    }\n"
           "    var bNom = winMean(cn, b0, b1), rNom = winMean(cn, r0, r1);\n"
           "    var bReal = winMean(cr, b0, b1), rReal = winMean(cr, r0, r1);\n"
           "    var nChg = bNom > 1e-6 ? 100 * (rNom / bNom - 1) : (rNom > 1e-6 ? 100 : 0);\n"
           "    var rChg = bReal > 1e-6 ? 100 * (rReal / bReal - 1) : (rReal > 1e-6 ? 100 : 0);\n"
           "    var dMo = rReal - bReal, dYr = 12 * dMo;\n"
           "    var st = 'stable';\n"
           "    if (bkt === 'exclude') st = 'excluded';\n"
           "    else if (bReal <= 1e-6 && rReal >= minSpend) st = 'new';\n"
           "    else if (rChg >= creepThr && rReal >= minSpend && dMo > 0) st = 'creep';\n"
           "    else if (rChg >= 0.5 * creepThr && rReal >= minSpend && dMo > 0) st = 'watch';\n"
           "    else if (rChg <= -5.0) st = 'down';\n"
           "    var txArr = c.txCountByPeriod || [];\n"
           "    var pNomArr = c.purchaseNomByPeriod || [];\n"
           "    var pRealArr = c.purchaseRealByPeriod || [];\n"
           "    var avgTNom = c.avgTicketNomByPeriod || [];\n"
           "    var avgTReal = c.avgTicketRealByPeriod || [];\n"
           "    var tidxNom = c.ticketIndexNomByPeriod || [];\n"
           "    var bTxTot = Number(c.baseTxTotal) || 0;\n"
           "    var rTxTot = Number(c.recentTxTotal) || 0;\n"
           "    var bTxMo = Number(c.baseTxPerMonth) || 0;\n"
           "    var rTxMo = Number(c.recentTxPerMonth) || 0;\n"
           "    var freqChg = Number(c.freqChangePct) || 0;\n"
           "    var bTNom = Number(c.baseTicketNom) || 0;\n"
           "    var rTNom = Number(c.recentTicketNom) || 0;\n"
           "    var bTReal = Number(c.baseTicketReal) || 0;\n"
           "    var rTReal = Number(c.recentTicketReal) || 0;\n"
           "    var tNomInf = Number(c.ticketNomInflationPct) || 0;\n"
           "    var tRealInf = Number(c.ticketRealInflationPct) || 0;\n"
           "    var tVsIpca = Number(c.ticketVsIpcaPp) || 0;\n"
           "    var bMedNom = Number(c.baseMedianTicketNom) || 0;\n"
           "    var rMedNom = Number(c.recentMedianTicketNom) || 0;\n"
           "    var medNomInf = Number(c.medianTicketNomInflationPct) || 0;\n"
           "    var bMedReal = Number(c.baseMedianTicketReal) || 0;\n"
           "    var rMedReal = Number(c.recentMedianTicketReal) || 0;\n"
           "    var medRealChg = Number(c.medianTicketRealChangePct) || 0;\n"
           "    var drv = 'stable';\n"
           "    if (bkt === 'exclude') drv = 'excluded';\n"
           "    else if (bTxTot === 0 && rTxTot > 0) drv = 'new';\n"
           "    else if (tRealInf >= 5.0 && freqChg >= 5.0) drv = 'both';\n"
           "    else if (tRealInf >= 5.0 && tRealInf > freqChg) drv = 'price';\n"
           "    else if (freqChg >= 5.0 && freqChg >= tRealInf) drv = 'volume';\n"
           "    else if (tRealInf <= -5.0 && tRealInf < freqChg) drv = 'lower-price';\n"
           "    else if (freqChg <= -5.0) drv = 'lower-volume';\n"
           "    return {\n"
           "      name: c.name, bucket: bkt, nominalByPeriod: cn, realByPeriod: cr,\n"
           "      txCountByPeriod: txArr, purchaseNomByPeriod: pNomArr, purchaseRealByPeriod: pRealArr,\n"
           "      avgTicketNomByPeriod: avgTNom, avgTicketRealByPeriod: avgTReal, ticketIndexNomByPeriod: tidxNom,\n"
           "      baseNomAvg: bNom, recentNomAvg: rNom, baseRealAvg: bReal, recentRealAvg: rReal,\n"
           "      nomChangePct: nChg, realChangePct: rChg, realDeltaMonthly: dMo, realDeltaAnnual: dYr,\n"
           "      baseTxTotal: bTxTot, recentTxTotal: rTxTot, baseTxPerMonth: bTxMo, recentTxPerMonth: rTxMo,\n"
           "      freqChangePct: freqChg, baseTicketNom: bTNom, recentTicketNom: rTNom,\n"
           "      baseTicketReal: bTReal, recentTicketReal: rTReal,\n"
           "      ticketNomInflationPct: tNomInf, ticketRealInflationPct: tRealInf, ticketVsIpcaPp: tVsIpca,\n"
           "      baseMedianTicketNom: bMedNom, recentMedianTicketNom: rMedNom, medianTicketNomInflationPct: medNomInf,\n"
           "      baseMedianTicketReal: bMedReal, recentMedianTicketReal: rMedReal, medianTicketRealChangePct: medRealChg,\n"
           "      primaryDriver: drv, creepStatus: st, sharePct: 0\n"
           "    };\n"
           "  });\n"
           "  var baseNom = winMean(totNom, b0, b1), recNom = winMean(totNom, r0, r1);\n"
           "  var baseReal = winMean(totReal, b0, b1), recReal = winMean(totReal, r0, r1);\n"
           "  var totNomChg = baseNom > 1e-6 ? 100 * (recNom / baseNom - 1) : (recNom > 1e-6 ? 100 : 0);\n"
           "  var totRealChg = baseReal > 1e-6 ? 100 * (recReal / baseReal - 1) : (recReal > 1e-6 ? 100 : 0);\n"
           "  var baseIncR = winMean(incReal, b0, b1), recIncR = winMean(incReal, r0, r1);\n"
           "  var baseEssR = winMean(essReal, b0, b1), recEssR = winMean(essReal, r0, r1);\n"
           "  var baseLifeR = winMean(lifeReal, b0, b1), recLifeR = winMean(lifeReal, r0, r1);\n"
           "  var baseSavR = baseIncR - baseReal, recSavR = recIncR - recReal;\n"
           "  var baseSr = baseIncR > 1e-6 ? 100 * baseSavR / baseIncR : 0;\n"
           "  var recSr = recIncR > 1e-6 ? 100 * recSavR / recIncR : 0;\n"
           "  var baseMix = mixShares(baseEssR, baseLifeR, baseIncR);\n"
           "  var recMix = mixShares(recEssR, recLifeR, recIncR);\n"
           "  var rollReal = new Array(N).fill(0), rollNom = new Array(N).fill(0);\n"
           "  var savNom = new Array(N).fill(0), savReal = new Array(N).fill(0);\n"
           "  var essSh = new Array(N).fill(0), lifeSh = new Array(N).fill(0), savSh = new Array(N).fill(0);\n"
           "  for (var k = 0; k < N; k++) {\n"
           "    savNom[k] = (Number(incNom[k]) || 0) - totNom[k];\n"
           "    savReal[k] = (Number(incReal[k]) || 0) - totReal[k];\n"
           "    var w0 = Math.max(0, k - 11), wLen = k - w0 + 1, sr = 0, sn = 0;\n"
           "    for (var j = w0; j <= k; j++) { sr += totReal[j]; sn += totNom[j]; }\n"
           "    rollReal[k] = sr / wLen; rollNom[k] = sn / wLen;\n"
           "    var ms = mixShares(isReal ? essReal[k] : essNom[k], isReal ? lifeReal[k] : lifeNom[k], isReal ? (Number(incReal[k]) || 0) : (Number(incNom[k]) || 0));\n"
           "    essSh[k] = ms[0]; lifeSh[k] = ms[1]; savSh[k] = ms[2];\n"
           "  }\n"
           "  cats.forEach(function(c) {\n"
           "    c.sharePct = (c.bucket !== 'exclude' && recReal > 1e-6) ? 100 * c.recentRealAvg / recReal : 0;\n"
           "  });\n"
           "  cats.sort(function(a, b) {\n"
           "    var ea = (a.bucket === 'exclude'), eb = (b.bucket === 'exclude');\n"
           "    if (ea !== eb) return ea ? 1 : -1;\n"
           "    if (Math.abs(a.realDeltaMonthly - b.realDeltaMonthly) > 1e-6) return b.realDeltaMonthly - a.realDeltaMonthly;\n"
           "    return b.recentRealAvg - a.recentRealAvg;\n"
           "  });\n"
           "  var creepCnt = 0, watchCnt = 0, creepAnn = 0;\n"
           "  cats.forEach(function(c) {\n"
           "    if (c.creepStatus === 'creep' || c.creepStatus === 'new') { creepCnt++; creepAnn += Math.max(0, c.realDeltaAnnual); }\n"
           "    else if (c.creepStatus === 'watch') watchCnt++;\n"
           "  });\n"
           "  var wIpca = Number(A.windowIpcaPct) || 0;\n"
           "  var bElig = cats.filter(function(c) {\n"
           "    return c.bucket !== 'exclude' && c.baseTxTotal > 0 && c.recentTxTotal > 0 && c.baseTicketNom > 1e-6 && c.baseRealAvg > 1e-6;\n"
           "  });\n"
           "  var bWSum = 0, bNomNum = 0, bRealNum = 0;\n"
           "  bElig.forEach(function(c) {\n"
           "    bWSum += c.baseRealAvg;\n"
           "    bNomNum += c.baseRealAvg * (c.recentTicketNom / c.baseTicketNom);\n"
           "    bRealNum += c.baseRealAvg * (c.recentTicketReal / Math.max(1e-12, c.baseTicketReal));\n"
           "  });\n"
           "  var basketPriceInf = bWSum > 1e-6 ? 100 * (bNomNum / bWSum - 1) : totNomChg;\n"
           "  var basketRealPriceInf = bWSum > 1e-6 ? 100 * (bRealNum / bWSum - 1) : totRealChg;\n"
           "  var basketPriceVsIpca = basketPriceInf - wIpca;\n"
           "  var ipcaIdx = (A.ipcaIndexByPeriod && A.ipcaIndexByPeriod.length === N) ? cleanNumArr(A.ipcaIndexByPeriod) : new Array(N).fill(100.0);\n"
           "  var basketPriceIdx = new Array(N).fill(100.0);\n"
           "  if (N > 0 && bWSum > 1e-6) {\n"
           "    var lastTicks = bElig.map(function(c) { return c.baseTicketNom; });\n"
           "    var rawIdx = new Array(N).fill(1.0);\n"
           "    for (var k = 0; k < N; k++) {\n"
           "      var sw = 0;\n"
           "      for (var bi = 0; bi < bElig.length; bi++) {\n"
           "        var tv = bElig[bi].avgTicketNomByPeriod[k];\n"
           "        if (typeof tv === 'number' && isFinite(tv) && tv > 1e-6) lastTicks[bi] = tv;\n"
           "        sw += bElig[bi].baseRealAvg * (lastTicks[bi] / bElig[bi].baseTicketNom);\n"
           "      }\n"
           "      rawIdx[k] = sw / bWSum;\n"
           "    }\n"
           "    var r0Val = Math.max(1e-12, rawIdx[0]);\n"
           "    for (var k = 0; k < N; k++) basketPriceIdx[k] = 100.0 * (rawIdx[k] / r0Val);\n"
           "  }\n"
           "  return {\n"
           "    totNom: totNom, totReal: totReal, essNom: essNom, essReal: essReal,\n"
           "    lifeNom: lifeNom, lifeReal: lifeReal, incNom: incNom, incReal: incReal,\n"
           "    savNom: savNom, savReal: savReal, rollReal: rollReal, rollNom: rollNom,\n"
           "    essSh: essSh, lifeSh: lifeSh, savSh: savSh, cats: cats,\n"
           "    baseNom: baseNom, recNom: recNom, baseReal: baseReal, recReal: recReal,\n"
           "    totNomChg: totNomChg, totRealChg: totRealChg,\n"
           "    baseSr: baseSr, recSr: recSr, srDelta: recSr - baseSr,\n"
           "    baseMix: baseMix, recMix: recMix,\n"
           "    baseEssR: baseEssR, recEssR: recEssR, baseLifeR: baseLifeR, recLifeR: recLifeR,\n"
           "    baseSavR: baseSavR, recSavR: recSavR, baseIncR: baseIncR, recIncR: recIncR,\n"
           "    creepCnt: creepCnt, watchCnt: watchCnt, creepAnn: creepAnn,\n"
           "    wIpca: wIpca, persVsIpca: totNomChg - wIpca,\n"
           "    ipcaIdx: ipcaIdx, basketPriceIdx: basketPriceIdx,\n"
           "    basketPriceInf: basketPriceInf, basketRealPriceInf: basketRealPriceInf,\n"
           "    basketPriceVsIpca: basketPriceVsIpca\n"
           "  };\n"
           "}\n"
           "function badgeForStatus(st) {\n"
           "  if (st === 'creep') return \"<span class='rcl-badge rcl-b-creep'>Creep</span>\";\n"
           "  if (st === 'new') return \"<span class='rcl-badge rcl-b-creep'>New</span>\";\n"
           "  if (st === 'watch') return \"<span class='rcl-badge rcl-b-watch'>Watch</span>\";\n"
           "  if (st === 'down') return \"<span class='rcl-badge rcl-b-down'>Down</span>\";\n"
           "  if (st === 'excluded') return \"<span class='rcl-badge rcl-b-excl'>Excluded</span>\";\n"
           "  return \"<span class='rcl-badge rcl-b-ok'>Stable</span>\";\n"
           "}\n"
           "function badgeForDriver(d) {\n"
           "  if (d === 'price') return \"<span class='rcl-badge rcl-b-price'>Price</span>\";\n"
           "  if (d === 'volume') return \"<span class='rcl-badge rcl-b-vol'>Frequency</span>\";\n"
           "  if (d === 'both') return \"<span class='rcl-badge rcl-b-both'>Price+Freq</span>\";\n"
           "  if (d === 'lower-price') return \"<span class='rcl-badge rcl-b-down'>Lower Price</span>\";\n"
           "  if (d === 'lower-volume') return \"<span class='rcl-badge rcl-b-down'>Lower Freq</span>\";\n"
           "  if (d === 'new') return \"<span class='rcl-badge rcl-b-watch'>New</span>\";\n"
           "  if (d === 'excluded') return \"<span class='rcl-badge rcl-b-excl'>Excluded</span>\";\n"
           "  return \"<span class='rcl-badge rcl-b-ok'>Stable</span>\";\n"
           "}\n"
           "function renderKpis(S) {\n"
           "  var lblMode = isReal ? 'Real (IPCA)' : 'Nominal';\n"
           "  if (el('kpi-col')) {\n"
           "    el('kpi-col-lbl').textContent = 'Monthly Cost (' + lblMode + ')';\n"
           "    el('kpi-col').textContent = fmtCur(isReal ? S.recReal : S.recNom);\n"
           "    el('kpi-col-sub').textContent = fmtPct(isReal ? S.totRealChg : S.totNomChg, true) + ' vs base (' + fmtCur(isReal ? S.recReal - S.baseReal : S.recNom - S.baseNom) + '/mo)';\n"
           "    el('kpi-inf').textContent = fmtPct(S.basketPriceInf, true);\n"
           "    el('kpi-inf-sub').textContent = 'IPCA: ' + fmtPct(S.wIpca, true) + ' | vs IPCA: ' + (S.basketPriceVsIpca > 0 ? '+' : '') + S.basketPriceVsIpca.toFixed(1) + ' pp | Spend: ' + fmtPct(S.totNomChg, true);\n"
           "    el('kpi-creep').textContent = S.creepCnt + ' alert' + (S.creepCnt === 1 ? '' : 's') + (S.watchCnt ? ' (+' + S.watchCnt + ' watch)' : '');\n"
           "    el('kpi-creep-sub').textContent = 'Annualized creep: ' + fmtCur(S.creepAnn) + '/yr';\n"
           "    el('kpi-mix').textContent = S.recMix[0].toFixed(0) + '% / ' + S.recMix[1].toFixed(0) + '% / ' + S.recMix[2].toFixed(0) + '%';\n"
           "    el('kpi-mix-sub').textContent = 'Target: ' + Number(A.targetEssentialPct || 50).toFixed(0) + ' / ' + Number(A.targetLifestylePct || 30).toFixed(0) + ' / ' + Number(A.targetSavingsPct || 20).toFixed(0) + '%';\n"
           "    el('kpi-sr').textContent = fmtPct(S.recSr, false);\n"
           "    el('kpi-sr-sub').textContent = (S.srDelta > 0.005 ? '+' : '') + S.srDelta.toFixed(1) + ' pp vs base (' + fmtPct(S.baseSr, false) + ')';\n"
           "  }\n"
           "}\n"
           "function renderTrendChart(S) {\n"
           "  var canvas = el('trend-canvas');\n"
           "  if (!canvas || typeof Chart === 'undefined') return;\n"
           "  var labels = A.periodLabels || [];\n"
           "  var ds = [], stacked = false;\n"
           "  if (trendMode === 'total') {\n"
           "    ds.push({ type:'bar', label:'Monthly Real (IPCA)', backgroundColor:'rgba(37,99,235,0.55)', borderColor:'#2563eb', borderWidth:1, data: S.totReal });\n"
           "    if (A.hasIpca) ds.push({ type:'line', label:'Monthly Nominal', borderColor:'#94a3b8', borderDash:[5,4], fill:false, pointRadius:2, data: S.totNom });\n"
           "    ds.push({ type:'line', label:'12M Rolling Avg (' + (isReal ? 'Real' : 'Nominal') + ')', borderColor:'#dc2626', fill:false, lineTension:0.2, pointRadius:2, data: isReal ? S.rollReal : S.rollNom });\n"
           "  } else {\n"
           "    stacked = true;\n"
           "    var palette = ['#2563eb','#dc2626','#16a34a','#d97706','#7c3aed','#0891b2','#db2777','#4f46e5'];\n"
           "    var active = S.cats.filter(function(c) { return c.bucket !== 'exclude'; })\n"
           "      .sort(function(a, b) { return b.recentRealAvg - a.recentRealAvg; });\n"
           "    var top = active.slice(0, 7);\n"
           "    top.forEach(function(c, i) {\n"
           "      ds.push({ label: c.name, backgroundColor: palette[i % palette.length], data: isReal ? c.realByPeriod : c.nominalByPeriod });\n"
           "    });\n"
           "    if (active.length > 7) {\n"
           "      var N = labels.length, oth = new Array(N).fill(0);\n"
           "      active.slice(7).forEach(function(c) {\n"
           "        var src = isReal ? c.realByPeriod : c.nominalByPeriod;\n"
           "        for (var k = 0; k < N; k++) oth[k] += Number(src[k]) || 0;\n"
           "      });\n"
           "      ds.push({ label:'Other Categories', backgroundColor:'#94a3b8', data: oth });\n"
           "    }\n"
           "  }\n"
           "  if (trendChart) { trendChart.destroy(); trendChart = null; }\n"
           "  trendChart = new Chart(canvas.getContext('2d'), {\n"
           "    type: 'bar',\n"
           "    data: { labels: labels, datasets: ds },\n"
           "    options: {\n"
           "      responsive: true, maintainAspectRatio: false,\n"
           "      scales: {\n"
           "        xAxes: [{ stacked: stacked }],\n"
           "        yAxes: [{ stacked: stacked, ticks: { beginAtZero: true } }]\n"
           "      },\n"
           "      tooltips: { mode:'index', intersect:false }\n"
           "    }\n"
           "  });\n"
           "}\n"
           "function renderMixChart(S) {\n"
           "  var canvas = el('mix-canvas');\n"
           "  if (canvas && typeof Chart !== 'undefined') {\n"
           "    var labels = A.periodLabels || [];\n"
           "    var ds = mixMode === 'pct' ? [\n"
           "      { label:'Essential (%)', backgroundColor:'#2563eb', data: S.essSh },\n"
           "      { label:'Lifestyle (%)', backgroundColor:'#f59e0b', data: S.lifeSh },\n"
           "      { label:'Savings (%)', backgroundColor:'#16a34a', data: S.savSh }\n"
           "    ] : [\n"
           "      { label:'Essential', backgroundColor:'#2563eb', data: isReal ? S.essReal : S.essNom },\n"
           "      { label:'Lifestyle', backgroundColor:'#f59e0b', data: isReal ? S.lifeReal : S.lifeNom },\n"
           "      { label:'Savings', backgroundColor:'#16a34a', data: (isReal ? S.savReal : S.savNom).map(function(v) { return Math.max(0, v); }) }\n"
           "    ];\n"
           "    if (mixChart) { mixChart.destroy(); mixChart = null; }\n"
           "    mixChart = new Chart(canvas.getContext('2d'), {\n"
           "      type: 'bar',\n"
           "      data: { labels: labels, datasets: ds },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false,\n"
           "        scales: {\n"
           "          xAxes: [{ stacked: true }],\n"
           "          yAxes: [{ stacked: true, ticks: mixMode === 'pct' ? { beginAtZero: true, max: 100 } : { beginAtZero: true } }]\n"
           "        },\n"
           "        tooltips: { mode:'index', intersect:false }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "  var mw = el('mix-table-wrap');\n"
           "  if (mw) {\n"
           "    var tE = Number(A.targetEssentialPct) || 50, tL = Number(A.targetLifestylePct) || 30, tS = Number(A.targetSavingsPct) || 20;\n"
           "    mw.innerHTML = \"<table class='rcl-tbl'><thead><tr><th>Bucket</th><th class='rcl-num'>Base Avg (Real/mo)</th><th class='rcl-num'>Recent Avg (Real/mo)</th><th class='rcl-num'>Base %</th><th class='rcl-num'>Recent %</th><th class='rcl-num'>Target %</th><th class='rcl-num'>Gap (pp)</th></tr></thead><tbody>\" +\n"
           "      \"<tr><td><b>Essential</b></td><td class='rcl-num'>\" + fmtCur(S.baseEssR) + \"</td><td class='rcl-num'>\" + fmtCur(S.recEssR) + \"</td><td class='rcl-num'>\" + S.baseMix[0].toFixed(1) + \"%</td><td class='rcl-num'><b>\" + S.recMix[0].toFixed(1) + \"%</b></td><td class='rcl-num'>\" + tE.toFixed(1) + \"%</td><td class='rcl-num'>\" + (S.recMix[0] - tE > 0 ? '+' : '') + (S.recMix[0] - tE).toFixed(1) + \" pp</td></tr>\" +\n"
           "      \"<tr><td><b>Lifestyle</b></td><td class='rcl-num'>\" + fmtCur(S.baseLifeR) + \"</td><td class='rcl-num'>\" + fmtCur(S.recLifeR) + \"</td><td class='rcl-num'>\" + S.baseMix[1].toFixed(1) + \"%</td><td class='rcl-num'><b>\" + S.recMix[1].toFixed(1) + \"%</b></td><td class='rcl-num'>\" + tL.toFixed(1) + \"%</td><td class='rcl-num'>\" + (S.recMix[1] - tL > 0 ? '+' : '') + (S.recMix[1] - tL).toFixed(1) + \" pp</td></tr>\" +\n"
           "      \"<tr><td><b>Savings</b></td><td class='rcl-num'>\" + fmtCur(S.baseSavR) + \"</td><td class='rcl-num'>\" + fmtCur(S.recSavR) + \"</td><td class='rcl-num'>\" + S.baseMix[2].toFixed(1) + \"%</td><td class='rcl-num'><b>\" + S.recMix[2].toFixed(1) + \"%</b></td><td class='rcl-num'>\" + tS.toFixed(1) + \"%</td><td class='rcl-num'>\" + (S.recMix[2] - tS > 0 ? '+' : '') + (S.recMix[2] - tS).toFixed(1) + \" pp</td></tr>\" +\n"
           "      \"</tbody></table>\";\n"
           "  }\n"
           "}\n"
           "function renderTable(S) {\n"
           "  var tw = el('creep-wrap');\n"
           "  if (!tw) return;\n"
           "  var rows = S.cats.filter(function(c) {\n"
           "    if (catFilter === 'alerts') return (c.creepStatus === 'creep' || c.creepStatus === 'new' || c.creepStatus === 'watch');\n"
           "    if (catFilter === 'essential') return c.bucket === 'essential';\n"
           "    if (catFilter === 'lifestyle') return c.bucket === 'lifestyle';\n"
           "    return true;\n"
           "  });\n"
           "  var h = \"<table class='rcl-tbl'><thead><tr><th>Category</th><th>Bucket</th>\" +\n"
           "    \"<th class='rcl-num'>Base (Real/mo)</th><th class='rcl-num'>Recent (Real/mo)</th>\" +\n"
           "    \"<th class='rcl-num'>Nominal Δ%</th><th class='rcl-num'>Real Δ% (vs IPCA)</th>\" +\n"
           "    \"<th class='rcl-num'>Monthly Δ (Real)</th><th class='rcl-num'>Annual Impact</th>\" +\n"
           "    \"<th class='rcl-num'>Share %</th><th>Status</th></tr></thead><tbody>\";\n"
           "  if (!rows.length) {\n"
           "    h += \"<tr><td colspan='10' class='rcl-muted' style='text-align:center;padding:12px;'>No categories match the current filter.</td></tr>\";\n"
           "  } else {\n"
           "    rows.forEach(function(c) {\n"
           "      var sel = \"<select class='rcl-bkt-sel' data-cat='\" + escHtml(c.name) + \"'>\" +\n"
           "        \"<option value='essential'\" + (c.bucket === 'essential' ? ' selected' : '') + \">Essential</option>\" +\n"
           "        \"<option value='lifestyle'\" + (c.bucket === 'lifestyle' ? ' selected' : '') + \">Lifestyle</option>\" +\n"
           "        \"<option value='exclude'\" + (c.bucket === 'exclude' ? ' selected' : '') + \">Exclude</option></select>\";\n"
           "      var cls = (c.creepStatus === 'creep' || c.creepStatus === 'new') ? 'rcl-row-creep' : (c.bucket === 'exclude' ? 'rcl-row-excl' : '');\n"
           "      h += \"<tr class='\" + cls + \"'><td><a href='#' class='rcl-cat-link' data-cat-pick='\" + escHtml(c.name) + \"'>\" + escHtml(c.name) + \"</a></td><td>\" + sel + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtCur(c.baseRealAvg) + \"</td>\" +\n"
           "        \"<td class='rcl-num rcl-bold'>\" + fmtCur(c.recentRealAvg) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtPct(c.nomChangePct, true) + \"</td>\" +\n"
           "        \"<td class='rcl-num rcl-bold'>\" + fmtPct(c.realChangePct, true) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtCur(c.realDeltaMonthly) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtCur(c.realDeltaAnnual) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + c.sharePct.toFixed(1) + \"%</td>\" +\n"
           "        \"<td>\" + badgeForStatus(c.creepStatus) + \"</td></tr>\";\n"
           "    });\n"
           "  }\n"
           "  h += \"</tbody></table>\";\n"
           "  tw.innerHTML = h;\n"
           "  var sels = tw.querySelectorAll('.rcl-bkt-sel');\n"
           "  for (var i = 0; i < sels.length; i++) {\n"
           "    sels[i].onchange = function() {\n"
           "      buckets[this.getAttribute('data-cat')] = this.value;\n"
           "      renderAll(); syncOverrides();\n"
           "    };\n"
           "  }\n"
           "  var links = tw.querySelectorAll('.rcl-cat-link');\n"
           "  for (var i = 0; i < links.length; i++) {\n"
           "    links[i].onclick = function(ev) {\n"
           "      ev.preventDefault();\n"
           "      selectedCat = this.getAttribute('data-cat-pick');\n"
           "      if (el('cat-sel')) el('cat-sel').value = selectedCat;\n"
           "      renderCatSection(recalc());\n"
           "      var cc = el('cat-canvas'); if (cc && cc.scrollIntoView) cc.scrollIntoView({ behavior:'smooth', block:'center' });\n"
           "    };\n"
           "  }\n"
           "}\n"
           "function populateCatSelect(S) {\n"
           "  var sel = el('cat-sel');\n"
           "  if (!sel) return;\n"
           "  var h = \"<option value='__basket__'\" + (selectedCat === '__basket__' ? ' selected' : '') + \">Personal Basket Price Index (Laspeyres)</option>\";\n"
           "  var sorted = S.cats.slice().sort(function(a, b) {\n"
           "    var ea = (a.bucket === 'exclude'), eb = (b.bucket === 'exclude');\n"
           "    if (ea !== eb) return ea ? 1 : -1;\n"
           "    return b.recentRealAvg - a.recentRealAvg;\n"
           "  });\n"
           "  var found = (selectedCat === '__basket__');\n"
           "  sorted.forEach(function(c) {\n"
           "    if (c.name === selectedCat) found = true;\n"
           "    h += \"<option value='\" + escHtml(c.name) + \"'\" + (c.name === selectedCat ? ' selected' : '') + \">\" + escHtml(c.name) + \"</option>\";\n"
           "  });\n"
           "  if (!found) { selectedCat = '__basket__'; }\n"
           "  sel.innerHTML = h;\n"
           "  sel.value = selectedCat;\n"
           "}\n"
           "function renderCatSection(S) {\n"
           "  var canvas = el('cat-canvas');\n"
           "  var labels = A.periodLabels || [];\n"
           "  var cat = null;\n"
           "  if (selectedCat !== '__basket__') {\n"
           "    for (var i = 0; i < S.cats.length; i++) { if (S.cats[i].name === selectedCat) { cat = S.cats[i]; break; } }\n"
           "  }\n"
           "  if (canvas && typeof Chart !== 'undefined') {\n"
           "    var ds = [], yAxes = [];\n"
           "    if (catMode === 'index' || !cat) {\n"
           "      if (cat) {\n"
           "        var tidx = cleanNumArr(cat.ticketIndexNomByPeriod);\n"
           "        ds.push({ type:'line', label: cat.name + ' Avg Ticket Index (Nom, Base=100)', borderColor:'#2563eb', backgroundColor:'rgba(37,99,235,0.12)', fill:false, spanGaps:true, pointRadius:2, data: tidx });\n"
           "        ds.push({ type:'line', label:'3M Smoothed Ticket Index', borderColor:'#1d4ed8', borderDash:[3,3], fill:false, spanGaps:true, pointRadius:0, data: smooth3m(tidx) });\n"
           "      } else {\n"
           "        ds.push({ type:'line', label:'Personal Basket Price Index (Laspeyres, Base=100)', borderColor:'#7c3aed', backgroundColor:'rgba(124,58,237,0.12)', fill:false, spanGaps:true, pointRadius:2, data: cleanNumArr(S.basketPriceIdx) });\n"
           "      }\n"
           "      if (A.hasIpca) {\n"
           "        ds.push({ type:'line', label:'Official IPCA Index (Base=100)', borderColor:'#dc2626', borderDash:[6,4], fill:false, spanGaps:true, pointRadius:1, data: cleanNumArr(S.ipcaIdx) });\n"
           "      }\n"
           "      yAxes = [{ id:'y-left', position:'left', scaleLabel:{ display:true, labelString:'Index (Base = 100)' } }];\n"
           "    } else if (catMode === 'spend-ticket') {\n"
           "      var spendArr = isReal ? cat.realByPeriod : cat.nominalByPeriod;\n"
           "      var tickArr = cleanNumArr(isReal ? cat.avgTicketRealByPeriod : cat.avgTicketNomByPeriod);\n"
           "      ds.push({ type:'bar', yAxisID:'y-left', label: (isReal ? 'Monthly Real Spend' : 'Monthly Nominal Spend'), backgroundColor:'rgba(37,99,235,0.45)', borderColor:'#2563eb', borderWidth:1, data: spendArr });\n"
           "      ds.push({ type:'line', yAxisID:'y-right', label: (isReal ? 'Avg Ticket (Real)' : 'Avg Ticket (Nominal)'), borderColor:'#d97706', fill:false, spanGaps:true, pointRadius:2.5, data: tickArr });\n"
           "      yAxes = [\n"
           "        { id:'y-left', position:'left', ticks:{ beginAtZero:true }, scaleLabel:{ display:true, labelString:'Monthly Spend' } },\n"
           "        { id:'y-right', position:'right', gridLines:{ drawOnChartArea:false }, ticks:{ beginAtZero:true }, scaleLabel:{ display:true, labelString:'Avg Purchase Price' } }\n"
           "      ];\n"
           "    } else {\n"
           "      var tickArr2 = cleanNumArr(isReal ? cat.avgTicketRealByPeriod : cat.avgTicketNomByPeriod);\n"
           "      ds.push({ type:'bar', yAxisID:'y-left', label:'Purchases / Month (tx count)', backgroundColor:'rgba(8,145,178,0.45)', borderColor:'#0891b2', borderWidth:1, data: cat.txCountByPeriod });\n"
           "      ds.push({ type:'line', yAxisID:'y-right', label: (isReal ? 'Avg Ticket (Real)' : 'Avg Ticket (Nominal)'), borderColor:'#7c3aed', fill:false, spanGaps:true, pointRadius:2.5, data: tickArr2 });\n"
           "      yAxes = [\n"
           "        { id:'y-left', position:'left', ticks:{ beginAtZero:true }, scaleLabel:{ display:true, labelString:'Transactions / Month' } },\n"
           "        { id:'y-right', position:'right', gridLines:{ drawOnChartArea:false }, ticks:{ beginAtZero:true }, scaleLabel:{ display:true, labelString:'Avg Purchase Price' } }\n"
           "      ];\n"
           "    }\n"
           "    if (catChart) { catChart.destroy(); catChart = null; }\n"
           "    catChart = new Chart(canvas.getContext('2d'), {\n"
           "      type: 'bar',\n"
           "      data: { labels: labels, datasets: ds },\n"
           "      options: {\n"
           "        responsive: true, maintainAspectRatio: false,\n"
           "        scales: { yAxes: yAxes },\n"
           "        tooltips: { mode:'index', intersect:false }\n"
           "      }\n"
           "    });\n"
           "  }\n"
           "  var pw = el('price-wrap');\n"
           "  if (!pw) return;\n"
           "  var rows = S.cats.filter(function(c) { return c.bucket !== 'exclude'; })\n"
           "    .sort(function(a, b) { return b.ticketVsIpcaPp - a.ticketVsIpcaPp; });\n"
           "  var h = \"<table class='rcl-tbl'><thead><tr><th>Category</th>\" +\n"
           "    \"<th class='rcl-num'>Base Tx/Mo</th><th class='rcl-num'>Recent Tx/Mo</th><th class='rcl-num'>Freq Δ%</th>\" +\n"
           "    \"<th class='rcl-num'>Base Avg Ticket (\" + (isReal ? 'Real' : 'Nom') + \")</th>\" +\n"
           "    \"<th class='rcl-num'>Recent Avg Ticket (\" + (isReal ? 'Real' : 'Nom') + \")</th>\" +\n"
           "    \"<th class='rcl-num'>Ticket Infl. (Nom%)</th><th class='rcl-num'>Ticket vs IPCA</th>\" +\n"
           "    \"<th class='rcl-num'>Median Real Δ%</th><th>Primary Driver</th></tr></thead><tbody>\";\n"
           "  if (!rows.length) {\n"
           "    h += \"<tr><td colspan='10' class='rcl-muted' style='text-align:center;padding:12px;'>No active categories for price analysis.</td></tr>\";\n"
           "  } else {\n"
           "    rows.forEach(function(c) {\n"
           "      var selCls = (c.name === selectedCat) ? 'rcl-row-sel' : '';\n"
           "      h += \"<tr class='\" + selCls + \"'>\" +\n"
           "        \"<td><a href='#' class='rcl-cat-link' data-price-pick='\" + escHtml(c.name) + \"'>\" + escHtml(c.name) + \"</a></td>\" +\n"
           "        \"<td class='rcl-num'>\" + c.baseTxPerMonth.toFixed(1) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + c.recentTxPerMonth.toFixed(1) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtPct(c.freqChangePct, true) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtCur(isReal ? c.baseTicketReal : c.baseTicketNom) + \"</td>\" +\n"
           "        \"<td class='rcl-num rcl-bold'>\" + fmtCur(isReal ? c.recentTicketReal : c.recentTicketNom) + \"</td>\" +\n"
           "        \"<td class='rcl-num rcl-bold'>\" + fmtPct(c.ticketNomInflationPct, true) + \"</td>\" +\n"
           "        \"<td class='rcl-num'>\" + (c.ticketVsIpcaPp > 0 ? '+' : '') + c.ticketVsIpcaPp.toFixed(1) + \" pp</td>\" +\n"
           "        \"<td class='rcl-num'>\" + fmtPct(c.medianTicketRealChangePct, true) + \"</td>\" +\n"
           "        \"<td>\" + badgeForDriver(c.primaryDriver) + \"</td></tr>\";\n"
           "    });\n"
           "  }\n"
           "  h += \"</tbody></table>\";\n"
           "  pw.innerHTML = h;\n"
           "  var plinks = pw.querySelectorAll('.rcl-cat-link');\n"
           "  for (var i = 0; i < plinks.length; i++) {\n"
           "    plinks[i].onclick = function(ev) {\n"
           "      ev.preventDefault();\n"
           "      selectedCat = this.getAttribute('data-price-pick');\n"
           "      if (el('cat-sel')) el('cat-sel').value = selectedCat;\n"
           "      renderCatSection(recalc());\n"
           "    };\n"
           "  }\n"
           "}\n"
           "function renderAll() {\n"
           "  var S = recalc();\n"
           "  renderKpis(S);\n"
           "  renderTrendChart(S);\n"
           "  renderMixChart(S);\n"
           "  renderTable(S);\n"
           "  populateCatSelect(S);\n"
           "  renderCatSection(S);\n"
           "}\n"
           "if (el('mode-real')) el('mode-real').onclick = function() {\n"
           "  if (!A.hasIpca) return;\n"
           "  isReal = true; el('mode-real').classList.add('active'); el('mode-nom').classList.remove('active'); renderAll();\n"
           "};\n"
           "if (el('mode-nom')) el('mode-nom').onclick = function() {\n"
           "  isReal = false; el('mode-nom').classList.add('active'); el('mode-real').classList.remove('active'); renderAll();\n"
           "};\n"
           "if (el('thr-inp')) el('thr-inp').onchange = function() {\n"
           "  creepThr = Math.max(1.0, Math.min(100.0, Number(this.value) || 10.0));\n"
           "  renderAll(); syncOverrides();\n"
           "};\n"
           "if (el('reset-btn')) el('reset-btn').onclick = function() {\n"
           "  Object.keys(baseBuckets).forEach(function(nm) { buckets[nm] = baseBuckets[nm]; });\n"
           "  creepThr = Number(A.creepThresholdPct) || 10.0;\n"
           "  if (el('thr-inp')) el('thr-inp').value = creepThr;\n"
           "  renderAll(); syncOverrides();\n"
           "};\n"
           "var tBtns = document.querySelectorAll('#' + wid + '-wrap [data-rcl-trend]');\n"
           "for (var i = 0; i < tBtns.length; i++) {\n"
           "  tBtns[i].onclick = function() {\n"
           "    for (var j = 0; j < tBtns.length; j++) tBtns[j].classList.remove('active');\n"
           "    this.classList.add('active'); trendMode = this.getAttribute('data-rcl-trend'); renderTrendChart(recalc());\n"
           "  };\n"
           "}\n"
           "var xBtns = document.querySelectorAll('#' + wid + '-wrap [data-rcl-mix]');\n"
           "for (var i = 0; i < xBtns.length; i++) {\n"
           "  xBtns[i].onclick = function() {\n"
           "    for (var j = 0; j < xBtns.length; j++) xBtns[j].classList.remove('active');\n"
           "    this.classList.add('active'); mixMode = this.getAttribute('data-rcl-mix'); renderMixChart(recalc());\n"
           "  };\n"
           "}\n"
           "var fBtns = document.querySelectorAll('#' + wid + '-wrap [data-rcl-filter]');\n"
           "for (var i = 0; i < fBtns.length; i++) {\n"
           "  fBtns[i].onclick = function() {\n"
           "    for (var j = 0; j < fBtns.length; j++) fBtns[j].classList.remove('active');\n"
           "    this.classList.add('active'); catFilter = this.getAttribute('data-rcl-filter'); renderTable(recalc());\n"
           "  };\n"
           "}\n"
           "if (el('cat-sel')) el('cat-sel').onchange = function() {\n"
           "  selectedCat = this.value;\n"
           "  renderCatSection(recalc());\n"
           "};\n"
           "var cmBtns = document.querySelectorAll('#' + wid + '-wrap [data-rcl-catmode]');\n"
           "for (var i = 0; i < cmBtns.length; i++) {\n"
           "  cmBtns[i].onclick = function() {\n"
           "    for (var j = 0; j < cmBtns.length; j++) cmBtns[j].classList.remove('active');\n"
           "    this.classList.add('active'); catMode = this.getAttribute('data-rcl-catmode'); renderCatSection(recalc());\n"
           "  };\n"
           "}\n"
           "renderAll();\n"
           "})();\n"))
         (win-desc (format #f (G_ "Comparing Recent (~a..~a) vs Base (~a..~a)")
                           (assoc-ref analysis 'recentStartLabel)
                           (assoc-ref analysis 'recentEndLabel)
                           (assoc-ref analysis 'baseStartLabel)
                           (assoc-ref analysis 'baseEndLabel))))
    (gnc:make-html-text
     (string-append
      (gnc:html-js-include "chartjs-2/Chart.bundle.min.js")
      "<style type='text/css'>\n"
      ".rcl-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 20px 0; width:" width-css "; }\n"
      ".rcl-ctrlbar { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:10px; border:1px solid #bfdbfe; background:#eff6ff; border-radius:6px; padding:8px 12px; margin-bottom:12px; font-size:0.86em; }\n"
      ".rcl-bar-grp { display:flex; flex-wrap:wrap; align-items:center; gap:8px; }\n"
      ".rcl-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".rcl-kpi { flex:1 1 175px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".rcl-kpi-lbl { font-size:0.74em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".rcl-kpi-val { font-size:1.14em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".rcl-kpi-sub { font-size:0.78em; color:#475569; }\n"
      ".rcl-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".rcl-card-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:10px; }\n"
      ".rcl-title { font-weight:600; font-size:1.03em; color:#0f172a; }\n"
      ".rcl-btn { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.84em; font-weight:600; cursor:pointer; }\n"
      ".rcl-btn.active { background:#1e293b; color:#ffffff; border-color:#1e293b; }\n"
      ".rcl-btn:disabled { opacity:0.5; cursor:not-allowed; }\n"
      ".rcl-inp, .rcl-bkt-sel { border:1px solid #cbd5e1; border-radius:4px; padding:3px 6px; font-size:0.88em; background:#ffffff; }\n"
      ".rcl-tbl { width:100%; border-collapse:collapse; font-size:0.86em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".rcl-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; white-space:nowrap; }\n"
      ".rcl-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".rcl-tbl th.rcl-num, .rcl-tbl td.rcl-num { text-align:right; white-space:nowrap; }\n"
      ".rcl-row-creep td { background:#fef2f2; }\n"
      ".rcl-row-excl td { background:#f8fafc; color:#64748b; }\n"
      ".rcl-row-sel td { background:#eff6ff; font-weight:600; }\n"
      ".rcl-cat-link { color:#1d4ed8; text-decoration:none; font-weight:500; }\n"
      ".rcl-cat-link:hover { text-decoration:underline; }\n"
      ".rcl-bold { font-weight:600; }\n"
      ".rcl-muted { color:#64748b; }\n"
      ".rcl-badge { display:inline-block; padding:2px 7px; border-radius:3px; font-size:0.78em; font-weight:600; }\n"
      ".rcl-b-creep { background:#fee2e2; color:#991b1b; }\n"
      ".rcl-b-watch { background:#fef3c7; color:#92400e; }\n"
      ".rcl-b-down { background:#dbeafe; color:#1e40af; }\n"
      ".rcl-b-ok { background:#dcfce7; color:#166534; }\n"
      ".rcl-b-excl { background:#e2e8f0; color:#475569; }\n"
      ".rcl-b-price { background:#fee2e2; color:#991b1b; }\n"
      ".rcl-b-vol { background:#e0f2fe; color:#075985; }\n"
      ".rcl-b-both { background:#f3e8ff; color:#6b21a8; }\n"
      "</style>\n"
      "<div class='rcl-wrap' id='" wid "-wrap'>\n"
      "  <div class='rcl-ctrlbar'>\n"
      "    <div class='rcl-bar-grp'>\n"
      "      <span class='rcl-bold'>" (gnc:html-string-sanitize (G_ "View:")) "</span>\n"
      "      <button type='button' id='" wid "-mode-real' class='rcl-btn " (if def-real? "active" "") "'"
      (if has-ipca? "" " disabled='disabled'") ">"
      (gnc:html-string-sanitize (G_ "Real (IPCA)")) "</button>\n"
      "      <button type='button' id='" wid "-mode-nom' class='rcl-btn " (if def-real? "" "active") "'>"
      (gnc:html-string-sanitize (G_ "Nominal")) "</button>\n"
      "      <span class='rcl-muted'>" (gnc:html-string-sanitize win-desc) "</span>\n"
      "    </div>\n"
      "    <div class='rcl-bar-grp'>\n"
      "      <label>" (gnc:html-string-sanitize (G_ "Creep Threshold (% real):"))
      " <input id='" wid "-thr-inp' type='number' step='1' min='1' max='100' class='rcl-inp' style='width:62px;' value='"
      (format #f "~,1f" (assoc-ref analysis 'creepThresholdPct)) "' /></label>\n"
      "      <button type='button' id='" wid "-reset-btn' class='rcl-btn'>"
      (gnc:html-string-sanitize (G_ "Reset Overrides")) "</button>\n"
      "    </div>\n"
      "  </div>\n"
      "  <div class='rcl-kpi-grid'>\n"
      "    <div class='rcl-kpi'><div class='rcl-kpi-lbl' id='" wid "-kpi-col-lbl'>" (gnc:html-string-sanitize (G_ "Monthly Cost")) "</div>"
      "<div class='rcl-kpi-val' id='" wid "-kpi-col'></div><div class='rcl-kpi-sub' id='" wid "-kpi-col-sub'></div></div>\n"
      "    <div class='rcl-kpi'><div class='rcl-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Basket Price Inflation vs IPCA")) "</div>"
      "<div class='rcl-kpi-val' id='" wid "-kpi-inf'></div><div class='rcl-kpi-sub' id='" wid "-kpi-inf-sub'></div></div>\n"
      "    <div class='rcl-kpi'><div class='rcl-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Lifestyle Creep Alerts")) "</div>"
      "<div class='rcl-kpi-val' id='" wid "-kpi-creep'></div><div class='rcl-kpi-sub' id='" wid "-kpi-creep-sub'></div></div>\n"
      "    <div class='rcl-kpi'><div class='rcl-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Budget Mix (Ess / Life / Sav)")) "</div>"
      "<div class='rcl-kpi-val' id='" wid "-kpi-mix'></div><div class='rcl-kpi-sub' id='" wid "-kpi-mix-sub'></div></div>\n"
      "    <div class='rcl-kpi'><div class='rcl-kpi-lbl'>" (gnc:html-string-sanitize (G_ "Savings Rate (Recent)")) "</div>"
      "<div class='rcl-kpi-val' id='" wid "-kpi-sr'></div><div class='rcl-kpi-sub' id='" wid "-kpi-sr-sub'></div></div>\n"
      "  </div>\n"
      (if show-trend?
          (string-append
           "  <div class='rcl-card'>\n"
           "    <div class='rcl-card-hdr'>\n"
           "      <span class='rcl-title'>" (gnc:html-string-sanitize (G_ "1. Monthly Cost of Living Trend (Real vs Nominal)")) "</span>\n"
           "      <div class='rcl-bar-grp'>\n"
           "        <button type='button' class='rcl-btn active' data-rcl-trend='total'>" (gnc:html-string-sanitize (G_ "Total (Real vs Nominal + 12M Avg)")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-trend='categories'>" (gnc:html-string-sanitize (G_ "Top Categories (Stacked)")) "</button>\n"
           "      </div>\n"
           "    </div>\n"
           "    <div style='position:relative;height:" (number->string chart-px) "px;width:100%;'><canvas id='" wid "-trend-canvas'></canvas></div>\n"
           "  </div>\n")
          "")
      (if show-mix?
          (string-append
           "  <div class='rcl-card'>\n"
           "    <div class='rcl-card-hdr'>\n"
           "      <span class='rcl-title'>" (gnc:html-string-sanitize (G_ "2. Budget Mix (Essential vs Lifestyle vs Savings)")) "</span>\n"
           "      <div class='rcl-bar-grp'>\n"
           "        <button type='button' class='rcl-btn active' data-rcl-mix='pct'>" (gnc:html-string-sanitize (G_ "% of Net Income")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-mix='val'>" (gnc:html-string-sanitize (G_ "Currency Values")) "</button>\n"
           "      </div>\n"
           "    </div>\n"
           "    <div style='position:relative;height:" (number->string (max 240 (- chart-px 60))) "px;width:100%;margin-bottom:12px;'><canvas id='" wid "-mix-canvas'></canvas></div>\n"
           "    <div id='" wid "-mix-table-wrap' style='overflow-x:auto;'></div>\n"
           "  </div>\n")
          "")
      (if show-table?
          (string-append
           "  <div class='rcl-card'>\n"
           "    <div class='rcl-card-hdr'>\n"
           "      <span class='rcl-title'>" (gnc:html-string-sanitize (G_ "3. Lifestyle Creep Detector by Category")) "</span>\n"
           "      <div class='rcl-bar-grp'>\n"
           "        <button type='button' class='rcl-btn active' data-rcl-filter='all'>" (gnc:html-string-sanitize (G_ "All")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-filter='alerts'>" (gnc:html-string-sanitize (G_ "Creep & Watch")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-filter='essential'>" (gnc:html-string-sanitize (G_ "Essential")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-filter='lifestyle'>" (gnc:html-string-sanitize (G_ "Lifestyle")) "</button>\n"
           "      </div>\n"
           "    </div>\n"
           "    <div id='" wid "-creep-wrap' style='overflow-x:auto;'></div>\n"
           "  </div>\n")
          "")
      (if show-cat-infl?
          (string-append
           "  <div class='rcl-card'>\n"
           "    <div class='rcl-card-hdr'>\n"
           "      <span class='rcl-title'>" (gnc:html-string-sanitize (G_ "4. Category Cost & Implicit Price Inflation Over Time (Avg Purchase Price vs Frequency)")) "</span>\n"
           "      <div class='rcl-bar-grp'>\n"
           "        <select id='" wid "-cat-sel' class='rcl-inp' style='max-width:280px;'></select>\n"
           "        <button type='button' class='rcl-btn active' data-rcl-catmode='index'>" (gnc:html-string-sanitize (G_ "Price Index vs IPCA (Base=100)")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-catmode='spend-ticket'>" (gnc:html-string-sanitize (G_ "Spend vs Avg Ticket")) "</button>\n"
           "        <button type='button' class='rcl-btn' data-rcl-catmode='freq-ticket'>" (gnc:html-string-sanitize (G_ "Frequency vs Avg Ticket")) "</button>\n"
           "      </div>\n"
           "    </div>\n"
           "    <div style='position:relative;height:" (number->string (max 260 (- chart-px 40))) "px;width:100%;margin-bottom:12px;'><canvas id='" wid "-cat-canvas'></canvas></div>\n"
           "    <div id='" wid "-price-wrap' style='overflow-x:auto;'></div>\n"
           "  </div>\n")
          "")
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Renderer
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (rcl-renderer report-obj export-type)
  (let* ((options (gnc:report-options report-obj))
         (report-id (gnc:report-id report-obj))
         (get-option (lambda (section name)
                       (gnc-optiondb-lookup-value (gnc:optiondb options) section name)))
         (start-date (gnc:time64-start-day-time
                      (gnc:date-option-absolute-time
                       (get-option gnc:pagename-general optname-from-date))))
         (end-date (gnc:time64-end-day-time
                    (gnc:date-option-absolute-time
                     (get-option gnc:pagename-general optname-to-date))))
         (report-currency (get-option gnc:pagename-general optname-report-currency))
         (price-source (get-option gnc:pagename-general optname-price-source))
         (report-title (get-option gnc:pagename-general gnc:optname-reportname))
         (adjust-ipca? (get-option gnc:pagename-general optname-adjust-ipca))
         (cmp-mode (get-option gnc:pagename-general optname-cmp-mode))
         (creep-thr (get-option gnc:pagename-general optname-creep-thr))
         (min-spend (get-option gnc:pagename-general optname-min-spend))
         (depth-opt (get-option gnc:pagename-general optname-acct-depth))
         (inc-invest? (get-option gnc:pagename-general optname-inc-invest))
         (expense-accts (get-option gnc:pagename-accounts optname-expense-accounts))
         (income-accts (get-option gnc:pagename-accounts optname-income-accounts))
         (tgt-ess (get-option pagename-budget optname-tgt-essential))
         (tgt-life (get-option pagename-budget optname-tgt-lifestyle))
         (tgt-sav (get-option pagename-budget optname-tgt-savings))
         (ovr-raw (get-option pagename-budget optname-bucket-overrides))
         (show-trend? (get-option gnc:pagename-display optname-show-trend))
         (show-mix? (get-option gnc:pagename-display optname-show-mix))
         (show-table? (get-option gnc:pagename-display optname-show-table))
         (show-cat-infl? (get-option gnc:pagename-display optname-show-cat-inflation))
         (width (get-option gnc:pagename-display optname-plot-width))
         (height (get-option gnc:pagename-display optname-plot-height))
         (width-css (case (car width)
                      ((percent) (format #f "~a%" (cdr width)))
                      ((pixels) (format #f "~apx" (inexact->exact (round (cdr width)))))
                      (else "100%")))
         (chart-px (if (pair? height) (inexact->exact (round (cdr height))) 360))
         (document (gnc:make-html-document)))

    (gnc:html-document-set-title! document report-title)

    (if (null? expense-accts)
        (gnc:html-document-add-object!
         document
         (gnc:html-make-no-account-warning report-title report-id))
        (let* ((root (gnc-get-current-root-account))
               (all-accts (delete-duplicates (append expense-accts income-accts) equal?))
               (commodities (gnc:accounts-get-commodities all-accts report-currency))
               (exchange-fn (gnc:case-exchange-time-fn
                             price-source report-currency commodities end-date 5 15))
               (split-amt-rc
                (lambda (s t64)
                  (let* ((tr (xaccSplitGetParent s))
                         (tcurr (or (xaccTransGetCurrency tr) report-currency)))
                    (exact->inexact
                     (gnc:gnc-monetary-amount
                      (exchange-fn (gnc:make-gnc-monetary tcurr (xaccSplitGetValue s))
                                   report-currency t64))))))
               (start-ym (time64->ym-pair start-date))
               (end-ym (time64->ym-pair end-date))
               (ym-list (build-ym-range start-ym end-ym))
               (period-labels (map ym-pair->str ym-list))
               (N (length ym-list))
               (ym->idx (let ((ht (make-hash-table)))
                          (for-each (lambda (ym idx) (hash-set! ht (ym-pair->str ym) idx))
                                    ym-list (iota N))
                          ht))
               (boundary-isos
                (if (null? ym-list)
                    '()
                    (cons (ym-end-iso (add-ym-months (car start-ym) (cdr start-ym) -1))
                          (map ym-end-iso ym-list))))
               (cat-vecs (make-hash-table))
               (cat-default-bkt (make-hash-table))
               (cat-tx-vecs (make-hash-table))
               (cat-pnom-vecs (make-hash-table))
               (cat-samp-vecs (make-hash-table))
               (txn-cat-amt (make-hash-table))
               (inc-vec (make-vector N 0.0))
               (seen-exp-splits (make-hash-table))
               (seen-inc-splits (make-hash-table))
               (ovr-alist (parse-overrides-json ovr-raw)))

          ;; 1. Scan expense splits into grouped categories; deduct payroll taxes from net income
          (for-each
           (lambda (acc)
             (let* ((grp-acc (account-at-depth acc depth-opt root))
                    (grp-name (gnc-account-get-full-name grp-acc))
                    (payroll? (is-payroll-tax-account? acc))
                    (def-bkt (classify-expense-bucket grp-acc)))
               (for-each
                (lambda (s)
                  (let ((sg (gncSplitGetGUID s)))
                    (unless (hash-ref seen-exp-splits sg)
                      (hash-set! seen-exp-splits sg #t)
                      (let* ((tr (xaccSplitGetParent s))
                             (t64 (xaccTransGetDate tr)))
                        (when (and tr
                                   (not (xaccTransGetIsClosingTxn tr))
                                   (>= t64 start-date)
                                   (<= t64 end-date))
                          (let ((idx (hash-ref ym->idx (ym-pair->str (time64->ym-pair t64)))))
                            (when idx
                              (let ((amt (split-amt-rc s t64))
                                    (vec (or (hash-ref cat-vecs grp-name)
                                             (let ((nv (make-vector N 0.0)))
                                               (hash-set! cat-vecs grp-name nv)
                                               (hash-set! cat-default-bkt grp-name def-bkt)
                                               (hash-set! cat-tx-vecs grp-name (make-vector N 0))
                                               (hash-set! cat-pnom-vecs grp-name (make-vector N 0.0))
                                               (hash-set! cat-samp-vecs grp-name (make-vector N '()))
                                               nv)))
                                    (tkey (cons (gncTransGetGUID tr) grp-name)))
                                (vector-set! vec idx (+ (vector-ref vec idx) amt))
                                (let ((prev (hash-ref txn-cat-amt tkey)))
                                  (hash-set! txn-cat-amt tkey
                                             (cons (if prev (car prev) idx)
                                                   (+ (if prev (cdr prev) 0.0) amt))))
                                (when payroll?
                                  (vector-set! inc-vec idx (- (vector-ref inc-vec idx) amt)))))))))))
                (xaccAccountGetSplitList acc))))
           expense-accts)

          ;; Aggregate per-transaction purchases (1 purchase per unique transaction + category)
          (hash-for-each
           (lambda (tkey pair)
             (let* ((grp-name (cdr tkey))
                    (idx (car pair))
                    (amt (cdr pair)))
               (when (> amt 1e-6)
                 (let ((txv (hash-ref cat-tx-vecs grp-name))
                       (pnv (hash-ref cat-pnom-vecs grp-name))
                       (smpv (hash-ref cat-samp-vecs grp-name)))
                   (vector-set! txv idx (+ (vector-ref txv idx) 1))
                   (vector-set! pnv idx (+ (vector-ref pnv idx) amt))
                   (vector-set! smpv idx (cons amt (vector-ref smpv idx)))))))
           txn-cat-amt)

          ;; 2. Scan income splits (net active income after payroll taxes)
          (for-each
           (lambda (acc)
             (let ((kind (classify-income-kind acc)))
               (when (or (eq? kind 'active)
                         (and (eq? kind 'investment) inc-invest?))
                 (for-each
                  (lambda (s)
                    (let ((sg (gncSplitGetGUID s)))
                      (unless (hash-ref seen-inc-splits sg)
                        (hash-set! seen-inc-splits sg #t)
                        (let* ((tr (xaccSplitGetParent s))
                               (t64 (xaccTransGetDate tr)))
                          (when (and tr
                                     (not (xaccTransGetIsClosingTxn tr))
                                     (>= t64 start-date)
                                     (<= t64 end-date))
                            (let ((idx (hash-ref ym->idx (ym-pair->str (time64->ym-pair t64)))))
                              (when idx
                                (let ((amt (- (split-amt-rc s t64))))
                                  (vector-set! inc-vec idx (+ (vector-ref inc-vec idx) amt))))))))))
                  (xaccAccountGetSplitList acc)))))
           income-accts)

          ;; Build categories alist applying overrides
          (let* ((categories
                  (let ((acc '()))
                    (hash-for-each
                     (lambda (nm vec)
                       (let* ((def-b (or (hash-ref cat-default-bkt nm) "essential"))
                              (ovr-b (assoc-ref ovr-alist nm))
                              (eff-b (if (and (string? ovr-b)
                                              (member ovr-b '("essential" "lifestyle" "exclude")))
                                         ovr-b def-b))
                              (has-pos? (let loop ((i 0))
                                          (cond
                                           ((>= i N) #f)
                                           ((> (vector-ref vec i) 1e-6) #t)
                                           (else (loop (1+ i)))))))
                         (when has-pos?
                           (set! acc
                                 (cons `((name . ,nm)
                                         (defaultBucket . ,def-b)
                                         (bucket . ,eff-b)
                                         (nominalByPeriod . ,vec)
                                         (txCountByPeriod . ,(hash-ref cat-tx-vecs nm))
                                         (purchaseNomByPeriod . ,(hash-ref cat-pnom-vecs nm))
                                         (purchaseSamplesByPeriod . ,(hash-ref cat-samp-vecs nm)))
                                       acc)))))
                     cat-vecs)
                    acc))
                 ;; Clamp negative net income months to 0.0
                 (net-inc-vec
                  (list->vector
                   (map (lambda (v) (max 0.0 v)) (vector->list inc-vec))))
                 ;; 3. Load IPCA cache and compute cumulative inflation series
                 (iso-fmt (qof-date-format-get-string QOF-DATE-FORMAT-ISO))
                 (cache-dir (gnc:benchmark-cache-dir))
                 (ipca-path (string-append cache-dir "/IPCA.csv"))
                 (ipca-meta (gnc:read-benchmark-cache-meta ipca-path))
                 (ipca-rows (or (assoc-ref ipca-meta 'rows) '()))
                 (ipca-series (if (pair? boundary-isos)
                                  (gnc:compute-ipca-return-series ipca-rows boundary-isos)
                                  #f))
                 (analysis
                  (gnc:compute-real-cost-of-living
                   categories net-inc-vec period-labels ipca-series
                   `((comparisonMode . ,cmp-mode)
                     (creepThresholdPct . ,creep-thr)
                     (minMonthlySpend . ,min-spend)
                     (targetEssentialPct . ,tgt-ess)
                     (targetLifestylePct . ,tgt-life)
                     (targetSavingsPct . ,tgt-sav))))
                 (has-ipca? (assoc-ref analysis 'hasIpca))
                 (use-real? (and adjust-ipca? has-ipca?))
                 (curr-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
                 (today-iso (gnc-print-time64 (gnc:get-today) iso-fmt))
                 (ipca-needs-fetch?
                  (and (string=? curr-iso "BRL")
                       (pair? boundary-isos)
                       (gnc:benchmark-needs-fetch?
                        (assoc-ref ipca-meta 'fetchedStart)
                        (assoc-ref ipca-meta 'fetchedEnd)
                        (car boundary-isos) (last boundary-isos) today-iso))))

            ;; One-click IPCA cache update banner
            (when (and (not (eq? export-type 'csv))
                       ipca-needs-fetch?)
              (let* ((fetch-url
                      (gnc:make-report-action-anchor
                       report-obj
                       (lambda ()
                         (let ((msg (gnc:run-benchmark-fetch
                                     cache-dir (car boundary-isos) (last boundary-isos) '("IPCA")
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

            (if (eq? export-type 'csv)
                (let* ((lbls (vector->list (assoc-ref analysis 'periodLabels)))
                       (f-mid (vector->list (assoc-ref analysis 'ipcaFactors)))
                       (ipca-idx (vector->list (assoc-ref analysis 'ipcaIndexByPeriod)))
                       (bp-idx (vector->list (assoc-ref analysis 'basketPriceIndexByPeriod)))
                       (t-nom (vector->list (assoc-ref analysis 'nominalByPeriod)))
                       (t-real (vector->list (assoc-ref analysis 'realByPeriod)))
                       (e-real (vector->list (assoc-ref analysis 'essentialRealByPeriod)))
                       (l-real (vector->list (assoc-ref analysis 'lifestyleRealByPeriod)))
                       (i-real (vector->list (assoc-ref analysis 'incomeRealByPeriod)))
                       (s-real (vector->list (assoc-ref analysis 'savingsRealByPeriod)))
                       (e-sh (vector->list (assoc-ref analysis 'essentialShareByPeriod)))
                       (l-sh (vector->list (assoc-ref analysis 'lifestyleShareByPeriod)))
                       (s-sh (vector->list (assoc-ref analysis 'savingsShareByPeriod)))
                       (series-csv
                        (cons (list (G_ "Period") (G_ "IPCA Factor")
                                    (G_ "IPCA Index") (G_ "Basket Price Index")
                                    (G_ "Total Nominal") (G_ "Total Real")
                                    (G_ "Essential Real") (G_ "Lifestyle Real")
                                    (G_ "Net Income Real") (G_ "Savings Real")
                                    (G_ "Essential %") (G_ "Lifestyle %") (G_ "Savings %"))
                              (map list lbls f-mid ipca-idx bp-idx t-nom t-real e-real l-real i-real s-real e-sh l-sh s-sh)))
                       (cats-csv
                        (append (list '()
                                      (list (G_ "Category") (G_ "Bucket")
                                            (G_ "Base Monthly Real") (G_ "Recent Monthly Real")
                                            (G_ "Nominal Change %") (G_ "Real Change %")
                                            (G_ "Monthly Real Delta") (G_ "Annual Real Impact")
                                            (G_ "Share %") (G_ "Status")
                                            (G_ "Base Tx/Mo") (G_ "Recent Tx/Mo") (G_ "Freq Change %")
                                            (G_ "Base Avg Ticket (Real)") (G_ "Recent Avg Ticket (Real)")
                                            (G_ "Ticket Inflation (Nom %)") (G_ "Ticket Real Change %")
                                            (G_ "Median Ticket Real Change %") (G_ "Primary Driver")))
                                (map (lambda (c)
                                       (list (assoc-ref c 'name)
                                             (assoc-ref c 'bucket)
                                             (assoc-ref c 'baseRealAvg)
                                             (assoc-ref c 'recentRealAvg)
                                             (assoc-ref c 'nomChangePct)
                                             (assoc-ref c 'realChangePct)
                                             (assoc-ref c 'realDeltaMonthly)
                                             (assoc-ref c 'realDeltaAnnual)
                                             (assoc-ref c 'shareOfRecentRealPct)
                                             (assoc-ref c 'creepStatus)
                                             (assoc-ref c 'baseTxPerMonth)
                                             (assoc-ref c 'recentTxPerMonth)
                                             (assoc-ref c 'freqChangePct)
                                             (assoc-ref c 'baseTicketReal)
                                             (assoc-ref c 'recentTicketReal)
                                             (assoc-ref c 'ticketNomInflationPct)
                                             (assoc-ref c 'ticketRealInflationPct)
                                             (assoc-ref c 'medianTicketRealChangePct)
                                             (assoc-ref c 'primaryDriver)))
                                     (vector->list (assoc-ref analysis 'categories))))))
                  (gnc:html-document-set-export-string
                   document
                   (gnc:lists->csv (append series-csv cats-csv))))
                (let ((payload
                       `((reportId . ,report-id)
                         (currencyIso . ,curr-iso)
                         (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
                         (defaultRealMode . ,(if use-real? #t #f))
                         (optSectionBudget . ,pagename-budget)
                         (optOverridesName . ,optname-bucket-overrides)
                         (optSectionGeneral . ,gnc:pagename-general)
                         (optCreepThrName . ,optname-creep-thr)
                         (analysis . ,analysis))))
                  (gnc:html-document-add-object!
                   document
                   (make-rcl-widget
                    (symbol->string (gensym "rcl"))
                    payload report-currency width-css chart-px
                    show-trend? show-mix? show-table? show-cat-infl?)))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid real-cost-of-living-uuid
 'menu-path (list gnc:menuname-income-expense)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (rcl-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (rcl-renderer report-obj #f)))
