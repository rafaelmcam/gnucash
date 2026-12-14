;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; annual-financial-planner.scm : Single Calendar Year Financial
;; Planner (Income, Payroll, Expenses, PGBL 12% & IRPF Complete
;; vs Simplified).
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

(define-module (gnucash reports standard annual-financial-planner))

(use-modules (gnucash engine))
(use-modules (gnucash utilities))
(use-modules (gnucash core-utils))
(use-modules (gnucash app-utils))
(use-modules (gnucash json builder))
(use-modules (gnucash json parser))
(use-modules (gnucash report))
(use-modules (gnucash reports portfolio-opt))
(use-modules (gnucash reports standard credit-card-installments))
(use-modules (srfi srfi-1))
(use-modules (srfi srfi-13))
(use-modules (srfi srfi-26))
(use-modules (ice-9 format))

(export annual-financial-planner-uuid)

(define annual-financial-planner-uuid "a8f3d219c4b74e86b501f9a6e3d2c714")

(define reportname (N_ "Annual Financial Planner (Calendar Year, PGBL & IRPF)"))
(define menuname (N_ "Annual Financial Planner (Calendar Year, PGBL & IRPF)"))
(define menutip
  (N_ "Single-calendar-year income, payroll & expense planner, PGBL 12% deductible calculator, and IRPF Complete vs Simplified comparator"))

(define optname-ref-date (N_ "Start Month Date"))
(define optname-report-currency (N_ "Report's currency"))
(define optname-price-source (N_ "Price Source"))
(define optname-planning-year (N_ "Planning Year"))
(define optname-auto-pgbl (N_ "Auto-Schedule PGBL 12% Before Dec 31"))
(define optname-inc-invest (N_ "Include Investment Income in Cash Inflow"))

(define optname-income-accounts (N_ "Income Accounts"))
(define optname-expense-accounts (N_ "Expense Accounts"))
(define optname-card-accounts (N_ "Credit Card Accounts"))
(define optname-pgbl-accounts (N_ "PGBL Accounts"))

(define pagename-irpf (N_ "IRPF & PGBL"))
(define optname-dependents (N_ "Number of Dependents"))
(define optname-ovr-gross (N_ "Override Annual Gross Taxable Income (0 = infer)"))
(define optname-ovr-inss (N_ "Override Annual INSS (0 = infer)"))
(define optname-ovr-health (N_ "Override Annual Medical Expenses (0 = infer)"))
(define optname-ovr-edu (N_ "Override Annual Education Expenses (0 = infer)"))
(define optname-ovr-irrf (N_ "Override Annual IRRF Withheld (0 = infer)"))
(define optname-plan-overrides (N_ "Plan Overrides JSON"))

(define optname-show-cashflow (N_ "Show Cash-Flow & PGBL Monthly Plan"))
(define optname-show-irpf (N_ "Show IRPF & PGBL 12% Planner"))

(define invest-account-types
  (list ACCT-TYPE-ASSET ACCT-TYPE-BANK ACCT-TYPE-CASH
        ACCT-TYPE-STOCK ACCT-TYPE-MUTUAL))

(define (acct-text-blob acc)
  (string-downcase
   (string-append (or (xaccAccountGetName acc) "")
                  " "
                  (or (gnc-account-get-full-name acc) ""))))

(define (blob-has-any? blob keywords)
  (any (lambda (kw) (string-contains blob kw)) keywords))

(define (classify-income-account acc)
  (let ((blob (acct-text-blob acc)))
    (cond
     ((blob-has-any? blob '("13" "decimo" "décimo" "plr" "bonus" "bônus" "ppr" "exclusiv"))
      'exclusive)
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
     (else 'taxable))))

(define (classify-expense-account acc)
  (let ((blob (acct-text-blob acc)))
    (cond
     ((blob-has-any? blob '("inss" "rpps" "cpss" "pss" "previdencia oficial" "previdência oficial"
                            "previdencia propria" "previdência própria" "regime proprio" "regime próprio"))
      'inss)
     ((blob-has-any? blob '("irrf" "irpf" "imposto de renda" "retido na fonte"))
      'irrf)
     ((blob-has-any? blob '("saude" "saúde" "medic" "médic" "plano de saude"
                            "plano de saúde" "odonto" "hospital" "clinica" "clínica"))
      'health)
     ((blob-has-any? blob '("educac" "educaç" "escola" "faculdade" "universidade"
                            "mensalidade" "pos-grad" "pós-grad" "curso"))
      'education)
     ((blob-has-any? blob '("corretagem" "emolumento" "custodia" "custódia"
                            "brokerage" "brokage" "commission" "clearing"))
      'fee)
     (else 'living))))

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

(define (median-of-positives lst)
  (let ((pos (sort (filter (lambda (x) (> x 1e-6)) lst) <)))
    (if (null? pos)
        0.0
        (let* ((n (length pos))
               (mid (quotient n 2)))
          (if (odd? n)
              (list-ref pos mid)
              (* 0.5 (+ (list-ref pos (- mid 1)) (list-ref pos mid))))))))

(define (compute-pgbl-cashflow-plan planned-months yr yr-room auto-pgbl?)
  "Compute single-year monthly PGBL schedule and non-PGBL investable surplus across planned months."
  (let* ((has-ovr? (lambda (m)
                     (let ((v (assoc-ref m 'pgblOverride)))
                       (and (number? v) (real? v) (finite? v)))))
         (man-sum (fold (lambda (m acc)
                          (if (has-ovr? m)
                              (+ acc (max 0.0 (exact->inexact (assoc-ref m 'pgblOverride))))
                              acc))
                        0.0 planned-months))
         (auto-room (max 0.0 (- yr-room man-sum)))
         (tot-inc 0.0) (tot-inss 0.0) (tot-irrf 0.0) (tot-net 0.0)
         (tot-exp 0.0) (tot-inv 0.0) (tot-pgbl 0.0) (tot-other 0.0)
         (rows
          (let loop ((ms planned-months) (rem-room auto-room) (acc '()))
            (if (null? ms)
                (reverse acc)
                (let* ((cm (car ms))
                       (rest (cdr ms))
                       (tax-inc (max 0.0 (or (assoc-ref cm 'taxableIncome) 0.0)))
                       (excl-inc (max 0.0 (or (assoc-ref cm 'exclusiveIncome) 0.0)))
                       (inc (+ tax-inc excl-inc))
                       (inss-m (max 0.0 (or (assoc-ref cm 'inssRpps) 0.0)))
                       (irrf-m (max 0.0 (or (assoc-ref cm 'irrf) 0.0)))
                       (net-inc (max 0.0 (- inc inss-m irrf-m)))
                       (exp-m (max 0.0 (or (assoc-ref cm 'expenses) 0.0)))
                       (ext-m (or (assoc-ref cm 'extraCash) 0.0))
                       (inv (max 0.0 (+ (- net-inc exp-m) ext-m)))
                       (manual? (has-ovr? cm))
                       (rem-auto-y (+ 1 (count (lambda (m) (not (has-ovr? m))) rest)))
                       (p-alloc (cond
                                 (manual? (max 0.0 (exact->inexact (assoc-ref cm 'pgblOverride))))
                                 ((and auto-pgbl? (> rem-room 1e-6))
                                  (min inv (/ rem-room (max 1 rem-auto-y))))
                                 (else 0.0)))
                       (next-room (if manual? rem-room (max 0.0 (- rem-room p-alloc))))
                       (other-m (max 0.0 (- inv p-alloc))))
                  (set! tot-inc (+ tot-inc inc))
                  (set! tot-inss (+ tot-inss inss-m))
                  (set! tot-irrf (+ tot-irrf irrf-m))
                  (set! tot-net (+ tot-net net-inc))
                  (set! tot-exp (+ tot-exp exp-m))
                  (set! tot-inv (+ tot-inv inv))
                  (set! tot-pgbl (+ tot-pgbl p-alloc))
                  (set! tot-other (+ tot-other other-m))
                  (loop rest
                        next-room
                        (cons `((ym . ,(assoc-ref cm 'ym))
                                (year . ,yr)
                                (taxableIncome . ,tax-inc)
                                (exclusiveIncome . ,excl-inc)
                                (income . ,inc)
                                (inssRpps . ,inss-m)
                                (irrf . ,irrf-m)
                                (netIncome . ,net-inc)
                                (expenses . ,exp-m)
                                (ccInstallments . ,(or (assoc-ref cm 'ccInstallments) 0.0))
                                (extraCash . ,ext-m)
                                (investableCash . ,inv)
                                (pgblPlanned . ,p-alloc)
                                (otherPlanned . ,other-m))
                              acc)))))))
    `((horizonMonths . ,(length rows))
      (totalIncome . ,tot-inc)
      (totalInssRpps . ,tot-inss)
      (totalIrrf . ,tot-irrf)
      (totalNetIncome . ,tot-net)
      (totalExpenses . ,tot-exp)
      (totalInvestable . ,tot-inv)
      (totalPgblPlanned . ,tot-pgbl)
      (totalOtherPlanned . ,tot-other)
      (months . ,(list->vector rows)))))

(define (options-generator)
  (let ((options (gnc-new-optiondb)))
    ;; General tab
    (gnc:options-add-report-date!
     options gnc:pagename-general optname-ref-date "a")

    (gnc:options-add-currency!
     options gnc:pagename-general optname-report-currency "b")

    (gnc:options-add-price-source!
     options gnc:pagename-general optname-price-source "c" 'pricedb-nearest)

    (gnc-register-multichoice-option options
      gnc:pagename-general optname-planning-year "d"
      (N_ "Select whether to plan the Current Calendar Year (actual elapsed months + remaining planned months) or Next Calendar Year (full 12 planned months).")
      "current-year"
      (list
       (vector 'current-year (G_ "Current Calendar Year"))
       (vector 'next-year (G_ "Next Calendar Year"))))

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-auto-pgbl "e"
      (N_ "Automatically distribute the remaining PGBL 12% deductible room across remaining months of each calendar year before Dec 31.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-general optname-inc-invest "f"
      (N_ "Include dividends, interest, capital gains, and fund yield income accounts in inferred monthly cash inflow.")
      #f)

    ;; Accounts tab
    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-income-accounts "a"
      (N_ "Income accounts used to infer expected monthly taxable and 13th/PLR income from the trailing 12 months.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-INCOME)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-INCOME))

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-expense-accounts "b"
      (N_ "Expense accounts used to infer baseline monthly spending and YTD IRPF deductions (INSS, Health, Education, IRRF).")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-EXPENSE)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-EXPENSE))

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-card-accounts "c"
      (N_ "Credit card accounts used to show committed future installment bills alongside projected expenses.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (gnc:filter-accountlist-type
             (list ACCT-TYPE-CREDIT)
             (gnc-account-get-descendants-sorted root))
            '()))
      (list ACCT-TYPE-CREDIT))

    (gnc-register-account-list-limited-option options
      gnc:pagename-accounts optname-pgbl-accounts "d"
      (N_ "PGBL accounts used to detect YTD contributions toward the 12% IRPF deductible cap.")
      (let ((root (gnc-get-current-root-account)))
        (if (and root (not (null? root)))
            (filter (lambda (a)
                      (string-contains (acct-text-blob a) "pgbl"))
                    (gnc:filter-accountlist-type
                     invest-account-types
                     (gnc-account-get-descendants-sorted root)))
            '()))
      invest-account-types)

    ;; IRPF & PGBL tab
    (gnc-register-number-range-option options
      pagename-irpf optname-dependents "a"
      (N_ "Number of legal IRPF dependents (R$ 2,275.08/year each and expands annual education cap).")
      0.0 0.0 15.0 1.0)

    (gnc-register-number-range-option options
      pagename-irpf optname-ovr-gross "b"
      (N_ "Annual gross taxable income override (0 = infer automatically from YTD prior months + projected current-year months).")
      0.0 0.0 1E9 100.0)

    (gnc-register-number-range-option options
      pagename-irpf optname-ovr-inss "c"
      (N_ "Annual official INSS deduction override (0 = infer from YTD expense splits).")
      0.0 0.0 1E9 50.0)

    (gnc-register-number-range-option options
      pagename-irpf optname-ovr-health "d"
      (N_ "Annual deductible medical expenses override (0 = infer from YTD expense splits).")
      0.0 0.0 1E9 50.0)

    (gnc-register-number-range-option options
      pagename-irpf optname-ovr-edu "e"
      (N_ "Annual education expenses override (0 = infer from YTD expense splits).")
      0.0 0.0 1E9 50.0)

    (gnc-register-number-range-option options
      pagename-irpf optname-ovr-irrf "f"
      (N_ "Annual IRRF withheld override (0 = infer from YTD expense splits).")
      0.0 0.0 1E9 50.0)

    (gnc-register-string-option options
      pagename-irpf optname-plan-overrides "g"
      (N_ "Persisted JSON overrides for monthly income/expense/PGBL and IRPF edits made inside the report.")
      "")

    ;; Display tab
    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-cashflow "a"
      (N_ "Show Cash-Flow & PGBL Monthly Plan.")
      #t)

    (gnc-register-simple-boolean-option options
      gnc:pagename-display optname-show-irpf "b"
      (N_ "Show IRPF & PGBL 12% Planner.")
      #t)

    (gnc:options-set-default-section options gnc:pagename-general)
    options))

(define (parse-overrides-json raw)
  (if (or (not (string? raw)) (string-null? (string-trim-both raw)))
      '()
      (catch #t
        (lambda () (or (json-string->scm raw) '()))
        (lambda _ '()))))

(define (assoc-num obj key)
  (let ((v (and (list? obj) (assoc-ref obj key))))
    (and (number? v) (real? v) (finite? v) (exact->inexact v))))

(define (scan-historical-cashflows income-accts expense-accts pgbl-accts
                                   ref-t64 include-invest-inc?
                                   report-currency exchange-fn)
  "Scan trailing 12M (closed prior months) and non-overlapping calendar YTD splits."
  (let* ((ref-ym (time64->ym-pair ref-t64))
         (ref-y (car ref-ym))
         (ref-m (cdr ref-ym))
         (ref-month-start-t64 (gnc:time64-start-day-time (gnc-dmy2time64 1 ref-m ref-y)))
         (ref-end-t64 (gnc:time64-end-day-time ref-t64))
         (trail-start-ym (add-ym-months ref-y ref-m -12))
         (trail-start-t64 (gnc:time64-start-day-time
                           (gnc-dmy2time64 1 (cdr trail-start-ym) (car trail-start-ym))))
         (ytd-start-t64 (gnc:time64-start-day-time (gnc-dmy2time64 1 1 ref-y)))
         (trail-yms
          (map (lambda (k)
                 (ym-pair->str (add-ym-months ref-y ref-m (- k 12))))
               (iota 12)))
         (trail-tax-by-ym (make-hash-table))
         (trail-excl-by-cal-m (make-hash-table))
         (trail-exp-by-ym (make-hash-table))
         (trail-inss-by-ym (make-hash-table))
         (trail-irrf-by-ym (make-hash-table))
         ;; Per-month actuals in ref-y prior to ref-month-start-t64 (for Current Calendar Year elapsed rows)
         (actual-tax-by-ym (make-hash-table))
         (actual-excl-by-ym (make-hash-table))
         (actual-exp-by-ym (make-hash-table))
         (actual-inss-by-ym (make-hash-table))
         (actual-irrf-by-ym (make-hash-table))
         (actual-pgbl-by-ym (make-hash-table))
         (ref-month-actual-pgbl 0.0)
         (included-acct-sums '())
         (excluded-acct-sums '())
         (payroll-acct-sums '())
         ;; ytd-prior covers strictly Jan 1 of ref-y .. < 1st day of ref-m (NO overlap with ref-m!)
         (ytd-prior-tax 0.0)
         (ytd-prior-excl 0.0)
         (ytd-prior-inss 0.0)
         (ytd-prior-irrf 0.0)
         ;; deductions/IRRF/PGBL paid YTD through ref-end-t64
         (ytd-inss 0.0)
         (ytd-irrf 0.0)
         (ytd-health 0.0)
         (ytd-edu 0.0)
         (ytd-pgbl 0.0)
         (seen-splits (make-hash-table)))

    (define (split-report-amount s t64)
      (let* ((tr (xaccSplitGetParent s))
             (curr (or (xaccTransGetCurrency tr) report-currency))
             (rv (xaccSplitGetValue s))
             (conv (exchange-fn (gnc:make-gnc-monetary curr rv) report-currency t64)))
        (exact->inexact (gnc:gnc-monetary-amount conv))))

    ;; 1. Scan Income accounts (net signed inflows per month, skipping non-recurring & investment)
    (for-each
     (lambda (acc)
       (let ((kind (classify-income-account acc))
             (acct-trail-net 0.0))
         (for-each
          (lambda (s)
            (let ((sguid (gncSplitGetGUID s)))
              (unless (hash-ref seen-splits sguid)
                (hash-set! seen-splits sguid #t)
                (let* ((tr (xaccSplitGetParent s))
                       (t64 (xaccTransGetDate tr)))
                  (when (and (not (xaccTransGetIsClosingTxn tr))
                             (<= t64 ref-end-t64)
                             (>= t64 (min trail-start-t64 ytd-start-t64)))
                    (let* ((amt (- (split-report-amount s t64)))
                           (ym-p (time64->ym-pair t64))
                           (ym-s (ym-pair->str ym-p))
                           (in-trail? (and (< t64 ref-month-start-t64) (member ym-s trail-yms)))
                           (in-ytd-prior? (and (>= t64 ytd-start-t64) (< t64 ref-month-start-t64))))
                      (when in-trail?
                        (set! acct-trail-net (+ acct-trail-net amt)))
                      (case kind
                        ((exclusive)
                         (when in-trail?
                           (let ((cm (cdr ym-p)))
                             (hashv-set! trail-excl-by-cal-m cm
                                         (+ (or (hashv-ref trail-excl-by-cal-m cm) 0.0) amt))))
                         (when in-ytd-prior?
                           (hash-set! actual-excl-by-ym ym-s
                                      (+ (or (hash-ref actual-excl-by-ym ym-s) 0.0) amt))
                           (set! ytd-prior-excl (+ ytd-prior-excl amt))))
                        ((investment)
                         (when include-invest-inc?
                           (when in-trail?
                             (hash-set! trail-tax-by-ym ym-s
                                        (+ (or (hash-ref trail-tax-by-ym ym-s) 0.0) amt)))
                           (when in-ytd-prior?
                             (hash-set! actual-tax-by-ym ym-s
                                        (+ (or (hash-ref actual-tax-by-ym ym-s) 0.0) amt))
                             (set! ytd-prior-tax (+ ytd-prior-tax amt)))))
                        ((non-recurring) #f)
                        (else
                         (when in-trail?
                           (hash-set! trail-tax-by-ym ym-s
                                      (+ (or (hash-ref trail-tax-by-ym ym-s) 0.0) amt)))
                         (when in-ytd-prior?
                           (hash-set! actual-tax-by-ym ym-s
                                      (+ (or (hash-ref actual-tax-by-ym ym-s) 0.0) amt))
                           (set! ytd-prior-tax (+ ytd-prior-tax amt)))))))))))
          (xaccAccountGetSplitList acc))
         (when (> (abs acct-trail-net) 1e-6)
           (let ((rec `((name . ,(gnc-account-get-full-name acc))
                        (kind . ,(symbol->string kind))
                        (monthlyAvg . ,(/ (max 0.0 acct-trail-net) 12.0))
                        (trailingTotal . ,(max 0.0 acct-trail-net)))))
             (if (or (eq? kind 'taxable)
                     (and (eq? kind 'investment) include-invest-inc?))
                 (set! included-acct-sums (cons rec included-acct-sums))
                 (set! excluded-acct-sums (cons rec excluded-acct-sums)))))))
     income-accts)

    ;; 2. Scan Expense accounts (separate payroll INSS/RPPS & IRRF from living expenses; exclude brokerage fees)
    (for-each
     (lambda (acc)
       (let ((ekind (classify-expense-account acc))
             (acct-trail-net 0.0))
         (for-each
          (lambda (s)
            (let ((sguid (gncSplitGetGUID s)))
              (unless (hash-ref seen-splits sguid)
                (hash-set! seen-splits sguid #t)
                (let* ((tr (xaccSplitGetParent s))
                       (t64 (xaccTransGetDate tr)))
                  (when (and (not (xaccTransGetIsClosingTxn tr))
                             (<= t64 ref-end-t64)
                             (>= t64 (min trail-start-t64 ytd-start-t64)))
                    (let* ((amt (split-report-amount s t64))
                           (ym-p (time64->ym-pair t64))
                           (ym-s (ym-pair->str ym-p))
                           (in-trail? (and (< t64 ref-month-start-t64) (member ym-s trail-yms)))
                           (in-ytd-prior? (and (>= t64 ytd-start-t64) (< t64 ref-month-start-t64)))
                           (in-ytd? (and (>= t64 ytd-start-t64) (<= t64 ref-end-t64))))
                      (when in-trail?
                        (set! acct-trail-net (+ acct-trail-net amt))
                        (case ekind
                          ((inss)
                           (hash-set! trail-inss-by-ym ym-s
                                      (+ (or (hash-ref trail-inss-by-ym ym-s) 0.0) amt)))
                          ((irrf)
                           (hash-set! trail-irrf-by-ym ym-s
                                      (+ (or (hash-ref trail-irrf-by-ym ym-s) 0.0) amt)))
                          ((fee) #f)
                          (else
                           (hash-set! trail-exp-by-ym ym-s
                                      (+ (or (hash-ref trail-exp-by-ym ym-s) 0.0) amt)))))
                      (when in-ytd-prior?
                        (case ekind
                          ((inss)
                           (hash-set! actual-inss-by-ym ym-s
                                      (+ (or (hash-ref actual-inss-by-ym ym-s) 0.0) amt))
                           (set! ytd-prior-inss (+ ytd-prior-inss amt)))
                          ((irrf)
                           (hash-set! actual-irrf-by-ym ym-s
                                      (+ (or (hash-ref actual-irrf-by-ym ym-s) 0.0) amt))
                           (set! ytd-prior-irrf (+ ytd-prior-irrf amt)))
                          ((fee) #f)
                          (else
                           (hash-set! actual-exp-by-ym ym-s
                                      (+ (or (hash-ref actual-exp-by-ym ym-s) 0.0) amt)))))
                      (when in-ytd?
                        (case ekind
                          ((inss) (set! ytd-inss (+ ytd-inss amt)))
                          ((irrf) (set! ytd-irrf (+ ytd-irrf amt)))
                          ((health) (set! ytd-health (+ ytd-health amt)))
                          ((education) (set! ytd-edu (+ ytd-edu amt)))))))))))
          (xaccAccountGetSplitList acc))
         (when (and (> (abs acct-trail-net) 1e-6) (or (eq? ekind 'inss) (eq? ekind 'irrf)))
           (set! payroll-acct-sums
             (cons `((name . ,(gnc-account-get-full-name acc))
                     (kind . ,(symbol->string ekind))
                     (monthlyAvg . ,(/ (max 0.0 acct-trail-net) 12.0))
                     (trailingTotal . ,(max 0.0 acct-trail-net)))
                   payroll-acct-sums)))))
     expense-accts)

    ;; 3. Scan YTD inflows into PGBL accounts (Jan 1 .. ref-end-t64)
    (for-each
     (lambda (acc)
       (for-each
        (lambda (s)
          (let* ((tr (xaccSplitGetParent s))
                 (t64 (xaccTransGetDate tr)))
            (when (and (not (xaccTransGetIsClosingTxn tr))
                       (>= t64 ytd-start-t64)
                       (<= t64 ref-end-t64))
              (let ((amt (split-report-amount s t64)))
                (when (> amt 1e-6)
                  (set! ytd-pgbl (+ ytd-pgbl amt))
                  (if (< t64 ref-month-start-t64)
                      (let ((ym-s (ym-pair->str (time64->ym-pair t64))))
                        (hash-set! actual-pgbl-by-ym ym-s
                                   (+ (or (hash-ref actual-pgbl-by-ym ym-s) 0.0) amt)))
                      (set! ref-month-actual-pgbl (+ ref-month-actual-pgbl amt))))))))
        (xaccAccountGetSplitList acc)))
     pgbl-accts)

    ;; Clamp negative month buckets before median
    (hash-for-each
     (lambda (cm v) (when (< v 0.0) (hashv-set! trail-excl-by-cal-m cm 0.0)))
     trail-excl-by-cal-m)

    (let* ((base-tax-monthly
            (median-of-positives
             (map (lambda (k) (max 0.0 (or (hash-ref trail-tax-by-ym k) 0.0))) trail-yms)))
           (base-exp-monthly
            (median-of-positives
             (map (lambda (k) (max 0.0 (or (hash-ref trail-exp-by-ym k) 0.0))) trail-yms)))
           (base-inss-monthly
            (median-of-positives
             (map (lambda (k) (max 0.0 (or (hash-ref trail-inss-by-ym k) 0.0))) trail-yms)))
           (base-irrf-monthly
            (median-of-positives
             (map (lambda (k) (max 0.0 (or (hash-ref trail-irrf-by-ym k) 0.0))) trail-yms)))
           (sort-recs (lambda (xs) (stable-sort xs (lambda (a b) (> (assoc-ref a 'trailingTotal) (assoc-ref b 'trailingTotal)))))))
      `((baseMonthlyTaxable . ,base-tax-monthly)
        (baseMonthlyExpenses . ,base-exp-monthly)
        (baseMonthlyInssRpps . ,base-inss-monthly)
        (baseMonthlyIrrf . ,base-irrf-monthly)
        (exclusiveByCalMonth . ,trail-excl-by-cal-m)
        (actualTaxByYm . ,actual-tax-by-ym)
        (actualExclByYm . ,actual-excl-by-ym)
        (actualExpByYm . ,actual-exp-by-ym)
        (actualInssByYm . ,actual-inss-by-ym)
        (actualIrrfByYm . ,actual-irrf-by-ym)
        (actualPgblByYm . ,actual-pgbl-by-ym)
        (refMonthActualPgbl . ,(max 0.0 ref-month-actual-pgbl))
        (ytdPriorTaxable . ,(max 0.0 ytd-prior-tax))
        (ytdPriorExclusive . ,(max 0.0 ytd-prior-excl))
        (ytdPriorInss . ,(max 0.0 ytd-prior-inss))
        (ytdPriorIrrf . ,(max 0.0 ytd-prior-irrf))
        (ytdInss . ,(max 0.0 ytd-inss))
        (ytdIrrf . ,(max 0.0 ytd-irrf))
        (ytdHealth . ,(max 0.0 ytd-health))
        (ytdEducation . ,(max 0.0 ytd-edu))
        (ytdPgbl . ,(max 0.0 ytd-pgbl))
        (includedIncomeAccounts . ,(list->vector (sort-recs included-acct-sums)))
        (excludedIncomeAccounts . ,(list->vector (sort-recs excluded-acct-sums)))
        (payrollExpenseAccounts . ,(list->vector (sort-recs payroll-acct-sums)))))))

(define (compute-single-year-irpf yr is-cur-yr? full-12-months hist
                                  ovr-gross ovr-inss ovr-health ovr-edu ovr-irrf
                                  num-deps yr-ovr pgbl-planned)
  "Compute IRPF + PGBL 12% summary strictly from the 12 months (Jan..Dec) of a single calendar year."
  (let* ((yo (or yr-ovr '()))
         (auto-gross (fold (lambda (m acc) (+ acc (assoc-ref m 'taxableIncome))) 0.0 full-12-months))
         (auto-excl (fold (lambda (m acc) (+ acc (assoc-ref m 'exclusiveIncome))) 0.0 full-12-months))
         (auto-inss (fold (lambda (m acc) (+ acc (or (assoc-ref m 'inssRpps) 0.0))) 0.0 full-12-months))
         (auto-irrf (fold (lambda (m acc) (+ acc (or (assoc-ref m 'irrf) 0.0))) 0.0 full-12-months))
         (ref-m-pgbl (if is-cur-yr? (or (assoc-ref hist 'refMonthActualPgbl) 0.0) 0.0))
         (actual-pgbl-sum
          (+ ref-m-pgbl
             (fold (lambda (m acc)
                     (if (assoc-ref m 'isActual)
                         (+ acc (or (assoc-ref m 'pgblActual) 0.0))
                         acc))
                   0.0 full-12-months)))
         (manual-gross? (or (and (assoc "manualGrossOverride" yo)
                                 (assoc-ref yo "manualGrossOverride")
                                 (assoc-num yo "grossTaxable"))
                            (and is-cur-yr? (> ovr-gross 1e-6))))
         (eff-gross (cond
                     ((and (assoc "manualGrossOverride" yo)
                           (assoc-ref yo "manualGrossOverride")
                           (assoc-num yo "grossTaxable"))
                      => identity)
                     ((and is-cur-yr? (> ovr-gross 1e-6)) ovr-gross)
                     (else auto-gross)))
         (eff-excl auto-excl)
         (manual-inss? (or (and (assoc "manualInssOverride" yo)
                                (assoc-ref yo "manualInssOverride")
                                (assoc-num yo "inssAnnual"))
                           (and is-cur-yr? (> ovr-inss 1e-6))))
         (eff-inss (cond
                    ((and (assoc "manualInssOverride" yo)
                          (assoc-ref yo "manualInssOverride")
                          (assoc-num yo "inssAnnual"))
                     => identity)
                    ((and is-cur-yr? (> ovr-inss 1e-6)) ovr-inss)
                    (else auto-inss)))
         (eff-deps (let ((d (assoc-num yo "numDependents")))
                     (if d (inexact->exact (round d)) num-deps)))
         (eff-health (cond
                      ((assoc-num yo "healthExpenses"))
                      ((and is-cur-yr? (> ovr-health 1e-6)) ovr-health)
                      (else (if is-cur-yr? (assoc-ref hist 'ytdHealth) 0.0))))
         (eff-edu (cond
                   ((assoc-num yo "educationExpenses"))
                   ((and is-cur-yr? (> ovr-edu 1e-6)) ovr-edu)
                   (else (if is-cur-yr? (assoc-ref hist 'ytdEducation) 0.0))))
         (manual-irrf? (or (and (assoc "manualIrrfOverride" yo)
                                (assoc-ref yo "manualIrrfOverride")
                                (assoc-num yo "irrfWithheld"))
                           (and is-cur-yr? (> ovr-irrf 1e-6))))
         (eff-irrf (cond
                    ((and (assoc "manualIrrfOverride" yo)
                          (assoc-ref yo "manualIrrfOverride")
                          (assoc-num yo "irrfWithheld"))
                     => identity)
                    ((and is-cur-yr? (> ovr-irrf 1e-6)) ovr-irrf)
                    (else auto-irrf)))
         (manual-pgbl-ytd? (and is-cur-yr?
                                (assoc "manualPgblYtdOverride" yo)
                                (assoc-ref yo "manualPgblYtdOverride")
                                (assoc-num yo "pgblYtd")))
         (pgbl-ytd (if is-cur-yr?
                       (if manual-pgbl-ytd?
                           (assoc-num yo "pgblYtd")
                           actual-pgbl-sum)
                       0.0))
         (summary (gnc:compute-br-irpf-annual-summary
                   eff-gross eff-excl pgbl-ytd pgbl-planned
                   eff-inss eff-deps eff-health eff-edu eff-irrf)))
    `((year . ,yr)
      (isCurrentYear . ,is-cur-yr?)
      (refMonthActualPgbl . ,ref-m-pgbl)
      (manualGrossOverride . ,(if manual-gross? #t #f))
      (manualInssOverride . ,(if manual-inss? #t #f))
      (manualIrrfOverride . ,(if manual-irrf? #t #f))
      (manualPgblYtdOverride . ,(if manual-pgbl-ytd? #t #f))
      ,@summary)))

(define (make-afp-widget wid payload report-currency show-cashflow? show-irpf?)
  (let* ((json-str (gnc:substring-replace
                    (scm->json-string payload #:pretty #f)
                    "</" "<\\/"))
         (years-alist (assoc-ref payload 'years))
         (cur-yr-key (assoc-ref payload 'currentYearKey))
         (nxt-yr-key (assoc-ref payload 'nextYearKey))
         (act-yr-key (assoc-ref payload 'activeYearKey))
         (act-mode (assoc-ref payload 'activeYearMode))
         (cur-bundle (assoc-ref years-alist cur-yr-key))
         (nxt-bundle (assoc-ref years-alist nxt-yr-key))
         (act-bundle (or (assoc-ref years-alist act-yr-key) cur-bundle))
         (sim (assoc-ref act-bundle 'simulation))
         (irpf (assoc-ref act-bundle 'irpf))
         (cur-act-cnt (or (assoc-ref cur-bundle 'actualMonthCount) 0))
         (cur-pln-cnt (or (assoc-ref cur-bundle 'plannedMonthCount) 12))
         (nxt-pln-cnt (or (assoc-ref nxt-bundle 'plannedMonthCount) 12))
         (hist-info (assoc-ref payload 'inferredBreakdown))
         (inc-list (vector->list (assoc-ref hist-info 'includedIncomeAccounts)))
         (exc-list (vector->list (assoc-ref hist-info 'excludedIncomeAccounts)))
         (pay-list (vector->list (or (assoc-ref hist-info 'payrollExpenseAccounts) #())))
         (fmt-amt (lambda (v)
                    (let ((scu (max 1 (gnc-commodity-get-fraction report-currency))))
                      (gnc:monetary->string
                       (gnc:make-gnc-monetary
                        report-currency
                        (/ (inexact->exact (round (* v scu))) scu))))))
         (act-months-vec (vector->list (assoc-ref act-bundle 'currentMonths)))
         (tot-inc (fold (lambda (m acc) (+ acc (assoc-ref m 'income))) 0.0 act-months-vec))
         (tot-net (fold (lambda (m acc) (+ acc (assoc-ref m 'netIncome))) 0.0 act-months-vec))
         (tot-exp (fold (lambda (m acc) (+ acc (assoc-ref m 'expenses))) 0.0 act-months-vec))
         (tot-inv (assoc-ref sim 'totalInvestable))
         (tot-pgbl-pln (or (assoc-ref sim 'totalPgblPlanned) 0.0))
         (pln-inc (assoc-ref sim 'totalIncome))
         (sav-rate (if (> pln-inc 1e-6) (* 100.0 (/ tot-inv pln-inc)) 0.0))
         (pgbl-rem (or (assoc-ref irpf 'pgblRemainingAfterPlan)
                       (assoc-ref irpf 'pgblRemainingSpace)))
         (pgbl-exc (or (assoc-ref irpf 'pgblExcess) 0.0))
         (pgbl-sav (assoc-ref irpf 'pgblTaxSaving))
         (rec-model (assoc-ref irpf 'recommendedModel))
         (sav-comp (assoc-ref irpf 'taxSavingsComplete))
         (year-bar-html
          (string-append
           "<div class='afp-yearbar'>\n"
           "  <span class='afp-bold'>" (gnc:html-string-sanitize (G_ "Planning Calendar Year:")) "</span>\n"
           "  <div class='afp-mode-bar'>\n"
           "    <button type='button' id='" wid "-yr-cur' data-ymode='current-year' class='afp-btn "
           (if (equal? act-mode "current-year") "active" "") "'>"
           (gnc:html-string-sanitize
            (format #f (G_ "~a (Current Year — ~a Actual + ~a Planned)")
                    cur-yr-key cur-act-cnt cur-pln-cnt))
           "</button>\n"
           "    <button type='button' id='" wid "-yr-nxt' data-ymode='next-year' class='afp-btn "
           (if (equal? act-mode "next-year") "active" "") "'>"
           (gnc:html-string-sanitize
            (format #f (G_ "~a (Next Year — ~a Planned)") nxt-yr-key nxt-pln-cnt))
           "</button>\n"
           "  </div>\n"
           "</div>\n"))
         (breakdown-html
          (if (and (null? inc-list) (null? exc-list))
              ""
              (string-append
               "<details class='afp-details'><summary>"
               (gnc:html-string-sanitize
                (format #f (G_ "Inferred Income Sources (12M Monthly Base: ~a | Included: ~a acct(s) | Excluded/Reclassified: ~a acct(s))")
                        (fmt-amt (assoc-ref hist-info 'baseMonthlyTaxable))
                        (length inc-list)
                        (length exc-list)))
               "</summary><div class='afp-det-body'>"
               (if (null? inc-list)
                   ""
                   (string-append
                    "<div><b>" (gnc:html-string-sanitize (G_ "Included in Taxable Base:")) "</b> "
                    (gnc:html-string-sanitize
                     (string-join
                      (map (lambda (r)
                             (format #f "~a (~a/mo avg)"
                                     (assoc-ref r 'name)
                                     (fmt-amt (assoc-ref r 'monthlyAvg))))
                           inc-list)
                      ", "))
                    "</div>"))
               (if (null? exc-list)
                   ""
                   (string-append
                    "<div style='margin-top:4px;'><b>" (gnc:html-string-sanitize (G_ "Excluded (Investment / 13th-PLR / Non-Recurring):")) "</b> "
                    (gnc:html-string-sanitize
                     (string-join
                      (map (lambda (r)
                             (format #f "~a [~a, ~a/mo avg]"
                                     (assoc-ref r 'name)
                                     (assoc-ref r 'kind)
                                     (fmt-amt (assoc-ref r 'monthlyAvg))))
                           exc-list)
                      ", "))
                    "</div>"))
               (if (null? pay-list)
                   ""
                   (string-append
                    "<div style='margin-top:4px;'><b>" (gnc:html-string-sanitize (G_ "Payroll Deductions (INSS/RPPS & IRRF — deducted separately from Living):")) "</b> "
                    (gnc:html-string-sanitize
                     (string-join
                      (map (lambda (r)
                             (format #f "~a [~a, ~a/mo avg]"
                                     (assoc-ref r 'name)
                                     (assoc-ref r 'kind)
                                     (fmt-amt (assoc-ref r 'monthlyAvg))))
                           pay-list)
                      ", "))
                    "</div>"))
               "</div></details>\n")))
         (kpi-html
          (string-append
           "<div class='afp-kpi-grid'>\n"
           "  <div class='afp-kpi'><div class='afp-kpi-lbl' id='" wid "-kpi-inc-lbl'>" (gnc:html-string-sanitize (format #f (G_ "~a Expected Income") act-yr-key)) "</div>"
           "<div class='afp-kpi-val' id='" wid "-kpi-inc'>" (gnc:html-string-sanitize (fmt-amt tot-inc)) "</div>"
           "<div class='afp-kpi-sub' id='" wid "-kpi-inc-sub'>" (gnc:html-string-sanitize (format #f (G_ "Net: ~a | Living: ~a") (fmt-amt tot-net) (fmt-amt tot-exp))) "</div></div>\n"
           "  <div class='afp-kpi'><div class='afp-kpi-lbl' id='" wid "-kpi-inv-lbl'>" (gnc:html-string-sanitize (format #f (G_ "Forward Investable (~a)") act-yr-key)) "</div>"
           "<div class='afp-kpi-val' id='" wid "-kpi-inv'>" (gnc:html-string-sanitize (fmt-amt tot-inv)) "</div>"
           "<div class='afp-kpi-sub' id='" wid "-kpi-inv-sub'>" (gnc:html-string-sanitize (format #f (G_ "Savings rate: ~,1f% | PGBL: ~a") sav-rate (fmt-amt tot-pgbl-pln))) "</div></div>\n"
           "  <div class='afp-kpi'><div class='afp-kpi-lbl' id='" wid "-kpi-pgbl-lbl'>" (gnc:html-string-sanitize (format #f (G_ "PGBL 12% Room (~a)") act-yr-key)) "</div>"
           "<div class='afp-kpi-val' id='" wid "-kpi-pgbl'>" (gnc:html-string-sanitize (if (> pgbl-exc 0.01) (format #f (G_ "Over 12% by ~a") (fmt-amt pgbl-exc)) (fmt-amt pgbl-rem))) "</div>"
           "<div class='afp-kpi-sub' id='" wid "-kpi-pgbl-sub'>" (gnc:html-string-sanitize (if (> pgbl-exc 0.01) (format #f (G_ "IR deferral capped: ~a") (fmt-amt pgbl-sav)) (format #f (G_ "Est. IR deferral: ~a") (fmt-amt pgbl-sav)))) "</div></div>\n"
           "  <div class='afp-kpi'><div class='afp-kpi-lbl' id='" wid "-kpi-irpf-lbl'>" (gnc:html-string-sanitize (format #f (G_ "Best IRPF (~a)") act-yr-key)) "</div>"
           "<div class='afp-kpi-val' id='" wid "-kpi-irpf'>" (gnc:html-string-sanitize (if (equal? rec-model "complete") (G_ "Complete") (G_ "Simplified"))) "</div>"
           "<div class='afp-kpi-sub' id='" wid "-kpi-irpf-sub'>" (gnc:html-string-sanitize (format #f (G_ "~a savings: ~a") (if (>= sav-comp 0) (G_ "Complete") (G_ "Simplified")) (fmt-amt (abs sav-comp)))) "</div></div>\n"
           "</div>\n"))
         (controls-html
          (if (not show-cashflow?)
              ""
              (string-append
               "<div class='afp-card'>\n"
               "  <div class='afp-card-hdr'>\n"
               "    <span class='afp-title' id='" wid "-sec1-title'>" (gnc:html-string-sanitize (format #f (G_ "1. Calendar Year ~a Income, Payroll, Cash-Flow & PGBL Plan (Editable)") act-yr-key)) "</span>\n"
               "    <div class='afp-toolbar'>\n"
               "      <label class='afp-chk'><input id='" wid "-auto-pgbl' type='checkbox' /> " (gnc:html-string-sanitize (G_ "Auto PGBL 12%")) "</label>\n"
               "      <button type='button' id='" wid "-reset-btn' class='afp-btn'>" (gnc:html-string-sanitize (G_ "Reset to Inferred")) "</button>\n"
               "    </div>\n"
               "  </div>\n"
               breakdown-html
               "  <div class='afp-fillbar'>\n"
               "    <span>" (gnc:html-string-sanitize (G_ "Quick Apply Across Planned Months:")) "</span>\n"
               "    <label>" (gnc:html-string-sanitize (G_ "Taxable:")) " <input id='" wid "-qinc' type='number' step='100' min='0' class='afp-num-inp' style='width:86px;' placeholder='—' /></label>\n"
               "    <label>" (gnc:html-string-sanitize (G_ "INSS/RPPS:")) " <input id='" wid "-qinss' type='number' step='50' min='0' class='afp-num-inp' style='width:78px;' placeholder='—' /></label>\n"
               "    <label>" (gnc:html-string-sanitize (G_ "IRRF:")) " <input id='" wid "-qirrf' type='number' step='50' min='0' class='afp-num-inp' style='width:78px;' placeholder='—' /></label>\n"
               "    <label>" (gnc:html-string-sanitize (G_ "Living:")) " <input id='" wid "-qexp' type='number' step='100' min='0' class='afp-num-inp' style='width:86px;' placeholder='—' /></label>\n"
               "    <button type='button' id='" wid "-qapply' class='afp-btn'>" (gnc:html-string-sanitize (G_ "Apply to Planned Months")) "</button>\n"
               "  </div>\n"
               "  <div id='" wid "-cashflow-wrap' style='overflow-x:auto;'></div>\n"
               "</div>\n")))
         (irpf-html
          (if (not show-irpf?)
              ""
              (string-append
               "<div class='afp-card'>\n"
               "  <div class='afp-card-hdr'>\n"
               "    <span class='afp-title' id='" wid "-sec2-title'>" (gnc:html-string-sanitize (format #f (G_ "2. PGBL 12% Ceiling & IRPF Complete vs Simplified (~a)") act-yr-key)) "</span>\n"
               "  </div>\n"
               "  <div id='" wid "-irpf-wrap'></div>\n"
               "</div>\n")))
         (js-script
          (string-append
           "(function() {\n"
           "var annualFinancialPlanData = " json-str ";\n"
           "// END_ANNUAL_FINANCIAL_PLAN_DATA\n"
           "var D = annualFinancialPlanData;\n"
           "var wid = '" wid "';\n"
           "var saveTimer = null;\n"
           "function el(id) { return document.getElementById(wid + '-' + id); }\n"
           "function clone(x) { return JSON.parse(JSON.stringify(x)); }\n"
           "var yearsData = D.years || {};\n"
           "var curYearKey = String(D.currentYearKey || D.refYear);\n"
           "var nxtYearKey = String(D.nextYearKey || (Number(curYearKey) + 1));\n"
           "var yearKeys = [curYearKey, nxtYearKey].filter(function(yk) { return !!yearsData[yk]; });\n"
           "var baseSettings = clone(D.baseSettings || D.settings || {});\n"
           "var curSettings = clone(D.settings || {});\n"
           "var activeYearMode = (curSettings.planningYear === 'next-year') ? 'next-year' : 'current-year';\n"
           "var activeYearKey = (activeYearMode === 'next-year' && yearsData[nxtYearKey]) ? nxtYearKey : curYearKey;\n"
           "var stateByYear = {};\n"
           "yearKeys.forEach(function(yk) {\n"
           "  var yb = yearsData[yk];\n"
           "  stateByYear[yk] = {\n"
           "    year: Number(yb.year),\n"
           "    yearKey: yk,\n"
           "    isCurrentYear: !!yb.isCurrentYear,\n"
           "    refMonthActualPgbl: Number(yb.refMonthActualPgbl) || 0,\n"
           "    baseMonths: clone(yb.baseMonths || []),\n"
           "    curMonths: clone(yb.currentMonths || yb.baseMonths || []),\n"
           "    baseIrpfInputs: clone(yb.baseIrpfInputs || {}),\n"
           "    curIrpfInputs: clone(yb.currentIrpfInputs || {}),\n"
           "    sim: yb.simulation,\n"
           "    irpf: clone(yb.irpf || {})\n"
           "  };\n"
           "});\n"
           "function activeState() { return stateByYear[activeYearKey] || stateByYear[curYearKey]; }\n"
           "\n"
           "function fmtCur(v) {\n"
           "  var sign = v < -0.004 ? '-' : '';\n"
           "  var av = Math.abs(Number(v) || 0);\n"
           "  if (typeof Intl === 'object' && Intl && typeof Intl.NumberFormat === 'function') {\n"
           "    try { return sign + av.toLocaleString(undefined, { style:'currency', currency:D.currencyIso }); } catch (e) {}\n"
           "  }\n"
           "  return sign + D.currencySymbol + ' ' + av.toFixed(2);\n"
           "}\n"
           "function escHtml(s) {\n"
           "  return String(s === null || s === undefined ? '' : s)\n"
           "    .replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/\"/g, '&quot;');\n"
           "}\n"
           "function syncOverrides() {\n"
           "  if (typeof D.reportId !== 'number') return;\n"
           "  if (!window.webkit || !window.webkit.messageHandlers || !window.webkit.messageHandlers.gncReportOption) return;\n"
           "  var ovr = { months: {}, irpfByYear: {}, settings: {} };\n"
           "  yearKeys.forEach(function(yk) {\n"
           "    var sy = stateByYear[yk];\n"
           "    for (var t = 0; t < sy.curMonths.length; t++) {\n"
           "      var cm = sy.curMonths[t], bm = sy.baseMonths[t] || {};\n"
           "      var md = {}, changed = false;\n"
           "      ['taxableIncome', 'exclusiveIncome', 'inssRpps', 'irrf', 'expenses', 'extraCash'].forEach(function(k) {\n"
           "        if (Math.abs((Number(cm[k]) || 0) - (Number(bm[k]) || 0)) > 0.005) { md[k] = Number(cm[k]) || 0; changed = true; }\n"
           "      });\n"
           "      if (cm.isActual) {\n"
           "        if (Math.abs((Number(cm.pgblActual) || 0) - (Number(bm.pgblActual) || 0)) > 0.005) { md.pgblActual = Number(cm.pgblActual) || 0; changed = true; }\n"
           "      } else if (cm.pgblOverride !== null && cm.pgblOverride !== undefined && cm.pgblOverride !== '') {\n"
           "        md.pgblOverride = Number(cm.pgblOverride); changed = true;\n"
           "      }\n"
           "      if (changed) ovr.months[cm.ym] = md;\n"
           "    }\n"
           "    var ci = sy.curIrpfInputs || {}, bi = sy.baseIrpfInputs || {};\n"
           "    var yo = {}, yc = false;\n"
           "    if (ci.manualGrossOverride) { yo.manualGrossOverride = true; yo.grossTaxable = Number(ci.grossTaxable) || 0; yc = true; }\n"
           "    if (ci.manualInssOverride) { yo.manualInssOverride = true; yo.inssAnnual = Number(ci.inssAnnual) || 0; yc = true; }\n"
           "    if (ci.manualIrrfOverride) { yo.manualIrrfOverride = true; yo.irrfWithheld = Number(ci.irrfWithheld) || 0; yc = true; }\n"
           "    if (ci.manualPgblYtdOverride) { yo.manualPgblYtdOverride = true; yo.pgblYtd = Number(ci.pgblYtd) || 0; yc = true; }\n"
           "    ['numDependents', 'healthExpenses', 'educationExpenses'].forEach(function(k) {\n"
           "      if (ci[k] !== null && ci[k] !== undefined && Math.abs((Number(ci[k]) || 0) - (Number(bi[k]) || 0)) > 0.005) {\n"
           "        yo[k] = Number(ci[k]) || 0; yc = true;\n"
           "      }\n"
           "    });\n"
           "    if (yc) ovr.irpfByYear[yk] = yo;\n"
           "  });\n"
           "  ['planningYear', 'autoPgbl'].forEach(function(k) {\n"
           "    if (curSettings[k] !== baseSettings[k]) ovr.settings[k] = curSettings[k];\n"
           "  });\n"
           "  var payloadStr = JSON.stringify(ovr);\n"
           "  if (saveTimer) clearTimeout(saveTimer);\n"
           "  saveTimer = setTimeout(function() {\n"
           "    window.webkit.messageHandlers.gncReportOption.postMessage(JSON.stringify({\n"
           "      reportId: D.reportId,\n"
           "      updates: [{ section: D.optSectionIrpf, name: D.optOverridesName, value: payloadStr }]\n"
           "    }));\n"
           "  }, 350);\n"
           "}\n"
           "\n"
           "function brIrpfTax(b) {\n"
           "  var x = Math.max(0, Number(b) || 0);\n"
           "  if (x <= 27110.40) return 0;\n"
           "  if (x <= 33919.80) return Math.max(0, 0.075 * x - 2033.28);\n"
           "  if (x <= 45012.60) return Math.max(0, 0.150 * x - 4577.28);\n"
           "  if (x <= 55976.16) return Math.max(0, 0.225 * x - 7953.24);\n"
           "  return Math.max(0, 0.275 * x - 10752.00);\n"
           "}\n"
           "function computeSingleYearIrpfJS(st, pgblPlannedYear) {\n"
           "  var inp = st.curIrpfInputs || {}, ms = st.curMonths || [];\n"
           "  var yrNum = Number(st.year), isCurYr = !!st.isCurrentYear;\n"
           "  var autoGross = ms.reduce(function(a, m) { return a + Math.max(0, Number(m.taxableIncome) || 0); }, 0);\n"
           "  var autoExcl = ms.reduce(function(a, m) { return a + Math.max(0, Number(m.exclusiveIncome) || 0); }, 0);\n"
           "  var autoInss = ms.reduce(function(a, m) { return a + Math.max(0, Number(m.inssRpps) || 0); }, 0);\n"
           "  var autoIrrf = ms.reduce(function(a, m) { return a + Math.max(0, Number(m.irrf) || 0); }, 0);\n"
           "  var actualPgblSum = ms.reduce(function(a, m) { return a + (m.isActual ? Math.max(0, Number(m.pgblActual) || 0) : 0); }, isCurYr ? st.refMonthActualPgbl : 0);\n"
           "  var gross = inp.manualGrossOverride ? Math.max(0, Number(inp.grossTaxable) || 0) : Math.max(0, autoGross);\n"
           "  inp.grossTaxable = gross;\n"
           "  var excl = Math.max(0, autoExcl); inp.exclusiveIncome = excl;\n"
           "  var inss = inp.manualInssOverride ? Math.max(0, Number(inp.inssAnnual) || 0) : Math.max(0, autoInss);\n"
           "  inp.inssAnnual = inss;\n"
           "  var irrf = inp.manualIrrfOverride ? Math.max(0, Number(inp.irrfWithheld) || 0) : Math.max(0, autoIrrf);\n"
           "  inp.irrfWithheld = irrf;\n"
           "  var pYtd = isCurYr ? (inp.manualPgblYtdOverride ? Math.max(0, Number(inp.pgblYtd) || 0) : Math.max(0, actualPgblSum)) : 0;\n"
           "  inp.pgblYtd = pYtd;\n"
           "  var pPlan = Math.max(0, Number(pgblPlannedYear) || 0);\n"
           "  var deps = Math.max(0, Math.round(Number(inp.numDependents) || 0));\n"
           "  var health = Math.max(0, Number(inp.healthExpenses) || 0);\n"
           "  var eduRaw = Math.max(0, Number(inp.educationExpenses) || 0);\n"
           "  var pLim = 0.12 * gross, pRem = Math.max(0, pLim - pYtd), pTot = pYtd + pPlan, pUsed = Math.min(pLim, pTot), pRemAfter = Math.max(0, pLim - pTot);\n"
           "  var depDed = 2275.08 * deps, eduCap = 3561.50 * (1 + deps), eduDed = Math.min(eduRaw, eduCap);\n"
           "  var totDedC = inss + depDed + health + eduDed + pUsed;\n"
           "  var baseC = Math.max(0, gross - totDedC), taxC = brIrpfTax(baseC);\n"
           "  var simpDed = Math.min(0.20 * gross, 16754.34), baseS = Math.max(0, gross - simpDed), taxS = brIrpfTax(baseS);\n"
           "  var taxNoPgbl = brIrpfTax(Math.max(0, gross - (totDedC - pUsed)));\n"
           "  return {\n"
           "    year: yrNum, isCurrentYear: isCurYr, refMonthActualPgbl: st.refMonthActualPgbl,\n"
           "    manualGrossOverride: !!inp.manualGrossOverride, manualInssOverride: !!inp.manualInssOverride,\n"
           "    manualIrrfOverride: !!inp.manualIrrfOverride, manualPgblYtdOverride: !!inp.manualPgblYtdOverride,\n"
           "    grossTaxable: gross, exclusiveIncome: excl, pgblYtd: pYtd, pgblPlanned: pPlan,\n"
           "    pgblLimit: pLim, pgblRemainingSpace: pRem, pgblRemainingAfterPlan: pRemAfter, pgblTotalYear: pTot,\n"
           "    pgblDeductibleUsed: pUsed, pgblExcess: Math.max(0, pTot - pLim),\n"
           "    inssAnnual: inss, numDependents: deps, depDeduction: depDed,\n"
           "    healthExpenses: health, educationExpenses: eduRaw, eduCap: eduCap, eduDeductible: eduDed,\n"
           "    totalDeductionsComplete: totDedC, baseComplete: baseC, taxComplete: taxC,\n"
           "    simplifiedDeduction: simpDed, baseSimplified: baseS, taxSimplified: taxS,\n"
           "    pgblTaxSaving: Math.max(0, taxNoPgbl - taxC),\n"
           "    recommendedModel: taxC < taxS ? 'complete' : 'simplified',\n"
           "    bestTax: Math.min(taxC, taxS), taxSavingsComplete: taxS - taxC,\n"
           "    irrfWithheld: irrf, netTaxDueComplete: taxC - irrf, netTaxDueSimplified: taxS - irrf\n"
           "  };\n"
           "}\n"
           "function recalcPlanJS() {\n"
           "  var st = activeState();\n"
           "  if (!st) return;\n"
           "  var allMonths = st.curMonths || [];\n"
           "  var curMonths = [];\n"
           "  allMonths.forEach(function(m) {\n"
           "    var taxInc = Math.max(0, Number(m.taxableIncome) || 0);\n"
           "    var exclInc = Math.max(0, Number(m.exclusiveIncome) || 0);\n"
           "    var inssM = Math.max(0, Number(m.inssRpps) || 0);\n"
           "    var irrfM = Math.max(0, Number(m.irrf) || 0);\n"
           "    var expM = Math.max(0, Number(m.expenses) || 0);\n"
           "    var extraM = Number(m.extraCash) || 0;\n"
           "    m.income = taxInc + exclInc;\n"
           "    m.netIncome = Math.max(0, m.income - inssM - irrfM);\n"
           "    m.investableCash = m.isActual ? 0 : Math.max(0, m.netIncome - expM + extraM);\n"
           "    if (!m.isActual) curMonths.push(m);\n"
           "  });\n"
           "  var H = curMonths.length;\n"
           "  var baseRoom = computeSingleYearIrpfJS(st, 0).pgblRemainingSpace;\n"
           "  var autoPgbl = !!curSettings.autoPgbl;\n"
           "  var manSum = 0;\n"
           "  for (var u = 0; u < H; u++) {\n"
           "    var mo = curMonths[u].pgblOverride;\n"
           "    if (mo !== null && mo !== undefined && mo !== '') manSum += Math.max(0, Number(mo) || 0);\n"
           "  }\n"
           "  var autoRoom = Math.max(0, baseRoom - manSum);\n"
           "  var rows = [];\n"
           "  var totInc = 0, totInss = 0, totIrrf = 0, totNet = 0, totExp = 0, totInv = 0, totPgbl = 0, totOther = 0;\n"
           "  for (var t = 0; t < H; t++) {\n"
           "    var cm = curMonths[t];\n"
           "    var inv = cm.investableCash;\n"
           "    var hasMan = (cm.pgblOverride !== null && cm.pgblOverride !== undefined && cm.pgblOverride !== '');\n"
           "    var pAlloc = 0;\n"
           "    if (hasMan) {\n"
           "      pAlloc = Math.max(0, Number(cm.pgblOverride) || 0);\n"
           "    } else if (autoPgbl && autoRoom > 1e-6) {\n"
           "      var remAutoY = 0;\n"
           "      for (var v = t; v < H; v++) {\n"
           "        var mv = curMonths[v].pgblOverride;\n"
           "        if (!(mv !== null && mv !== undefined && mv !== '')) remAutoY++;\n"
           "      }\n"
           "      pAlloc = Math.min(inv, autoRoom / Math.max(1, remAutoY));\n"
           "      autoRoom = Math.max(0, autoRoom - pAlloc);\n"
           "    }\n"
           "    var otherM = Math.max(0, inv - pAlloc);\n"
           "    totInc += cm.income; totInss += (Number(cm.inssRpps) || 0); totIrrf += (Number(cm.irrf) || 0);\n"
           "    totNet += cm.netIncome; totExp += (Number(cm.expenses) || 0); totInv += inv;\n"
           "    totPgbl += pAlloc; totOther += otherM;\n"
           "    rows.push({\n"
           "      ym: cm.ym, year: Number(st.year),\n"
           "      taxableIncome: Number(cm.taxableIncome) || 0, exclusiveIncome: Number(cm.exclusiveIncome) || 0,\n"
           "      income: cm.income, inssRpps: Number(cm.inssRpps) || 0, irrf: Number(cm.irrf) || 0,\n"
           "      netIncome: cm.netIncome, expenses: Number(cm.expenses) || 0,\n"
           "      ccInstallments: Number(cm.ccInstallments) || 0, extraCash: Number(cm.extraCash) || 0,\n"
           "      investableCash: inv, pgblPlanned: pAlloc, otherPlanned: otherM\n"
           "    });\n"
           "  }\n"
           "  st.sim = {\n"
           "    horizonMonths: H, totalIncome: totInc, totalInssRpps: totInss, totalIrrf: totIrrf,\n"
           "    totalNetIncome: totNet, totalExpenses: totExp, totalInvestable: totInv,\n"
           "    totalPgblPlanned: totPgbl, totalOtherPlanned: totOther, months: rows\n"
           "  };\n"
           "  st.irpf = computeSingleYearIrpfJS(st, totPgbl);\n"
           "}\n"
           "\n"
           "function buildCashflowTableOnce() {\n"
           "  var cw = el('cashflow-wrap');\n"
           "  if (!cw) return;\n"
           "  var st = activeState(), allM = st.curMonths || [], mRows = (st.sim && st.sim.months) ? st.sim.months : [];\n"
           "  var simByYm = {}; mRows.forEach(function(mr) { simByYm[mr.ym] = mr; });\n"
           "  var h = \"<table class='afp-tbl'><thead><tr>\" +\n"
           "    \"<th>Month</th><th>Status</th><th class='afp-num'>Taxable Income</th><th class='afp-num'>13th / PLR (Excl.)</th>\" +\n"
           "    \"<th class='afp-num'>INSS / RPPS</th><th class='afp-num'>IRRF (Withheld)</th>\" +\n"
           "    \"<th class='afp-num'>Living Expenses</th><th class='afp-num'>CC Installments (Ref.)</th>\" +\n"
           "    \"<th class='afp-num'>Extra Cash</th><th class='afp-num'>Investable Cash</th>\" +\n"
           "    \"<th class='afp-num'>PGBL (Actual / Planned)</th></tr></thead><tbody>\";\n"
           "  allM.forEach(function(m, idx) {\n"
           "    var isAct = !!m.isActual, mr = simByYm[m.ym] || null;\n"
           "    var invAmt = isAct ? 0 : (mr ? mr.investableCash : (m.investableCash || 0));\n"
           "    var rowCls = isAct ? 'afp-row-actual' : '';\n"
           "    var badge = isAct ? \"<span class='afp-badge afp-b-actual'>Actual</span>\" : \"<span class='afp-badge afp-b-plan'>Planned</span>\";\n"
           "    var pOvr = m.pgblOverride;\n"
           "    var pValAttr = (pOvr !== null && pOvr !== undefined && pOvr !== '') ? pOvr : '';\n"
           "    var pgblCell = isAct\n"
           "      ? (\"<input class='afp-cell-inp' id='\" + wid + \"-pgbl-inp-\" + idx + \"' data-row='\" + idx + \"' data-field='pgblActual' type='number' step='100' value='\" + (Number(m.pgblActual) || 0).toFixed(2) + \"' />\")\n"
           "      : (\"<input class='afp-cell-inp' id='\" + wid + \"-pgbl-inp-\" + idx + \"' data-row='\" + idx + \"' data-field='pgblOverride' type='number' step='100' placeholder='Auto \" + (mr ? mr.pgblPlanned : 0).toFixed(0) + \"' value='\" + escHtml(pValAttr) + \"' />\");\n"
           "    h += \"<tr class='\" + rowCls + \"'><td class='afp-bold'>\" + escHtml(m.ym) + \"</td><td>\" + badge + \"</td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='taxableIncome' type='number' step='100' value='\" + (Number(m.taxableIncome) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='exclusiveIncome' type='number' step='100' value='\" + (Number(m.exclusiveIncome) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='inssRpps' type='number' step='50' value='\" + (Number(m.inssRpps) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='irrf' type='number' step='50' value='\" + (Number(m.irrf) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='expenses' type='number' step='100' value='\" + (Number(m.expenses) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num afp-muted'>\" + fmtCur(m.ccInstallments || 0) + \"</td>\" +\n"
           "      \"<td class='afp-num'><input class='afp-cell-inp' data-row='\" + idx + \"' data-field='extraCash' type='number' step='100' value='\" + (Number(m.extraCash) || 0).toFixed(2) + \"' /></td>\" +\n"
           "      \"<td class='afp-num \" + (isAct ? 'afp-muted' : 'afp-bold') + \"' id='\" + wid + \"-inv-\" + idx + \"'>\" + (isAct ? '—' : fmtCur(invAmt)) + \"</td>\" +\n"
           "      \"<td class='afp-num'>\" + pgblCell + \"</td></tr>\";\n"
           "  });\n"
           "  h += \"</tbody><tfoot><tr class='afp-total'><td>Total (\" + escHtml(st.yearKey) + \")</td><td></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-tax'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-excl'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-inss'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-irrf'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-exp'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-cc'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-ext'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-inv'></td>\" +\n"
           "    \"<td class='afp-num' id='\" + wid + \"-cf-tot-pgbl'></td></tr></tfoot></table>\";\n"
           "  cw.innerHTML = h;\n"
           "  var inps = cw.querySelectorAll('.afp-cell-inp');\n"
           "  var handleCellEdit = function(inp) {\n"
           "    var stCur = activeState();\n"
           "    var r = Number(inp.getAttribute('data-row')), f = inp.getAttribute('data-field');\n"
           "    if (f === 'pgblOverride') stCur.curMonths[r].pgblOverride = inp.value.trim() === '' ? null : Math.max(0, Number(inp.value) || 0);\n"
           "    else if (f === 'pgblActual') {\n"
           "      stCur.curMonths[r].pgblActual = Math.max(0, Number(inp.value) || 0);\n"
           "      if (stCur.curIrpfInputs) stCur.curIrpfInputs.manualPgblYtdOverride = false;\n"
           "    } else {\n"
           "      stCur.curMonths[r][f] = f === 'extraCash' ? (Number(inp.value) || 0) : Math.max(0, Number(inp.value) || 0);\n"
           "    }\n"
           "    if (f === 'taxableIncome' || f === 'inssRpps' || f === 'irrf') {\n"
           "      var ovKey = f === 'taxableIncome' ? 'manualGrossOverride' : (f === 'inssRpps' ? 'manualInssOverride' : 'manualIrrfOverride');\n"
           "      if (stCur.curIrpfInputs) stCur.curIrpfInputs[ovKey] = false;\n"
           "    }\n"
           "    recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "  };\n"
           "  for (var j = 0; j < inps.length; j++) {\n"
           "    inps[j].oninput = function() { handleCellEdit(this); };\n"
           "    inps[j].onchange = function() { handleCellEdit(this); };\n"
           "  }\n"
           "  updateCashflowCellsInPlace();\n"
           "}\n"
           "function updateCashflowCellsInPlace() {\n"
           "  var st = activeState(), allM = st.curMonths || [], mRows = (st.sim && st.sim.months) ? st.sim.months : [];\n"
           "  var simByYm = {}; mRows.forEach(function(mr) { simByYm[mr.ym] = mr; });\n"
           "  var sTax = 0, sExcl = 0, sInss = 0, sIrrf = 0, sExp = 0, sCc = 0, sExt = 0, sInv = 0, sPg = 0;\n"
           "  allM.forEach(function(m, idx) {\n"
           "    var isAct = !!m.isActual, mr = simByYm[m.ym] || null;\n"
           "    sTax += Number(m.taxableIncome) || 0; sExcl += Number(m.exclusiveIncome) || 0;\n"
           "    sInss += Number(m.inssRpps) || 0; sIrrf += Number(m.irrf) || 0;\n"
           "    sExp += Number(m.expenses) || 0; sCc += Number(m.ccInstallments) || 0; sExt += Number(m.extraCash) || 0;\n"
           "    if (!isAct) sInv += (mr ? mr.investableCash : (m.investableCash || 0));\n"
           "    sPg += isAct ? (Number(m.pgblActual) || 0) : (mr ? (mr.pgblPlanned || 0) : 0);\n"
           "    var invCell = el('inv-' + idx);\n"
           "    if (invCell) invCell.textContent = isAct ? '—' : fmtCur(mr ? mr.investableCash : (m.investableCash || 0));\n"
           "    var pInp = el('pgbl-inp-' + idx);\n"
           "    if (pInp && !isAct) {\n"
           "      pInp.placeholder = 'Auto ' + (mr ? mr.pgblPlanned : 0).toFixed(0);\n"
           "      pInp.classList.toggle('afp-cell-warn', (st.irpf.pgblExcess || 0) > 0.01);\n"
           "    }\n"
           "  });\n"
           "  if (el('cf-tot-tax')) {\n"
           "    el('cf-tot-tax').textContent = fmtCur(sTax); el('cf-tot-excl').textContent = fmtCur(sExcl);\n"
           "    el('cf-tot-inss').textContent = fmtCur(sInss); el('cf-tot-irrf').textContent = fmtCur(sIrrf);\n"
           "    el('cf-tot-exp').textContent = fmtCur(sExp); el('cf-tot-cc').textContent = fmtCur(sCc);\n"
           "    el('cf-tot-ext').textContent = fmtCur(sExt); el('cf-tot-inv').textContent = fmtCur(sInv);\n"
           "    el('cf-tot-pgbl').textContent = fmtCur(sPg);\n"
           "  }\n"
           "}\n"
           "function renderOutputs() {\n"
           "  var st = activeState(), sim = st.sim, ir = st.irpf || {}, allM = st.curMonths || [];\n"
           "  if (el('sec1-title')) el('sec1-title').textContent = '1. Calendar Year ' + st.yearKey + ' Income, Payroll, Cash-Flow & PGBL Plan (Editable)';\n"
           "  if (el('sec2-title')) el('sec2-title').textContent = '2. PGBL 12% Ceiling & IRPF Complete vs Simplified (' + st.yearKey + ')';\n"
           "  var kInc = el('kpi-inc');\n"
           "  if (kInc) {\n"
           "    var annInc = allM.reduce(function(a, m) { return a + (Number(m.income) || 0); }, 0);\n"
           "    var annNet = allM.reduce(function(a, m) { return a + (Number(m.netIncome) || 0); }, 0);\n"
           "    var annExp = allM.reduce(function(a, m) { return a + (Number(m.expenses) || 0); }, 0);\n"
           "    el('kpi-inc-lbl').textContent = st.yearKey + ' Expected Income';\n"
           "    kInc.textContent = fmtCur(annInc);\n"
           "    el('kpi-inc-sub').textContent = 'Net: ' + fmtCur(annNet) + ' | Living: ' + fmtCur(annExp);\n"
           "    el('kpi-inv-lbl').textContent = 'Forward Investable (' + st.yearKey + ')';\n"
           "    kInc && (el('kpi-inv').textContent = fmtCur(sim.totalInvestable));\n"
           "    var sr = sim.totalIncome > 1e-6 ? 100 * sim.totalInvestable / sim.totalIncome : 0;\n"
           "    el('kpi-inv-sub').textContent = 'Savings rate: ' + sr.toFixed(1) + '% | PGBL: ' + fmtCur(sim.totalPgblPlanned || 0);\n"
           "    el('kpi-pgbl-lbl').textContent = 'PGBL 12% Room (' + st.yearKey + ')';\n"
           "    var pExc = ir.pgblExcess || 0;\n"
           "    var pRemAft = ir.pgblRemainingAfterPlan !== undefined ? ir.pgblRemainingAfterPlan : (ir.pgblRemainingSpace || 0);\n"
           "    el('kpi-pgbl').textContent = pExc > 0.01 ? ('Over 12% by ' + fmtCur(pExc)) : fmtCur(pRemAft);\n"
           "    el('kpi-pgbl-sub').textContent = (pExc > 0.01 ? 'IR deferral capped: ' : 'Est. IR deferral: ') + fmtCur(ir.pgblTaxSaving || 0);\n"
           "    el('kpi-irpf-lbl').textContent = 'Best IRPF (' + st.yearKey + ')';\n"
           "    el('kpi-irpf').textContent = ir.recommendedModel === 'complete' ? 'Complete' : 'Simplified';\n"
           "    el('kpi-irpf-sub').textContent = ((ir.taxSavingsComplete || 0) >= 0 ? 'Complete' : 'Simplified') + ' savings: ' + fmtCur(Math.abs(ir.taxSavingsComplete || 0));\n"
           "  }\n"
           "  var iw = el('irpf-wrap');\n"
           "  if (iw) {\n"
           "    var fillPct = ir.pgblLimit > 1e-6 ? Math.min(100, 100 * (ir.pgblTotalYear / ir.pgblLimit)) : 0;\n"
           "    var overPgbl = (ir.pgblExcess || 0) > 0.01;\n"
           "    var basisBadge = \" <span class='afp-badge afp-b-ok'>= Sec. 1 \" + escHtml(st.yearKey) + \" Total</span>\";\n"
           "    var grossAutoBtn = ir.manualGrossOverride ? \" <button type='button' id='\" + wid + \"-gross-auto' class='afp-mini-btn'>Auto</button>\" : '';\n"
           "    var inssAutoBtn = ir.manualInssOverride ? \" <button type='button' id='\" + wid + \"-inss-auto' class='afp-mini-btn'>Auto</button>\" : '';\n"
           "    var irrfAutoBtn = ir.manualIrrfOverride ? \" <button type='button' id='\" + wid + \"-irrf-auto' class='afp-mini-btn'>Auto</button>\" : '';\n"
           "    var pgblYtdAutoBtn = (ir.isCurrentYear && ir.manualPgblYtdOverride) ? \" <button type='button' id='\" + wid + \"-pgblytd-auto' class='afp-mini-btn'>Auto</button>\" : '';\n"
           "    var pRemAft = ir.pgblRemainingAfterPlan !== undefined ? ir.pgblRemainingAfterPlan : Math.max(0, (ir.pgblLimit || 0) - (ir.pgblTotalYear || 0));\n"
           "    var excessWarnHtml = overPgbl ? (\"<div class='afp-warn-box' style='margin-bottom:8px;'>Exceeds 12% legal ceiling for \" + escHtml(st.yearKey) + \" by <b>\" + fmtCur(ir.pgblExcess) + \"</b> (YTD + Planned = \" + fmtCur(ir.pgblTotalYear || 0) + \" vs Cap \" + fmtCur(ir.pgblLimit || 0) + \"). Excess above 12% is NOT tax-deductible; IR deferral is strictly capped at <b>\" + fmtCur(ir.pgblDeductibleUsed || 0) + \"</b>.</div>\") : '';\n"
           "    var hi = \"<div class='afp-irpf-grid'>\" +\n"
           "      \"<div class='afp-subcard'><div class='afp-subtitle'>PGBL 12% Deductible Ceiling (Year \" + escHtml(st.yearKey) + \")\" + basisBadge + \"</div>\" +\n"
           "      \"<div class='afp-pbar-lg'><div class='afp-pfill-lg\" + (overPgbl ? \" afp-pfill-over\" : \"\") + \"' style='width:\" + fillPct.toFixed(1) + \"%;'></div></div>\" +\n"
           "      excessWarnHtml +\n"
           "      \"<div class='afp-kv-grid'>\" +\n"
           "      \"<div>Taxable Annual Base: <b>\" + fmtCur(ir.grossTaxable || 0) + \"</b></div>\" +\n"
           "      \"<div>13th / PLR (Excluded): <b>\" + fmtCur(ir.exclusiveIncome || 0) + \"</b></div>\" +\n"
           "      \"<div>12% Legal Cap: <b>\" + fmtCur(ir.pgblLimit || 0) + \"</b></div>\" +\n"
           "      \"<div>PGBL YTD Paid: <b>\" + fmtCur(ir.pgblYtd || 0) + \"</b></div>\" +\n"
           "      \"<div>Planned in \" + escHtml(st.yearKey) + \": <b>\" + fmtCur(ir.pgblPlanned || 0) + \"</b></div>\" +\n"
           "      \"<div>Deductible Used (&lt;= 12%): <b>\" + fmtCur(ir.pgblDeductibleUsed || 0) + \"</b> (Remaining: <b>\" + fmtCur(pRemAft) + \"</b>)</div>\" +\n"
           "      \"<div>Est. IR Deferral (capped 12%): <b>\" + fmtCur(ir.pgblTaxSaving || 0) + \"</b></div>\" +\n"
           "      \"</div>\" +\n"
           "      \"<div class='afp-irpf-inputs'>\" +\n"
           "      \"<label><span>Gross Taxable\" + grossAutoBtn + \"</span><input class='afp-irpf-inp' data-if='grossTaxable' type='number' step='500' value='\" + (ir.grossTaxable || 0).toFixed(2) + \"' /></label>\" +\n"
           "      \"<label><span>INSS / RPPS Annual\" + inssAutoBtn + \"</span><input class='afp-irpf-inp' data-if='inssAnnual' type='number' step='100' value='\" + (ir.inssAnnual || 0).toFixed(2) + \"' /></label>\" +\n"
           "      \"<label><span>IRRF Withheld\" + irrfAutoBtn + \"</span><input class='afp-irpf-inp' data-if='irrfWithheld' type='number' step='100' value='\" + (ir.irrfWithheld || 0).toFixed(2) + \"' /></label>\" +\n"
           "      \"<label><span>PGBL YTD Paid\" + pgblYtdAutoBtn + \"</span><input class='afp-irpf-inp' data-if='pgblYtd' type='number' step='100' value='\" + (ir.pgblYtd || 0).toFixed(2) + \"'\" + (ir.isCurrentYear ? \"\" : \" disabled='disabled'\") + \" /></label>\" +\n"
           "      \"<label>Dependents <input class='afp-irpf-inp' data-if='numDependents' type='number' step='1' min='0' value='\" + (ir.numDependents || 0) + \"' /></label>\" +\n"
           "      \"<label>Medical Exp. <input class='afp-irpf-inp' data-if='healthExpenses' type='number' step='100' value='\" + (ir.healthExpenses || 0).toFixed(2) + \"' /></label>\" +\n"
           "      \"<label>Education Exp. <input class='afp-irpf-inp' data-if='educationExpenses' type='number' step='100' value='\" + (ir.educationExpenses || 0).toFixed(2) + \"' /></label>\" +\n"
           "      \"</div></div>\" +\n"
           "      \"<div class='afp-subcard'><div class='afp-subtitle'>IRPF Complete vs Simplified — \" + escHtml(st.yearKey) + \" <span class='afp-badge afp-b-ok'>Best: \" + (ir.recommendedModel === 'complete' ? 'Complete' : 'Simplified') + \"</span></div>\" +\n"
           "      \"<table class='afp-tbl'><thead><tr><th>Metric</th><th class='afp-num'>Complete</th><th class='afp-num'>Simplified</th></tr></thead><tbody>\" +\n"
           "      \"<tr><td>Taxable Base</td><td class='afp-num'>\" + fmtCur(ir.grossTaxable || 0) + \"</td><td class='afp-num'>\" + fmtCur(ir.grossTaxable || 0) + \"</td></tr>\" +\n"
           "      \"<tr><td>Deductions Applied</td><td class='afp-num'>\" + fmtCur(ir.totalDeductionsComplete || 0) + \"</td><td class='afp-num'>\" + fmtCur(ir.simplifiedDeduction || 0) + \"</td></tr>\" +\n"
           "      \"<tr><td>Calculation Base</td><td class='afp-num'>\" + fmtCur(ir.baseComplete || 0) + \"</td><td class='afp-num'>\" + fmtCur(ir.baseSimplified || 0) + \"</td></tr>\" +\n"
           "      \"<tr class='afp-total'><td>Estimated Annual IR</td><td class='afp-num'>\" + fmtCur(ir.taxComplete || 0) + \"</td><td class='afp-num'>\" + fmtCur(ir.taxSimplified || 0) + \"</td></tr>\" +\n"
           "      \"<tr><td>Net IR Due / (Refund)</td><td class='afp-num'>\" + fmtCur(ir.netTaxDueComplete || 0) + \"</td><td class='afp-num'>\" + fmtCur(ir.netTaxDueSimplified || 0) + \"</td></tr>\" +\n"
           "      \"</tbody></table></div></div>\";\n"
           "    iw.innerHTML = hi;\n"
           "    var gAuto = el('gross-auto');\n"
           "    if (gAuto) gAuto.onclick = function() {\n"
           "      if (st.curIrpfInputs) st.curIrpfInputs.manualGrossOverride = false;\n"
           "      recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "    };\n"
           "    var iAuto = el('inss-auto');\n"
           "    if (iAuto) iAuto.onclick = function() {\n"
           "      if (st.curIrpfInputs) st.curIrpfInputs.manualInssOverride = false;\n"
           "      recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "    };\n"
           "    var rAuto = el('irrf-auto');\n"
           "    if (rAuto) rAuto.onclick = function() {\n"
           "      if (st.curIrpfInputs) st.curIrpfInputs.manualIrrfOverride = false;\n"
           "      recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "    };\n"
           "    var pyAuto = el('pgblytd-auto');\n"
           "    if (pyAuto) pyAuto.onclick = function() {\n"
           "      if (st.curIrpfInputs) st.curIrpfInputs.manualPgblYtdOverride = false;\n"
           "      recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "    };\n"
           "    var iinps = iw.querySelectorAll('.afp-irpf-inp');\n"
           "    for (var k = 0; k < iinps.length; k++) {\n"
           "      iinps[k].onchange = function() {\n"
           "        var fk = this.getAttribute('data-if'), val = Math.max(0, Number(this.value) || 0);\n"
           "        if (!st.curIrpfInputs) st.curIrpfInputs = {};\n"
           "        st.curIrpfInputs[fk] = fk === 'numDependents' ? Math.round(val) : val;\n"
           "        if (fk === 'grossTaxable') st.curIrpfInputs.manualGrossOverride = true;\n"
           "        if (fk === 'inssAnnual') st.curIrpfInputs.manualInssOverride = true;\n"
           "        if (fk === 'irrfWithheld') st.curIrpfInputs.manualIrrfOverride = true;\n"
           "        if (fk === 'pgblYtd') st.curIrpfInputs.manualPgblYtdOverride = true;\n"
           "        recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides();\n"
           "      };\n"
           "    }\n"
           "  }\n"
           "}\n"
           "\n"
           "function switchYearMode(mode) {\n"
           "  var targetKey = (mode === 'next-year' && stateByYear[nxtYearKey]) ? nxtYearKey : curYearKey;\n"
           "  activeYearMode = (targetKey === nxtYearKey) ? 'next-year' : 'current-year';\n"
           "  activeYearKey = targetKey;\n"
           "  curSettings.planningYear = activeYearMode;\n"
           "  if (el('yr-cur')) el('yr-cur').classList.toggle('active', activeYearMode === 'current-year');\n"
           "  if (el('yr-nxt')) el('yr-nxt').classList.toggle('active', activeYearMode === 'next-year');\n"
           "  recalcPlanJS();\n"
           "  buildCashflowTableOnce();\n"
           "  renderOutputs();\n"
           "  syncOverrides();\n"
           "}\n"
           "if (el('yr-cur')) el('yr-cur').onclick = function() { switchYearMode('current-year'); };\n"
           "if (el('yr-nxt')) el('yr-nxt').onclick = function() { switchYearMode('next-year'); };\n"
           "\n"
           "if (el('auto-pgbl')) {\n"
           "  el('auto-pgbl').checked = !!curSettings.autoPgbl;\n"
           "  el('auto-pgbl').onchange = function() { curSettings.autoPgbl = this.checked; recalcPlanJS(); renderOutputs(); updateCashflowCellsInPlace(); syncOverrides(); };\n"
           "}\n"
           "if (el('reset-btn')) {\n"
           "  el('reset-btn').onclick = function() {\n"
           "    yearKeys.forEach(function(yk) {\n"
           "      stateByYear[yk].curMonths = clone(stateByYear[yk].baseMonths);\n"
           "      stateByYear[yk].curIrpfInputs = clone(stateByYear[yk].baseIrpfInputs);\n"
           "    });\n"
           "    curSettings = clone(baseSettings);\n"
           "    activeYearMode = (curSettings.planningYear === 'next-year' && stateByYear[nxtYearKey]) ? 'next-year' : 'current-year';\n"
           "    activeYearKey = (activeYearMode === 'next-year') ? nxtYearKey : curYearKey;\n"
           "    if (el('yr-cur')) el('yr-cur').classList.toggle('active', activeYearMode === 'current-year');\n"
           "    if (el('yr-nxt')) el('yr-nxt').classList.toggle('active', activeYearMode === 'next-year');\n"
           "    if (el('auto-pgbl')) el('auto-pgbl').checked = !!curSettings.autoPgbl;\n"
           "    recalcPlanJS(); buildCashflowTableOnce(); renderOutputs(); syncOverrides();\n"
           "  };\n"
           "}\n"
           "if (el('qapply')) {\n"
           "  el('qapply').onclick = function() {\n"
           "    var st = activeState();\n"
           "    var qi = el('qinc').value.trim(), qinss = el('qinss').value.trim(), qirrf = el('qirrf').value.trim(), qe = el('qexp').value.trim();\n"
           "    (st.curMonths || []).forEach(function(m) {\n"
           "      if (m.isActual) return;\n"
           "      if (qi !== '') m.taxableIncome = Math.max(0, Number(qi) || 0);\n"
           "      if (qinss !== '') m.inssRpps = Math.max(0, Number(qinss) || 0);\n"
           "      if (qirrf !== '') m.irrf = Math.max(0, Number(qirrf) || 0);\n"
           "      if (qe !== '') m.expenses = Math.max(0, Number(qe) || 0);\n"
           "    });\n"
           "    if (st.curIrpfInputs) {\n"
           "      if (qi !== '') st.curIrpfInputs.manualGrossOverride = false;\n"
           "      if (qinss !== '') st.curIrpfInputs.manualInssOverride = false;\n"
           "      if (qirrf !== '') st.curIrpfInputs.manualIrrfOverride = false;\n"
           "    }\n"
           "    recalcPlanJS(); buildCashflowTableOnce(); renderOutputs(); syncOverrides();\n"
           "  };\n"
           "}\n"
           "buildCashflowTableOnce();\n"
           "renderOutputs();\n"
           "})();\n")))
    (gnc:make-html-text
     (string-append
      "<style type='text/css'>\n"
      ".afp-wrap { box-sizing:border-box; font-family:sans-serif; color:#1f2937; margin:8px 0 20px 0; width:100%; }\n"
      ".afp-yearbar { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:10px; border:1px solid #bfdbfe; background:#eff6ff; border-radius:6px; padding:8px 12px; margin-bottom:12px; }\n"
      ".afp-details { margin-bottom:10px; padding:6px 10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; font-size:0.82em; color:#475569; }\n"
      ".afp-details summary { cursor:pointer; font-weight:600; color:#334155; }\n"
      ".afp-det-body { margin-top:6px; line-height:1.4; }\n"
      ".afp-kpi-grid { display:flex; flex-wrap:wrap; gap:10px; margin-bottom:14px; }\n"
      ".afp-kpi { flex:1 1 180px; border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:10px 12px; }\n"
      ".afp-kpi-lbl { font-size:0.76em; color:#64748b; font-weight:600; text-transform:uppercase; }\n"
      ".afp-kpi-val { font-size:1.15em; font-weight:700; color:#0f172a; margin:3px 0; }\n"
      ".afp-kpi-sub { font-size:0.79em; color:#475569; }\n"
      ".afp-card { border:1px solid #d9dee3; border-radius:6px; background:#fffdf6; padding:12px 14px; margin-bottom:16px; }\n"
      ".afp-card-hdr { display:flex; flex-wrap:wrap; align-items:center; justify-content:space-between; gap:8px; margin-bottom:10px; }\n"
      ".afp-title { font-weight:600; font-size:1.03em; color:#0f172a; margin-bottom:8px; }\n"
      ".afp-toolbar, .afp-fillbar, .afp-mode-bar { display:flex; flex-wrap:wrap; align-items:center; gap:8px; font-size:0.84em; }\n"
      ".afp-fillbar { margin-bottom:10px; padding:6px 10px; background:#f8fafc; border:1px solid #e2e8f0; border-radius:4px; }\n"
      ".afp-num-inp, .afp-cell-inp, .afp-irpf-inp { border:1px solid #cbd5e1; border-radius:4px; padding:3px 6px; font-size:0.90em; background:#ffffff; }\n"
      ".afp-cell-inp { width:92px; text-align:right; }\n"
      ".afp-btn { border:1px solid #cbd5e1; border-radius:4px; background:#ffffff; color:#334155; padding:4px 10px; font-size:0.84em; font-weight:600; cursor:pointer; }\n"
      ".afp-btn.active { background:#1e293b; color:#ffffff; border-color:#1e293b; }\n"
      ".afp-mini-btn { border:1px solid #94a3b8; border-radius:3px; background:#f1f5f9; color:#1e293b; padding:1px 5px; font-size:0.85em; cursor:pointer; margin-left:4px; }\n"
      ".afp-tbl { width:100%; border-collapse:collapse; font-size:0.86em; background:#ffffff; border:1px solid #e5e7eb; }\n"
      ".afp-tbl th { background:#f8fafc; color:#334155; text-align:left; padding:6px 8px; border-bottom:1px solid #cbd5e1; white-space:nowrap; }\n"
      ".afp-tbl td { padding:5px 8px; border-bottom:1px solid #f1f5f9; }\n"
      ".afp-tbl th.afp-num, .afp-tbl td.afp-num { text-align:right; white-space:nowrap; }\n"
      ".afp-row-actual td { background:#f8fafc; color:#475569; }\n"
      ".afp-total td { font-weight:700; background:#f8fafc; border-top:1px solid #cbd5e1; }\n"
      ".afp-bold { font-weight:600; }\n"
      ".afp-muted { color:#64748b; }\n"
      ".afp-badge { display:inline-block; padding:2px 7px; border-radius:3px; font-size:0.78em; font-weight:600; }\n"
      ".afp-b-actual { background:#e2e8f0; color:#334155; }\n"
      ".afp-b-plan { background:#dbeafe; color:#1e40af; }\n"
      ".afp-b-ok { background:#dcfce7; color:#166534; }\n"
      ".afp-warn-box { padding:9px 12px; background:#fffbeb; border:1px solid #fcd34d; color:#92400e; border-radius:6px; margin-bottom:10px; }\n"
      ".afp-irpf-grid { display:flex; flex-wrap:wrap; gap:14px; }\n"
      ".afp-subcard { flex:1 1 320px; border:1px solid #e2e8f0; border-radius:6px; background:#ffffff; padding:10px 12px; }\n"
      ".afp-subtitle { font-weight:600; margin-bottom:8px; color:#0f172a; }\n"
      ".afp-pbar-lg { width:100%; height:10px; background:#e2e8f0; border-radius:5px; overflow:hidden; margin-bottom:8px; }\n"
      ".afp-pfill-lg { height:100%; background:#2563eb; }\n"
      ".afp-pfill-over { background:#dc2626 !important; }\n"
      ".afp-cell-warn { border-color:#f59e0b !important; background:#fffbeb !important; }\n"
      ".afp-kv-grid { display:grid; grid-template-columns:repeat(auto-fit, minmax(210px, 1fr)); gap:4px 10px; font-size:0.86em; margin-bottom:10px; }\n"
      ".afp-irpf-inputs { display:grid; grid-template-columns:repeat(auto-fit, minmax(150px, 1fr)); gap:8px; font-size:0.82em; }\n"
      ".afp-irpf-inputs label { display:flex; flex-direction:column; gap:2px; color:#475569; }\n"
      "</style>\n"
      "<div class='afp-wrap' id='" wid "-wrap'>\n"
      year-bar-html kpi-html controls-html irpf-html
      "</div>\n"
      "<script type='text/javascript'>\n"
      js-script
      "</script>\n"))))

(define (afp-renderer report-obj export-type)
  (let* ((options (gnc:report-options report-obj))
         (report-id (gnc:report-id report-obj))
         (get-option (lambda (section name)
                       (gnc-optiondb-lookup-value (gnc:optiondb options) section name)))
         (ref-date (gnc:date-option-absolute-time
                    (get-option gnc:pagename-general optname-ref-date)))
         (report-currency (get-option gnc:pagename-general optname-report-currency))
         (price-source (get-option gnc:pagename-general optname-price-source))
         (report-title (get-option gnc:pagename-general gnc:optname-reportname))
         (planning-year-opt (get-option gnc:pagename-general optname-planning-year))
         (auto-pgbl? (get-option gnc:pagename-general optname-auto-pgbl))
         (inc-invest? (get-option gnc:pagename-general optname-inc-invest))
         (income-accts (get-option gnc:pagename-accounts optname-income-accounts))
         (expense-accts (get-option gnc:pagename-accounts optname-expense-accounts))
         (card-accts (get-option gnc:pagename-accounts optname-card-accounts))
         (pgbl-accts (get-option gnc:pagename-accounts optname-pgbl-accounts))
         (num-deps (inexact->exact (round (get-option pagename-irpf optname-dependents))))
         (ovr-gross (get-option pagename-irpf optname-ovr-gross))
         (ovr-inss (get-option pagename-irpf optname-ovr-inss))
         (ovr-health (get-option pagename-irpf optname-ovr-health))
         (ovr-edu (get-option pagename-irpf optname-ovr-edu))
         (ovr-irrf (get-option pagename-irpf optname-ovr-irrf))
         (plan-ovr-raw (get-option pagename-irpf optname-plan-overrides))
         (show-cashflow? (get-option gnc:pagename-display optname-show-cashflow))
         (show-irpf? (get-option gnc:pagename-display optname-show-irpf))
         (document (gnc:make-html-document)))

    (gnc:html-document-set-title! document report-title)

    (let* ((root (gnc-get-current-root-account))
           (all-accts (delete-duplicates
                       (append income-accts expense-accts card-accts pgbl-accts
                               (if (and root (not (null? root)))
                                   (gnc-account-get-descendants root)
                                   '()))
                       equal?))
           (eff-pgbl-accts
            (if (pair? pgbl-accts)
                pgbl-accts
                (filter (lambda (a)
                          (string-contains (acct-text-blob a) "pgbl"))
                        all-accts)))
           (commodities (gnc:accounts-get-commodities all-accts report-currency))
           (exchange-fn (gnc:case-exchange-time-fn
                         price-source report-currency commodities ref-date 5 15)))

      (if (and (null? income-accts) (null? expense-accts) (null? eff-pgbl-accts))
          (gnc:html-document-add-object!
           document
           (gnc:html-make-no-account-warning report-title report-id))
          (let* ((ref-ym (time64->ym-pair ref-date))
                 (ref-y (car ref-ym))
                 (ref-m (cdr ref-ym))
                 (cur-yr ref-y)
                 (nxt-yr (+ ref-y 1))
                 (cur-yr-key (number->string cur-yr))
                 (nxt-yr-key (number->string nxt-yr))
                 (ovr-json (parse-overrides-json plan-ovr-raw))
                 (ovr-months (or (assoc-ref ovr-json "months") '()))
                 (ovr-irpf-by-yr (or (assoc-ref ovr-json "irpfByYear") '()))
                 (ovr-set (or (assoc-ref ovr-json "settings") '()))
                 (eff-year-mode
                  (let ((pm (assoc-ref ovr-set "planningYear")))
                    (cond
                     ((equal? pm "next-year") 'next-year)
                     ((equal? pm "current-year") 'current-year)
                     (else (if (eq? planning-year-opt 'next-year) 'next-year 'current-year)))))
                 (hist (scan-historical-cashflows
                        income-accts expense-accts eff-pgbl-accts
                        ref-date inc-invest? report-currency exchange-fn))
                 (cc-horizon (+ (- 12 ref-m) 13))
                 (cc-proj (if (pair? card-accts)
                              (gnc:project-credit-card-installments
                               card-accts ref-date cc-horizon report-currency
                               exchange-fn #t #t)
                              #f))
                 (cc-mrows (if cc-proj (vector->list (assoc-ref cc-proj 'monthlyTotals)) '()))
                 (cc-by-ym
                  (let ((ht (make-hash-table)))
                    (for-each
                     (lambda (r)
                       (let ((ym (assoc-ref r 'month))
                             (inst (assoc-ref r 'installments)))
                         (when (and ym inst)
                           (hash-set! ht ym (exact->inexact inst)))))
                     cc-mrows)
                    ht))
                 (base-tax-m (assoc-ref hist 'baseMonthlyTaxable))
                 (base-inss-m (assoc-ref hist 'baseMonthlyInssRpps))
                 (base-irrf-m (assoc-ref hist 'baseMonthlyIrrf))
                 (base-exp-m (assoc-ref hist 'baseMonthlyExpenses))
                 (excl-tbl (assoc-ref hist 'exclusiveByCalMonth))
                 (act-tax-tbl (assoc-ref hist 'actualTaxByYm))
                 (act-excl-tbl (assoc-ref hist 'actualExclByYm))
                 (act-exp-tbl (assoc-ref hist 'actualExpByYm))
                 (act-inss-tbl (assoc-ref hist 'actualInssByYm))
                 (act-irrf-tbl (assoc-ref hist 'actualIrrfByYm))
                 (act-pgbl-tbl (assoc-ref hist 'actualPgblByYm))
                 (ref-m-pgbl (or (assoc-ref hist 'refMonthActualPgbl) 0.0))
                 (eff-auto-pgbl? (if (assoc "autoPgbl" ovr-set)
                                     (and (assoc-ref ovr-set "autoPgbl") #t)
                                     auto-pgbl?))
                 (mk-irpf-inputs
                  (lambda (d)
                    `((grossTaxable . ,(assoc-ref d 'grossTaxable))
                      (exclusiveIncome . ,(assoc-ref d 'exclusiveIncome))
                      (inssAnnual . ,(assoc-ref d 'inssAnnual))
                      (numDependents . ,(assoc-ref d 'numDependents))
                      (healthExpenses . ,(assoc-ref d 'healthExpenses))
                      (educationExpenses . ,(assoc-ref d 'educationExpenses))
                      (irrfWithheld . ,(assoc-ref d 'irrfWithheld))
                      (pgblYtd . ,(assoc-ref d 'pgblYtd))
                      (manualGrossOverride . ,(assoc-ref d 'manualGrossOverride))
                      (manualInssOverride . ,(assoc-ref d 'manualInssOverride))
                      (manualIrrfOverride . ,(assoc-ref d 'manualIrrfOverride))
                      (manualPgblYtdOverride . ,(assoc-ref d 'manualPgblYtdOverride))
                      (manualExclOverride . #f))))
                 (build-year-bundle
                  (lambda (yr is-cur?)
                    (let* ((yr-key (number->string yr))
                           (base-months
                            (map (lambda (m-num)
                                   (let* ((ym-str (ym-pair->str (cons yr m-num)))
                                          (is-act? (and is-cur? (< m-num ref-m)))
                                          (tax-v (if is-act? (or (hash-ref act-tax-tbl ym-str) 0.0) base-tax-m))
                                          (excl-v (if is-act? (or (hash-ref act-excl-tbl ym-str) 0.0) (or (hashv-ref excl-tbl m-num) 0.0)))
                                          (exp-v (if is-act? (or (hash-ref act-exp-tbl ym-str) 0.0) base-exp-m))
                                          (inss-v (if is-act? (or (hash-ref act-inss-tbl ym-str) 0.0) base-inss-m))
                                          (irrf-v (if is-act? (or (hash-ref act-irrf-tbl ym-str) 0.0) base-irrf-m))
                                          (p-act (if is-act? (or (hash-ref act-pgbl-tbl ym-str) 0.0) 0.0))
                                          (inc-v (+ tax-v excl-v))
                                          (cc-amt (or (hash-ref cc-by-ym ym-str) 0.0)))
                                     `((ym . ,ym-str)
                                       (year . ,yr)
                                       (month . ,m-num)
                                       (isActual . ,is-act?)
                                       (taxableIncome . ,tax-v)
                                       (exclusiveIncome . ,excl-v)
                                       (income . ,inc-v)
                                       (inssRpps . ,inss-v)
                                       (irrf . ,irrf-v)
                                       (netIncome . ,(max 0.0 (- inc-v inss-v irrf-v)))
                                       (expenses . ,exp-v)
                                       (ccInstallments . ,cc-amt)
                                       (extraCash . 0.0)
                                       (pgblActual . ,p-act)
                                       (pgblOverride . #f))))
                                 '(1 2 3 4 5 6 7 8 9 10 11 12)))
                           (cur-months
                            (map (lambda (bm)
                                   (let* ((ym-str (assoc-ref bm 'ym))
                                          (is-act? (assoc-ref bm 'isActual))
                                          (mo (assoc-ref ovr-months ym-str))
                                          (t-inc (or (assoc-num mo "taxableIncome")
                                                     (assoc-ref bm 'taxableIncome)))
                                          (e-inc (or (assoc-num mo "exclusiveIncome")
                                                     (assoc-ref bm 'exclusiveIncome)))
                                          (inss-v (or (assoc-num mo "inssRpps")
                                                      (assoc-ref bm 'inssRpps)))
                                          (irrf-v (or (assoc-num mo "irrf")
                                                      (assoc-ref bm 'irrf)))
                                          (exp-v (or (assoc-num mo "expenses")
                                                     (assoc-ref bm 'expenses)))
                                          (ext-v (or (assoc-num mo "extraCash")
                                                     (assoc-ref bm 'extraCash)))
                                          (p-act (if is-act?
                                                     (or (assoc-num mo "pgblActual")
                                                         (assoc-ref bm 'pgblActual))
                                                     0.0))
                                          (p-ovr (if is-act? #f (assoc-num mo "pgblOverride")))
                                          (inc-v (+ t-inc e-inc)))
                                     `((ym . ,ym-str)
                                       (year . ,yr)
                                       (month . ,(assoc-ref bm 'month))
                                       (isActual . ,is-act?)
                                       (taxableIncome . ,t-inc)
                                       (exclusiveIncome . ,e-inc)
                                       (income . ,inc-v)
                                       (inssRpps . ,inss-v)
                                       (irrf . ,irrf-v)
                                       (netIncome . ,(max 0.0 (- inc-v inss-v irrf-v)))
                                       (expenses . ,exp-v)
                                       (ccInstallments . ,(assoc-ref bm 'ccInstallments))
                                       (extraCash . ,ext-v)
                                       (pgblActual . ,p-act)
                                       (pgblOverride . ,p-ovr))))
                                 base-months))
                           (planned-months (filter (lambda (m) (not (assoc-ref m 'isActual))) cur-months))
                           (act-cnt (- 12 (length planned-months)))
                           (pln-cnt (length planned-months))
                           (yr-ovr (assoc-ref ovr-irpf-by-yr yr-key))
                           (base-irpf
                            (compute-single-year-irpf yr is-cur? base-months hist
                                                      0.0 0.0 0.0 0.0 0.0 num-deps '() 0.0))
                           (pre-irpf
                            (compute-single-year-irpf yr is-cur? cur-months hist
                                                      ovr-gross ovr-inss ovr-health ovr-edu ovr-irrf
                                                      num-deps yr-ovr 0.0))
                           (yr-room (assoc-ref pre-irpf 'pgblRemainingSpace))
                           (sim (compute-pgbl-cashflow-plan
                                 planned-months yr yr-room eff-auto-pgbl?))
                           (pgbl-pln-sum (assoc-ref sim 'totalPgblPlanned))
                           (yr-irpf
                            (compute-single-year-irpf yr is-cur? cur-months hist
                                                      ovr-gross ovr-inss ovr-health ovr-edu ovr-irrf
                                                      num-deps yr-ovr pgbl-pln-sum)))
                      `((year . ,yr)
                        (yearKey . ,yr-key)
                        (isCurrentYear . ,is-cur?)
                        (actualMonthCount . ,act-cnt)
                        (plannedMonthCount . ,pln-cnt)
                        (refMonthActualPgbl . ,(if is-cur? ref-m-pgbl 0.0))
                        (baseMonths . ,(list->vector base-months))
                        (currentMonths . ,(list->vector cur-months))
                        (baseIrpfInputs . ,(mk-irpf-inputs base-irpf))
                        (currentIrpfInputs . ,(mk-irpf-inputs yr-irpf))
                        (simulation . ,sim)
                        (irpf . ,yr-irpf)))))
                 (cur-bundle (build-year-bundle cur-yr #t))
                 (nxt-bundle (build-year-bundle nxt-yr #f))
                 (active-mode-str (if (eq? eff-year-mode 'next-year) "next-year" "current-year"))
                 (active-yr-key (if (eq? eff-year-mode 'next-year) nxt-yr-key cur-yr-key))
                 (active-bundle (if (eq? eff-year-mode 'next-year) nxt-bundle cur-bundle))
                 (sim (assoc-ref active-bundle 'simulation))
                 (act-irpf (assoc-ref active-bundle 'irpf))
                 (curr-iso (string-upcase (or (gnc-commodity-get-mnemonic report-currency) "BRL")))
                 (payload
                  `((reportId . ,report-id)
                    (refYear . ,ref-y)
                    (refMonth . ,ref-m)
                    (currentYearKey . ,cur-yr-key)
                    (nextYearKey . ,nxt-yr-key)
                    (activeYearKey . ,active-yr-key)
                    (activeYearMode . ,active-mode-str)
                    (currencyIso . ,curr-iso)
                    (currencySymbol . ,(gnc-commodity-get-nice-symbol report-currency))
                    (optSectionIrpf . ,pagename-irpf)
                    (optOverridesName . ,optname-plan-overrides)
                    (inferredBreakdown . ((baseMonthlyTaxable . ,base-tax-m)
                                          (baseMonthlyInssRpps . ,base-inss-m)
                                          (baseMonthlyIrrf . ,base-irrf-m)
                                          (baseMonthlyExpenses . ,base-exp-m)
                                          (includedIncomeAccounts . ,(assoc-ref hist 'includedIncomeAccounts))
                                          (excludedIncomeAccounts . ,(assoc-ref hist 'excludedIncomeAccounts))
                                          (payrollExpenseAccounts . ,(assoc-ref hist 'payrollExpenseAccounts))))
                    (baseSettings . ((planningYear . ,(if (eq? planning-year-opt 'next-year) "next-year" "current-year"))
                                     (autoPgbl . ,(if auto-pgbl? #t #f))))
                    (settings . ((planningYear . ,active-mode-str)
                                 (autoPgbl . ,(if eff-auto-pgbl? #t #f))))
                    (years . ((,cur-yr-key . ,cur-bundle)
                              (,nxt-yr-key . ,nxt-bundle)))
                    (baseMonths . ,(assoc-ref active-bundle 'baseMonths))
                    (currentMonths . ,(assoc-ref active-bundle 'currentMonths))
                    (simulation . ,sim)
                    (irpf . ,act-irpf))))

            (if (eq? export-type 'csv)
                (let* ((all-mrows (vector->list (assoc-ref active-bundle 'currentMonths)))
                       (sim-rows (vector->list (assoc-ref sim 'months)))
                       (sim-by-ym (let ((ht (make-hash-table)))
                                    (for-each (lambda (sr) (hash-set! ht (assoc-ref sr 'ym) sr)) sim-rows)
                                    ht))
                       (m-csv
                        (cons (list (G_ "Month") (G_ "Status") (G_ "Taxable Income") (G_ "Exclusive 13th/PLR")
                                    (G_ "INSS / RPPS") (G_ "IRRF (Withheld)")
                                    (G_ "Living Expenses") (G_ "CC Installments")
                                    (G_ "Extra Cash") (G_ "Investable Cash") (G_ "PGBL") (G_ "Non-PGBL Surplus"))
                              (map (lambda (mr)
                                     (let* ((ym (assoc-ref mr 'ym))
                                            (is-act? (assoc-ref mr 'isActual))
                                            (sr (hash-ref sim-by-ym ym)))
                                       (list ym
                                             (if is-act? "Actual" "Planned")
                                             (assoc-ref mr 'taxableIncome)
                                             (assoc-ref mr 'exclusiveIncome)
                                             (or (assoc-ref mr 'inssRpps) 0.0)
                                             (or (assoc-ref mr 'irrf) 0.0)
                                             (assoc-ref mr 'expenses)
                                             (assoc-ref mr 'ccInstallments)
                                             (assoc-ref mr 'extraCash)
                                             (if sr (assoc-ref sr 'investableCash) 0.0)
                                             (if is-act?
                                                 (or (assoc-ref mr 'pgblActual) 0.0)
                                                 (if sr (assoc-ref sr 'pgblPlanned) 0.0))
                                             (if sr (assoc-ref sr 'otherPlanned) 0.0))))
                                   all-mrows)))
                       (irpf-csv
                        (list '()
                              (list (format #f (G_ "IRPF Year ~a") active-yr-key)
                                    (G_ "Complete") (G_ "Simplified"))
                              (list (G_ "Gross Taxable Income")
                                    (assoc-ref act-irpf 'grossTaxable)
                                    (assoc-ref act-irpf 'grossTaxable))
                              (list (G_ "INSS / RPPS Annual")
                                    (assoc-ref act-irpf 'inssAnnual) "")
                              (list (G_ "IRRF Withheld")
                                    (assoc-ref act-irpf 'irrfWithheld) "")
                              (list (G_ "PGBL YTD Paid")
                                    (assoc-ref act-irpf 'pgblYtd) "")
                              (list (G_ "PGBL Planned (Year)")
                                    (assoc-ref act-irpf 'pgblPlanned) "")
                              (list (G_ "PGBL 12% Remaining Room")
                                    (assoc-ref act-irpf 'pgblRemainingAfterPlan) "")
                              (list (G_ "Total Deductions")
                                    (assoc-ref act-irpf 'totalDeductionsComplete)
                                    (assoc-ref act-irpf 'simplifiedDeduction))
                              (list (G_ "Estimated Annual IR")
                                    (assoc-ref act-irpf 'taxComplete)
                                    (assoc-ref act-irpf 'taxSimplified)))))
                  (gnc:html-document-set-export-string
                   document
                   (gnc:lists->csv (append m-csv irpf-csv))))
                (gnc:html-document-add-object!
                 document
                 (make-afp-widget
                  (symbol->string (gensym "afp"))
                  payload report-currency show-cashflow? show-irpf?))))))

    (unless (gnc:html-document-export-string document)
      (gnc:html-document-set-export-error document (G_ "No exportable data")))

    (gnc:report-finished)
    document))

(gnc:define-report
 'version 1
 'name reportname
 'report-guid annual-financial-planner-uuid
 'menu-path (list gnc:menuname-asset-liability)
 'menu-name menuname
 'menu-tip menutip
 'options-generator options-generator
 'export-types '(("CSV" . csv))
 'export-thunk (lambda (report-obj export-type)
                 (afp-renderer report-obj export-type))
 'renderer (lambda (report-obj)
             (afp-renderer report-obj #f)))
