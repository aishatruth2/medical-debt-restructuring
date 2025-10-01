;; Medical Debt Restructurer Smart Contract
;; Patient-centered platform for restructuring medical debt through income-based payment plans

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_DEBT_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_PLAN (err u104))
(define-constant ERR_CONTRACT_PAUSED (err u105))
(define-constant ERR_PAYMENT_OVERDUE (err u106))

;; Debt status constants
(define-constant STATUS_ACTIVE u0)
(define-constant STATUS_IN_PLAN u1)
(define-constant STATUS_PAID u2)
(define-constant STATUS_FORGIVEN u3)
(define-constant STATUS_DEFAULTED u4)

;; Income brackets for payment calculations
(define-constant INCOME_BRACKET_LOW u30000000000) ;; $30k annual
(define-constant INCOME_BRACKET_MEDIUM u60000000000) ;; $60k annual
(define-constant INCOME_BRACKET_HIGH u100000000000) ;; $100k annual

;; Payment plan types
(define-constant PLAN_INCOME_BASED u1)
(define-constant PLAN_FIXED u2)
(define-constant PLAN_COMMUNITY_FUNDED u3)

;; data variables
(define-data-var contract-paused bool false)
(define-data-var next-debt-id uint u1)
(define-data-var total-debts uint u0)
(define-data-var community-fund-balance uint u0)
(define-data-var total-forgiven uint u0)

;; Medical debt records
(define-map medical-debts
  { debt-id: uint }
  {
    patient: principal,
    healthcare-provider: principal,
    original-amount: uint,
    current-balance: uint,
    monthly-income: uint,
    payment-plan-type: uint,
    monthly-payment: uint,
    status: uint,
    created-at: uint,
    last-payment: (optional uint),
    forgiveness-eligible: bool
  }
)

;; Payment plans and schedules
(define-map payment-plans
  { debt-id: uint }
  {
    total-payments: uint,
    payments-made: uint,
    next-due-date: uint,
    payment-amount: uint,
    plan-length-months: uint,
    auto-deduct: bool
  }
)

;; Community funding campaigns
(define-map funding-campaigns
  { debt-id: uint }
  {
    target-amount: uint,
    raised-amount: uint,
    contributors: uint,
    campaign-active: bool,
    created-at: uint,
    deadline: uint
  }
)

;; Patient financial profiles
(define-map patient-profiles
  { patient: principal }
  {
    verified-income: uint,
    dependents: uint,
    essential-expenses: uint,
    disposable-income: uint,
    credit-score: uint,
    total-medical-debt: uint
  }
)

;; Healthcare provider profiles
(define-map provider-profiles
  { provider: principal }
  {
    name: (string-ascii 100),
    forgiveness-fund: uint,
    payment-plans-offered: uint,
    average-collection-rate: uint,
    charity-care-percentage: uint
  }
)

;; Community contributions
(define-map contributions
  { contributor: principal, debt-id: uint }
  { amount: uint, contributed-at: uint }
)

;; private functions

;; Calculate income-based payment amount
(define-private (calculate-income-based-payment (monthly-income uint) (debt-amount uint))
  (let
    (
      (income-threshold u2000000000) ;; $2k minimum living allowance
      (disposable-income (if (> monthly-income income-threshold) 
                            (- monthly-income income-threshold) 
                            u0))
      (payment-percentage (if (<= monthly-income INCOME_BRACKET_LOW) u5  ;; 5%
                             (if (<= monthly-income INCOME_BRACKET_MEDIUM) u10 ;; 10%
                                 u15))) ;; 15%
    )
    (/ (* disposable-income payment-percentage) u100)
  )
)

;; Check forgiveness eligibility
(define-private (check-forgiveness-eligibility (debt-id uint))
  (let
    (
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) false))
      (patient-data (unwrap! (map-get? patient-profiles { patient: (get patient debt-data) }) false))
      (income (get verified-income patient-data))
      (total-debt (get total-medical-debt patient-data))
    )
    ;; Eligible if income is below 200% of poverty line and debt > 20% of income
    (and (<= income u50000000000) ;; $50k threshold
         (> total-debt (/ (* income u20) u100)))
  )
)

;; Update patient financial profile
(define-private (update-patient-profile (patient principal) (debt-amount uint))
  (let
    (
      (current-profile (default-to
        { verified-income: u0, dependents: u0, essential-expenses: u0, disposable-income: u0, credit-score: u0, total-medical-debt: u0 }
        (map-get? patient-profiles { patient: patient })
      ))
    )
    (map-set patient-profiles
      { patient: patient }
      (merge current-profile {
        total-medical-debt: (+ (get total-medical-debt current-profile) debt-amount)
      })
    )
  )
)

;; public functions

;; Register medical debt
(define-public (register-debt (healthcare-provider principal) (amount uint) (monthly-income uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> monthly-income u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (debt-id (var-get next-debt-id))
        (suggested-payment (calculate-income-based-payment monthly-income amount))
        (forgiveness-eligible (< monthly-income INCOME_BRACKET_LOW))
      )
      ;; Create debt record
      (map-set medical-debts
        { debt-id: debt-id }
        {
          patient: tx-sender,
          healthcare-provider: healthcare-provider,
          original-amount: amount,
          current-balance: amount,
          monthly-income: monthly-income,
          payment-plan-type: PLAN_INCOME_BASED,
          monthly-payment: suggested-payment,
          status: STATUS_ACTIVE,
          created-at: stacks-block-height,
          last-payment: none,
          forgiveness-eligible: forgiveness-eligible
        }
      )
      
      ;; Update counters and profiles
      (var-set next-debt-id (+ debt-id u1))
      (var-set total-debts (+ (var-get total-debts) u1))
      (update-patient-profile tx-sender amount)
      
      (ok {
        debt-id: debt-id,
        suggested-payment: suggested-payment,
        forgiveness-eligible: forgiveness-eligible
      })
    )
  )
)

;; Create payment plan
(define-public (create-payment-plan (debt-id uint) (plan-type uint) (payment-amount uint) (plan-length uint))
  (let
    (
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get patient debt-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= plan-type u1) (<= plan-type u3)) ERR_INVALID_PLAN)
    
    (let
      (
        (total-payments (* payment-amount plan-length))
        (current-balance (get current-balance debt-data))
      )
      (asserts! (<= payment-amount (/ current-balance u6)) ERR_INVALID_AMOUNT) ;; Max 6 months to pay off
      
      ;; Create payment plan
      (map-set payment-plans
        { debt-id: debt-id }
        {
          total-payments: plan-length,
          payments-made: u0,
          next-due-date: (+ stacks-block-height u30), ;; 30 days from now
          payment-amount: payment-amount,
          plan-length-months: plan-length,
          auto-deduct: false
        }
      )
      
      ;; Update debt status
      (map-set medical-debts
        { debt-id: debt-id }
        (merge debt-data {
          payment-plan-type: plan-type,
          monthly-payment: payment-amount,
          status: STATUS_IN_PLAN
        })
      )
      
      (ok {
        debt-id: debt-id,
        monthly-payment: payment-amount,
        total-payments: plan-length,
        next-due: (+ stacks-block-height u30)
      })
    )
  )
)

;; Make payment toward debt
(define-public (make-payment (debt-id uint) (payment-amount uint))
  (let
    (
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
      (payment-plan (unwrap! (map-get? payment-plans { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get patient debt-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> payment-amount u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (new-balance (if (> (get current-balance debt-data) payment-amount)
                        (- (get current-balance debt-data) payment-amount)
                        u0))
        (new-payments-made (+ (get payments-made payment-plan) u1))
        (is-fully-paid (is-eq new-balance u0))
      )
      ;; Update debt record
      (map-set medical-debts
        { debt-id: debt-id }
        (merge debt-data {
          current-balance: new-balance,
          status: (if is-fully-paid STATUS_PAID (get status debt-data)),
          last-payment: (some stacks-block-height)
        })
      )
      
      ;; Update payment plan
      (map-set payment-plans
        { debt-id: debt-id }
        (merge payment-plan {
          payments-made: new-payments-made,
          next-due-date: (if is-fully-paid u0 (+ stacks-block-height u30))
        })
      )
      
      (ok {
        debt-id: debt-id,
        payment-amount: payment-amount,
        remaining-balance: new-balance,
        fully-paid: is-fully-paid
      })
    )
  )
)

;; Start community funding campaign
(define-public (start-funding-campaign (debt-id uint) (target-amount uint) (deadline-days uint))
  (let
    (
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get patient debt-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> target-amount u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (campaign-deadline (+ stacks-block-height deadline-days))
      )
      ;; Create funding campaign
      (map-set funding-campaigns
        { debt-id: debt-id }
        {
          target-amount: target-amount,
          raised-amount: u0,
          contributors: u0,
          campaign-active: true,
          created-at: stacks-block-height,
          deadline: campaign-deadline
        }
      )
      
      ;; Update debt payment plan type
      (map-set medical-debts
        { debt-id: debt-id }
        (merge debt-data { payment-plan-type: PLAN_COMMUNITY_FUNDED })
      )
      
      (ok {
        debt-id: debt-id,
        target-amount: target-amount,
        deadline: campaign-deadline
      })
    )
  )
)

;; Contribute to community funding campaign
(define-public (contribute-to-campaign (debt-id uint) (contribution-amount uint))
  (let
    (
      (campaign-data (unwrap! (map-get? funding-campaigns { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (get campaign-active campaign-data) ERR_INVALID_PLAN)
    (asserts! (> contribution-amount u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (new-raised-amount (+ (get raised-amount campaign-data) contribution-amount))
        (new-contributors (+ (get contributors campaign-data) u1))
        (target-reached (>= new-raised-amount (get target-amount campaign-data)))
      )
      ;; Record contribution
      (map-set contributions
        { contributor: tx-sender, debt-id: debt-id }
        { amount: contribution-amount, contributed-at: stacks-block-height }
      )
      
      ;; Update campaign
      (map-set funding-campaigns
        { debt-id: debt-id }
        (merge campaign-data {
          raised-amount: new-raised-amount,
          contributors: new-contributors,
          campaign-active: (not target-reached)
        })
      )
      
      ;; If target reached, apply funds to debt
      (if target-reached
        (let
          (
            (new-balance (if (> (get current-balance debt-data) new-raised-amount)
                            (- (get current-balance debt-data) new-raised-amount)
                            u0))
          )
          (map-set medical-debts
            { debt-id: debt-id }
            (merge debt-data {
              current-balance: new-balance,
              status: (if (is-eq new-balance u0) STATUS_PAID STATUS_IN_PLAN)
            })
          )
        )
        true
      )
      
      (ok {
        debt-id: debt-id,
        contribution: contribution-amount,
        total-raised: new-raised-amount,
        target-reached: target-reached
      })
    )
  )
)

;; Forgive debt (healthcare provider or charity)
(define-public (forgive-debt (debt-id uint) (forgiveness-amount uint))
  (let
    (
      (debt-data (unwrap! (map-get? medical-debts { debt-id: debt-id }) ERR_DEBT_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get healthcare-provider debt-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> forgiveness-amount u0) ERR_INVALID_AMOUNT)
    
    (let
      (
        (current-balance (get current-balance debt-data))
        (amount-to-forgive (if (> forgiveness-amount current-balance) current-balance forgiveness-amount))
        (new-balance (- current-balance amount-to-forgive))
      )
      ;; Update debt record
      (map-set medical-debts
        { debt-id: debt-id }
        (merge debt-data {
          current-balance: new-balance,
          status: (if (is-eq new-balance u0) STATUS_FORGIVEN STATUS_IN_PLAN)
        })
      )
      
      ;; Update forgiveness statistics
      (var-set total-forgiven (+ (var-get total-forgiven) amount-to-forgive))
      
      (ok {
        debt-id: debt-id,
        forgiven-amount: amount-to-forgive,
        remaining-balance: new-balance
      })
    )
  )
)

;; Get debt information
(define-read-only (get-debt-info (debt-id uint))
  (map-get? medical-debts { debt-id: debt-id })
)

;; Get payment plan
(define-read-only (get-payment-plan (debt-id uint))
  (map-get? payment-plans { debt-id: debt-id })
)

;; Get funding campaign
(define-read-only (get-funding-campaign (debt-id uint))
  (map-get? funding-campaigns { debt-id: debt-id })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-debts: (var-get total-debts),
    total-forgiven: (var-get total-forgiven),
    community-fund: (var-get community-fund-balance),
    contract-paused: (var-get contract-paused)
  }
)

;; Emergency pause (owner only)
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

;; Resume contract (owner only)
(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)
