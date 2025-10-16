;; Usage-Based Billing System
;; Calculate precise usage-based fees with damage assessment and automated payment processing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-BILLING-COMPLETE (err u403))
(define-constant ERR-INVALID-USAGE (err u405))

;; Data Variables
(define-data-var billing-record-counter uint u0)
(define-data-var payment-counter uint u0)
(define-data-var damage-assessment-counter uint u0)
(define-data-var platform-fee-rate uint u500) ;; 5% in basis points
(define-data-var system-active bool true)

;; Data Maps
(define-map usage-records
  uint
  {
    equipment-id: uint,
    user: principal,
    session-start: uint,
    session-end: uint,
    operating-hours: uint,
    mileage-used: uint,
    fuel-consumed: uint,
    base-rate: uint,
    usage-multiplier: uint,
    total-base-cost: uint,
    platform-fee: uint,
    final-amount: uint,
    billing-status: (string-ascii 20),
    created-at: uint
  }
)

(define-map billing-cycles
  uint
  {
    user: principal,
    cycle-start: uint,
    cycle-end: uint,
    total-usage-records: uint,
    total-base-cost: uint,
    total-platform-fees: uint,
    total-damage-costs: uint,
    cycle-total: uint,
    payment-status: (string-ascii 20),
    payment-due-date: uint,
    paid-amount: uint,
    remaining-balance: uint
  }
)

(define-map damage-assessments
  uint
  {
    equipment-id: uint,
    usage-record-id: uint,
    assessor: principal,
    damage-type: (string-ascii 50),
    severity-level: uint,
    repair-cost: uint,
    replacement-cost: uint,
    assessment-photos: (list 3 (string-ascii 200)),
    assessment-notes: (string-ascii 500),
    disputed: bool,
    approved: bool,
    assessed-at: uint
  }
)

(define-map payment-transactions
  uint
  {
    billing-cycle-id: uint,
    payer: principal,
    amount: uint,
    payment-method: (string-ascii 30),
    transaction-hash: (string-ascii 100),
    payment-status: (string-ascii 20),
    processed-at: uint,
    confirmation-blocks: uint
  }
)

(define-map usage-pricing-tiers
  (string-ascii 50)
  {
    tier-name: (string-ascii 50),
    min-hours: uint,
    max-hours: uint,
    base-rate: uint,
    discount-rate: uint,
    premium-multiplier: uint
  }
)

(define-map equipment-usage-history
  uint
  {
    total-operating-time: uint,
    total-mileage: uint,
    total-sessions: uint,
    average-session-duration: uint,
    peak-usage-periods: (list 5 uint),
    maintenance-intervals: uint,
    efficiency-score: uint,
    last-usage: uint
  }
)

(define-map user-billing-profiles
  principal
  {
    total-usage-cost: uint,
    total-platform-fees: uint,
    total-damage-costs: uint,
    payment-history-score: uint,
    preferred-payment-method: (string-ascii 30),
    auto-payment-enabled: bool,
    billing-frequency: (string-ascii 20),
    last-payment: uint
  }
)

;; Initialize pricing tiers
(map-set usage-pricing-tiers "basic" {
  tier-name: "Basic Usage",
  min-hours: u0,
  max-hours: u50,
  base-rate: u100,
  discount-rate: u0,
  premium-multiplier: u100
})

(map-set usage-pricing-tiers "standard" {
  tier-name: "Standard Usage",
  min-hours: u51,
  max-hours: u200,
  base-rate: u90,
  discount-rate: u10,
  premium-multiplier: u100
})

(map-set usage-pricing-tiers "premium" {
  tier-name: "Premium Usage",
  min-hours: u201,
  max-hours: u1000,
  base-rate: u80,
  discount-rate: u20,
  premium-multiplier: u100
})

;; Private Functions
(define-private (calculate-usage-cost (operating-hours uint) (base-rate uint))
  (let ((tier-data (get-pricing-tier operating-hours)))
    (match tier-data
      pricing-tier
      (let ((discounted-rate (* base-rate (- u100 (get discount-rate pricing-tier)) u100))
            (multiplier (get premium-multiplier pricing-tier)))
        (/ (* operating-hours discounted-rate multiplier) u100)
      )
      (* operating-hours base-rate)
    )
  )
)

(define-private (get-pricing-tier (hours uint))
  (if (<= hours u50)
    (map-get? usage-pricing-tiers "basic")
    (if (<= hours u200)
      (map-get? usage-pricing-tiers "standard")
      (map-get? usage-pricing-tiers "premium")
    )
  )
)

(define-private (calculate-platform-fee (base-cost uint))
  (/ (* base-cost (var-get platform-fee-rate)) u10000)
)

(define-private (update-equipment-usage-history (equipment-id uint) (hours uint) (mileage uint))
  (let ((current-history (default-to {
    total-operating-time: u0,
    total-mileage: u0,
    total-sessions: u0,
    average-session-duration: u0,
    peak-usage-periods: (list),
    maintenance-intervals: u0,
    efficiency-score: u100,
    last-usage: u0
  } (map-get? equipment-usage-history equipment-id))))
    (map-set equipment-usage-history equipment-id (merge current-history {
      total-operating-time: (+ (get total-operating-time current-history) hours),
      total-mileage: (+ (get total-mileage current-history) mileage),
      total-sessions: (+ (get total-sessions current-history) u1),
      average-session-duration: (/ (+ (get total-operating-time current-history) hours)
                                  (+ (get total-sessions current-history) u1)),
      last-usage: burn-block-height
    }))
  )
)

(define-private (update-user-billing-profile (user principal) (cost uint) (platform-fee uint) (damage-cost uint))
  (let ((current-profile (default-to {
    total-usage-cost: u0,
    total-platform-fees: u0,
    total-damage-costs: u0,
    payment-history-score: u100,
    preferred-payment-method: "stx",
    auto-payment-enabled: false,
    billing-frequency: "monthly",
    last-payment: u0
  } (map-get? user-billing-profiles user))))
    (map-set user-billing-profiles user (merge current-profile {
      total-usage-cost: (+ (get total-usage-cost current-profile) cost),
      total-platform-fees: (+ (get total-platform-fees current-profile) platform-fee),
      total-damage-costs: (+ (get total-damage-costs current-profile) damage-cost)
    }))
  )
)

;; Public Functions
(define-public (create-usage-record (equipment-id uint) (operating-hours uint) (mileage-used uint)
                                   (fuel-consumed uint) (base-rate uint))
  (let ((record-id (var-get billing-record-counter))
        (usage-cost (calculate-usage-cost operating-hours base-rate))
        (platform-fee (calculate-platform-fee usage-cost))
        (final-amount (+ usage-cost platform-fee)))
    
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (> operating-hours u0) ERR-INVALID-USAGE)
    (asserts! (> base-rate u0) ERR-INVALID-INPUT)
    
    (map-set usage-records record-id {
      equipment-id: equipment-id,
      user: tx-sender,
      session-start: (- burn-block-height operating-hours), ;; Simplified calculation
      session-end: burn-block-height,
      operating-hours: operating-hours,
      mileage-used: mileage-used,
      fuel-consumed: fuel-consumed,
      base-rate: base-rate,
      usage-multiplier: u100,
      total-base-cost: usage-cost,
      platform-fee: platform-fee,
      final-amount: final-amount,
      billing-status: "pending",
      created-at: burn-block-height
    })
    
    ;; Update equipment usage history
    (update-equipment-usage-history equipment-id operating-hours mileage-used)
    
    ;; Update user billing profile
    (update-user-billing-profile tx-sender usage-cost platform-fee u0)
    
    (var-set billing-record-counter (+ record-id u1))
    (ok record-id)
  )
)

(define-public (create-billing-cycle (cycle-end uint) (payment-due-date uint))
  (let ((cycle-id (var-get billing-record-counter)) ;; Reusing counter for simplicity
        (cycle-start (- burn-block-height u1000))) ;; Last 1000 blocks
    
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (> cycle-end burn-block-height) ERR-INVALID-INPUT)
    (asserts! (> payment-due-date cycle-end) ERR-INVALID-INPUT)
    
    (map-set billing-cycles cycle-id {
      user: tx-sender,
      cycle-start: cycle-start,
      cycle-end: cycle-end,
      total-usage-records: u0, ;; To be calculated
      total-base-cost: u0, ;; To be calculated
      total-platform-fees: u0, ;; To be calculated
      total-damage-costs: u0,
      cycle-total: u0,
      payment-status: "pending",
      payment-due-date: payment-due-date,
      paid-amount: u0,
      remaining-balance: u0
    })
    
    (ok cycle-id)
  )
)

(define-public (assess-damage (equipment-id uint) (usage-record-id uint) (damage-type (string-ascii 50))
                             (severity-level uint) (repair-cost uint) (assessment-notes (string-ascii 500)))
  (let ((assessment-id (var-get damage-assessment-counter)))
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? usage-records usage-record-id)) ERR-NOT-FOUND)
    (asserts! (<= severity-level u10) ERR-INVALID-INPUT)
    (asserts! (> (len damage-type) u0) ERR-INVALID-INPUT)
    
    (map-set damage-assessments assessment-id {
      equipment-id: equipment-id,
      usage-record-id: usage-record-id,
      assessor: tx-sender,
      damage-type: damage-type,
      severity-level: severity-level,
      repair-cost: repair-cost,
      replacement-cost: (if (> severity-level u7) (* repair-cost u3) u0), ;; High damage = replace
      assessment-photos: (list),
      assessment-notes: assessment-notes,
      disputed: false,
      approved: false,
      assessed-at: burn-block-height
    })
    
    (var-set damage-assessment-counter (+ assessment-id u1))
    (ok assessment-id)
  )
)

(define-public (process-payment (billing-cycle-id uint) (amount uint) (payment-method (string-ascii 30)))
  (let ((payment-id (var-get payment-counter))
        (cycle-data (unwrap! (map-get? billing-cycles billing-cycle-id) ERR-NOT-FOUND)))
    
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get user cycle-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-INPUT)
    (asserts! (not (is-eq (get payment-status cycle-data) "completed")) ERR-BILLING-COMPLETE)
    
    ;; Process STX payment
    (try! (stx-transfer? amount tx-sender CONTRACT-OWNER))
    
    (map-set payment-transactions payment-id {
      billing-cycle-id: billing-cycle-id,
      payer: tx-sender,
      amount: amount,
      payment-method: payment-method,
      transaction-hash: "", ;; Would be populated by external system
      payment-status: "completed",
      processed-at: burn-block-height,
      confirmation-blocks: u1
    })
    
    ;; Update billing cycle
    (let ((new-paid-amount (+ (get paid-amount cycle-data) amount))
          (new-remaining-balance (- (get cycle-total cycle-data) new-paid-amount)))
      (map-set billing-cycles billing-cycle-id (merge cycle-data {
        paid-amount: new-paid-amount,
        remaining-balance: new-remaining-balance,
        payment-status: (if (<= new-remaining-balance u0) "completed" "partial")
      }))
    )
    
    ;; Update user billing profile
    (match (map-get? user-billing-profiles tx-sender)
      profile-data
      (map-set user-billing-profiles tx-sender (merge profile-data {
        last-payment: burn-block-height
      }))
      false
    )
    
    (var-set payment-counter (+ payment-id u1))
    (ok payment-id)
  )
)

(define-public (dispute-damage-assessment (assessment-id uint) (dispute-reason (string-ascii 200)))
  (let ((assessment-data (unwrap! (map-get? damage-assessments assessment-id) ERR-NOT-FOUND))
        (usage-data (unwrap! (map-get? usage-records (get usage-record-id assessment-data)) ERR-NOT-FOUND)))
    
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get user usage-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (not (get disputed assessment-data)) ERR-ALREADY-EXISTS)
    (asserts! (> (len dispute-reason) u0) ERR-INVALID-INPUT)
    
    (map-set damage-assessments assessment-id (merge assessment-data {
      disputed: true
    }))
    
    (ok true)
  )
)

(define-public (approve-damage-assessment (assessment-id uint) (approved bool))
  (let ((assessment-data (unwrap! (map-get? damage-assessments assessment-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    
    (map-set damage-assessments assessment-id (merge assessment-data {
      approved: approved
    }))
    
    ;; If approved, add damage cost to user's billing profile
    (if approved
      (let ((usage-data (unwrap! (map-get? usage-records (get usage-record-id assessment-data)) ERR-NOT-FOUND)))
        (update-user-billing-profile (get user usage-data) u0 u0 (get repair-cost assessment-data))
      )
      true
    )
    
    (ok approved)
  )
)

(define-public (update-pricing-tier (tier-name (string-ascii 50)) (min-hours uint) (max-hours uint)
                                   (base-rate uint) (discount-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (var-get system-active) ERR-UNAUTHORIZED)
    (asserts! (> max-hours min-hours) ERR-INVALID-INPUT)
    (asserts! (<= discount-rate u50) ERR-INVALID-INPUT) ;; Max 50% discount
    
    (map-set usage-pricing-tiers tier-name {
      tier-name: tier-name,
      min-hours: min-hours,
      max-hours: max-hours,
      base-rate: base-rate,
      discount-rate: discount-rate,
      premium-multiplier: u100
    })
    
    (ok true)
  )
)

(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-INPUT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok new-rate)
  )
)

(define-public (toggle-system (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set system-active active)
    (ok active)
  )
)

;; Read-only functions
(define-read-only (get-usage-record (record-id uint))
  (map-get? usage-records record-id)
)

(define-read-only (get-billing-cycle (cycle-id uint))
  (map-get? billing-cycles cycle-id)
)

(define-read-only (get-damage-assessment (assessment-id uint))
  (map-get? damage-assessments assessment-id)
)

(define-read-only (get-payment-transaction (payment-id uint))
  (map-get? payment-transactions payment-id)
)

(define-read-only (get-pricing-tier-info (tier-name (string-ascii 50)))
  (map-get? usage-pricing-tiers tier-name)
)

(define-read-only (get-equipment-usage-history (equipment-id uint))
  (map-get? equipment-usage-history equipment-id)
)

(define-read-only (get-user-billing-profile (user principal))
  (map-get? user-billing-profiles user)
)

(define-read-only (calculate-usage-quote (hours uint) (base-rate uint))
  (let ((usage-cost (calculate-usage-cost hours base-rate))
        (platform-fee (calculate-platform-fee usage-cost)))
    {
      base-cost: usage-cost,
      platform-fee: platform-fee,
      total-cost: (+ usage-cost platform-fee)
    }
  )
)

(define-read-only (get-counters)
  {
    billing-records: (var-get billing-record-counter),
    payments: (var-get payment-counter),
    damage-assessments: (var-get damage-assessment-counter)
  }
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (is-system-active)
  (var-get system-active)
)

