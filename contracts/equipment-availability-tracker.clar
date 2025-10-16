;; Equipment Availability Tracker
;; Track equipment availability, rental schedules, and asset utilization optimization

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u402))
(define-constant ERR-INVALID-STATUS (err u403))
(define-constant ERR-MAINTENANCE-REQUIRED (err u405))

;; Data Variables
(define-data-var equipment-counter uint u0)
(define-data-var booking-counter uint u0)
(define-data-var maintenance-counter uint u0)
(define-data-var registration-fee uint u3000000) ;; 3 STX in microSTX
(define-data-var platform-enabled bool true)

;; Data Maps
(define-map equipment-registry
  uint
  {
    owner: principal,
    equipment-type: (string-ascii 50),
    model: (string-ascii 100),
    serial-number: (string-ascii 50),
    year: uint,
    condition-score: uint,
    hourly-rate: uint,
    daily-rate: uint,
    location: (string-ascii 100),
    availability-status: (string-ascii 20),
    total-operating-hours: uint,
    maintenance-due: bool,
    insurance-valid: bool,
    created-at: uint,
    last-updated: uint
  }
)

(define-map equipment-bookings
  uint
  {
    equipment-id: uint,
    renter: principal,
    start-date: uint,
    end-date: uint,
    rental-type: (string-ascii 20),
    total-cost: uint,
    deposit-amount: uint,
    status: (string-ascii 20),
    pickup-location: (string-ascii 100),
    return-location: (string-ascii 100),
    special-requirements: (string-ascii 200),
    created-at: uint
  }
)

(define-map maintenance-schedules
  uint
  {
    equipment-id: uint,
    maintenance-type: (string-ascii 30),
    scheduled-date: uint,
    estimated-duration: uint,
    maintenance-cost: uint,
    service-provider: (optional principal),
    status: (string-ascii 20),
    completion-date: uint,
    notes: (string-ascii 300),
    next-maintenance-due: uint
  }
)

(define-map equipment-utilization
  uint
  {
    total-bookings: uint,
    total-revenue: uint,
    total-rental-hours: uint,
    utilization-rate: uint,
    average-rating: uint,
    maintenance-cost: uint,
    profit-margin: uint,
    last-calculation: uint
  }
)

(define-map location-inventory
  (string-ascii 100)
  {
    total-equipment: uint,
    available-equipment: uint,
    equipment-types: (list 10 (string-ascii 50)),
    average-utilization: uint,
    total-revenue: uint
  }
)

(define-map operator-certifications
  { equipment-id: uint, operator: principal }
  {
    certification-level: uint,
    certified-date: uint,
    expiry-date: uint,
    training-hours: uint,
    verified-by: principal,
    safety-score: uint
  }
)

(define-map equipment-specifications
  uint
  {
    weight: uint,
    dimensions: (string-ascii 50),
    power-rating: uint,
    fuel-type: (string-ascii 20),
    operating-temperature: (string-ascii 30),
    safety-features: (list 5 (string-ascii 50)),
    attachments: (list 5 (string-ascii 50)),
    transportation-requirements: (string-ascii 100)
  }
)

;; Private Functions
(define-private (calculate-utilization-rate (equipment-id uint))
  (match (map-get? equipment-utilization equipment-id)
    utilization-data
    (let ((total-hours (get total-rental-hours utilization-data))
          (available-hours (* u8760 u1))) ;; Approximate hours per year
      (if (> available-hours u0)
        (/ (* total-hours u100) available-hours)
        u0
      )
    )
    u0
  )
)

(define-private (update-availability-status (equipment-id uint) (new-status (string-ascii 20)))
  (match (map-get? equipment-registry equipment-id)
    equipment-data
    (map-set equipment-registry equipment-id (merge equipment-data {
      availability-status: new-status,
      last-updated: burn-block-height
    }))
    false
  )
)

(define-private (check-maintenance-due (equipment-id uint))
  (match (map-get? equipment-registry equipment-id)
    equipment-data
    (let ((operating-hours (get total-operating-hours equipment-data))
          (maintenance-interval u500)) ;; Every 500 hours
      (>= (mod operating-hours maintenance-interval) u0)
    )
    false
  )
)

(define-private (update-location-inventory (location (string-ascii 100)) (equipment-type (string-ascii 50)) (available-change int))
  (let ((current-inventory (default-to {
    total-equipment: u0,
    available-equipment: u0,
    equipment-types: (list),
    average-utilization: u0,
    total-revenue: u0
  } (map-get? location-inventory location))))
    (map-set location-inventory location (merge current-inventory {
      available-equipment: (if (> available-change 0)
                            (+ (get available-equipment current-inventory) (to-uint available-change))
                            (- (get available-equipment current-inventory) (to-uint (* available-change -1)))),
      equipment-types: (unwrap-panic (as-max-len? 
                        (append (get equipment-types current-inventory) equipment-type) u10))
    }))
  )
)

(define-private (calculate-rental-cost (equipment-id uint) (rental-type (string-ascii 20)) (duration uint))
  (match (map-get? equipment-registry equipment-id)
    equipment-data
    (if (is-eq rental-type "hourly")
      (* (get hourly-rate equipment-data) duration)
      (if (is-eq rental-type "daily")
        (* (get daily-rate equipment-data) duration)
        u0
      )
    )
    u0
  )
)

;; Public Functions
(define-public (register-equipment (equipment-type (string-ascii 50)) (model (string-ascii 100))
                                  (serial-number (string-ascii 50)) (year uint) (hourly-rate uint)
                                  (daily-rate uint) (location (string-ascii 100)))
  (let ((equipment-id (var-get equipment-counter)))
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (> (len equipment-type) u0) ERR-INVALID-INPUT)
    (asserts! (> (len model) u0) ERR-INVALID-INPUT)
    (asserts! (> (len serial-number) u0) ERR-INVALID-INPUT)
    (asserts! (> year u1900) ERR-INVALID-INPUT)
    (asserts! (> hourly-rate u0) ERR-INVALID-INPUT)
    (asserts! (> daily-rate u0) ERR-INVALID-INPUT)
    
    ;; Pay registration fee
    (try! (stx-transfer? (var-get registration-fee) tx-sender CONTRACT-OWNER))
    
    (map-set equipment-registry equipment-id {
      owner: tx-sender,
      equipment-type: equipment-type,
      model: model,
      serial-number: serial-number,
      year: year,
      condition-score: u100, ;; Start with perfect condition
      hourly-rate: hourly-rate,
      daily-rate: daily-rate,
      location: location,
      availability-status: "available",
      total-operating-hours: u0,
      maintenance-due: false,
      insurance-valid: true,
      created-at: burn-block-height,
      last-updated: burn-block-height
    })
    
    ;; Initialize utilization tracking
    (map-set equipment-utilization equipment-id {
      total-bookings: u0,
      total-revenue: u0,
      total-rental-hours: u0,
      utilization-rate: u0,
      average-rating: u0,
      maintenance-cost: u0,
      profit-margin: u0,
      last-calculation: burn-block-height
    })
    
    ;; Update location inventory
    (update-location-inventory location equipment-type 1)
    
    (var-set equipment-counter (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (book-equipment (equipment-id uint) (start-date uint) (end-date uint)
                              (rental-type (string-ascii 20)) (deposit-amount uint)
                              (pickup-location (string-ascii 100)))
  (let ((booking-id (var-get booking-counter))
        (equipment-data (unwrap! (map-get? equipment-registry equipment-id) ERR-NOT-FOUND))
        (duration (- end-date start-date))
        (rental-cost (calculate-rental-cost equipment-id rental-type duration)))
    
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get availability-status equipment-data) "available") ERR-EQUIPMENT-UNAVAILABLE)
    (asserts! (not (get maintenance-due equipment-data)) ERR-MAINTENANCE-REQUIRED)
    (asserts! (> end-date start-date) ERR-INVALID-INPUT)
    (asserts! (> start-date burn-block-height) ERR-INVALID-INPUT)
    (asserts! (>= deposit-amount (/ rental-cost u4)) ERR-INVALID-INPUT) ;; Minimum 25% deposit
    
    ;; Transfer deposit to contract
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    
    (map-set equipment-bookings booking-id {
      equipment-id: equipment-id,
      renter: tx-sender,
      start-date: start-date,
      end-date: end-date,
      rental-type: rental-type,
      total-cost: rental-cost,
      deposit-amount: deposit-amount,
      status: "confirmed",
      pickup-location: pickup-location,
      return-location: pickup-location,
      special-requirements: "",
      created-at: burn-block-height
    })
    
    ;; Update equipment availability
    (update-availability-status equipment-id "booked")
    
    ;; Update location inventory
    (update-location-inventory (get location equipment-data) (get equipment-type equipment-data) -1)
    
    (var-set booking-counter (+ booking-id u1))
    (ok booking-id)
  )
)

(define-public (complete-rental (booking-id uint) (actual-hours-used uint) (condition-rating uint))
  (let ((booking-data (unwrap! (map-get? equipment-bookings booking-id) ERR-NOT-FOUND))
        (equipment-data (unwrap! (map-get? equipment-registry (get equipment-id booking-data)) ERR-NOT-FOUND)))
    
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get renter booking-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status booking-data) "confirmed") ERR-INVALID-STATUS)
    (asserts! (<= condition-rating u100) ERR-INVALID-INPUT)
    
    ;; Calculate final payment
    (let ((remaining-payment (- (get total-cost booking-data) (get deposit-amount booking-data)))
          (damage-deduction (if (< condition-rating u80) (* (get deposit-amount booking-data) (/ (- u100 condition-rating) u100)) u0))
          (final-payment (- remaining-payment damage-deduction)))
      
      ;; Process final payment
      (if (> final-payment u0)
        (begin
          (try! (stx-transfer? final-payment tx-sender (get owner equipment-data)))
          true
        )
        true
      )
      
      ;; Release deposit minus damages
      (let ((deposit-return (- (get deposit-amount booking-data) damage-deduction)))
        (if (> deposit-return u0)
          (begin
            (try! (as-contract (stx-transfer? deposit-return tx-sender tx-sender)))
            true
          )
          true
        )
      )
      
      ;; Update booking status
      (map-set equipment-bookings booking-id (merge booking-data {
        status: "completed"
      }))
      
      ;; Update equipment condition and hours
      (map-set equipment-registry (get equipment-id booking-data) (merge equipment-data {
        condition-score: (if (< condition-rating (get condition-score equipment-data))
                          condition-rating
                          (get condition-score equipment-data)),
        total-operating-hours: (+ (get total-operating-hours equipment-data) actual-hours-used),
        availability-status: "available",
        maintenance-due: (check-maintenance-due (get equipment-id booking-data)),
        last-updated: burn-block-height
      }))
      
      ;; Update utilization metrics
      (match (map-get? equipment-utilization (get equipment-id booking-data))
        util-data
        (map-set equipment-utilization (get equipment-id booking-data) (merge util-data {
          total-bookings: (+ (get total-bookings util-data) u1),
          total-revenue: (+ (get total-revenue util-data) (get total-cost booking-data)),
          total-rental-hours: (+ (get total-rental-hours util-data) actual-hours-used),
          utilization-rate: (calculate-utilization-rate (get equipment-id booking-data)),
          last-calculation: burn-block-height
        }))
        false
      )
      
      ;; Update location inventory
      (update-location-inventory (get location equipment-data) (get equipment-type equipment-data) 1)
    )
    
    (ok {
      booking-id: booking-id,
      final-payment: (- (get total-cost booking-data) (get deposit-amount booking-data)),
      condition-rating: condition-rating,
      hours-used: actual-hours-used
    })
  )
)

(define-public (schedule-maintenance (equipment-id uint) (maintenance-type (string-ascii 30))
                                   (scheduled-date uint) (estimated-duration uint) (maintenance-cost uint))
  (let ((maintenance-id (var-get maintenance-counter))
        (equipment-data (unwrap! (map-get? equipment-registry equipment-id) ERR-NOT-FOUND)))
    
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get owner equipment-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> scheduled-date burn-block-height) ERR-INVALID-INPUT)
    (asserts! (> estimated-duration u0) ERR-INVALID-INPUT)
    
    (map-set maintenance-schedules maintenance-id {
      equipment-id: equipment-id,
      maintenance-type: maintenance-type,
      scheduled-date: scheduled-date,
      estimated-duration: estimated-duration,
      maintenance-cost: maintenance-cost,
      service-provider: none,
      status: "scheduled",
      completion-date: u0,
      notes: "",
      next-maintenance-due: (+ scheduled-date (* estimated-duration u100)) ;; Rough calculation
    })
    
    ;; Update equipment status
    (update-availability-status equipment-id "maintenance")
    
    (var-set maintenance-counter (+ maintenance-id u1))
    (ok maintenance-id)
  )
)

(define-public (complete-maintenance (maintenance-id uint) (actual-cost uint) (notes (string-ascii 300)))
  (let ((maintenance-data (unwrap! (map-get? maintenance-schedules maintenance-id) ERR-NOT-FOUND))
        (equipment-data (unwrap! (map-get? equipment-registry (get equipment-id maintenance-data)) ERR-NOT-FOUND)))
    
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get owner equipment-data) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status maintenance-data) "scheduled") ERR-INVALID-STATUS)
    
    ;; Update maintenance record
    (map-set maintenance-schedules maintenance-id (merge maintenance-data {
      status: "completed",
      completion-date: burn-block-height,
      maintenance-cost: actual-cost,
      notes: notes
    }))
    
    ;; Update equipment condition and availability
    (map-set equipment-registry (get equipment-id maintenance-data) (merge equipment-data {
      condition-score: u100, ;; Reset to perfect condition after maintenance
      maintenance-due: false,
      availability-status: "available",
      last-updated: burn-block-height
    }))
    
    ;; Update utilization costs
    (match (map-get? equipment-utilization (get equipment-id maintenance-data))
      util-data
      (map-set equipment-utilization (get equipment-id maintenance-data) (merge util-data {
        maintenance-cost: (+ (get maintenance-cost util-data) actual-cost)
      }))
      false
    )
    
    (ok true)
  )
)

(define-public (add-equipment-specifications (equipment-id uint) (weight uint) (dimensions (string-ascii 50))
                                           (power-rating uint) (fuel-type (string-ascii 20)))
  (let ((equipment-data (unwrap! (map-get? equipment-registry equipment-id) ERR-NOT-FOUND)))
    (asserts! (var-get platform-enabled) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get owner equipment-data) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set equipment-specifications equipment-id {
      weight: weight,
      dimensions: dimensions,
      power-rating: power-rating,
      fuel-type: fuel-type,
      operating-temperature: "",
      safety-features: (list),
      attachments: (list),
      transportation-requirements: ""
    })
    
    (ok true)
  )
)

(define-public (set-registration-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set registration-fee new-fee)
    (ok new-fee)
  )
)

(define-public (toggle-platform (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set platform-enabled enabled)
    (ok enabled)
  )
)

;; Read-only functions
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment-registry equipment-id)
)

(define-read-only (get-booking (booking-id uint))
  (map-get? equipment-bookings booking-id)
)

(define-read-only (get-maintenance-schedule (maintenance-id uint))
  (map-get? maintenance-schedules maintenance-id)
)

(define-read-only (get-equipment-utilization (equipment-id uint))
  (map-get? equipment-utilization equipment-id)
)

(define-read-only (get-location-inventory (location (string-ascii 100)))
  (map-get? location-inventory location)
)

(define-read-only (get-equipment-specifications (equipment-id uint))
  (map-get? equipment-specifications equipment-id)
)

(define-read-only (calculate-rental-quote (equipment-id uint) (rental-type (string-ascii 20)) (duration uint))
  (calculate-rental-cost equipment-id rental-type duration)
)

(define-read-only (get-counters)
  {
    equipment: (var-get equipment-counter),
    bookings: (var-get booking-counter),
    maintenance: (var-get maintenance-counter)
  }
)

(define-read-only (get-registration-fee)
  (var-get registration-fee)
)

(define-read-only (is-platform-enabled)
  (var-get platform-enabled)
)

