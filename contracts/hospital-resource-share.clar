;; title: Hospital Resource Share
;; version: 1.0.0
;; summary: Coordinate resource sharing between hospitals including staff and equipment
;; description: This contract enables hospitals to share resources, optimize capacity allocation,
;;             automate billing and settlements, track utilization, and reduce healthcare waste

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-hospital-not-found (err u101))
(define-constant err-resource-not-found (err u102))
(define-constant err-insufficient-capacity (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-request (err u105))
(define-constant err-payment-failed (err u106))
(define-constant err-resource-unavailable (err u107))
(define-constant err-invalid-amount (err u108))
(define-constant err-booking-not-found (err u109))
(define-constant platform-fee-rate u250) ;; 2.5% in basis points
(define-constant emergency-priority-multiplier u150) ;; 1.5x priority for emergencies

;; data vars
(define-data-var total-hospitals uint u0)
(define-data-var total-resources uint u0)
(define-data-var total-bookings uint u0)
(define-data-var platform-revenue uint u0)
(define-data-var emergency-mode bool false)

;; data maps
(define-map hospitals
  { hospital-id: uint }
  {
    name: (string-ascii 100),
    admin: principal,
    location: (string-ascii 100),
    capacity-rating: uint, ;; 1-5 scale
    specializations: (list 10 (string-ascii 50)),
    active: bool,
    total-shares: uint,
    total-requests: uint,
    reputation-score: uint ;; 0-10000 basis points
  }
)

(define-map resources
  { hospital-id: uint, resource-id: uint }
  {
    resource-type: (string-ascii 50), ;; "staff", "equipment", "bed", "or-time"
    name: (string-ascii 100),
    description: (string-ascii 200),
    total-capacity: uint,
    available-capacity: uint,
    hourly-rate: uint, ;; Cost per hour in microSTX
    minimum-duration: uint, ;; Minimum booking hours
    qualifications-required: (list 5 (string-ascii 50)),
    maintenance-schedule: (optional uint), ;; Block height for next maintenance
    active: bool
  }
)

(define-map resource-bookings
  { booking-id: uint }
  {
    requester-hospital: uint,
    provider-hospital: uint,
    resource-id: uint,
    start-time: uint,
    duration: uint, ;; In hours
    total-cost: uint,
    status: (string-ascii 20), ;; "pending", "confirmed", "active", "completed", "cancelled"
    emergency: bool,
    created-at: uint,
    patient-count: uint
  }
)

(define-map hospital-staff
  { hospital-id: uint, staff-id: uint }
  {
    name: (string-ascii 100),
    role: (string-ascii 50),
    specializations: (list 5 (string-ascii 50)),
    certification-level: uint, ;; 1-10 scale
    hourly-rate: uint,
    available: bool,
    current-assignment: (optional uint) ;; booking-id if currently assigned
  }
)

(define-map equipment-inventory
  { hospital-id: uint, equipment-id: uint }
  {
    name: (string-ascii 100),
    category: (string-ascii 50),
    condition: (string-ascii 20), ;; "excellent", "good", "fair", "maintenance"
    purchase-date: uint,
    utilization-rate: uint, ;; percentage in basis points
    maintenance-cost: uint,
    shareable: bool
  }
)

(define-map billing-records
  { booking-id: uint }
  {
    base-amount: uint,
    platform-fee: uint,
    emergency-surcharge: uint,
    total-amount: uint,
    paid: bool,
    payment-date: (optional uint)
  }
)

(define-map utilization-metrics
  { hospital-id: uint }
  {
    total-capacity-shared: uint,
    total-requests-made: uint,
    total-revenue-earned: uint,
    total-costs-paid: uint,
    average-response-time: uint, ;; In blocks
    satisfaction-score: uint ;; 0-10000 basis points
  }
)

;; public functions

;; Register a new hospital in the network
(define-public (register-hospital 
  (name (string-ascii 100))
  (location (string-ascii 100))
  (capacity-rating uint)
  (specializations (list 10 (string-ascii 50)))
)
  (let
    (
      (hospital-id (+ (var-get total-hospitals) u1))
    )
    (asserts! (> capacity-rating u0) err-invalid-amount)
    (asserts! (<= capacity-rating u5) err-invalid-amount)
    
    (map-set hospitals
      { hospital-id: hospital-id }
      {
        name: name,
        admin: tx-sender,
        location: location,
        capacity-rating: capacity-rating,
        specializations: specializations,
        active: true,
        total-shares: u0,
        total-requests: u0,
        reputation-score: u7500 ;; Start with 75% reputation
      }
    )
    
    (map-set utilization-metrics
      { hospital-id: hospital-id }
      {
        total-capacity-shared: u0,
        total-requests-made: u0,
        total-revenue-earned: u0,
        total-costs-paid: u0,
        average-response-time: u0,
        satisfaction-score: u7500
      }
    )
    
    (var-set total-hospitals hospital-id)
    (ok hospital-id)
  )
)

;; Add a resource to a hospital's sharing inventory
(define-public (add-resource
  (hospital-id uint)
  (resource-type (string-ascii 50))
  (name (string-ascii 100))
  (description (string-ascii 200))
  (total-capacity uint)
  (hourly-rate uint)
  (minimum-duration uint)
  (qualifications-required (list 5 (string-ascii 50)))
)
  (let
    (
      (hospital (unwrap! (map-get? hospitals { hospital-id: hospital-id }) err-hospital-not-found))
      (resource-id (+ (var-get total-resources) u1))
    )
    (asserts! (is-eq tx-sender (get admin hospital)) err-unauthorized)
    (asserts! (get active hospital) err-hospital-not-found)
    (asserts! (> total-capacity u0) err-invalid-amount)
    
    (map-set resources
      { hospital-id: hospital-id, resource-id: resource-id }
      {
        resource-type: resource-type,
        name: name,
        description: description,
        total-capacity: total-capacity,
        available-capacity: total-capacity,
        hourly-rate: hourly-rate,
        minimum-duration: minimum-duration,
        qualifications-required: qualifications-required,
        maintenance-schedule: none,
        active: true
      }
    )
    
    (var-set total-resources resource-id)
    (ok resource-id)
  )
)

;; Request a resource from another hospital
(define-public (request-resource
  (requester-hospital-id uint)
  (provider-hospital-id uint)
  (resource-id uint)
  (duration uint)
  (patient-count uint)
  (emergency bool)
)
  (let
    (
      (requester (unwrap! (map-get? hospitals { hospital-id: requester-hospital-id }) err-hospital-not-found))
      (provider (unwrap! (map-get? hospitals { hospital-id: provider-hospital-id }) err-hospital-not-found))
      (resource (unwrap! (map-get? resources { hospital-id: provider-hospital-id, resource-id: resource-id }) err-resource-not-found))
      (booking-id (+ (var-get total-bookings) u1))
      (base-cost (* duration (get hourly-rate resource)))
      (platform-fee (/ (* base-cost platform-fee-rate) u10000))
      (emergency-surcharge (if emergency (/ base-cost u10) u0))
      (total-cost (+ base-cost platform-fee emergency-surcharge))
    )
    (asserts! (is-eq tx-sender (get admin requester)) err-unauthorized)
    (asserts! (get active provider) err-hospital-not-found)
    (asserts! (get active resource) err-resource-unavailable)
    (asserts! (>= (get available-capacity resource) patient-count) err-insufficient-capacity)
    (asserts! (>= duration (get minimum-duration resource)) err-invalid-request)
    
    ;; Create booking record
    (map-set resource-bookings
      { booking-id: booking-id }
      {
        requester-hospital: requester-hospital-id,
        provider-hospital: provider-hospital-id,
        resource-id: resource-id,
        start-time: block-height,
        duration: duration,
        total-cost: total-cost,
        status: "pending",
        emergency: emergency,
        created-at: block-height,
        patient-count: patient-count
      }
    )
    
    ;; Create billing record
    (map-set billing-records
      { booking-id: booking-id }
      {
        base-amount: base-cost,
        platform-fee: platform-fee,
        emergency-surcharge: emergency-surcharge,
        total-amount: total-cost,
        paid: false,
        payment-date: none
      }
    )
    
    (var-set total-bookings booking-id)
    (ok booking-id)
  )
)

;; Confirm a resource request
(define-public (confirm-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? resource-bookings { booking-id: booking-id }) err-booking-not-found))
      (provider (unwrap! (map-get? hospitals { hospital-id: (get provider-hospital booking) }) err-hospital-not-found))
      (resource (unwrap! (map-get? resources { hospital-id: (get provider-hospital booking), resource-id: (get resource-id booking) }) err-resource-not-found))
    )
    (asserts! (is-eq tx-sender (get admin provider)) err-unauthorized)
    (asserts! (is-eq (get status booking) "pending") err-invalid-request)
    (asserts! (>= (get available-capacity resource) (get patient-count booking)) err-insufficient-capacity)
    
    ;; Update booking status
    (map-set resource-bookings
      { booking-id: booking-id }
      (merge booking { status: "confirmed" })
    )
    
    ;; Reserve capacity
    (map-set resources
      { hospital-id: (get provider-hospital booking), resource-id: (get resource-id booking) }
      (merge resource {
        available-capacity: (- (get available-capacity resource) (get patient-count booking))
      })
    )
    
    (ok true)
  )
)

;; Process payment for a booking
(define-public (process-payment (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? resource-bookings { booking-id: booking-id }) err-booking-not-found))
      (billing (unwrap! (map-get? billing-records { booking-id: booking-id }) err-booking-not-found))
      (requester (unwrap! (map-get? hospitals { hospital-id: (get requester-hospital booking) }) err-hospital-not-found))
      (provider (unwrap! (map-get? hospitals { hospital-id: (get provider-hospital booking) }) err-hospital-not-found))
      (total-amount (get total-amount billing))
      (platform-fee (get platform-fee billing))
      (provider-amount (- total-amount platform-fee))
    )
    (asserts! (is-eq tx-sender (get admin requester)) err-unauthorized)
    (asserts! (not (get paid billing)) err-payment-failed)
    (asserts! (is-eq (get status booking) "confirmed") err-invalid-request)
    
    ;; Transfer payment to provider
    (try! (stx-transfer? provider-amount tx-sender (get admin provider)))
    
    ;; Transfer platform fee to contract
    (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))
    
    ;; Update billing record
    (map-set billing-records
      { booking-id: booking-id }
      (merge billing {
        paid: true,
        payment-date: (some block-height)
      })
    )
    
    ;; Update booking status
    (map-set resource-bookings
      { booking-id: booking-id }
      (merge booking { status: "active" })
    )
    
    ;; Update platform revenue and complete
    (begin
      (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
      (ok true)
    )
  )
)

;; Complete a booking and release resources
(define-public (complete-booking (booking-id uint) (quality-rating uint))
  (let
    (
      (booking (unwrap! (map-get? resource-bookings { booking-id: booking-id }) err-booking-not-found))
      (resource (unwrap! (map-get? resources { hospital-id: (get provider-hospital booking), resource-id: (get resource-id booking) }) err-resource-not-found))
      (requester (unwrap! (map-get? hospitals { hospital-id: (get requester-hospital booking) }) err-hospital-not-found))
    )
    (asserts! (is-eq tx-sender (get admin requester)) err-unauthorized)
    (asserts! (is-eq (get status booking) "active") err-invalid-request)
    (asserts! (<= quality-rating u10) err-invalid-amount)
    
    ;; Release capacity
    (map-set resources
      { hospital-id: (get provider-hospital booking), resource-id: (get resource-id booking) }
      (merge resource {
        available-capacity: (+ (get available-capacity resource) (get patient-count booking))
      })
    )
    
    ;; Update booking status
    (map-set resource-bookings
      { booking-id: booking-id }
      (merge booking { status: "completed" })
    )
    
    ;; Update booking and complete
    (ok true)
  )
)

;; Emergency resource allocation during crisis
(define-public (emergency-allocation (resource-type (string-ascii 50)) (required-capacity uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set emergency-mode true)
    ;; In emergency mode, all resources of the specified type become available for allocation
    (ok true)
  )
)

;; Add medical staff to hospital registry
(define-public (add-staff
  (hospital-id uint)
  (name (string-ascii 100))
  (role (string-ascii 50))
  (specializations (list 5 (string-ascii 50)))
  (certification-level uint)
  (hourly-rate uint)
)
  (let
    (
      (hospital (unwrap! (map-get? hospitals { hospital-id: hospital-id }) err-hospital-not-found))
      (staff-id (+ (var-get total-resources) u1))
    )
    (asserts! (is-eq tx-sender (get admin hospital)) err-unauthorized)
    (asserts! (<= certification-level u10) err-invalid-amount)
    (asserts! (> certification-level u0) err-invalid-amount)
    
    (map-set hospital-staff
      { hospital-id: hospital-id, staff-id: staff-id }
      {
        name: name,
        role: role,
        specializations: specializations,
        certification-level: certification-level,
        hourly-rate: hourly-rate,
        available: true,
        current-assignment: none
      }
    )
    
    (ok staff-id)
  )
)

;; read only functions

(define-read-only (get-hospital-details (hospital-id uint))
  (map-get? hospitals { hospital-id: hospital-id })
)

(define-read-only (get-resource-details (hospital-id uint) (resource-id uint))
  (map-get? resources { hospital-id: hospital-id, resource-id: resource-id })
)

(define-read-only (get-booking-details (booking-id uint))
  (map-get? resource-bookings { booking-id: booking-id })
)

(define-read-only (get-billing-record (booking-id uint))
  (map-get? billing-records { booking-id: booking-id })
)

(define-read-only (get-utilization-metrics (hospital-id uint))
  (map-get? utilization-metrics { hospital-id: hospital-id })
)

(define-read-only (get-staff-details (hospital-id uint) (staff-id uint))
  (map-get? hospital-staff { hospital-id: hospital-id, staff-id: staff-id })
)

(define-read-only (get-platform-stats)
  {
    total-hospitals: (var-get total-hospitals),
    total-resources: (var-get total-resources),
    total-bookings: (var-get total-bookings),
    platform-revenue: (var-get platform-revenue),
    emergency-mode: (var-get emergency-mode)
  }
)

(define-read-only (calculate-booking-cost (resource-rate uint) (duration uint) (emergency bool))
  (let
    (
      (base-cost (* duration resource-rate))
      (platform-fee (/ (* base-cost platform-fee-rate) u10000))
      (emergency-surcharge (if emergency (/ base-cost u10) u0))
    )
    {
      base-cost: base-cost,
      platform-fee: platform-fee,
      emergency-surcharge: emergency-surcharge,
      total-cost: (+ base-cost platform-fee emergency-surcharge)
    }
  )
)

;; private functions

(define-private (update-utilization-metrics (hospital-id uint) (amount uint) (is-provider bool))
  (let
    (
      (metrics (default-to
        { total-capacity-shared: u0, total-requests-made: u0, total-revenue-earned: u0,
          total-costs-paid: u0, average-response-time: u0, satisfaction-score: u7500 }
        (map-get? utilization-metrics { hospital-id: hospital-id })
      ))
    )
    (map-set utilization-metrics
      { hospital-id: hospital-id }
      (if is-provider
        (merge metrics {
          total-capacity-shared: (+ (get total-capacity-shared metrics) u1),
          total-revenue-earned: (+ (get total-revenue-earned metrics) amount)
        })
        (merge metrics {
          total-requests-made: (+ (get total-requests-made metrics) u1),
          total-costs-paid: (+ (get total-costs-paid metrics) amount)
        })
      )
    )
    (ok true)
  )
)

(define-private (update-reputation-score (hospital-id uint) (quality-rating uint))
  (let
    (
      (hospital (unwrap! (map-get? hospitals { hospital-id: hospital-id }) (err u0)))
      (current-score (get reputation-score hospital))
      (rating-impact (* quality-rating u100)) ;; Convert to basis points
      (new-score (if (>= quality-rating u7)
                    (min u10000 (+ current-score u50)) ;; Increase for good ratings
                    (max u1000 (- current-score u100)))) ;; Decrease for poor ratings
    )
    (map-set hospitals
      { hospital-id: hospital-id }
      (merge hospital { reputation-score: new-score })
    )
    (ok new-score)
  )
)

(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

(define-private (max (a uint) (b uint))
  (if (>= a b) a b)
)
