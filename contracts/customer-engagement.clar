;; Utility Customer Engagement Platform
;; A smart contract for managing customer engagement, energy insights, and incentive tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))

;; Data Variables
(define-data-var next-customer-id uint u1)
(define-data-var next-program-id uint u1)

;; Data Maps
(define-map customers
  { customer-id: uint }
  { 
    principal: principal,
    energy-usage: uint,
    engagement-score: uint,
    total-incentives: uint,
    enrolled-programs: (list 10 uint)
  }
)

(define-map programs
  { program-id: uint }
  {
    name: (string-ascii 50),
    incentive-rate: uint,
    active: bool,
    total-participants: uint
  }
)

(define-map customer-program-enrollment
  { customer-id: uint, program-id: uint }
  {
    enrolled-at: uint,
    points-earned: uint,
    satisfaction-rating: uint
  }
)

(define-map energy-insights
  { customer-id: uint, month: uint }
  {
    usage-kwh: uint,
    cost-savings: uint,
    efficiency-score: uint,
    recommendations: (string-ascii 200)
  }
)

;; Public Functions

;; Register a new customer
(define-public (register-customer (customer-principal principal) (initial-usage uint))
  (let ((customer-id (var-get next-customer-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? customers { customer-id: customer-id })) err-already-exists)
    (map-set customers
      { customer-id: customer-id }
      {
        principal: customer-principal,
        energy-usage: initial-usage,
        engagement-score: u0,
        total-incentives: u0,
        enrolled-programs: (list)
      }
    )
    (var-set next-customer-id (+ customer-id u1))
    (ok customer-id)
  )
)

;; Create a new engagement program
(define-public (create-program (name (string-ascii 50)) (incentive-rate uint))
  (let ((program-id (var-get next-program-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set programs
      { program-id: program-id }
      {
        name: name,
        incentive-rate: incentive-rate,
        active: true,
        total-participants: u0
      }
    )
    (var-set next-program-id (+ program-id u1))
    (ok program-id)
  )
)

;; Enroll customer in a program
(define-public (enroll-in-program (customer-id uint) (program-id uint))
  (let (
    (customer-data (unwrap! (map-get? customers { customer-id: customer-id }) err-not-found))
    (program-data (unwrap! (map-get? programs { program-id: program-id }) err-not-found))
  )
    (asserts! (get active program-data) err-not-found)
    (map-set customer-program-enrollment
      { customer-id: customer-id, program-id: program-id }
      {
        enrolled-at: stacks-block-height,
        points-earned: u0,
        satisfaction-rating: u0
      }
    )
    ;; Update program participant count
    (map-set programs
      { program-id: program-id }
      (merge program-data { total-participants: (+ (get total-participants program-data) u1) })
    )
    (ok true)
  )
)

;; Award incentive points to customer
(define-public (award-incentive-points (customer-id uint) (program-id uint) (points uint))
  (let (
    (customer-data (unwrap! (map-get? customers { customer-id: customer-id }) err-not-found))
    (enrollment-data (unwrap! (map-get? customer-program-enrollment { customer-id: customer-id, program-id: program-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> points u0) err-invalid-amount)
    ;; Update enrollment points
    (map-set customer-program-enrollment
      { customer-id: customer-id, program-id: program-id }
      (merge enrollment-data { points-earned: (+ (get points-earned enrollment-data) points) })
    )
    ;; Update customer total incentives
    (map-set customers
      { customer-id: customer-id }
      (merge customer-data { total-incentives: (+ (get total-incentives customer-data) points) })
    )
    (ok true)
  )
)

;; Update customer satisfaction rating
(define-public (update-satisfaction-rating (customer-id uint) (program-id uint) (rating uint))
  (let (
    (enrollment-data (unwrap! (map-get? customer-program-enrollment { customer-id: customer-id, program-id: program-id }) err-not-found))
  )
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-amount)
    (map-set customer-program-enrollment
      { customer-id: customer-id, program-id: program-id }
      (merge enrollment-data { satisfaction-rating: rating })
    )
    (ok true)
  )
)

;; Record energy insights for a customer
(define-public (record-energy-insights (customer-id uint) (month uint) (usage-kwh uint) (cost-savings uint) (efficiency-score uint) (recommendations (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? customers { customer-id: customer-id })) err-not-found)
    (map-set energy-insights
      { customer-id: customer-id, month: month }
      {
        usage-kwh: usage-kwh,
        cost-savings: cost-savings,
        efficiency-score: efficiency-score,
        recommendations: recommendations
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get customer information
(define-read-only (get-customer (customer-id uint))
  (map-get? customers { customer-id: customer-id })
)

;; Get program information
(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

;; Get customer enrollment details
(define-read-only (get-customer-enrollment (customer-id uint) (program-id uint))
  (map-get? customer-program-enrollment { customer-id: customer-id, program-id: program-id })
)

;; Get energy insights for a customer and month
(define-read-only (get-energy-insights (customer-id uint) (month uint))
  (map-get? energy-insights { customer-id: customer-id, month: month })
)

;; Get next customer ID
(define-read-only (get-next-customer-id)
  (var-get next-customer-id)
)

;; Get next program ID
(define-read-only (get-next-program-id)
  (var-get next-program-id)
)


;; title: customer-engagement
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

