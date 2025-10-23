;; Aircraft Profitability Tracker Contract
;; Manages tokenized aircraft shares with revenue distribution adjusted for maintenance and fuel costs

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AIRCRAFT (err u101))
(define-constant ERR-INSUFFICIENT-SHARES (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-AIRCRAFT-EXISTS (err u104))
(define-constant ERR-NO-PENDING-REVENUE (err u105))
(define-constant ERR-AIRCRAFT-RETIRED (err u106))
(define-constant ERR-INVALID-STATUS (err u107))

;; Data Variables
(define-data-var next-aircraft-id uint u1)

;; Aircraft Status Types
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-MAINTENANCE u2)
(define-constant STATUS-RETIRED u3)

;; Data Maps
(define-map aircraft-registry
  { aircraft-id: uint }
  {
    model: (string-ascii 50),
    total-shares: uint,
    available-shares: uint,
    registration-number: (string-ascii 20),
    status: uint,
    total-revenue: uint,
    total-maintenance-costs: uint,
    total-fuel-costs: uint,
    creation-height: uint,
    owner: principal
  }
)

(define-map shareholder-balances
  { aircraft-id: uint, shareholder: principal }
  { shares: uint, last-claim-height: uint }
)

(define-map flight-records
  { aircraft-id: uint, flight-id: uint }
  {
    revenue: uint,
    fuel-cost: uint,
    flight-date: uint,
    distributed: bool
  }
)

(define-map maintenance-records
  { aircraft-id: uint, maintenance-id: uint }
  {
    cost: uint,
    maintenance-date: uint,
    description: (string-ascii 100),
    distributed: bool
  }
)

(define-map aircraft-flight-counter
  { aircraft-id: uint }
  { counter: uint }
)

(define-map aircraft-maintenance-counter
  { aircraft-id: uint }
  { counter: uint }
)

(define-map pending-distributions
  { aircraft-id: uint }
  { pending-revenue: uint, pending-expenses: uint }
)

;; Read-only functions
(define-read-only (get-aircraft-info (aircraft-id uint))
  (map-get? aircraft-registry { aircraft-id: aircraft-id })
)

(define-read-only (get-shareholder-balance (aircraft-id uint) (shareholder principal))
  (map-get? shareholder-balances { aircraft-id: aircraft-id, shareholder: shareholder })
)

(define-read-only (get-flight-record (aircraft-id uint) (flight-id uint))
  (map-get? flight-records { aircraft-id: aircraft-id, flight-id: flight-id })
)

(define-read-only (get-maintenance-record (aircraft-id uint) (maintenance-id uint))
  (map-get? maintenance-records { aircraft-id: aircraft-id, maintenance-id: maintenance-id })
)

(define-read-only (get-pending-distribution (aircraft-id uint))
  (default-to { pending-revenue: u0, pending-expenses: u0 }
    (map-get? pending-distributions { aircraft-id: aircraft-id }))
)

(define-read-only (calculate-shareholder-portion (aircraft-id uint) (shareholder principal))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) (err ERR-INVALID-AIRCRAFT)))
      (shareholder-data (unwrap! (get-shareholder-balance aircraft-id shareholder) (err ERR-INSUFFICIENT-SHARES)))
      (total-shares (get total-shares aircraft))
      (holder-shares (get shares shareholder-data))
      (pending (get-pending-distribution aircraft-id))
      (net-revenue (if (> (get pending-revenue pending) (get pending-expenses pending))
                      (- (get pending-revenue pending) (get pending-expenses pending))
                      u0))
    )
    (ok (/ (* net-revenue holder-shares) total-shares))
  )
)

(define-read-only (get-aircraft-profitability (aircraft-id uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) (err ERR-INVALID-AIRCRAFT)))
      (total-revenue (get total-revenue aircraft))
      (total-costs (+ (get total-maintenance-costs aircraft) (get total-fuel-costs aircraft)))
    )
    (ok {
      total-revenue: total-revenue,
      total-costs: total-costs,
      net-profit: (if (> total-revenue total-costs) (- total-revenue total-costs) u0),
      is-profitable: (> total-revenue total-costs)
    })
  )
)

;; Public functions
(define-public (register-aircraft (model (string-ascii 50)) (total-shares uint) (registration-number (string-ascii 20)))
  (let
    (
      (aircraft-id (var-get next-aircraft-id))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> total-shares u0) ERR-INVALID-AMOUNT)
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      {
        model: model,
        total-shares: total-shares,
        available-shares: total-shares,
        registration-number: registration-number,
        status: STATUS-ACTIVE,
        total-revenue: u0,
        total-maintenance-costs: u0,
        total-fuel-costs: u0,
        creation-height: burn-block-height,
        owner: tx-sender
      }
    )
    
    (map-set aircraft-flight-counter { aircraft-id: aircraft-id } { counter: u0 })
    (map-set aircraft-maintenance-counter { aircraft-id: aircraft-id } { counter: u0 })
    (map-set pending-distributions { aircraft-id: aircraft-id } { pending-revenue: u0, pending-expenses: u0 })
    
    (var-set next-aircraft-id (+ aircraft-id u1))
    (ok aircraft-id)
  )
)

(define-public (purchase-shares (aircraft-id uint) (share-amount uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
      (current-balance (default-to { shares: u0, last-claim-height: burn-block-height }
                                   (get-shareholder-balance aircraft-id tx-sender)))
    )
    (asserts! (is-eq (get status aircraft) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (> share-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= share-amount (get available-shares aircraft)) ERR-INSUFFICIENT-SHARES)
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      (merge aircraft { available-shares: (- (get available-shares aircraft) share-amount) })
    )
    
    (map-set shareholder-balances
      { aircraft-id: aircraft-id, shareholder: tx-sender }
      {
        shares: (+ (get shares current-balance) share-amount),
        last-claim-height: burn-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (record-flight-revenue (aircraft-id uint) (revenue uint) (fuel-cost uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
      (flight-counter (default-to { counter: u0 } (map-get? aircraft-flight-counter { aircraft-id: aircraft-id })))
      (flight-id (get counter flight-counter))
      (pending (get-pending-distribution aircraft-id))
    )
    (asserts! (is-eq tx-sender (get owner aircraft)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status aircraft) STATUS-ACTIVE) ERR-INVALID-STATUS)
    (asserts! (> revenue u0) ERR-INVALID-AMOUNT)
    
    (map-set flight-records
      { aircraft-id: aircraft-id, flight-id: flight-id }
      {
        revenue: revenue,
        fuel-cost: fuel-cost,
        flight-date: burn-block-height,
        distributed: false
      }
    )
    
    (map-set aircraft-flight-counter
      { aircraft-id: aircraft-id }
      { counter: (+ flight-id u1) }
    )
    
    (map-set pending-distributions
      { aircraft-id: aircraft-id }
      {
        pending-revenue: (+ (get pending-revenue pending) revenue),
        pending-expenses: (+ (get pending-expenses pending) fuel-cost)
      }
    )
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      (merge aircraft {
        total-revenue: (+ (get total-revenue aircraft) revenue),
        total-fuel-costs: (+ (get total-fuel-costs aircraft) fuel-cost)
      })
    )
    
    (ok flight-id)
  )
)

(define-public (record-maintenance (aircraft-id uint) (cost uint) (description (string-ascii 100)))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
      (maintenance-counter (default-to { counter: u0 } (map-get? aircraft-maintenance-counter { aircraft-id: aircraft-id })))
      (maintenance-id (get counter maintenance-counter))
      (pending (get-pending-distribution aircraft-id))
    )
    (asserts! (is-eq tx-sender (get owner aircraft)) ERR-NOT-AUTHORIZED)
    (asserts! (> cost u0) ERR-INVALID-AMOUNT)
    
    (map-set maintenance-records
      { aircraft-id: aircraft-id, maintenance-id: maintenance-id }
      {
        cost: cost,
        maintenance-date: burn-block-height,
        description: description,
        distributed: false
      }
    )
    
    (map-set aircraft-maintenance-counter
      { aircraft-id: aircraft-id }
      { counter: (+ maintenance-id u1) }
    )
    
    (map-set pending-distributions
      { aircraft-id: aircraft-id }
      {
        pending-revenue: (get pending-revenue pending),
        pending-expenses: (+ (get pending-expenses pending) cost)
      }
    )
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      (merge aircraft {
        total-maintenance-costs: (+ (get total-maintenance-costs aircraft) cost),
        status: STATUS-MAINTENANCE
      })
    )
    
    (ok maintenance-id)
  )
)

(define-public (claim-revenue (aircraft-id uint))
  (let
    (
      (shareholder-portion (unwrap! (calculate-shareholder-portion aircraft-id tx-sender) ERR-INSUFFICIENT-SHARES))
    )
    (asserts! (> shareholder-portion u0) ERR-NO-PENDING-REVENUE)
    
    ;; Update shareholder's last claim height
    (let
      (
        (shareholder-data (unwrap! (get-shareholder-balance aircraft-id tx-sender) ERR-INSUFFICIENT-SHARES))
      )
      (map-set shareholder-balances
        { aircraft-id: aircraft-id, shareholder: tx-sender }
        (merge shareholder-data { last-claim-height: burn-block-height })
      )
    )
    
    (ok shareholder-portion)
  )
)

(define-public (update-aircraft-status (aircraft-id uint) (new-status uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
    )
    (asserts! (is-eq tx-sender (get owner aircraft)) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq new-status STATUS-ACTIVE)
                 (or (is-eq new-status STATUS-MAINTENANCE)
                     (is-eq new-status STATUS-RETIRED)))
              ERR-INVALID-STATUS)
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      (merge aircraft { status: new-status })
    )
    
    (ok true)
  )
)

(define-public (retire-aircraft (aircraft-id uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
    )
    (asserts! (is-eq tx-sender (get owner aircraft)) ERR-NOT-AUTHORIZED)
    
    (map-set aircraft-registry
      { aircraft-id: aircraft-id }
      (merge aircraft { status: STATUS-RETIRED })
    )
    
    (ok true)
  )
)

(define-public (distribute-pending-revenue (aircraft-id uint))
  (let
    (
      (aircraft (unwrap! (get-aircraft-info aircraft-id) ERR-INVALID-AIRCRAFT))
      (pending (get-pending-distribution aircraft-id))
    )
    (asserts! (is-eq tx-sender (get owner aircraft)) ERR-NOT-AUTHORIZED)
    (asserts! (> (get pending-revenue pending) u0) ERR-NO-PENDING-REVENUE)
    
    ;; Reset pending distributions after recording
    (map-set pending-distributions
      { aircraft-id: aircraft-id }
      { pending-revenue: u0, pending-expenses: u0 }
    )
    
    (ok true)
  )
)

;; title: aircraft-profitability-tracker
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

