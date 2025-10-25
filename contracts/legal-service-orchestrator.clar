;; Legal Service Orchestrator Contract
;; Coordinates legal services across firms with billing, credentials, and dispute handling

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-params (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-funds (err u105))

;; Status constants
(define-constant firm-status-active u1)
(define-constant firm-status-suspended u2)

(define-constant engagement-status-proposed u1)
(define-constant engagement-status-active u2)
(define-constant engagement-status-completed u3)
(define-constant engagement-status-disputed u4)

;; Data Variables
(define-data-var firm-nonce uint u0)
(define-data-var service-nonce uint u0)
(define-data-var engagement-nonce uint u0)
(define-data-var billing-nonce uint u0)
(define-data-var dispute-nonce uint u0)

;; Data Maps

;; Law Firms
(define-map firms
  uint
  {
    principal-contact: principal,
    name: (string-ascii 100),
    jurisdictions: (list 20 (string-ascii 50)),
    specializations: (list 10 (string-ascii 100)),
    total-engagements: uint,
    rating: uint,
    status: uint,
    registered-at: uint
  }
)

;; Firm Credentials
(define-map credentials
  { firm-id: uint, credential-type: (string-ascii 50) }
  {
    verified: bool,
    verified-by: (optional principal),
    verified-at: (optional uint),
    expires-at: (optional uint)
  }
)

;; Legal Services
(define-map services
  uint
  {
    firm-id: uint,
    service-type: (string-ascii 100),
    jurisdiction: (string-ascii 50),
    hourly-rate: uint,
    available: bool,
    created-at: uint
  }
)

;; Client Engagements
(define-map engagements
  uint
  {
    client: principal,
    firm-id: uint,
    service-id: uint,
    description: (string-ascii 200),
    estimated-hours: uint,
    total-billed: uint,
    status: uint,
    started-at: uint,
    completed-at: (optional uint)
  }
)

;; Billing Records
(define-map billing-records
  uint
  {
    engagement-id: uint,
    amount: uint,
    hours-worked: uint,
    description: (string-ascii 200),
    paid: bool,
    billed-at: uint,
    paid-at: (optional uint)
  }
)

;; Disputes
(define-map disputes
  uint
  {
    engagement-id: uint,
    raised-by: principal,
    reason: (string-ascii 500),
    status: uint,
    resolution: (optional (string-ascii 500)),
    raised-at: uint,
    resolved-at: (optional uint)
  }
)

;; Read-only functions

(define-read-only (get-firm (firm-id uint))
  (map-get? firms firm-id)
)

(define-read-only (get-credential (firm-id uint) (credential-type (string-ascii 50)))
  (map-get? credentials { firm-id: firm-id, credential-type: credential-type })
)

(define-read-only (get-service (service-id uint))
  (map-get? services service-id)
)

(define-read-only (get-engagement (engagement-id uint))
  (map-get? engagements engagement-id)
)

(define-read-only (get-billing-record (billing-id uint))
  (map-get? billing-records billing-id)
)

(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes dispute-id)
)

;; Public functions

;; Register law firm
(define-public (register-firm
  (name (string-ascii 100))
  (jurisdictions (list 20 (string-ascii 50)))
  (specializations (list 10 (string-ascii 100))))
  (let
    (
      (firm-id (+ (var-get firm-nonce) u1))
    )
    (map-set firms firm-id {
      principal-contact: tx-sender,
      name: name,
      jurisdictions: jurisdictions,
      specializations: specializations,
      total-engagements: u0,
      rating: u100,
      status: firm-status-active,
      registered-at: block-height
    })
    (var-set firm-nonce firm-id)
    (ok firm-id)
  )
)

;; Add credential to firm
(define-public (add-credential
  (firm-id uint)
  (credential-type (string-ascii 50))
  (expires-at (optional uint)))
  (let
    (
      (firm (unwrap! (map-get? firms firm-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get principal-contact firm)) err-unauthorized)
    (ok (map-set credentials
      { firm-id: firm-id, credential-type: credential-type }
      {
        verified: false,
        verified-by: none,
        verified-at: none,
        expires-at: expires-at
      }
    ))
  )
)

;; Verify credential (authorized verifiers only)
(define-public (verify-credential
  (firm-id uint)
  (credential-type (string-ascii 50)))
  (let
    (
      (credential (unwrap! (map-get? credentials 
        { firm-id: firm-id, credential-type: credential-type }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set credentials
      { firm-id: firm-id, credential-type: credential-type }
      (merge credential {
        verified: true,
        verified-by: (some tx-sender),
        verified-at: (some block-height)
      })
    ))
  )
)

;; List legal service
(define-public (list-service
  (firm-id uint)
  (service-type (string-ascii 100))
  (jurisdiction (string-ascii 50))
  (hourly-rate uint))
  (let
    (
      (firm (unwrap! (map-get? firms firm-id) err-not-found))
      (service-id (+ (var-get service-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get principal-contact firm)) err-unauthorized)
    (asserts! (> hourly-rate u0) err-invalid-params)
    (map-set services service-id {
      firm-id: firm-id,
      service-type: service-type,
      jurisdiction: jurisdiction,
      hourly-rate: hourly-rate,
      available: true,
      created-at: block-height
    })
    (var-set service-nonce service-id)
    (ok service-id)
  )
)

;; Create client engagement
(define-public (create-engagement
  (firm-id uint)
  (service-id uint)
  (description (string-ascii 200))
  (estimated-hours uint))
  (let
    (
      (firm (unwrap! (map-get? firms firm-id) err-not-found))
      (service (unwrap! (map-get? services service-id) err-not-found))
      (engagement-id (+ (var-get engagement-nonce) u1))
    )
    (asserts! (is-eq (get firm-id service) firm-id) err-invalid-params)
    (asserts! (get available service) err-invalid-status)
    (asserts! (> estimated-hours u0) err-invalid-params)
    
    (map-set engagements engagement-id {
      client: tx-sender,
      firm-id: firm-id,
      service-id: service-id,
      description: description,
      estimated-hours: estimated-hours,
      total-billed: u0,
      status: engagement-status-proposed,
      started-at: block-height,
      completed-at: none
    })
    
    (var-set engagement-nonce engagement-id)
    (ok engagement-id)
  )
)

;; Activate engagement (firm confirms)
(define-public (activate-engagement (engagement-id uint))
  (let
    (
      (engagement (unwrap! (map-get? engagements engagement-id) err-not-found))
      (firm (unwrap! (map-get? firms (get firm-id engagement)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get principal-contact firm)) err-unauthorized)
    (asserts! (is-eq (get status engagement) engagement-status-proposed) err-invalid-status)
    (ok (map-set engagements engagement-id (merge engagement {
      status: engagement-status-active
    })))
  )
)

;; Submit billing
(define-public (submit-billing
  (engagement-id uint)
  (amount uint)
  (hours-worked uint)
  (description (string-ascii 200)))
  (let
    (
      (engagement (unwrap! (map-get? engagements engagement-id) err-not-found))
      (firm (unwrap! (map-get? firms (get firm-id engagement)) err-not-found))
      (billing-id (+ (var-get billing-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get principal-contact firm)) err-unauthorized)
    (asserts! (is-eq (get status engagement) engagement-status-active) err-invalid-status)
    (asserts! (> amount u0) err-invalid-params)
    
    (map-set billing-records billing-id {
      engagement-id: engagement-id,
      amount: amount,
      hours-worked: hours-worked,
      description: description,
      paid: false,
      billed-at: block-height,
      paid-at: none
    })
    
    (map-set engagements engagement-id (merge engagement {
      total-billed: (+ (get total-billed engagement) amount)
    }))
    
    (var-set billing-nonce billing-id)
    (ok billing-id)
  )
)

;; Pay billing
(define-public (pay-billing (billing-id uint))
  (let
    (
      (billing (unwrap! (map-get? billing-records billing-id) err-not-found))
      (engagement (unwrap! (map-get? engagements (get engagement-id billing)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client engagement)) err-unauthorized)
    (asserts! (not (get paid billing)) err-invalid-status)
    (ok (map-set billing-records billing-id (merge billing {
      paid: true,
      paid-at: (some block-height)
    })))
  )
)

;; Complete engagement
(define-public (complete-engagement (engagement-id uint))
  (let
    (
      (engagement (unwrap! (map-get? engagements engagement-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get client engagement)) err-unauthorized)
    (asserts! (is-eq (get status engagement) engagement-status-active) err-invalid-status)
    
    ;; Update firm stats
    (match (map-get? firms (get firm-id engagement))
      firm-data
        (map-set firms (get firm-id engagement) (merge firm-data {
          total-engagements: (+ (get total-engagements firm-data) u1)
        }))
      false
    )
    
    (ok (map-set engagements engagement-id (merge engagement {
      status: engagement-status-completed,
      completed-at: (some block-height)
    })))
  )
)

;; Raise dispute
(define-public (raise-dispute
  (engagement-id uint)
  (reason (string-ascii 500)))
  (let
    (
      (engagement (unwrap! (map-get? engagements engagement-id) err-not-found))
      (dispute-id (+ (var-get dispute-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get client engagement)) err-unauthorized)
    (map-set disputes dispute-id {
      engagement-id: engagement-id,
      raised-by: tx-sender,
      reason: reason,
      status: u1,
      resolution: none,
      raised-at: block-height,
      resolved-at: none
    })
    
    (map-set engagements engagement-id (merge engagement {
      status: engagement-status-disputed
    }))
    
    (var-set dispute-nonce dispute-id)
    (ok dispute-id)
  )
)

;; Resolve dispute (owner only)
(define-public (resolve-dispute
  (dispute-id uint)
  (resolution (string-ascii 500)))
  (let
    (
      (dispute (unwrap! (map-get? disputes dispute-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set disputes dispute-id (merge dispute {
      status: u2,
      resolution: (some resolution),
      resolved-at: (some block-height)
    })))
  )
)

;; Update firm status
(define-public (update-firm-status (firm-id uint) (new-status uint))
  (let
    (
      (firm (unwrap! (map-get? firms firm-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get principal-contact firm)) err-unauthorized)
    (ok (map-set firms firm-id (merge firm { status: new-status })))
  )
)


;; title: legal-service-orchestrator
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

