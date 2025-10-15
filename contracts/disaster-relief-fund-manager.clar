;; Disaster Relief Fund Manager Contract
;; Distribute disaster relief funds transparently and prevent fraud

;; Constants
(define-constant contract-admin tx-sender)
(define-constant err-admin-only (err u1000))
(define-constant err-invalid-victim (err u1001))
(define-constant err-insufficient-funds (err u1002))
(define-constant err-already-received-aid (err u1003))
(define-constant err-invalid-amount (err u1004))

;; Data Variables
(define-data-var next-victim-id uint u1)
(define-data-var next-fund-id uint u1)
(define-data-var total-funds-raised uint u0)
(define-data-var total-funds-distributed uint u0)

;; Data Maps
(define-map disaster-victims
  { victim-id: uint }
  {
    victim-address: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    disaster-type: (string-ascii 50),
    damage-assessment: uint,
    verification-status: (string-ascii 20),
    aid-received: uint,
    registration-date: uint
  }
)

(define-map relief-funds
  { fund-id: uint }
  {
    donor: principal,
    amount: uint,
    fund-type: (string-ascii 50),
    target-disaster: (string-ascii 100),
    donation-date: uint,
    allocated: bool
  }
)

(define-map aid-distributions
  { victim-id: uint, fund-id: uint }
  {
    amount-distributed: uint,
    distribution-date: uint,
    distribution-type: (string-ascii 50),
    verified: bool
  }
)

(define-map disaster-campaigns
  { campaign-id: uint }
  {
    campaign-name: (string-ascii 100),
    disaster-location: (string-ascii 100),
    target-amount: uint,
    raised-amount: uint,
    beneficiaries: uint,
    status: (string-ascii 20),
    start-date: uint,
    end-date: uint
  }
)

;; Public Functions

;; Register disaster victim
(define-public (register-victim
  (name (string-ascii 100))
  (location (string-ascii 100))
  (disaster-type (string-ascii 50))
  (damage-assessment uint))
  (let
    (
      (victim-id (var-get next-victim-id))
    )
    (map-set disaster-victims
      { victim-id: victim-id }
      {
        victim-address: tx-sender,
        name: name,
        location: location,
        disaster-type: disaster-type,
        damage-assessment: damage-assessment,
        verification-status: "pending",
        aid-received: u0,
        registration-date: block-height
      }
    )
    (var-set next-victim-id (+ victim-id u1))
    (ok victim-id)
  )
)

;; Donate to relief fund
(define-public (donate-funds
  (amount uint)
  (fund-type (string-ascii 50))
  (target-disaster (string-ascii 100)))
  (let
    (
      (fund-id (var-get next-fund-id))
    )
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set relief-funds
      { fund-id: fund-id }
      {
        donor: tx-sender,
        amount: amount,
        fund-type: fund-type,
        target-disaster: target-disaster,
        donation-date: block-height,
        allocated: false
      }
    )
    
    (var-set next-fund-id (+ fund-id u1))
    (var-set total-funds-raised (+ (var-get total-funds-raised) amount))
    (ok fund-id)
  )
)

;; Verify victim eligibility (admin only)
(define-public (verify-victim (victim-id uint))
  (let
    (
      (victim-data (unwrap! (map-get? disaster-victims { victim-id: victim-id }) err-invalid-victim))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    
    (map-set disaster-victims
      { victim-id: victim-id }
      (merge victim-data {
        verification-status: "verified"
      })
    )
    (ok true)
  )
)

;; Distribute aid to verified victim
(define-public (distribute-aid
  (victim-id uint)
  (fund-id uint)
  (amount uint)
  (distribution-type (string-ascii 50)))
  (let
    (
      (victim-data (unwrap! (map-get? disaster-victims { victim-id: victim-id }) err-invalid-victim))
      (fund-data (unwrap! (map-get? relief-funds { fund-id: fund-id }) err-insufficient-funds))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    (asserts! (is-eq (get verification-status victim-data) "verified") err-invalid-victim)
    (asserts! (not (get allocated fund-data)) err-already-received-aid)
    (asserts! (<= amount (get amount fund-data)) err-insufficient-funds)
    
    ;; Record distribution
    (map-set aid-distributions
      { victim-id: victim-id, fund-id: fund-id }
      {
        amount-distributed: amount,
        distribution-date: block-height,
        distribution-type: distribution-type,
        verified: true
      }
    )
    
    ;; Update victim aid received
    (map-set disaster-victims
      { victim-id: victim-id }
      (merge victim-data {
        aid-received: (+ (get aid-received victim-data) amount)
      })
    )
    
    ;; Mark fund as allocated
    (map-set relief-funds
      { fund-id: fund-id }
      (merge fund-data { allocated: true })
    )
    
    (var-set total-funds-distributed (+ (var-get total-funds-distributed) amount))
    (ok true)
  )
)

;; Create disaster campaign
(define-public (create-campaign
  (campaign-name (string-ascii 100))
  (disaster-location (string-ascii 100))
  (target-amount uint)
  (end-date uint))
  (let
    (
      (campaign-id (var-get next-fund-id))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    
    (map-set disaster-campaigns
      { campaign-id: campaign-id }
      {
        campaign-name: campaign-name,
        disaster-location: disaster-location,
        target-amount: target-amount,
        raised-amount: u0,
        beneficiaries: u0,
        status: "active",
        start-date: block-height,
        end-date: end-date
      }
    )
    (ok campaign-id)
  )
)

;; Update campaign progress
(define-public (update-campaign
  (campaign-id uint)
  (additional-funds uint)
  (new-beneficiaries uint))
  (let
    (
      (campaign-data (unwrap! (map-get? disaster-campaigns { campaign-id: campaign-id }) err-invalid-amount))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    
    (map-set disaster-campaigns
      { campaign-id: campaign-id }
      (merge campaign-data {
        raised-amount: (+ (get raised-amount campaign-data) additional-funds),
        beneficiaries: (+ (get beneficiaries campaign-data) new-beneficiaries)
      })
    )
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-victim (victim-id uint))
  (map-get? disaster-victims { victim-id: victim-id })
)

(define-read-only (get-fund (fund-id uint))
  (map-get? relief-funds { fund-id: fund-id })
)

(define-read-only (get-distribution (victim-id uint) (fund-id uint))
  (map-get? aid-distributions { victim-id: victim-id, fund-id: fund-id })
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? disaster-campaigns { campaign-id: campaign-id })
)

(define-read-only (get-fund-stats)
  {
    total-raised: (var-get total-funds-raised),
    total-distributed: (var-get total-funds-distributed),
    total-victims: (- (var-get next-victim-id) u1),
    available-funds: (- (var-get total-funds-raised) (var-get total-funds-distributed))
  }
)

