;; Emergency Resource Coordinator Contract
;; Coordinate disaster response resources, volunteers, and supply distribution

;; Constants
(define-constant contract-admin tx-sender)
(define-constant err-admin-only (err u900))
(define-constant err-invalid-volunteer (err u901))
(define-constant err-resource-not-found (err u902))
(define-constant err-already-assigned (err u904))

;; Data Variables
(define-data-var next-volunteer-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-mission-id uint u1)

;; Data Maps
(define-map registered-volunteers
  { volunteer-id: uint }
  {
    volunteer-address: principal,
    name: (string-ascii 100),
    skills: (list 5 (string-ascii 50)),
    location: (string-ascii 100),
    availability: bool,
    missions-completed: uint,
    rating: uint
  }
)

(define-map emergency-resources
  { resource-id: uint }
  {
    resource-type: (string-ascii 50),
    quantity: uint,
    location: (string-ascii 100),
    provider: principal,
    allocated: bool
  }
)

(define-map rescue-missions
  { mission-id: uint }
  {
    mission-type: (string-ascii 50),
    location: (string-ascii 100),
    priority: uint,
    volunteers-needed: uint,
    volunteers-assigned: uint,
    status: (string-ascii 20)
  }
)

;; Public Functions

;; Register as volunteer
(define-public (register-volunteer
  (name (string-ascii 100))
  (skills (list 5 (string-ascii 50)))
  (location (string-ascii 100)))
  (let
    (
      (volunteer-id (var-get next-volunteer-id))
    )
    (map-set registered-volunteers
      { volunteer-id: volunteer-id }
      {
        volunteer-address: tx-sender,
        name: name,
        skills: skills,
        location: location,
        availability: true,
        missions-completed: u0,
        rating: u100
      }
    )
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

;; Add emergency resource
(define-public (add-resource
  (resource-type (string-ascii 50))
  (quantity uint)
  (location (string-ascii 100)))
  (let
    (
      (resource-id (var-get next-resource-id))
    )
    (map-set emergency-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        quantity: quantity,
        location: location,
        provider: tx-sender,
        allocated: false
      }
    )
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Create rescue mission
(define-public (create-mission
  (mission-type (string-ascii 50))
  (location (string-ascii 100))
  (priority uint)
  (volunteers-needed uint))
  (let
    (
      (mission-id (var-get next-mission-id))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    (map-set rescue-missions
      { mission-id: mission-id }
      {
        mission-type: mission-type,
        location: location,
        priority: priority,
        volunteers-needed: volunteers-needed,
        volunteers-assigned: u0,
        status: "active"
      }
    )
    (var-set next-mission-id (+ mission-id u1))
    (ok mission-id)
  )
)

;; Assign volunteer to mission
(define-public (assign-volunteer
  (volunteer-id uint)
  (mission-id uint))
  (let
    (
      (volunteer-data (unwrap! (map-get? registered-volunteers { volunteer-id: volunteer-id }) err-invalid-volunteer))
      (mission-data (unwrap! (map-get? rescue-missions { mission-id: mission-id }) err-resource-not-found))
    )
    (asserts! (get availability volunteer-data) err-already-assigned)
    (asserts! (< (get volunteers-assigned mission-data) (get volunteers-needed mission-data)) err-already-assigned)
    
    ;; Update mission
    (map-set rescue-missions
      { mission-id: mission-id }
      (merge mission-data {
        volunteers-assigned: (+ (get volunteers-assigned mission-data) u1)
      })
    )
    
    ;; Update volunteer availability
    (map-set registered-volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer-data { availability: false })
    )
    (ok true)
  )
)

;; Complete mission
(define-public (complete-mission (mission-id uint))
  (let
    (
      (mission-data (unwrap! (map-get? rescue-missions { mission-id: mission-id }) err-resource-not-found))
    )
    (asserts! (is-eq tx-sender contract-admin) err-admin-only)
    (map-set rescue-missions
      { mission-id: mission-id }
      (merge mission-data { status: "completed" })
    )
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? registered-volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-resource (resource-id uint))
  (map-get? emergency-resources { resource-id: resource-id })
)

(define-read-only (get-mission (mission-id uint))
  (map-get? rescue-missions { mission-id: mission-id })
)

(define-read-only (get-system-stats)
  {
    total-volunteers: (- (var-get next-volunteer-id) u1),
    total-resources: (- (var-get next-resource-id) u1),
    total-missions: (- (var-get next-mission-id) u1)
  }
)

