;; complaint-tracker
;; Tracks citizen complaints with resolution management and response time monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-input (err u103))
(define-constant err-invalid-status (err u105))

;; Data Variables
(define-data-var complaint-counter uint u0)
(define-data-var department-counter uint u0)

;; Data Maps
(define-map complaints
  uint
  {
    complainant: principal,
    category: (string-ascii 100),
    description: (string-utf8 500),
    location: (string-ascii 200),
    priority: uint,
    status: (string-ascii 20),
    assigned-department: (optional uint),
    created-at: uint,
    resolved-at: (optional uint),
    resolution-notes: (optional (string-utf8 500))
  }
)

(define-map departments
  uint
  {
    name: (string-ascii 100),
    manager: principal,
    active: bool,
    complaints-assigned: uint,
    complaints-resolved: uint
  }
)

(define-map complaint-updates
  uint
  (list 20 {
    updated-by: principal,
    update-note: (string-utf8 200),
    updated-at: uint
  })
)

(define-map user-complaints
  principal
  (list 50 uint)
)

(define-map authorized-staff principal bool)

;; Authorization
(define-public (add-staff (staff principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-staff staff true))
  )
)

(define-public (remove-staff (staff principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete authorized-staff staff))
  )
)

(define-read-only (is-staff (user principal))
  (default-to false (map-get? authorized-staff user))
)

;; Department Management
(define-public (create-department (name (string-ascii 100)) (manager principal))
  (let
    ((dept-id (+ (var-get department-counter) u1)))
    (asserts! (or (is-eq tx-sender contract-owner) (is-staff tx-sender)) err-unauthorized)
    (asserts! (> (len name) u0) err-invalid-input)
    
    (map-set departments dept-id {
      name: name,
      manager: manager,
      active: true,
      complaints-assigned: u0,
      complaints-resolved: u0
    })
    
    (var-set department-counter dept-id)
    (ok dept-id)
  )
)

(define-read-only (get-department (dept-id uint))
  (map-get? departments dept-id)
)

;; Complaint Management
(define-public (submit-complaint (category (string-ascii 100))
                                  (description (string-utf8 500))
                                  (location (string-ascii 200))
                                  (priority uint))
  (let
    (
      (complaint-id (+ (var-get complaint-counter) u1))
      (user-history (default-to (list) (map-get? user-complaints tx-sender)))
    )
    (asserts! (> (len category) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (<= priority u5) err-invalid-input)
    
    (map-set complaints complaint-id {
      complainant: tx-sender,
      category: category,
      description: description,
      location: location,
      priority: priority,
      status: "open",
      assigned-department: none,
      created-at: block-height,
      resolved-at: none,
      resolution-notes: none
    })
    
    (map-set user-complaints tx-sender
      (unwrap! (as-max-len? (append user-history complaint-id) u50) err-invalid-input))
    
    (var-set complaint-counter complaint-id)
    (ok complaint-id)
  )
)

(define-public (assign-complaint (complaint-id uint) (dept-id uint))
  (let
    (
      (complaint (unwrap! (map-get? complaints complaint-id) err-not-found))
      (department (unwrap! (map-get? departments dept-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-staff tx-sender)) err-unauthorized)
    (asserts! (get active department) err-invalid-status)
    
    (map-set complaints complaint-id
      (merge complaint {assigned-department: (some dept-id), status: "assigned"}))
    
    (map-set departments dept-id
      (merge department {complaints-assigned: (+ (get complaints-assigned department) u1)}))
    
    (ok true)
  )
)

(define-public (update-complaint-status (complaint-id uint)
                                         (new-status (string-ascii 20))
                                         (update-note (string-utf8 200)))
  (let
    (
      (complaint (unwrap! (map-get? complaints complaint-id) err-not-found))
      (updates (default-to (list) (map-get? complaint-updates complaint-id)))
    )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (is-staff tx-sender)
                  (is-eq tx-sender (get complainant complaint))) err-unauthorized)
    
    (map-set complaint-updates complaint-id
      (unwrap! (as-max-len? (append updates {
        updated-by: tx-sender,
        update-note: update-note,
        updated-at: block-height
      }) u20) err-invalid-input))
    
    (ok (map-set complaints complaint-id
      (merge complaint {status: new-status})))
  )
)

(define-public (resolve-complaint (complaint-id uint) (resolution (string-utf8 500)))
  (let
    (
      (complaint (unwrap! (map-get? complaints complaint-id) err-not-found))
      (dept-id (unwrap! (get assigned-department complaint) err-invalid-status))
      (department (unwrap! (map-get? departments dept-id) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (is-staff tx-sender)
                  (is-eq tx-sender (get manager department))) err-unauthorized)
    
    (map-set complaints complaint-id
      (merge complaint {
        status: "resolved",
        resolved-at: (some block-height),
        resolution-notes: (some resolution)
      }))
    
    (map-set departments dept-id
      (merge department {complaints-resolved: (+ (get complaints-resolved department) u1)}))
    
    (ok true)
  )
)

(define-read-only (get-complaint (complaint-id uint))
  (map-get? complaints complaint-id)
)

(define-read-only (get-user-complaints (user principal))
  (map-get? user-complaints user)
)

(define-read-only (get-complaint-updates (complaint-id uint))
  (map-get? complaint-updates complaint-id)
)

;; Counters
(define-read-only (get-complaint-counter)
  (ok (var-get complaint-counter))
)

(define-read-only (get-department-counter)
  (ok (var-get department-counter))
)
