;; Warehouse Worker Safety Contract
;; A comprehensive workplace monitoring system for warehouse safety management

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-UNAUTHORIZED (err u103))
(define-constant ERR-INVALID-DATA (err u104))

;; Data Variables
(define-data-var next-incident-id uint u1)
(define-data-var next-training-id uint u1)
(define-data-var next-equipment-id uint u1)

;; Data Maps
;; Worker profiles with safety certifications
(define-map workers principal {
  name: (string-ascii 50),
  department: (string-ascii 30),
  safety-level: uint,
  last-training: uint,
  active: bool
})

;; Incident reports
(define-map incidents uint {
  reporter: principal,
  incident-type: (string-ascii 20),
  severity: uint,
  location: (string-ascii 50),
  description: (string-ascii 200),
  timestamp: uint,
  resolved: bool
})

;; Safety training records
(define-map training-records uint {
  worker: principal,
  training-type: (string-ascii 30),
  completion-date: uint,
  expiry-date: uint,
  certified: bool
})

;; Equipment maintenance tracking
(define-map equipment uint {
  name: (string-ascii 50),
  location: (string-ascii 50),
  last-maintenance: uint,
  next-maintenance: uint,
  status: (string-ascii 20),
  responsible-worker: principal
})

;; Worker certifications tracking
(define-map worker-certifications {worker: principal, training-type: (string-ascii 30)} {
  certified: bool,
  expiry-date: uint
})

;; Read-only functions
(define-read-only (get-worker (worker principal))
  (map-get? workers worker)
)

(define-read-only (get-incident (incident-id uint))
  (map-get? incidents incident-id)
)

(define-read-only (get-training-record (training-id uint))
  (map-get? training-records training-id)
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment equipment-id)
)

(define-read-only (get-worker-certification (worker principal) (training-type (string-ascii 30)))
  (map-get? worker-certifications {worker: worker, training-type: training-type})
)

(define-read-only (get-next-incident-id)
  (var-get next-incident-id)
)

(define-read-only (get-next-training-id)
  (var-get next-training-id)
)

(define-read-only (get-next-equipment-id)
  (var-get next-equipment-id)
)

;; Public functions
;; Register a new worker
(define-public (register-worker (worker principal) (name (string-ascii 50)) (department (string-ascii 30)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-none (map-get? workers worker)) ERR-ALREADY-EXISTS)
    (map-set workers worker {
      name: name,
      department: department,
      safety-level: u1,
      last-training: u0,
      active: true
    })
    (ok worker)
  )
)

;; Report a safety incident
(define-public (report-incident (incident-type (string-ascii 20)) (severity uint) (location (string-ascii 50)) (description (string-ascii 200)))
  (let (
    (incident-id (var-get next-incident-id))
    (current-block stacks-block-height)
  )
    (asserts! (is-some (map-get? workers tx-sender)) ERR-UNAUTHORIZED)
    (asserts! (<= severity u5) ERR-INVALID-DATA)
    (map-set incidents incident-id {
      reporter: tx-sender,
      incident-type: incident-type,
      severity: severity,
      location: location,
      description: description,
      timestamp: current-block,
      resolved: false
    })
    (var-set next-incident-id (+ incident-id u1))
    (ok incident-id)
  )
)

;; Complete safety training
(define-public (complete-training (worker principal) (training-type (string-ascii 30)) (expiry-blocks uint))
  (let (
    (training-id (var-get next-training-id))
    (current-block stacks-block-height)
    (expiry-date (+ current-block expiry-blocks))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-some (map-get? workers worker)) ERR-NOT-FOUND)
    (map-set training-records training-id {
      worker: worker,
      training-type: training-type,
      completion-date: current-block,
      expiry-date: expiry-date,
      certified: true
    })
    ;; Update worker certification
    (map-set worker-certifications {worker: worker, training-type: training-type} {
      certified: true,
      expiry-date: expiry-date
    })
    ;; Update worker's last training and safety level
    (match (map-get? workers worker)
      worker-data (map-set workers worker (merge worker-data {
        last-training: current-block,
        safety-level: (+ (get safety-level worker-data) u1)
      }))
      false
    )
    (var-set next-training-id (+ training-id u1))
    (ok training-id)
  )
)

;; Add equipment for maintenance tracking
(define-public (add-equipment (name (string-ascii 50)) (location (string-ascii 50)) (responsible-worker principal) (maintenance-interval uint))
  (let (
    (equipment-id (var-get next-equipment-id))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (is-some (map-get? workers responsible-worker)) ERR-NOT-FOUND)
    (map-set equipment equipment-id {
      name: name,
      location: location,
      last-maintenance: current-block,
      next-maintenance: (+ current-block maintenance-interval),
      status: "operational",
      responsible-worker: responsible-worker
    })
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

;; Update equipment maintenance
(define-public (update-equipment-maintenance (equipment-id uint) (maintenance-interval uint))
  (let (
    (current-block stacks-block-height)
  )
    (match (map-get? equipment equipment-id)
      equipment-data (begin
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get responsible-worker equipment-data))) ERR-UNAUTHORIZED)
        (map-set equipment equipment-id (merge equipment-data {
          last-maintenance: current-block,
          next-maintenance: (+ current-block maintenance-interval),
          status: "operational"
        }))
        (ok equipment-id)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Mark incident as resolved
(define-public (resolve-incident (incident-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (match (map-get? incidents incident-id)
      incident-data (begin
        (map-set incidents incident-id (merge incident-data {resolved: true}))
        (ok incident-id)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Update worker status
(define-public (update-worker-status (worker principal) (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (match (map-get? workers worker)
      worker-data (begin
        (map-set workers worker (merge worker-data {active: active}))
        (ok worker)
      )
      ERR-NOT-FOUND
    )
  )
)

