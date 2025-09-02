;; Emergency Response Coordination Smart Contract
;; A blockchain-based first responder dispatch system for emergency services

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INCIDENT-NOT-FOUND (err u101))
(define-constant ERR-RESPONDER-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-RESOURCE-NOT-AVAILABLE (err u104))

;; Data Types
(define-map incidents
  { incident-id: uint }
  {
    location: (string-ascii 100),
    incident-type: (string-ascii 50),
    severity: uint,
    status: (string-ascii 20),
    reporter: principal,
    created-at: uint,
    assigned-responders: (list 5 principal),
    estimated-resources-needed: uint
  }
)

(define-map responders
  { responder-id: principal }
  {
    name: (string-ascii 50),
    agency: (string-ascii 30),
    specialization: (string-ascii 30),
    status: (string-ascii 20),
    current-incident: (optional uint),
    response-count: uint
  }
)

(define-map resources
  { resource-type: (string-ascii 30) }
  {
    available-count: uint,
    allocated-count: uint,
    agency-owner: (string-ascii 30)
  }
)

(define-map incident-communications
  { incident-id: uint, message-id: uint }
  {
    sender: principal,
    message: (string-ascii 200),
    timestamp: uint,
    priority: uint
  }
)

;; Data Variables
(define-data-var next-incident-id uint u1)
(define-data-var next-message-id uint u1)
(define-data-var authorized-dispatchers (list 10 principal) (list CONTRACT-OWNER))

;; Authorization Functions
(define-private (is-authorized-dispatcher (user principal))
  (is-some (index-of (var-get authorized-dispatchers) user))
)

;; Responder Management
(define-public (register-responder (name (string-ascii 50)) (agency (string-ascii 30)) (specialization (string-ascii 30)))
  (let ((responder-data {
          name: name,
          agency: agency,
          specialization: specialization,
          status: "available",
          current-incident: none,
          response-count: u0
        }))
    (ok (map-set responders { responder-id: tx-sender } responder-data))
  )
)

(define-public (update-responder-status (new-status (string-ascii 20)))
  (let ((existing-responder (unwrap! (map-get? responders { responder-id: tx-sender }) ERR-RESPONDER-NOT-FOUND)))
    (ok (map-set responders
      { responder-id: tx-sender }
      (merge existing-responder { status: new-status })
    ))
  )
)

;; Incident Management
(define-public (create-incident (location (string-ascii 100)) (incident-type (string-ascii 50)) (severity uint) (estimated-resources uint))
  (let ((incident-id (var-get next-incident-id))
        (incident-data {
          location: location,
          incident-type: incident-type,
          severity: severity,
          status: "reported",
          reporter: tx-sender,
          created-at: stacks-block-height,
          assigned-responders: (list),
          estimated-resources-needed: estimated-resources
        }))
    (map-set incidents { incident-id: incident-id } incident-data)
    (var-set next-incident-id (+ incident-id u1))
    (ok incident-id)
  )
)

(define-public (assign-responder-to-incident (incident-id uint) (responder principal))
  (let ((incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND))
        (responder-info (unwrap! (map-get? responders { responder-id: responder }) ERR-RESPONDER-NOT-FOUND)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status responder-info) "available") ERR-RESOURCE-NOT-AVAILABLE)
    
    ;; Update incident with assigned responder
    (map-set incidents
      { incident-id: incident-id }
      (merge incident {
        assigned-responders: (unwrap! (as-max-len? (append (get assigned-responders incident) responder) u5) ERR-RESOURCE-NOT-AVAILABLE),
        status: "active"
      })
    )
    
    ;; Update responder status
    (map-set responders
      { responder-id: responder }
      (merge responder-info {
        status: "deployed",
        current-incident: (some incident-id),
        response-count: (+ (get response-count responder-info) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (update-incident-status (incident-id uint) (new-status (string-ascii 20)))
  (let ((incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    
    ;; If closing incident, free up assigned responders
    (if (is-eq new-status "resolved")
      (begin
        (map free-responder (get assigned-responders incident))
        (map-set incidents
          { incident-id: incident-id }
          (merge incident { status: new-status, assigned-responders: (list) })
        )
      )
      (map-set incidents
        { incident-id: incident-id }
        (merge incident { status: new-status })
      )
    )
    (ok true)
  )
)

;; Resource Management
(define-public (register-resource (resource-type (string-ascii 30)) (count uint) (agency (string-ascii 30)))
  (let ((resource-data {
          available-count: count,
          allocated-count: u0,
          agency-owner: agency
        }))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (ok (map-set resources { resource-type: resource-type } resource-data))
  )
)

(define-public (allocate-resource (resource-type (string-ascii 30)) (amount uint))
  (let ((resource (unwrap! (map-get? resources { resource-type: resource-type }) ERR-RESOURCE-NOT-AVAILABLE)))
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get available-count resource) amount) ERR-RESOURCE-NOT-AVAILABLE)
    
    (ok (map-set resources
      { resource-type: resource-type }
      (merge resource {
        available-count: (- (get available-count resource) amount),
        allocated-count: (+ (get allocated-count resource) amount)
      })
    ))
  )
)

;; Communication System
(define-public (send-communication (incident-id uint) (message (string-ascii 200)) (priority uint))
  (let ((message-id (var-get next-message-id))
        (communication-data {
          sender: tx-sender,
          message: message,
          timestamp: stacks-block-height,
          priority: priority
        }))
    (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-INCIDENT-NOT-FOUND)
    
    (map-set incident-communications
      { incident-id: incident-id, message-id: message-id }
      communication-data
    )
    (var-set next-message-id (+ message-id u1))
    (ok message-id)
  )
)

;; Helper Functions
(define-private (free-responder (responder principal))
  (match (map-get? responders { responder-id: responder })
    responder-info (begin
      (map-set responders
        { responder-id: responder }
        (merge responder-info {
          status: "available",
          current-incident: none
        })
      )
      true
    )
    false
  )
)

;; Administrative Functions
(define-public (add-authorized-dispatcher (dispatcher principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set authorized-dispatchers
      (unwrap! (as-max-len? (append (var-get authorized-dispatchers) dispatcher) u10) ERR-RESOURCE-NOT-AVAILABLE)
    )
    (ok true)
  )
)

;; Read-Only Functions
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

(define-read-only (get-responder (responder-id principal))
  (map-get? responders { responder-id: responder-id })
)

(define-read-only (get-resource-availability (resource-type (string-ascii 30)))
  (map-get? resources { resource-type: resource-type })
)

(define-read-only (get-incident-communication (incident-id uint) (message-id uint))
  (map-get? incident-communications { incident-id: incident-id, message-id: message-id })
)

(define-read-only (get-next-incident-id)
  (var-get next-incident-id)
)

(define-read-only (is-dispatcher-authorized (dispatcher principal))
  (is-authorized-dispatcher dispatcher)
)
