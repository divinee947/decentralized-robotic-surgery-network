;; Remote Surgery Coordinator Contract
;; Coordinates remote surgical procedures and robotic operations
;; Manages surgeon-robot interfaces, ensures surgical precision, and tracks patient outcomes

;; Constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_PROCEDURE_ACTIVE (err u409))
(define-constant ERR_EQUIPMENT_UNAVAILABLE (err u503))
(define-constant ERR_INSUFFICIENT_PRECISION (err u422))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_PROCEDURES_PER_DAY u10)
(define-constant MIN_PRECISION_SCORE u95)
(define-constant EMERGENCY_TIMEOUT u3600) ;; 1 hour in seconds

;; Data Variables
(define-data-var total-procedures uint u0)
(define-data-var active-procedures uint u0)
(define-data-var emergency-protocols-enabled bool true)

;; Data Maps
(define-map surgical-procedures
  { procedure-id: uint }
  {
    patient-id: uint,
    surgeon-principal: principal,
    robot-system-id: uint,
    procedure-type: (string-ascii 50),
    scheduled-timestamp: uint,
    status: (string-ascii 20),
    precision-score: uint,
    duration-minutes: uint,
    complications: bool,
    outcome-rating: uint
  }
)

(define-map surgeon-credentials
  { surgeon-principal: principal }
  {
    certification-level: uint,
    specializations: (list 10 (string-ascii 30)),
    procedures-completed: uint,
    success-rate: uint,
    last-certification-date: uint,
    remote-surgery-authorized: bool
  }
)

(define-map robotic-systems
  { system-id: uint }
  {
    system-name: (string-ascii 30),
    location: (string-ascii 50),
    precision-rating: uint,
    last-maintenance: uint,
    operational-status: (string-ascii 20),
    surgeon-assigned: (optional principal)
  }
)

(define-map patient-records
  { patient-id: uint }
  {
    age: uint,
    medical-history-hash: (string-ascii 64),
    consent-timestamp: uint,
    emergency-contact: (string-ascii 100),
    procedure-count: uint
  }
)

(define-map telepresence-sessions
  { session-id: uint }
  {
    procedure-id: uint,
    connection-quality: uint,
    latency-ms: uint,
    backup-surgeon: (optional principal),
    start-timestamp: uint,
    end-timestamp: (optional uint)
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-authorized-surgeon (surgeon principal))
  (match (map-get? surgeon-credentials { surgeon-principal: surgeon })
    credentials (get remote-surgery-authorized credentials)
    false
  )
)

(define-private (is-system-available (system-id uint))
  (match (map-get? robotic-systems { system-id: system-id })
    system (is-eq (get operational-status system) "available")
    false
  )
)

;; Surgeon Management Functions
(define-public (register-surgeon 
  (certifications (list 10 (string-ascii 30)))
  (certification-level uint))
  (begin
    (asserts! (> certification-level u0) ERR_INVALID_INPUT)
    (asserts! (<= certification-level u5) ERR_INVALID_INPUT)
    (ok (map-set surgeon-credentials
      { surgeon-principal: tx-sender }
      {
        certification-level: certification-level,
        specializations: certifications,
        procedures-completed: u0,
        success-rate: u100,
        last-certification-date: block-height,
        remote-surgery-authorized: (>= certification-level u3)
      }
    ))
  )
)

(define-public (update-surgeon-credentials 
  (surgeon principal)
  (new-certification-level uint)
  (new-specializations (list 10 (string-ascii 30))))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> new-certification-level u0) ERR_INVALID_INPUT)
    (asserts! (<= new-certification-level u5) ERR_INVALID_INPUT)
    (match (map-get? surgeon-credentials { surgeon-principal: surgeon })
      existing-credentials
      (ok (map-set surgeon-credentials
        { surgeon-principal: surgeon }
        (merge existing-credentials {
          certification-level: new-certification-level,
          specializations: new-specializations,
          last-certification-date: block-height,
          remote-surgery-authorized: (>= new-certification-level u3)
        })
      ))
      ERR_NOT_FOUND
    )
  )
)

;; Equipment Management Functions
(define-public (register-robotic-system
  (system-name (string-ascii 30))
  (location (string-ascii 50))
  (precision-rating uint))
  (let ((system-id (+ (var-get total-procedures) u1000)))
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (>= precision-rating MIN_PRECISION_SCORE) ERR_INSUFFICIENT_PRECISION)
    (ok (map-set robotic-systems
      { system-id: system-id }
      {
        system-name: system-name,
        location: location,
        precision-rating: precision-rating,
        last-maintenance: block-height,
        operational-status: "available",
        surgeon-assigned: none
      }
    ))
  )
)

(define-public (update-system-status
  (system-id uint)
  (new-status (string-ascii 20)))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (match (map-get? robotic-systems { system-id: system-id })
      existing-system
      (ok (map-set robotic-systems
        { system-id: system-id }
        (merge existing-system { operational-status: new-status })
      ))
      ERR_NOT_FOUND
    )
  )
)

;; Patient Management Functions
(define-public (register-patient
  (patient-id uint)
  (age uint)
  (medical-history-hash (string-ascii 64))
  (emergency-contact (string-ascii 100)))
  (begin
    (asserts! (> age u0) ERR_INVALID_INPUT)
    (asserts! (< age u150) ERR_INVALID_INPUT)
    (ok (map-set patient-records
      { patient-id: patient-id }
      {
        age: age,
        medical-history-hash: medical-history-hash,
        consent-timestamp: block-height,
        emergency-contact: emergency-contact,
        procedure-count: u0
      }
    ))
  )
)

;; Core Surgery Coordination Functions
(define-public (schedule-remote-surgery
  (patient-id uint)
  (robot-system-id uint)
  (procedure-type (string-ascii 50))
  (scheduled-timestamp uint))
  (let ((procedure-id (+ (var-get total-procedures) u1)))
    (asserts! (is-authorized-surgeon tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-system-available robot-system-id) ERR_EQUIPMENT_UNAVAILABLE)
    (asserts! (> scheduled-timestamp block-height) ERR_INVALID_INPUT)
    
    ;; Verify patient exists
    (asserts! (is-some (map-get? patient-records { patient-id: patient-id })) ERR_NOT_FOUND)
    
    ;; Create procedure record
    (map-set surgical-procedures
      { procedure-id: procedure-id }
      {
        patient-id: patient-id,
        surgeon-principal: tx-sender,
        robot-system-id: robot-system-id,
        procedure-type: procedure-type,
        scheduled-timestamp: scheduled-timestamp,
        status: "scheduled",
        precision-score: u0,
        duration-minutes: u0,
        complications: false,
        outcome-rating: u0
      }
    )
    
    ;; Reserve the robotic system
    (match (map-get? robotic-systems { system-id: robot-system-id })
      system
      (map-set robotic-systems
        { system-id: robot-system-id }
        (merge system {
          operational-status: "reserved",
          surgeon-assigned: (some tx-sender)
        })
      )
      false
    )
    
    ;; Update counters
    (var-set total-procedures procedure-id)
    (ok procedure-id)
  )
)

(define-public (start-surgery-session
  (procedure-id uint)
  (connection-quality uint)
  (latency-ms uint))
  (begin
    (asserts! (>= connection-quality u90) ERR_INSUFFICIENT_PRECISION)
    (asserts! (<= latency-ms u50) ERR_INSUFFICIENT_PRECISION)
    
    (match (map-get? surgical-procedures { procedure-id: procedure-id })
      procedure
      (if (and (is-eq (get surgeon-principal procedure) tx-sender)
               (is-eq (get status procedure) "scheduled"))
        (begin
          ;; Update procedure status
          (map-set surgical-procedures
            { procedure-id: procedure-id }
            (merge procedure { status: "in-progress" })
          )
          
          ;; Create telepresence session
          (map-set telepresence-sessions
            { session-id: procedure-id }
            {
              procedure-id: procedure-id,
              connection-quality: connection-quality,
              latency-ms: latency-ms,
              backup-surgeon: none,
              start-timestamp: block-height,
              end-timestamp: none
            }
          )
          
          ;; Increment active procedures
          (var-set active-procedures (+ (var-get active-procedures) u1))
          (ok true)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)

(define-public (complete-surgery
  (procedure-id uint)
  (precision-score uint)
  (duration-minutes uint)
  (complications bool)
  (outcome-rating uint))
  (begin
    (asserts! (<= precision-score u100) ERR_INVALID_INPUT)
    (asserts! (<= outcome-rating u10) ERR_INVALID_INPUT)
    
    (match (map-get? surgical-procedures { procedure-id: procedure-id })
      procedure
      (if (and (is-eq (get surgeon-principal procedure) tx-sender)
               (is-eq (get status procedure) "in-progress"))
        (begin
          ;; Update procedure with completion data
          (map-set surgical-procedures
            { procedure-id: procedure-id }
            (merge procedure {
              status: "completed",
              precision-score: precision-score,
              duration-minutes: duration-minutes,
              complications: complications,
              outcome-rating: outcome-rating
            })
          )
          
          ;; End telepresence session
          (match (map-get? telepresence-sessions { session-id: procedure-id })
            session
            (map-set telepresence-sessions
              { session-id: procedure-id }
              (merge session { end-timestamp: (some block-height) })
            )
            false
          )
          
          ;; Free up the robotic system
          (match (map-get? robotic-systems { system-id: (get robot-system-id procedure) })
            system
            (map-set robotic-systems
              { system-id: (get robot-system-id procedure) }
              (merge system {
                operational-status: "available",
                surgeon-assigned: none
              })
            )
            false
          )
          
          ;; Update surgeon statistics
          (update-surgeon-stats tx-sender (not complications) outcome-rating)
          
          ;; Update patient record
          (update-patient-stats (get patient-id procedure))
          
          ;; Decrement active procedures
          (var-set active-procedures (- (var-get active-procedures) u1))
          (ok true)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)

;; Emergency Functions
(define-public (trigger-emergency-stop (procedure-id uint))
  (match (map-get? surgical-procedures { procedure-id: procedure-id })
    procedure
    (if (is-eq (get status procedure) "in-progress")
      (begin
        (map-set surgical-procedures
          { procedure-id: procedure-id }
          (merge procedure { status: "emergency-stopped" })
        )
        (ok true)
      )
      ERR_INVALID_INPUT
    )
    ERR_NOT_FOUND
  )
)

;; Helper Functions
(define-private (update-surgeon-stats (surgeon principal) (success bool) (rating uint))
  (match (map-get? surgeon-credentials { surgeon-principal: surgeon })
    credentials
    (let ((new-count (+ (get procedures-completed credentials) u1))
          (current-rate (get success-rate credentials))
          (rate-change (if success u1 (- u0 u1)))
          (temp-rate (+ current-rate rate-change))
          (new-rate (if (> temp-rate u100) u100 (if (< temp-rate u0) u0 temp-rate))))
      (map-set surgeon-credentials
        { surgeon-principal: surgeon }
        (merge credentials {
          procedures-completed: new-count,
          success-rate: new-rate
        })
      )
    )
    false
  )
)

(define-private (update-patient-stats (patient-id uint))
  (match (map-get? patient-records { patient-id: patient-id })
    patient
    (map-set patient-records
      { patient-id: patient-id }
      (merge patient {
        procedure-count: (+ (get procedure-count patient) u1)
      })
    )
    false
  )
)

;; Read-only Functions
(define-read-only (get-procedure-details (procedure-id uint))
  (map-get? surgical-procedures { procedure-id: procedure-id })
)

(define-read-only (get-surgeon-credentials (surgeon principal))
  (map-get? surgeon-credentials { surgeon-principal: surgeon })
)

(define-read-only (get-system-status (system-id uint))
  (map-get? robotic-systems { system-id: system-id })
)

(define-read-only (get-patient-info (patient-id uint))
  (map-get? patient-records { patient-id: patient-id })
)

(define-read-only (get-active-procedures)
  (var-get active-procedures)
)

(define-read-only (get-total-procedures)
  (var-get total-procedures)
)
