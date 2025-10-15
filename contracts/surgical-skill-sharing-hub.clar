;; Surgical Skill Sharing Hub Contract
;; Enables surgical skill sharing and expertise distribution
;; Manages surgeon training programs, tracks success rates, and coordinates medical education

;; Constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INSUFFICIENT_EXPERIENCE (err u422))
(define-constant ERR_PROGRAM_FULL (err u503))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant MIN_MENTOR_EXPERIENCE u50)
(define-constant MAX_TRAINEES_PER_MENTOR u10)
(define-constant MIN_CERTIFICATION_SCORE u85)
(define-constant TRAINING_DURATION_BLOCKS u1000)

;; Data Variables
(define-data-var total-training-programs uint u0)
(define-data-var active-mentorships uint u0)
(define-data-var total-certifications-issued uint u0)
(define-data-var platform-reputation-score uint u100)

;; Data Maps
(define-map training-programs
  { program-id: uint }
  {
    program-name: (string-ascii 50),
    specialization: (string-ascii 30),
    mentor-principal: principal,
    max-trainees: uint,
    current-trainees: uint,
    duration-blocks: uint,
    certification-requirements: (list 5 (string-ascii 40)),
    status: (string-ascii 20),
    success-rate: uint,
    created-at: uint
  }
)

(define-map surgeon-profiles
  { surgeon-principal: principal }
  {
    name: (string-ascii 50),
    specializations: (list 10 (string-ascii 30)),
    experience-years: uint,
    procedures-performed: uint,
    mentor-rating: uint,
    trainee-rating: uint,
    certifications: (list 20 (string-ascii 40)),
    is-mentor: bool,
    is-seeking-mentorship: bool,
    reputation-score: uint
  }
)

(define-map mentorship-relationships
  { mentorship-id: uint }
  {
    program-id: uint,
    mentor-principal: principal,
    trainee-principal: principal,
    start-block: uint,
    end-block: (optional uint),
    progress-score: uint,
    status: (string-ascii 20),
    completed-modules: (list 20 (string-ascii 30)),
    feedback-rating: uint
  }
)

(define-map skill-assessments
  { assessment-id: uint }
  {
    trainee-principal: principal,
    assessor-principal: principal,
    skill-category: (string-ascii 30),
    score: uint,
    assessment-date: uint,
    improvement-areas: (list 5 (string-ascii 40)),
    strengths: (list 5 (string-ascii 40)),
    certification-eligible: bool
  }
)

(define-map knowledge-resources
  { resource-id: uint }
  {
    title: (string-ascii 100),
    category: (string-ascii 30),
    creator-principal: principal,
    difficulty-level: uint,
    resource-hash: (string-ascii 64),
    access-count: uint,
    rating: uint,
    created-at: uint
  }
)

(define-map procedure-outcomes
  { outcome-id: uint }
  {
    surgeon-principal: principal,
    procedure-type: (string-ascii 50),
    success: bool,
    complexity-score: uint,
    duration-minutes: uint,
    innovation-applied: bool,
    knowledge-shared: bool,
    recorded-at: uint
  }
)

(define-map certification-records
  { certification-id: uint }
  {
    recipient-principal: principal,
    certification-name: (string-ascii 50),
    issuing-mentor: principal,
    specialization: (string-ascii 30),
    final-score: uint,
    issued-at: uint,
    expires-at: (optional uint),
    verification-hash: (string-ascii 64)
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (is-qualified-mentor (surgeon principal))
  (match (map-get? surgeon-profiles { surgeon-principal: surgeon })
    profile (and (get is-mentor profile)
                 (>= (get experience-years profile) MIN_MENTOR_EXPERIENCE)
                 (>= (get mentor-rating profile) u80))
    false
  )
)

(define-private (can-accept-trainee (mentor principal) (program-id uint))
  (match (map-get? training-programs { program-id: program-id })
    program (< (get current-trainees program) (get max-trainees program))
    false
  )
)

;; Surgeon Profile Management
(define-public (register-surgeon-profile
  (name (string-ascii 50))
  (specializations (list 10 (string-ascii 30)))
  (experience-years uint)
  (procedures-performed uint))
  (begin
    (asserts! (> experience-years u0) ERR_INVALID_INPUT)
    (ok (map-set surgeon-profiles
      { surgeon-principal: tx-sender }
      {
        name: name,
        specializations: specializations,
        experience-years: experience-years,
        procedures-performed: procedures-performed,
        mentor-rating: u50,
        trainee-rating: u50,
        certifications: (list),
        is-mentor: (>= experience-years MIN_MENTOR_EXPERIENCE),
        is-seeking-mentorship: (< experience-years u10),
        reputation-score: u75
      }
    ))
  )
)

(define-public (update-mentor-status (enable-mentoring bool))
  (match (map-get? surgeon-profiles { surgeon-principal: tx-sender })
    profile
    (if (>= (get experience-years profile) MIN_MENTOR_EXPERIENCE)
      (ok (map-set surgeon-profiles
        { surgeon-principal: tx-sender }
        (merge profile { is-mentor: enable-mentoring })
      ))
      ERR_INSUFFICIENT_EXPERIENCE
    )
    ERR_NOT_FOUND
  )
)

;; Training Program Management
(define-public (create-training-program
  (program-name (string-ascii 50))
  (specialization (string-ascii 30))
  (max-trainees uint)
  (requirements (list 5 (string-ascii 40))))
  (let ((program-id (+ (var-get total-training-programs) u1)))
    (asserts! (is-qualified-mentor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> max-trainees u0) ERR_INVALID_INPUT)
    (asserts! (<= max-trainees MAX_TRAINEES_PER_MENTOR) ERR_INVALID_INPUT)
    
    (map-set training-programs
      { program-id: program-id }
      {
        program-name: program-name,
        specialization: specialization,
        mentor-principal: tx-sender,
        max-trainees: max-trainees,
        current-trainees: u0,
        duration-blocks: TRAINING_DURATION_BLOCKS,
        certification-requirements: requirements,
        status: "active",
        success-rate: u0,
        created-at: block-height
      }
    )
    
    (var-set total-training-programs program-id)
    (ok program-id)
  )
)

(define-public (enroll-in-training-program (program-id uint))
  (let ((mentorship-id (+ (var-get active-mentorships) u1)))
    (match (map-get? training-programs { program-id: program-id })
      program
      (if (and (is-eq (get status program) "active")
               (can-accept-trainee (get mentor-principal program) program-id))
        (begin
          ;; Create mentorship relationship
          (map-set mentorship-relationships
            { mentorship-id: mentorship-id }
            {
              program-id: program-id,
              mentor-principal: (get mentor-principal program),
              trainee-principal: tx-sender,
              start-block: block-height,
              end-block: none,
              progress-score: u0,
              status: "active",
              completed-modules: (list),
              feedback-rating: u0
            }
          )
          
          ;; Update program trainee count
          (map-set training-programs
            { program-id: program-id }
            (merge program {
              current-trainees: (+ (get current-trainees program) u1)
            })
          )
          
          (var-set active-mentorships mentorship-id)
          (ok mentorship-id)
        )
        ERR_PROGRAM_FULL
      )
      ERR_NOT_FOUND
    )
  )
)

;; Skill Assessment Functions
(define-public (conduct-skill-assessment
  (trainee principal)
  (skill-category (string-ascii 30))
  (score uint)
  (improvement-areas (list 5 (string-ascii 40)))
  (strengths (list 5 (string-ascii 40))))
  (let ((assessment-id (+ (var-get total-certifications-issued) u500)))
    (asserts! (is-qualified-mentor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= score u100) ERR_INVALID_INPUT)
    
    (ok (map-set skill-assessments
      { assessment-id: assessment-id }
      {
        trainee-principal: trainee,
        assessor-principal: tx-sender,
        skill-category: skill-category,
        score: score,
        assessment-date: block-height,
        improvement-areas: improvement-areas,
        strengths: strengths,
        certification-eligible: (>= score MIN_CERTIFICATION_SCORE)
      }
    ))
  )
)

;; Knowledge Sharing Functions
(define-public (share-knowledge-resource
  (title (string-ascii 100))
  (category (string-ascii 30))
  (difficulty-level uint)
  (resource-hash (string-ascii 64)))
  (let ((resource-id (+ (var-get total-training-programs) u2000)))
    (asserts! (<= difficulty-level u5) ERR_INVALID_INPUT)
    (asserts! (> difficulty-level u0) ERR_INVALID_INPUT)
    
    (ok (map-set knowledge-resources
      { resource-id: resource-id }
      {
        title: title,
        category: category,
        creator-principal: tx-sender,
        difficulty-level: difficulty-level,
        resource-hash: resource-hash,
        access-count: u0,
        rating: u0,
        created-at: block-height
      }
    ))
  )
)

(define-public (access-knowledge-resource (resource-id uint))
  (match (map-get? knowledge-resources { resource-id: resource-id })
    resource
    (ok (map-set knowledge-resources
      { resource-id: resource-id }
      (merge resource {
        access-count: (+ (get access-count resource) u1)
      })
    ))
    ERR_NOT_FOUND
  )
)

;; Outcome Tracking Functions
(define-public (record-procedure-outcome
  (procedure-type (string-ascii 50))
  (success bool)
  (complexity-score uint)
  (duration-minutes uint)
  (innovation-applied bool)
  (knowledge-shared bool))
  (let ((outcome-id (+ (var-get active-mentorships) u3000)))
    (asserts! (<= complexity-score u10) ERR_INVALID_INPUT)
    
    ;; Record the outcome
    (map-set procedure-outcomes
      { outcome-id: outcome-id }
      {
        surgeon-principal: tx-sender,
        procedure-type: procedure-type,
        success: success,
        complexity-score: complexity-score,
        duration-minutes: duration-minutes,
        innovation-applied: innovation-applied,
        knowledge-shared: knowledge-shared,
        recorded-at: block-height
      }
    )
    
    ;; Update surgeon statistics
    (update-surgeon-performance tx-sender success complexity-score)
    (ok outcome-id)
  )
)

;; Certification Functions
(define-public (issue-certification
  (trainee principal)
  (certification-name (string-ascii 50))
  (specialization (string-ascii 30))
  (final-score uint)
  (verification-hash (string-ascii 64)))
  (let ((cert-id (+ (var-get total-certifications-issued) u1)))
    (asserts! (is-qualified-mentor tx-sender) ERR_UNAUTHORIZED)
    (asserts! (>= final-score MIN_CERTIFICATION_SCORE) ERR_INSUFFICIENT_EXPERIENCE)
    (asserts! (<= final-score u100) ERR_INVALID_INPUT)
    
    ;; Issue certification
    (map-set certification-records
      { certification-id: cert-id }
      {
        recipient-principal: trainee,
        certification-name: certification-name,
        issuing-mentor: tx-sender,
        specialization: specialization,
        final-score: final-score,
        issued-at: block-height,
        expires-at: (some (+ block-height u52560)), ;; ~1 year
        verification-hash: verification-hash
      }
    )
    
    ;; Update trainee profile with new certification
    (update-trainee-certifications trainee (unwrap-panic (as-max-len? certification-name u40)))
    
    (var-set total-certifications-issued cert-id)
    (ok cert-id)
  )
)

;; Mentorship Management
(define-public (complete-mentorship
  (mentorship-id uint)
  (final-rating uint))
  (begin
    (asserts! (<= final-rating u10) ERR_INVALID_INPUT)
    
    (match (map-get? mentorship-relationships { mentorship-id: mentorship-id })
      mentorship
      (if (is-eq (get mentor-principal mentorship) tx-sender)
        (begin
          (map-set mentorship-relationships
            { mentorship-id: mentorship-id }
            (merge mentorship {
              end-block: (some block-height),
              status: "completed",
              feedback-rating: final-rating
            })
          )
          
          ;; Update program statistics
          (update-program-success-rate (get program-id mentorship) (>= final-rating u7))
          
          ;; Decrease active mentorships
          (var-set active-mentorships (- (var-get active-mentorships) u1))
          (ok true)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)

;; Helper Functions
(define-private (update-surgeon-performance (surgeon principal) (success bool) (complexity uint))
  (match (map-get? surgeon-profiles { surgeon-principal: surgeon })
    profile
    (let ((current-reputation (get reputation-score profile))
          (reputation-change (if success 
                              (+ u2 complexity)
                              (- u0 u1)))
          (temp-reputation (+ current-reputation reputation-change))
          (new-reputation (if (> temp-reputation u100) u100 (if (< temp-reputation u0) u0 temp-reputation))))
      (map-set surgeon-profiles
        { surgeon-principal: surgeon }
        (merge profile {
          procedures-performed: (+ (get procedures-performed profile) u1),
          reputation-score: new-reputation
        })
      )
    )
    false
  )
)

(define-private (update-trainee-certifications (trainee principal) (cert-name (string-ascii 40)))
  (match (map-get? surgeon-profiles { surgeon-principal: trainee })
    profile
    (let ((current-certs (get certifications profile))
          (new-certs (unwrap-panic (as-max-len? (append current-certs cert-name) u20))))
      (map-set surgeon-profiles
        { surgeon-principal: trainee }
        (merge profile { certifications: new-certs })
      )
    )
    false
  )
)

(define-private (update-program-success-rate (program-id uint) (successful bool))
  (match (map-get? training-programs { program-id: program-id })
    program
    (let ((current-rate (get success-rate program))
          (rate-adjustment (if successful u5 (- u0 u2)))
          (temp-rate (+ current-rate rate-adjustment))
          (new-rate (if (> temp-rate u100) u100 (if (< temp-rate u0) u0 temp-rate))))
      (map-set training-programs
        { program-id: program-id }
        (merge program { success-rate: new-rate })
      )
    )
    false
  )
)

;; Read-only Functions
(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-surgeon-profile (surgeon principal))
  (map-get? surgeon-profiles { surgeon-principal: surgeon })
)

(define-read-only (get-mentorship-details (mentorship-id uint))
  (map-get? mentorship-relationships { mentorship-id: mentorship-id })
)

(define-read-only (get-skill-assessment (assessment-id uint))
  (map-get? skill-assessments { assessment-id: assessment-id })
)

(define-read-only (get-knowledge-resource (resource-id uint))
  (map-get? knowledge-resources { resource-id: resource-id })
)

(define-read-only (get-certification (cert-id uint))
  (map-get? certification-records { certification-id: cert-id })
)

(define-read-only (get-procedure-outcome (outcome-id uint))
  (map-get? procedure-outcomes { outcome-id: outcome-id })
)

(define-read-only (get-total-programs)
  (var-get total-training-programs)
)

(define-read-only (get-active-mentorships)
  (var-get active-mentorships)
)

(define-read-only (get-platform-reputation)
  (var-get platform-reputation-score)
)
