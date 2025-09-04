;; federated-user-repository
;; Blockchain-based participant management system for distributed communities
;; Facilitates secure registration, profile management, and activity tracking
;; across decentralized network infrastructure

;; ====================================
;; System Configuration & Constants
;; ====================================

;; Contract deployer designated as primary system operator
(define-constant SYSTEM-OPERATOR tx-sender)

;; Standard protocol error responses
(define-constant ERR-MALFORMED-DATA (err u503))
(define-constant ERR-ACCESS-VIOLATION (err u504))
(define-constant ERR-FORBIDDEN-OPERATION (err u500))
(define-constant ERR-ENTITY-MISSING (err u501))
(define-constant ERR-DUPLICATE-RECORD (err u502))

;; ====================================
;; Core Data Architecture
;; ====================================

;; Registry counter for tracking total registered participants
(define-data-var total-registered-participants uint u0)

;; Comprehensive participant profile repository
(define-map participant-data-registry
  { participant-id: uint }
  {
    display-name: (string-ascii 50),
    owner-principal: principal,
    registration-block: uint,
    description-text: (string-ascii 160),
    interest-tags: (list 5 (string-ascii 30))
  }
)

;; Participant engagement tracking for analytics
(define-map engagement-statistics
  { participant-id: uint }
  {
    last-interaction-block: uint,
    total-interactions: uint,
    recent-activity-label: (string-ascii 50)
  }
)

;; Access control matrix for profile visibility
(define-map access-control-matrix
  { participant-id: uint, accessor-principal: principal }
  { access-granted: bool }
)

;; ====================================
;; Internal Validation Logic
;; ====================================

;; Verifies participant existence in registry
(define-private (participant-exists? (participant-id uint))
  (is-some (map-get? participant-data-registry { participant-id: participant-id }))
)

;; Validates individual interest tag format
(define-private (is-valid-interest-tag (tag (string-ascii 30)))
  (and
    (> (len tag) u0)
    (< (len tag) u31)
  )
)

;; Validates complete interest tag collection
(define-private (validate-interest-tags (tags (list 5 (string-ascii 30))))
  (and
    (> (len tags) u0)
    (<= (len tags) u5)
    (is-eq (len (filter is-valid-interest-tag tags)) (len tags))
  )
)

;; Confirms ownership rights for participant record
(define-private (confirm-ownership-rights (participant-id uint) (claiming-principal principal))
  (match (map-get? participant-data-registry { participant-id: participant-id })
    record-data (is-eq (get owner-principal record-data) claiming-principal)
    false
  )
)

;; Extended validation for data integrity verification
(define-private (comprehensive-validation-check (participant-id uint))
  (and
    (participant-exists? participant-id)
    (< participant-id (+ (var-get total-registered-participants) u1))
  )
)

;; ====================================
;; Primary Registration Functions
;; ====================================

;; Initialize new participant registration with complete profile data
(define-public (register-new-participant
    (display-name (string-ascii 50)) 
    (description-text (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (assigned-participant-id (+ (var-get total-registered-participants) u1))
    )
    ;; Input parameter validation
    (asserts! (and (> (len display-name) u0) (< (len display-name) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u161)) ERR-MALFORMED-DATA)
    (asserts! (validate-interest-tags interest-tags) ERR-MALFORMED-DATA)

    ;; Create participant record in registry
    (map-insert participant-data-registry
      { participant-id: assigned-participant-id }
      {
        display-name: display-name,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-text: description-text,
        interest-tags: interest-tags
      }
    )

    ;; Initialize self-access permissions
    (map-insert access-control-matrix
      { participant-id: assigned-participant-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Update registry statistics
    (var-set total-registered-participants assigned-participant-id)
    (ok assigned-participant-id)
  )
)

;; Alternative registration pathway for community enrollment
(define-public (enroll-community-participant 
    (display-name (string-ascii 50)) 
    (description-text (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (new-participant-id (+ (var-get total-registered-participants) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len display-name) u0) (< (len display-name) u51)) ERR-MALFORMED-DATA)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u161)) ERR-MALFORMED-DATA)
    (asserts! (validate-interest-tags interest-tags) ERR-MALFORMED-DATA)

    ;; Establish participant record
    (map-insert participant-data-registry
      { participant-id: new-participant-id }
      {
        display-name: display-name,
        owner-principal: tx-sender,
        registration-block: block-height,
        description-text: description-text,
        interest-tags: interest-tags
      }
    )

    ;; Configure initial access permissions
    (map-insert access-control-matrix
      { participant-id: new-participant-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Increment participant counter
    (var-set total-registered-participants new-participant-id)
    (ok new-participant-id)
  )
)

;; ====================================
;; Profile Management Operations
;; ====================================

;; Update participant display identifier
(define-public (modify-display-identifier (participant-id uint) (updated-name (string-ascii 50)))
  (let
    (
      (existing-record (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING))
    )
    ;; Authorization and validation checks
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal existing-record) tx-sender) ERR-ACCESS-VIOLATION)

    ;; Apply name modification
    (map-set participant-data-registry
      { participant-id: participant-id }
      (merge existing-record { display-name: updated-name })
    )
    (ok true)
  )
)

;; Comprehensive profile data modification
(define-public (revise-complete-profile (participant-id uint) (updated-name (string-ascii 50)) 
                                      (updated-description (string-ascii 160)) (updated-tags (list 5 (string-ascii 30))))
  (let
    (
      (current-record (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING))
    )
    ;; Multi-layer validation process
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal current-record) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (> (len updated-name) u0) ERR-MALFORMED-DATA)
    (asserts! (< (len updated-name) u51) ERR-MALFORMED-DATA)
    (asserts! (validate-interest-tags updated-tags) ERR-MALFORMED-DATA)

    ;; Execute comprehensive profile update
    (map-set participant-data-registry
      { participant-id: participant-id }
      (merge current-record { 
        display-name: updated-name, 
        description-text: updated-description, 
        interest-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Specialized interest tag modification function
(define-public (update-interest-preferences (participant-id uint) (revised-tags (list 5 (string-ascii 30))))
  (let
    (
      (participant-record (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING))
    )
    ;; Security and data integrity verification
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (asserts! (is-eq (get owner-principal participant-record) tx-sender) ERR-ACCESS-VIOLATION)
    (asserts! (validate-interest-tags revised-tags) ERR-MALFORMED-DATA)

    ;; Update interest tag collection
    (map-set participant-data-registry
      { participant-id: participant-id }
      (merge participant-record { interest-tags: revised-tags })
    )
    (ok true)
  )
)

;; ====================================
;; Activity Monitoring System
;; ====================================

;; Log participant interaction events
(define-public (track-participant-activity (participant-id uint))
  (let
    (
      (current-stats (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-activity-label: "None" }
        (map-get? engagement-statistics { participant-id: participant-id })))
    )
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (map-set engagement-statistics
      { participant-id: participant-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions current-stats) u1),
        recent-activity-label: "visit"
      }
    )
    (ok true)
  )
)

;; Advanced activity logging with categorization
(define-public (record-categorized-activity (participant-id uint) (activity-type (string-ascii 30)))
  (let
    (
      (existing-metrics (default-to 
        { last-interaction-block: u0, total-interactions: u0, recent-activity-label: "None" }
        (map-get? engagement-statistics { participant-id: participant-id })))
    )
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (asserts! (> (len activity-type) u0) ERR-MALFORMED-DATA)

    ;; Update engagement metrics with category
    (map-set engagement-statistics
      { participant-id: participant-id }
      {
        last-interaction-block: block-height,
        total-interactions: (+ (get total-interactions existing-metrics) u1),
        recent-activity-label: activity-type
      }
    )
    (ok true)
  )
)

;; ====================================
;; Advanced System Functions
;; ====================================

;; Streamlined interest tag update mechanism
(define-public (fast-track-tag-modification (participant-id uint) (replacement-tags (list 5 (string-ascii 30))))
  (begin
    (asserts! (participant-exists? participant-id) ERR-ENTITY-MISSING)
    (asserts! (validate-interest-tags replacement-tags) ERR-MALFORMED-DATA)
    (map-set participant-data-registry
      { participant-id: participant-id }
      (merge (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING) 
             { interest-tags: replacement-tags })
    )
    (ok "Interest preferences successfully modified")
  )
)

;; Access control validation for profile visibility
(define-public (validate-profile-access (participant-id uint) (requesting-principal principal))
  (let
    (
      (target-record (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING))
    )
    ;; Verify access authorization
    (asserts! (is-eq (get owner-principal target-record) requesting-principal) ERR-ACCESS-VIOLATION)
    (ok true)
  )
)

;; Identity ownership verification system
(define-public (authenticate-profile-ownership (participant-id uint) (verification-principal principal))
  (let
    (
      (target-profile (unwrap! (map-get? participant-data-registry { participant-id: participant-id }) ERR-ENTITY-MISSING))
    )
    (ok (is-eq verification-principal (get owner-principal target-profile)))
  )
)

