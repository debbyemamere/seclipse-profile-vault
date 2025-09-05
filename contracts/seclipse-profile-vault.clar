;; seclipse-profile-vault

;; =======================================
;; System Configuration Parameters
;; =======================================

;; Primary authority for system operations
(define-constant REGISTRY-ADMIN tx-sender)

;; Error response definitions for system operations
(define-constant REGISTRY-DUPLICATE-ERROR (err u502))
(define-constant REGISTRY-VALIDATION-ERROR (err u503))
(define-constant REGISTRY-ACCESS-DENIED (err u500))
(define-constant REGISTRY-NOT-FOUND-ERROR (err u501))
(define-constant REGISTRY-SECURITY-ERROR (err u504))

;; =======================================
;; State Management Infrastructure
;; =======================================

;; Global counter for unique persona identification
(define-data-var total-registered-personas uint u0)

;; Core persona information storage repository
(define-map nexus-persona-archive
  { persona-identifier: uint }
  {
    display-handle: (string-ascii 50),
    owner-principal: principal,
    creation-timestamp: uint,
    description-content: (string-ascii 160),
    interest-tags: (list 5 (string-ascii 30))
  }
)

;; Activity tracking for persona engagement monitoring
(define-map persona-engagement-tracker
  { persona-identifier: uint }
  {
    last-seen-block: uint,
    interaction-count: uint,
    recent-activity-type: (string-ascii 50)
  }
)

;; Access control matrix for persona data visibility
(define-map persona-access-permissions
  { persona-identifier: uint, accessing-principal: principal }
  { access-level: bool }
)

;; =======================================
;; Validation Logic Components
;; =======================================

;; Confirms persona existence within registry
(define-private (persona-record-exists (persona-identifier uint))
  (is-some (map-get? nexus-persona-archive { persona-identifier: persona-identifier }))
)

;; Validates individual tag format requirements
(define-private (tag-format-check (tag-value (string-ascii 30)))
  (and
    (> (len tag-value) u0)
    (< (len tag-value) u31)
  )
)

;; Comprehensive validation for tag collection integrity
(define-private (validate-tag-collection (tag-list (list 5 (string-ascii 30))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u5)
    (is-eq (len (filter tag-format-check tag-list)) (len tag-list))
  )
)

;; Verifies ownership credentials for persona modifications
(define-private (confirm-persona-ownership (persona-identifier uint) (requester-principal principal))
  (match (map-get? nexus-persona-archive { persona-identifier: persona-identifier })
    persona-record (is-eq (get owner-principal persona-record) requester-principal)
    false
  )
)

;; =======================================
;; Primary Registration Operations
;; =======================================

;; Establishes new persona within the registry system
(define-public (establish-persona-profile
    (display-handle (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (assigned-persona-id (+ (var-get total-registered-personas) u1))
    )
    ;; Input validation for all profile components
    (asserts! (and (> (len display-handle) u0) (< (len display-handle) u51)) REGISTRY-VALIDATION-ERROR)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) REGISTRY-VALIDATION-ERROR)
    (asserts! (validate-tag-collection interest-tags) REGISTRY-VALIDATION-ERROR)

    ;; Create persona record in primary storage
    (map-insert nexus-persona-archive
      { persona-identifier: assigned-persona-id }
      {
        display-handle: display-handle,
        owner-principal: tx-sender,
        creation-timestamp: block-height,
        description-content: description-content,
        interest-tags: interest-tags
      }
    )

    ;; Configure default access permissions
    (map-insert persona-access-permissions
      { persona-identifier: assigned-persona-id, accessing-principal: tx-sender }
      { access-level: true }
    )

    ;; Update global persona counter
    (var-set total-registered-personas assigned-persona-id)
    (ok assigned-persona-id)
  )
)

;; Registers engagement activity for analytics tracking
(define-public (log-persona-interaction (persona-identifier uint))
  (let
    (
      (current-metrics (default-to 
        { last-seen-block: u0, interaction-count: u0, recent-activity-type: "inactive" }
        (map-get? persona-engagement-tracker { persona-identifier: persona-identifier })))
    )
    (asserts! (persona-record-exists persona-identifier) REGISTRY-NOT-FOUND-ERROR)
    (map-set persona-engagement-tracker
      { persona-identifier: persona-identifier }
      {
        last-seen-block: block-height,
        interaction-count: (+ (get interaction-count current-metrics) u1),
        recent-activity-type: "interaction"
      }
    )
    (ok true)
  )
)

;; =======================================
;; Profile Modification Operations
;; =======================================

;; Updates persona display handle with authorization checks
(define-public (revise-persona-handle (persona-identifier uint) (updated-handle (string-ascii 50)))
  (let
    (
      (current-record (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR))
    )
    ;; Authorization and existence verification
    (asserts! (persona-record-exists persona-identifier) REGISTRY-NOT-FOUND-ERROR)
    (asserts! (is-eq (get owner-principal current-record) tx-sender) REGISTRY-SECURITY-ERROR)

    ;; Execute handle modification
    (map-set nexus-persona-archive
      { persona-identifier: persona-identifier }
      (merge current-record { display-handle: updated-handle })
    )
    (ok true)
  )
)

;; Modifies persona interest tags with validation
(define-public (update-persona-interests (persona-identifier uint) (revised-tags (list 5 (string-ascii 30))))
  (let
    (
      (existing-record (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR))
    )
    ;; Security and validation checks
    (asserts! (persona-record-exists persona-identifier) REGISTRY-NOT-FOUND-ERROR)
    (asserts! (is-eq (get owner-principal existing-record) tx-sender) REGISTRY-SECURITY-ERROR)
    (asserts! (validate-tag-collection revised-tags) REGISTRY-VALIDATION-ERROR)

    ;; Process interest tag updates
    (map-set nexus-persona-archive
      { persona-identifier: persona-identifier }
      (merge existing-record { interest-tags: revised-tags })
    )
    (ok true)
  )
)

;; =======================================
;; Advanced Registry Functions
;; =======================================

;; Creates complete persona profile with comprehensive validation
(define-public (register-comprehensive-persona 
    (display-handle (string-ascii 50)) 
    (description-content (string-ascii 160)) 
    (interest-tags (list 5 (string-ascii 30))))
  (let
    (
      (new-persona-id (+ (var-get total-registered-personas) u1))
    )
    ;; Full input parameter validation suite
    (asserts! (and (> (len display-handle) u0) (< (len display-handle) u51)) REGISTRY-VALIDATION-ERROR)
    (asserts! (and (> (len description-content) u0) (< (len description-content) u161)) REGISTRY-VALIDATION-ERROR)
    (asserts! (validate-tag-collection interest-tags) REGISTRY-VALIDATION-ERROR)

    ;; Insert comprehensive persona record
    (map-insert nexus-persona-archive
      { persona-identifier: new-persona-id }
      {
        display-handle: display-handle,
        owner-principal: tx-sender,
        creation-timestamp: block-height,
        description-content: description-content,
        interest-tags: interest-tags
      }
    )

    ;; Initialize access control settings
    (map-insert persona-access-permissions
      { persona-identifier: new-persona-id, accessing-principal: tx-sender }
      { access-level: true }
    )

    ;; Increment registry population
    (var-set total-registered-personas new-persona-id)
    (ok new-persona-id)
  )
)

;; Streamlined tag modification for rapid updates
(define-public (rapid-tag-modification (persona-identifier uint) (new-tag-set (list 5 (string-ascii 30))))
  (begin
    (asserts! (persona-record-exists persona-identifier) REGISTRY-NOT-FOUND-ERROR)
    (asserts! (validate-tag-collection new-tag-set) REGISTRY-VALIDATION-ERROR)
    (map-set nexus-persona-archive
      { persona-identifier: persona-identifier }
      (merge (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR) 
             { interest-tags: new-tag-set })
    )
    (ok "Interest tags have been successfully updated")
  )
)

;; Enforces privacy controls with ownership verification
(define-public (validate-persona-access (persona-identifier uint) (requesting-principal principal))
  (let
    (
      (persona-data (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR))
    )
    ;; Access authorization verification
    (asserts! (is-eq (get owner-principal persona-data) requesting-principal) REGISTRY-SECURITY-ERROR)
    (ok true)
  )
)

;; Comprehensive profile update covering all modifiable fields
(define-public (perform-complete-profile-revision (persona-identifier uint) (new-handle (string-ascii 50)) 
                                          (new-description (string-ascii 160)) (new-interests (list 5 (string-ascii 30))))
  (let
    (
      (current-profile (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR))
    )
    ;; Comprehensive validation for all modifiable components
    (asserts! (persona-record-exists persona-identifier) REGISTRY-NOT-FOUND-ERROR)
    (asserts! (is-eq (get owner-principal current-profile) tx-sender) REGISTRY-SECURITY-ERROR)
    (asserts! (> (len new-handle) u0) REGISTRY-VALIDATION-ERROR)
    (asserts! (< (len new-handle) u51) REGISTRY-VALIDATION-ERROR)
    (asserts! (validate-tag-collection new-interests) REGISTRY-VALIDATION-ERROR)

    ;; Execute comprehensive profile modifications
    (map-set nexus-persona-archive
      { persona-identifier: persona-identifier }
      (merge current-profile { 
        display-handle: new-handle, 
        description-content: new-description, 
        interest-tags: new-interests 
      })
    )
    (ok true)
  )
)

;; Verifies ownership claims for persona authentication
(define-public (authenticate-persona-ownership (persona-identifier uint) (claimant-principal principal))
  (let
    (
      (persona-record (unwrap! (map-get? nexus-persona-archive { persona-identifier: persona-identifier }) REGISTRY-NOT-FOUND-ERROR))
    )
    (ok (is-eq claimant-principal (get owner-principal persona-record)))
  )
)

