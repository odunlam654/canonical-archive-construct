;; Canonical-Archive-Construct

;; Core administrative authority
(define-constant VAULT_SOVEREIGN tx-sender)

;; Error code definitions for operation results
(define-constant ERROR_ENTRY_NOT_FOUND (err u301))
(define-constant ERROR_ENTRY_DUPLICATE (err u302))
(define-constant ERROR_INVALID_IDENTIFIER (err u303))
(define-constant ERROR_MAGNITUDE_EXCEEDED (err u304))
(define-constant ERROR_ACCESS_DENIED (err u305))
(define-constant ERROR_TERRITORY_MISMATCH (err u306))
(define-constant ERROR_OPERATION_FORBIDDEN (err u307))
(define-constant ERROR_PRIVILEGE_ABSENT (err u308))
(define-constant ERROR_VERIFICATION_FAILED (err u309))
(define-constant ERROR_PRINCIPAL_INVALID (err u310))
(define-constant ERROR_TRACKER_EXISTS (err u311))
(define-constant ERROR_TRACKER_MISSING (err u312))

;; Global counter for entry generation
(define-data-var entry-counter uint u0)

;; Core repository for monument entries
(define-map monument-repository
  { entry-id: uint }
  {
    identifier-string: (string-ascii 64),
    guardian-principal: principal,
    magnitude-metric: uint,
    genesis-block: uint,
    territory-marker: (string-ascii 32),
    narrative-content: (string-ascii 128),
    taxonomy-array: (list 10 (string-ascii 32))
  }
)

;; Access control registry
(define-map access-registry
  { entry-id: uint, accessor-principal: principal }
  { 
    access-granted: bool,
    authorizer-principal: principal,
    authorization-block: uint
  }
)

;; Observer tracking system
(define-map observer-registry
  { observer-principal: principal, tracked-entry: uint }
  {
    tracking-start: uint,
    tracking-refresh: uint
  }
)



;; Public function for sovereign guardian override
(define-public (sovereign-guardian-override (entry-num uint) (replacement-guardian principal) (justification-text (string-ascii 64)))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_SOVEREIGN) ERROR_ACCESS_DENIED)
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (validate-principal-format replacement-guardian) ERROR_PRINCIPAL_INVALID)
    (asserts! (> (len justification-text) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len justification-text) u65) ERROR_INVALID_IDENTIFIER)
    (asserts! (not (is-eq replacement-guardian (get guardian-principal located-entry))) ERROR_VERIFICATION_FAILED)

    (map-set monument-repository
      { entry-id: entry-num }
      (merge located-entry { guardian-principal: replacement-guardian })
    )
    (map-set access-registry
      { entry-id: entry-num, accessor-principal: replacement-guardian }
      {
        access-granted: true,
        authorizer-principal: VAULT_SOVEREIGN,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Public function for observer registry enrollment
(define-public (enroll-in-observer-registry (entry-num uint))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-access-status entry-num tx-sender) ERROR_PRIVILEGE_ABSENT)
    (asserts! (not (check-observer-status entry-num tx-sender)) ERROR_TRACKER_EXISTS)

    (map-insert observer-registry
      { observer-principal: tx-sender, tracked-entry: entry-num }
      {
        tracking-start: block-height,
        tracking-refresh: block-height
      }
    )
    (ok true)
  )
)

;; Public function for access privilege assignment
(define-public (assign-access-privilege (entry-num uint) (beneficiary-principal principal))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-guardian-status entry-num tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary-principal tx-sender)) ERROR_VERIFICATION_FAILED)

    (map-set access-registry
      { entry-id: entry-num, accessor-principal: beneficiary-principal }
      { 
        access-granted: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Public function for monument entry registration
(define-public (inscribe-monument-entry (identifier-input (string-ascii 64)) (magnitude-input uint) (territory-input (string-ascii 32)) 
                                        (narrative-input (string-ascii 128)) (taxonomy-input (list 10 (string-ascii 32))))
  (let
    (
      (subsequent-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len identifier-input) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len identifier-input) u65) ERROR_INVALID_IDENTIFIER)
    (asserts! (> magnitude-input u0) ERROR_MAGNITUDE_EXCEEDED)
    (asserts! (< magnitude-input u1000000000) ERROR_MAGNITUDE_EXCEEDED)
    (asserts! (> (len territory-input) u0) ERROR_TERRITORY_MISMATCH)
    (asserts! (< (len territory-input) u33) ERROR_TERRITORY_MISMATCH)
    (asserts! (> (len narrative-input) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len narrative-input) u129) ERROR_INVALID_IDENTIFIER)
    (asserts! (validate-taxonomy-set taxonomy-input) ERROR_INVALID_IDENTIFIER)

    (map-insert monument-repository
      { entry-id: subsequent-id }
      {
        identifier-string: identifier-input,
        guardian-principal: tx-sender,
        magnitude-metric: magnitude-input,
        genesis-block: block-height,
        territory-marker: territory-input,
        narrative-content: narrative-input,
        taxonomy-array: taxonomy-input
      }
    )
    (map-insert access-registry
      { entry-id: subsequent-id, accessor-principal: tx-sender }
      { 
        access-granted: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (var-set entry-counter subsequent-id)
    (ok subsequent-id)
  )
)

;; Read-only function to verify access privileges
(define-read-only (check-access-privilege (entry-num uint) (principal-check principal))
  (ok (verify-access-status entry-num principal-check))
)

;; Public function for updating monument entry attributes
(define-public (modify-entry-attributes (entry-num uint) (updated-identifier (string-ascii 64)) (updated-magnitude uint) 
                                        (updated-territory (string-ascii 32)) (updated-narrative (string-ascii 128)) 
                                        (updated-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get guardian-principal located-entry) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> (len updated-identifier) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-identifier) u65) ERROR_INVALID_IDENTIFIER)
    (asserts! (> updated-magnitude u0) ERROR_MAGNITUDE_EXCEEDED)
    (asserts! (< updated-magnitude u1000000000) ERROR_MAGNITUDE_EXCEEDED)
    (asserts! (> (len updated-territory) u0) ERROR_TERRITORY_MISMATCH)
    (asserts! (< (len updated-territory) u33) ERROR_TERRITORY_MISMATCH)
    (asserts! (> (len updated-narrative) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-narrative) u129) ERROR_INVALID_IDENTIFIER)
    (asserts! (validate-taxonomy-set updated-taxonomy) ERROR_INVALID_IDENTIFIER)

    (map-set monument-repository
      { entry-id: entry-num }
      (merge located-entry { 
        identifier-string: updated-identifier, 
        magnitude-metric: updated-magnitude, 
        territory-marker: updated-territory, 
        narrative-content: updated-narrative, 
        taxonomy-array: updated-taxonomy 
      })
    )
    (ok true)
  )
)

;; Public function for guardian role transfer
(define-public (relocate-guardianship (entry-num uint) (successor-guardian principal))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-guardian-status entry-num tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq successor-guardian tx-sender)) ERROR_VERIFICATION_FAILED)
    (asserts! (validate-principal-format successor-guardian) ERROR_PRINCIPAL_INVALID)

    (map-set monument-repository
      { entry-id: entry-num }
      (merge located-entry { guardian-principal: successor-guardian })
    )
    (map-set access-registry
      { entry-id: entry-num, accessor-principal: successor-guardian }
      {
        access-granted: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Internal helper for entry existence verification
(define-private (entry-exists (entry-num uint))
  (is-some (map-get? monument-repository { entry-id: entry-num }))
)

;; Internal helper for guardian verification
(define-private (verify-guardian-status (entry-num uint) (principal-verify principal))
  (match (map-get? monument-repository { entry-id: entry-num })
    located-entry (is-eq (get guardian-principal located-entry) principal-verify)
    false
  )
)

;; Internal helper for principal format validation
(define-private (validate-principal-format (principal-input principal))
  (not (is-eq principal-input 'ST000000000000000000002AMW42H))
)

;; Internal helper for access status verification
(define-private (verify-access-status (entry-num uint) (principal-verify principal))
  (match (map-get? access-registry { entry-id: entry-num, accessor-principal: principal-verify })
    located-access (get access-granted located-access)
    false
  )
)

;; Internal helper for observer tracking status
(define-private (check-observer-status (entry-num uint) (principal-verify principal))
  (is-some (map-get? observer-registry { observer-principal: principal-verify, tracked-entry: entry-num }))
)

;; Validation for individual taxonomy element
(define-private (validate-taxonomy-element (element-string (string-ascii 32)))
  (and 
    (> (len element-string) u0)
    (< (len element-string) u33)
  )
)

;; Validation for complete taxonomy set
(define-private (validate-taxonomy-set (taxonomy-collection (list 10 (string-ascii 32))))
  (and
    (> (len taxonomy-collection) u0)
    (<= (len taxonomy-collection) u10)
    (is-eq (len (filter validate-taxonomy-element taxonomy-collection)) (len taxonomy-collection))
  )
)

;; Public function for access privilege revocation
(define-public (withdraw-access-privilege (entry-num uint) (target-principal principal))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
      (located-access (unwrap! (map-get? access-registry { entry-id: entry-num, accessor-principal: target-principal }) ERROR_ACCESS_DENIED))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-guardian-status entry-num tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (not (is-eq target-principal tx-sender)) ERROR_VERIFICATION_FAILED)

    (map-delete access-registry { entry-id: entry-num, accessor-principal: target-principal })
    (if (check-observer-status entry-num target-principal)
      (map-delete observer-registry { observer-principal: target-principal, tracked-entry: entry-num })
      true
    )
    (ok true)
  )
)

;; Public function for entry data validation
(define-public (execute-integrity-check (entry-num uint))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
      (guardian-access (map-get? access-registry { entry-id: entry-num, accessor-principal: (get guardian-principal located-entry) }))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-guardian-status entry-num tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (is-some guardian-access) ERROR_PRIVILEGE_ABSENT)
    (asserts! (and (> (len (get identifier-string located-entry)) u0) (< (len (get identifier-string located-entry)) u65)) ERROR_INVALID_IDENTIFIER)
    (asserts! (and (> (get magnitude-metric located-entry) u0) (< (get magnitude-metric located-entry) u1000000000)) ERROR_MAGNITUDE_EXCEEDED)
    (asserts! (and (> (len (get territory-marker located-entry)) u0) (< (len (get territory-marker located-entry)) u33)) ERROR_TERRITORY_MISMATCH)
    (asserts! (and (> (len (get narrative-content located-entry)) u0) (< (len (get narrative-content located-entry)) u129)) ERROR_INVALID_IDENTIFIER)
    (asserts! (validate-taxonomy-set (get taxonomy-array located-entry)) ERROR_INVALID_IDENTIFIER)
    (ok true)
  )
)

;; Public function for multi-phase verification protocol
(define-public (execute-verification-protocol (entry-num uint) (verification-code uint) (operation-identifier (string-ascii 32)))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
      (located-access (unwrap! (map-get? access-registry { entry-id: entry-num, accessor-principal: tx-sender }) ERROR_PRIVILEGE_ABSENT))
      (computed-hash (+ entry-num block-height (get magnitude-metric located-entry)))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-access-status entry-num tx-sender) ERROR_PRIVILEGE_ABSENT)
    (asserts! (> (len operation-identifier) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len operation-identifier) u33) ERROR_INVALID_IDENTIFIER)
    (asserts! (> verification-code u0) ERROR_VERIFICATION_FAILED)
    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERROR_VERIFICATION_FAILED)

    (map-set access-registry
      { entry-id: entry-num, accessor-principal: tx-sender }
      (merge located-access { authorization-block: block-height })
    )
    (ok computed-hash)
  )
)

;; Public function for establishing audit records
(define-public (establish-audit-record (entry-num uint) (activity-category (string-ascii 32)) (activity-metadata (string-ascii 96)))
  (let
    (
      (located-entry (unwrap! (map-get? monument-repository { entry-id: entry-num }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists entry-num) ERROR_ENTRY_NOT_FOUND)
    (asserts! (verify-access-status entry-num tx-sender) ERROR_PRIVILEGE_ABSENT)
    (asserts! (> (len activity-category) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len activity-category) u33) ERROR_INVALID_IDENTIFIER)
    (asserts! (> (len activity-metadata) u0) ERROR_INVALID_IDENTIFIER)
    (asserts! (< (len activity-metadata) u97) ERROR_INVALID_IDENTIFIER)

    (map-set access-registry
      { entry-id: entry-num, accessor-principal: tx-sender }
      { 
        access-granted: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok block-height)
  )
)

