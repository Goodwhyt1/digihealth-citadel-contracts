;; DigiHealth Citadel - Digital fortress for health records
;; A blockchain-based system for managing patient records with granular access control

;; Administrative authority constants for system governance
(define-constant PROTOCOL_OWNER contract-caller)
(define-constant CHAIN_OPERATOR tx-sender)

;; System error codes for operation validation and failure handling
(define-constant ERR_UNAUTHORIZED_ADMIN (err u400))
(define-constant ERR_RECORD_NOT_FOUND (err u401))
(define-constant ERR_DATA_COLLISION (err u402))
(define-constant ERR_INVALID_LENGTH (err u403))
(define-constant ERR_VALUE_OUT_OF_RANGE (err u404))
(define-constant ERR_PERMISSION_DENIED (err u405))
(define-constant ERR_INVALID_PROVIDER (err u406))
(define-constant ERR_MALFORMED_TAXONOMY (err u407))
(define-constant ERR_ACCESS_DENIED (err u408))
(define-constant ERR_OPERATION_FAILED (err u409))

;; System-wide state variables for tracking operational status
(define-data-var record-sequence-number uint u0)
(define-data-var network-operational-state bool true)
(define-data-var maintenance-flag bool false)

;; Medical practitioner credential verification system
(define-map provider-credentials
  { provider-address: principal }
  {
    is-licensed: bool,
    specialty-identifiers: (list 5 (string-ascii 16)),
    certifying-entity: principal,
    credential-expiry-height: uint
  }
)

;; Core patient record storage with comprehensive metadata fields
(define-map patient-record-store
  { record-id: uint }
  {
    subject-identifier: (string-ascii 64),
    managing-provider: principal,
    data-size-bytes: uint,
    creation-block-height: uint,
    clinical-notes: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32)),
    urgency-rating: uint,
    integrity-hash: uint
  }
)

;; Granular access control mapping for record permissions
(define-map access-control-matrix
  { record-id: uint, accessor-principal: principal }
  { 
    is-authorized: bool,
    clearance-tier: uint,
    authorization-expires: uint
  }
)

;; Comprehensive audit logging for regulatory compliance
(define-map system-audit-log
  { log-entry-id: uint }
  {
    target-record-id: uint,
    action-description: (string-ascii 32),
    actor-principal: principal,
    action-block-height: uint,
    success-indicator: bool
  }
)

;; Helper function to compute data metrics for a given record
(define-private (compute-record-size (record-id uint))
  (let
    (
      (record-data (map-get? patient-record-store { record-id: record-id }))
    )
    (match record-data
      found-record (get data-size-bytes found-record)
      u0
    )
  )
)

;; Validation routine for individual taxonomy classification elements
(define-private (is-valid-taxonomy-tag (tag-value (string-ascii 32)))
  (and 
    (>= (len tag-value) u1)
    (<= (len tag-value) u32)
    (not (is-eq tag-value ""))
  )
)

;; Record existence check with basic validation
(define-private (record-exists (record-id uint))
  (begin
    (asserts! (> record-id u0) false)
    (is-some (map-get? patient-record-store { record-id: record-id }))
  )
)

;; Provider authority verification for record management
(define-private (is-authorized-provider (record-id uint) (provider-principal principal))
  (let
    (
      (record-info (map-get? patient-record-store { record-id: record-id }))
    )
    (match record-info
      found-data 
        (and 
          (is-eq (get managing-provider found-data) provider-principal)
          (is-some (map-get? provider-credentials { provider-address: provider-principal }))
        )
      false
    )
  )
)

;; Accumulator function for taxonomy list validation
(define-private (taxonomy-fold-validator (element (string-ascii 32)) (valid-so-far bool))
  (and valid-so-far (is-valid-taxonomy-tag element))
)

;; Urgency level boundary validation
(define-private (is-valid-urgency (urgency-value uint))
  (and (>= urgency-value u1) (<= urgency-value u5))
)

;; Integrity hash generation from record components
(define-private (calculate-integrity-checksum (subject-name (string-ascii 64)) (size-value uint))
  (+ (len subject-name) size-value)
)

;; Time-bounded access permission verification
(define-private (has-active-permission (record-id uint) (requesting-principal principal))
  (let
    (
      (permission-entry (map-get? access-control-matrix 
        { record-id: record-id, accessor-principal: requesting-principal }))
    )
    (match permission-entry
      found-permission
        (and 
          (get is-authorized found-permission)
          (> (get authorization-expires found-permission) block-height)
        )
      false
    )
  )
)

;; Public function to create new patient record with full validation
(define-public (register-patient-record 
  (subject-name (string-ascii 64))
  (medical-notes (string-ascii 128))
  (classification-list (list 10 (string-ascii 32)))
  (urgency-tier uint))
  (let
    (
      (next-record-id (+ (var-get record-sequence-number) u1))
      (timestamp-height block-height)
      (total-data-size (+ (len subject-name) (len medical-notes)))
      (provider-status (map-get? provider-credentials { provider-address: tx-sender }))
    )
    ;; System operational state validation
    (asserts! (var-get network-operational-state) ERR_OPERATION_FAILED)
    (asserts! (not (var-get maintenance-flag)) ERR_UNAUTHORIZED_ADMIN)
    (asserts! (is-some provider-status) ERR_INVALID_PROVIDER)

    ;; Subject name validation boundaries
    (asserts! (and (>= (len subject-name) u3) (<= (len subject-name) u64)) ERR_INVALID_LENGTH)
    (asserts! (not (is-eq subject-name "")) ERR_INVALID_LENGTH)

    ;; Medical notes validation boundaries
    (asserts! (and (>= (len medical-notes) u5) (<= (len medical-notes) u128)) ERR_INVALID_LENGTH)
    (asserts! (not (is-eq medical-notes "")) ERR_INVALID_LENGTH)

    ;; Classification taxonomy validation
    (asserts! (> (len classification-list) u0) ERR_MALFORMED_TAXONOMY)
    (asserts! (fold taxonomy-fold-validator classification-list true) ERR_MALFORMED_TAXONOMY)

    ;; Urgency tier validation
    (asserts! (is-valid-urgency urgency-tier) ERR_VALUE_OUT_OF_RANGE)

    ;; Total data size limit enforcement
    (asserts! (<= total-data-size u1000) ERR_VALUE_OUT_OF_RANGE)

    ;; Record insertion into storage
    (map-insert patient-record-store
      { record-id: next-record-id }
      {
        subject-identifier: subject-name,
        managing-provider: tx-sender,
        data-size-bytes: total-data-size,
        creation-block-height: timestamp-height,
        clinical-notes: medical-notes,
        classification-tags: classification-list,
        urgency-rating: urgency-tier,
        integrity-hash: (calculate-integrity-checksum subject-name total-data-size)
      }
    )

    ;; Audit log entry for record creation
    (map-insert system-audit-log
      { log-entry-id: next-record-id }
      {
        target-record-id: next-record-id,
        action-description: "RECORD_CREATION",
        actor-principal: tx-sender,
        action-block-height: timestamp-height,
        success-indicator: true
      }
    )

    ;; Increment global record counter
    (var-set record-sequence-number next-record-id)

    ;; Return new record identifier
    (ok next-record-id)
  )
)

;; Public function to transfer record management authority
(define-public (reassign-record-ownership (record-id uint) (new-provider principal))
  (let
    (
      (current-record (unwrap! (map-get? patient-record-store { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (transfer-height block-height)
    )
    ;; Authorization and existence validation
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get managing-provider current-record) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (var-get network-operational-state) ERR_OPERATION_FAILED)

    ;; Update record with new managing provider
    (map-set patient-record-store
      { record-id: record-id }
      (merge current-record { managing-provider: new-provider })
    )

    ;; Create audit trail for ownership transfer
    (map-insert system-audit-log
      { log-entry-id: (+ record-id u1000000) }
      {
        target-record-id: record-id,
        action-description: "CUSTODIANSHIP_TRANSFER",
        actor-principal: tx-sender,
        action-block-height: transfer-height,
        success-indicator: true
      }
    )

    (ok true)
  )
)

;; Emergency access override with comprehensive validation and logging
(define-public (grant-emergency-access 
  (record-id uint) 
  (emergency-provider principal)
  (justification-text (string-ascii 64))
  (access-duration-blocks uint))
  (let
    (
      (target-record (unwrap! (map-get? patient-record-store { record-id: record-id }) ERR_RECORD_NOT_FOUND))
      (emergency-credentials (unwrap! (map-get? provider-credentials { provider-address: emergency-provider }) ERR_INVALID_PROVIDER))
      (current-height block-height)
      (expiry-height (+ block-height access-duration-blocks))
      (audit-id (+ record-id u3000000))
      (original-owner (get managing-provider target-record))
    )
    ;; System state validation for emergency operations
    (asserts! (var-get network-operational-state) ERR_OPERATION_FAILED)
    (asserts! (not (var-get maintenance-flag)) ERR_UNAUTHORIZED_ADMIN)

    ;; Record existence validation
    (asserts! (record-exists record-id) ERR_RECORD_NOT_FOUND)

    ;; Emergency provider credential validation
    (asserts! (get is-licensed emergency-credentials) ERR_INVALID_PROVIDER)
    (asserts! (> (get credential-expiry-height emergency-credentials) block-height) ERR_INVALID_PROVIDER)

    ;; Justification text validation
    (asserts! (and (>= (len justification-text) u10) (<= (len justification-text) u64)) ERR_INVALID_LENGTH)
    (asserts! (not (is-eq justification-text "")) ERR_INVALID_LENGTH)

    ;; Access duration validation (1 to 10 days in blocks)
    (asserts! (and (>= access-duration-blocks u144) (<= access-duration-blocks u1440)) ERR_VALUE_OUT_OF_RANGE)

    ;; Prevent self-override scenario
    (asserts! (not (is-eq tx-sender original-owner)) ERR_PERMISSION_DENIED)

    ;; Create emergency access audit entry
    (map-insert system-audit-log
      { log-entry-id: audit-id }
      {
        target-record-id: record-id,
        action-description: "EMERGENCY_OVERRIDE",
        actor-principal: tx-sender,
        action-block-height: current-height,
        success-indicator: true
      }
    )

    ;; Return emergency access confirmation details
    (ok {
      emergency-access-granted: true,
      authorized-medical-authority: emergency-provider,
      access-expiration-block: expiry-height,
      original-responsible-authority: original-owner,
      emergency-timestamp: current-height,
      override-operation-id: audit-id
    })
  )
)

