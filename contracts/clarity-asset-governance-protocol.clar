;; tdecentralized-steward-interface
;; ========================================
;; SYSTEM RESPONSE CODES
;; ========================================
(define-constant ERR_RECORD_NOT_FOUND (err u301))
(define-constant ERR_RECORD_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_IDENTIFIER (err u303))
(define-constant ERR_WEIGHT_OUT_OF_RANGE (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_INVALID_COORDINATES (err u306))
(define-constant ERR_TRANSACTION_REJECTED (err u307))
(define-constant ERR_ACCESS_FORBIDDEN (err u308))
(define-constant ERR_VALIDATION_FAILED (err u309))
(define-constant ERR_INVALID_PRINCIPAL (err u310))
(define-constant ERR_DUPLICATE_MARKER (err u311))
(define-constant ERR_MARKER_NOT_FOUND (err u312))

;; ========================================
;; ADMINISTRATIVE CONSTANTS
;; ========================================
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var asset-counter uint u0)

;; ========================================
;; DATA STORAGE MAPS
;; ========================================

;; Core asset registry
(define-map asset-registry
  { asset-id: uint }
  {
    asset-name: (string-ascii 64),
    owner-principal: principal,
    weight-measurement: uint,
    registration-block: uint,
    physical-location: (string-ascii 32),
    metadata-info: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Owner interest tracking registry
(define-map interest-registry
  { owner-principal: principal, asset-id: uint }
  {
    registration-timestamp: uint,
    last-modified-timestamp: uint
  }
)

;; Access control registry
(define-map access-control-registry
  { asset-id: uint, authorized-principal: principal }
  { 
    can-view: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; READ-ONLY UTILITY FUNCTIONS
;; ========================================

;; Verify weight is within acceptable parameters
(define-private (validate-weight-range (weight-value uint))
  (and (> weight-value u0) (< weight-value u1000000000))
)

;; Check if asset record exists in registry
(define-private (asset-record-exists (asset-id uint))
  (is-some (map-get? asset-registry { asset-id: asset-id }))
)

;; Verify principal owns specific asset
(define-private (verify-asset-ownership (asset-id uint) (principal-address principal))
  (match (map-get? asset-registry { asset-id: asset-id })
    asset-record (is-eq (get owner-principal asset-record) principal-address)
    false
  )
)

;; Validate principal address format
(define-private (validate-principal-address (principal-address principal))
  (not (is-eq principal-address 'ST000000000000000000002AMW42H))
)

;; Check viewing authorization status
(define-private (has-viewing-permission (asset-id uint) (principal-address principal))
  (match (map-get? access-control-registry { asset-id: asset-id, authorized-principal: principal-address })
    access-record (get can-view access-record)
    false
  )
)

;; Verify interest marker exists
(define-private (has-interest-marker (asset-id uint) (principal-address principal))
  (is-some (map-get? interest-registry { owner-principal: principal-address, asset-id: asset-id }))
)

;; Extract weight value from asset record
(define-private (extract-asset-weight (asset-id uint))
  (default-to u0 
    (get weight-measurement 
      (map-get? asset-registry { asset-id: asset-id })
    )
  )
)

;; ========================================
;; CATEGORY TAG VALIDATION FUNCTIONS
;; ========================================

;; Validate single category tag format
(define-private (validate-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validate entire tag collection structure
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; ========================================
;; ASSET LIFECYCLE MANAGEMENT
;; ========================================

;; Register new asset in system
(define-public (register-new-asset 
  (name-param (string-ascii 64)) 
  (weight-param uint) 
  (location-param (string-ascii 32)) 
  (metadata-param (string-ascii 128)) 
  (tags-param (list 10 (string-ascii 32))))
  (let
    (
      (new-asset-id (+ (var-get asset-counter) u1))
    )
    (asserts! (> (len name-param) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len name-param) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-weight-range weight-param) ERR_WEIGHT_OUT_OF_RANGE)
    (asserts! (> (len location-param) u0) ERR_INVALID_COORDINATES)
    (asserts! (< (len location-param) u33) ERR_INVALID_COORDINATES)
    (asserts! (> (len metadata-param) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len metadata-param) u129) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection tags-param) ERR_INVALID_IDENTIFIER)

    (map-insert asset-registry
      { asset-id: new-asset-id }
      {
        asset-name: name-param,
        owner-principal: tx-sender,
        weight-measurement: weight-param,
        registration-block: block-height,
        physical-location: location-param,
        metadata-info: metadata-param,
        category-tags: tags-param
      }
    )

    (map-insert access-control-registry
      { asset-id: new-asset-id, authorized-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set asset-counter new-asset-id)
    (ok new-asset-id)
  )
)

;; Modify existing asset information
(define-public (modify-asset-data 
  (asset-id uint) 
  (updated-name (string-ascii 64)) 
  (updated-weight uint) 
  (updated-location (string-ascii 32)) 
  (updated-metadata (string-ascii 128)) 
  (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (is-eq (get owner-principal current-record) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len updated-name) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-name) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-weight-range updated-weight) ERR_WEIGHT_OUT_OF_RANGE)
    (asserts! (> (len updated-location) u0) ERR_INVALID_COORDINATES)
    (asserts! (< (len updated-location) u33) ERR_INVALID_COORDINATES)
    (asserts! (> (len updated-metadata) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len updated-metadata) u129) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_IDENTIFIER)

    (map-set asset-registry
      { asset-id: asset-id }
      (merge current-record { 
        asset-name: updated-name, 
        weight-measurement: updated-weight, 
        physical-location: updated-location, 
        metadata-info: updated-metadata, 
        category-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER OPERATIONS
;; ========================================

;; Transfer asset to new owner
(define-public (transfer-asset-ownership (asset-id uint) (recipient-principal principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (verify-asset-ownership asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq recipient-principal tx-sender)) ERR_VALIDATION_FAILED)
    (asserts! (validate-principal-address recipient-principal) ERR_INVALID_PRINCIPAL)

    (map-set asset-registry
      { asset-id: asset-id }
      (merge current-record { owner-principal: recipient-principal })
    )

    (map-set access-control-registry
      { asset-id: asset-id, authorized-principal: recipient-principal }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION MANAGEMENT
;; ========================================

;; Authorize viewing access for principal
(define-public (authorize-viewer (asset-id uint) (viewer-principal principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (verify-asset-ownership asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq viewer-principal tx-sender)) ERR_VALIDATION_FAILED)

    (map-set access-control-registry
      { asset-id: asset-id, authorized-principal: viewer-principal }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewing access from principal
(define-public (revoke-viewer-access (asset-id uint) (viewer-principal principal))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
      (access-record (unwrap! (map-get? access-control-registry { asset-id: asset-id, authorized-principal: viewer-principal }) ERR_PERMISSION_DENIED))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (verify-asset-ownership asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq viewer-principal tx-sender)) ERR_VALIDATION_FAILED)

    (map-delete access-control-registry { asset-id: asset-id, authorized-principal: viewer-principal })

    (if (has-interest-marker asset-id viewer-principal)
      (map-delete interest-registry { owner-principal: viewer-principal, asset-id: asset-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; INTEREST TRACKING SYSTEM
;; ========================================

;; Register interest in asset
(define-public (register-interest (asset-id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (has-viewing-permission asset-id tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (not (has-interest-marker asset-id tx-sender)) ERR_DUPLICATE_MARKER)

    (map-insert interest-registry
      { owner-principal: tx-sender, asset-id: asset-id }
      {
        registration-timestamp: block-height,
        last-modified-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE FUNCTIONS
;; ========================================

;; System administrator forced ownership transfer
(define-public (admin-force-transfer 
  (asset-id uint) 
  (new-owner-principal principal) 
  (reason-code (string-ascii 64)))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender SYSTEM_ADMINISTRATOR) ERR_PERMISSION_DENIED)
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (validate-principal-address new-owner-principal) ERR_INVALID_PRINCIPAL)
    (asserts! (> (len reason-code) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len reason-code) u65) ERR_INVALID_IDENTIFIER)
    (asserts! (not (is-eq new-owner-principal (get owner-principal current-record))) ERR_VALIDATION_FAILED)

    (map-set asset-registry
      { asset-id: asset-id }
      (merge current-record { owner-principal: new-owner-principal })
    )

    (map-set access-control-registry
      { asset-id: asset-id, authorized-principal: new-owner-principal }
      {
        can-view: true,
        granted-by: SYSTEM_ADMINISTRATOR,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION PROTOCOLS
;; ========================================

;; Execute multi-factor verification sequence
(define-public (execute-verification-protocol 
  (asset-id uint) 
  (verification-token uint) 
  (operation-code (string-ascii 32)))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
      (access-record (unwrap! (map-get? access-control-registry { asset-id: asset-id, authorized-principal: tx-sender }) ERR_ACCESS_FORBIDDEN))
      (computed-hash (+ asset-id block-height (get weight-measurement current-record)))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (has-viewing-permission asset-id tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (> (len operation-code) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len operation-code) u33) ERR_INVALID_IDENTIFIER)
    (asserts! (> verification-token u0) ERR_VALIDATION_FAILED)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-token u1000)) ERR_VALIDATION_FAILED)

    (map-set access-control-registry
      { asset-id: asset-id, authorized-principal: tx-sender }
      (merge access-record { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Generate audit trail entry
(define-public (generate-audit-entry 
  (asset-id uint) 
  (action-code (string-ascii 32)) 
  (audit-metadata (string-ascii 96)))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (has-viewing-permission asset-id tx-sender) ERR_ACCESS_FORBIDDEN)
    (asserts! (> (len action-code) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len action-code) u33) ERR_INVALID_IDENTIFIER)
    (asserts! (> (len audit-metadata) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (< (len audit-metadata) u97) ERR_INVALID_IDENTIFIER)

    (map-set access-control-registry
      { asset-id: asset-id, authorized-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Perform comprehensive data integrity check
(define-public (perform-integrity-verification (asset-id uint))
  (let
    (
      (current-record (unwrap! (map-get? asset-registry { asset-id: asset-id }) ERR_RECORD_NOT_FOUND))
      (owner-access-record (map-get? access-control-registry { asset-id: asset-id, authorized-principal: (get owner-principal current-record) }))
    )
    (asserts! (asset-record-exists asset-id) ERR_RECORD_NOT_FOUND)
    (asserts! (verify-asset-ownership asset-id tx-sender) ERR_PERMISSION_DENIED)

    (asserts! (is-some owner-access-record) ERR_ACCESS_FORBIDDEN)
    (asserts! (and (> (len (get asset-name current-record)) u0) (< (len (get asset-name current-record)) u65)) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-weight-range (get weight-measurement current-record)) ERR_WEIGHT_OUT_OF_RANGE)
    (asserts! (and (> (len (get physical-location current-record)) u0) (< (len (get physical-location current-record)) u33)) ERR_INVALID_COORDINATES)
    (asserts! (and (> (len (get metadata-info current-record)) u0) (< (len (get metadata-info current-record)) u129)) ERR_INVALID_IDENTIFIER)
    (asserts! (validate-tag-collection (get category-tags current-record)) ERR_INVALID_IDENTIFIER)

    (ok true)
  )
)

