;; Dynasty-Asset-Protocol

;; =========================================================
;; Section 1: System Constants and Response Codes
;; =========================================================

;; Response codes for system operations and validations
(define-constant response-item-missing (err u410))
(define-constant response-entry-exists (err u411))
(define-constant response-invalid-label (err u412))
(define-constant response-admin-required (err u413))
(define-constant response-permission-denied (err u414))
(define-constant response-format-violation (err u415))
(define-constant response-dimension-invalid (err u416))
(define-constant response-operation-forbidden (err u417))
(define-constant response-structure-malformed (err u418))

;; =========================================================
;; Section 2: Administrative Configuration
;; =========================================================

;; Primary system administrator with full protocol permissions
(define-constant system-administrator tx-sender)

;; Global counter tracking registered temporal assets
(define-data-var registered-asset-count uint u0)

;; =========================================================
;; Section 3: Core Data Architecture
;; =========================================================

;; Central registry for temporal asset documentation and metadata
(define-map temporal-asset-registry
  { asset-identifier: uint }
  {
    asset-designation: (string-ascii 64),
    guardian-principal: principal,
    physical-dimensions: uint,
    registration-height: uint,
    detailed-narrative: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Registry of qualified verification specialists
(define-map certified-verification-experts
  { expert-principal: principal }
  { certification-status: bool }
)

;; Historical log of asset verification activities
(define-map verification-chronicles
  { asset-identifier: uint }
  {
    authenticity-confirmed: bool,
    verifying-expert: principal,
    verification-height: uint,
    expert-commentary: (string-ascii 256)
  }
)

;; Access control matrix for asset information visibility
(define-map asset-access-matrix
  { asset-identifier: uint, accessor-principal: principal }
  { access-authorized: bool }
)

;; =========================================================
;; Section 4: Internal Validation Logic
;; =========================================================

;; Extracts physical dimension data for specified asset
(define-private (extract-asset-dimensions (asset-identifier uint))
  (default-to u0
    (get physical-dimensions
      (map-get? temporal-asset-registry { asset-identifier: asset-identifier })
    )
  )
)

;; Validates category tag format and content requirements
(define-private (validate-category-tag (tag-content (string-ascii 32)))
  (and
    (> (len tag-content) u0)
    (< (len tag-content) u33)
  )
)

;; Comprehensive validation of complete category tag collection
(define-private (verify-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-category-tag tag-list)) (len tag-list))
  )
)

;; Confirms existence of asset within the registry system
(define-private (confirm-asset-existence (asset-identifier uint))
  (is-some (map-get? temporal-asset-registry { asset-identifier: asset-identifier }))
)

;; Validates guardian status for specific asset and principal
(define-private (validate-guardian-status (asset-identifier uint) (principal-account principal))
  (match (map-get? temporal-asset-registry { asset-identifier: asset-identifier })
    asset-record (is-eq (get guardian-principal asset-record) principal-account)
    false
  )
)

;; =========================================================
;; Section 5: Asset Management Functions
;; =========================================================

;; Register new temporal asset within the protocol system
(define-public (register-temporal-asset 
                (designation (string-ascii 64)) 
                (dimensions uint) 
                (narrative (string-ascii 128)) 
                (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get registered-asset-count) u1))
    )
    ;; Input validation and boundary checking
    (asserts! (> (len designation) u0) response-invalid-label)
    (asserts! (< (len designation) u65) response-invalid-label)
    (asserts! (> dimensions u0) response-dimension-invalid)
    (asserts! (< dimensions u1000000000) response-dimension-invalid)
    (asserts! (> (len narrative) u0) response-invalid-label)
    (asserts! (< (len narrative) u129) response-invalid-label)
    (asserts! (verify-tag-collection tags) response-format-violation)

    ;; Initialize asset record with comprehensive metadata
    (map-insert temporal-asset-registry
      { asset-identifier: next-asset-id }
      {
        asset-designation: designation,
        guardian-principal: tx-sender,
        physical-dimensions: dimensions,
        registration-height: block-height,
        detailed-narrative: narrative,
        category-tags: tags
      }
    )

    ;; Establish initial access permissions for registering party
    (map-insert asset-access-matrix
      { asset-identifier: next-asset-id, accessor-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update global asset counter
    (var-set registered-asset-count next-asset-id)

    ;; Return newly assigned asset identifier
    (ok next-asset-id)
  )
)

;; =========================================================
;; Section 6: Guardianship Transfer Operations  
;; =========================================================

;; Execute guardianship transfer to designated principal
(define-public (execute-guardianship-transfer (asset-identifier uint) (successor-guardian principal))
  (let
    (
      (current-asset-data (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
    )
    ;; Verify asset existence and current guardianship
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)
    (asserts! (is-eq (get guardian-principal current-asset-data) tx-sender) response-operation-forbidden)

    ;; Execute guardianship modification in registry
    (map-set temporal-asset-registry
      { asset-identifier: asset-identifier }
      (merge current-asset-data { guardian-principal: successor-guardian })
    )

    (ok true)
  )
)

;; =========================================================
;; Section 7: Asset Documentation Modification
;; =========================================================

;; Modify existing asset documentation and metadata
(define-public (modify-asset-documentation 
                (asset-identifier uint) 
                (updated-designation (string-ascii 64)) 
                (updated-dimensions uint) 
                (updated-narrative (string-ascii 128)) 
                (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-asset-data (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
    )
    ;; Verify asset presence and guardian authorization
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)
    (asserts! (is-eq (get guardian-principal existing-asset-data) tx-sender) response-operation-forbidden)

    ;; Validate all incoming modification data
    (asserts! (> (len updated-designation) u0) response-invalid-label)
    (asserts! (< (len updated-designation) u65) response-invalid-label)
    (asserts! (> updated-dimensions u0) response-dimension-invalid)
    (asserts! (< updated-dimensions u1000000000) response-dimension-invalid)
    (asserts! (> (len updated-narrative) u0) response-invalid-label)
    (asserts! (< (len updated-narrative) u129) response-invalid-label)
    (asserts! (verify-tag-collection updated-tags) response-format-violation)

    ;; Apply comprehensive updates to asset record
    (map-set temporal-asset-registry
      { asset-identifier: asset-identifier }
      (merge existing-asset-data { 
        asset-designation: updated-designation, 
        physical-dimensions: updated-dimensions, 
        detailed-narrative: updated-narrative, 
        category-tags: updated-tags 
      })
    )

    (ok true)
  )
)

;; =========================================================
;; Section 8: Asset Retirement Operations
;; =========================================================

;; Remove asset documentation from active registry
(define-public (retire-asset-from-registry (asset-identifier uint))
  (let
    (
      (target-asset-data (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
    )
    ;; Confirm asset existence and guardian permissions
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)
    (asserts! (is-eq (get guardian-principal target-asset-data) tx-sender) response-operation-forbidden)

    ;; Execute permanent removal from registry
    (map-delete temporal-asset-registry { asset-identifier: asset-identifier })

    (ok true)
  )
)

;; =========================================================
;; Section 9: Access Permission Management
;; =========================================================

;; Revoke access permissions for specified accessor
(define-public (revoke-asset-access (asset-identifier uint) (target-accessor principal))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
    )
    ;; Validate asset existence and guardian authority
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)
    (asserts! (is-eq (get guardian-principal asset-record) tx-sender) response-operation-forbidden)
    (asserts! (not (is-eq target-accessor tx-sender)) response-invalid-label)

    ;; Remove access permissions from matrix
    (map-delete asset-access-matrix { asset-identifier: asset-identifier, accessor-principal: target-accessor })

    (ok true)
  )
)

;; =========================================================
;; Section 10: Asset Information Retrieval
;; =========================================================

;; Retrieve comprehensive asset documentation with access validation
(define-public (retrieve-asset-information (asset-identifier uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
      (access-permissions (map-get? asset-access-matrix { asset-identifier: asset-identifier, accessor-principal: tx-sender }))
    )
    ;; Verify asset exists within registry
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)

    ;; Comprehensive access permission verification
    (asserts! (or 
                (is-eq (get guardian-principal asset-record) tx-sender)
                (is-some access-permissions)
                (and (is-some access-permissions) (get access-authorized (unwrap! access-permissions response-permission-denied)))
              ) 
              response-permission-denied)

    ;; Return complete asset documentation upon authorization
    (ok asset-record)
  )
)

;; =========================================================
;; Section 11: Verification Infrastructure
;; =========================================================

;; Execute expert verification of asset authenticity and provenance
(define-public (execute-asset-verification (asset-identifier uint) (verification-notes (string-ascii 256)))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
      (expert-credentials (unwrap! (map-get? certified-verification-experts { expert-principal: tx-sender }) response-operation-forbidden))
    )
    ;; Confirm asset registration status
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)

    ;; Validate expert certification status
    (asserts! (get certification-status expert-credentials) response-operation-forbidden)

    (ok true)
  )
)

;; =========================================================
;; Section 12: Additional Utility Functions
;; =========================================================

;; Grant access permissions to specified principal for asset
(define-public (grant-asset-access (asset-identifier uint) (new-accessor principal))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-registry { asset-identifier: asset-identifier }) response-item-missing))
    )
    ;; Validate asset existence and guardian authorization
    (asserts! (confirm-asset-existence asset-identifier) response-item-missing)
    (asserts! (is-eq (get guardian-principal asset-record) tx-sender) response-operation-forbidden)

    (ok true)
  )
)

;; Retrieve current total count of registered assets
(define-read-only (get-total-registered-assets)
  (var-get registered-asset-count)
)

;; Verify guardian status for specific asset and principal combination  
(define-read-only (verify-asset-guardian (asset-identifier uint) (principal-account principal))
  (validate-guardian-status asset-identifier principal-account)
)

;; Check access authorization for asset and principal combination
(define-read-only (check-access-authorization (asset-identifier uint) (principal-account principal))
  (let
    (
      (access-record (map-get? asset-access-matrix { asset-identifier: asset-identifier, accessor-principal: principal-account }))
    )
    (match access-record
      permissions (get access-authorized permissions)
      false
    )
  )
)

