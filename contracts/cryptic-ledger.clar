;; CrypticLedger - Enigmatic Record Keeper


;; =========================================================
;; Section A: System Exception Definitions
;; =========================================================

;; Administrative operation failure codes
(define-constant failure-unauthorized-operation (err u400))
(define-constant failure-missing-digital-asset (err u401))
(define-constant failure-conflicting-asset-entry (err u402))
(define-constant failure-malformed-asset-identifier (err u403))
(define-constant failure-invalid-storage-capacity (err u404))
(define-constant failure-credential-verification-failed (err u405))
(define-constant failure-operation-access-denied (err u406))
(define-constant failure-insufficient-permissions (err u407))
(define-constant failure-category-validation-error (err u408))

;; =========================================================
;; Section B: Protocol State Management
;; =========================================================

;; Global counter for tracking sequential asset assignments
(define-data-var nexus-sequence-counter uint u0)

;; Primary protocol overseer automatically assigned during deployment
(define-constant nexus-protocol-overseer tx-sender)

;; =========================================================
;; Section C: Primary Data Storage Infrastructure
;; =========================================================

;; Central storage vault for all registered digital assets
(define-map digital-asset-vault
  { vault-entry-id: uint }
  {
    entry-identifier: (string-ascii 64),
    entry-custodian: principal,
    storage-capacity: uint,
    vault-timestamp: uint,
    entry-metadata: (string-ascii 128),
    asset-category-tags: (list 10 (string-ascii 32))
  }
)

;; Registry of certified validation specialists
(define-map specialist-authorization-registry
  { validation-specialist: principal }
  { specialist-active-flag: bool }
)

;; Comprehensive validation transaction history
(define-map validation-transaction-history
  { vault-entry-id: uint }
  {
    validation-confirmed: bool,
    validated-by-specialist: principal,
    validation-block-timestamp: uint,
    specialist-evaluation-notes: (string-ascii 256)
  }
)

;; Access control matrix for entry viewing privileges
(define-map entry-access-control-matrix
  { vault-entry-id: uint, authorized-viewer: principal }
  { access-privilege-granted: bool }
)

;; =========================================================
;; Section D: Internal Validation Logic
;; =========================================================

;; Determine if a vault entry currently exists in storage
(define-private (vault-entry-currently-exists (vault-entry-id uint))
  (is-some (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }))
)

;; Calculate and return storage capacity measurement for specified entry
(define-private (determine-entry-storage-capacity (vault-entry-id uint))
  (default-to u0
    (get storage-capacity
      (map-get? digital-asset-vault { vault-entry-id: vault-entry-id })
    )
  )
)

;; Confirm custodial ownership rights for specified account and entry
(define-private (confirm-custodial-ownership-rights (vault-entry-id uint) (potential-custodian principal))
  (match (map-get? digital-asset-vault { vault-entry-id: vault-entry-id })
    retrieved-entry-data (is-eq (get entry-custodian retrieved-entry-data) potential-custodian)
    false
  )
)

;; Validate individual category tag according to protocol specifications
(define-private (validate-individual-category-tag (category-tag (string-ascii 32)))
  (and
    (> (len category-tag) u0)
    (< (len category-tag) u33)
  )
)

;; Comprehensive validation for complete category tag collection
(define-private (validate-complete-category-collection (category-tags (list 10 (string-ascii 32))))
  (and
    (> (len category-tags) u0)
    (<= (len category-tags) u10)
    (is-eq (len (filter validate-individual-category-tag category-tags)) (len category-tags))
  )
)

;; =========================================================
;; Section E: Entry Creation and Registration
;; =========================================================

;; Create and register new digital asset entry in the vault system
(define-public (create-new-vault-entry
                (entry-identifier (string-ascii 64))
                (storage-capacity uint)
                (entry-metadata (string-ascii 128))
                (asset-category-tags (list 10 (string-ascii 32))))
  (let
    (
      (sequential-vault-entry-id (+ (var-get nexus-sequence-counter) u1))
    )
    ;; Comprehensive input parameter validation sequence
    (asserts! (> (len entry-identifier) u0) failure-malformed-asset-identifier)
    (asserts! (< (len entry-identifier) u65) failure-malformed-asset-identifier)
    (asserts! (> storage-capacity u0) failure-invalid-storage-capacity)
    (asserts! (< storage-capacity u1000000000) failure-invalid-storage-capacity)
    (asserts! (> (len entry-metadata) u0) failure-malformed-asset-identifier)
    (asserts! (< (len entry-metadata) u129) failure-malformed-asset-identifier)
    (asserts! (validate-complete-category-collection asset-category-tags) failure-category-validation-error)

    ;; Initialize new vault entry record with provided parameters
    (map-insert digital-asset-vault
      { vault-entry-id: sequential-vault-entry-id }
      {
        entry-identifier: entry-identifier,
        entry-custodian: tx-sender,
        storage-capacity: storage-capacity,
        vault-timestamp: block-height,
        entry-metadata: entry-metadata,
        asset-category-tags: asset-category-tags
      }
    )

    ;; Establish automatic viewing privileges for entry custodian
    (map-insert entry-access-control-matrix
      { vault-entry-id: sequential-vault-entry-id, authorized-viewer: tx-sender }
      { access-privilege-granted: true }
    )

    ;; Increment global sequence counter for next entry
    (var-set nexus-sequence-counter sequential-vault-entry-id)

    ;; Return successful creation with assigned entry identifier
    (ok sequential-vault-entry-id)
  )
)

;; =========================================================
;; Section F: Entry Modification and Management Operations
;; =========================================================

;; Modify and update existing vault entry parameters and metadata
(define-public (modify-existing-vault-entry
                (vault-entry-id uint)
                (updated-identifier (string-ascii 64))
                (updated-capacity uint)
                (updated-metadata (string-ascii 128))
                (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
    )
    ;; Verify entry existence and custodial authority
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)
    (asserts! (is-eq (get entry-custodian current-entry-data) tx-sender) failure-operation-access-denied)

    ;; Validate all updated parameter inputs
    (asserts! (> (len updated-identifier) u0) failure-malformed-asset-identifier)
    (asserts! (< (len updated-identifier) u65) failure-malformed-asset-identifier)
    (asserts! (> updated-capacity u0) failure-invalid-storage-capacity)
    (asserts! (< updated-capacity u1000000000) failure-invalid-storage-capacity)
    (asserts! (> (len updated-metadata) u0) failure-malformed-asset-identifier)
    (asserts! (< (len updated-metadata) u129) failure-malformed-asset-identifier)
    (asserts! (validate-complete-category-collection updated-categories) failure-category-validation-error)

    ;; Apply updates to existing vault entry record
    (map-set digital-asset-vault
      { vault-entry-id: vault-entry-id }
      (merge current-entry-data { 
        entry-identifier: updated-identifier, 
        storage-capacity: updated-capacity, 
        entry-metadata: updated-metadata, 
        asset-category-tags: updated-categories 
      })
    )

    (ok true)
  )
)

;; Execute custodial transfer operation to designated recipient
(define-public (execute-custodial-transfer (vault-entry-id uint) (designated-recipient principal))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
    )
    ;; Confirm entry existence and current custodial authority
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)
    (asserts! (is-eq (get entry-custodian current-entry-data) tx-sender) failure-operation-access-denied)

    ;; Transfer custodial rights to designated recipient
    (map-set digital-asset-vault
      { vault-entry-id: vault-entry-id }
      (merge current-entry-data { entry-custodian: designated-recipient })
    )

    (ok true)
  )
)

;; Permanently remove vault entry from storage system
(define-public (permanently-remove-vault-entry (vault-entry-id uint))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
    )
    ;; Validate entry existence and custodial permissions
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)
    (asserts! (is-eq (get entry-custodian current-entry-data) tx-sender) failure-operation-access-denied)

    ;; Execute permanent deletion from vault storage
    (map-delete digital-asset-vault { vault-entry-id: vault-entry-id })

    (ok true)
  )
)

;; =========================================================
;; Section G: Access Control and Permission Framework
;; =========================================================

;; Revoke viewing privileges for specified authorized viewer
(define-public (revoke-viewer-access-privileges (vault-entry-id uint) (target-viewer principal))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
    )
    ;; Verify entry existence and custodial authority
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)
    (asserts! (is-eq (get entry-custodian current-entry-data) tx-sender) failure-operation-access-denied)
    (asserts! (not (is-eq target-viewer tx-sender)) failure-malformed-asset-identifier) ;; Prevent self-revocation

    ;; Remove access privileges from control matrix
    (map-delete entry-access-control-matrix { vault-entry-id: vault-entry-id, authorized-viewer: target-viewer })

    (ok true)
  )
)

;; Retrieve vault entry details with proper authorization verification
(define-public (retrieve-vault-entry-details (vault-entry-id uint))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
      (viewer-access-privileges (map-get? entry-access-control-matrix { vault-entry-id: vault-entry-id, authorized-viewer: tx-sender }))
    )
    ;; Confirm entry existence in vault storage
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)

    ;; Verify appropriate access authorization
    (asserts! (or 
                (is-eq (get entry-custodian current-entry-data) tx-sender)
                (is-some viewer-access-privileges)
                (and (is-some viewer-access-privileges) (get access-privilege-granted (unwrap! viewer-access-privileges failure-insufficient-permissions)))
              ) 
              failure-insufficient-permissions)

    ;; Return entry data upon successful authorization
    (ok current-entry-data)
  )
)

;; =========================================================
;; Section H: Specialist Validation and Certification
;; =========================================================

;; Execute specialist validation process with comprehensive evaluation
(define-public (execute-specialist-validation (vault-entry-id uint) (specialist-evaluation-report (string-ascii 256)))
  (let
    (
      (current-entry-data (unwrap! (map-get? digital-asset-vault { vault-entry-id: vault-entry-id }) failure-missing-digital-asset))
      (specialist-credentials (unwrap! (map-get? specialist-authorization-registry { validation-specialist: tx-sender }) failure-operation-access-denied))
    )
    ;; Confirm entry existence in vault system
    (asserts! (vault-entry-currently-exists vault-entry-id) failure-missing-digital-asset)

    ;; Verify specialist authorization credentials
    (asserts! (get specialist-active-flag specialist-credentials) failure-operation-access-denied)

    (ok true)
  )
)

