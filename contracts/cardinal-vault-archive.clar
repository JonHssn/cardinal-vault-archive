;; cardinal-vau
;; ========================================
;; INITIALIZATION AND DEPLOYMENT CONFIG
;; ========================================
(define-constant PROTOCOL_DEPLOYER tx-sender)

;; ========================================
;; ERROR DEFINITIONS AND RESPONSE CODES
;; ========================================
(define-constant ERROR_ENTRY_MISSING (err u301))
(define-constant ERROR_ENTRY_COLLISION (err u302))
(define-constant ERROR_LABEL_VIOLATION (err u303))
(define-constant ERROR_WEIGHT_VIOLATION (err u304))
(define-constant ERROR_PERMISSION_DENIED (err u305))
(define-constant ERROR_ORIGIN_VIOLATION (err u306))
(define-constant ERROR_OPERATION_BLOCKED (err u307))
(define-constant ERROR_ACCESS_RESTRICTED (err u308))
(define-constant ERROR_INTEGRITY_BREACH (err u309))
(define-constant ERROR_CUSTODIAN_INVALID (err u310))
(define-constant ERROR_BOOKMARK_EXISTS (err u311))
(define-constant ERROR_BOOKMARK_ABSENT (err u312))

;; ========================================
;; PERSISTENT STATE VARIABLES
;; ========================================
(define-data-var registry-counter uint u0)

;; ========================================
;; PRIMARY STORAGE MAPPINGS
;; ========================================
(define-map vault-entries
  { entry-identifier: uint }
  {
    label-text: (string-ascii 64),
    custodian-principal: principal,
    weight-measurement: uint,
    block-recorded: uint,
    origin-descriptor: (string-ascii 32),
    metadata-field: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

(define-map permission-registry
  { entry-identifier: uint, accessor-principal: principal }
  {
    access-enabled: bool,
    permission-grantor: principal,
    permission-block: uint
  }
)

(define-map interest-tracker
  { accessor-principal: principal, entry-identifier: uint }
  {
    bookmark-created: uint,
    bookmark-modified: uint
  }
)

;; ========================================
;; OWNERSHIP TRANSFER FUNCTIONS
;; ========================================
(define-public (reassign-custodian (entry-identifier uint) (recipient principal))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-custodian-match entry-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq recipient tx-sender)) ERROR_INTEGRITY_BREACH)
    (asserts! (validate-principal-address recipient) ERROR_CUSTODIAN_INVALID)

    (map-set vault-entries
      { entry-identifier: entry-identifier }
      (merge vault-record { custodian-principal: recipient })
    )

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: recipient }
      {
        access-enabled: true,
        permission-grantor: tx-sender,
        permission-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (force-custodian-change (entry-identifier uint) (recipient principal) (reason (string-ascii 64)))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (is-eq tx-sender PROTOCOL_DEPLOYER) ERROR_PERMISSION_DENIED)
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (validate-principal-address recipient) ERROR_CUSTODIAN_INVALID)
    (asserts! (> (len reason) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len reason) u65) ERROR_LABEL_VIOLATION)
    (asserts! (not (is-eq recipient (get custodian-principal vault-record))) ERROR_INTEGRITY_BREACH)

    (map-set vault-entries
      { entry-identifier: entry-identifier }
      (merge vault-record { custodian-principal: recipient })
    )

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: recipient }
      {
        access-enabled: true,
        permission-grantor: PROTOCOL_DEPLOYER,
        permission-block: block-height
      }
    )
    (ok true)
  )
)


;; ========================================
;; PRIVATE VALIDATION UTILITIES
;; ========================================
(define-private (validate-tag-format (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tags-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag-format tags)) (len tags))
  )
)

(define-private (entry-registered (entry-identifier uint))
  (is-some (map-get? vault-entries { entry-identifier: entry-identifier }))
)

(define-private (verify-custodian-match (entry-identifier uint) (addr principal))
  (match (map-get? vault-entries { entry-identifier: entry-identifier })
    vault-record (is-eq (get custodian-principal vault-record) addr)
    false
  )
)

(define-private (validate-principal-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (verify-access-rights (entry-identifier uint) (addr principal))
  (match (map-get? permission-registry { entry-identifier: entry-identifier, accessor-principal: addr })
    permission-record (get access-enabled permission-record)
    false
  )
)

(define-private (bookmark-exists (entry-identifier uint) (addr principal))
  (is-some (map-get? interest-tracker { accessor-principal: addr, entry-identifier: entry-identifier }))
)

(define-private (retrieve-weight-value (entry-identifier uint))
  (default-to u0 
    (get weight-measurement 
      (map-get? vault-entries { entry-identifier: entry-identifier })
    )
  )
)

;; ========================================
;; CORE ENTRY MANAGEMENT OPERATIONS
;; ========================================
(define-public (register-vault-entry (label (string-ascii 64)) (weight uint) (origin (string-ascii 32)) 
                                (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-identifier (+ (var-get registry-counter) u1))
    )
    (asserts! (> (len label) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len label) u65) ERROR_LABEL_VIOLATION)
    (asserts! (> weight u0) ERROR_WEIGHT_VIOLATION)
    (asserts! (< weight u1000000000) ERROR_WEIGHT_VIOLATION)
    (asserts! (> (len origin) u0) ERROR_ORIGIN_VIOLATION)
    (asserts! (< (len origin) u33) ERROR_ORIGIN_VIOLATION)
    (asserts! (> (len metadata) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len metadata) u129) ERROR_LABEL_VIOLATION)
    (asserts! (validate-tags-collection tags) ERROR_LABEL_VIOLATION)

    (map-insert vault-entries
      { entry-identifier: next-identifier }
      {
        label-text: label,
        custodian-principal: tx-sender,
        weight-measurement: weight,
        block-recorded: block-height,
        origin-descriptor: origin,
        metadata-field: metadata,
        classification-tags: tags
      }
    )

    (map-insert permission-registry
      { entry-identifier: next-identifier, accessor-principal: tx-sender }
      { 
        access-enabled: true,
        permission-grantor: tx-sender,
        permission-block: block-height
      }
    )
    (var-set registry-counter next-identifier)
    (ok next-identifier)
  )
)

(define-public (modify-vault-entry (entry-identifier uint) (label (string-ascii 64)) (weight uint) 
                                    (origin (string-ascii 32)) (metadata (string-ascii 128)) 
                                    (tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (is-eq (get custodian-principal vault-record) tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (> (len label) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len label) u65) ERROR_LABEL_VIOLATION)
    (asserts! (> weight u0) ERROR_WEIGHT_VIOLATION)
    (asserts! (< weight u1000000000) ERROR_WEIGHT_VIOLATION)
    (asserts! (> (len origin) u0) ERROR_ORIGIN_VIOLATION)
    (asserts! (< (len origin) u33) ERROR_ORIGIN_VIOLATION)
    (asserts! (> (len metadata) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len metadata) u129) ERROR_LABEL_VIOLATION)
    (asserts! (validate-tags-collection tags) ERROR_LABEL_VIOLATION)

    (map-set vault-entries
      { entry-identifier: entry-identifier }
      (merge vault-record { 
        label-text: label, 
        weight-measurement: weight, 
        origin-descriptor: origin, 
        metadata-field: metadata, 
        classification-tags: tags 
      })
    )
    (ok true)
  )
)

(define-public (erase-vault-entry (entry-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (is-eq (get custodian-principal vault-record) tx-sender) ERROR_PERMISSION_DENIED)

    (map-delete vault-entries { entry-identifier: entry-identifier })
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION CONTROL
;; ========================================
(define-public (authorize-accessor (entry-identifier uint) (accessor principal))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-custodian-match entry-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq accessor tx-sender)) ERROR_INTEGRITY_BREACH)

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: accessor }
      { 
        access-enabled: true,
        permission-grantor: tx-sender,
        permission-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (deauthorize-accessor (entry-identifier uint) (accessor principal))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
      (permission-record (unwrap! (map-get? permission-registry { entry-identifier: entry-identifier, accessor-principal: accessor }) ERROR_PERMISSION_DENIED))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-custodian-match entry-identifier tx-sender) ERROR_PERMISSION_DENIED)
    (asserts! (not (is-eq accessor tx-sender)) ERROR_INTEGRITY_BREACH)

    (map-delete permission-registry { entry-identifier: entry-identifier, accessor-principal: accessor })
    (if (bookmark-exists entry-identifier accessor)
      (map-delete interest-tracker { accessor-principal: accessor, entry-identifier: entry-identifier })
      true
    )
    (ok true)
  )
)

(define-public (revoke-all-permissions (entry-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-custodian-match entry-identifier tx-sender) ERROR_PERMISSION_DENIED)

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: tx-sender }
      { 
        access-enabled: true,
        permission-grantor: tx-sender,
        permission-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; INTEREST TRACKING OPERATIONS
;; ========================================
(define-public (create-bookmark (entry-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-access-rights entry-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (not (bookmark-exists entry-identifier tx-sender)) ERROR_BOOKMARK_EXISTS)

    (map-insert interest-tracker
      { accessor-principal: tx-sender, entry-identifier: entry-identifier }
      {
        bookmark-created: block-height,
        bookmark-modified: block-height
      }
    )
    (ok true)
  )
)

(define-public (destroy-bookmark (entry-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (bookmark-exists entry-identifier tx-sender) ERROR_BOOKMARK_ABSENT)

    (map-delete interest-tracker { accessor-principal: tx-sender, entry-identifier: entry-identifier })
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY PROTOCOLS
;; ========================================
(define-public (execute-layered-verification (entry-identifier uint) (verification-code uint) (operation-category (string-ascii 32)))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
      (permission-record (unwrap! (map-get? permission-registry { entry-identifier: entry-identifier, accessor-principal: tx-sender }) ERROR_ACCESS_RESTRICTED))
      (computed-hash (+ entry-identifier block-height (get weight-measurement vault-record)))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-access-rights entry-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (> (len operation-category) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len operation-category) u33) ERROR_LABEL_VIOLATION)
    (asserts! (> verification-code u0) ERROR_INTEGRITY_BREACH)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERROR_INTEGRITY_BREACH)

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: tx-sender }
      (merge permission-record { permission-block: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (record-activity-log (entry-identifier uint) (log-category (string-ascii 32)) (log-description (string-ascii 96)))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-access-rights entry-identifier tx-sender) ERROR_ACCESS_RESTRICTED)
    (asserts! (> (len log-category) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len log-category) u33) ERROR_LABEL_VIOLATION)
    (asserts! (> (len log-description) u0) ERROR_LABEL_VIOLATION)
    (asserts! (< (len log-description) u97) ERROR_LABEL_VIOLATION)

    (map-set permission-registry
      { entry-identifier: entry-identifier, accessor-principal: tx-sender }
      { 
        access-enabled: true,
        permission-grantor: tx-sender,
        permission-block: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (validate-entry-consistency (entry-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? vault-entries { entry-identifier: entry-identifier }) ERROR_ENTRY_MISSING))
      (custodian-permission (map-get? permission-registry { entry-identifier: entry-identifier, accessor-principal: (get custodian-principal vault-record) }))
    )
    (asserts! (entry-registered entry-identifier) ERROR_ENTRY_MISSING)
    (asserts! (verify-custodian-match entry-identifier tx-sender) ERROR_PERMISSION_DENIED)

    (asserts! (is-some custodian-permission) ERROR_ACCESS_RESTRICTED)
    (asserts! (and (> (len (get label-text vault-record)) u0) (< (len (get label-text vault-record)) u65)) ERROR_LABEL_VIOLATION)
    (asserts! (and (> (get weight-measurement vault-record) u0) (< (get weight-measurement vault-record) u1000000000)) ERROR_WEIGHT_VIOLATION)
    (asserts! (and (> (len (get origin-descriptor vault-record)) u0) (< (len (get origin-descriptor vault-record)) u33)) ERROR_ORIGIN_VIOLATION)
    (asserts! (and (> (len (get metadata-field vault-record)) u0) (< (len (get metadata-field vault-record)) u129)) ERROR_LABEL_VIOLATION)
    (asserts! (validate-tags-collection (get classification-tags vault-record)) ERROR_LABEL_VIOLATION)

    (ok true)
  )
)

