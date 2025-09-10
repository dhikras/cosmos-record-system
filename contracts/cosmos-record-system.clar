;; cosmos-record-system

;; Contract deployment and administrative control system
(define-constant VAULT-PROTOCOL-ADMIN tx-sender)

;; Global sequence counter for vault entries
(define-data-var total-vault-entries uint u0)

;; Access control mapping for vault entry viewing
(define-map vault-access-registry
  { entry-id: uint, accessor: principal }
  { access-granted: bool }
)

;; Primary vault storage mapping
(define-map quantum-vault-storage
  { entry-id: uint }
  {
    entry-title: (string-ascii 64),
    creator: principal,
    magnitude: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Protocol error definitions
(define-constant ERR-ENTRY-NOT-FOUND (err u301))
(define-constant ERR-ENTRY-EXISTS (err u302))
(define-constant ERR-INVALID-TITLE (err u303))
(define-constant ERR-INVALID-MAGNITUDE (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-INVALID-ACCESSOR (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-ACCESS-VIOLATION (err u308))

;; Increment vault counter and return previous value
(define-private (increment-vault-counter)
  (let ((current-count (var-get total-vault-entries)))
    (var-set total-vault-entries (+ current-count u1))
    (ok current-count)
  )
)

;; Verify entry existence in vault storage
(define-private (vault-entry-exists? (entry-id uint))
  (is-some (map-get? quantum-vault-storage { entry-id: entry-id }))
)

;; Validate tag list compliance
(define-private (validate-tag-list? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag? tag-list)) (len tag-list))
  )
)

;; Check individual tag format requirements
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Confirm creator authorization for entry
(define-private (verify-creator-authority? (entry-id uint) (user principal))
  (match (map-get? quantum-vault-storage { entry-id: entry-id })
    entry-data (is-eq (get creator entry-data) user)
    false
  )
)

;; Extract magnitude value from vault entry
(define-private (get-entry-magnitude (entry-id uint))
  (default-to u0 
    (get magnitude 
      (map-get? quantum-vault-storage { entry-id: entry-id })
    )
  )
)

;; String field length validation utility
(define-private (validate-string-bounds (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Remove vault entry from storage system
(define-public (remove-vault-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute entry removal from vault
    (map-delete quantum-vault-storage { entry-id: entry-id })
    (ok true)
  )
)

;; Update existing vault entry metadata
(define-public (update-vault-metadata (entry-id uint) (new-title (string-ascii 64)) (new-magnitude uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (vault-entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> new-magnitude u0) (< new-magnitude u1000000000)) ERR-INVALID-MAGNITUDE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-list? new-tags) ERR-INVALID-TITLE)

    ;; Execute metadata update operation
    (map-set quantum-vault-storage
      { entry-id: entry-id }
      (merge entry-data { 
        entry-title: new-title, 
        magnitude: new-magnitude, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Transfer ownership of vault entry
(define-public (transfer-entry-ownership (entry-id uint) (new-owner principal))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (asserts! (vault-entry-exists? entry-id) ERR-ENTRY-NOT-FOUND)
    (asserts! (is-eq (get creator entry-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute ownership transfer
    (map-set quantum-vault-storage
      { entry-id: entry-id }
      (merge entry-data { creator: new-owner })
    )
    (ok true)
  )
)

;; Validate title format compliance
(define-public (check-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Get tag count for specific entry
(define-public (get-entry-tag-count (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (ok (len (get tags entry-data)))
  )
)

;; Verify user access permissions
(define-public (check-user-access (entry-id uint) (user principal))
  (let
    (
      (access-data (map-get? vault-access-registry { entry-id: entry-id, accessor: user }))
    )
    (ok (is-some access-data))
  )
)

;; Retrieve entry description field
(define-public (get-entry-description (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? quantum-vault-storage { entry-id: entry-id }) ERR-ENTRY-NOT-FOUND))
    )
    (ok (get description entry-data))
  )
)

;; Create new vault entry with metadata
(define-public (create-vault-entry (title (string-ascii 64)) (magnitude uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entry-id (+ (var-get total-vault-entries) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) ERR-INVALID-MAGNITUDE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-tag-list? tags) ERR-INVALID-TITLE)

    ;; Store new entry in vault system
    (map-insert quantum-vault-storage
      { entry-id: next-entry-id }
      {
        entry-title: title,
        creator: tx-sender,
        magnitude: magnitude,
        creation-block: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Grant initial access to creator
    (map-insert vault-access-registry
      { entry-id: next-entry-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global counter
    (var-set total-vault-entries next-entry-id)
    (ok next-entry-id)
  )
)

