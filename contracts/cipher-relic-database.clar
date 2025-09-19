;; cipher-relic-database - digital asset curation and management system for rare quantum essences

;; -----------------------------
;; System Configuration Constants
;; -----------------------------
(define-constant VAULT-OWNER tx-sender)

;; System response indicators for operational feedback
(define-constant ERR-ESSENCE-NOT-FOUND (err u301))
(define-constant ERR-ACCESS-FORBIDDEN (err u308))
(define-constant ERR-ESSENCE-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-OPERATION-BLOCKED (err u307))
(define-constant ERR-VALUE-OUT-OF-BOUNDS (err u304))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u305))
(define-constant ERR-MALFORMED-IDENTIFIER (err u303))

;; -----------------------------
;; Data Storage Architecture
;; -----------------------------

;; Access control matrix for essence viewing privileges
(define-map access-control-matrix
  { essence-id: uint, viewer-principal: principal }
  { access-authorized: bool }
)

;; Global essence registry counter for unique identification
(define-data-var total-essence-count uint u0)

;; Primary essence data storage mapping
(define-map essence-data-vault
  { essence-id: uint }
  {
    essence-name: (string-ascii 64),
    current-guardian: principal,
    power-level: uint,
    creation-height: uint,
    description-text: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Check if essence exists in vault
(define-private (essence-record-exists? (target-essence-id uint))
  (is-some (map-get? essence-data-vault { essence-id: target-essence-id }))
)

;; Verify category tag meets format requirements
(define-private (validate-category-tag? (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; Comprehensive category list validation
(define-private (validate-category-list? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-category-tag? tag-collection)) (len tag-collection))
  )
)

;; String length boundary verification
(define-private (check-string-limits (input-string (string-ascii 64)) (min-size uint) (max-size uint))
  (and 
    (>= (len input-string) min-size)
    (<= (len input-string) max-size)
  )
)

;; Guardian ownership verification
(define-private (verify-guardian-rights? (target-essence-id uint) (potential-guardian principal))
  (match (map-get? essence-data-vault { essence-id: target-essence-id })
    essence-record (is-eq (get current-guardian essence-record) potential-guardian)
    false
  )
)

;; Power level extraction utility
(define-private (get-essence-power (target-essence-id uint))
  (default-to u0 
    (get power-level 
      (map-get? essence-data-vault { essence-id: target-essence-id })
    )
  )
)

;; Counter increment with return of previous value
(define-private (increment-essence-counter)
  (let ((previous-count (var-get total-essence-count)))
    (var-set total-essence-count (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Create new essence entry in vault
(define-public (mint-new-essence (essence-name (string-ascii 64)) (power-level uint) (description-text (string-ascii 128)) (category-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-essence-id (+ (var-get total-essence-count) u1))
    )
    ;; Parameter validation checks
    (asserts! (and (> (len essence-name) u0) (< (len essence-name) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> power-level u0) (< power-level u1000000000)) ERR-VALUE-OUT-OF-BOUNDS)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-category-list? category-tags) ERR-MALFORMED-IDENTIFIER)

    ;; Store essence data in vault
    (map-insert essence-data-vault
      { essence-id: next-essence-id }
      {
        essence-name: essence-name,
        current-guardian: tx-sender,
        power-level: power-level,
        creation-height: block-height,
        description-text: description-text,
        category-tags: category-tags
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert access-control-matrix
      { essence-id: next-essence-id, viewer-principal: tx-sender }
      { access-authorized: true }
    )

    ;; Update global counter
    (var-set total-essence-count next-essence-id)
    (ok next-essence-id)
  )
)

;; Retrieve essence description
(define-public (get-essence-description (target-essence-id uint))
  (let
    (
      (essence-record (unwrap! (map-get? essence-data-vault { essence-id: target-essence-id }) ERR-ESSENCE-NOT-FOUND))
    )
    (ok (get description-text essence-record))
  )
)

;; Check viewer access permissions
(define-public (check-access-permissions (target-essence-id uint) (viewer-principal principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { essence-id: target-essence-id, viewer-principal: viewer-principal }))
    )
    (ok (is-some permission-record))
  )
)

;; Count categories assigned to essence
(define-public (count-essence-categories (target-essence-id uint))
  (let
    (
      (essence-record (unwrap! (map-get? essence-data-vault { essence-id: target-essence-id }) ERR-ESSENCE-NOT-FOUND))
    )
    (ok (len (get category-tags essence-record)))
  )
)

;; Validate name format compliance
(define-public (check-name-validity (essence-name (string-ascii 64)))
  (ok (and (> (len essence-name) u0) (<= (len essence-name) u64)))
)

;; Transfer guardian ownership
(define-public (transfer-guardian-rights (target-essence-id uint) (new-guardian principal))
  (let
    (
      (essence-record (unwrap! (map-get? essence-data-vault { essence-id: target-essence-id }) ERR-ESSENCE-NOT-FOUND))
    )
    (asserts! (essence-record-exists? target-essence-id) ERR-ESSENCE-NOT-FOUND)
    (asserts! (is-eq (get current-guardian essence-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)

    ;; Update guardian in essence record
    (map-set essence-data-vault
      { essence-id: target-essence-id }
      (merge essence-record { current-guardian: new-guardian })
    )
    (ok true)
  )
)

;; Update essence attributes
(define-public (modify-essence-data (target-essence-id uint) (new-essence-name (string-ascii 64)) (new-power-level uint) (new-description-text (string-ascii 128)) (new-category-tags (list 10 (string-ascii 32))))
  (let
    (
      (essence-record (unwrap! (map-get? essence-data-vault { essence-id: target-essence-id }) ERR-ESSENCE-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (essence-record-exists? target-essence-id) ERR-ESSENCE-NOT-FOUND)
    (asserts! (is-eq (get current-guardian essence-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)
    (asserts! (and (> (len new-essence-name) u0) (< (len new-essence-name) u65)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (and (> new-power-level u0) (< new-power-level u1000000000)) ERR-VALUE-OUT-OF-BOUNDS)
    (asserts! (and (> (len new-description-text) u0) (< (len new-description-text) u129)) ERR-MALFORMED-IDENTIFIER)
    (asserts! (validate-category-list? new-category-tags) ERR-MALFORMED-IDENTIFIER)

    ;; Apply updates to essence record
    (map-set essence-data-vault
      { essence-id: target-essence-id }
      (merge essence-record { 
        essence-name: new-essence-name, 
        power-level: new-power-level, 
        description-text: new-description-text, 
        category-tags: new-category-tags 
      })
    )
    (ok true)
  )
)

;; Remove essence from vault
(define-public (destroy-essence-record (target-essence-id uint))
  (let
    (
      (essence-record (unwrap! (map-get? essence-data-vault { essence-id: target-essence-id }) ERR-ESSENCE-NOT-FOUND))
    )
    (asserts! (essence-record-exists? target-essence-id) ERR-ESSENCE-NOT-FOUND)
    (asserts! (is-eq (get current-guardian essence-record) tx-sender) ERR-INSUFFICIENT-PRIVILEGES)

    ;; Remove essence record from vault
    (map-delete essence-data-vault { essence-id: target-essence-id })
    (ok true)
  )
)

