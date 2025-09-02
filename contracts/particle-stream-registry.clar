;; particle-stream-registry

;; Primary system administrator
(define-constant system-administrator tx-sender)

;; Global registry counters
(define-data-var total-entries uint u0)

;; System response codes
(define-constant ERROR_ENTRY_NOT_FOUND (err u401))
(define-constant ERROR_DUPLICATE_ENTRY (err u402))
(define-constant ERROR_INVALID_FIELD_SIZE (err u403))
(define-constant ERROR_INVALID_SIZE_VALUE (err u404))
(define-constant ERROR_ACCESS_DENIED (err u405))
(define-constant ERROR_INVALID_OPERATOR (err u406))
(define-constant ERROR_ADMIN_ONLY (err u400))
(define-constant ERROR_INVALID_CATEGORY (err u407))
(define-constant ERROR_INSUFFICIENT_PERMISSIONS (err u408))

;; Access control mapping
(define-map entry-permissions
  { entry-id: uint, accessor-address: principal }
  { permission-granted: bool }
)

;; Core data structures
(define-map registry-entries
  { entry-id: uint }
  {
    entity-name: (string-ascii 64),
    operator-address: principal,
    data-size: uint,
    creation-block: uint,
    content-description: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Utility functions for data validation

;; Check if registry entry exists
(define-private (entry-exists? (entry-id uint))
  (is-some (map-get? registry-entries { entry-id: entry-id }))
)

;; Verify operator ownership of entry
(define-private (is-entry-operator? (entry-id uint) (operator-address principal))
  (match (map-get? registry-entries { entry-id: entry-id })
    entry-data (is-eq (get operator-address entry-data) operator-address)
    false
  )
)

;; Get entry size value
(define-private (get-entry-size (entry-id uint))
  (default-to u0
    (get data-size
      (map-get? registry-entries { entry-id: entry-id })
    )
  )
)

;; Validate individual category format
(define-private (valid-category-format? (category (string-ascii 32)))
  (and 
    (> (len category) u0)
    (< (len category) u33)
  )
)

;; Validate category list structure
(define-private (validate-category-list (categories (list 10 (string-ascii 32))))
  (and
    (> (len categories) u0)
    (<= (len categories) u10)
    (is-eq (len (filter valid-category-format? categories)) (len categories))
  )
)

;; Public interface functions

;; Create new registry entry
(define-public (create-registry-entry 
  (entity-name (string-ascii 64))
  (data-size uint)
  (content-description (string-ascii 128))
  (category-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (new-entry-id (+ (var-get total-entries) u1))
    )
    ;; Input validation
    (asserts! (> (len entity-name) u0) ERROR_INVALID_FIELD_SIZE)
    (asserts! (< (len entity-name) u65) ERROR_INVALID_FIELD_SIZE)
    (asserts! (> data-size u0) ERROR_INVALID_SIZE_VALUE)
    (asserts! (< data-size u1000000000) ERROR_INVALID_SIZE_VALUE)
    (asserts! (> (len content-description) u0) ERROR_INVALID_FIELD_SIZE)
    (asserts! (< (len content-description) u129) ERROR_INVALID_FIELD_SIZE)
    (asserts! (validate-category-list category-tags) ERROR_INVALID_CATEGORY)

    ;; Store entry data
    (map-insert registry-entries
      { entry-id: new-entry-id }
      {
        entity-name: entity-name,
        operator-address: tx-sender,
        data-size: data-size,
        creation-block: block-height,
        content-description: content-description,
        category-tags: category-tags
      }
    )

    ;; Grant initial permissions to creator
    (map-insert entry-permissions
      { entry-id: new-entry-id, accessor-address: tx-sender }
      { permission-granted: true }
    )

    ;; Update global counter
    (var-set total-entries new-entry-id)
    (ok new-entry-id)
  )
)

;; Transfer entry ownership
(define-public (transfer-entry-ownership (entry-id uint) (new-operator-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify permissions
    (asserts! (entry-exists? entry-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get operator-address entry-data) tx-sender) ERROR_ACCESS_DENIED)

    ;; Update ownership
    (map-set registry-entries
      { entry-id: entry-id }
      (merge entry-data { operator-address: new-operator-address })
    )
    (ok true)
  )
)

;; Retrieve entry categories
(define-public (get-entry-categories (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get category-tags entry-data))
  )
)

;; Get entry operator information
(define-public (get-entry-operator (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get operator-address entry-data))
  )
)

;; Retrieve entry creation block
(define-public (get-creation-block (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get creation-block entry-data))
  )
)

;; Get total registry count
(define-public (get-total-entries)
  (ok (var-get total-entries))
)

;; Retrieve entry size information
(define-public (get-entry-data-size (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get data-size entry-data))
  )
)

;; Get entry content description
(define-public (get-content-description (entry-id uint))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    (ok (get content-description entry-data))
  )
)

;; Check access permissions for specific user
(define-public (check-access-permissions (entry-id uint) (accessor-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? entry-permissions { entry-id: entry-id, accessor-address: accessor-address }) ERROR_INSUFFICIENT_PERMISSIONS))
    )
    (ok (get permission-granted permission-data))
  )
)

;; Update existing registry entry
(define-public (update-registry-entry 
  (entry-id uint)
  (new-entity-name (string-ascii 64))
  (new-data-size uint)
  (new-content-description (string-ascii 128))
  (new-category-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Permission checks
    (asserts! (entry-exists? entry-id) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get operator-address entry-data) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> (len new-entity-name) u0) ERROR_INVALID_FIELD_SIZE)
    (asserts! (< (len new-entity-name) u65) ERROR_INVALID_FIELD_SIZE)
    (asserts! (> new-data-size u0) ERROR_INVALID_SIZE_VALUE)
    (asserts! (< new-data-size u1000000000) ERROR_INVALID_SIZE_VALUE)
    (asserts! (> (len new-content-description) u0) ERROR_INVALID_FIELD_SIZE)
    (asserts! (< (len new-content-description) u129) ERROR_INVALID_FIELD_SIZE)
    (asserts! (validate-category-list new-category-tags) ERROR_INVALID_CATEGORY)

    ;; Apply updates
    (map-set registry-entries
      { entry-id: entry-id }
      (merge entry-data { 
        entity-name: new-entity-name, 
        data-size: new-data-size, 
        content-description: new-content-description, 
        category-tags: new-category-tags 
      })
    )
    (ok true)
  )
)

;; Grant access permissions to user
(define-public (grant-entry-access (entry-id uint) (accessor-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify operator permissions
    (asserts! (is-eq (get operator-address entry-data) tx-sender) ERROR_ACCESS_DENIED)

    (ok true)
  )
)

;; Revoke access permissions from user
(define-public (revoke-entry-access (entry-id uint) (accessor-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? registry-entries { entry-id: entry-id }) ERROR_ENTRY_NOT_FOUND))
    )
    ;; Verify operator permissions
    (asserts! (is-eq (get operator-address entry-data) tx-sender) ERROR_ACCESS_DENIED)

    (ok true)
  )
)

;; Extended functionality placeholders for future development

;; Analyze patterns across category groups
(define-private (analyze-category-patterns (target-category (string-ascii 32)))
  true
)

;; Validate data integrity
(define-private (validate-entry-integrity (entry-id uint))
  (entry-exists? entry-id)
)

;; Emergency entry protection
(define-private (protect-compromised-entry (entry-id uint))
  true
)

;; Access tracking mechanism
(define-private (track-entry-access (entry-id uint) (accessor-address principal))
  true
)

;; Advanced security layer
(define-private (apply-enhanced-security (entry-id uint))
  true
)

