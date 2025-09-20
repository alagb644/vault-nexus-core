;; transcendent-node-matrix

;; =========================================
;; Error Response Definitions
;; =========================================

(define-constant ERR-INVALID-NEXUS-SIZE (err u301))
(define-constant ERR-NEXUS-EXISTS (err u302))
(define-constant ERR-INVALID-NEXUS-LABEL (err u303))
(define-constant ERR-INVALID-NEXUS-VECTORS (err u304))
(define-constant ERR-ACCESS-FORBIDDEN (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERR-NO-ACCESS-GRANTED (err u308))

;; =========================================
;; Global State Variables and Core Constants
;; =========================================

;; Contract deployer identification constant
(define-constant VAULT-OVERSEER tx-sender)

;; Primary nexus tracking counter variable
(define-data-var total-nexus-count uint u0)

;; Access control mapping for nexus viewing permissions
(define-map nexus-access-control
  { nexus-id: uint, accessor: principal }
  { access-granted: bool }
)

;; Core vault storage mapping for all nexus entries
(define-map vault-storage
  { nexus-id: uint }
  {
    label: (string-ascii 64),
    creator: principal,
    vectors: uint,
    created-at: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; =========================================
;; Private Helper Functions for Validation
;; =========================================

;; Verifies nexus existence in vault storage
(define-private (nexus-exists? (nexus-id uint))
  (is-some (map-get? vault-storage { nexus-id: nexus-id }))
)

;; Checks creator ownership of specific nexus
(define-private (is-nexus-creator? (nexus-id uint) (creator principal))
  (match (map-get? vault-storage { nexus-id: nexus-id })
    nexus-data (is-eq (get creator nexus-data) creator)
    false
  )
)

;; Extracts vector dimensions from nexus data
(define-private (get-nexus-vectors (nexus-id uint))
  (default-to u0 
    (get vectors 
      (map-get? vault-storage { nexus-id: nexus-id })
    )
  )
)

;; Validates all tag entries meet requirements
(define-private (validate-tag-list? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; Validates single tag descriptor format
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates string length within specified bounds
(define-private (validate-string-bounds (text-input (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text-input) min-len)
    (<= (len text-input) max-len)
  )
)

;; Increments nexus counter and returns previous value
(define-private (increment-nexus-counter)
  (let ((previous-count (var-get total-nexus-count)))
    (var-set total-nexus-count (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new nexus entry in vault storage system
(define-public (create-nexus-entry (label (string-ascii 64)) (vectors uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-nexus-id (+ (var-get total-nexus-count) u1))
    )
    ;; Comprehensive input validation checks
    (asserts! (and (> (len label) u0) (< (len label) u65)) ERR-INVALID-NEXUS-LABEL)
    (asserts! (and (> vectors u0) (< vectors u1000000000)) ERR-INVALID-NEXUS-VECTORS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-NEXUS-LABEL)
    (asserts! (validate-tag-list? tags) ERR-INVALID-NEXUS-LABEL)

    ;; Insert new nexus into vault storage
    (map-insert vault-storage
      { nexus-id: next-nexus-id }
      {
        label: label,
        creator: tx-sender,
        vectors: vectors,
        created-at: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Establish initial access permissions for creator
    (map-insert nexus-access-control
      { nexus-id: next-nexus-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global nexus counter
    (var-set total-nexus-count next-nexus-id)
    (ok next-nexus-id)
  )
)

;; Transfers nexus ownership to new creator
(define-public (transfer-nexus-ownership (nexus-id uint) (new-creator principal))
  (let
    (
      (nexus-data (unwrap! (map-get? vault-storage { nexus-id: nexus-id }) ERR-INVALID-NEXUS-SIZE))
    )
    (asserts! (nexus-exists? nexus-id) ERR-INVALID-NEXUS-SIZE)
    (asserts! (is-eq (get creator nexus-data) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Update ownership in vault storage
    (map-set vault-storage
      { nexus-id: nexus-id }
      (merge nexus-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Updates existing nexus metadata and properties
(define-public (update-nexus-metadata (nexus-id uint) (new-label (string-ascii 64)) (new-vectors uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (nexus-data (unwrap! (map-get? vault-storage { nexus-id: nexus-id }) ERR-INVALID-NEXUS-SIZE))
    )
    ;; Permission and existence validation
    (asserts! (nexus-exists? nexus-id) ERR-INVALID-NEXUS-SIZE)
    (asserts! (is-eq (get creator nexus-data) tx-sender) ERR-ACCESS-FORBIDDEN)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-INVALID-NEXUS-LABEL)
    (asserts! (and (> new-vectors u0) (< new-vectors u1000000000)) ERR-INVALID-NEXUS-VECTORS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-NEXUS-LABEL)
    (asserts! (validate-tag-list? new-tags) ERR-INVALID-NEXUS-LABEL)

    ;; Apply metadata updates to nexus entry
    (map-set vault-storage
      { nexus-id: nexus-id }
      (merge nexus-data { 
        label: new-label, 
        vectors: new-vectors, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Removes nexus entry from vault storage permanently
(define-public (delete-nexus-entry (nexus-id uint))
  (let
    (
      (nexus-data (unwrap! (map-get? vault-storage { nexus-id: nexus-id }) ERR-INVALID-NEXUS-SIZE))
    )
    (asserts! (nexus-exists? nexus-id) ERR-INVALID-NEXUS-SIZE)
    (asserts! (is-eq (get creator nexus-data) tx-sender) ERR-ACCESS-FORBIDDEN)

    ;; Remove nexus from vault storage system
    (map-delete vault-storage { nexus-id: nexus-id })
    (ok true)
  )
)

;; Retrieves description metadata for specified nexus
(define-public (get-nexus-description (nexus-id uint))
  (let
    (
      (nexus-data (unwrap! (map-get? vault-storage { nexus-id: nexus-id }) ERR-INVALID-NEXUS-SIZE))
    )
    (ok (get description nexus-data))
  )
)

;; Verifies if accessor has viewing permissions for nexus
(define-public (check-nexus-access (nexus-id uint) (accessor principal))
  (let
    (
      (access-record (map-get? nexus-access-control { nexus-id: nexus-id, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Counts total tags associated with specific nexus
(define-public (get-nexus-tag-count (nexus-id uint))
  (let
    (
      (nexus-data (unwrap! (map-get? vault-storage { nexus-id: nexus-id }) ERR-INVALID-NEXUS-SIZE))
    )
    (ok (len (get tags nexus-data)))
  )
)

;; Validates label format compliance with system requirements
(define-public (validate-nexus-label (label (string-ascii 64)))
  (ok (and (> (len label) u0) (<= (len label) u64)))
)

