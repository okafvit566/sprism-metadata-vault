;; sprism-metadata-vault

;; =========================================
;; Global State Variables and System Configuration
;; =========================================

;; System authority designation
(define-constant SYSTEM-AUTHORITY tx-sender)

;; Repository item tracking counter
(define-data-var stellar-record-counter uint u0)

;; =========================================
;; Error Response Definitions
;; =========================================

(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECORD-SIZE (err u304))
(define-constant ERR-RECORD-NOT-FOUND (err u301))
(define-constant ERR-RECORD-DUPLICATE (err u302))
(define-constant ERR-INVALID-TITLE-FORMAT (err u303))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-SYSTEM-ADMIN-ONLY (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))

;; =========================================
;; Data Structure Mappings
;; =========================================

;; Primary stellar record repository
(define-map stellar-records
  { record-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tag-list: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for record visibility
(define-map access-control-matrix
  { record-id: uint, accessor: principal }
  { access-granted: bool }
)

;; =========================================
;; Internal Helper Function Definitions
;; =========================================

;; Validates existence of stellar record
(define-private (stellar-record-exists? (record-id uint))
  (is-some (map-get? stellar-records { record-id: record-id }))
)

;; Confirms creator authority for record modification
(define-private (verify-creator-authority? (record-id uint) (creator principal))
  (match (map-get? stellar-records { record-id: record-id })
    record-data (is-eq (get creator record-data) creator)
    false
  )
)

;; Extracts size metric from stellar record
(define-private (extract-record-size (record-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? stellar-records { record-id: record-id })
    )
  )
)

;; Validates tag descriptor format requirements
(define-private (validate-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive tag list validation system
(define-private (validate-tag-collection? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-format? tag-collection)) (len tag-collection))
  )
)

;; String field boundary validation utility
(define-private (validate-string-boundaries (string-value (string-ascii 64)) (min-boundary uint) (max-boundary uint))
  (and 
    (>= (len string-value) min-boundary)
    (<= (len string-value) max-boundary)
  )
)

;; Record counter increment and retrieval operation
(define-private (increment-stellar-counter)
  (let ((current-counter (var-get stellar-record-counter)))
    (var-set stellar-record-counter (+ current-counter u1))
    (ok current-counter)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new stellar record entry in repository
(define-public (create-stellar-record (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-record-id (+ (var-get stellar-record-counter) u1))
    )
    ;; Parameter validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-INVALID-RECORD-SIZE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (validate-tag-collection? tag-collection) ERR-INVALID-TITLE-FORMAT)

    ;; Insert stellar record into repository
    (map-insert stellar-records
      { record-id: next-record-id }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        creation-block: block-height,
        description: description,
        tag-list: tag-collection
      }
    )

    ;; Establish creator access permissions
    (map-insert access-control-matrix
      { record-id: next-record-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global record counter
    (var-set stellar-record-counter next-record-id)
    (ok next-record-id)
  )
)

;; Transfers record ownership to new creator
(define-public (transfer-stellar-ownership (record-id uint) (new-creator principal))
  (let
    (
      (record-data (unwrap! (map-get? stellar-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (asserts! (stellar-record-exists? record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq (get creator record-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership transfer
    (map-set stellar-records
      { record-id: record-id }
      (merge record-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Modifies existing stellar record attributes
(define-public (update-stellar-attributes (record-id uint) (new-title (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (record-data (unwrap! (map-get? stellar-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (stellar-record-exists? record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq (get creator record-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-INVALID-RECORD-SIZE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (validate-tag-collection? new-tag-collection) ERR-INVALID-TITLE-FORMAT)

    ;; Apply attribute modifications
    (map-set stellar-records
      { record-id: record-id }
      (merge record-data { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-list: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanently removes stellar record from repository
(define-public (delete-stellar-record (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? stellar-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (asserts! (stellar-record-exists? record-id) ERR-RECORD-NOT-FOUND)
    (asserts! (is-eq (get creator record-data) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent record removal
    (map-delete stellar-records { record-id: record-id })
    (ok true)
  )
)

;; Retrieves descriptive content of stellar record
(define-public (fetch-record-description (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? stellar-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (ok (get description record-data))
  )
)

;; Verifies accessor permissions for stellar record
(define-public (check-access-permissions (record-id uint) (accessor principal))
  (let
    (
      (permission-entry (map-get? access-control-matrix { record-id: record-id, accessor: accessor }))
    )
    (ok (is-some permission-entry))
  )
)

;; Calculates total tag count for stellar record
(define-public (calculate-tag-count (record-id uint))
  (let
    (
      (record-data (unwrap! (map-get? stellar-records { record-id: record-id }) ERR-RECORD-NOT-FOUND))
    )
    (ok (len (get tag-list record-data)))
  )
)

;; Validates title format compliance
(define-public (validate-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

