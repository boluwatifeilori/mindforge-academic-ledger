;; mindforge-academic-ledger
;; Manages intellectual asset cataloging and controlled access for distributed knowledge networks

;; System Error Response Definitions
(define-constant VAULT_OWNER tx-sender)
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_INVALID_DOCUMENT_LABEL (err u303))
(define-constant ERR_INVALID_CONTENT_METRICS (err u304))
(define-constant ERR_FORBIDDEN_ACCESS (err u300))
(define-constant ERR_DOCUMENT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_ENTRY (err u302))

;; Sequence Tracking Variable
(define-data-var document-counter uint u0)

;; Core Data Architecture
(define-map intellectual-assets
  { asset-id: uint }
  {
    document-label: (string-ascii 80),
    content-creator: principal,
    content-metrics: uint,
    registration-height: uint,
    summary-text: (string-ascii 256),
    topic-tags: (list 8 (string-ascii 40))
  }
)

;; Access Control Matrix
(define-map permission-matrix
  { asset-id: uint, user-principal: principal }
  { access-granted: bool }
)

;; Internal Validation Logic

;; Validates document existence in vault
(define-private (document-registered (asset-id uint))
  (is-some (map-get? intellectual-assets { asset-id: asset-id }))
)

;; Validates individual topic tag format
(define-private (validate-topic-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

;; Validates complete tag collection
(define-private (validate-tag-collection (tags (list 8 (string-ascii 40))))
  (and
    (> (len tags) u0)
    (<= (len tags) u8)
    (is-eq (len (filter validate-topic-tag tags)) (len tags))
  )
)

;; Verifies content ownership
(define-private (verify-content-ownership (asset-id uint) (creator principal))
  (match (map-get? intellectual-assets { asset-id: asset-id })
    asset-data (is-eq (get content-creator asset-data) creator)
    false
  )
)

;; Retrieves content size metric
(define-private (extract-content-metrics (asset-id uint))
  (default-to u0 
    (get content-metrics 
      (map-get? intellectual-assets { asset-id: asset-id })
    )
  )
)

;; Primary Document Registration Interface
(define-public (register-intellectual-asset (label (string-ascii 80)) (metrics uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (asset-id (+ (var-get document-counter) u1))
    )
    ;; Comprehensive input validation
    (asserts! (> (len label) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len label) u81) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (> metrics u0) ERR_INVALID_CONTENT_METRICS)
    (asserts! (< metrics u2000000000) ERR_INVALID_CONTENT_METRICS)
    (asserts! (> (len summary) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len summary) u257) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (validate-tag-collection tags) ERR_INVALID_DOCUMENT_LABEL)

    ;; Store intellectual asset metadata
    (map-insert intellectual-assets
      { asset-id: asset-id }
      {
        document-label: label,
        content-creator: tx-sender,
        content-metrics: metrics,
        registration-height: block-height,
        summary-text: summary,
        topic-tags: tags
      }
    )

    ;; Configure creator access permissions
    (map-insert permission-matrix
      { asset-id: asset-id, user-principal: tx-sender }
      { access-granted: true }
    )

    ;; Increment global counter
    (var-set document-counter asset-id)
    (ok asset-id)
  )
)

;; Secondary Registration Method
(define-public (store-knowledge-asset (label (string-ascii 80)) (metrics uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (asset-id (+ (var-get document-counter) u1))
    )
    ;; Execute validation protocols
    (asserts! (> (len label) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len label) u81) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (> metrics u0) ERR_INVALID_CONTENT_METRICS)
    (asserts! (< metrics u2000000000) ERR_INVALID_CONTENT_METRICS)
    (asserts! (> (len summary) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len summary) u257) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (validate-tag-collection tags) ERR_INVALID_DOCUMENT_LABEL)

    ;; Commit asset to knowledge vault
    (map-insert intellectual-assets
      { asset-id: asset-id }
      {
        document-label: label,
        content-creator: tx-sender,
        content-metrics: metrics,
        registration-height: block-height,
        summary-text: summary,
        topic-tags: tags
      }
    )

    ;; Establish creator privileges
    (map-insert permission-matrix
      { asset-id: asset-id, user-principal: tx-sender }
      { access-granted: true }
    )

    ;; Update sequence tracker
    (var-set document-counter asset-id)
    (ok asset-id)
  )
)

;; Asset Modification Interface
(define-public (modify-asset-metadata (asset-id uint) (updated-label (string-ascii 80)) (updated-metrics uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Verify asset registration status
    (asserts! (document-registered asset-id) ERR_DOCUMENT_NOT_FOUND)
    ;; Verify modification authority
    (asserts! (is-eq (get content-creator asset-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Validate modification parameters
    (asserts! (> (len updated-label) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len updated-label) u81) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (> updated-metrics u0) ERR_INVALID_CONTENT_METRICS)
    (asserts! (< updated-metrics u2000000000) ERR_INVALID_CONTENT_METRICS)
    (asserts! (> (len updated-summary) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len updated-summary) u257) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_DOCUMENT_LABEL)

    ;; Execute metadata updates
    (map-set intellectual-assets
      { asset-id: asset-id }
      (merge asset-data { 
        document-label: updated-label, 
        content-metrics: updated-metrics, 
        summary-text: updated-summary, 
        topic-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Asset Removal Protocol
(define-public (remove-intellectual-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Confirm asset exists
    (asserts! (document-registered asset-id) ERR_DOCUMENT_NOT_FOUND)
    ;; Verify removal authorization
    (asserts! (is-eq (get content-creator asset-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Execute asset removal
    (map-delete intellectual-assets { asset-id: asset-id })
    (ok true)
  )
)

;; Display Generation Functions

;; Constructs detailed asset view
(define-public (generate-asset-display (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Build display structure
    (ok {
      page-title: "Intellectual Asset Overview",
      document-label: (get document-label asset-data),
      content-creator: (get content-creator asset-data),
      summary-text: (get summary-text asset-data),
      topic-tags: (get topic-tags asset-data)
    })
  )
)

;; Generates comprehensive asset view
(define-public (construct-asset-presentation (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Construct presentation object
    (ok {
      title: (get document-label asset-data),
      author: (get content-creator asset-data),
      size: (get content-metrics asset-data),
      abstract: (get summary-text asset-data),
      keywords: (get topic-tags asset-data)
    })
  )
)

;; Efficient Data Access Functions

;; Returns essential asset information
(define-public (fetch-asset-essentials (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Provide core asset data
    (ok {
      document-label: (get document-label asset-data),
      content-creator: (get content-creator asset-data),
      content-metrics: (get content-metrics asset-data)
    })
  )
)

;; Minimized asset data retrieval
(define-public (fetch-asset-core (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    ;; Return minimal identification data
    (ok {
      document-label: (get document-label asset-data),
      content-creator: (get content-creator asset-data)
    })
  )
)

;; Summary text extraction function
(define-public (extract-asset-summary (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? intellectual-assets { asset-id: asset-id }) ERR_DOCUMENT_NOT_FOUND))
    )
    (ok (get summary-text asset-data))
  )
)

;; Asset Validation Protocol
(define-public (verify-asset-parameters (label (string-ascii 80)) (metrics uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Execute label validation checks
    (asserts! (> (len label) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len label) u81) ERR_INVALID_DOCUMENT_LABEL)

    ;; Execute metrics validation checks
    (asserts! (> metrics u0) ERR_INVALID_CONTENT_METRICS)
    (asserts! (< metrics u2000000000) ERR_INVALID_CONTENT_METRICS)

    ;; Execute summary validation checks
    (asserts! (> (len summary) u0) ERR_INVALID_DOCUMENT_LABEL)
    (asserts! (< (len summary) u257) ERR_INVALID_DOCUMENT_LABEL)

    ;; Execute tag validation checks
    (asserts! (validate-tag-collection tags) ERR_INVALID_DOCUMENT_LABEL)

    ;; Return validation success
    (ok true)
  )
)

