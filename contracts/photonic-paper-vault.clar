;; photonic-paper-processor
;; Provides immutable cataloging and controlled access for scholarly manuscripts

;; System-wide error response codes
(define-constant VAULT_OWNER tx-sender)
(define-constant ERR_FORBIDDEN_OPERATION (err u305))
(define-constant ERR_MALFORMED_TITLE (err u303))
(define-constant ERR_INVALID_MANUSCRIPT_SIZE (err u304))
(define-constant ERR_CALLER_NOT_AUTHORIZED (err u300))
(define-constant ERR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_MANUSCRIPT (err u302))

;; Sequential identifier tracking mechanism
(define-data-var global-manuscript-counter uint u0)

;; Core manuscript storage infrastructure
(define-map quantum-manuscripts
  { manuscript-id: uint }
  {
    title-text: (string-ascii 80),
    creator-address: principal,
    byte-size: uint,
    registration-height: uint,
    summary-content: (string-ascii 256),
    topic-tags: (list 8 (string-ascii 40))
  }
)

;; Access control permission mapping
(define-map scholar-permissions
  { manuscript-id: uint, scholar-address: principal }
  { has-access: bool }
)

;; Internal validation helper functions

;; Verifies manuscript existence in quantum vault
(define-private (manuscript-registered (id uint))
  (is-some (map-get? quantum-manuscripts { manuscript-id: id }))
)

;; Validates individual topic tag format
(define-private (valid-tag-format (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

;; Comprehensive topic tag validation
(define-private (validate-tag-collection (tag-list (list 8 (string-ascii 40))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u8)
    (is-eq (len (filter valid-tag-format tag-list)) (len tag-list))
  )
)

;; Confirms manuscript ownership
(define-private (is-manuscript-owner (id uint) (requester principal))
  (match (map-get? quantum-manuscripts { manuscript-id: id })
    manuscript-record (is-eq (get creator-address manuscript-record) requester)
    false
  )
)

;; Retrieves manuscript size data
(define-private (fetch-manuscript-size (id uint))
  (default-to u0 
    (get byte-size 
      (map-get? quantum-manuscripts { manuscript-id: id })
    )
  )
)

;; Primary manuscript registration endpoint
(define-public (archive-new-manuscript (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (next-id (+ (var-get global-manuscript-counter) u1))
    )
    ;; Comprehensive input validation protocol
    (asserts! (> (len title) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len title) u81) ERR_MALFORMED_TITLE)
    (asserts! (> size u0) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (> (len summary) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len summary) u257) ERR_MALFORMED_TITLE)
    (asserts! (validate-tag-collection tags) ERR_MALFORMED_TITLE)

    ;; Register manuscript in quantum storage
    (map-insert quantum-manuscripts
      { manuscript-id: next-id }
      {
        title-text: title,
        creator-address: tx-sender,
        byte-size: size,
        registration-height: block-height,
        summary-content: summary,
        topic-tags: tags
      }
    )

    ;; Initialize creator access permissions
    (map-insert scholar-permissions
      { manuscript-id: next-id, scholar-address: tx-sender }
      { has-access: true }
    )

    ;; Increment global counter
    (var-set global-manuscript-counter next-id)
    (ok next-id)
  )
)

;; Secondary manuscript cataloging function
(define-public (register-scholarly-work (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (new-manuscript-id (+ (var-get global-manuscript-counter) u1))
    )
    ;; Input validation checkpoint
    (asserts! (> (len title) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len title) u81) ERR_MALFORMED_TITLE)
    (asserts! (> size u0) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (> (len summary) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len summary) u257) ERR_MALFORMED_TITLE)
    (asserts! (validate-tag-collection tags) ERR_MALFORMED_TITLE)

    ;; Store manuscript metadata
    (map-insert quantum-manuscripts
      { manuscript-id: new-manuscript-id }
      {
        title-text: title,
        creator-address: tx-sender,
        byte-size: size,
        registration-height: block-height,
        summary-content: summary,
        topic-tags: tags
      }
    )

    ;; Establish creator permissions
    (map-insert scholar-permissions
      { manuscript-id: new-manuscript-id, scholar-address: tx-sender }
      { has-access: true }
    )

    ;; Update counter state
    (var-set global-manuscript-counter new-manuscript-id)
    (ok new-manuscript-id)
  )
)

;; Manuscript metadata modification function
(define-public (modify-manuscript-details (target-id uint) (new-title (string-ascii 80)) (new-size uint) (new-summary (string-ascii 256)) (new-tags (list 8 (string-ascii 40))))
  (let
    (
      (existing-record (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Existence verification
    (asserts! (manuscript-registered target-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Ownership authorization
    (asserts! (is-eq (get creator-address existing-record) tx-sender) ERR_FORBIDDEN_OPERATION)

    ;; New data validation
    (asserts! (> (len new-title) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len new-title) u81) ERR_MALFORMED_TITLE)
    (asserts! (> new-size u0) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (< new-size u2000000000) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (> (len new-summary) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len new-summary) u257) ERR_MALFORMED_TITLE)
    (asserts! (validate-tag-collection new-tags) ERR_MALFORMED_TITLE)

    ;; Execute metadata update
    (map-set quantum-manuscripts
      { manuscript-id: target-id }
      (merge existing-record { 
        title-text: new-title, 
        byte-size: new-size, 
        summary-content: new-summary, 
        topic-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Manuscript removal from vault
(define-public (remove-manuscript-from-vault (target-id uint))
  (let
    (
      (record-data (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Registry existence check
    (asserts! (manuscript-registered target-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Authorization verification
    (asserts! (is-eq (get creator-address record-data) tx-sender) ERR_FORBIDDEN_OPERATION)

    ;; Execute removal operation
    (map-delete quantum-manuscripts { manuscript-id: target-id })
    (ok true)
  )
)

;; User interface data generation functions

;; Creates formatted display structure
(define-public (build-manuscript-display (target-id uint))
  (let
    (
      (record-data (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Generate display object
    (ok {
      page-title: "Quantum Manuscript Details",
      title-text: (get title-text record-data),
      creator-address: (get creator-address record-data),
      summary-content: (get summary-content record-data),
      topic-tags: (get topic-tags record-data)
    })
  )
)

;; Produces formatted manuscript view data
(define-public (construct-manuscript-view (target-id uint))
  (let
    (
      (manuscript-record (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Build view data structure
    (ok {
      title: (get title-text manuscript-record),
      author: (get creator-address manuscript-record),
      size: (get byte-size manuscript-record),
      abstract: (get summary-content manuscript-record),
      keywords: (get topic-tags manuscript-record)
    })
  )
)

;; Optimized data retrieval functions

;; Essential manuscript data accessor
(define-public (get-manuscript-essentials (target-id uint))
  (let
    (
      (record-info (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return core information
    (ok {
      title-text: (get title-text record-info),
      creator-address: (get creator-address record-info),
      byte-size: (get byte-size record-info)
    })
  )
)

;; Minimal manuscript identifier retrieval
(define-public (fetch-manuscript-identifiers (target-id uint))
  (let
    (
      (basic-data (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return identification essentials
    (ok {
      title-text: (get title-text basic-data),
      creator-address: (get creator-address basic-data)
    })
  )
)

;; Dedicated summary extraction function
(define-public (extract-manuscript-summary (target-id uint))
  (let
    (
      (manuscript-data (unwrap! (map-get? quantum-manuscripts { manuscript-id: target-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get summary-content manuscript-data))
  )
)

;; Comprehensive submission validation framework
(define-public (validate-submission-parameters (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title validation checks
    (asserts! (> (len title) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len title) u81) ERR_MALFORMED_TITLE)

    ;; Size constraint validation
    (asserts! (> size u0) ERR_INVALID_MANUSCRIPT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_MANUSCRIPT_SIZE)

    ;; Summary length validation
    (asserts! (> (len summary) u0) ERR_MALFORMED_TITLE)
    (asserts! (< (len summary) u257) ERR_MALFORMED_TITLE)

    ;; Tag collection validation
    (asserts! (validate-tag-collection tags) ERR_MALFORMED_TITLE)

    ;; Validation complete
    (ok true)
  )
)

