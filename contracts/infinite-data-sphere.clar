;; Infinite-Data-Sphere

;; =========================================
;; System Configuration Parameters
;; =========================================
;; Primary administrator designation
(define-constant NEXUS-ADMINISTRATOR tx-sender)

;; Error Response Codes for System Operations
(define-constant ERROR-MAGNITUDE-BOUNDARY-EXCEEDED (err u304))
(define-constant ERROR-ACCESS-DENIED-INVALID-USER (err u305))
(define-constant ERROR-TARGET-RECIPIENT-INVALID (err u306))
(define-constant ERROR-ADMINISTRATOR-PRIVILEGE-REQUIRED (err u307))
(define-constant ERROR-VIEWING-AUTHORIZATION-MISSING (err u308))
(define-constant ERROR-RECORD-IDENTIFIER-NOT-FOUND (err u301))
(define-constant ERROR-RECORD-ALREADY-EXISTS (err u302))
(define-constant ERROR-LABEL-FORMAT-VIOLATION (err u303))

;; =========================================
;; System State Variables and Storage
;; =========================================
;; Global counter for dimensional record tracking
(define-data-var dimensional-record-sequence uint u0)

;; Access control matrix for viewing permissions
(define-map viewing-authorization-matrix
  { record-identifier: uint, viewer: principal }
  { authorized-access: bool }
)

;; Primary storage repository for dimensional records
(define-map dimensional-records-repository
  { record-identifier: uint }
  {
    entry-label: (string-ascii 64),
    originator: principal,
    intensity-rating: uint,
    timestamp-block: uint,
    descriptive-content: (string-ascii 128),
    category-classifications: (list 10 (string-ascii 32))
  }
)

;; =========================================
;; Internal Validation and Utility Functions
;; =========================================
;; Verifies existence of dimensional record entry
(define-private (record-entry-exists? (record-identifier uint))
  (is-some (map-get? dimensional-records-repository { record-identifier: record-identifier }))
)

;; Confirms originator ownership of specific record
(define-private (is-record-originator? (record-identifier uint) (originator principal))
  (match (map-get? dimensional-records-repository { record-identifier: record-identifier })
    record-data (is-eq (get originator record-data) originator)
    false
  )
)

;; Validates string content within specified boundaries
(define-private (validate-content-boundaries (content-field (string-ascii 64)) (minimum-size uint) (maximum-size uint))
  (and 
    (>= (len content-field) minimum-size)
    (<= (len content-field) maximum-size)
  )
)

;; Advances sequence counter and returns previous value
(define-private (advance-sequence-counter)
  (let ((current-sequence (var-get dimensional-record-sequence)))
    (var-set dimensional-record-sequence (+ current-sequence u1))
    (ok current-sequence)
  )
)

;; Retrieves intensity rating for specified record
(define-private (extract-intensity-value (record-identifier uint))
  (default-to u0 
    (get intensity-rating 
      (map-get? dimensional-records-repository { record-identifier: record-identifier })
    )
  )
)

;; Validates individual category classification format
(define-private (validate-category-format? (category (string-ascii 32)))
  (and 
    (> (len category) u0)
    (< (len category) u33)
  )
)

;; Ensures all category classifications meet validation criteria
(define-private (validate-category-list? (categories (list 10 (string-ascii 32))))
  (and
    (> (len categories) u0)
    (<= (len categories) u10)
    (is-eq (len (filter validate-category-format? categories)) (len categories))
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================
;; Creates new dimensional record entry in repository
(define-public (register-dimensional-record (entry-label (string-ascii 64)) (intensity-rating uint) (descriptive-content (string-ascii 128)) (category-classifications (list 10 (string-ascii 32))))
  (let
    (
      (new-record-id (+ (var-get dimensional-record-sequence) u1))
    )
    ;; Execute comprehensive input validation checks
    (asserts! (and (> (len entry-label) u0) (< (len entry-label) u65)) ERROR-LABEL-FORMAT-VIOLATION)
    (asserts! (and (> intensity-rating u0) (< intensity-rating u1000000000)) ERROR-MAGNITUDE-BOUNDARY-EXCEEDED)
    (asserts! (and (> (len descriptive-content) u0) (< (len descriptive-content) u129)) ERROR-LABEL-FORMAT-VIOLATION)
    (asserts! (validate-category-list? category-classifications) ERROR-LABEL-FORMAT-VIOLATION)

    ;; Store dimensional record with complete metadata
    (map-insert dimensional-records-repository
      { record-identifier: new-record-id }
      {
        entry-label: entry-label,
        originator: tx-sender,
        intensity-rating: intensity-rating,
        timestamp-block: block-height,
        descriptive-content: descriptive-content,
        category-classifications: category-classifications
      }
    )

    ;; Establish viewing authorization for record originator
    (map-insert viewing-authorization-matrix
      { record-identifier: new-record-id, viewer: tx-sender }
      { authorized-access: true }
    )

    ;; Update global sequence tracking
    (var-set dimensional-record-sequence new-record-id)
    (ok new-record-id)
  )
)

;; Retrieves descriptive content from dimensional record
(define-public (retrieve-record-description (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? dimensional-records-repository { record-identifier: record-identifier }) ERROR-RECORD-IDENTIFIER-NOT-FOUND))
    )
    (ok (get descriptive-content record-data))
  )
)

;; Validates viewing authorization status for specific user
(define-public (confirm-viewing-authorization (record-identifier uint) (viewer principal))
  (let
    (
      (authorization-status (map-get? viewing-authorization-matrix { record-identifier: record-identifier, viewer: viewer }))
    )
    (ok (is-some authorization-status))
  )
)

;; Calculates total category classifications for record
(define-public (calculate-category-count (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? dimensional-records-repository { record-identifier: record-identifier }) ERROR-RECORD-IDENTIFIER-NOT-FOUND))
    )
    (ok (len (get category-classifications record-data)))
  )
)

;; Validates entry label formatting compliance
(define-public (validate-label-format (entry-label (string-ascii 64)))
  (ok (and (> (len entry-label) u0) (<= (len entry-label) u64)))
)

;; Transfers record ownership to different originator
(define-public (reassign-record-ownership (record-identifier uint) (new-originator principal))
  (let
    (
      (record-data (unwrap! (map-get? dimensional-records-repository { record-identifier: record-identifier }) ERROR-RECORD-IDENTIFIER-NOT-FOUND))
    )
    (asserts! (record-entry-exists? record-identifier) ERROR-RECORD-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator record-data) tx-sender) ERROR-ACCESS-DENIED-INVALID-USER)

    ;; Execute ownership transfer operation
    (map-set dimensional-records-repository
      { record-identifier: record-identifier }
      (merge record-data { originator: new-originator })
    )
    (ok true)
  )
)

;; Modifies existing dimensional record with updated information
(define-public (update-dimensional-record (record-identifier uint) (updated-label (string-ascii 64)) (updated-intensity uint) (updated-description (string-ascii 128)) (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (record-data (unwrap! (map-get? dimensional-records-repository { record-identifier: record-identifier }) ERROR-RECORD-IDENTIFIER-NOT-FOUND))
    )
    ;; Perform authorization and input validation
    (asserts! (record-entry-exists? record-identifier) ERROR-RECORD-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator record-data) tx-sender) ERROR-ACCESS-DENIED-INVALID-USER)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERROR-LABEL-FORMAT-VIOLATION)
    (asserts! (and (> updated-intensity u0) (< updated-intensity u1000000000)) ERROR-MAGNITUDE-BOUNDARY-EXCEEDED)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERROR-LABEL-FORMAT-VIOLATION)
    (asserts! (validate-category-list? updated-categories) ERROR-LABEL-FORMAT-VIOLATION)

    ;; Execute complete record update operation
    (map-set dimensional-records-repository
      { record-identifier: record-identifier }
      (merge record-data { 
        entry-label: updated-label, 
        intensity-rating: updated-intensity, 
        descriptive-content: updated-description, 
        category-classifications: updated-categories 
      })
    )
    (ok true)
  )
)

;; Removes dimensional record from repository permanently
(define-public (remove-dimensional-record (record-identifier uint))
  (let
    (
      (record-data (unwrap! (map-get? dimensional-records-repository { record-identifier: record-identifier }) ERROR-RECORD-IDENTIFIER-NOT-FOUND))
    )
    (asserts! (record-entry-exists? record-identifier) ERROR-RECORD-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator record-data) tx-sender) ERROR-ACCESS-DENIED-INVALID-USER)

    ;; Execute permanent record deletion
    (map-delete dimensional-records-repository { record-identifier: record-identifier })
    (ok true)
  )
)

