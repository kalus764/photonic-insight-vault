;; photonic-insight-repository

;; =========================================
;; Core System Parameters
;; =========================================
;; Primary system administrator designation
(define-constant VAULT-ADMINISTRATOR tx-sender)

;; Protocol Error Response Codes
(define-constant ERR-INVALID-MAGNITUDE-RANGE (err u304))
(define-constant ERR-ACCESS-DENIED-RESEARCHER (err u305))
(define-constant ERR-MALFORMED-RECIPIENT-ADDRESS (err u306))
(define-constant ERR-ADMIN-PRIVILEGE-REQUIRED (err u307))
(define-constant ERR-INSUFFICIENT-ACCESS-RIGHTS (err u308))
(define-constant ERR-RECORD-DOES-NOT-EXIST (err u301))
(define-constant ERR-DUPLICATE-RECORD-DETECTED (err u302))
(define-constant ERR-INVALID-HEADER-FORMAT (err u303))

;; =========================================
;; Memory Vault State Variables
;; =========================================
;; Access control registry for data retrieval
(define-map research-access-registry
  { record-identifier: uint, researcher-address: principal }
  { authorized-access: bool }
)

;; Sequential record numbering system
(define-data-var total-archived-records uint u0)

;; Primary data storage structure for archived information
(define-map neural-data-repository
  { record-identifier: uint }
  {
    record-header: (string-ascii 64),
    original-researcher: principal,
    importance-level: uint,
    timestamp-recorded: uint,
    descriptive-metadata: (string-ascii 128),
    subject-categories: (list 10 (string-ascii 32))
  }
)

;; =========================================
;; Internal Validation and Utility Methods
;; =========================================
;; Determines whether a specific record exists in the vault
(define-private (record-is-present? (record-identifier uint))
  (is-some (map-get? neural-data-repository { record-identifier: record-identifier }))
)

;; Verifies if caller is the original researcher of a record
(define-private (caller-is-original-researcher? (record-identifier uint) (researcher-principal principal))
  (match (map-get? neural-data-repository { record-identifier: record-identifier })
    data-entry (is-eq (get original-researcher data-entry) researcher-principal)
    false
  )
)

;; Validates string content meets specified length requirements
(define-private (check-string-boundaries (content-string (string-ascii 64)) (minimum-chars uint) (maximum-chars uint))
  (and 
    (>= (len content-string) minimum-chars)
    (<= (len content-string) maximum-chars)
  )
)

;; Advances record counter and returns previous value
(define-private (advance-record-counter)
  (let ((current-counter (var-get total-archived-records)))
    (var-set total-archived-records (+ current-counter u1))
    (ok current-counter)
  )
)

;; Extracts importance level from archived record
(define-private (extract-record-importance (record-identifier uint))
  (default-to u0 
    (get importance-level 
      (map-get? neural-data-repository { record-identifier: record-identifier })
    )
  )
)

;; Validates individual subject category format
(define-private (check-category-validity? (category-name (string-ascii 32)))
  (and 
    (> (len category-name) u0)
    (< (len category-name) u33)
  )
)

;; Comprehensive validation of all subject categories
(define-private (validate-category-collection? (category-list (list 10 (string-ascii 32))))
  (and
    (> (len category-list) u0)
    (<= (len category-list) u10)
    (is-eq (len (filter check-category-validity? category-list)) (len category-list))
  )
)

;; =========================================
;; Core Repository Management Functions
;; =========================================
;; Archives a comprehensive data record in the neural vault
(define-public (archive-neural-record (record-header (string-ascii 64)) (importance-level uint) (descriptive-metadata (string-ascii 128)) (subject-categories (list 10 (string-ascii 32))))
  (let
    (
      (new-record-id (+ (var-get total-archived-records) u1))
    )
    ;; Execute thorough input validation procedures
    (asserts! (and (> (len record-header) u0) (< (len record-header) u65)) ERR-INVALID-HEADER-FORMAT)
    (asserts! (and (> importance-level u0) (< importance-level u1000000000)) ERR-INVALID-MAGNITUDE-RANGE)
    (asserts! (and (> (len descriptive-metadata) u0) (< (len descriptive-metadata) u129)) ERR-INVALID-HEADER-FORMAT)
    (asserts! (validate-category-collection? subject-categories) ERR-INVALID-HEADER-FORMAT)

    ;; Store the comprehensive record data
    (map-insert neural-data-repository
      { record-identifier: new-record-id }
      {
        record-header: record-header,
        original-researcher: tx-sender,
        importance-level: importance-level,
        timestamp-recorded: block-height,
        descriptive-metadata: descriptive-metadata,
        subject-categories: subject-categories
      }
    )

    ;; Establish access privileges for the record creator
    (map-insert research-access-registry
      { record-identifier: new-record-id, researcher-address: tx-sender }
      { authorized-access: true }
    )

    ;; Update the global record counter
    (var-set total-archived-records new-record-id)
    (ok new-record-id)
  )
)

;; Retrieves descriptive metadata for a specified record
(define-public (retrieve-record-metadata (record-identifier uint))
  (let
    (
      (archived-data (unwrap! (map-get? neural-data-repository { record-identifier: record-identifier }) ERR-RECORD-DOES-NOT-EXIST))
    )
    (ok (get descriptive-metadata archived-data))
  )
)

;; Confirms whether a researcher has valid access credentials
(define-public (confirm-research-credentials (record-identifier uint) (researcher-address principal))
  (let
    (
      (access-status (map-get? research-access-registry { record-identifier: record-identifier, researcher-address: researcher-address }))
    )
    (ok (is-some access-status))
  )
)

;; Calculates total subject categories for a specific record
(define-public (calculate-category-count (record-identifier uint))
  (let
    (
      (archived-data (unwrap! (map-get? neural-data-repository { record-identifier: record-identifier }) ERR-RECORD-DOES-NOT-EXIST))
    )
    (ok (len (get subject-categories archived-data)))
  )
)

;; Validates record header formatting standards
(define-public (validate-header-standards (record-header (string-ascii 64)))
  (ok (and (> (len record-header) u0) (<= (len record-header) u64)))
)

;; Reassigns research ownership to different principal
(define-public (reassign-research-ownership (record-identifier uint) (target-researcher principal))
  (let
    (
      (current-record (unwrap! (map-get? neural-data-repository { record-identifier: record-identifier }) ERR-RECORD-DOES-NOT-EXIST))
    )
    (asserts! (record-is-present? record-identifier) ERR-RECORD-DOES-NOT-EXIST)
    (asserts! (is-eq (get original-researcher current-record) tx-sender) ERR-ACCESS-DENIED-RESEARCHER)

    ;; Execute ownership transfer process
    (map-set neural-data-repository
      { record-identifier: record-identifier }
      (merge current-record { original-researcher: target-researcher })
    )
    (ok true)
  )
)

;; Comprehensive record modification system
(define-public (modify-archived-record (record-identifier uint) (updated-header (string-ascii 64)) (updated-importance uint) (updated-metadata (string-ascii 128)) (updated-categories (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? neural-data-repository { record-identifier: record-identifier }) ERR-RECORD-DOES-NOT-EXIST))
    )
    ;; Comprehensive permission and format validation
    (asserts! (record-is-present? record-identifier) ERR-RECORD-DOES-NOT-EXIST)
    (asserts! (is-eq (get original-researcher existing-record) tx-sender) ERR-ACCESS-DENIED-RESEARCHER)
    (asserts! (and (> (len updated-header) u0) (< (len updated-header) u65)) ERR-INVALID-HEADER-FORMAT)
    (asserts! (and (> updated-importance u0) (< updated-importance u1000000000)) ERR-INVALID-MAGNITUDE-RANGE)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERR-INVALID-HEADER-FORMAT)
    (asserts! (validate-category-collection? updated-categories) ERR-INVALID-HEADER-FORMAT)

    ;; Execute comprehensive record update operation
    (map-set neural-data-repository
      { record-identifier: record-identifier }
      (merge existing-record { 
        record-header: updated-header, 
        importance-level: updated-importance, 
        descriptive-metadata: updated-metadata, 
        subject-categories: updated-categories 
      })
    )
    (ok true)
  )
)

;; Permanently removes a record from the neural vault
(define-public (purge-archived-record (record-identifier uint))
  (let
    (
      (target-record (unwrap! (map-get? neural-data-repository { record-identifier: record-identifier }) ERR-RECORD-DOES-NOT-EXIST))
    )
    (asserts! (record-is-present? record-identifier) ERR-RECORD-DOES-NOT-EXIST)
    (asserts! (is-eq (get original-researcher target-record) tx-sender) ERR-ACCESS-DENIED-RESEARCHER)

    ;; Execute permanent record elimination
    (map-delete neural-data-repository { record-identifier: record-identifier })
    (ok true)
  )
)

