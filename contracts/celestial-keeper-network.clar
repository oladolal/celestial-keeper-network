;; Celestial-Keeper-Network
;; A decentralized system for managing digital heritage artifacts with comprehensive ownership tracking and metadata validation

;; -----------------------------
;; Administrative Constants
;; -----------------------------
(define-constant VAULT-OPERATOR tx-sender)

;; Protocol Error Codes
(define-constant ERR-ARTIFACT-NOT-FOUND (err u401))
(define-constant ERR-DUPLICATE-ARTIFACT-ID (err u402))  
(define-constant ERR-OPERATOR-ONLY (err u403))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u404))
(define-constant ERR-INVALID-TITLE-FORMAT (err u405))
(define-constant ERR-INVALID-SIZE-PARAMS (err u406))
(define-constant ERR-CREDENTIAL-MISMATCH (err u407))
(define-constant ERR-INVALID-RECIPIENT (err u408))

;; -----------------------------
;; Storage Framework
;; -----------------------------
(define-data-var total-artifacts-registered uint u0)

;; Core artifact registry mapping
(define-map heritage-vault-entries
  { artifact-id: uint }
  {
    title-designation: (string-ascii 64),
    current-custodian: principal,
    size-specification: uint,
    creation-timestamp: uint,
    detailed-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping
(define-map custodian-permissions
  { artifact-id: uint, authorized-party: principal }
  { permission-status: bool }
)

;; -----------------------------
;; Internal Helper Functions
;; -----------------------------
(define-private (check-artifact-presence (artifact-id uint))
  (is-some (map-get? heritage-vault-entries { artifact-id: artifact-id }))
)

(define-private (confirm-custodian-authority (artifact-id uint) (candidate-custodian principal))
  (match (map-get? heritage-vault-entries { artifact-id: artifact-id })
    vault-entry (is-eq (get current-custodian vault-entry) candidate-custodian)
    false
  )
)

(define-private (verify-classification-tags (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-syntax tag-collection)) (len tag-collection))
  )
)

(define-private (validate-tag-syntax (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

(define-private (check-string-constraints (text-input (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-input) min-chars)
    (<= (len text-input) max-chars)
  )
)

(define-private (increment-artifact-counter)
  (let ((current-count (var-get total-artifacts-registered)))
    (var-set total-artifacts-registered (+ current-count u1))
    (ok current-count)
  )
)

(define-private (get-artifact-size-data (artifact-id uint))
  (default-to u0 
    (get size-specification 
      (map-get? heritage-vault-entries { artifact-id: artifact-id })
    )
  )
)

;; -----------------------------
;; Public Interface Methods
;; -----------------------------
(define-public (catalog-new-heritage-item (title-designation (string-ascii 64)) (size-specification uint) (detailed-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-artifacts-registered) u1))
    )
    (asserts! (and (> (len title-designation) u0) (< (len title-designation) u65)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (and (> size-specification u0) (< size-specification u1000000000)) ERR-INVALID-SIZE-PARAMS)
    (asserts! (and (> (len detailed-description) u0) (< (len detailed-description) u129)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (verify-classification-tags classification-tags) ERR-INVALID-TITLE-FORMAT)

    (map-insert heritage-vault-entries
      { artifact-id: next-artifact-id }
      {
        title-designation: title-designation,
        current-custodian: tx-sender,
        size-specification: size-specification,
        creation-timestamp: block-height,
        detailed-description: detailed-description,
        classification-tags: classification-tags
      }
    )

    (map-insert custodian-permissions
      { artifact-id: next-artifact-id, authorized-party: tx-sender }
      { permission-status: true }
    )

    (var-set total-artifacts-registered next-artifact-id)
    (ok next-artifact-id)
  )
)

(define-public (fetch-artifact-description (artifact-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? heritage-vault-entries { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get detailed-description vault-entry))
  )
)

(define-public (check-party-authorization (artifact-id uint) (authorized-party principal))
  (let
    (
      (access-record (map-get? custodian-permissions { artifact-id: artifact-id, authorized-party: authorized-party }))
    )
    (ok (is-some access-record))
  )
)

(define-public (enumerate-classification-tags (artifact-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? heritage-vault-entries { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-entry)))
  )
)

(define-public (validate-title-designation-syntax (title-designation (string-ascii 64)))
  (ok (and (> (len title-designation) u0) (<= (len title-designation) u64)))
)

(define-public (execute-custodian-transfer (artifact-id uint) (incoming-custodian principal))
  (let
    (
      (vault-entry (unwrap! (map-get? heritage-vault-entries { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (check-artifact-presence artifact-id) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get current-custodian vault-entry) tx-sender) ERR-CREDENTIAL-MISMATCH)

    (map-set heritage-vault-entries
      { artifact-id: artifact-id }
      (merge vault-entry { current-custodian: incoming-custodian })
    )
    (ok true)
  )
)

(define-public (remove-heritage-artifact (artifact-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? heritage-vault-entries { artifact-id: artifact-id }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (check-artifact-presence artifact-id) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get current-custodian vault-entry) tx-sender) ERR-CREDENTIAL-MISMATCH)

    (map-delete heritage-vault-entries { artifact-id: artifact-id })
    (ok true)
  )
)

