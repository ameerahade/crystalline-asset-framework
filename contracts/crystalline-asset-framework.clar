;; crystalline-asset-framework
;; Enables secure registration, modification, and access control of digital collectibles

;; -----------------------------
;; PROTOCOL CONSTANTS AND ERROR CODES
;; -----------------------------

;; System administrator with elevated privileges
(define-constant PROTOCOL-MASTER tx-sender)

;; Error response definitions for various operational scenarios
(define-constant ERR-ARTIFACT-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))
(define-constant ERR-DUPLICATE-REGISTRATION (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERR-PERMISSION-DENIED (err u305))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-VIEW-ACCESS-BLOCKED (err u308))

;; -----------------------------
;; GLOBAL STATE VARIABLES
;; -----------------------------

;; Master counter tracking total artifacts in the vault
(define-data-var vault-artifact-counter uint u0)

;; -----------------------------
;; CORE DATA MAPPINGS
;; -----------------------------

;; Primary artifact storage with comprehensive metadata
(define-map quantum-vault-registry
  { artifact-key: uint }
  {
    artifact-identifier: (string-ascii 64),
    original-creator: principal,
    spatial-dimension: uint,
    genesis-block-height: uint,
    extended-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for artifact permissions
(define-map vault-access-control
  { artifact-key: uint, authorized-principal: principal }
  { viewing-privilege: bool }
)

;; -----------------------------
;; PRIVATE HELPER FUNCTIONS
;; -----------------------------

;; Validates whether artifact exists in quantum vault
(define-private (artifact-registered? (key uint))
  (is-some (map-get? quantum-vault-registry { artifact-key: key }))
)

;; Confirms creator ownership of specified artifact
(define-private (validate-creator-rights? (key uint) (creator principal))
  (match (map-get? quantum-vault-registry { artifact-key: key })
    vault-entry (is-eq (get original-creator vault-entry) creator)
    false
  )
)

;; Extracts spatial dimension value from artifact record
(define-private (extract-dimension-value (key uint))
  (default-to u0 
    (get spatial-dimension 
      (map-get? quantum-vault-registry { artifact-key: key })
    )
  )
)

;; Validates individual classification tag format
(define-private (validate-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive validation for classification tag collection
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag-format? tags)) (len tags))
  )
)

;; String length validation with configurable bounds
(define-private (validate-string-bounds (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Atomic counter increment operation
(define-private (advance-artifact-counter)
  (let ((current-count (var-get vault-artifact-counter)))
    (var-set vault-artifact-counter (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE OPERATIONS
;; -----------------------------

;; Registers new artifact in the quantum vault system
(define-public (initialize-new-artifact (identifier (string-ascii 64)) (dimension uint) (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-key (+ (var-get vault-artifact-counter) u1))
    )
    ;; Comprehensive input validation pipeline
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> dimension u0) (< dimension u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len metadata) u0) (< (len metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? tags) ERR-INVALID-IDENTIFIER)

    ;; Create permanent artifact record
    (map-insert quantum-vault-registry
      { artifact-key: next-artifact-key }
      {
        artifact-identifier: identifier,
        original-creator: tx-sender,
        spatial-dimension: dimension,
        genesis-block-height: block-height,
        extended-metadata: metadata,
        classification-tags: tags
      }
    )

    ;; Grant initial access to creator
    (map-insert vault-access-control
      { artifact-key: next-artifact-key, authorized-principal: tx-sender }
      { viewing-privilege: true }
    )

    ;; Update global counter
    (var-set vault-artifact-counter next-artifact-key)
    (ok next-artifact-key)
  )
)

;; Retrieves extended metadata for specified artifact
(define-public (extract-artifact-metadata (key uint))
  (let
    (
      (vault-record (unwrap! (map-get? quantum-vault-registry { artifact-key: key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (get extended-metadata vault-record))
  )
)

;; Validates access permissions for user-artifact combination
(define-public (confirm-access-rights (key uint) (user principal))
  (let
    (
      (access-record (map-get? vault-access-control { artifact-key: key, authorized-principal: user }))
    )
    (ok (is-some access-record))
  )
)

;; Calculates total classification tags for artifact
(define-public (enumerate-artifact-tags (key uint))
  (let
    (
      (vault-record (unwrap! (map-get? quantum-vault-registry { artifact-key: key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-record)))
  )
)

;; Validates identifier string against protocol standards
(define-public (verify-identifier-compliance (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; -----------------------------
;; OWNERSHIP MANAGEMENT OPERATIONS
;; -----------------------------

;; Transfers artifact ownership to designated recipient
(define-public (execute-ownership-transfer (key uint) (recipient principal))
  (let
    (
      (vault-record (unwrap! (map-get? quantum-vault-registry { artifact-key: key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get original-creator vault-record) tx-sender) ERR-PERMISSION-DENIED)

    ;; Execute ownership transition
    (map-set quantum-vault-registry
      { artifact-key: key }
      (merge vault-record { original-creator: recipient })
    )
    (ok true)
  )
)

;; Updates comprehensive artifact metadata
(define-public (reconfigure-artifact-data (key uint) (updated-identifier (string-ascii 64)) (updated-dimension uint) (updated-metadata (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-record (unwrap! (map-get? quantum-vault-registry { artifact-key: key }) ERR-ARTIFACT-NOT-FOUND))
    )
    ;; Multi-layer validation sequence
    (asserts! (artifact-registered? key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get original-creator vault-record) tx-sender) ERR-PERMISSION-DENIED)
    (asserts! (and (> (len updated-identifier) u0) (< (len updated-identifier) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> updated-dimension u0) (< updated-dimension u1000000000)) ERR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (validate-tag-collection? updated-tags) ERR-INVALID-IDENTIFIER)

    ;; Apply comprehensive metadata updates
    (map-set quantum-vault-registry
      { artifact-key: key }
      (merge vault-record { 
        artifact-identifier: updated-identifier, 
        spatial-dimension: updated-dimension, 
        extended-metadata: updated-metadata, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes artifact from quantum vault
(define-public (decommission-artifact (key uint))
  (let
    (
      (vault-record (unwrap! (map-get? quantum-vault-registry { artifact-key: key }) ERR-ARTIFACT-NOT-FOUND))
    )
    (asserts! (artifact-registered? key) ERR-ARTIFACT-NOT-FOUND)
    (asserts! (is-eq (get original-creator vault-record) tx-sender) ERR-PERMISSION-DENIED)

    ;; Execute permanent removal
    (map-delete quantum-vault-registry { artifact-key: key })
    (ok true)
  )
)

