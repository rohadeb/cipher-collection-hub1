;; cipher-collection-hub -  Asset Management Protocol

;; This protocol manages digital assets with comprehensive metadata tracking,
;; including dimensional attributes, creator authentication, and permission systems.

;; Global system constants for operation status management
(define-constant ERR-ENTITY-NOT-FOUND (err u401))
(define-constant ERR-UNAUTHORIZED-OPERATION (err u402)) 
(define-constant ERR-ENTITY-DUPLICATE (err u403))
(define-constant ERR-LABEL-MALFORMED (err u404))
(define-constant ERR-SIZE-OUT-OF-BOUNDS (err u405))
(define-constant ERR-ACCESS-DENIED (err u406))
(define-constant ERR-INVALID-TARGET (err u407))
(define-constant ERR-VIEW-PERMISSION-DENIED (err u408))

;; Protocol administrator designation
(define-constant PROTOCOL-GUARDIAN tx-sender)

;; Core data storage variables
(define-data-var total-entities-registered uint u0)

;; Primary entity storage mapping structure
(define-map entity-vault
  { entity-identifier: uint }
  {
    entity-label: (string-ascii 64),
    creator-address: principal,
    size-metric: uint,
    creation-block: uint,
    metadata-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for entity permissions
(define-map access-control-matrix
  { entity-identifier: uint, authorized-user: principal }
  { view-granted: bool }
)

;; Validation function for entity existence verification
(define-private (entity-exists-check (entity-identifier uint))
  (is-some (map-get? entity-vault { entity-identifier: entity-identifier }))
)

;; Creator verification function for ownership validation
(define-private (validate-creator-ownership (entity-identifier uint) (creator-address principal))
  (match (map-get? entity-vault { entity-identifier: entity-identifier })
    entity-data (is-eq (get creator-address entity-data) creator-address)
    false
  )
)

;; Size metric extraction utility function
(define-private (extract-size-metric (entity-identifier uint))
  (default-to u0 
    (get size-metric 
      (map-get? entity-vault { entity-identifier: entity-identifier })
    )
  )
)

;; Individual classification tag validation function
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Complete classification system validation function
(define-private (validate-classification-system (classification-tags (list 10 (string-ascii 32))))
  (and
    (> (len classification-tags) u0)
    (<= (len classification-tags) u10)
    (is-eq (len (filter validate-single-tag classification-tags)) (len classification-tags))
  )
)

;; String boundary validation utility function
(define-private (validate-string-boundaries (input-value (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len input-value) minimum-length)
    (<= (len input-value) maximum-length)
  )
)

;; Counter increment and retrieval function
(define-private (advance-entity-counter)
  (let ((current-counter (var-get total-entities-registered)))
    (var-set total-entities-registered (+ current-counter u1))
    (ok current-counter)
  )
)

;; Main entity registration function with comprehensive validation
(define-public (create-new-entity (entity-label (string-ascii 64)) (size-metric uint) (metadata-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entity-id (+ (var-get total-entities-registered) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len entity-label) u0) (< (len entity-label) u65)) ERR-LABEL-MALFORMED)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-SIZE-OUT-OF-BOUNDS)
    (asserts! (and (> (len metadata-description) u0) (< (len metadata-description) u129)) ERR-LABEL-MALFORMED)
    (asserts! (validate-classification-system classification-tags) ERR-LABEL-MALFORMED)

    ;; Entity data persistence operation
    (map-insert entity-vault
      { entity-identifier: next-entity-id }
      {
        entity-label: entity-label,
        creator-address: tx-sender,
        size-metric: size-metric,
        creation-block: block-height,
        metadata-description: metadata-description,
        classification-tags: classification-tags
      }
    )

    ;; Initial access permission establishment
    (map-insert access-control-matrix
      { entity-identifier: next-entity-id, authorized-user: tx-sender }
      { view-granted: true }
    )

    ;; Counter advancement operation
    (var-set total-entities-registered next-entity-id)
    (ok next-entity-id)
  )
)

;; Entity metadata retrieval function
(define-public (retrieve-entity-metadata (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-vault { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (get metadata-description entity-data))
  )
)

;; Access permission verification function
(define-public (check-user-access (entity-identifier uint) (authorized-user principal))
  (let
    (
      (access-data (map-get? access-control-matrix { entity-identifier: entity-identifier, authorized-user: authorized-user }))
    )
    (ok (is-some access-data))
  )
)

;; Classification tag counting function
(define-public (calculate-tag-count (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-vault { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (ok (len (get classification-tags entity-data)))
  )
)

;; Label format validation function
(define-public (verify-label-format (entity-label (string-ascii 64)))
  (ok (and (> (len entity-label) u0) (<= (len entity-label) u64)))
)

;; Ownership transfer function with authorization checks
(define-public (execute-ownership-transfer (entity-identifier uint) (new-creator-address principal))
  (let
    (
      (entity-data (unwrap! (map-get? entity-vault { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (asserts! (entity-exists-check entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get creator-address entity-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Ownership record modification
    (map-set entity-vault
      { entity-identifier: entity-identifier }
      (merge entity-data { creator-address: new-creator-address })
    )
    (ok true)
  )
)

;; Comprehensive entity modification function
(define-public (update-entity-properties (entity-identifier uint) (updated-label (string-ascii 64)) (updated-size-metric uint) (updated-metadata (string-ascii 128)) (updated-classifications (list 10 (string-ascii 32))))
  (let
    (
      (entity-data (unwrap! (map-get? entity-vault { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (entity-exists-check entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get creator-address entity-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-LABEL-MALFORMED)
    (asserts! (and (> updated-size-metric u0) (< updated-size-metric u1000000000)) ERR-SIZE-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-metadata) u0) (< (len updated-metadata) u129)) ERR-LABEL-MALFORMED)
    (asserts! (validate-classification-system updated-classifications) ERR-LABEL-MALFORMED)

    ;; Entity data update operation
    (map-set entity-vault
      { entity-identifier: entity-identifier }
      (merge entity-data { 
        entity-label: updated-label, 
        size-metric: updated-size-metric, 
        metadata-description: updated-metadata, 
        classification-tags: updated-classifications 
      })
    )
    (ok true)
  )
)

;; Entity deletion function with ownership verification
(define-public (delete-entity-record (entity-identifier uint))
  (let
    (
      (entity-data (unwrap! (map-get? entity-vault { entity-identifier: entity-identifier }) ERR-ENTITY-NOT-FOUND))
    )
    (asserts! (entity-exists-check entity-identifier) ERR-ENTITY-NOT-FOUND)
    (asserts! (is-eq (get creator-address entity-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Entity removal operation
    (map-delete entity-vault { entity-identifier: entity-identifier })
    (ok true)
  )
)

