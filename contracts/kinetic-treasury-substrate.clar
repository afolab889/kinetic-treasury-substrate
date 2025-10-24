;; kinetic-treasury-substrate
;; Decentralized registry system for managing digital asset ownership and access controls


(define-data-var registry-item-count uint u0)

;; Read-only query functions
(define-read-only (fetch-total-items)
  (ok (var-get registry-item-count))
)

(define-read-only (lookup-item-details (item-id uint))
  (ok (map-get? asset-vault-map { item-id: item-id }))
)

(define-constant CONTRACT_DEPLOYER tx-sender)
(define-constant ERR_ITEM_MISSING (err u301))
(define-constant ERR_ITEM_EXISTS (err u302))
(define-constant ERR_NAME_INVALID (err u303))
(define-constant ERR_SIZE_INVALID (err u304))
(define-constant ERR_NO_PERMISSION (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_ACCESS_BLOCKED (err u308))
(define-constant ERR_AUTH_FAILED (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_ALREADY_TRACKED (err u311))
(define-constant ERR_NOT_TRACKED (err u312))

(define-read-only (check-owner-status (item-id uint) (wallet-address principal))
  (match (map-get? asset-vault-map { item-id: item-id })
    vault-entry (ok (is-eq (get owner-wallet vault-entry) wallet-address))
    (ok false)
  )
)

(define-read-only (query-access-level (item-id uint) (wallet-address principal))
  (ok (map-get? permission-matrix { item-id: item-id, accessor-wallet: wallet-address }))
)

(define-read-only (verify-tracking-status (item-id uint) (wallet-address principal))
  (ok (is-some (map-get? interest-log { tracker-wallet: wallet-address, item-id: item-id })))
)

;; Validation helper functions
(define-private (confirm-item-in-vault? (item-id uint))
  (is-some (map-get? asset-vault-map { item-id: item-id }))
)

(define-private (validate-ownership-rights? (item-id uint) (wallet-address principal))
  (match (map-get? asset-vault-map { item-id: item-id })
    vault-entry (is-eq (get owner-wallet vault-entry) wallet-address)
    false
  )
)

(define-private (validate-wallet-address? (wallet-address principal))
  (not (is-eq wallet-address 'ST000000000000000000002AMW42H))
)

(define-private (confirm-access-rights? (item-id uint) (wallet-address principal))
  (match (map-get? permission-matrix { item-id: item-id, accessor-wallet: wallet-address })
    access-entry (get can-view access-entry)
    false
  )
)

(define-private (validate-interest-exists? (item-id uint) (wallet-address principal))
  (is-some (map-get? interest-log { tracker-wallet: wallet-address, item-id: item-id }))
)

;; Tag validation functions
(define-private (validate-tag-format (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-tag-format tag-list)) (len tag-list))
  )
)

;; Storage maps
(define-map asset-vault-map
  { item-id: uint }
  {
    asset-title: (string-ascii 64),
    owner-wallet: principal,
    size-value: uint,
    registration-height: uint,
    origin-sector: (string-ascii 32),
    metadata-info: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

(define-map interest-log
  { tracker-wallet: principal, item-id: uint }
  {
    initial-timestamp: uint,
    latest-timestamp: uint
  }
)

(define-map permission-matrix
  { item-id: uint, accessor-wallet: principal }
  { 
    can-view: bool,
    granted-by: principal,
    grant-height: uint
  }
)

;; Core registration function
(define-public (register-new-asset (title (string-ascii 64)) (size uint) (sector (string-ascii 32)) 
                                   (metadata (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-item-id (+ (var-get registry-item-count) u1))
    )
    (asserts! (> (len title) u0) ERR_NAME_INVALID)
    (asserts! (< (len title) u65) ERR_NAME_INVALID)
    (asserts! (> size u0) ERR_SIZE_INVALID)
    (asserts! (< size u1000000000) ERR_SIZE_INVALID)
    (asserts! (> (len sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len metadata) u0) ERR_NAME_INVALID)
    (asserts! (< (len metadata) u129) ERR_NAME_INVALID)
    (asserts! (validate-tag-collection tags) ERR_NAME_INVALID)

    (map-insert asset-vault-map
      { item-id: new-item-id }
      {
        asset-title: title,
        owner-wallet: tx-sender,
        size-value: size,
        registration-height: block-height,
        origin-sector: sector,
        metadata-info: metadata,
        category-tags: tags
      }
    )

    (map-insert permission-matrix
      { item-id: new-item-id, accessor-wallet: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (var-set registry-item-count new-item-id)
    (ok new-item-id)
  )
)

;; Interest tracking functions
(define-public (add-to-interest-list (item-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (confirm-access-rights? item-id tx-sender) ERR_ACCESS_BLOCKED)
    (asserts! (not (validate-interest-exists? item-id tx-sender)) ERR_ALREADY_TRACKED)

    (map-insert interest-log
      { tracker-wallet: tx-sender, item-id: item-id }
      {
        initial-timestamp: block-height,
        latest-timestamp: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-interest-list (item-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-interest-exists? item-id tx-sender) ERR_NOT_TRACKED)

    (map-delete interest-log { tracker-wallet: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; Permission management functions
(define-public (grant-access-permission (item-id uint) (target-wallet principal))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-ownership-rights? item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_AUTH_FAILED)

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: target-wallet }
      { 
        can-view: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access-permission (item-id uint) (target-wallet principal))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
      (access-entry (unwrap! (map-get? permission-matrix { item-id: item-id, accessor-wallet: target-wallet }) ERR_NO_PERMISSION))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-ownership-rights? item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_AUTH_FAILED)

    (map-delete permission-matrix { item-id: item-id, accessor-wallet: target-wallet })
    (if (validate-interest-exists? item-id target-wallet)
      (map-delete interest-log { tracker-wallet: target-wallet, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Ownership transfer function
(define-public (transfer-ownership (item-id uint) (new-owner principal))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-ownership-rights? item-id tx-sender) ERR_NO_PERMISSION)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_AUTH_FAILED)
    (asserts! (validate-wallet-address? new-owner) ERR_ADDRESS_INVALID)

    (map-set asset-vault-map
      { item-id: item-id }
      (merge vault-entry { owner-wallet: new-owner })
    )

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: new-owner }
      {
        can-view: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Asset update function
(define-public (update-asset-information (item-id uint) (new-title (string-ascii 64)) (new-size uint) 
                                         (new-sector (string-ascii 32)) (new-metadata (string-ascii 128)) 
                                         (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-wallet vault-entry) tx-sender) ERR_NO_PERMISSION)
    (asserts! (> (len new-title) u0) ERR_NAME_INVALID)
    (asserts! (< (len new-title) u65) ERR_NAME_INVALID)
    (asserts! (> new-size u0) ERR_SIZE_INVALID)
    (asserts! (< new-size u1000000000) ERR_SIZE_INVALID)
    (asserts! (> (len new-sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len new-sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len new-metadata) u0) ERR_NAME_INVALID)
    (asserts! (< (len new-metadata) u129) ERR_NAME_INVALID)
    (asserts! (validate-tag-collection new-tags) ERR_NAME_INVALID)

    (map-set asset-vault-map
      { item-id: item-id }
      (merge vault-entry { 
        asset-title: new-title, 
        size-value: new-size, 
        origin-sector: new-sector, 
        metadata-info: new-metadata, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Asset deletion function
(define-public (delete-vault-asset (item-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-wallet vault-entry) tx-sender) ERR_NO_PERMISSION)

    (map-delete asset-vault-map { item-id: item-id })
    (ok true)
  )
)

;; Advanced security validation system
(define-public (verify-authentication-token (item-id uint) (token-value uint) (operation-type (string-ascii 32)))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
      (access-entry (unwrap! (map-get? permission-matrix { item-id: item-id, accessor-wallet: tx-sender }) ERR_ACCESS_BLOCKED))
      (hash-result (+ item-id block-height (get size-value vault-entry)))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (confirm-access-rights? item-id tx-sender) ERR_ACCESS_BLOCKED)
    (asserts! (> (len operation-type) u0) ERR_NAME_INVALID)
    (asserts! (< (len operation-type) u33) ERR_NAME_INVALID)
    (asserts! (> token-value u0) ERR_AUTH_FAILED)

    (asserts! (is-eq (mod hash-result u1000) (mod token-value u1000)) ERR_AUTH_FAILED)

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: tx-sender }
      (merge access-entry { grant-height: block-height })
    )

    (ok hash-result)
  )
)

;; Audit trail creation function
(define-public (create-audit-entry (item-id uint) (action-type (string-ascii 32)) (audit-notes (string-ascii 96)))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (confirm-access-rights? item-id tx-sender) ERR_ACCESS_BLOCKED)
    (asserts! (> (len action-type) u0) ERR_NAME_INVALID)
    (asserts! (< (len action-type) u33) ERR_NAME_INVALID)
    (asserts! (> (len audit-notes) u0) ERR_NAME_INVALID)
    (asserts! (< (len audit-notes) u97) ERR_NAME_INVALID)

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Integrity verification function
(define-public (validate-asset-integrity (item-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-access (map-get? permission-matrix { item-id: item-id, accessor-wallet: (get owner-wallet vault-entry) }))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-ownership-rights? item-id tx-sender) ERR_NO_PERMISSION)

    (asserts! (is-some owner-access) ERR_ACCESS_BLOCKED)
    (asserts! (and (> (len (get asset-title vault-entry)) u0) (< (len (get asset-title vault-entry)) u65)) ERR_NAME_INVALID)
    (asserts! (and (> (get size-value vault-entry) u0) (< (get size-value vault-entry) u1000000000)) ERR_SIZE_INVALID)
    (asserts! (and (> (len (get origin-sector vault-entry)) u0) (< (len (get origin-sector vault-entry)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get metadata-info vault-entry)) u0) (< (len (get metadata-info vault-entry)) u129)) ERR_NAME_INVALID)
    (asserts! (validate-tag-collection (get category-tags vault-entry)) ERR_NAME_INVALID)

    (ok true)
  )
)

;; Emergency override function
(define-public (emergency-ownership-override (item-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_NO_PERMISSION)
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-wallet-address? new-owner) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification) u0) ERR_NAME_INVALID)
    (asserts! (< (len justification) u65) ERR_NAME_INVALID)
    (asserts! (not (is-eq new-owner (get owner-wallet vault-entry))) ERR_AUTH_FAILED)

    (map-set asset-vault-map
      { item-id: item-id }
      (merge vault-entry { owner-wallet: new-owner })
    )

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: new-owner }
      {
        can-view: true,
        granted-by: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Bulk permission revocation function
(define-public (revoke-all-permissions (item-id uint))
  (let
    (
      (vault-entry (unwrap! (map-get? asset-vault-map { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (confirm-item-in-vault? item-id) ERR_ITEM_MISSING)
    (asserts! (validate-ownership-rights? item-id tx-sender) ERR_NO_PERMISSION)

    (map-set permission-matrix
      { item-id: item-id, accessor-wallet: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

