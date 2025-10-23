;; info-tracking-grid

;; Core system operation error codes
(define-constant ERR_ENTRY_ABSENT (err u301))
(define-constant ERR_ENTRY_EXISTS (err u302))
(define-constant ERR_LABEL_INVALID (err u303))
(define-constant ERR_WEIGHT_LIMIT (err u304))
(define-constant ERR_CUSTODIAN_UNAUTHORIZED (err u305))
(define-constant ERR_ZONE_INVALID (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_VIEW_BLOCKED (err u308))
(define-constant ERR_TOKEN_INVALID (err u309))
(define-constant ERR_ADDRESS_MALFORMED (err u310))
(define-constant ERR_FAVORITE_EXISTS (err u311))
(define-constant ERR_FAVORITE_ABSENT (err u312))

;; Core registry data structure for entries
(define-map cosmic-entry-vault
  { entry-index: uint }
  {
    entry-label: (string-ascii 64),
    custodian-address: principal,
    mass-grams: uint,
    creation-height: uint,
    zone-classification: (string-ascii 32),
    metadata-notes: (string-ascii 128),
    classification-list: (list 10 (string-ascii 32))
  }
)

;; System administrator principal
(define-constant CONTRACT_DEPLOYER tx-sender)

;; Global registry counters
(define-data-var registry-entry-count uint u0)

;; Permission management for entry viewing
(define-map view-permission-vault
  { entry-index: uint, accessor-address: principal }
  { 
    access-enabled: bool,
    permission-granter: principal,
    permission-height: uint
  }
)

;; Custodian favorites tracking
(define-map custodian-favorites-vault
  { custodian-address: principal, entry-index: uint }
  {
    favorite-added-height: uint,
    favorite-updated-height: uint
  }
)

;; Validation helper for classification tags
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validation helper for complete tag list
(define-private (validate-tag-collection (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-single-tag tag-collection)) (len tag-collection))
  )
)

;; Validation helper for principal format
(define-private (validate-principal-structure (check-address principal))
  (not (is-eq check-address 'ST000000000000000000002AMW42H))
)

;; Helper to verify entry existence in registry
(define-private (entry-exists-in-vault? (entry-index uint))
  (is-some (map-get? cosmic-entry-vault { entry-index: entry-index }))
)

;; Helper to verify custodian ownership
(define-private (verify-custodian-ownership? (entry-index uint) (check-address principal))
  (match (map-get? cosmic-entry-vault { entry-index: entry-index })
    entry-data (is-eq (get custodian-address entry-data) check-address)
    false
  )
)

;; Helper to verify view permissions
(define-private (verify-view-permission? (entry-index uint) (check-address principal))
  (match (map-get? view-permission-vault { entry-index: entry-index, accessor-address: check-address })
    permission-data (get access-enabled permission-data)
    false
  )
)

;; Helper to check if entry is in favorites
(define-private (entry-in-favorites? (entry-index uint) (custodian-address principal))
  (is-some (map-get? custodian-favorites-vault { custodian-address: custodian-address, entry-index: entry-index }))
)

;; Public function to register new entry
(define-public (register-new-entry (label (string-ascii 64)) (mass uint) (zone (string-ascii 32)) 
                                    (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-entry-index (+ (var-get registry-entry-count) u1))
    )
    (asserts! (> (len label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len label) u65) ERR_LABEL_INVALID)
    (asserts! (> mass u0) ERR_WEIGHT_LIMIT)
    (asserts! (< mass u1000000000) ERR_WEIGHT_LIMIT)
    (asserts! (> (len zone) u0) ERR_ZONE_INVALID)
    (asserts! (< (len zone) u33) ERR_ZONE_INVALID)
    (asserts! (> (len notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len notes) u129) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection tags) ERR_LABEL_INVALID)

    (map-insert cosmic-entry-vault
      { entry-index: new-entry-index }
      {
        entry-label: label,
        custodian-address: tx-sender,
        mass-grams: mass,
        creation-height: block-height,
        zone-classification: zone,
        metadata-notes: notes,
        classification-list: tags
      }
    )

    (map-insert view-permission-vault
      { entry-index: new-entry-index, accessor-address: tx-sender }
      { 
        access-enabled: true,
        permission-granter: tx-sender,
        permission-height: block-height
      }
    )

    (var-set registry-entry-count new-entry-index)
    (ok new-entry-index)
  )
)

;; Public function to update existing entry
(define-public (update-entry-data (entry-index uint) (updated-label (string-ascii 64)) (updated-mass uint) 
                                    (updated-zone (string-ascii 32)) (updated-notes (string-ascii 128)) 
                                    (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (is-eq (get custodian-address existing-entry) tx-sender) ERR_CUSTODIAN_UNAUTHORIZED)
    (asserts! (> (len updated-label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len updated-label) u65) ERR_LABEL_INVALID)
    (asserts! (> updated-mass u0) ERR_WEIGHT_LIMIT)
    (asserts! (< updated-mass u1000000000) ERR_WEIGHT_LIMIT)
    (asserts! (> (len updated-zone) u0) ERR_ZONE_INVALID)
    (asserts! (< (len updated-zone) u33) ERR_ZONE_INVALID)
    (asserts! (> (len updated-notes) u0) ERR_LABEL_INVALID)
    (asserts! (< (len updated-notes) u129) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection updated-tags) ERR_LABEL_INVALID)

    (map-set cosmic-entry-vault
      { entry-index: entry-index }
      (merge existing-entry { 
        entry-label: updated-label, 
        mass-grams: updated-mass, 
        zone-classification: updated-zone, 
        metadata-notes: updated-notes, 
        classification-list: updated-tags 
      })
    )
    (ok true)
  )
)

;; Public function to transfer custodianship
(define-public (transfer-custodianship (entry-index uint) (new-custodian principal))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-custodian-ownership? entry-index tx-sender) ERR_CUSTODIAN_UNAUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (validate-principal-structure new-custodian) ERR_ADDRESS_MALFORMED)

    (map-set cosmic-entry-vault
      { entry-index: entry-index }
      (merge existing-entry { custodian-address: new-custodian })
    )

    (map-set view-permission-vault
      { entry-index: entry-index, accessor-address: new-custodian }
      {
        access-enabled: true,
        permission-granter: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function for administrative custodianship override
(define-public (override-custodianship (entry-index uint) (override-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_CUSTODIAN_UNAUTHORIZED)
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (validate-principal-structure override-custodian) ERR_ADDRESS_MALFORMED)
    (asserts! (> (len reason) u0) ERR_LABEL_INVALID)
    (asserts! (< (len reason) u65) ERR_LABEL_INVALID)
    (asserts! (not (is-eq override-custodian (get custodian-address existing-entry))) ERR_TOKEN_INVALID)

    (map-set cosmic-entry-vault
      { entry-index: entry-index }
      (merge existing-entry { custodian-address: override-custodian })
    )

    (map-set view-permission-vault
      { entry-index: entry-index, accessor-address: override-custodian }
      {
        access-enabled: true,
        permission-granter: CONTRACT_DEPLOYER,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to grant view access
(define-public (grant-view-access (entry-index uint) (accessor-address principal))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-custodian-ownership? entry-index tx-sender) ERR_CUSTODIAN_UNAUTHORIZED)
    (asserts! (not (is-eq accessor-address tx-sender)) ERR_TOKEN_INVALID)

    (map-set view-permission-vault
      { entry-index: entry-index, accessor-address: accessor-address }
      { 
        access-enabled: true,
        permission-granter: tx-sender,
        permission-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke view access
(define-public (revoke-view-access (entry-index uint) (accessor-address principal))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
      (existing-permission (unwrap! (map-get? view-permission-vault { entry-index: entry-index, accessor-address: accessor-address }) ERR_CUSTODIAN_UNAUTHORIZED))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-custodian-ownership? entry-index tx-sender) ERR_CUSTODIAN_UNAUTHORIZED)
    (asserts! (not (is-eq accessor-address tx-sender)) ERR_TOKEN_INVALID)

    (map-delete view-permission-vault { entry-index: entry-index, accessor-address: accessor-address })

    (if (entry-in-favorites? entry-index accessor-address)
      (map-delete custodian-favorites-vault { custodian-address: accessor-address, entry-index: entry-index })
      true
    )
    (ok true)
  )
)

;; Public function to add entry to favorites
(define-public (add-to-favorites (entry-index uint))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-view-permission? entry-index tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (not (entry-in-favorites? entry-index tx-sender)) ERR_FAVORITE_EXISTS)

    (map-insert custodian-favorites-vault
      { custodian-address: tx-sender, entry-index: entry-index }
      {
        favorite-added-height: block-height,
        favorite-updated-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function for comprehensive entry validation
(define-public (validate-entry-integrity (entry-index uint))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
      (custodian-permission (map-get? view-permission-vault { entry-index: entry-index, accessor-address: (get custodian-address existing-entry) }))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-custodian-ownership? entry-index tx-sender) ERR_CUSTODIAN_UNAUTHORIZED)

    (asserts! (is-some custodian-permission) ERR_VIEW_BLOCKED)
    (asserts! (and (> (len (get entry-label existing-entry)) u0) (< (len (get entry-label existing-entry)) u65)) ERR_LABEL_INVALID)
    (asserts! (and (> (get mass-grams existing-entry) u0) (< (get mass-grams existing-entry) u1000000000)) ERR_WEIGHT_LIMIT)
    (asserts! (and (> (len (get zone-classification existing-entry)) u0) (< (len (get zone-classification existing-entry)) u33)) ERR_ZONE_INVALID)
    (asserts! (and (> (len (get metadata-notes existing-entry)) u0) (< (len (get metadata-notes existing-entry)) u129)) ERR_LABEL_INVALID)
    (asserts! (validate-tag-collection (get classification-list existing-entry)) ERR_LABEL_INVALID)

    (ok true)
  )
)

;; Public function for multi-factor authentication
(define-public (authenticate-operation (entry-index uint) (auth-token uint) (operation-label (string-ascii 32)))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
      (existing-permission (unwrap! (map-get? view-permission-vault { entry-index: entry-index, accessor-address: tx-sender }) ERR_VIEW_BLOCKED))
      (hash-computation (+ entry-index block-height (get mass-grams existing-entry)))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-view-permission? entry-index tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len operation-label) u0) ERR_LABEL_INVALID)
    (asserts! (< (len operation-label) u33) ERR_LABEL_INVALID)
    (asserts! (> auth-token u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod hash-computation u1000) (mod auth-token u1000)) ERR_TOKEN_INVALID)

    (map-set view-permission-vault
      { entry-index: entry-index, accessor-address: tx-sender }
      (merge existing-permission { permission-height: block-height })
    )

    (ok hash-computation)
  )
)

;; Public function for audit trail generation
(define-public (create-audit-record (entry-index uint) (action-type (string-ascii 32)) (action-details (string-ascii 96)))
  (let
    (
      (existing-entry (unwrap! (map-get? cosmic-entry-vault { entry-index: entry-index }) ERR_ENTRY_ABSENT))
    )
    (asserts! (entry-exists-in-vault? entry-index) ERR_ENTRY_ABSENT)
    (asserts! (verify-view-permission? entry-index tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len action-type) u0) ERR_LABEL_INVALID)
    (asserts! (< (len action-type) u33) ERR_LABEL_INVALID)
    (asserts! (> (len action-details) u0) ERR_LABEL_INVALID)
    (asserts! (< (len action-details) u97) ERR_LABEL_INVALID)

    (map-set view-permission-vault
      { entry-index: entry-index, accessor-address: tx-sender }
      { 
        access-enabled: true,
        permission-granter: tx-sender,
        permission-height: block-height
      }
    )

    (ok block-height)
  )
)

