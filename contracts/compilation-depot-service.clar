;; compilation-depot-service
;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_ASSET_NOT_FOUND (err u301))
(define-constant ERR_ASSET_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_SOURCE (err u306))
(define-constant ERR_FORBIDDEN_ACTION (err u307))
(define-constant ERR_VIEW_DENIED (err u308))
(define-constant ERR_SECURITY_VIOLATION (err u309))
(define-constant ERR_INVALID_OWNER (err u310))
(define-constant ERR_WISHLIST_DUPLICATE (err u311))
(define-constant ERR_WISHLIST_NOT_FOUND (err u312))

;; ========================================
;; ADMINISTRATIVE CONSTANTS
;; ========================================
(define-constant CONTRACT_ADMINISTRATOR tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var asset-count uint u0)

;; ========================================
;; DATA MAPS - ASSET REGISTRY
;; ========================================
(define-map vault-registry
  { asset-id: uint }
  {
    asset-name: (string-ascii 64),
    owner-address: principal,
    mass-value: uint,
    registration-height: uint,
    source-location: (string-ascii 32),
    description-text: (string-ascii 128),
    category-list: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; DATA MAPS - PERMISSION MANAGEMENT
;; ========================================
(define-map permission-registry
  { asset-id: uint, viewer-address: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at-height: uint
  }
)

;; ========================================
;; DATA MAPS - USER PREFERENCES
;; ========================================
(define-map preference-tracker
  { viewer-address: principal, asset-id: uint }
  {
    added-at-height: uint,
    updated-at-height: uint
  }
)

;; ========================================
;; PRIVATE HELPER FUNCTIONS - VALIDATION
;; ========================================
(define-private (validate-single-category (cat (string-ascii 32)))
  (and 
    (> (len cat) u0)
    (< (len cat) u33)
  )
)

(define-private (validate-category-list (cats (list 10 (string-ascii 32))))
  (and
    (> (len cats) u0)
    (<= (len cats) u10)
    (is-eq (len (filter validate-single-category cats)) (len cats))
  )
)

(define-private (verify-asset-existence (asset-id uint))
  (is-some (map-get? vault-registry { asset-id: asset-id }))
)

(define-private (verify-ownership (asset-id uint) (addr principal))
  (match (map-get? vault-registry { asset-id: asset-id })
    record (is-eq (get owner-address record) addr)
    false
  )
)

(define-private (verify-valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (verify-view-permission (asset-id uint) (addr principal))
  (match (map-get? permission-registry { asset-id: asset-id, viewer-address: addr })
    access-record (get can-view access-record)
    false
  )
)

(define-private (verify-preference-exists (asset-id uint) (addr principal))
  (is-some (map-get? preference-tracker { viewer-address: addr, asset-id: asset-id }))
)

(define-private (fetch-asset-mass (asset-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? vault-registry { asset-id: asset-id })
    )
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ASSET CREATION
;; ========================================
(define-public (register-new-asset (name (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                                (description (string-ascii 128)) (categories (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get asset-count) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (validate-category-list categories) ERR_INVALID_NAME)

    (map-insert vault-registry
      { asset-id: new-id }
      {
        asset-name: name,
        owner-address: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        source-location: source,
        description-text: description,
        category-list: categories
      }
    )

    (map-insert permission-registry
      { asset-id: new-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (var-set asset-count new-id)
    (ok new-id)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ASSET MODIFICATION
;; ========================================
(define-public (modify-asset-properties (asset-id uint) (name (string-ascii 64)) (mass uint) 
                                    (source (string-ascii 32)) (description (string-ascii 128)) 
                                    (categories (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (validate-category-list categories) ERR_INVALID_NAME)

    (map-set vault-registry
      { asset-id: asset-id }
      (merge record { 
        asset-name: name, 
        mass-value: mass, 
        source-location: source, 
        description-text: description, 
        category-list: categories 
      })
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ASSET REMOVAL
;; ========================================
(define-public (remove-asset (asset-id uint))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)

    (map-delete vault-registry { asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================
(define-public (relocate-asset-ownership (asset-id uint) (new-owner principal))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_SECURITY_VIOLATION)
    (asserts! (verify-valid-principal new-owner) ERR_INVALID_OWNER)

    (map-set vault-registry
      { asset-id: asset-id }
      (merge record { owner-address: new-owner })
    )

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - PERMISSION GRANTING
;; ========================================
(define-public (authorize-viewer-access (asset-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_SECURITY_VIOLATION)

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - PERMISSION REVOCATION
;; ========================================
(define-public (deauthorize-viewer-access (asset-id uint) (viewer principal))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (access-record (unwrap! (map-get? permission-registry { asset-id: asset-id, viewer-address: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_SECURITY_VIOLATION)

    (map-delete permission-registry { asset-id: asset-id, viewer-address: viewer })
    (if (verify-preference-exists asset-id viewer)
      (map-delete preference-tracker { viewer-address: viewer, asset-id: asset-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - BULK PERMISSION RESET
;; ========================================
(define-public (reset-all-viewer-permissions (asset-id uint))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership asset-id tx-sender) ERR_UNAUTHORIZED)

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - PREFERENCE ADDITION
;; ========================================
(define-public (append-to-preference-list (asset-id uint))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-view-permission asset-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (not (verify-preference-exists asset-id tx-sender)) ERR_WISHLIST_DUPLICATE)

    (map-insert preference-tracker
      { viewer-address: tx-sender, asset-id: asset-id }
      {
        added-at-height: block-height,
        updated-at-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - PREFERENCE REMOVAL
;; ========================================
(define-public (detach-from-preference-list (asset-id uint))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-preference-exists asset-id tx-sender) ERR_WISHLIST_NOT_FOUND)

    (map-delete preference-tracker { viewer-address: tx-sender, asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - SECURITY VERIFICATION
;; ========================================
(define-public (execute-multilayer-validation (asset-id uint) (code uint) (op-type (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (access-record (unwrap! (map-get? permission-registry { asset-id: asset-id, viewer-address: tx-sender }) ERR_VIEW_DENIED))
      (hash-value (+ asset-id block-height (get mass-value record)))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-view-permission asset-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len op-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len op-type) u33) ERR_INVALID_NAME)
    (asserts! (> code u0) ERR_SECURITY_VIOLATION)

    (asserts! (is-eq (mod hash-value u1000) (mod code u1000)) ERR_SECURITY_VIOLATION)

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: tx-sender }
      (merge access-record { granted-at-height: block-height })
    )

    (ok hash-value)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - AUDIT TRAIL
;; ========================================
(define-public (generate-audit-record (asset-id uint) (category (string-ascii 32)) (details (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-view-permission asset-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len category) u0) ERR_INVALID_NAME)
    (asserts! (< (len category) u33) ERR_INVALID_NAME)
    (asserts! (> (len details) u0) ERR_INVALID_NAME)
    (asserts! (< (len details) u97) ERR_INVALID_NAME)

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )

    (ok block-height)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - INTEGRITY CHECK
;; ========================================
(define-public (validate-asset-integrity (asset-id uint))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
      (owner-access (map-get? permission-registry { asset-id: asset-id, viewer-address: (get owner-address record) }))
    )
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-ownership asset-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-access) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get asset-name record)) u0) (< (len (get asset-name record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value record) u0) (< (get mass-value record) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get source-location record)) u0) (< (len (get source-location record)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get description-text record)) u0) (< (len (get description-text record)) u129)) ERR_INVALID_NAME)
    (asserts! (validate-category-list (get category-list record)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - EMERGENCY OVERRIDE
;; ========================================
(define-public (force-ownership-relocation (asset-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? vault-registry { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_ADMINISTRATOR) ERR_UNAUTHORIZED)
    (asserts! (verify-asset-existence asset-id) ERR_ASSET_NOT_FOUND)
    (asserts! (verify-valid-principal new-owner) ERR_INVALID_OWNER)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-address record))) ERR_SECURITY_VIOLATION)

    (map-set vault-registry
      { asset-id: asset-id }
      (merge record { owner-address: new-owner })
    )

    (map-set permission-registry
      { asset-id: asset-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: CONTRACT_ADMINISTRATOR,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

