;; continuum-asset-framework - Space-time property system

;; ========================================
;; SYSTEM AUTHORITY
;; ========================================
(define-constant SYSTEM_AUTHORITY tx-sender)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_ASSET_MISSING (err u401))
(define-constant ERR_ASSET_DUPLICATE (err u402)) 
(define-constant ERR_INVALID_LABEL (err u403))
(define-constant ERR_CAPACITY_BOUNDS (err u404))
(define-constant ERR_PERMISSION_DENIED (err u405))
(define-constant ERR_INVALID_ZONE (err u406))
(define-constant ERR_RESTRICTED_ACTION (err u407))
(define-constant ERR_NO_ACCESS (err u408))
(define-constant ERR_BAD_CREDENTIALS (err u409))
(define-constant ERR_PRINCIPAL_INVALID (err u410))
(define-constant ERR_MONITORING_ACTIVE (err u411))
(define-constant ERR_NO_MONITORING (err u412))

;; ========================================
;; STATE TRACKING VARIABLES
;; ========================================
(define-data-var asset-sequence-tracker uint u0)

;; ========================================
;; CORE DATA MAPS
;; ========================================

(define-map temporal-asset-ledger
  { asset-id: uint }
  {
    label: (string-ascii 64),
    custodian: principal,
    capacity: uint,
    timestamp-created: uint,
    zone-classification: (string-ascii 32),
    specification-data: (string-ascii 128),
    descriptive-tokens: (list 10 (string-ascii 32))
  }
)

(define-map custodian-monitor-registry
  { custodian: principal, asset-id: uint }
  {
    monitor-start: uint,
    monitor-update: uint
  }
)

(define-map permission-control-map
  { asset-id: uint, requester: principal }
  { 
    permission-status: bool,
    granted-by: principal,
    granted-at: uint
  }
)

;; ========================================
;; VERIFICATION HELPERS
;; ========================================

(define-private (does-asset-exist (asset-id uint))
  (is-some (map-get? temporal-asset-ledger { asset-id: asset-id }))
)

(define-private (is-authorized-custodian (asset-id uint) (addr principal))
  (match (map-get? temporal-asset-ledger { asset-id: asset-id })
    record (is-eq (get custodian record) addr)
    false
  )
)

(define-private (is-valid-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

(define-private (has-permission-granted (asset-id uint) (requester principal))
  (match (map-get? permission-control-map { asset-id: asset-id, requester: requester })
    perm-record (get permission-status perm-record)
    false
  )
)

(define-private (is-being-monitored (asset-id uint) (custodian principal))
  (is-some (map-get? custodian-monitor-registry { custodian: custodian, asset-id: asset-id }))
)

;; ========================================
;; TOKEN VALIDATION ROUTINES
;; ========================================

(define-private (check-single-token (token (string-ascii 32)))
  (and 
    (> (len token) u0)
    (< (len token) u33)
  )
)

(define-private (check-all-tokens (tokens (list 10 (string-ascii 32))))
  (and
    (> (len tokens) u0)
    (<= (len tokens) u10)
    (is-eq (len (filter check-single-token tokens)) (len tokens))
  )
)

;; ========================================
;; ASSET REGISTRATION OPERATIONS
;; ========================================

(define-public (create-temporal-asset (label (string-ascii 64)) (capacity uint) (zone-classification (string-ascii 32)) 
                                      (specification-data (string-ascii 128)) (descriptive-tokens (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get asset-sequence-tracker) u1))
    )
    (asserts! (> (len label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len label) u65) ERR_INVALID_LABEL)
    (asserts! (> capacity u0) ERR_CAPACITY_BOUNDS)
    (asserts! (< capacity u1000000000) ERR_CAPACITY_BOUNDS)
    (asserts! (> (len zone-classification) u0) ERR_INVALID_ZONE)
    (asserts! (< (len zone-classification) u33) ERR_INVALID_ZONE)
    (asserts! (> (len specification-data) u0) ERR_INVALID_LABEL)
    (asserts! (< (len specification-data) u129) ERR_INVALID_LABEL)
    (asserts! (check-all-tokens descriptive-tokens) ERR_INVALID_LABEL)

    (map-insert temporal-asset-ledger
      { asset-id: next-asset-id }
      {
        label: label,
        custodian: tx-sender,
        capacity: capacity,
        timestamp-created: block-height,
        zone-classification: zone-classification,
        specification-data: specification-data,
        descriptive-tokens: descriptive-tokens
      }
    )

    (map-insert permission-control-map
      { asset-id: next-asset-id, requester: tx-sender }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (var-set asset-sequence-tracker next-asset-id)
    (ok next-asset-id)
  )
)

;; ========================================
;; MONITORING SYSTEM FUNCTIONS
;; ========================================

(define-public (enable-asset-monitoring (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (has-permission-granted asset-id tx-sender) ERR_NO_ACCESS)
    (asserts! (not (is-being-monitored asset-id tx-sender)) ERR_MONITORING_ACTIVE)

    (map-insert custodian-monitor-registry
      { custodian: tx-sender, asset-id: asset-id }
      {
        monitor-start: block-height,
        monitor-update: block-height
      }
    )
    (ok true)
  )
)

(define-public (disable-asset-monitoring (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-being-monitored asset-id tx-sender) ERR_NO_MONITORING)

    (map-delete custodian-monitor-registry { custodian: tx-sender, asset-id: asset-id })
    (ok true)
  )
)

(define-read-only (check-monitor-state (asset-id uint))
  (ok (is-being-monitored asset-id tx-sender))
)

;; ========================================
;; PERMISSION CONTROL OPERATIONS
;; ========================================

(define-public (grant-access-permission (asset-id uint) (requester principal))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-authorized-custodian asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq requester tx-sender)) ERR_BAD_CREDENTIALS)

    (map-set permission-control-map
      { asset-id: asset-id, requester: requester }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-access-permission (asset-id uint) (requester principal))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (perm-record (unwrap! (map-get? permission-control-map { asset-id: asset-id, requester: requester }) ERR_PERMISSION_DENIED))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-authorized-custodian asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq requester tx-sender)) ERR_BAD_CREDENTIALS)

    (map-delete permission-control-map { asset-id: asset-id, requester: requester })
    (if (is-being-monitored asset-id requester)
      (map-delete custodian-monitor-registry { custodian: requester, asset-id: asset-id })
      true
    )
    (ok true)
  )
)

(define-read-only (check-permission-state (asset-id uint) (requester principal))
  (ok (has-permission-granted asset-id requester))
)

;; ========================================
;; ASSET MODIFICATION HANDLERS
;; ========================================

(define-public (reassign-asset-custodian (asset-id uint) (new-custodian principal))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-authorized-custodian asset-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (is-valid-address new-custodian) ERR_PRINCIPAL_INVALID)

    (map-set temporal-asset-ledger
      { asset-id: asset-id }
      (merge asset-record { custodian: new-custodian })
    )

    (map-set permission-control-map
      { asset-id: asset-id, requester: new-custodian }
      {
        permission-status: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (modify-asset-details (asset-id uint) (new-label (string-ascii 64)) (new-capacity uint) 
                                           (new-zone-classification (string-ascii 32)) (new-specification-data (string-ascii 128)) 
                                           (new-descriptive-tokens (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-eq (get custodian asset-record) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len new-label) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-label) u65) ERR_INVALID_LABEL)
    (asserts! (> new-capacity u0) ERR_CAPACITY_BOUNDS)
    (asserts! (< new-capacity u1000000000) ERR_CAPACITY_BOUNDS)
    (asserts! (> (len new-zone-classification) u0) ERR_INVALID_ZONE)
    (asserts! (< (len new-zone-classification) u33) ERR_INVALID_ZONE)
    (asserts! (> (len new-specification-data) u0) ERR_INVALID_LABEL)
    (asserts! (< (len new-specification-data) u129) ERR_INVALID_LABEL)
    (asserts! (check-all-tokens new-descriptive-tokens) ERR_INVALID_LABEL)

    (map-set temporal-asset-ledger
      { asset-id: asset-id }
      (merge asset-record { 
        label: new-label, 
        capacity: new-capacity, 
        zone-classification: new-zone-classification, 
        specification-data: new-specification-data, 
        descriptive-tokens: new-descriptive-tokens 
      })
    )
    (ok true)
  )
)

(define-public (remove-asset-from-ledger (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-eq (get custodian asset-record) tx-sender) ERR_PERMISSION_DENIED)

    (map-delete temporal-asset-ledger { asset-id: asset-id })
    (ok true)
  )
)

;; ========================================
;; ENHANCED SECURITY PROCEDURES
;; ========================================

(define-public (verify-layered-authentication (asset-id uint) (auth-code uint) (operation-category (string-ascii 32)))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (perm-record (unwrap! (map-get? permission-control-map { asset-id: asset-id, requester: tx-sender }) ERR_NO_ACCESS))
      (computed-hash (+ asset-id block-height (get capacity asset-record)))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (has-permission-granted asset-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len operation-category) u0) ERR_INVALID_LABEL)
    (asserts! (< (len operation-category) u33) ERR_INVALID_LABEL)
    (asserts! (> auth-code u0) ERR_BAD_CREDENTIALS)

    (asserts! (is-eq (mod computed-hash u1000) (mod auth-code u1000)) ERR_BAD_CREDENTIALS)

    (map-set permission-control-map
      { asset-id: asset-id, requester: tx-sender }
      (merge perm-record { granted-at: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (generate-audit-record (asset-id uint) (access-category (string-ascii 32)) (audit-documentation (string-ascii 96)))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (has-permission-granted asset-id tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len access-category) u0) ERR_INVALID_LABEL)
    (asserts! (< (len access-category) u33) ERR_INVALID_LABEL)
    (asserts! (> (len audit-documentation) u0) ERR_INVALID_LABEL)
    (asserts! (< (len audit-documentation) u97) ERR_INVALID_LABEL)

    (map-set permission-control-map
      { asset-id: asset-id, requester: tx-sender }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (perform-integrity-verification (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
      (custodian-permission (map-get? permission-control-map { asset-id: asset-id, requester: (get custodian asset-record) }))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-authorized-custodian asset-id tx-sender) ERR_PERMISSION_DENIED)

    (asserts! (is-some custodian-permission) ERR_NO_ACCESS)
    (asserts! (and (> (len (get label asset-record)) u0) (< (len (get label asset-record)) u65)) ERR_INVALID_LABEL)
    (asserts! (and (> (get capacity asset-record) u0) (< (get capacity asset-record) u1000000000)) ERR_CAPACITY_BOUNDS)
    (asserts! (and (> (len (get zone-classification asset-record)) u0) (< (len (get zone-classification asset-record)) u33)) ERR_INVALID_ZONE)
    (asserts! (and (> (len (get specification-data asset-record)) u0) (< (len (get specification-data asset-record)) u129)) ERR_INVALID_LABEL)
    (asserts! (check-all-tokens (get descriptive-tokens asset-record)) ERR_INVALID_LABEL)

    (ok true)
  )
)

(define-public (execute-emergency-transfer (asset-id uint) (new-custodian principal) (emergency-justification (string-ascii 64)))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (is-eq tx-sender SYSTEM_AUTHORITY) ERR_PERMISSION_DENIED)
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-valid-address new-custodian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len emergency-justification) u0) ERR_INVALID_LABEL)
    (asserts! (< (len emergency-justification) u65) ERR_INVALID_LABEL)
    (asserts! (not (is-eq new-custodian (get custodian asset-record))) ERR_BAD_CREDENTIALS)

    (map-set temporal-asset-ledger
      { asset-id: asset-id }
      (merge asset-record { custodian: new-custodian })
    )

    (map-set permission-control-map
      { asset-id: asset-id, requester: new-custodian }
      {
        permission-status: true,
        granted-by: SYSTEM_AUTHORITY,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (purge-all-permissions (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? temporal-asset-ledger { asset-id: asset-id }) ERR_ASSET_MISSING))
    )
    (asserts! (does-asset-exist asset-id) ERR_ASSET_MISSING)
    (asserts! (is-authorized-custodian asset-id tx-sender) ERR_PERMISSION_DENIED)

    (map-set permission-control-map
      { asset-id: asset-id, requester: tx-sender }
      { 
        permission-status: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)


