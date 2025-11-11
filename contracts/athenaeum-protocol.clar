;; athenaeum-protocol
;; ========================================
;; CONSTANTS: ERROR RESPONSES
;; ========================================

(define-constant ERR_ADDRESS_CORRUPTED (err u410))
(define-constant ERR_DUPLICATE_RECORD (err u402))
(define-constant ERR_IDENTIFIER_MALFORMED (err u403))
(define-constant ERR_ITEM_ABSENT (err u401))
(define-constant ERR_OPERATION_FORBIDDEN (err u407))
(define-constant ERR_SOURCE_DATA_INVALID (err u406))
(define-constant ERR_TOKEN_INVALID (err u409))
(define-constant ERR_TRACKING_COLLISION (err u411))
(define-constant ERR_TRACKING_MISSING (err u412))
(define-constant ERR_UNAUTHORIZED_ACTION (err u405))
(define-constant ERR_VIEW_RESTRICTED (err u408))
(define-constant ERR_WEIGHT_BOUNDARY_VIOLATION (err u404))

(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; STATE MANAGEMENT
;; ========================================

(define-data-var total-items-registered uint u0)

;; ========================================
;; DATA STRUCTURES: CORE MAPPINGS
;; ========================================

(define-map access-permissions
  { item-id: uint, viewer: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

(define-map custodian-tracking-list
  { tracker: principal, tracked-item: uint }
  {
    tracking-initiated: uint,
    tracking-updated: uint
  }
)

(define-map orbital-fragments
  { item-id: uint }
  {
    item-name: (string-ascii 64),
    current-custodian: principal,
    mass-grams: uint,
    block-recorded: uint,
    source-location: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)


;; ========================================
;; CORE OPERATIONS: CATALOG ENTRY
;; ========================================

(define-public (register-new-item (name (string-ascii 64)) (weight uint) (origin (string-ascii 32)) 
                                   (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get total-items-registered) u1))
    )
    (asserts! (> (len name) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len name) u65) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> (len description) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len description) u129) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> (len origin) u0) ERR_SOURCE_DATA_INVALID)
    (asserts! (< (len origin) u33) ERR_SOURCE_DATA_INVALID)
    (asserts! (> weight u0) ERR_WEIGHT_BOUNDARY_VIOLATION)
    (asserts! (< weight u1000000000) ERR_WEIGHT_BOUNDARY_VIOLATION)
    (asserts! (verify-label-set labels) ERR_IDENTIFIER_MALFORMED)

    (map-insert orbital-fragments
      { item-id: new-id }
      {
        item-name: name,
        current-custodian: tx-sender,
        mass-grams: weight,
        block-recorded: block-height,
        source-location: origin,
        metadata-description: description,
        classification-labels: labels
      }
    )

    (map-insert access-permissions
      { item-id: new-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set total-items-registered new-id)
    (ok new-id)
  )
)

(define-public (update-item-metadata (item-id uint) (new-name (string-ascii 64)) (new-weight uint) 
                                      (new-origin (string-ascii 32)) (new-description (string-ascii 128)) 
                                      (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get current-custodian item-data) tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len new-name) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len new-name) u65) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> (len new-description) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len new-description) u129) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> (len new-origin) u0) ERR_SOURCE_DATA_INVALID)
    (asserts! (< (len new-origin) u33) ERR_SOURCE_DATA_INVALID)
    (asserts! (> new-weight u0) ERR_WEIGHT_BOUNDARY_VIOLATION)
    (asserts! (< new-weight u1000000000) ERR_WEIGHT_BOUNDARY_VIOLATION)
    (asserts! (verify-label-set new-labels) ERR_IDENTIFIER_MALFORMED)

    (map-set orbital-fragments
      { item-id: item-id }
      (merge item-data { 
        item-name: new-name, 
        mass-grams: new-weight, 
        source-location: new-origin, 
        metadata-description: new-description, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

(define-public (delete-item-record (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get current-custodian item-data) tx-sender) ERR_UNAUTHORIZED_ACTION)

    (map-delete orbital-fragments { item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP MANAGEMENT
;; ========================================

(define-public (transfer-custodianship (item-id uint) (new-custodian principal))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (is-valid-principal new-custodian) ERR_ADDRESS_CORRUPTED)

    (map-set orbital-fragments
      { item-id: item-id }
      (merge item-data { current-custodian: new-custodian })
    )

    (map-set access-permissions
      { item-id: item-id, viewer: new-custodian }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (emergency-custodian-change (item-id uint) (emergency-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED_ACTION)
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-valid-principal emergency-custodian) ERR_ADDRESS_CORRUPTED)
    (asserts! (> (len reason) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len reason) u65) ERR_IDENTIFIER_MALFORMED)
    (asserts! (not (is-eq emergency-custodian (get current-custodian item-data))) ERR_TOKEN_INVALID)

    (map-set orbital-fragments
      { item-id: item-id }
      (merge item-data { current-custodian: emergency-custodian })
    )

    (map-set access-permissions
      { item-id: item-id, viewer: emergency-custodian }
      {
        can-view: true,
        granted-by: CONTRACT_DEPLOYER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; READ-ONLY OPERATIONS
;; ========================================

(define-read-only (check-view-permission (item-id uint) (user principal))
  (ok (has-view-permission item-id user))
)

(define-read-only (get-tracking-status (item-id uint))
  (ok (is-item-tracked item-id tx-sender))
)

;; ========================================
;; VALIDATION HELPERS: LABELS
;; ========================================

(define-private (is-valid-label (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

(define-private (verify-label-set (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-valid-label labels)) (len labels))
  )
)

;; ========================================
;; QUERY HELPERS: INTERNAL
;; ========================================

(define-private (does-item-exist (item-id uint))
  (is-some (map-get? orbital-fragments { item-id: item-id }))
)

(define-private (get-item-weight (item-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? orbital-fragments { item-id: item-id })
    )
  )
)

(define-private (has-view-permission (item-id uint) (user principal))
  (match (map-get? access-permissions { item-id: item-id, viewer: user })
    permission-record (get can-view permission-record)
    false
  )
)

(define-private (is-custodian (item-id uint) (user principal))
  (match (map-get? orbital-fragments { item-id: item-id })
    item-record (is-eq (get current-custodian item-record) user)
    false
  )
)

(define-private (is-item-tracked (item-id uint) (user principal))
  (is-some (map-get? custodian-tracking-list { tracker: user, tracked-item: item-id }))
)

(define-private (is-valid-principal (address principal))
  (not (is-eq address 'ST000000000000000000002AMW42H))
)

;; ========================================
;; PERMISSION LAYER
;; ========================================

(define-public (grant-view-access (item-id uint) (recipient principal))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_TOKEN_INVALID)

    (map-set access-permissions
      { item-id: item-id, viewer: recipient }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-access (item-id uint) (recipient principal))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
      (permission-data (unwrap! (map-get? access-permissions { item-id: item-id, viewer: recipient }) ERR_UNAUTHORIZED_ACTION))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_TOKEN_INVALID)

    (map-delete access-permissions { item-id: item-id, viewer: recipient })

    (if (is-item-tracked item-id recipient)
      (map-delete custodian-tracking-list { tracker: recipient, tracked-item: item-id })
      true
    )
    (ok true)
  )
)

(define-public (purge-all-permissions (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED_ACTION)

    (map-set access-permissions
      { item-id: item-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; TRACKING SUBSYSTEM
;; ========================================

(define-public (add-to-tracking (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-permission item-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (not (is-item-tracked item-id tx-sender)) ERR_TRACKING_COLLISION)

    (map-insert custodian-tracking-list
      { tracker: tx-sender, tracked-item: item-id }
      {
        tracking-initiated: block-height,
        tracking-updated: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-tracking (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-item-tracked item-id tx-sender) ERR_TRACKING_MISSING)

    (map-delete custodian-tracking-list { tracker: tx-sender, tracked-item: item-id })
    (ok true)
  )
)

;; ========================================
;; CRYPTOGRAPHIC VALIDATION
;; ========================================

(define-public (verify-access-credentials (item-id uint) (auth-value uint) (operation-type (string-ascii 32)))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
      (permission-data (unwrap! (map-get? access-permissions { item-id: item-id, viewer: tx-sender }) ERR_VIEW_RESTRICTED))
      (computed-hash (+ item-id block-height (get mass-grams item-data)))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-permission item-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len operation-type) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len operation-type) u33) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> auth-value u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod computed-hash u1000) (mod auth-value u1000)) ERR_TOKEN_INVALID)

    (map-set access-permissions
      { item-id: item-id, viewer: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; ========================================
;; AUDIT MECHANISMS
;; ========================================

(define-public (log-access-event (item-id uint) (event-type (string-ascii 32)) (event-notes (string-ascii 96)))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-permission item-id tx-sender) ERR_VIEW_RESTRICTED)
    (asserts! (> (len event-type) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len event-type) u33) ERR_IDENTIFIER_MALFORMED)
    (asserts! (> (len event-notes) u0) ERR_IDENTIFIER_MALFORMED)
    (asserts! (< (len event-notes) u97) ERR_IDENTIFIER_MALFORMED)

    (map-set access-permissions
      { item-id: item-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (check-item-integrity (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? orbital-fragments { item-id: item-id }) ERR_ITEM_ABSENT))
      (custodian-permission (map-get? access-permissions { item-id: item-id, viewer: (get current-custodian item-data) }))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_ABSENT)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED_ACTION)

    (asserts! (is-some custodian-permission) ERR_VIEW_RESTRICTED)
    (asserts! (and (> (len (get item-name item-data)) u0) (< (len (get item-name item-data)) u65)) ERR_IDENTIFIER_MALFORMED)
    (asserts! (and (> (get mass-grams item-data) u0) (< (get mass-grams item-data) u1000000000)) ERR_WEIGHT_BOUNDARY_VIOLATION)
    (asserts! (and (> (len (get source-location item-data)) u0) (< (len (get source-location item-data)) u33)) ERR_SOURCE_DATA_INVALID)
    (asserts! (and (> (len (get metadata-description item-data)) u0) (< (len (get metadata-description item-data)) u129)) ERR_IDENTIFIER_MALFORMED)
    (asserts! (verify-label-set (get classification-labels item-data)) ERR_IDENTIFIER_MALFORMED)

    (ok true)
  )
)

