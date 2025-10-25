;; sasteroid-piece-vault

;; Contract deployer with elevated privileges
(define-constant CONTRACT_OWNER tx-sender)

;; ========================================
;; TRACKING COUNTERS
;; ========================================

(define-data-var total-cataloged-items uint u0)

;; ========================================
;; DATA MAPS AND STORAGE
;; ========================================

(define-map cosmic-artifacts
  { artifact-id: uint }
  {
    name-label: (string-ascii 64),
    current-custodian: principal,
    mass-grams: uint,
    block-cataloged: uint,
    source-location: (string-ascii 32),
    description-text: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; ERROR CODES AND OPERATION RESPONSES
;; ========================================

(define-constant ERR_RECORD_MISSING (err u401))
(define-constant ERR_RECORD_EXISTS (err u402))
(define-constant ERR_INVALID_ID (err u403))
(define-constant ERR_MASS_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_INVALID_SOURCE (err u406))
(define-constant ERR_FORBIDDEN (err u407))
(define-constant ERR_VIEW_DENIED (err u408))
(define-constant ERR_TOKEN_INVALID (err u409))
(define-constant ERR_PRINCIPAL_INVALID (err u410))
(define-constant ERR_TRACKING_EXISTS (err u411))
(define-constant ERR_TRACKING_MISSING (err u412))


(define-map custodian-tracking
  { tracker-principal: principal, tracked-artifact: uint }
  {
    tracking-started: uint,
    tracking-updated: uint
  }
)

(define-map access-permissions
  { artifact-id: uint, viewer-principal: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

(define-read-only (check-tracking-status (artifact-id uint))
  (ok (is-tracked-by-user artifact-id tx-sender))
)

(define-read-only (check-access-permission (artifact-id uint) (viewer principal))
  (ok (has-view-access artifact-id viewer))
)

;; ========================================
;; INTERNAL VALIDATION HELPERS
;; ========================================

(define-private (artifact-is-registered (artifact-id uint))
  (is-some (map-get? cosmic-artifacts { artifact-id: artifact-id }))
)

(define-private (is-custodian-of (artifact-id uint) (principal-address principal))
  (match (map-get? cosmic-artifacts { artifact-id: artifact-id })
    artifact-data (is-eq (get current-custodian artifact-data) principal-address)
    false
  )
)

(define-private (is-valid-principal (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

(define-private (has-view-access (artifact-id uint) (viewer principal))
  (match (map-get? access-permissions { artifact-id: artifact-id, viewer-principal: viewer })
    permission-data (get can-view permission-data)
    false
  )
)

(define-private (is-tracked-by-user (artifact-id uint) (tracker principal))
  (is-some (map-get? custodian-tracking { tracker-principal: tracker, tracked-artifact: artifact-id }))
)

(define-private (get-artifact-mass (artifact-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? cosmic-artifacts { artifact-id: artifact-id })
    )
  )
)

;; ========================================
;; LABEL VALIDATION SYSTEM
;; ========================================

(define-private (is-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

(define-private (are-labels-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-label-valid labels)) (len labels))
  )
)

;; ========================================
;; ARTIFACT CATALOG OPERATIONS
;; ========================================

(define-public (catalog-new-artifact (name (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                                     (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get total-cataloged-items) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_ID)
    (asserts! (< (len name) u65) ERR_INVALID_ID)
    (asserts! (> mass u0) ERR_MASS_INVALID)
    (asserts! (< mass u1000000000) ERR_MASS_INVALID)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_ID)
    (asserts! (< (len description) u129) ERR_INVALID_ID)
    (asserts! (are-labels-valid labels) ERR_INVALID_ID)

    (map-insert cosmic-artifacts
      { artifact-id: new-id }
      {
        name-label: name,
        current-custodian: tx-sender,
        mass-grams: mass,
        block-cataloged: block-height,
        source-location: source,
        description-text: description,
        classification-labels: labels
      }
    )

    (map-insert access-permissions
      { artifact-id: new-id, viewer-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set total-cataloged-items new-id)
    (ok new-id)
  )
)

(define-public (update-artifact-details (artifact-id uint) (new-name (string-ascii 64)) (new-mass uint) 
                                        (new-source (string-ascii 32)) (new-description (string-ascii 128)) 
                                        (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get current-custodian artifact-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-name) u0) ERR_INVALID_ID)
    (asserts! (< (len new-name) u65) ERR_INVALID_ID)
    (asserts! (> new-mass u0) ERR_MASS_INVALID)
    (asserts! (< new-mass u1000000000) ERR_MASS_INVALID)
    (asserts! (> (len new-source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len new-source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len new-description) u0) ERR_INVALID_ID)
    (asserts! (< (len new-description) u129) ERR_INVALID_ID)
    (asserts! (are-labels-valid new-labels) ERR_INVALID_ID)

    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { 
        name-label: new-name, 
        mass-grams: new-mass, 
        source-location: new-source, 
        description-text: new-description, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

(define-public (delete-artifact-record (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get current-custodian artifact-data) tx-sender) ERR_UNAUTHORIZED)

    (map-delete cosmic-artifacts { artifact-id: artifact-id })
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER FUNCTIONS
;; ========================================

(define-public (transfer-custodianship (artifact-id uint) (new-custodian principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian-of artifact-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (is-valid-principal new-custodian) ERR_PRINCIPAL_INVALID)

    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { current-custodian: new-custodian })
    )

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: new-custodian }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (emergency-custodian-override (artifact-id uint) (override-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-valid-principal override-custodian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len reason) u0) ERR_INVALID_ID)
    (asserts! (< (len reason) u65) ERR_INVALID_ID)
    (asserts! (not (is-eq override-custodian (get current-custodian artifact-data))) ERR_TOKEN_INVALID)

    (map-set cosmic-artifacts
      { artifact-id: artifact-id }
      (merge artifact-data { current-custodian: override-custodian })
    )

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: override-custodian }
      {
        can-view: true,
        granted-by: CONTRACT_OWNER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; TRACKING LIST MANAGEMENT
;; ========================================

(define-public (add-to-tracking-list (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (has-view-access artifact-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (not (is-tracked-by-user artifact-id tx-sender)) ERR_TRACKING_EXISTS)

    (map-insert custodian-tracking
      { tracker-principal: tx-sender, tracked-artifact: artifact-id }
      {
        tracking-started: block-height,
        tracking-updated: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-tracking-list (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-tracked-by-user artifact-id tx-sender) ERR_TRACKING_MISSING)

    (map-delete custodian-tracking { tracker-principal: tx-sender, tracked-artifact: artifact-id })
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION CONTROLS
;; ========================================

(define-public (grant-view-permission (artifact-id uint) (viewer principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian-of artifact-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_TOKEN_INVALID)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-permission (artifact-id uint) (viewer principal))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { artifact-id: artifact-id, viewer-principal: viewer }) ERR_UNAUTHORIZED))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian-of artifact-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_TOKEN_INVALID)

    (map-delete access-permissions { artifact-id: artifact-id, viewer-principal: viewer })

    (if (is-tracked-by-user artifact-id viewer)
      (map-delete custodian-tracking { tracker-principal: viewer, tracked-artifact: artifact-id })
      true
    )
    (ok true)
  )
)

(define-public (revoke-all-permissions (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian-of artifact-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: tx-sender }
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
;; SECURITY VERIFICATION OPERATIONS
;; ========================================

(define-public (perform-security-check (artifact-id uint) (verification-code uint) (operation-name (string-ascii 32)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { artifact-id: artifact-id, viewer-principal: tx-sender }) ERR_VIEW_DENIED))
      (computed-hash (+ artifact-id block-height (get mass-grams artifact-data)))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (has-view-access artifact-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len operation-name) u0) ERR_INVALID_ID)
    (asserts! (< (len operation-name) u33) ERR_INVALID_ID)
    (asserts! (> verification-code u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_TOKEN_INVALID)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (log-access-event (artifact-id uint) (event-type (string-ascii 32)) (event-notes (string-ascii 96)))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (has-view-access artifact-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len event-type) u0) ERR_INVALID_ID)
    (asserts! (< (len event-type) u33) ERR_INVALID_ID)
    (asserts! (> (len event-notes) u0) ERR_INVALID_ID)
    (asserts! (< (len event-notes) u97) ERR_INVALID_ID)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer-principal: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (verify-artifact-consistency (artifact-id uint))
  (let
    (
      (artifact-data (unwrap! (map-get? cosmic-artifacts { artifact-id: artifact-id }) ERR_RECORD_MISSING))
      (custodian-permission (map-get? access-permissions { artifact-id: artifact-id, viewer-principal: (get current-custodian artifact-data) }))
    )
    (asserts! (artifact-is-registered artifact-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian-of artifact-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some custodian-permission) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get name-label artifact-data)) u0) (< (len (get name-label artifact-data)) u65)) ERR_INVALID_ID)
    (asserts! (and (> (get mass-grams artifact-data) u0) (< (get mass-grams artifact-data) u1000000000)) ERR_MASS_INVALID)
    (asserts! (and (> (len (get source-location artifact-data)) u0) (< (len (get source-location artifact-data)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get description-text artifact-data)) u0) (< (len (get description-text artifact-data)) u129)) ERR_INVALID_ID)
    (asserts! (are-labels-valid (get classification-labels artifact-data)) ERR_INVALID_ID)

    (ok true)
  )
)

