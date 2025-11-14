;; bequest-management-framework - Focuses on the transfer and inheritance aspect

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================
(define-constant ERR_ENTRY_NOT_FOUND (err u301))
(define-constant ERR_ENTRY_DUPLICATE (err u302))
(define-constant ERR_TITLE_FORMAT (err u303))
(define-constant ERR_VALUE_BOUNDS (err u304))
(define-constant ERR_NOT_AUTHORIZED (err u305))
(define-constant ERR_REGION_FORMAT (err u306))
(define-constant ERR_SERVICE_UNAVAILABLE (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_VERIFICATION_FAILED (err u309))
(define-constant ERR_PRINCIPAL_FORMAT (err u310))
(define-constant ERR_MARKER_DUPLICATE (err u311))
(define-constant ERR_MARKER_NOT_FOUND (err u312))

;; ========================================
;; DATA MAPS
;; ========================================

;; Primary registry for documentation entries
(define-map documentation-registry
  { entry-id: uint }
  {
    title-text: (string-ascii 64),
    owner-principal: principal,
    numeric-indicator: uint,
    registration-height: uint,
    region-identifier: (string-ascii 32),
    supplementary-info: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Access control registry
(define-map access-control-list
  { entry-id: uint, accessor: principal }
  { 
    access-granted: bool,
    authorized-by: principal,
    authorization-height: uint
  }
)

;; User preference markers
(define-map user-markers
  { user-principal: principal, entry-id: uint }
  {
    marker-height: uint,
    last-modified: uint
  }
)


;; ========================================
;; ADMINISTRATIVE CONSTANTS
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; STATE VARIABLES
;; ========================================
(define-data-var entry-counter uint u0)

;; ========================================
;; PUBLIC CHRONICLE FUNCTIONS
;; ========================================

;; Register new documentation entry
(define-public (register-documentation-entry (title (string-ascii 64)) (indicator uint) (region (string-ascii 32)) 
                                       (info (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-entry-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len title) u65) ERR_TITLE_FORMAT)
    (asserts! (validate-numeric-bounds indicator) ERR_VALUE_BOUNDS)
    (asserts! (> (len region) u0) ERR_REGION_FORMAT)
    (asserts! (< (len region) u33) ERR_REGION_FORMAT)
    (asserts! (> (len info) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len info) u129) ERR_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_TITLE_FORMAT)

    (map-insert documentation-registry
      { entry-id: next-entry-id }
      {
        title-text: title,
        owner-principal: tx-sender,
        numeric-indicator: indicator,
        registration-height: block-height,
        region-identifier: region,
        supplementary-info: info,
        tag-collection: tags
      }
    )

    (map-insert access-control-list
      { entry-id: next-entry-id, accessor: tx-sender }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (var-set entry-counter next-entry-id)
    (ok next-entry-id)
  )
)

;; ========================================
;; RECORD MODIFICATION FUNCTIONS
;; ========================================

;; Modify existing documentation entry
(define-public (modify-documentation-entry (entry-num uint) (title (string-ascii 64)) (indicator uint) 
                                       (region (string-ascii 32)) (info (string-ascii 128)) 
                                       (tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get owner-principal existing-entry) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len title) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len title) u65) ERR_TITLE_FORMAT)
    (asserts! (validate-numeric-bounds indicator) ERR_VALUE_BOUNDS)
    (asserts! (> (len region) u0) ERR_REGION_FORMAT)
    (asserts! (< (len region) u33) ERR_REGION_FORMAT)
    (asserts! (> (len info) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len info) u129) ERR_TITLE_FORMAT)
    (asserts! (validate-tag-collection tags) ERR_TITLE_FORMAT)

    (map-set documentation-registry
      { entry-id: entry-num }
      (merge existing-entry { 
        title-text: title, 
        numeric-indicator: indicator, 
        region-identifier: region, 
        supplementary-info: info, 
        tag-collection: tags 
      })
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER FUNCTIONS
;; ========================================

;; Transfer ownership to different principal
(define-public (transfer-ownership-rights (entry-num uint) (new-owner principal))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-ownership entry-num tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_VERIFICATION_FAILED)
    (asserts! (validate-principal-format new-owner) ERR_PRINCIPAL_FORMAT)

    (map-set documentation-registry
      { entry-id: entry-num }
      (merge existing-entry { owner-principal: new-owner })
    )

    (map-set access-control-list
      { entry-id: entry-num, accessor: new-owner }
      {
        access-granted: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Administrative override for ownership
(define-public (execute-admin-override (entry-num uint) (new-owner principal) (reason (string-ascii 64)))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_NOT_AUTHORIZED)
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (validate-principal-format new-owner) ERR_PRINCIPAL_FORMAT)
    (asserts! (> (len reason) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len reason) u65) ERR_TITLE_FORMAT)
    (asserts! (not (is-eq new-owner (get owner-principal existing-entry))) ERR_VERIFICATION_FAILED)

    (map-set documentation-registry
      { entry-id: entry-num }
      (merge existing-entry { owner-principal: new-owner })
    )

    (map-set access-control-list
      { entry-id: entry-num, accessor: new-owner }
      {
        access-granted: true,
        authorized-by: CONTRACT_DEPLOYER,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)


;; ========================================
;; PRIVATE VALIDATION HELPERS
;; ========================================

;; Validate numeric indicator within bounds
(define-private (validate-numeric-bounds (num uint))
  (and (> num u0) (< num u1000000000))
)

;; Check entry existence
(define-private (entry-registered (entry-num uint))
  (is-some (map-get? documentation-registry { entry-id: entry-num }))
)

;; Verify ownership rights
(define-private (verify-ownership (entry-num uint) (caller-principal principal))
  (match (map-get? documentation-registry { entry-id: entry-num })
    entry-data (is-eq (get owner-principal entry-data) caller-principal)
    false
  )
)

;; Validate principal address format
(define-private (validate-principal-format (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check accessor permissions
(define-private (check-access-rights (entry-num uint) (accessor-principal principal))
  (match (map-get? access-control-list { entry-id: entry-num, accessor: accessor-principal })
    access-data (get access-granted access-data)
    false
  )
)

;; Verify marker existence
(define-private (marker-exists (entry-num uint) (user-principal principal))
  (is-some (map-get? user-markers { user-principal: user-principal, entry-id: entry-num }))
)

;; Extract numeric value from entry
(define-private (extract-numeric-value (entry-num uint))
  (default-to u0 
    (get numeric-indicator 
      (map-get? documentation-registry { entry-id: entry-num })
    )
  )
)

;; ========================================
;; TAG VALIDATION
;; ========================================

;; Validate individual tag format
(define-private (validate-single-tag (tag-item (string-ascii 32)))
  (and 
    (> (len tag-item) u0)
    (< (len tag-item) u33)
  )
)

;; Validate complete tag collection
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; ========================================
;; ACCESS PERMISSION FUNCTIONS
;; ========================================

;; Authorize access for principal
(define-public (authorize-access-rights (entry-num uint) (accessor principal))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-ownership entry-num tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_VERIFICATION_FAILED)

    (map-set access-control-list
      { entry-id: entry-num, accessor: accessor }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke access from principal
(define-public (revoke-access-rights (entry-num uint) (accessor principal))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
      (access-data (unwrap! (map-get? access-control-list { entry-id: entry-num, accessor: accessor }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-ownership entry-num tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_VERIFICATION_FAILED)

    (map-delete access-control-list { entry-id: entry-num, accessor: accessor })

    (if (marker-exists entry-num accessor)
      (map-delete user-markers { user-principal: accessor, entry-id: entry-num })
      true
    )
    (ok true)
  )
)

;; ========================================
;; MARKER MANAGEMENT FUNCTIONS
;; ========================================

;; Create user marker for entry
(define-public (create-user-marker (entry-num uint))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-rights entry-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (marker-exists entry-num tx-sender)) ERR_MARKER_DUPLICATE)

    (map-insert user-markers
      { user-principal: tx-sender, entry-id: entry-num }
      {
        marker-height: block-height,
        last-modified: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION FUNCTIONS
;; ========================================

;; Execute secure verification protocol
(define-public (execute-verification-protocol (entry-num uint) (verification-token uint) (operation-type (string-ascii 32)))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
      (access-data (unwrap! (map-get? access-control-list { entry-id: entry-num, accessor: tx-sender }) ERR_ACCESS_DENIED))
      (computed-hash (+ entry-num block-height (get numeric-indicator existing-entry)))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-rights entry-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation-type) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len operation-type) u33) ERR_TITLE_FORMAT)
    (asserts! (> verification-token u0) ERR_VERIFICATION_FAILED)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-token u1000)) ERR_VERIFICATION_FAILED)

    (map-set access-control-list
      { entry-id: entry-num, accessor: tx-sender }
      (merge access-data { authorization-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Record audit trail information
(define-public (record-audit-information (entry-num uint) (action-type (string-ascii 32)) (audit-metadata (string-ascii 96)))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (check-access-rights entry-num tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len action-type) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len action-type) u33) ERR_TITLE_FORMAT)
    (asserts! (> (len audit-metadata) u0) ERR_TITLE_FORMAT)
    (asserts! (< (len audit-metadata) u97) ERR_TITLE_FORMAT)

    (map-set access-control-list
      { entry-id: entry-num, accessor: tx-sender }
      { 
        access-granted: true,
        authorized-by: tx-sender,
        authorization-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Perform integrity validation check
(define-public (perform-integrity-check (entry-num uint))
  (let
    (
      (existing-entry (unwrap! (map-get? documentation-registry { entry-id: entry-num }) ERR_ENTRY_NOT_FOUND))
      (owner-access (map-get? access-control-list { entry-id: entry-num, accessor: (get owner-principal existing-entry) }))
    )
    (asserts! (entry-registered entry-num) ERR_ENTRY_NOT_FOUND)
    (asserts! (verify-ownership entry-num tx-sender) ERR_NOT_AUTHORIZED)

    (asserts! (is-some owner-access) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get title-text existing-entry)) u0) (< (len (get title-text existing-entry)) u65)) ERR_TITLE_FORMAT)
    (asserts! (validate-numeric-bounds (get numeric-indicator existing-entry)) ERR_VALUE_BOUNDS)
    (asserts! (and (> (len (get region-identifier existing-entry)) u0) (< (len (get region-identifier existing-entry)) u33)) ERR_REGION_FORMAT)
    (asserts! (and (> (len (get supplementary-info existing-entry)) u0) (< (len (get supplementary-info existing-entry)) u129)) ERR_TITLE_FORMAT)
    (asserts! (validate-tag-collection (get tag-collection existing-entry)) ERR_TITLE_FORMAT)

    (ok true)
  )
)

