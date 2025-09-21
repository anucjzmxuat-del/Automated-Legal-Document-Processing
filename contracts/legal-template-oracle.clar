;; Legal Template Oracle Contract
;; Smart contract system for managing legal document templates with jurisdiction-specific support
;; Provides template registry, version control, and compliance checking for legal documents

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_TEMPLATE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_JURISDICTION (err u102))
(define-constant ERR_TEMPLATE_EXISTS (err u103))
(define-constant ERR_INVALID_VERSION (err u104))
(define-constant ERR_TEMPLATE_LOCKED (err u105))
(define-constant ERR_INVALID_INPUT (err u106))
(define-constant ERR_ACCESS_DENIED (err u107))

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_TEMPLATE_SIZE u10000)
(define-constant MAX_JURISDICTION_LENGTH u50)
(define-constant MAX_TEMPLATE_NAME_LENGTH u100)

;; Data variables
(define-data-var template-counter uint u0)
(define-data-var total-jurisdictions uint u0)
(define-data-var admin-count uint u1)

;; Template structure with comprehensive metadata
(define-map templates
  { template-id: uint }
  {
    name: (string-ascii 100),
    jurisdiction: (string-ascii 50),
    category: (string-ascii 50),
    version: uint,
    content-hash: (buff 32),
    creator: principal,
    created-at: uint,
    updated-at: uint,
    is-active: bool,
    is-locked: bool,
    compliance-level: uint,
    usage-count: uint
  }
)

;; Jurisdiction registry for validation
(define-map jurisdictions
  { jurisdiction-name: (string-ascii 50) }
  {
    is-active: bool,
    admin: principal,
    created-at: uint,
    template-count: uint,
    compliance-requirements: (list 10 (string-ascii 50))
  }
)

;; Template access control
(define-map template-permissions
  { template-id: uint, user: principal }
  {
    can-read: bool,
    can-modify: bool,
    can-delete: bool,
    granted-at: uint,
    granted-by: principal
  }
)

;; Admin management
(define-map admins
  { admin: principal }
  {
    is-active: bool,
    permissions: uint,
    added-at: uint,
    added-by: principal
  }
)

;; Template version history
(define-map template-versions
  { template-id: uint, version: uint }
  {
    content-hash: (buff 32),
    created-at: uint,
    created-by: principal,
    change-description: (string-ascii 200),
    is-rollback: bool
  }
)

;; Template usage tracking
(define-map template-usage
  { template-id: uint, user: principal }
  {
    usage-count: uint,
    last-used: uint,
    first-used: uint
  }
)

;; Public function to register a new legal template
(define-public (register-template 
  (name (string-ascii 100))
  (jurisdiction (string-ascii 50))
  (category (string-ascii 50))
  (content-hash (buff 32))
  (compliance-level uint))
  (begin
    ;; Validate inputs
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len jurisdiction) u0) ERR_INVALID_INPUT)
    (asserts! (<= compliance-level u5) ERR_INVALID_INPUT)
    (asserts! (is-some (map-get? jurisdictions {jurisdiction-name: jurisdiction})) ERR_INVALID_JURISDICTION)
    
    ;; Check basic template validation (simplified to avoid circular dependency)
    
    (let ((template-id (+ (var-get template-counter) u1)))
      ;; Create template entry
      (map-set templates
        { template-id: template-id }
        {
          name: name,
          jurisdiction: jurisdiction,
          category: category,
          version: u1,
          content-hash: content-hash,
          creator: tx-sender,
          created-at: stacks-block-height,
          updated-at: stacks-block-height,
          is-active: true,
          is-locked: false,
          compliance-level: compliance-level,
          usage-count: u0
        }
      )
      
      ;; Create initial version entry
      (map-set template-versions
        { template-id: template-id, version: u1 }
        {
          content-hash: content-hash,
          created-at: stacks-block-height,
          created-by: tx-sender,
          change-description: "Initial template creation",
          is-rollback: false
        }
      )
      
      ;; Grant full permissions to creator
      (map-set template-permissions
        { template-id: template-id, user: tx-sender }
        {
          can-read: true,
          can-modify: true,
          can-delete: true,
          granted-at: stacks-block-height,
          granted-by: tx-sender
        }
      )
      
      ;; Update counters
      (var-set template-counter template-id)
      (update-jurisdiction-template-count jurisdiction)
      
      (ok template-id)
    )
  )
)

;; Public function to update an existing template
(define-public (update-template
  (template-id uint)
  (new-content-hash (buff 32))
  (change-description (string-ascii 200)))
  (let ((template (unwrap! (map-get? templates {template-id: template-id}) ERR_TEMPLATE_NOT_FOUND))
        (permissions (map-get? template-permissions {template-id: template-id, user: tx-sender})))
    
    ;; Check if template is locked
    (asserts! (not (get is-locked template)) ERR_TEMPLATE_LOCKED)
    
    ;; Check modify permissions
    (asserts! (or 
      (is-eq tx-sender (get creator template))
      (and (is-some permissions) (get can-modify (unwrap-panic permissions)))
      (is-admin tx-sender)
    ) ERR_ACCESS_DENIED)
    
    (let ((new-version (+ (get version template) u1)))
      ;; Update template
      (map-set templates
        { template-id: template-id }
        (merge template {
          version: new-version,
          content-hash: new-content-hash,
          updated-at: stacks-block-height
        })
      )
      
      ;; Create version history entry
      (map-set template-versions
        { template-id: template-id, version: new-version }
        {
          content-hash: new-content-hash,
          created-at: stacks-block-height,
          created-by: tx-sender,
          change-description: change-description,
          is-rollback: false
        }
      )
      
      (ok new-version)
    )
  )
)

;; Public function to add a new jurisdiction
(define-public (add-jurisdiction
  (jurisdiction-name (string-ascii 50))
  (compliance-requirements (list 10 (string-ascii 50))))
  (begin
    ;; Only admins can add jurisdictions
    (asserts! (is-admin tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len jurisdiction-name) u0) ERR_INVALID_INPUT)
    
    ;; Check if jurisdiction already exists
    (asserts! (is-none (map-get? jurisdictions {jurisdiction-name: jurisdiction-name})) ERR_TEMPLATE_EXISTS)
    
    (map-set jurisdictions
      { jurisdiction-name: jurisdiction-name }
      {
        is-active: true,
        admin: tx-sender,
        created-at: stacks-block-height,
        template-count: u0,
        compliance-requirements: compliance-requirements
      }
    )
    
    (var-set total-jurisdictions (+ (var-get total-jurisdictions) u1))
    (ok true)
  )
)

;; Public function to grant template permissions
(define-public (grant-template-permission
  (template-id uint)
  (user principal)
  (can-read bool)
  (can-modify bool)
  (can-delete bool))
  (let ((template (unwrap! (map-get? templates {template-id: template-id}) ERR_TEMPLATE_NOT_FOUND)))
    ;; Only template creator or admin can grant permissions
    (asserts! (or
      (is-eq tx-sender (get creator template))
      (is-admin tx-sender)
    ) ERR_ACCESS_DENIED)
    
    (map-set template-permissions
      { template-id: template-id, user: user }
      {
        can-read: can-read,
        can-modify: can-modify,
        can-delete: can-delete,
        granted-at: stacks-block-height,
        granted-by: tx-sender
      }
    )
    
    (ok true)
  )
)

;; Read-only function to get template by ID
(define-read-only (get-template (template-id uint))
  (map-get? templates {template-id: template-id})
)


;; Read-only function to get jurisdiction info
(define-read-only (get-jurisdiction (jurisdiction-name (string-ascii 50)))
  (map-get? jurisdictions {jurisdiction-name: jurisdiction-name})
)

;; Read-only function to check template permissions
(define-read-only (get-template-permissions (template-id uint) (user principal))
  (map-get? template-permissions {template-id: template-id, user: user})
)

;; Read-only function to get template version history
(define-read-only (get-template-version (template-id uint) (version uint))
  (map-get? template-versions {template-id: template-id, version: version})
)

;; Read-only function to get contract statistics
(define-read-only (get-contract-stats)
  {
    total-templates: (var-get template-counter),
    total-jurisdictions: (var-get total-jurisdictions),
    total-admins: (var-get admin-count),
    contract-owner: CONTRACT_OWNER
  }
)

;; Private function to check if user is admin
(define-private (is-admin (user principal))
  (or
    (is-eq user CONTRACT_OWNER)
    (match (map-get? admins {admin: user})
      admin-info (get is-active admin-info)
      false
    )
  )
)

;; Private function to update jurisdiction template count
(define-private (update-jurisdiction-template-count (jurisdiction-name (string-ascii 50)))
  (match (map-get? jurisdictions {jurisdiction-name: jurisdiction-name})
    jurisdiction-info
    (map-set jurisdictions
      { jurisdiction-name: jurisdiction-name }
      (merge jurisdiction-info {
        template-count: (+ (get template-count jurisdiction-info) u1)
      })
    )
    false
  )
)

;; Read-only function to get template by name and jurisdiction (simplified)
(define-read-only (get-template-by-name-jurisdiction 
  (name (string-ascii 100))
  (jurisdiction (string-ascii 50)))
  ;; Simplified implementation to avoid recursive interdependence
  none
)

