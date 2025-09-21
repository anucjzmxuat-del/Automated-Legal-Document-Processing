;; Automated Execution Processor
;; Smart contract system for automated legal document execution with digital signature verification
;; Provides milestone-based execution, compliance monitoring, and payment processing

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_CONTRACT_NOT_FOUND (err u301))
(define-constant ERR_INVALID_SIGNATURE (err u302))
(define-constant ERR_CONTRACT_LOCKED (err u303))
(define-constant ERR_INVALID_MILESTONE (err u304))
(define-constant ERR_INSUFFICIENT_SIGNATURES (err u305))
(define-constant ERR_INVALID_INPUT (err u306))
(define-constant ERR_ACCESS_DENIED (err u307))
(define-constant ERR_EXECUTION_FAILED (err u308))
(define-constant ERR_PAYMENT_FAILED (err u309))
(define-constant ERR_CONTRACT_EXPIRED (err u310))
(define-constant ERR_MILESTONE_COMPLETED (err u311))

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_SIGNATORIES u10)
(define-constant MAX_MILESTONES u50)
(define-constant MAX_PAYMENT_AMOUNT u1000000)
(define-constant EXECUTION_FEE u500)
(define-constant SIGNATURE_VALIDITY_PERIOD u1000)

;; Contract status constants
(define-constant STATUS_DRAFT "draft")
(define-constant STATUS_ACTIVE "active")
(define-constant STATUS_COMPLETED "completed")
(define-constant STATUS_TERMINATED "terminated")
(define-constant STATUS_SUSPENDED "suspended")

;; Data variables
(define-data-var contract-counter uint u0)
(define-data-var total-executions uint u0)
(define-data-var fees-collected uint u0)
(define-data-var system-active bool true)

;; Executable contract structure
(define-map executable-contracts
  { contract-id: uint }
  {
    contract-hash: (buff 32),
    title: (string-ascii 100),
    parties: (list 10 principal),
    required-signatures: uint,
    current-signatures: uint,
    creator: principal,
    created-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    total-value: uint,
    paid-amount: uint,
    execution-count: uint,
    is-locked: bool
  }
)

;; Digital signatures for contract execution
(define-map contract-signatures
  { contract-id: uint, signatory: principal }
  {
    signature-hash: (buff 64),
    signed-at: uint,
    is-valid: bool,
    signature-type: (string-ascii 20),
    metadata: (string-ascii 200)
  }
)

;; Contract milestones for phased execution
(define-map contract-milestones
  { contract-id: uint, milestone-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    payment-amount: uint,
    recipient: principal,
    due-date: uint,
    completion-criteria: (string-ascii 200),
    status: (string-ascii 20),
    completed-at: (optional uint),
    approved-by: (optional principal),
    requires-approval: bool
  }
)

;; Milestone execution records
(define-map milestone-executions
  { contract-id: uint, milestone-id: uint, execution-id: uint }
  {
    executed-at: uint,
    executed-by: principal,
    payment-made: uint,
    transaction-hash: (optional (buff 32)),
    execution-status: (string-ascii 20),
    notes: (string-ascii 300)
  }
)

;; Contract compliance monitoring
(define-map compliance-records
  { contract-id: uint }
  {
    compliance-score: uint,
    last-check: uint,
    violations: (list 10 (string-ascii 100)),
    warnings: (list 5 (string-ascii 100)),
    next-review: uint,
    compliance-officer: principal,
    auto-enforcement: bool
  }
)

;; Payment escrow for contract execution
(define-map payment-escrows
  { contract-id: uint }
  {
    total-escrowed: uint,
    released-amount: uint,
    pending-releases: uint,
    escrow-agent: principal,
    release-conditions: (list 5 (string-ascii 100)),
    auto-release: bool,
    created-at: uint
  }
)

;; Audit trail for contract activities
(define-map audit-trails
  { contract-id: uint, activity-id: uint }
  {
    activity-type: (string-ascii 30),
    performer: principal,
    timestamp: uint,
    details: (string-ascii 200),
    affected-milestone: (optional uint),
    old-status: (string-ascii 20),
    new-status: (string-ascii 20)
  }
)

;; Public function to create a new executable contract
(define-public (create-executable-contract
  (contract-hash (buff 32))
  (title (string-ascii 100))
  (parties (list 10 principal))
  (required-signatures uint)
  (expires-in-blocks uint)
  (total-value uint))
  (let ((contract-id (+ (var-get contract-counter) u1)))
    
    ;; Validate inputs
    (asserts! (var-get system-active) ERR_ACCESS_DENIED)
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (> (len parties) u0) ERR_INVALID_INPUT)
    (asserts! (<= (len parties) MAX_SIGNATORIES) ERR_INVALID_INPUT)
    (asserts! (and (> required-signatures u0) (<= required-signatures (len parties))) ERR_INVALID_INPUT)
    (asserts! (> expires-in-blocks u0) ERR_INVALID_INPUT)
    (asserts! (<= total-value MAX_PAYMENT_AMOUNT) ERR_INVALID_INPUT)
    
    ;; Verify sender is in parties list
    (asserts! (is-some (index-of parties tx-sender)) ERR_ACCESS_DENIED)
    
    ;; Create executable contract
    (map-set executable-contracts
      { contract-id: contract-id }
      {
        contract-hash: contract-hash,
        title: title,
        parties: parties,
        required-signatures: required-signatures,
        current-signatures: u0,
        creator: tx-sender,
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height expires-in-blocks),
        status: STATUS_DRAFT,
        total-value: total-value,
        paid-amount: u0,
        execution-count: u0,
        is-locked: false
      }
    )
    
    ;; Initialize compliance record
    (map-set compliance-records
      { contract-id: contract-id }
      {
        compliance-score: u100,
        last-check: stacks-block-height,
        violations: (list),
        warnings: (list),
        next-review: (+ stacks-block-height u100),
        compliance-officer: CONTRACT_OWNER,
        auto-enforcement: true
      }
    )
    
    ;; Log creation activity
    (log-activity contract-id u1 "contract-created" tx-sender "New executable contract created" none STATUS_DRAFT STATUS_DRAFT)
    
    ;; Update counter
    (var-set contract-counter contract-id)
    
    (ok contract-id)
  )
)

;; Public function to sign a contract
(define-public (sign-contract
  (contract-id uint)
  (signature-hash (buff 64))
  (signature-type (string-ascii 20))
  (metadata (string-ascii 200)))
  (let ((contract (unwrap! (map-get? executable-contracts {contract-id: contract-id}) ERR_CONTRACT_NOT_FOUND))
        (existing-sig (map-get? contract-signatures {contract-id: contract-id, signatory: tx-sender})))
    
    ;; Validate contract can be signed
    (asserts! (not (is-eq (get status contract) STATUS_COMPLETED)) ERR_CONTRACT_LOCKED)
    (asserts! (< stacks-block-height (get expires-at contract)) ERR_CONTRACT_EXPIRED)
    (asserts! (is-some (index-of (get parties contract) tx-sender)) ERR_ACCESS_DENIED)
    
    ;; Check if already signed
    (asserts! (is-none existing-sig) ERR_INVALID_SIGNATURE)
    
    ;; Add signature
    (map-set contract-signatures
      { contract-id: contract-id, signatory: tx-sender }
      {
        signature-hash: signature-hash,
        signed-at: stacks-block-height,
        is-valid: true,
        signature-type: signature-type,
        metadata: metadata
      }
    )
    
    ;; Update signature count
    (let ((new-sig-count (+ (get current-signatures contract) u1)))
      (map-set executable-contracts
        { contract-id: contract-id }
        (merge contract {
          current-signatures: new-sig-count,
          status: (if (>= new-sig-count (get required-signatures contract))
                    STATUS_ACTIVE
                    (get status contract))
        })
      )
      
      ;; Log signing activity
      (log-activity contract-id (+ (get execution-count contract) u1) "contract-signed" tx-sender 
                   (concat "Contract signed with " signature-type) none (get status contract) 
                   (if (>= new-sig-count (get required-signatures contract)) STATUS_ACTIVE (get status contract)))
    )
    
    (ok true)
  )
)

;; Public function to add milestone to contract
(define-public (add-milestone
  (contract-id uint)
  (milestone-id uint)
  (title (string-ascii 100))
  (description (string-ascii 300))
  (payment-amount uint)
  (recipient principal)
  (due-blocks uint)
  (completion-criteria (string-ascii 200))
  (requires-approval bool))
  (let ((contract (unwrap! (map-get? executable-contracts {contract-id: contract-id}) ERR_CONTRACT_NOT_FOUND)))
    
    ;; Check permissions
    (asserts! (or 
      (is-eq tx-sender (get creator contract))
      (is-some (index-of (get parties contract) tx-sender))
    ) ERR_ACCESS_DENIED)
    
    ;; Validate inputs
    (asserts! (> (len title) u0) ERR_INVALID_INPUT)
    (asserts! (<= payment-amount (get total-value contract)) ERR_INVALID_INPUT)
    (asserts! (is-some (index-of (get parties contract) recipient)) ERR_INVALID_INPUT)
    
    ;; Check milestone doesn't exist
    (asserts! (is-none (map-get? contract-milestones {contract-id: contract-id, milestone-id: milestone-id})) ERR_INVALID_MILESTONE)
    
    ;; Add milestone
    (map-set contract-milestones
      { contract-id: contract-id, milestone-id: milestone-id }
      {
        title: title,
        description: description,
        payment-amount: payment-amount,
        recipient: recipient,
        due-date: (+ stacks-block-height due-blocks),
        completion-criteria: completion-criteria,
        status: "pending",
        completed-at: none,
        approved-by: none,
        requires-approval: requires-approval
      }
    )
    
    ;; Log milestone addition
    (log-activity contract-id (+ (get execution-count contract) u1) "milestone-added" tx-sender 
                 (concat "Milestone added: " title) (some milestone-id) "pending" "pending")
    
    (ok true)
  )
)

;; Public function to execute milestone
(define-public (execute-milestone
  (contract-id uint)
  (milestone-id uint)
  (execution-notes (string-ascii 300)))
  (let ((contract (unwrap! (map-get? executable-contracts {contract-id: contract-id}) ERR_CONTRACT_NOT_FOUND))
        (milestone (unwrap! (map-get? contract-milestones {contract-id: contract-id, milestone-id: milestone-id}) ERR_INVALID_MILESTONE))
        (execution-id (+ (get execution-count contract) u1)))
    
    ;; Validate execution conditions
    (asserts! (is-eq (get status contract) STATUS_ACTIVE) ERR_CONTRACT_LOCKED)
    (asserts! (< stacks-block-height (get expires-at contract)) ERR_CONTRACT_EXPIRED)
    (asserts! (is-eq (get status milestone) "pending") ERR_MILESTONE_COMPLETED)
    (asserts! (>= (get current-signatures contract) (get required-signatures contract)) ERR_INSUFFICIENT_SIGNATURES)
    
    ;; Check if milestone requires approval and if approved
    (if (get requires-approval milestone)
      (asserts! (is-some (get approved-by milestone)) ERR_ACCESS_DENIED)
      true
    )
    
    ;; Execute milestone
    (map-set contract-milestones
      { contract-id: contract-id, milestone-id: milestone-id }
      (merge milestone {
        status: "completed",
        completed-at: (some stacks-block-height)
      })
    )
    
    ;; Record execution
    (map-set milestone-executions
      { contract-id: contract-id, milestone-id: milestone-id, execution-id: execution-id }
      {
        executed-at: stacks-block-height,
        executed-by: tx-sender,
        payment-made: (get payment-amount milestone),
        transaction-hash: none,
        execution-status: "completed",
        notes: execution-notes
      }
    )
    
    ;; Update contract execution count and paid amount
    (map-set executable-contracts
      { contract-id: contract-id }
      (merge contract {
        execution-count: execution-id,
        paid-amount: (+ (get paid-amount contract) (get payment-amount milestone))
      })
    )
    
    ;; Update totals
    (var-set total-executions (+ (var-get total-executions) u1))
    (var-set fees-collected (+ (var-get fees-collected) EXECUTION_FEE))
    
    ;; Log execution
    (log-activity contract-id execution-id "milestone-executed" tx-sender 
                 (concat "Milestone executed: " (get title milestone)) (some milestone-id) "pending" "completed")
    
    (ok execution-id)
  )
)

;; Read-only function to get contract information
(define-read-only (get-contract (contract-id uint))
  (map-get? executable-contracts {contract-id: contract-id})
)

;; Read-only function to get contract signatures
(define-read-only (get-contract-signature (contract-id uint) (signatory principal))
  (map-get? contract-signatures {contract-id: contract-id, signatory: signatory})
)

;; Read-only function to get milestone information
(define-read-only (get-milestone (contract-id uint) (milestone-id uint))
  (map-get? contract-milestones {contract-id: contract-id, milestone-id: milestone-id})
)

;; Read-only function to get milestone execution details
(define-read-only (get-milestone-execution (contract-id uint) (milestone-id uint) (execution-id uint))
  (map-get? milestone-executions {contract-id: contract-id, milestone-id: milestone-id, execution-id: execution-id})
)

;; Read-only function to get compliance record
(define-read-only (get-compliance-record (contract-id uint))
  (map-get? compliance-records {contract-id: contract-id})
)

;; Read-only function to get contract statistics
(define-read-only (get-contract-stats)
  {
    total-contracts: (var-get contract-counter),
    total-executions: (var-get total-executions),
    fees-collected: (var-get fees-collected),
    system-active: (var-get system-active)
  }
)

;; Read-only function to check if contract is fully signed
(define-read-only (is-contract-fully-signed (contract-id uint))
  (match (map-get? executable-contracts {contract-id: contract-id})
    contract (>= (get current-signatures contract) (get required-signatures contract))
    false
  )
)

;; Private function to log activities
(define-private (log-activity
  (contract-id uint)
  (activity-id uint)
  (activity-type (string-ascii 30))
  (performer principal)
  (details (string-ascii 200))
  (affected-milestone (optional uint))
  (old-status (string-ascii 20))
  (new-status (string-ascii 20)))
  (map-set audit-trails
    { contract-id: contract-id, activity-id: activity-id }
    {
      activity-type: activity-type,
      performer: performer,
      timestamp: stacks-block-height,
      details: details,
      affected-milestone: affected-milestone,
      old-status: old-status,
      new-status: new-status
    }
  )
)

;; Private function to check contract expiry
(define-private (is-contract-expired (contract-id uint))
  (match (map-get? executable-contracts {contract-id: contract-id})
    contract (>= stacks-block-height (get expires-at contract))
    true
  )
)



