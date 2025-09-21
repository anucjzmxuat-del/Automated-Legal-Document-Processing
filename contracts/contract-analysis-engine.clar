;; Contract Analysis Engine
;; AI-powered contract review and risk assessment system for legal documents
;; Provides automated analysis, compliance verification, and risk scoring

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_ANALYSIS_NOT_FOUND (err u201))
(define-constant ERR_INVALID_CONTRACT (err u202))
(define-constant ERR_ANALYSIS_EXISTS (err u203))
(define-constant ERR_INVALID_SCORE (err u204))
(define-constant ERR_ANALYSIS_LOCKED (err u205))
(define-constant ERR_INVALID_INPUT (err u206))
(define-constant ERR_ACCESS_DENIED (err u207))
(define-constant ERR_QUOTA_EXCEEDED (err u208))
(define-constant ERR_INVALID_JURISDICTION (err u209))

;; Contract constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant MAX_RISK_SCORE u100)
(define-constant MIN_RISK_SCORE u0)
(define-constant MAX_CLAUSE_COUNT u1000)
(define-constant MAX_RECOMMENDATIONS u50)
(define-constant ANALYSIS_FEE u1000)

;; Risk level constants
(define-constant RISK_VERY_LOW u20)
(define-constant RISK_LOW u40)
(define-constant RISK_MEDIUM u60)
(define-constant RISK_HIGH u80)
(define-constant RISK_VERY_HIGH u100)

;; Data variables
(define-data-var analysis-counter uint u0)
(define-data-var total-analysts uint u1)
(define-data-var fee-collected uint u0)
(define-data-var system-paused bool false)

;; Contract analysis structure with comprehensive results
(define-map contract-analyses
  { analysis-id: uint }
  {
    contract-hash: (buff 32),
    contract-type: (string-ascii 50),
    jurisdiction: (string-ascii 50),
    analyst: principal,
    requestor: principal,
    created-at: uint,
    updated-at: uint,
    status: (string-ascii 20),
    overall-risk-score: uint,
    compliance-score: uint,
    complexity-score: uint,
    is-approved: bool,
    fee-paid: uint
  }
)

;; Risk assessment details for each analysis
(define-map risk-assessments
  { analysis-id: uint }
  {
    financial-risk: uint,
    legal-risk: uint,
    operational-risk: uint,
    compliance-risk: uint,
    counterparty-risk: uint,
    total-clauses: uint,
    problematic-clauses: uint,
    missing-clauses: uint,
    risk-level: (string-ascii 20)
  }
)

;; Analysis recommendations and findings
(define-map analysis-recommendations
  { analysis-id: uint }
  {
    recommendations: (list 20 (string-ascii 200)),
    critical-issues: (list 10 (string-ascii 200)),
    compliance-gaps: (list 10 (string-ascii 100)),
    suggested-changes: (list 15 (string-ascii 200)),
    approval-required: bool
  }
)

;; Clause analysis for detailed review
(define-map clause-analyses
  { analysis-id: uint, clause-id: uint }
  {
    clause-type: (string-ascii 50),
    clause-content-hash: (buff 32),
    risk-score: uint,
    compliance-status: (string-ascii 20),
    issues-found: (list 5 (string-ascii 150)),
    recommendations: (list 3 (string-ascii 150)),
    is-problematic: bool
  }
)

;; Analyst management and permissions
(define-map certified-analysts
  { analyst: principal }
  {
    is-active: bool,
    certification-level: uint,
    specializations: (list 10 (string-ascii 50)),
    analyses-completed: uint,
    average-rating: uint,
    certified-at: uint,
    certified-by: principal
  }
)

;; Analysis queue for managing requests
(define-map analysis-queue
  { queue-id: uint }
  {
    analysis-id: uint,
    priority: uint,
    requested-at: uint,
    estimated-completion: uint,
    assigned-analyst: (optional principal),
    queue-status: (string-ascii 20)
  }
)

;; User analysis quotas and limits
(define-map user-quotas
  { user: principal }
  {
    monthly-limit: uint,
    current-usage: uint,
    last-reset: uint,
    premium-user: bool,
    total-analyses: uint
  }
)

;; Public function to submit contract for analysis
(define-public (submit-contract-analysis
  (contract-hash (buff 32))
  (contract-type (string-ascii 50))
  (jurisdiction (string-ascii 50))
  (priority uint))
  (let ((analysis-id (+ (var-get analysis-counter) u1))
        (user-quota (default-to 
          {monthly-limit: u10, current-usage: u0, last-reset: u0, premium-user: false, total-analyses: u0}
          (map-get? user-quotas {user: tx-sender}))))
    
    ;; Check system status
    (asserts! (not (var-get system-paused)) ERR_ACCESS_DENIED)
    
    ;; Validate inputs
    (asserts! (> (len contract-type) u0) ERR_INVALID_INPUT)
    (asserts! (> (len jurisdiction) u0) ERR_INVALID_INPUT)
    (asserts! (<= priority u5) ERR_INVALID_INPUT)
    
    ;; Check user quota
    (asserts! (< (get current-usage user-quota) (get monthly-limit user-quota)) ERR_QUOTA_EXCEEDED)
    
    ;; Check basic analysis validation (simplified to avoid circular dependency)
    
    ;; Create analysis entry
    (map-set contract-analyses
      { analysis-id: analysis-id }
      {
        contract-hash: contract-hash,
        contract-type: contract-type,
        jurisdiction: jurisdiction,
        analyst: CONTRACT_OWNER,
        requestor: tx-sender,
        created-at: stacks-block-height,
        updated-at: stacks-block-height,
        status: "pending",
        overall-risk-score: u0,
        compliance-score: u0,
        complexity-score: u0,
        is-approved: false,
        fee-paid: ANALYSIS_FEE
      }
    )
    
    ;; Add to analysis queue
    (map-set analysis-queue
      { queue-id: analysis-id }
      {
        analysis-id: analysis-id,
        priority: priority,
        requested-at: stacks-block-height,
        estimated-completion: (+ stacks-block-height u100),
        assigned-analyst: none,
        queue-status: "queued"
      }
    )
    
    ;; Update user quota
    (map-set user-quotas
      { user: tx-sender }
      (merge user-quota {
        current-usage: (+ (get current-usage user-quota) u1),
        total-analyses: (+ (get total-analyses user-quota) u1)
      })
    )
    
    ;; Update counters
    (var-set analysis-counter analysis-id)
    (var-set fee-collected (+ (var-get fee-collected) ANALYSIS_FEE))
    
    (ok analysis-id)
  )
)

;; Public function to complete analysis (analyst only)
(define-public (complete-analysis
  (analysis-id uint)
  (overall-risk-score uint)
  (compliance-score uint)
  (complexity-score uint)
  (financial-risk uint)
  (legal-risk uint)
  (operational-risk uint)
  (compliance-risk uint)
  (counterparty-risk uint)
  (total-clauses uint)
  (problematic-clauses uint))
  (let ((analysis (unwrap! (map-get? contract-analyses {analysis-id: analysis-id}) ERR_ANALYSIS_NOT_FOUND))
        (analyst-info (map-get? certified-analysts {analyst: tx-sender})))
    
    ;; Check if user is certified analyst or owner
    (asserts! (or
      (is-eq tx-sender CONTRACT_OWNER)
      (and (is-some analyst-info) (get is-active (unwrap-panic analyst-info)))
    ) ERR_UNAUTHORIZED)
    
    ;; Validate risk scores
    (asserts! (<= overall-risk-score MAX_RISK_SCORE) ERR_INVALID_SCORE)
    (asserts! (<= compliance-score MAX_RISK_SCORE) ERR_INVALID_SCORE)
    (asserts! (<= complexity-score MAX_RISK_SCORE) ERR_INVALID_SCORE)
    (asserts! (<= financial-risk MAX_RISK_SCORE) ERR_INVALID_SCORE)
    (asserts! (<= legal-risk MAX_RISK_SCORE) ERR_INVALID_SCORE)
    
    ;; Check analysis status
    (asserts! (or 
      (is-eq (get status analysis) "pending")
      (is-eq (get status analysis) "in-progress")
    ) ERR_ANALYSIS_LOCKED)
    
    ;; Update analysis results
    (map-set contract-analyses
      { analysis-id: analysis-id }
      (merge analysis {
        analyst: tx-sender,
        updated-at: stacks-block-height,
        status: "completed",
        overall-risk-score: overall-risk-score,
        compliance-score: compliance-score,
        complexity-score: complexity-score,
        is-approved: (<= overall-risk-score RISK_MEDIUM)
      })
    )
    
    ;; Create risk assessment
    (map-set risk-assessments
      { analysis-id: analysis-id }
      {
        financial-risk: financial-risk,
        legal-risk: legal-risk,
        operational-risk: operational-risk,
        compliance-risk: compliance-risk,
        counterparty-risk: counterparty-risk,
        total-clauses: total-clauses,
        problematic-clauses: problematic-clauses,
        missing-clauses: (calculate-missing-clauses total-clauses),
        risk-level: (determine-risk-level overall-risk-score)
      }
    )
    
    ;; Update analyst statistics
    (update-analyst-stats tx-sender)
    
    (ok true)
  )
)

;; Public function to add analysis recommendations
(define-public (add-analysis-recommendations
  (analysis-id uint)
  (recommendations (list 20 (string-ascii 200)))
  (critical-issues (list 10 (string-ascii 200)))
  (compliance-gaps (list 10 (string-ascii 100)))
  (suggested-changes (list 15 (string-ascii 200))))
  (let ((analysis (unwrap! (map-get? contract-analyses {analysis-id: analysis-id}) ERR_ANALYSIS_NOT_FOUND)))
    
    ;; Check if user is the analyst or owner
    (asserts! (or
      (is-eq tx-sender (get analyst analysis))
      (is-eq tx-sender CONTRACT_OWNER)
    ) ERR_ACCESS_DENIED)
    
    ;; Check analysis is completed
    (asserts! (is-eq (get status analysis) "completed") ERR_INVALID_INPUT)
    
    (map-set analysis-recommendations
      { analysis-id: analysis-id }
      {
        recommendations: recommendations,
        critical-issues: critical-issues,
        compliance-gaps: compliance-gaps,
        suggested-changes: suggested-changes,
        approval-required: (> (len critical-issues) u0)
      }
    )
    
    (ok true)
  )
)

;; Public function to certify a new analyst
(define-public (certify-analyst
  (analyst principal)
  (certification-level uint)
  (specializations (list 10 (string-ascii 50))))
  (begin
    ;; Only owner can certify analysts
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= certification-level u5) ERR_INVALID_INPUT)
    
    (map-set certified-analysts
      { analyst: analyst }
      {
        is-active: true,
        certification-level: certification-level,
        specializations: specializations,
        analyses-completed: u0,
        average-rating: u0,
        certified-at: stacks-block-height,
        certified-by: tx-sender
      }
    )
    
    (var-set total-analysts (+ (var-get total-analysts) u1))
    (ok true)
  )
)

;; Read-only function to get analysis by ID
(define-read-only (get-analysis (analysis-id uint))
  (map-get? contract-analyses {analysis-id: analysis-id})
)

;; Read-only function to get risk assessment
(define-read-only (get-risk-assessment (analysis-id uint))
  (map-get? risk-assessments {analysis-id: analysis-id})
)

;; Read-only function to get analysis recommendations
(define-read-only (get-analysis-recommendations (analysis-id uint))
  (map-get? analysis-recommendations {analysis-id: analysis-id})
)

;; Read-only function to get analyst information
(define-read-only (get-analyst-info (analyst principal))
  (map-get? certified-analysts {analyst: analyst})
)

;; Read-only function to get user quota information
(define-read-only (get-user-quota (user principal))
  (map-get? user-quotas {user: user})
)

;; Read-only function to get contract statistics
(define-read-only (get-contract-stats)
  {
    total-analyses: (var-get analysis-counter),
    total-analysts: (var-get total-analysts),
    fees-collected: (var-get fee-collected),
    system-paused: (var-get system-paused)
  }
)


;; Private function to determine risk level from score
(define-private (determine-risk-level (score uint))
  (if (<= score RISK_VERY_LOW)
    "very-low"
    (if (<= score RISK_LOW)
      "low"
      (if (<= score RISK_MEDIUM)
        "medium"
        (if (<= score RISK_HIGH)
          "high"
          "very-high"
        )
      )
    )
  )
)

;; Private function to calculate missing clauses
(define-private (calculate-missing-clauses (total-clauses uint))
  (if (< total-clauses u10)
    (- u10 total-clauses)
    u0
  )
)

;; Private function to update analyst statistics
(define-private (update-analyst-stats (analyst principal))
  (match (map-get? certified-analysts {analyst: analyst})
    analyst-info
    (map-set certified-analysts
      { analyst: analyst }
      (merge analyst-info {
        analyses-completed: (+ (get analyses-completed analyst-info) u1)
      })
    )
    false
  )
)

;; Read-only function to check if analysis exists for contract (simplified)
(define-read-only (get-analysis-by-contract-hash (contract-hash (buff 32)))
  ;; Simplified implementation to avoid recursive interdependence
  none
)

