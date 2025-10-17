;; Vendor Performance Monitor
;; Monitor vendor contract performance and service delivery, track KPIs and SLAs,
;; identify performance issues, coordinate corrective actions, and optimize vendor relationships

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_VENDOR_NOT_FOUND (err u404))
(define-constant ERR_METRIC_NOT_FOUND (err u405))
(define-constant ERR_INVALID_PARAMETERS (err u402))
(define-constant ERR_INVALID_SCORE (err u406))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_STATUS (err u400))

;; Performance status constants
(define-constant STATUS_EXCELLENT u5)
(define-constant STATUS_GOOD u4)
(define-constant STATUS_SATISFACTORY u3)
(define-constant STATUS_POOR u2)
(define-constant STATUS_CRITICAL u1)

;; Issue status constants
(define-constant ISSUE_OPEN u1)
(define-constant ISSUE_IN_PROGRESS u2)
(define-constant ISSUE_RESOLVED u3)
(define-constant ISSUE_CLOSED u4)

;; Data structures
(define-map vendors
  { vendor-id: uint }
  {
    vendor-address: principal,
    vendor-name: (string-ascii 100),
    category: (string-ascii 50),
    overall-rating: uint,
    total-contracts: uint,
    active-contracts: uint,
    registration-date: uint,
    last-evaluation: uint,
    status: (string-ascii 20)
  }
)

(define-map performance-metrics
  { vendor-id: uint, metric-id: uint }
  {
    metric-type: (string-ascii 50),
    metric-name: (string-ascii 100),
    target-value: uint,
    actual-value: uint,
    measurement-unit: (string-ascii 20),
    measurement-period: uint,
    compliance-percentage: uint,
    last-updated: uint,
    evaluator: principal
  }
)

(define-map sla-tracking
  { vendor-id: uint, sla-id: uint }
  {
    sla-type: (string-ascii 50),
    description: (string-ascii 200),
    target-threshold: uint,
    current-performance: uint,
    breach-count: uint,
    last-breach: (optional uint),
    penalty-applied: bool,
    created-at: uint,
    contract-reference: uint
  }
)

(define-map performance-issues
  { vendor-id: uint, issue-id: uint }
  {
    issue-type: (string-ascii 50),
    description: (string-ascii 300),
    severity: uint,
    status: uint,
    reported-by: principal,
    assigned-to: (optional principal),
    created-at: uint,
    resolved-at: (optional uint),
    corrective-actions: (string-ascii 300)
  }
)

(define-map corrective-actions
  { vendor-id: uint, action-id: uint }
  {
    action-type: (string-ascii 50),
    description: (string-ascii 300),
    due-date: uint,
    completion-status: bool,
    effectiveness-rating: (optional uint),
    assigned-to: principal,
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map vendor-relationships
  { vendor-id: uint }
  {
    relationship-manager: principal,
    communication-frequency: uint,
    last-meeting: (optional uint),
    satisfaction-score: uint,
    partnership-level: (string-ascii 30),
    strategic-value: uint,
    risk-level: uint
  }
)

;; Data variables
(define-data-var next-vendor-id uint u1)
(define-data-var next-metric-id uint u1)
(define-data-var next-sla-id uint u1)
(define-data-var next-issue-id uint u1)
(define-data-var next-action-id uint u1)

;; Authorization functions
(define-private (is-authorized-evaluator (caller principal))
  (or (is-eq caller CONTRACT_OWNER)
      (is-eq caller tx-sender)) ;; For now, any caller can be an evaluator
)

(define-private (is-vendor-manager (vendor-id uint) (caller principal))
  (match (map-get? vendor-relationships { vendor-id: vendor-id })
    relationship-data (is-eq (get relationship-manager relationship-data) caller)
    false
  )
)

;; Helper functions
(define-private (is-valid-score (score uint))
  (and (>= score u0) (<= score u100))
)

(define-private (is-valid-rating (rating uint))
  (and (>= rating u1) (<= rating u5))
)

(define-private (calculate-performance-rating (compliance-percentage uint))
  (if (>= compliance-percentage u95)
    STATUS_EXCELLENT
    (if (>= compliance-percentage u85)
      STATUS_GOOD
      (if (>= compliance-percentage u70)
        STATUS_SATISFACTORY
        (if (>= compliance-percentage u50)
          STATUS_POOR
          STATUS_CRITICAL
        )
      )
    )
  )
)

(define-private (get-current-time)
  block-height ;; Using block height as time proxy
)

;; Public functions

;; Register new vendor
(define-public (register-vendor
  (vendor-address principal)
  (vendor-name (string-ascii 100))
  (category (string-ascii 50))
)
  (let (
    (vendor-id (var-get next-vendor-id))
    (current-time (get-current-time))
  )
    (asserts! (> (len vendor-name) u0) ERR_INVALID_PARAMETERS)
    (asserts! (> (len category) u0) ERR_INVALID_PARAMETERS)
    
    (map-set vendors
      { vendor-id: vendor-id }
      {
        vendor-address: vendor-address,
        vendor-name: vendor-name,
        category: category,
        overall-rating: u3, ;; Default satisfactory rating
        total-contracts: u0,
        active-contracts: u0,
        registration-date: current-time,
        last-evaluation: current-time,
        status: "active"
      }
    )
    
    ;; Initialize vendor relationship
    (map-set vendor-relationships
      { vendor-id: vendor-id }
      {
        relationship-manager: tx-sender,
        communication-frequency: u30, ;; Default 30 days
        last-meeting: none,
        satisfaction-score: u50, ;; Default score
        partnership-level: "standard",
        strategic-value: u50,
        risk-level: u30
      }
    )
    
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

;; Add performance metric
(define-public (add-performance-metric
  (vendor-id uint)
  (metric-type (string-ascii 50))
  (metric-name (string-ascii 100))
  (target-value uint)
  (measurement-unit (string-ascii 20))
  (measurement-period uint)
)
  (let (
    (metric-id (var-get next-metric-id))
    (current-time (get-current-time))
  )
    (asserts! (is-some (map-get? vendors { vendor-id: vendor-id })) ERR_VENDOR_NOT_FOUND)
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len metric-name) u0) ERR_INVALID_PARAMETERS)
    
    (map-set performance-metrics
      { vendor-id: vendor-id, metric-id: metric-id }
      {
        metric-type: metric-type,
        metric-name: metric-name,
        target-value: target-value,
        actual-value: u0,
        measurement-unit: measurement-unit,
        measurement-period: measurement-period,
        compliance-percentage: u0,
        last-updated: current-time,
        evaluator: tx-sender
      }
    )
    
    (var-set next-metric-id (+ metric-id u1))
    (ok metric-id)
  )
)

;; Update metric performance
(define-public (update-metric-performance
  (vendor-id uint)
  (metric-id uint)
  (actual-value uint)
)
  (let (
    (metric-data (unwrap! (map-get? performance-metrics { vendor-id: vendor-id, metric-id: metric-id }) ERR_METRIC_NOT_FOUND))
    (current-time (get-current-time))
    (target-value (get target-value metric-data))
    (compliance-percentage (if (> target-value u0)
      (let ((calculated-percentage (/ (* actual-value u100) target-value)))
        (if (<= calculated-percentage u100) calculated-percentage u100)
      )
      u0
    ))
  )
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set performance-metrics
      { vendor-id: vendor-id, metric-id: metric-id }
      (merge metric-data {
        actual-value: actual-value,
        compliance-percentage: compliance-percentage,
        last-updated: current-time,
        evaluator: tx-sender
      })
    )
    (ok true)
  )
)

;; Add SLA tracking
(define-public (add-sla-tracking
  (vendor-id uint)
  (sla-type (string-ascii 50))
  (description (string-ascii 200))
  (target-threshold uint)
  (contract-reference uint)
)
  (let (
    (sla-id (var-get next-sla-id))
    (current-time (get-current-time))
  )
    (asserts! (is-some (map-get? vendors { vendor-id: vendor-id })) ERR_VENDOR_NOT_FOUND)
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> (len sla-type) u0) ERR_INVALID_PARAMETERS)
    
    (map-set sla-tracking
      { vendor-id: vendor-id, sla-id: sla-id }
      {
        sla-type: sla-type,
        description: description,
        target-threshold: target-threshold,
        current-performance: u0,
        breach-count: u0,
        last-breach: none,
        penalty-applied: false,
        created-at: current-time,
        contract-reference: contract-reference
      }
    )
    
    (var-set next-sla-id (+ sla-id u1))
    (ok sla-id)
  )
)

;; Record performance issue
(define-public (report-performance-issue
  (vendor-id uint)
  (issue-type (string-ascii 50))
  (description (string-ascii 300))
  (severity uint)
)
  (let (
    (issue-id (var-get next-issue-id))
    (current-time (get-current-time))
  )
    (asserts! (is-some (map-get? vendors { vendor-id: vendor-id })) ERR_VENDOR_NOT_FOUND)
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= severity u1) (<= severity u5)) ERR_INVALID_PARAMETERS)
    
    (map-set performance-issues
      { vendor-id: vendor-id, issue-id: issue-id }
      {
        issue-type: issue-type,
        description: description,
        severity: severity,
        status: ISSUE_OPEN,
        reported-by: tx-sender,
        assigned-to: none,
        created-at: current-time,
        resolved-at: none,
        corrective-actions: ""
      }
    )
    
    (var-set next-issue-id (+ issue-id u1))
    (ok issue-id)
  )
)

;; Assign corrective action
(define-public (assign-corrective-action
  (vendor-id uint)
  (action-type (string-ascii 50))
  (description (string-ascii 300))
  (due-date uint)
  (assigned-to principal)
)
  (let (
    (action-id (var-get next-action-id))
    (current-time (get-current-time))
  )
    (asserts! (is-some (map-get? vendors { vendor-id: vendor-id })) ERR_VENDOR_NOT_FOUND)
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> due-date current-time) ERR_INVALID_PARAMETERS)
    
    (map-set corrective-actions
      { vendor-id: vendor-id, action-id: action-id }
      {
        action-type: action-type,
        description: description,
        due-date: due-date,
        completion-status: false,
        effectiveness-rating: none,
        assigned-to: assigned-to,
        created-at: current-time,
        completed-at: none
      }
    )
    
    (var-set next-action-id (+ action-id u1))
    (ok action-id)
  )
)

;; Update vendor overall rating
(define-public (update-vendor-rating (vendor-id uint) (new-rating uint))
  (let (
    (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
    (current-time (get-current-time))
  )
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-rating new-rating) ERR_INVALID_SCORE)
    
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor-data {
        overall-rating: new-rating,
        last-evaluation: current-time
      })
    )
    (ok true)
  )
)

;; Update relationship management
(define-public (update-relationship-data
  (vendor-id uint)
  (satisfaction-score uint)
  (partnership-level (string-ascii 30))
  (strategic-value uint)
  (risk-level uint)
)
  (let (
    (relationship-data (unwrap! (map-get? vendor-relationships { vendor-id: vendor-id }) ERR_VENDOR_NOT_FOUND))
  )
    (asserts! (is-vendor-manager vendor-id tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-score satisfaction-score) ERR_INVALID_SCORE)
    (asserts! (is-valid-score strategic-value) ERR_INVALID_SCORE)
    (asserts! (is-valid-score risk-level) ERR_INVALID_SCORE)
    
    (map-set vendor-relationships
      { vendor-id: vendor-id }
      (merge relationship-data {
        satisfaction-score: satisfaction-score,
        partnership-level: partnership-level,
        strategic-value: strategic-value,
        risk-level: risk-level
      })
    )
    (ok true)
  )
)

;; Complete corrective action
(define-public (complete-corrective-action
  (vendor-id uint)
  (action-id uint)
  (effectiveness-rating uint)
)
  (let (
    (action-data (unwrap! (map-get? corrective-actions { vendor-id: vendor-id, action-id: action-id }) ERR_METRIC_NOT_FOUND))
    (current-time (get-current-time))
  )
    (asserts! (is-authorized-evaluator tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-valid-rating effectiveness-rating) ERR_INVALID_SCORE)
    
    (map-set corrective-actions
      { vendor-id: vendor-id, action-id: action-id }
      (merge action-data {
        completion-status: true,
        effectiveness-rating: (some effectiveness-rating),
        completed-at: (some current-time)
      })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get vendor details
(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

;; Get performance metric
(define-read-only (get-performance-metric (vendor-id uint) (metric-id uint))
  (map-get? performance-metrics { vendor-id: vendor-id, metric-id: metric-id })
)

;; Get SLA tracking data
(define-read-only (get-sla-tracking (vendor-id uint) (sla-id uint))
  (map-get? sla-tracking { vendor-id: vendor-id, sla-id: sla-id })
)

;; Get performance issue
(define-read-only (get-performance-issue (vendor-id uint) (issue-id uint))
  (map-get? performance-issues { vendor-id: vendor-id, issue-id: issue-id })
)

;; Get corrective action
(define-read-only (get-corrective-action (vendor-id uint) (action-id uint))
  (map-get? corrective-actions { vendor-id: vendor-id, action-id: action-id })
)

;; Get vendor relationship data
(define-read-only (get-vendor-relationship (vendor-id uint))
  (map-get? vendor-relationships { vendor-id: vendor-id })
)

;; Get vendor performance summary
(define-read-only (get-vendor-performance-summary (vendor-id uint))
  (match (map-get? vendors { vendor-id: vendor-id })
    vendor-data (
      match (map-get? vendor-relationships { vendor-id: vendor-id })
        relationship-data {
          vendor-exists: true,
          overall-rating: (get overall-rating vendor-data),
          total-contracts: (get total-contracts vendor-data),
          active-contracts: (get active-contracts vendor-data),
          satisfaction-score: (get satisfaction-score relationship-data),
          risk-level: (get risk-level relationship-data),
          partnership-level: (get partnership-level relationship-data)
        }
        {
          vendor-exists: false,
          overall-rating: u0,
          total-contracts: u0,
          active-contracts: u0,
          satisfaction-score: u0,
          risk-level: u0,
          partnership-level: ""
        }
    )
    {
      vendor-exists: false,
      overall-rating: u0,
      total-contracts: u0,
      active-contracts: u0,
      satisfaction-score: u0,
      risk-level: u0,
      partnership-level: ""
    }
  )
)

;; Get next vendor ID
(define-read-only (get-next-vendor-id)
  (var-get next-vendor-id)
)


;; title: vendor-performance-monitor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

