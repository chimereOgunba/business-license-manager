
;; Compliance Tracker Smart Contract
;; Tracks compliance status and inter-agency coordination for business licenses

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-status (err u203))
(define-constant err-invalid-priority (err u204))

;; Compliance status
(define-constant status-compliant u1)
(define-constant status-warning u2)
(define-constant status-violation u3)
(define-constant status-critical u4)

;; Priority levels
(define-constant priority-low u1)
(define-constant priority-medium u2)
(define-constant priority-high u3)
(define-constant priority-critical u4)

;; Data structures
(define-map compliance-records
  { license-id: uint, record-id: uint }
  {
    business-owner: principal,
    compliance-status: uint,
    violation-type: (string-ascii 100),
    description: (string-ascii 500),
    reported-by: (string-ascii 50),
    report-date: uint,
    resolution-date: (optional uint),
    priority: uint,
    fine-amount: uint,
    resolved: bool
  }
)

(define-map license-compliance-summary
  { license-id: uint }
  {
    current-status: uint,
    total-violations: uint,
    resolved-violations: uint,
    pending-violations: uint,
    last-inspection: uint,
    next-inspection: uint
  }
)

(define-map agency-coordination
  { from-agency: (string-ascii 50), to-agency: (string-ascii 50), license-id: uint }
  {
    coordination-type: (string-ascii 100),
    message: (string-ascii 500),
    timestamp: uint,
    priority: uint,
    acknowledged: bool
  }
)

(define-map inspector-permissions
  { inspector: principal }
  { 
    authorized: bool,
    agency: (string-ascii 50),
    jurisdiction: (string-ascii 100)
  }
)

;; Data variables
(define-data-var next-record-id uint u1)
(define-data-var total-violations uint u0)
(define-data-var inspection-interval uint u7776000) ;; 90 days in seconds

;; Public functions

;; Report a compliance violation
(define-public (report-violation
    (license-id uint)
    (business-owner principal)
    (violation-type (string-ascii 100))
    (description (string-ascii 500))
    (priority uint)
    (fine-amount uint)
  )
  (let (
    (record-id (var-get next-record-id))
    (current-time stacks-block-height)
    (inspector-info (map-get? inspector-permissions { inspector: tx-sender }))
  )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (default-to false (get authorized inspector-info))) err-unauthorized)
    (asserts! (and (>= priority u1) (<= priority u4)) err-invalid-priority)
    
    ;; Create compliance record
    (map-set compliance-records
      { license-id: license-id, record-id: record-id }
      {
        business-owner: business-owner,
        compliance-status: (if (is-eq priority priority-critical) status-critical status-violation),
        violation-type: violation-type,
        description: description,
        reported-by: (default-to "Unknown" (get agency inspector-info)),
        report-date: current-time,
        resolution-date: none,
        priority: priority,
        fine-amount: fine-amount,
        resolved: false
      }
    )
    
    ;; Update license compliance summary
    (let (
      (current-summary (default-to 
        {
          current-status: status-compliant,
          total-violations: u0,
          resolved-violations: u0,
          pending-violations: u0,
          last-inspection: u0,
          next-inspection: (+ current-time (var-get inspection-interval))
        }
        (map-get? license-compliance-summary { license-id: license-id })
      ))
    )
      (map-set license-compliance-summary
        { license-id: license-id }
        {
          current-status: (if (is-eq priority priority-critical) status-critical status-violation),
          total-violations: (+ (get total-violations current-summary) u1),
          resolved-violations: (get resolved-violations current-summary),
          pending-violations: (+ (get pending-violations current-summary) u1),
          last-inspection: current-time,
          next-inspection: (+ current-time (var-get inspection-interval))
        }
      )
    )
    
    ;; Update counters
    (var-set next-record-id (+ record-id u1))
    (var-set total-violations (+ (var-get total-violations) u1))
    
    (ok record-id)
  )
)

;; Resolve a compliance violation
(define-public (resolve-violation (license-id uint) (record-id uint))
  (let (
    (record-info (unwrap! (map-get? compliance-records { license-id: license-id, record-id: record-id }) err-not-found))
    (current-time stacks-block-height)
  )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (is-eq tx-sender (get business-owner record-info))
                  (default-to false (get authorized (map-get? inspector-permissions { inspector: tx-sender })))) err-unauthorized)
    (asserts! (not (get resolved record-info)) err-invalid-status)
    
    ;; Update compliance record
    (map-set compliance-records
      { license-id: license-id, record-id: record-id }
      (merge record-info { resolved: true, resolution-date: (some current-time) })
    )
    
    ;; Update license compliance summary
    (let (
      (current-summary (unwrap! (map-get? license-compliance-summary { license-id: license-id }) err-not-found))
    )
      (map-set license-compliance-summary
        { license-id: license-id }
        (merge current-summary {
          resolved-violations: (+ (get resolved-violations current-summary) u1),
          pending-violations: (- (get pending-violations current-summary) u1),
          current-status: (if (is-eq (- (get pending-violations current-summary) u1) u0) 
                             status-compliant 
                             (get current-status current-summary))
        })
      )
    )
    
    (ok true)
  )
)

;; Coordinate between agencies
(define-public (coordinate-agencies
    (to-agency (string-ascii 50))
    (license-id uint)
    (coordination-type (string-ascii 100))
    (message (string-ascii 500))
    (priority uint)
  )
  (let (
    (current-time stacks-block-height)
    (inspector-info (map-get? inspector-permissions { inspector: tx-sender }))
  )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (default-to false (get authorized inspector-info))) err-unauthorized)
    (asserts! (and (>= priority u1) (<= priority u4)) err-invalid-priority)
    
    (map-set agency-coordination
      { 
        from-agency: (default-to "Unknown" (get agency inspector-info)), 
        to-agency: to-agency, 
        license-id: license-id 
      }
      {
        coordination-type: coordination-type,
        message: message,
        timestamp: current-time,
        priority: priority,
        acknowledged: false
      }
    )
    
    (ok true)
  )
)

;; Authorize an inspector
(define-public (authorize-inspector 
    (inspector principal) 
    (agency (string-ascii 50)) 
    (jurisdiction (string-ascii 100))
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set inspector-permissions
      { inspector: inspector }
      { 
        authorized: true,
        agency: agency,
        jurisdiction: jurisdiction
      }
    )
    
    (ok true)
  )
)

;; Schedule inspection
(define-public (schedule-inspection (license-id uint) (inspection-date uint))
  (let (
    (current-summary (map-get? license-compliance-summary { license-id: license-id }))
  )
    (asserts! (or (is-eq tx-sender contract-owner)
                  (default-to false (get authorized (map-get? inspector-permissions { inspector: tx-sender })))) err-unauthorized)
    
    (map-set license-compliance-summary
      { license-id: license-id }
      (merge (default-to {
        current-status: status-compliant,
        total-violations: u0,
        resolved-violations: u0,
        pending-violations: u0,
        last-inspection: u0,
        next-inspection: inspection-date
      } current-summary) { next-inspection: inspection-date })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get compliance record
(define-read-only (get-compliance-record (license-id uint) (record-id uint))
  (map-get? compliance-records { license-id: license-id, record-id: record-id })
)

;; Get license compliance summary
(define-read-only (get-license-compliance (license-id uint))
  (map-get? license-compliance-summary { license-id: license-id })
)

;; Get agency coordination
(define-read-only (get-agency-coordination (from-agency (string-ascii 50)) (to-agency (string-ascii 50)) (license-id uint))
  (map-get? agency-coordination { from-agency: from-agency, to-agency: to-agency, license-id: license-id })
)

;; Check if inspector is authorized
(define-read-only (is-inspector-authorized (inspector principal))
  (default-to false (get authorized (map-get? inspector-permissions { inspector: inspector })))
)

;; Get total violations
(define-read-only (get-total-violations)
  (var-get total-violations)
)

;; Get next record ID
(define-read-only (get-next-record-id)
  (var-get next-record-id)
)

