;; ComplianceReporting - Data Aggregator Contract
;; Collects and organizes transaction data for compliance reporting with automated regulatory monitoring

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_TRANSACTION_NOT_FOUND (err u404))
(define-constant ERR_REPORT_NOT_FOUND (err u405))
(define-constant ERR_INVALID_DATA (err u400))
(define-constant ERR_INSTITUTION_NOT_REGISTERED (err u406))
(define-constant ERR_REGULATORY_VIOLATION (err u407))
(define-constant ERR_REPORT_ALREADY_EXISTS (err u403))

;; Data structures
(define-map financial-institutions
  { institution-id: (string-ascii 50) }
  {
    name: (string-ascii 100),
    institution-type: (string-ascii 30),
    registration-number: (string-ascii 50),
    regulator: (string-ascii 50),
    compliance-officer: principal,
    registration-date: uint,
    status: (string-ascii 20),
    risk-rating: (string-ascii 10)
  }
)

(define-map transaction-data
  { transaction-id: (string-ascii 64) }
  {
    institution-id: (string-ascii 50),
    transaction-type: (string-ascii 30),
    amount: uint,
    currency: (string-ascii 10),
    counterparty: (string-ascii 100),
    transaction-date: uint,
    reporting-date: uint,
    category: (string-ascii 30),
    risk-score: uint,
    flags: (list 5 (string-ascii 20)),
    compliance-status: (string-ascii 20)
  }
)

(define-map regulatory-reports
  { report-id: (string-ascii 64) }
  {
    institution-id: (string-ascii 50),
    report-type: (string-ascii 50),
    reporting-period: (string-ascii 20),
    generated-date: uint,
    submission-deadline: uint,
    status: (string-ascii 20),
    regulator: (string-ascii 50),
    total-transactions: uint,
    total-amount: uint,
    compliance-score: uint,
    violations-count: uint
  }
)

(define-map compliance-thresholds
  { threshold-id: (string-ascii 50) }
  {
    regulation: (string-ascii 50),
    threshold-type: (string-ascii 30),
    amount-limit: uint,
    frequency-limit: uint,
    time-period: uint,
    severity: (string-ascii 10),
    auto-report: bool
  }
)

(define-map audit-trail
  { audit-id: uint }
  {
    institution-id: (string-ascii 50),
    action-type: (string-ascii 30),
    entity-id: (string-ascii 64),
    timestamp: uint,
    performed-by: principal,
    details: (string-ascii 200),
    impact-level: (string-ascii 10)
  }
)

(define-map regulatory-alerts
  { alert-id: uint }
  {
    institution-id: (string-ascii 50),
    alert-type: (string-ascii 30),
    severity: (string-ascii 10),
    regulation-violated: (string-ascii 50),
    threshold-breached: (string-ascii 50),
    amount-involved: uint,
    alert-date: uint,
    status: (string-ascii 20),
    resolution-date: (optional uint)
  }
)

;; Data variables
(define-data-var next-audit-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-institutions uint u0)
(define-data-var total-transactions uint u0)
(define-data-var total-reports uint u0)
(define-data-var compliance-threshold-count uint u0)

;; Private functions
(define-private (is-registered-institution (institution-id (string-ascii 50)))
  (match (map-get? financial-institutions { institution-id: institution-id })
    institution-info (is-eq (get status institution-info) "active")
    false
  )
)

(define-private (is-compliance-officer (institution-id (string-ascii 50)) (user principal))
  (match (map-get? financial-institutions { institution-id: institution-id })
    institution-info (is-eq (get compliance-officer institution-info) user)
    false
  )
)

(define-private (check-regulatory-thresholds (transaction-data-info { institution-id: (string-ascii 50), amount: uint, transaction-type: (string-ascii 30) }))
  (let
    (
      (amount (get amount transaction-data-info))
      (tx-type (get transaction-type transaction-data-info))
      (institution (get institution-id transaction-data-info))
    )
    ;; Simplified threshold check - in reality would check multiple thresholds
    (if (>= amount u10000) ;; $10,000 threshold for large cash transactions
      (create-regulatory-alert institution "large-transaction" "medium" "BSA" "cash-reporting" amount)
      u0
    )
  )
)

(define-private (create-regulatory-alert 
  (institution-id (string-ascii 50)) 
  (alert-type (string-ascii 30)) 
  (severity (string-ascii 10))
  (regulation (string-ascii 50))
  (threshold (string-ascii 50))
  (amount uint)
)
  (let
    (
      (alert-id (var-get next-alert-id))
    )
    (map-set regulatory-alerts
      { alert-id: alert-id }
      {
        institution-id: institution-id,
        alert-type: alert-type,
        severity: severity,
        regulation-violated: regulation,
        threshold-breached: threshold,
        amount-involved: amount,
        alert-date: stacks-block-height,
        status: "active",
        resolution-date: none
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    alert-id
  )
)

(define-private (create-audit-entry 
  (institution-id (string-ascii 50))
  (action (string-ascii 30))
  (entity-id (string-ascii 64))
  (details (string-ascii 200))
  (impact (string-ascii 10))
)
  (let
    (
      (audit-id (var-get next-audit-id))
    )
    (map-set audit-trail
      { audit-id: audit-id }
      {
        institution-id: institution-id,
        action-type: action,
        entity-id: entity-id,
        timestamp: stacks-block-height,
        performed-by: tx-sender,
        details: details,
        impact-level: impact
      }
    )
    (var-set next-audit-id (+ audit-id u1))
    audit-id
  )
)

(define-private (calculate-compliance-score (institution-id (string-ascii 50)) (tx-count uint) (violations uint))
  (if (is-eq violations u0)
    u100
    (let
      (
        (violation-rate (/ (* violations u100) tx-count))
      )
      (if (<= violation-rate u5) ;; Less than 5% violation rate
        (- u100 (* violation-rate u2)) ;; Reduce score by 2x violation rate
        u50 ;; Poor compliance score for high violation rates
      )
    )
  )
)

;; Public functions
(define-public (register-institution
  (institution-id (string-ascii 50))
  (name (string-ascii 100))
  (institution-type (string-ascii 30))
  (registration-number (string-ascii 50))
  (regulator (string-ascii 50))
  (compliance-officer principal)
)
  (begin
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender compliance-officer)) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? financial-institutions { institution-id: institution-id })) ERR_REPORT_ALREADY_EXISTS)
    
    (map-set financial-institutions
      { institution-id: institution-id }
      {
        name: name,
        institution-type: institution-type,
        registration-number: registration-number,
        regulator: regulator,
        compliance-officer: compliance-officer,
        registration-date: stacks-block-height,
        status: "active",
        risk-rating: "medium"
      }
    )
    
    (create-audit-entry institution-id "registration" institution-id "Institution registered for compliance reporting" "high")
    (var-set total-institutions (+ (var-get total-institutions) u1))
    (ok institution-id)
  )
)

(define-public (record-transaction
  (transaction-id (string-ascii 64))
  (institution-id (string-ascii 50))
  (transaction-type (string-ascii 30))
  (amount uint)
  (currency (string-ascii 10))
  (counterparty (string-ascii 100))
  (category (string-ascii 30))
  (flags (list 5 (string-ascii 20)))
)
  (let
    (
      (institution-info (unwrap! (map-get? financial-institutions { institution-id: institution-id }) ERR_INSTITUTION_NOT_REGISTERED))
      (risk-score (if (>= amount u50000) u8 (if (>= amount u10000) u5 u2))) ;; Simple risk scoring
      (tx-data { institution-id: institution-id, amount: amount, transaction-type: transaction-type })
    )
    (asserts! (is-registered-institution institution-id) ERR_INSTITUTION_NOT_REGISTERED)
    (asserts! (or (is-compliance-officer institution-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_DATA)
    
    (map-set transaction-data
      { transaction-id: transaction-id }
      {
        institution-id: institution-id,
        transaction-type: transaction-type,
        amount: amount,
        currency: currency,
        counterparty: counterparty,
        transaction-date: stacks-block-height,
        reporting-date: stacks-block-height,
        category: category,
        risk-score: risk-score,
        flags: flags,
        compliance-status: "compliant"
      }
    )
    
    ;; Check regulatory thresholds
    (check-regulatory-thresholds tx-data)
    
    (create-audit-entry institution-id "transaction" transaction-id "Transaction recorded for compliance monitoring" "medium")
    (var-set total-transactions (+ (var-get total-transactions) u1))
    (ok transaction-id)
  )
)

(define-public (generate-compliance-report
  (report-id (string-ascii 64))
  (institution-id (string-ascii 50))
  (report-type (string-ascii 50))
  (reporting-period (string-ascii 20))
  (submission-deadline uint)
  (regulator (string-ascii 50))
)
  (let
    (
      (institution-info (unwrap! (map-get? financial-institutions { institution-id: institution-id }) ERR_INSTITUTION_NOT_REGISTERED))
      (mock-total-transactions u100) ;; In reality, would aggregate from transaction data
      (mock-total-amount u1000000) ;; In reality, would sum from transaction data
      (mock-violations u2) ;; In reality, would count from alerts/violations
      (compliance-score (calculate-compliance-score institution-id mock-total-transactions mock-violations))
    )
    (asserts! (is-registered-institution institution-id) ERR_INSTITUTION_NOT_REGISTERED)
    (asserts! (or (is-compliance-officer institution-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (> submission-deadline stacks-block-height) ERR_INVALID_DATA)
    
    (map-set regulatory-reports
      { report-id: report-id }
      {
        institution-id: institution-id,
        report-type: report-type,
        reporting-period: reporting-period,
        generated-date: stacks-block-height,
        submission-deadline: submission-deadline,
        status: "generated",
        regulator: regulator,
        total-transactions: mock-total-transactions,
        total-amount: mock-total-amount,
        compliance-score: compliance-score,
        violations-count: mock-violations
      }
    )
    
    (create-audit-entry institution-id "report-generation" report-id "Compliance report generated" "high")
    (var-set total-reports (+ (var-get total-reports) u1))
    (ok report-id)
  )
)

(define-public (submit-report
  (report-id (string-ascii 64))
  (submission-confirmation (string-ascii 100))
)
  (let
    (
      (report-info (unwrap! (map-get? regulatory-reports { report-id: report-id }) ERR_REPORT_NOT_FOUND))
      (institution-id (get institution-id report-info))
    )
    (asserts! (or (is-compliance-officer institution-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status report-info) "generated") ERR_INVALID_DATA)
    
    (map-set regulatory-reports
      { report-id: report-id }
      (merge report-info {
        status: "submitted"
      })
    )
    
    (create-audit-entry institution-id "report-submission" report-id submission-confirmation "high")
    (ok true)
  )
)

(define-public (set-compliance-threshold
  (threshold-id (string-ascii 50))
  (regulation (string-ascii 50))
  (threshold-type (string-ascii 30))
  (amount-limit uint)
  (frequency-limit uint)
  (time-period uint)
  (severity (string-ascii 10))
  (auto-report bool)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set compliance-thresholds
      { threshold-id: threshold-id }
      {
        regulation: regulation,
        threshold-type: threshold-type,
        amount-limit: amount-limit,
        frequency-limit: frequency-limit,
        time-period: time-period,
        severity: severity,
        auto-report: auto-report
      }
    )
    
    (var-set compliance-threshold-count (+ (var-get compliance-threshold-count) u1))
    (ok threshold-id)
  )
)

(define-public (resolve-alert (alert-id uint) (resolution-notes (string-ascii 200)))
  (let
    (
      (alert-info (unwrap! (map-get? regulatory-alerts { alert-id: alert-id }) ERR_REPORT_NOT_FOUND))
      (institution-id (get institution-id alert-info))
    )
    (asserts! (or (is-compliance-officer institution-id tx-sender) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status alert-info) "active") ERR_INVALID_DATA)
    
    (map-set regulatory-alerts
      { alert-id: alert-id }
      (merge alert-info {
        status: "resolved",
        resolution-date: (some stacks-block-height)
      })
    )
    
    (create-audit-entry institution-id "alert-resolution" (int-to-ascii alert-id) resolution-notes "medium")
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-institution-info (institution-id (string-ascii 50)))
  (map-get? financial-institutions { institution-id: institution-id })
)

(define-read-only (get-transaction-data (transaction-id (string-ascii 64)))
  (map-get? transaction-data { transaction-id: transaction-id })
)

(define-read-only (get-report-info (report-id (string-ascii 64)))
  (map-get? regulatory-reports { report-id: report-id })
)

(define-read-only (get-alert-info (alert-id uint))
  (map-get? regulatory-alerts { alert-id: alert-id })
)

(define-read-only (get-audit-entry (audit-id uint))
  (map-get? audit-trail { audit-id: audit-id })
)

(define-read-only (get-compliance-threshold (threshold-id (string-ascii 50)))
  (map-get? compliance-thresholds { threshold-id: threshold-id })
)

(define-read-only (get-institution-compliance-summary (institution-id (string-ascii 50)))
  (match (map-get? financial-institutions { institution-id: institution-id })
    institution-info
      (some {
        institution-name: (get name institution-info),
        status: (get status institution-info),
        risk-rating: (get risk-rating institution-info),
        registration-date: (get registration-date institution-info),
        regulator: (get regulator institution-info)
      })
    none
  )
)

(define-read-only (get-system-statistics)
  {
    total-institutions: (var-get total-institutions),
    total-transactions: (var-get total-transactions),
    total-reports: (var-get total-reports),
    total-thresholds: (var-get compliance-threshold-count),
    next-audit-id: (var-get next-audit-id),
    next-alert-id: (var-get next-alert-id)
  }
)

(define-read-only (validate-compliance-status (institution-id (string-ascii 50)) (transaction-amount uint))
  (match (map-get? financial-institutions { institution-id: institution-id })
    institution-info
      (some {
        compliant: (is-eq (get status institution-info) "active"),
        requires-reporting: (>= transaction-amount u10000),
        risk-level: (if (>= transaction-amount u50000) "high" 
                    (if (>= transaction-amount u10000) "medium" "low")),
        institution-status: (get status institution-info)
      })
    none
  )
)

;; title: data-aggregator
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

