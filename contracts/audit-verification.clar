
(define-data-var contract-owner principal tx-sender)
(define-data-var audit-active bool true)

(define-map policies
  { policy-id: uint }
  {
    client-principal: principal,
    policy-number: (string-ascii 30),
    current-premium: uint,
    exposure-value: uint,
    audit-completed: bool
  }
)

(define-map exposure-reviews
  { policy-id: uint }
  {
    review-date: uint,
    exposure-details: (string-ascii 100),
    adjustment-recommended: bool,
    reviewer-principal: principal
  }
)

(define-map rating-analysis
  { policy-id: uint }
  {
    base-rate: uint,
    rating-factors: (string-ascii 50),
    calculated-premium: uint,
    variance-percentage: uint
  }
)

(define-map adjustments
  { adjustment-id: uint }
  {
    policy-id: uint,
    adjustment-amount: int,
    adjustment-reason: (string-ascii 60),
    status: (string-ascii 15),
    applied-date: uint
  }
)

(define-map audit-reports
  { report-id: uint }
  {
    policy-id: uint,
    audit-date: uint,
    findings-summary: (string-ascii 100),
    approved: bool
  }
)

(define-data-var next-policy-id uint u1)
(define-data-var next-adjustment-id uint u1)
(define-data-var next-report-id uint u1)

(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-AUDIT-INACTIVE (err u101))
(define-constant ERR-POLICY-NOT-FOUND (err u102))
(define-constant ERR-INVALID-ADJUSTMENT (err u103))
(define-constant ERR-REVIEW-NOT-FOUND (err u104))

(define-public (register-policy (policy-number (string-ascii 30)) (current-premium uint) (exposure-value uint))
  (begin
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (asserts! (> current-premium u0) (err u105))
    (map-set policies
      { policy-id: (var-get next-policy-id) }
      {
        client-principal: tx-sender,
        policy-number: policy-number,
        current-premium: current-premium,
        exposure-value: exposure-value,
        audit-completed: false
      }
    )
    (var-set next-policy-id (+ (var-get next-policy-id) u1))
    (ok (var-get next-policy-id))
  )
)

(define-public (submit-exposure-review (policy-id uint) (exposure-details (string-ascii 100)) (adjustment-recommended bool))
  (begin
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (asserts! (is-some (map-get? policies { policy-id: policy-id })) ERR-POLICY-NOT-FOUND)
    (map-set exposure-reviews
      { policy-id: policy-id }
      {
        review-date: burn-block-height,
        exposure-details: exposure-details,
        adjustment-recommended: adjustment-recommended,
        reviewer-principal: tx-sender
      }
    )
    (ok true)
  )
)

(define-public (analyze-rating (policy-id uint) (base-rate uint) (rating-factors (string-ascii 50)) (calculated-premium uint))
  (begin
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (asserts! (is-some (map-get? policies { policy-id: policy-id })) ERR-POLICY-NOT-FOUND)
    (let ((policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND)))
      (let ((current (get current-premium policy))
            (variance (if (>= calculated-premium current) (- calculated-premium current) (- current calculated-premium))))
        (let ((variance-pct (if (> current u0) (/ (* variance u100) current) u0)))
          (map-set rating-analysis
            { policy-id: policy-id }
            {
              base-rate: base-rate,
              rating-factors: rating-factors,
              calculated-premium: calculated-premium,
              variance-percentage: variance-pct
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (apply-adjustment (policy-id uint) (adjustment-amount int) (adjustment-reason (string-ascii 60)))
  (begin
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (asserts! (is-some (map-get? policies { policy-id: policy-id })) ERR-POLICY-NOT-FOUND)
    (map-set adjustments
      { adjustment-id: (var-get next-adjustment-id) }
      {
        policy-id: policy-id,
        adjustment-amount: adjustment-amount,
        adjustment-reason: adjustment-reason,
        status: "pending",
        applied-date: burn-block-height
      }
    )
    (var-set next-adjustment-id (+ (var-get next-adjustment-id) u1))
    (ok (var-get next-adjustment-id))
  )
)

(define-public (approve-adjustment (adjustment-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-OWNER)
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (let ((adj (unwrap! (map-get? adjustments { adjustment-id: adjustment-id }) (err u106))))
      (map-set adjustments
        { adjustment-id: adjustment-id }
        {
          policy-id: (get policy-id adj),
          adjustment-amount: (get adjustment-amount adj),
          adjustment-reason: (get adjustment-reason adj),
          status: "approved",
          applied-date: (get applied-date adj)
        }
      )
      (ok true)
    )
  )
)

(define-public (generate-audit-report (policy-id uint) (findings-summary (string-ascii 100)))
  (begin
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (asserts! (is-some (map-get? policies { policy-id: policy-id })) ERR-POLICY-NOT-FOUND)
    (map-set audit-reports
      { report-id: (var-get next-report-id) }
      {
        policy-id: policy-id,
        audit-date: burn-block-height,
        findings-summary: findings-summary,
        approved: false
      }
    )
    (var-set next-report-id (+ (var-get next-report-id) u1))
    (ok (var-get next-report-id))
  )
)

(define-public (approve-report (report-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-OWNER)
    (asserts! (is-eq (var-get audit-active) true) ERR-AUDIT-INACTIVE)
    (let ((report (unwrap! (map-get? audit-reports { report-id: report-id }) (err u107))))
      (map-set audit-reports
        { report-id: report-id }
        {
          policy-id: (get policy-id report),
          audit-date: (get audit-date report),
          findings-summary: (get findings-summary report),
          approved: true
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-policy-info (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-exposure-review (policy-id uint))
  (map-get? exposure-reviews { policy-id: policy-id })
)

(define-read-only (get-rating-analysis (policy-id uint))
  (map-get? rating-analysis { policy-id: policy-id })
)

(define-read-only (get-adjustment (adjustment-id uint))
  (map-get? adjustments { adjustment-id: adjustment-id })
)

(define-read-only (get-audit-report (report-id uint))
  (map-get? audit-reports { report-id: report-id })
)

