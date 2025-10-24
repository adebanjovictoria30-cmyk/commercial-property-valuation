(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-not-certified (err u103))

(define-map income-analyses
  { analysis-id: uint }
  {
    property-id: (string-ascii 50),
    appraiser: principal,
    annual-income: uint,
    operating-expenses: uint,
    net-operating-income: uint,
    capitalization-rate: uint,
    analysis-date: uint
  }
)

(define-map market-comparisons
  { comparison-id: uint }
  {
    subject-property: (string-ascii 50),
    comparable-property: (string-ascii 50),
    sale-price: uint,
    square-footage: uint,
    price-per-sqft: uint,
    adjustment-factor: uint,
    comparison-date: uint
  }
)

(define-map appraisal-reports
  { report-id: uint }
  {
    property-id: (string-ascii 50),
    appraiser: principal,
    final-valuation: uint,
    confidence-level: uint,
    report-status: (string-ascii 20),
    generated-at: uint,
    certified: bool
  }
)

(define-map compliance-checks
  { check-id: uint }
  {
    report-id: uint,
    regulation-type: (string-ascii 50),
    compliant: bool,
    notes: (string-ascii 200),
    checked-at: uint,
    reviewer: principal
  }
)

(define-data-var analysis-nonce uint u0)
(define-data-var comparison-nonce uint u0)
(define-data-var report-nonce uint u0)
(define-data-var check-nonce uint u0)

(define-public (create-income-analysis (property-id (string-ascii 50)) (annual-income uint) (operating-expenses uint) (cap-rate uint))
  (let
    (
      (analysis-id (+ (var-get analysis-nonce) u1))
      (noi (- annual-income operating-expenses))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> annual-income operating-expenses) err-invalid-data)
    (map-set income-analyses
      { analysis-id: analysis-id }
      {
        property-id: property-id,
        appraiser: tx-sender,
        annual-income: annual-income,
        operating-expenses: operating-expenses,
        net-operating-income: noi,
        capitalization-rate: cap-rate,
        analysis-date: burn-block-height
      }
    )
    (var-set analysis-nonce analysis-id)
    (ok analysis-id)
  )
)

(define-public (add-market-comparison (subject-property (string-ascii 50)) (comparable-property (string-ascii 50)) (sale-price uint) (square-footage uint) (adjustment-factor uint))
  (let
    (
      (comparison-id (+ (var-get comparison-nonce) u1))
      (price-per-sqft (/ sale-price square-footage))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> square-footage u0) err-invalid-data)
    (map-set market-comparisons
      { comparison-id: comparison-id }
      {
        subject-property: subject-property,
        comparable-property: comparable-property,
        sale-price: sale-price,
        square-footage: square-footage,
        price-per-sqft: price-per-sqft,
        adjustment-factor: adjustment-factor,
        comparison-date: burn-block-height
      }
    )
    (var-set comparison-nonce comparison-id)
    (ok comparison-id)
  )
)

(define-public (generate-appraisal-report (property-id (string-ascii 50)) (final-valuation uint) (confidence-level uint))
  (let
    (
      (report-id (+ (var-get report-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= confidence-level u100) err-invalid-data)
    (map-set appraisal-reports
      { report-id: report-id }
      {
        property-id: property-id,
        appraiser: tx-sender,
        final-valuation: final-valuation,
        confidence-level: confidence-level,
        report-status: "draft",
        generated-at: burn-block-height,
        certified: false
      }
    )
    (var-set report-nonce report-id)
    (ok report-id)
  )
)

(define-public (certify-report (report-id uint))
  (let
    (
      (report (unwrap! (map-get? appraisal-reports { report-id: report-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set appraisal-reports
      { report-id: report-id }
      (merge report {
        report-status: "certified",
        certified: true
      })
    )
    (ok true)
  )
)

(define-public (perform-compliance-check (report-id uint) (regulation-type (string-ascii 50)) (compliant bool) (notes (string-ascii 200)))
  (let
    (
      (check-id (+ (var-get check-nonce) u1))
      (report (unwrap! (map-get? appraisal-reports { report-id: report-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set compliance-checks
      { check-id: check-id }
      {
        report-id: report-id,
        regulation-type: regulation-type,
        compliant: compliant,
        notes: notes,
        checked-at: burn-block-height,
        reviewer: tx-sender
      }
    )
    (var-set check-nonce check-id)
    (ok check-id)
  )
)

(define-read-only (get-income-analysis (analysis-id uint))
  (map-get? income-analyses { analysis-id: analysis-id })
)

(define-read-only (get-market-comparison (comparison-id uint))
  (map-get? market-comparisons { comparison-id: comparison-id })
)

(define-read-only (get-appraisal-report (report-id uint))
  (map-get? appraisal-reports { report-id: report-id })
)

(define-read-only (get-compliance-check (check-id uint))
  (map-get? compliance-checks { check-id: check-id })
)

(define-read-only (calculate-valuation-from-noi (noi uint) (cap-rate uint))
  (ok (/ (* noi u100) cap-rate))
)
