(define-map customers
  { customer-id: uint }
  {
    customer-principal: principal,
    registration-date: uint,
    segment: (string-ascii 50),
    lifecycle-stage: (string-ascii 30),
    ltv-score: uint
  }
)

(define-map touchpoints
  { touchpoint-id: uint }
  {
    customer-id: uint,
    touchpoint-date: uint,
    channel: (string-ascii 50),
    touchpoint-type: (string-ascii 100),
    satisfaction-rating: uint
  }
)

(define-map path-analysis
  { path-id: uint }
  {
    customer-id: uint,
    analysis-date: uint,
    total-touchpoints: uint,
    conversion-achieved: bool,
    path-efficiency-score: uint
  }
)

(define-map friction-points
  { friction-id: uint }
  {
    customer-id: uint,
    identified-date: uint,
    friction-description: (string-ascii 200),
    channel-affected: (string-ascii 50),
    severity-score: uint,
    resolution-status: (string-ascii 20)
  }
)

(define-map optimization-recommendations
  { recommendation-id: uint }
  {
    customer-id: uint,
    recommendation-date: uint,
    optimization-area: (string-ascii 100),
    recommendation-text: (string-ascii 200),
    expected-impact: uint,
    implementation-status: (string-ascii 20)
  }
)

(define-data-var customer-counter uint u0)
(define-data-var touchpoint-counter uint u0)
(define-data-var path-counter uint u0)
(define-data-var friction-counter uint u0)
(define-data-var recommendation-counter uint u0)

(define-public (register-customer (segment (string-ascii 50)))
  (let ((customer-id (+ (var-get customer-counter) u1)))
    (map-insert customers
      { customer-id: customer-id }
      {
        customer-principal: tx-sender,
        registration-date: u0,
        segment: segment,
        lifecycle-stage: "awareness",
        ltv-score: u0
      }
    )
    (var-set customer-counter customer-id)
    (ok customer-id)
  )
)

(define-public (record-touchpoint (customer-id uint) (channel (string-ascii 50)) (tp-type (string-ascii 100)) (satisfaction uint))
  (let ((touchpoint-id (+ (var-get touchpoint-counter) u1)))
    (if (<= satisfaction u100)
      (match (map-get? customers { customer-id: customer-id })
        customer (begin
          (map-insert touchpoints
            { touchpoint-id: touchpoint-id }
            {
              customer-id: customer-id,
              touchpoint-date: u0,
              channel: channel,
              touchpoint-type: tp-type,
              satisfaction-rating: satisfaction
            }
          )
          (var-set touchpoint-counter touchpoint-id)
          (ok touchpoint-id)
        )
        (err ERR_CUSTOMER_NOT_FOUND)
      )
      (err ERR_INVALID_SATISFACTION_SCORE)
    )
  )
)

(define-public (analyze-customer-path (customer-id uint) (total-tps uint) (converted bool))
  (let ((path-id (+ (var-get path-counter) u1)))
    (match (map-get? customers { customer-id: customer-id })
      customer (begin
        (let ((efficiency (if (> total-tps u0) (/ u100 total-tps) u100)))
          (map-insert path-analysis
            { path-id: path-id }
            {
              customer-id: customer-id,
              analysis-date: u0,
              total-touchpoints: total-tps,
              conversion-achieved: converted,
              path-efficiency-score: efficiency
            }
          )
          (var-set path-counter path-id)
          (ok path-id)
        )
      )
      (err ERR_CUSTOMER_NOT_FOUND)
    )
  )
)

(define-public (identify-friction-point (customer-id uint) (description (string-ascii 200)) (channel (string-ascii 50)) (severity uint))
  (let ((friction-id (+ (var-get friction-counter) u1)))
    (if (<= severity u100)
      (match (map-get? customers { customer-id: customer-id })
        customer (begin
          (map-insert friction-points
            { friction-id: friction-id }
            {
              customer-id: customer-id,
              identified-date: u0,
              friction-description: description,
              channel-affected: channel,
              severity-score: severity,
              resolution-status: "identified"
            }
          )
          (var-set friction-counter friction-id)
          (ok friction-id)
        )
        (err ERR_CUSTOMER_NOT_FOUND)
      )
      (err ERR_INVALID_SEVERITY_SCORE)
    )
  )
)

(define-public (update-friction-resolution (friction-id uint) (status (string-ascii 20)))
  (match (map-get? friction-points { friction-id: friction-id })
    friction (begin
      (map-set friction-points
        { friction-id: friction-id }
        (merge friction { resolution-status: status })
      )
      (ok true)
    )
    (err ERR_FRICTION_NOT_FOUND)
  )
)

(define-public (generate-optimization-recommendation (customer-id uint) (area (string-ascii 100)) (text (string-ascii 200)) (impact uint))
  (let ((recommendation-id (+ (var-get recommendation-counter) u1)))
    (if (<= impact u100)
      (match (map-get? customers { customer-id: customer-id })
        customer (begin
          (map-insert optimization-recommendations
            { recommendation-id: recommendation-id }
            {
              customer-id: customer-id,
              recommendation-date: u0,
              optimization-area: area,
              recommendation-text: text,
              expected-impact: impact,
              implementation-status: "proposed"
            }
          )
          (var-set recommendation-counter recommendation-id)
          (ok recommendation-id)
        )
        (err ERR_CUSTOMER_NOT_FOUND)
      )
      (err ERR_INVALID_IMPACT_SCORE)
    )
  )
)

(define-read-only (get-customer (customer-id uint))
  (map-get? customers { customer-id: customer-id })
)

(define-read-only (get-touchpoint (touchpoint-id uint))
  (map-get? touchpoints { touchpoint-id: touchpoint-id })
)

(define-read-only (get-path (path-id uint))
  (map-get? path-analysis { path-id: path-id })
)

(define-read-only (get-friction (friction-id uint))
  (map-get? friction-points { friction-id: friction-id })
)

(define-read-only (get-recommendation (recommendation-id uint))
  (map-get? optimization-recommendations { recommendation-id: recommendation-id })
)

(define-constant ERR_CUSTOMER_NOT_FOUND (err u1))
(define-constant ERR_FRICTION_NOT_FOUND (err u2))
(define-constant ERR_INVALID_SATISFACTION_SCORE (err u3))
(define-constant ERR_INVALID_SEVERITY_SCORE (err u4))
(define-constant ERR_INVALID_IMPACT_SCORE (err u5))
