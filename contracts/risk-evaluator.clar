(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-PRODUCTION (err u2))
(define-constant ERR-PRODUCTION-NOT-FOUND (err u3))
(define-constant ERR-INVALID-RISK (err u4))
(define-constant ERR-ASSESSMENT-LOCKED (err u5))

(define-data-var contract-owner principal tx-sender)
(define-data-var production-counter { count: uint } { count: u0 })
(define-data-var assessment-counter { count: uint } { count: u0 })

(define-map productions
  { production-id: uint }
  {
    producer: principal,
    title: (string-ascii 128),
    event-type: (string-ascii 64),
    location: (string-ascii 256),
    attendance-estimate: uint,
    start-date: uint,
    active: bool,
    risk-level: (string-ascii 32)
  }
)

(define-map risk-assessments
  { assessment-id: uint }
  {
    production-id: uint,
    assessor: principal,
    safety-score: uint,
    loss-history: (string-ascii 256),
    recommendations: (string-ascii 512),
    assessment-date: uint,
    status: (string-ascii 32)
  }
)

(define-map production-assessments
  { production-id: uint }
  { assessment-count: uint }
)

(define-public (register-production (title (string-ascii 128)) (event-type (string-ascii 64)) (location (string-ascii 256)) (attendance uint) (start-date uint))
  (let ((prod-id (+ (get count (var-get production-counter)) u1)))
    (var-set production-counter { count: prod-id })
    (map-set productions
      { production-id: prod-id }
      {
        producer: tx-sender,
        title: title,
        event-type: event-type,
        location: location,
        attendance-estimate: attendance,
        start-date: start-date,
        active: true,
        risk-level: "pending"
      }
    )
    (map-set production-assessments { production-id: prod-id } { assessment-count: u0 })
    (ok prod-id)
  )
)

(define-public (submit-risk-assessment (production-id uint) (safety-score uint) (loss-history (string-ascii 256)) (recommendations (string-ascii 512)))
  (let ((production (unwrap! (map-get? productions { production-id: production-id }) ERR-PRODUCTION-NOT-FOUND))
        (assess-count (default-to { assessment-count: u0 } (map-get? production-assessments { production-id: production-id }))))
    (if (and (get active production) (<= safety-score u100))
      (let ((assessment-id (+ (get count (var-get assessment-counter)) u1)))
        (var-set assessment-counter { count: assessment-id })
        (map-set risk-assessments
          { assessment-id: assessment-id }
          {
            production-id: production-id,
            assessor: tx-sender,
            safety-score: safety-score,
            loss-history: loss-history,
            recommendations: recommendations,
            assessment-date: burn-block-height,
            status: "submitted"
          }
        )
        (let ((updated-level (if (>= safety-score u80) "low" (if (>= safety-score u60) "medium" "high"))))
          (map-set productions
            { production-id: production-id }
            (merge production { risk-level: updated-level })
          )
        )
        (map-set production-assessments
          { production-id: production-id }
          { assessment-count: (+ (get assessment-count assess-count) u1) }
        )
        (ok assessment-id)
      )
      ERR-INVALID-RISK
    )
  )
)

(define-public (approve-assessment (assessment-id uint))
  (let ((assessment (unwrap! (map-get? risk-assessments { assessment-id: assessment-id }) ERR-INVALID-PRODUCTION)))
    (if (is-eq (get status assessment) "submitted")
      (begin
        (map-set risk-assessments
          { assessment-id: assessment-id }
          (merge assessment { status: "approved" })
        )
        (ok true)
      )
      ERR-ASSESSMENT-LOCKED
    )
  )
)

(define-public (close-production (production-id uint))
  (let ((production (unwrap! (map-get? productions { production-id: production-id }) ERR-PRODUCTION-NOT-FOUND)))
    (if (is-eq (get producer production) tx-sender)
      (begin
        (map-set productions
          { production-id: production-id }
          (merge production { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-production (production-id uint))
  (map-get? productions { production-id: production-id })
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

(define-read-only (get-production-risk-level (production-id uint))
  (let ((production (map-get? productions { production-id: production-id })))
    (match production
      prod-data (ok (get risk-level prod-data))
      (err ERR-PRODUCTION-NOT-FOUND)
    )
  )
)

