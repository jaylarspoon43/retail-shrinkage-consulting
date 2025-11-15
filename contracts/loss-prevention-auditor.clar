(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-AUDIT (err u2))
(define-constant ERR-AUDIT-NOT-FOUND (err u3))
(define-constant ERR-STORE-NOT-FOUND (err u4))
(define-constant ERR-INVALID-PERCENTAGE (err u5))

(define-data-var contract-owner principal tx-sender)
(define-data-var store-counter { count: uint } { count: u0 })
(define-data-var audit-counter { count: uint } { count: u0 })

(define-map stores
  { store-id: uint }
  {
    manager: principal,
    store-name: (string-ascii 128),
    location: (string-ascii 256),
    total-inventory-value: uint,
    audit-date: uint,
    active: bool
  }
)

(define-map audits
  { audit-id: uint }
  {
    store-id: uint,
    auditor: principal,
    shrinkage-percentage: uint,
    loss-amount: uint,
    findings: (string-ascii 512),
    recommendations: (string-ascii 512),
    audit-timestamp: uint,
    status: (string-ascii 32)
  }
)

(define-map store-audit-history
  { store-id: uint }
  { total-audits: uint, average-shrinkage: uint }
)

(define-public (register-store (store-name (string-ascii 128)) (location (string-ascii 256)) (inventory-value uint))
  (let ((store-id (+ (get count (var-get store-counter)) u1)))
    (var-set store-counter { count: store-id })
    (map-set stores
      { store-id: store-id }
      {
        manager: tx-sender,
        store-name: store-name,
        location: location,
        total-inventory-value: inventory-value,
        audit-date: burn-block-height,
        active: true
      }
    )
    (map-set store-audit-history { store-id: store-id } { total-audits: u0, average-shrinkage: u0 })
    (ok store-id)
  )
)

(define-public (submit-audit (store-id uint) (shrinkage-pct uint) (loss-amount uint) (findings (string-ascii 512)) (recommendations (string-ascii 512)))
  (let ((store (unwrap! (map-get? stores { store-id: store-id }) ERR-STORE-NOT-FOUND))
        (history (default-to { total-audits: u0, average-shrinkage: u0 } (map-get? store-audit-history { store-id: store-id }))))
    (if (and (get active store) (<= shrinkage-pct u100))
      (let ((audit-id (+ (get count (var-get audit-counter)) u1)))
        (var-set audit-counter { count: audit-id })
        (map-set audits
          { audit-id: audit-id }
          {
            store-id: store-id,
            auditor: tx-sender,
            shrinkage-percentage: shrinkage-pct,
            loss-amount: loss-amount,
            findings: findings,
            recommendations: recommendations,
            audit-timestamp: burn-block-height,
            status: "submitted"
          }
        )
        (let ((new-total (+ (get total-audits history) u1)))
          (let ((new-avg (/ (+ (* (get average-shrinkage history) (get total-audits history)) shrinkage-pct) new-total)))
            (map-set store-audit-history
              { store-id: store-id }
              { total-audits: new-total, average-shrinkage: new-avg }
            )
          )
        )
        (ok audit-id)
      )
      ERR-INVALID-PERCENTAGE
    )
  )
)

(define-public (approve-audit (audit-id uint))
  (let ((audit (unwrap! (map-get? audits { audit-id: audit-id }) ERR-AUDIT-NOT-FOUND)))
    (if (is-eq (get status audit) "submitted")
      (begin
        (map-set audits
          { audit-id: audit-id }
          (merge audit { status: "approved" })
        )
        (ok true)
      )
      ERR-INVALID-AUDIT
    )
  )
)

(define-public (deactivate-store (store-id uint))
  (let ((store (unwrap! (map-get? stores { store-id: store-id }) ERR-STORE-NOT-FOUND)))
    (if (is-eq (get manager store) tx-sender)
      (begin
        (map-set stores
          { store-id: store-id }
          (merge store { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-audit (audit-id uint))
  (map-get? audits { audit-id: audit-id })
)

(define-read-only (get-store-audit-history (store-id uint))
  (map-get? store-audit-history { store-id: store-id })
)

