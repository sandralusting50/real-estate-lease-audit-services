(define-map leases
  { lease-id: uint }
  {
    tenant-principal: principal,
    landlord-principal: principal,
    monthly-rent: uint,
    audit-status: (string-ascii 20),
    total-payments-verified: uint,
    error-count: uint,
    recovery-amount: uint,
    audit-date: uint
  }
)

(define-map payments
  { lease-id: uint, payment-id: uint }
  {
    payment-amount: uint,
    payment-date: uint,
    verified: bool,
    auditor-principal: principal
  }
)

(define-map auditors
  { auditor-principal: principal }
  {
    verified: bool,
    audit-count: uint,
    active: bool
  }
)

(define-data-var total-leases uint u0)
(define-data-var total-recoveries uint u0)

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_LEASE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_RENT (err u102))
(define-constant ERR_AUDITOR_NOT_VERIFIED (err u103))
(define-constant ERR_PAYMENT_NOT_FOUND (err u104))

(define-public (register-auditor)
  (ok (map-set auditors
    { auditor-principal: tx-sender }
    {
      verified: true,
      audit-count: u0,
      active: true
    }
  ))
)

(define-public (create-lease 
  (lease-id uint)
  (tenant principal)
  (landlord principal)
  (monthly-rent uint)
)
  (if (> monthly-rent u0)
    (begin
      (map-set leases
        { lease-id: lease-id }
        {
          tenant-principal: tenant,
          landlord-principal: landlord,
          monthly-rent: monthly-rent,
          audit-status: "pending",
          total-payments-verified: u0,
          error-count: u0,
          recovery-amount: u0,
          audit-date: u0
        }
      )
      (var-set total-leases (+ (var-get total-leases) u1))
      (ok lease-id)
    )
    ERR_INVALID_RENT
  )
)

(define-public (verify-payment
  (lease-id uint)
  (payment-id uint)
  (amount uint)
  (payment-date uint)
)
  (let ((auditor-data (map-get? auditors { auditor-principal: tx-sender })))
    (if (is-some auditor-data)
      (if (is-some (map-get? leases { lease-id: lease-id }))
        (begin
          (map-set payments
            { lease-id: lease-id, payment-id: payment-id }
            {
              payment-amount: amount,
              payment-date: payment-date,
              verified: true,
              auditor-principal: tx-sender
            }
          )
          (ok true)
        )
        ERR_LEASE_NOT_FOUND
      )
      ERR_AUDITOR_NOT_VERIFIED
    )
  )
)

(define-public (identify-error
  (lease-id uint)
  (error-type (string-ascii 30))
)
  (let ((lease-opt (map-get? leases { lease-id: lease-id })))
    (if (is-some lease-opt)
      (let ((lease (unwrap-panic lease-opt)))
        (map-set leases
          { lease-id: lease-id }
          (merge lease {
            error-count: (+ (get error-count lease) u1)
          })
        )
        (ok (get error-count lease))
      )
      ERR_LEASE_NOT_FOUND
    )
  )
)

(define-public (process-recovery
  (lease-id uint)
  (recovery-amount uint)
)
  (if (is-some (map-get? leases { lease-id: lease-id }))
    (let ((lease (unwrap-panic (map-get? leases { lease-id: lease-id }))))
      (map-set leases
        { lease-id: lease-id }
        (merge lease {
          recovery-amount: (+ (get recovery-amount lease) recovery-amount),
          audit-status: "completed"
        })
      )
      (var-set total-recoveries (+ (var-get total-recoveries) recovery-amount))
      (ok recovery-amount)
    )
    ERR_LEASE_NOT_FOUND
  )
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-payment (lease-id uint) (payment-id uint))
  (map-get? payments { lease-id: lease-id, payment-id: payment-id })
)

(define-read-only (get-auditor-status (auditor-principal principal))
  (map-get? auditors { auditor-principal: auditor-principal })
)

(define-read-only (get-total-leases)
  (var-get total-leases)
)

(define-read-only (get-total-recoveries)
  (var-get total-recoveries)
)

