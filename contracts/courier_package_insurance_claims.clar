;; title: courier_package_insurance_claims
;; version: 1.0.0
;; summary: Smart contract for Courier Package Insurance Claims

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-CLAIMED u409)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-CLAIM-EXPIRED u410)

(define-data-var next-claim-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map packages
  { package-id: uint }
  {
    sender: principal,
    recipient: principal,
    declared-value: uint,
    coverage-amount: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map insurance-claims
  { claim-id: uint }
  {
    package-id: uint,
    claimant: principal,
    claim-amount: uint,
    reason: (string-ascii 100),
    status: (string-ascii 20),
    created-at: uint,
    approved-at: (optional uint)
  }
)

(define-map claim-payouts
  { claim-id: uint }
  { amount: uint, paid-at: uint }
)

(define-public (register-package (package-id uint) (recipient principal) (declared-value uint))
  (let ((coverage (/ (* declared-value u95) u100)))
    (if (> declared-value u0)
      (begin
        (map-set packages
          { package-id: package-id }
          {
            sender: tx-sender,
            recipient: recipient,
            declared-value: declared-value,
            coverage-amount: coverage,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (ok package-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (file-insurance-claim (claim-id uint) (package-id uint) (claim-amount uint) (reason (string-ascii 100)))
  (let ((package (map-get? packages { package-id: package-id })))
    (if (is-some package)
      (let ((pkg (unwrap-panic package)))
        (if (<= claim-amount (get coverage-amount pkg))
          (begin
            (map-set insurance-claims
              { claim-id: claim-id }
              {
                package-id: package-id,
                claimant: tx-sender,
                claim-amount: claim-amount,
                reason: reason,
                status: "pending",
                created-at: burn-block-height,
                approved-at: none
              }
            )
            (ok claim-id)
          )
          (err ERR-INVALID-AMOUNT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (approve-claim (claim-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((claim (map-get? insurance-claims { claim-id: claim-id })))
      (if (is-some claim)
        (let ((existing-claim (unwrap-panic claim)))
          (if (is-eq (get status existing-claim) "pending")
            (begin
              (map-set insurance-claims
                { claim-id: claim-id }
                (merge existing-claim {
                  status: "approved",
                  approved-at: (some burn-block-height)
                })
              )
              (ok true)
            )
            (err ERR-ALREADY-CLAIMED)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (reject-claim (claim-id uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((claim (map-get? insurance-claims { claim-id: claim-id })))
      (if (is-some claim)
        (let ((existing-claim (unwrap-panic claim)))
          (if (is-eq (get status existing-claim) "pending")
            (begin
              (map-set insurance-claims
                { claim-id: claim-id }
                (merge existing-claim { status: "rejected" })
              )
              (ok false)
            )
            (err ERR-ALREADY-CLAIMED)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-package-details (package-id uint))
  (map-get? packages { package-id: package-id })
)

(define-read-only (get-claim-status (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-claim-payout (claim-id uint))
  (map-get? claim-payouts { claim-id: claim-id })
)
