;; title: crop_insurance_claim_processing
;; version: 1.0.0
;; summary: Smart contract for Crop Insurance Claim Processing

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-CLAIM u422)
(define-constant ERR-CLAIM-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u400)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant CLAIM-PENDING u0)
(define-constant CLAIM-APPROVED u1)
(define-constant CLAIM-REJECTED u2)
(define-constant CLAIM-PAID u3)

(define-map policies
  { policy-id: uint }
  {
    farmer: principal,
    crop-type: (string-ascii 30),
    coverage-amount: uint,
    premium-paid: uint,
    created-at: uint,
    active: bool
  }
)

(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    farmer: principal,
    damage-percentage: uint,
    claim-amount: uint,
    status: uint,
    submitted-at: uint,
    approved-at: uint
  }
)

(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var contract-balance uint u0)

(define-public (create-policy (crop-type (string-ascii 30)) (coverage-amount uint) (premium uint))
  (let ((policy-id (var-get next-policy-id)))
    (map-set policies
      { policy-id: policy-id }
      {
        farmer: tx-sender,
        crop-type: crop-type,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (var-set contract-balance (+ (var-get contract-balance) premium))
    (ok policy-id)
  )
)

(define-public (submit-claim (policy-id uint) (damage-percentage uint))
  (let ((claim-id (var-get next-claim-id)) (policy (map-get? policies { policy-id: policy-id })))
    (if (is-none policy)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get farmer (unwrap! policy (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (or (< damage-percentage u1) (> damage-percentage u100))
          (err ERR-INVALID-CLAIM)
          (let ((policy-data (unwrap! policy (err ERR-NOT-FOUND))) (claim-amount (/ (* (get coverage-amount policy-data) damage-percentage) u100)))
            (map-set claims
              { claim-id: claim-id }
              {
                policy-id: policy-id,
                farmer: tx-sender,
                damage-percentage: damage-percentage,
                claim-amount: claim-amount,
                status: CLAIM-PENDING,
                submitted-at: burn-block-height,
                approved-at: u0
              }
            )
            (var-set next-claim-id (+ claim-id u1))
            (ok claim-id)
          )
        )
      )
    )
  )
)

(define-public (approve-claim (claim-id uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (if (is-none claim)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender CONTRACT-OWNER))
        (err ERR-UNAUTHORIZED)
        (let ((claim-data (unwrap! claim (err ERR-NOT-FOUND))))
          (if (not (is-eq (get status claim-data) CLAIM-PENDING))
            (err ERR-INVALID-CLAIM)
            (begin
              (map-set claims
                { claim-id: claim-id }
                (merge claim-data { status: CLAIM-APPROVED, approved-at: burn-block-height })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (pay-claim (claim-id uint))
  (let ((claim (map-get? claims { claim-id: claim-id })))
    (if (is-none claim)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender CONTRACT-OWNER))
        (err ERR-UNAUTHORIZED)
        (let ((claim-data (unwrap! claim (err ERR-NOT-FOUND))))
          (if (not (is-eq (get status claim-data) CLAIM-APPROVED))
            (err ERR-INVALID-CLAIM)
            (if (< (var-get contract-balance) (get claim-amount claim-data))
              (err ERR-INSUFFICIENT-BALANCE)
              (begin
                (var-set contract-balance (- (var-get contract-balance) (get claim-amount claim-data)))
                (map-set claims
                  { claim-id: claim-id }
                  (merge claim-data { status: CLAIM-PAID })
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-contract-balance)
  (ok (var-get contract-balance))
)
