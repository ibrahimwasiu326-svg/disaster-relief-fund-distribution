;; title: disaster_relief_fund_distribution
;; version: 1.0.0
;; summary: Smart contract for Disaster Relief Fund Distribution

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INSUFFICIENT-FUNDS u402)
(define-constant ERR-INVALID-AMOUNT u403)
(define-constant ERR-DISASTER-CLOSED u405)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-fund-balance uint u0)
(define-data-var active-disasters uint u0)

(define-map disasters
  { disaster-id: uint }
  { name: (string-ascii 64), status: (string-ascii 16), created-at: uint, target-amount: uint, distributed: uint }
)

(define-map beneficiaries
  { beneficiary-id: uint }
  { disaster-id: uint, address: principal, amount-needed: uint, amount-received: uint, verified: bool }
)

(define-map fund-contributions
  { contribution-id: uint }
  { donor: principal, amount: uint, disaster-id: uint, timestamp: uint }
)

(define-data-var next-disaster-id uint u0)
(define-data-var next-beneficiary-id uint u1000)
(define-data-var next-contribution-id uint u10000)

(define-public (create-disaster (name (string-ascii 64)) (target-amount uint))
  (let ((disaster-id (var-get next-disaster-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> target-amount u0) (err ERR-INVALID-AMOUNT))
    (map-set disasters
      { disaster-id: disaster-id }
      { name: name, status: "active", created-at: burn-block-height, target-amount: target-amount, distributed: u0 }
    )
    (var-set next-disaster-id (+ disaster-id u1))
    (var-set active-disasters (+ (var-get active-disasters) u1))
    (ok disaster-id)
  )
)

(define-public (contribute-to-disaster (disaster-id uint) (amount uint))
  (let ((contribution-id (var-get next-contribution-id)))
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    (asserts! (is-some (map-get? disasters { disaster-id: disaster-id })) (err ERR-NOT-FOUND))
    (map-set fund-contributions
      { contribution-id: contribution-id }
      { donor: tx-sender, amount: amount, disaster-id: disaster-id, timestamp: burn-block-height }
    )
    (var-set next-contribution-id (+ contribution-id u1))
    (var-set total-fund-balance (+ (var-get total-fund-balance) amount))
    (ok contribution-id)
  )
)

(define-public (register-beneficiary (disaster-id uint) (beneficiary-address principal) (amount-needed uint))
  (let ((beneficiary-id (var-get next-beneficiary-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some (map-get? disasters { disaster-id: disaster-id })) (err ERR-NOT-FOUND))
    (asserts! (> amount-needed u0) (err ERR-INVALID-AMOUNT))
    (map-set beneficiaries
      { beneficiary-id: beneficiary-id }
      { disaster-id: disaster-id, address: beneficiary-address, amount-needed: amount-needed, amount-received: u0, verified: false }
    )
    (var-set next-beneficiary-id (+ beneficiary-id u1))
    (ok beneficiary-id)
  )
)

(define-public (distribute-relief (beneficiary-id uint) (amount uint))
  (let ((beneficiary (map-get? beneficiaries { beneficiary-id: beneficiary-id })))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some beneficiary) (err ERR-NOT-FOUND))
    (asserts! (<= amount (var-get total-fund-balance)) (err ERR-INSUFFICIENT-FUNDS))
    (let ((ben-data (unwrap! beneficiary (err ERR-NOT-FOUND)))
          (disaster-id (get disaster-id ben-data)))
      (map-set beneficiaries
        { beneficiary-id: beneficiary-id }
        { disaster-id: disaster-id, address: (get address ben-data), amount-needed: (get amount-needed ben-data), amount-received: (+ (get amount-received ben-data) amount), verified: true }
      )
      (var-set total-fund-balance (- (var-get total-fund-balance) amount))
      (ok amount)
    )
  )
)

(define-public (close-disaster (disaster-id uint))
  (let ((disaster (map-get? disasters { disaster-id: disaster-id })))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some disaster) (err ERR-NOT-FOUND))
    (let ((dis-data (unwrap! disaster (err ERR-NOT-FOUND))))
      (map-set disasters
        { disaster-id: disaster-id }
        { name: (get name dis-data), status: "closed", created-at: (get created-at dis-data), target-amount: (get target-amount dis-data), distributed: (get distributed dis-data) }
      )
      (var-set active-disasters (- (var-get active-disasters) u1))
      (ok true)
    )
  )
)

(define-read-only (get-disaster-info (disaster-id uint))
  (map-get? disasters { disaster-id: disaster-id })
)

(define-read-only (get-beneficiary-info (beneficiary-id uint))
  (map-get? beneficiaries { beneficiary-id: beneficiary-id })
)

(define-read-only (get-fund-balance)
  (ok (var-get total-fund-balance))
)
