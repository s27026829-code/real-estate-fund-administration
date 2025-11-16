(define-map investors
  { investor-principal: principal }
  {
    name: (string-ascii 50),
    total-invested: uint,
    capital-called: uint,
    distributions-received: uint,
    active: bool
  }
)

(define-map fund-accounts
  { fund-id: uint, investor-principal: principal }
  {
    commitment: uint,
    paid-in: uint,
    withdrawn: uint,
    accrued-value: uint
  }
)

(define-map distributions
  { distribution-id: uint }
  {
    fund-id: uint,
    amount: uint,
    distribution-date: uint,
    status: (string-ascii 15)
  }
)

(define-map fund-info
  { fund-id: uint }
  {
    manager-principal: principal,
    fund-name: (string-ascii 50),
    target-capital: uint,
    capital-raised: uint,
    total-distributions: uint,
    inception-date: uint
  }
)

(define-data-var total-funds uint u0)
(define-data-var total-distributions uint u0)

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_FUND_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INVESTOR_NOT_FOUND (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))

(define-public (register-investor (investor-name (string-ascii 50)) (initial-commitment uint))
  (begin
    (map-set investors
      { investor-principal: tx-sender }
      {
        name: investor-name,
        total-invested: u0,
        capital-called: u0,
        distributions-received: u0,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (create-fund
  (fund-id uint)
  (fund-name (string-ascii 50))
  (target-capital uint)
)
  (if (> target-capital u0)
    (begin
      (map-set fund-info
        { fund-id: fund-id }
        {
          manager-principal: tx-sender,
          fund-name: fund-name,
          target-capital: target-capital,
          capital-raised: u0,
          total-distributions: u0,
          inception-date: u0
        }
      )
      (var-set total-funds (+ (var-get total-funds) u1))
      (ok fund-id)
    )
    ERR_INVALID_AMOUNT
  )
)

(define-public (track-capital-call
  (fund-id uint)
  (investor principal)
  (call-amount uint)
)
  (if (is-some (map-get? fund-info { fund-id: fund-id }))
    (if (is-some (map-get? investors { investor-principal: investor }))
      (let (
        (investor-data (unwrap-panic (map-get? investors { investor-principal: investor })))
        (fund-account (map-get? fund-accounts { fund-id: fund-id, investor-principal: investor }))
      )
        (if (is-some fund-account)
          (let ((account (unwrap-panic fund-account)))
            (map-set fund-accounts
              { fund-id: fund-id, investor-principal: investor }
              (merge account {
                paid-in: (+ (get paid-in account) call-amount)
              })
            )
            (ok true)
          )
          (begin
            (map-set fund-accounts
              { fund-id: fund-id, investor-principal: investor }
              {
                commitment: call-amount,
                paid-in: call-amount,
                withdrawn: u0,
                accrued-value: u0
              }
            )
            (ok true)
          )
        )
      )
      ERR_INVESTOR_NOT_FOUND
    )
    ERR_FUND_NOT_FOUND
  )
)

(define-public (process-distribution
  (distribution-id uint)
  (fund-id uint)
  (amount uint)
)
  (if (is-some (map-get? fund-info { fund-id: fund-id }))
    (begin
      (map-set distributions
        { distribution-id: distribution-id }
        {
          fund-id: fund-id,
          amount: amount,
          distribution-date: u0,
          status: "pending"
        }
      )
      (var-set total-distributions (+ (var-get total-distributions) u1))
      (ok distribution-id)
    )
    ERR_FUND_NOT_FOUND
  )
)

(define-public (record-investor-return
  (fund-id uint)
  (investor principal)
  (return-amount uint)
)
  (if (is-some (map-get? fund-accounts { fund-id: fund-id, investor-principal: investor }))
    (let ((account (unwrap-panic (map-get? fund-accounts { fund-id: fund-id, investor-principal: investor }))))
      (map-set fund-accounts
        { fund-id: fund-id, investor-principal: investor }
        (merge account {
          accrued-value: (+ (get accrued-value account) return-amount),
          withdrawn: (+ (get withdrawn account) return-amount)
        })
      )
      (ok return-amount)
    )
    ERR_INVESTOR_NOT_FOUND
  )
)

(define-read-only (get-investor-info (investor-principal principal))
  (map-get? investors { investor-principal: investor-principal })
)

(define-read-only (get-fund-info (fund-id uint))
  (map-get? fund-info { fund-id: fund-id })
)

(define-read-only (get-investor-account (fund-id uint) (investor-principal principal))
  (map-get? fund-accounts { fund-id: fund-id, investor-principal: investor-principal })
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-total-funds)
  (var-get total-funds)
)

(define-read-only (get-total-distributions)
  (var-get total-distributions)
)

