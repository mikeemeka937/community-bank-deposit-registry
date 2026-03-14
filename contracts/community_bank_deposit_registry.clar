;; title: community_bank_deposit_registry
;; version: 1.0.0
;; summary: Smart contract for Community Bank Deposit Registry

;; Error constants
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-DEPOSIT-CLOSED u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

;; Data structures
(define-map deposits
  { deposit-id: uint }
  {
    account-holder: principal,
    amount: uint,
    interest-rate: uint,
    created-at: uint,
    maturity-block: uint,
    status: (string-ascii 20),
    balance: uint
  }
)

(define-map deposit-counter
  { holder: principal }
  { count: uint }
)

(define-data-var next-deposit-id uint u0)
(define-data-var total-deposits-value uint u0)

;; Public function: Create a new deposit
(define-public (create-deposit (amount uint) (interest-rate uint) (term-blocks uint))
  (let (
    (deposit-id (var-get next-deposit-id))
    (new-id (+ deposit-id u1))
  )
    (if (> amount u0)
      (begin
        (map-set deposits
          { deposit-id: deposit-id }
          {
            account-holder: tx-sender,
            amount: amount,
            interest-rate: interest-rate,
            created-at: burn-block-height,
            maturity-block: (+ burn-block-height term-blocks),
            status: "active",
            balance: amount
          }
        )
        (var-set next-deposit-id new-id)
        (var-set total-deposits-value (+ (var-get total-deposits-value) amount))
        (ok deposit-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

;; Public function: Withdraw from deposit
(define-public (withdraw-deposit (deposit-id uint) (withdrawal-amount uint))
  (match (map-get? deposits { deposit-id: deposit-id })
    deposit-data
    (if (is-eq (get account-holder deposit-data) tx-sender)
      (if (>= (get balance deposit-data) withdrawal-amount)
        (let (
          (new-balance (- (get balance deposit-data) withdrawal-amount))
        )
          (map-set deposits
            { deposit-id: deposit-id }
            (merge deposit-data { balance: new-balance })
          )
          (var-set total-deposits-value (- (var-get total-deposits-value) withdrawal-amount))
          (ok new-balance)
        )
        (err ERR-INSUFFICIENT-BALANCE)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

;; Public function: Mature and close deposit
(define-public (mature-deposit (deposit-id uint))
  (match (map-get? deposits { deposit-id: deposit-id })
    deposit-data
    (if (>= burn-block-height (get maturity-block deposit-data))
      (let (
        (accrued-interest (/ (* (get amount deposit-data) (get interest-rate deposit-data)) u100))
        (final-balance (+ (get balance deposit-data) accrued-interest))
      )
        (map-set deposits
          { deposit-id: deposit-id }
          (merge deposit-data { status: "matured", balance: final-balance })
        )
        (ok final-balance)
      )
      (err ERR-DEPOSIT-CLOSED)
    )
    (err ERR-NOT-FOUND)
  )
)

;; Public function: Deposit additional funds
(define-public (add-to-deposit (deposit-id uint) (additional-amount uint))
  (match (map-get? deposits { deposit-id: deposit-id })
    deposit-data
    (if (is-eq (get account-holder deposit-data) tx-sender)
      (if (> additional-amount u0)
        (let (
          (new-balance (+ (get balance deposit-data) additional-amount))
        )
          (map-set deposits
            { deposit-id: deposit-id }
            (merge deposit-data { balance: new-balance })
          )
          (var-set total-deposits-value (+ (var-get total-deposits-value) additional-amount))
          (ok new-balance)
        )
        (err ERR-INVALID-AMOUNT)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

;; Read-only: Get deposit details
(define-read-only (get-deposit (deposit-id uint))
  (map-get? deposits { deposit-id: deposit-id })
)

;; Read-only: Get account total balance
(define-read-only (get-account-balance (account principal))
  (match (map-get? deposit-counter { holder: account })
    counter-data
    (ok (get count counter-data))
    (ok u0)
  )
)

;; Read-only: Get total registry value
(define-read-only (get-total-deposits-value)
  (ok (var-get total-deposits-value))
)
