;; title: renewable_energy_credit_trading
;; version: 1.0.0
;; summary: Smart contract for Renewable Energy Credit Trading

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-INVALID-AMOUNT (err u403))
(define-constant ERR-CREDIT-EXPIRED (err u405))
(define-constant ERR-ALREADY-EXISTS (err u406))
(define-constant ERR-INVALID-PRICE (err u407))

(define-data-var total-credits uint u0)
(define-data-var total-traders uint u0)
(define-data-var contract-paused bool false)

(define-map credit-registry
  { credit-id: uint }
  {
    issuer: principal,
    credit-type: (string-ascii 32),
    quantity: uint,
    vintage-year: uint,
    issue-block: uint,
    expiration-block: uint,
    retired: bool
  }
)

(define-map trader-profiles
  { trader: principal }
  {
    total-issued: uint,
    total-retired: uint,
    active-balance: uint,
    registration-block: uint
  }
)

(define-map credit-holdings
  { holder: principal, credit-id: uint }
  { balance: uint }
)

(define-map active-listings
  { listing-id: uint }
  {
    seller: principal,
    credit-id: uint,
    quantity: uint,
    price-per-credit: uint,
    listed-block: uint,
    active: bool
  }
)

(define-map completed-trades
  { trade-id: uint }
  {
    buyer: principal,
    seller: principal,
    credit-id: uint,
    quantity: uint,
    price-per-credit: uint,
    completion-block: uint
  }
)

(define-data-var next-credit-id uint u0)
(define-data-var next-listing-id uint u0)
(define-data-var next-trade-id uint u0)

(define-public (register-trader)
  (let ((trader tx-sender))
    (if (is-none (map-get? trader-profiles { trader: trader }))
      (begin
        (map-insert trader-profiles
          { trader: trader }
          {
            total-issued: u0,
            total-retired: u0,
            active-balance: u0,
            registration-block: burn-block-height
          }
        )
        (var-set total-traders (+ (var-get total-traders) u1))
        (ok true)
      )
      ERR-ALREADY-EXISTS
    )
  )
)

(define-public (issue-credits (credit-type (string-ascii 32)) (quantity uint) (vintage-year uint) (validity-period uint))
  (let (
    (credit-id (var-get next-credit-id))
    (issuer tx-sender)
    (expiration (+ burn-block-height validity-period))
  )
    (if (is-some (map-get? trader-profiles { trader: issuer }))
      (if (> quantity u0)
        (begin
          (map-insert credit-registry
            { credit-id: credit-id }
            {
              issuer: issuer,
              credit-type: credit-type,
              quantity: quantity,
              vintage-year: vintage-year,
              issue-block: burn-block-height,
              expiration-block: expiration,
              retired: false
            }
          )
          (map-insert credit-holdings
            { holder: issuer, credit-id: credit-id }
            { balance: quantity }
          )
          (map-set trader-profiles
            { trader: issuer }
            (merge
              (unwrap-panic (map-get? trader-profiles { trader: issuer }))
              {
                total-issued: (+ (get total-issued (unwrap-panic (map-get? trader-profiles { trader: issuer }))) quantity),
                active-balance: (+ (get active-balance (unwrap-panic (map-get? trader-profiles { trader: issuer }))) quantity)
              }
            )
          )
          (var-set total-credits (+ (var-get total-credits) quantity))
          (var-set next-credit-id (+ credit-id u1))
          (ok credit-id)
        )
        ERR-INVALID-AMOUNT
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (list-credits-for-sale (credit-id uint) (quantity uint) (price-per-credit uint))
  (let (
    (seller tx-sender)
    (listing-id (var-get next-listing-id))
    (current-holding (map-get? credit-holdings { holder: seller, credit-id: credit-id }))
  )
    (if (is-some (map-get? trader-profiles { trader: seller }))
      (if (is-some current-holding)
        (if (>= (get balance (unwrap-panic current-holding)) quantity)
          (if (and (> quantity u0) (> price-per-credit u0))
            (begin
              (map-insert active-listings
                { listing-id: listing-id }
                {
                  seller: seller,
                  credit-id: credit-id,
                  quantity: quantity,
                  price-per-credit: price-per-credit,
                  listed-block: burn-block-height,
                  active: true
                }
              )
              (var-set next-listing-id (+ listing-id u1))
              (ok listing-id)
            )
            ERR-INVALID-AMOUNT
          )
          ERR-INSUFFICIENT-BALANCE
        )
        ERR-NOT-FOUND
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (purchase-credits (listing-id uint) (quantity uint))
  (let (
    (listing (map-get? active-listings { listing-id: listing-id }))
    (buyer tx-sender)
    (trade-id (var-get next-trade-id))
  )
    (if (is-some listing)
      (let (
        (listing-data (unwrap-panic listing))
        (credit-id (get credit-id listing-data))
        (seller (get seller listing-data))
        (price-per-credit (get price-per-credit listing-data))
        (credit-data (map-get? credit-registry { credit-id: credit-id }))
      )
        (if (is-some credit-data)
          (if (and (get active listing-data) (<= quantity (get quantity listing-data)))
            (if (< burn-block-height (get expiration-block (unwrap-panic credit-data)))
              (begin
                (map-insert completed-trades
                  { trade-id: trade-id }
                  {
                    buyer: buyer,
                    seller: seller,
                    credit-id: credit-id,
                    quantity: quantity,
                    price-per-credit: price-per-credit,
                    completion-block: burn-block-height
                  }
                )
                (map-set credit-holdings
                  { holder: seller, credit-id: credit-id }
                  { balance: (- (get balance (unwrap-panic (map-get? credit-holdings { holder: seller, credit-id: credit-id }))) quantity) }
                )
                (if (is-some (map-get? credit-holdings { holder: buyer, credit-id: credit-id }))
                  (map-set credit-holdings
                    { holder: buyer, credit-id: credit-id }
                    { balance: (+ (get balance (unwrap-panic (map-get? credit-holdings { holder: buyer, credit-id: credit-id }))) quantity) }
                  )
                  (map-insert credit-holdings
                    { holder: buyer, credit-id: credit-id }
                    { balance: quantity }
                  )
                )
                (map-set active-listings
                  { listing-id: listing-id }
                  (merge listing-data { quantity: (- (get quantity listing-data) quantity), active: (> (- (get quantity listing-data) quantity) u0) })
                )
                (var-set next-trade-id (+ trade-id u1))
                (ok trade-id)
              )
              ERR-CREDIT-EXPIRED
            )
            ERR-INVALID-AMOUNT
          )
          ERR-NOT-FOUND
        )
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (retire-credits (credit-id uint) (quantity uint))
  (let (
    (holder tx-sender)
    (current-holding (map-get? credit-holdings { holder: holder, credit-id: credit-id }))
    (credit-data (map-get? credit-registry { credit-id: credit-id }))
  )
    (if (is-some current-holding)
      (if (is-some credit-data)
        (if (>= (get balance (unwrap-panic current-holding)) quantity)
          (if (> quantity u0)
            (begin
              (map-set credit-holdings
                { holder: holder, credit-id: credit-id }
                { balance: (- (get balance (unwrap-panic current-holding)) quantity) }
              )
              (if (is-some (map-get? trader-profiles { trader: holder }))
                (begin
                  (map-set trader-profiles
                    { trader: holder }
                    (merge
                      (unwrap-panic (map-get? trader-profiles { trader: holder }))
                      {
                        total-retired: (+ (get total-retired (unwrap-panic (map-get? trader-profiles { trader: holder }))) quantity),
                        active-balance: (- (get active-balance (unwrap-panic (map-get? trader-profiles { trader: holder }))) quantity)
                      }
                    )
                  )
                  (ok true)
                )
                (ok true)
              )
            )
            ERR-INVALID-AMOUNT
          )
          ERR-INSUFFICIENT-BALANCE
        )
        ERR-NOT-FOUND
      )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-credit-info (credit-id uint))
  (map-get? credit-registry { credit-id: credit-id })
)

(define-read-only (get-trader-profile (trader principal))
  (map-get? trader-profiles { trader: trader })
)

(define-read-only (get-credit-holding (holder principal) (credit-id uint))
  (map-get? credit-holdings { holder: holder, credit-id: credit-id })
)

(define-read-only (get-listing (listing-id uint))
  (map-get? active-listings { listing-id: listing-id })
)

(define-read-only (get-trade (trade-id uint))
  (map-get? completed-trades { trade-id: trade-id })
)

(define-read-only (get-total-credits)
  (var-get total-credits)
)

(define-read-only (get-total-traders)
  (var-get total-traders)
)

(define-read-only (is-credit-expired (credit-id uint))
  (let ((credit-data (map-get? credit-registry { credit-id: credit-id })))
    (if (is-some credit-data)
      (>= burn-block-height (get expiration-block (unwrap-panic credit-data)))
      true
    )
  )
)
