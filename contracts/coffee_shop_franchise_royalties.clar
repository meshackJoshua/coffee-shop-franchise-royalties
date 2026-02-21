;; title: coffee_shop_franchise_royalties
;; version: 1.0.0
;; summary: Smart contract for Coffee Shop Franchise Royalties

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var total-franchises uint u0)
(define-data-var royalty-rate uint u5)

(define-map franchises
  { franchise-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    monthly-revenue: uint,
    royalties-paid: uint,
    created-at: uint
  }
)

(define-map royalty-payments
  { franchise-id: uint, payment-id: uint }
  {
    amount: uint,
    paid-at: uint,
    paid-by: principal
  }
)

(define-map franchise-balance
  { franchise-id: uint }
  { balance: uint }
)

(define-public (register-franchise (location (string-ascii 100)))
  (let ((franchise-id (+ (var-get total-franchises) u1)))
    (map-set franchises
      { franchise-id: franchise-id }
      {
        owner: tx-sender,
        location: location,
        monthly-revenue: u0,
        royalties-paid: u0,
        created-at: burn-block-height
      }
    )
    (map-set franchise-balance
      { franchise-id: franchise-id }
      { balance: u0 }
    )
    (var-set total-franchises franchise-id)
    (ok franchise-id)
  )
)

(define-public (report-monthly-revenue (franchise-id uint) (revenue uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic franchise)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((royalty-amount (/ (* revenue (var-get royalty-rate)) u100)))
          (map-set franchises
            { franchise-id: franchise-id }
            (merge (unwrap-panic franchise) { monthly-revenue: revenue })
          )
          (ok royalty-amount)
        )
      )
    )
  )
)

(define-public (deposit-royalty-payment (franchise-id uint) (amount uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (<= amount u0)
        (err ERR-INVALID-AMOUNT)
        (let ((current-balance (map-get? franchise-balance { franchise-id: franchise-id })))
          (map-set franchise-balance
            { franchise-id: franchise-id }
            { balance: (+ (get balance (unwrap-panic current-balance)) amount) }
          )
          (map-set franchises
            { franchise-id: franchise-id }
            (merge (unwrap-panic franchise) { royalties-paid: (+ (get royalties-paid (unwrap-panic franchise)) amount) })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (withdraw-balance (franchise-id uint) (amount uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id }))
        (current-balance (map-get? franchise-balance { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic franchise)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (> amount (get balance (unwrap-panic current-balance)))
          (err ERR-INSUFFICIENT-BALANCE)
          (let ((new-balance (- (get balance (unwrap-panic current-balance)) amount)))
            (map-set franchise-balance
              { franchise-id: franchise-id }
              { balance: new-balance }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-franchise-info (franchise-id uint))
  (map-get? franchises { franchise-id: franchise-id })
)

(define-read-only (get-franchise-balance (franchise-id uint))
  (map-get? franchise-balance { franchise-id: franchise-id })
)

(define-read-only (get-total-franchises)
  (ok (var-get total-franchises))
)
