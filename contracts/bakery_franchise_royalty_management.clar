;; title: bakery_franchise_royalty_management
;; version: 1.0.0
;; summary: Smart contract for Bakery Franchise Royalty Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-INSUFFICIENT-BALANCE u401)
(define-constant ROYALTY-PERCENTAGE u5)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-royalties-collected uint u0)
(define-data-var next-franchise-id uint u1)

(define-map franchises
  { franchise-id: uint }
  { owner: principal, location: (string-ascii 100), monthly-sales: uint, registration-date: uint }
)

(define-map royalty-payments
  { franchise-id: uint, payment-date: uint }
  { amount: uint, status: (string-ascii 20) }
)

(define-map franchise-balances
  { franchise-id: uint }
  { balance: uint, last-payment-block: uint }
)

(define-public (register-franchise (owner principal) (location (string-ascii 100)))
  (let ((franchise-id (var-get next-franchise-id)))
    (if (> (len location) u0)
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          { owner: owner, location: location, monthly-sales: u0, registration-date: burn-block-height }
        )
        (map-set franchise-balances
          { franchise-id: franchise-id }
          { balance: u0, last-payment-block: burn-block-height }
        )
        (var-set next-franchise-id (+ franchise-id u1))
        (ok franchise-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (report-monthly-sales (franchise-id uint) (sales-amount uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-some franchise)
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          { owner: (get owner (unwrap! franchise (err ERR-NOT-FOUND))), location: (get location (unwrap! franchise (err ERR-NOT-FOUND))), monthly-sales: sales-amount, registration-date: (get registration-date (unwrap! franchise (err ERR-NOT-FOUND))) }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (calculate-and-deposit-royalty (franchise-id uint))
  (let (
    (franchise (map-get? franchises { franchise-id: franchise-id }))
    (monthly-sales (get monthly-sales (unwrap! franchise (err ERR-NOT-FOUND))))
    (royalty-due (/ (* monthly-sales ROYALTY-PERCENTAGE) u100))
    )
    (if (> royalty-due u0)
      (begin
        (map-set royalty-payments
          { franchise-id: franchise-id, payment-date: burn-block-height }
          { amount: royalty-due, status: "completed" }
        )
        (var-set total-royalties-collected (+ (var-get total-royalties-collected) royalty-due))
        (ok royalty-due)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (withdraw-franchise-balance (franchise-id uint) (amount uint))
  (let ((balance-data (map-get? franchise-balances { franchise-id: franchise-id })))
    (if (is-some balance-data)
      (let ((current-balance (get balance (unwrap! balance-data (err ERR-NOT-FOUND)))))
        (if (>= current-balance amount)
          (begin
            (map-set franchise-balances
              { franchise-id: franchise-id }
              { balance: (- current-balance amount), last-payment-block: burn-block-height }
            )
            (ok amount)
          )
          (err ERR-INSUFFICIENT-BALANCE)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-franchise-info (franchise-id uint))
  (map-get? franchises { franchise-id: franchise-id })
)

(define-read-only (get-total-royalties)
  (ok (var-get total-royalties-collected))
)

(define-read-only (get-franchise-balance (franchise-id uint))
  (let ((balance-data (map-get? franchise-balances { franchise-id: franchise-id })))
    (if (is-some balance-data)
      (ok (get balance (unwrap! balance-data (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)
