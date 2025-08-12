;; Umbrella Lending Stand Contract
;; Basic weather emergency sharing system for public spaces

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-umbrella-not-found (err u101))
(define-constant err-umbrella-unavailable (err u102))
(define-constant err-already-borrowed (err u103))
(define-constant err-insufficient-deposit (err u104))
(define-constant err-not-borrower (err u105))

;; Data Variables
(define-data-var next-umbrella-id uint u1)
(define-data-var deposit-amount uint u1000000) ;; 1 STX in microSTX
(define-data-var weather-alert-active bool false)

;; Data Maps
(define-map umbrellas
  { umbrella-id: uint }
  {
    available: bool,
    borrower: (optional principal),
    borrowed-at-block: (optional uint),
    location: (string-ascii 50)
  }
)

(define-map user-borrows
  { user: principal }
  { umbrella-id: (optional uint), borrowed-count: uint }
)

(define-map deposits
  { user: principal }
  { amount: uint }
)

;; Public Functions

(define-public (add-umbrella (location (string-ascii 50)))
  (let ((umbrella-id (var-get next-umbrella-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set umbrellas
      { umbrella-id: umbrella-id }
      {
        available: true,
        borrower: none,
        borrowed-at-block: none,
        location: location
      }
    )
    (var-set next-umbrella-id (+ umbrella-id u1))
    (ok umbrella-id)
  )
)

(define-public (borrow-umbrella (umbrella-id uint))
  (let (
    (umbrella (unwrap! (map-get? umbrellas { umbrella-id: umbrella-id }) err-umbrella-not-found))
    (user-data (default-to { umbrella-id: none, borrowed-count: u0 }
                          (map-get? user-borrows { user: tx-sender })))
  )
    (asserts! (get available umbrella) err-umbrella-unavailable)
    (asserts! (is-none (get umbrella-id user-data)) err-already-borrowed)
    (try! (stx-transfer? (var-get deposit-amount) tx-sender (as-contract tx-sender)))

    (map-set umbrellas
      { umbrella-id: umbrella-id }
      (merge umbrella {
        available: false,
        borrower: (some tx-sender),
        borrowed-at-block: (some stacks-block-height)
      })
    )

    (map-set user-borrows
      { user: tx-sender }
      {
        umbrella-id: (some umbrella-id),
        borrowed-count: (+ (get borrowed-count user-data) u1)
      }
    )

    (map-set deposits
      { user: tx-sender }
      { amount: (var-get deposit-amount) }
    )

    (ok umbrella-id)
  )
)

(define-public (return-umbrella (umbrella-id uint))
  (let (
    (umbrella (unwrap! (map-get? umbrellas { umbrella-id: umbrella-id }) err-umbrella-not-found))
    (user-data (unwrap! (map-get? user-borrows { user: tx-sender }) err-not-borrower))
    (deposit-data (unwrap! (map-get? deposits { user: tx-sender }) err-not-borrower))
    (blocks-borrowed (- stacks-block-height (unwrap! (get borrowed-at-block umbrella) err-not-borrower)))
    (incentive-bonus (if (var-get weather-alert-active) u100000 u0)) ;; 0.1 STX bonus during alerts
  )
    (asserts! (is-eq (get borrower umbrella) (some tx-sender)) err-not-borrower)
    (asserts! (is-eq (get umbrella-id user-data) (some umbrella-id)) err-not-borrower)

    (map-set umbrellas
      { umbrella-id: umbrella-id }
      (merge umbrella {
        available: true,
        borrower: none,
        borrowed-at-block: none
      })
    )

    (map-set user-borrows
      { user: tx-sender }
      (merge user-data { umbrella-id: none })
    )

    (map-delete deposits { user: tx-sender })

    (try! (as-contract (stx-transfer? (+ (get amount deposit-data) incentive-bonus)
                                    tx-sender tx-sender)))

    (ok { returned: true, blocks-borrowed: blocks-borrowed, bonus: incentive-bonus })
  )
)

(define-public (toggle-weather-alert)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set weather-alert-active (not (var-get weather-alert-active)))
    (ok (var-get weather-alert-active))
  )
)

;; Read-Only Functions

(define-read-only (get-umbrella (umbrella-id uint))
  (map-get? umbrellas { umbrella-id: umbrella-id })
)

(define-read-only (get-user-status (user principal))
  (map-get? user-borrows { user: user })
)

(define-read-only (get-available-umbrellas)
  (filter is-available (map list-umbrellas (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))
)

(define-read-only (is-weather-alert-active)
  (var-get weather-alert-active)
)

;; Private Functions

(define-private (list-umbrellas (id uint))
  (map-get? umbrellas { umbrella-id: id })
)

(define-private (is-available (umbrella (optional { available: bool, borrower: (optional principal), borrowed-at-block: (optional uint), location: (string-ascii 50) })))
  (match umbrella
    some-umbrella (get available some-umbrella)
    false
  )
)
