;; Cross-Border Instant Payment System with Transparent Fees
;; Built with Clarinet for Stacks blockchain

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-BALANCE (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-PAYMENT-NOT-FOUND (err u103))
(define-constant ERR-PAYMENT-ALREADY-PROCESSED (err u104))
(define-constant ERR-INVALID-RECIPIENT (err u105))
(define-constant ERR-UNSUPPORTED-CURRENCY (err u106))
(define-constant ERR-INSUFFICIENT-FEE (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Payment status constants
(define-constant STATUS-PENDING u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-FAILED u3)

;; Data structures
(define-map user-balances 
  { user: principal, currency: (string-ascii 3) } 
  { balance: uint }
)

(define-map exchange-rates 
  { from-currency: (string-ascii 3), to-currency: (string-ascii 3) } 
  { rate: uint, decimals: uint }
)

(define-map fee-structures 
  { currency: (string-ascii 3) } 
  { base-fee: uint, percentage-fee: uint, min-fee: uint, max-fee: uint }
)

(define-map payments 
  { payment-id: uint } 
  { 
    sender: principal,
    recipient: principal,
    amount: uint,
    currency: (string-ascii 3),
    target-currency: (string-ascii 3),
    converted-amount: uint,
    fee: uint,
    status: uint,
    timestamp: uint
  }
)

;; Payment counter
(define-data-var payment-counter uint u0)

;; Custom timestamp counter (increments with each transaction)
(define-data-var timestamp-counter uint u0)

;; Supported currencies list
(define-data-var supported-currencies (list 10 (string-ascii 3)) (list "USD" "EUR" "GBP" "JPY" "CAD"))

;; Initialize default exchange rates (rates multiplied by 10000 for precision)
(map-set exchange-rates { from-currency: "USD", to-currency: "EUR" } { rate: u8500, decimals: u4 })
(map-set exchange-rates { from-currency: "EUR", to-currency: "USD" } { rate: u11765, decimals: u4 })
(map-set exchange-rates { from-currency: "USD", to-currency: "GBP" } { rate: u7800, decimals: u4 })
(map-set exchange-rates { from-currency: "GBP", to-currency: "USD" } { rate: u12821, decimals: u4 })
(map-set exchange-rates { from-currency: "USD", to-currency: "JPY" } { rate: u1480000, decimals: u4 })
(map-set exchange-rates { from-currency: "JPY", to-currency: "USD" } { rate: u68, decimals: u4 })

;; Initialize fee structures (base-fee, percentage-fee in basis points, min-fee, max-fee)
(map-set fee-structures { currency: "USD" } { base-fee: u300, percentage-fee: u50, min-fee: u100, max-fee: u5000 })
(map-set fee-structures { currency: "EUR" } { base-fee: u250, percentage-fee: u50, min-fee: u85, max-fee: u4250 })
(map-set fee-structures { currency: "GBP" } { base-fee: u220, percentage-fee: u50, min-fee: u75, max-fee: u3750 })
(map-set fee-structures { currency: "JPY" } { base-fee: u35000, percentage-fee: u50, min-fee: u12000, max-fee: u600000 })

;; Helper functions

;; Get next timestamp
(define-private (get-next-timestamp)
  (let 
    (
      (current-timestamp (var-get timestamp-counter))
      (next-timestamp (+ current-timestamp u1))
    )
    (var-set timestamp-counter next-timestamp)
    next-timestamp
  )
)

;; Check if currency is supported
(define-read-only (is-currency-supported (currency (string-ascii 3)))
  (is-some (index-of (var-get supported-currencies) currency))
)

;; Calculate conversion amount
(define-read-only (calculate-conversion (amount uint) (from-currency (string-ascii 3)) (to-currency (string-ascii 3)))
  (if (is-eq from-currency to-currency)
    (some amount)
    (match (map-get? exchange-rates { from-currency: from-currency, to-currency: to-currency })
      rate-data (some (/ (* amount (get rate rate-data)) (pow u10 (get decimals rate-data))))
      none
    )
  )
)

;; Calculate transaction fee
(define-read-only (calculate-fee (amount uint) (currency (string-ascii 3)))
  (match (map-get? fee-structures { currency: currency })
    fee-data 
    (let 
      (
        (base-fee (get base-fee fee-data))
        (percentage-fee (/ (* amount (get percentage-fee fee-data)) u10000))
        (total-fee (+ base-fee percentage-fee))
        (min-fee (get min-fee fee-data))
        (max-fee (get max-fee fee-data))
      )
      (if (< total-fee min-fee)
        min-fee
        (if (> total-fee max-fee)
          max-fee
          total-fee
        )
      )
    )
    u0
  )
)

;; Get user balance
(define-read-only (get-balance (user principal) (currency (string-ascii 3)))
  (default-to u0 (get balance (map-get? user-balances { user: user, currency: currency })))
)

;; Get payment details
(define-read-only (get-payment (payment-id uint))
  (map-get? payments { payment-id: payment-id })
)

;; Get fee structure for currency
(define-read-only (get-fee-structure (currency (string-ascii 3)))
  (map-get? fee-structures { currency: currency })
)

;; Get exchange rate
(define-read-only (get-exchange-rate (from-currency (string-ascii 3)) (to-currency (string-ascii 3)))
  (map-get? exchange-rates { from-currency: from-currency, to-currency: to-currency })
)

;; Get payment quote (amount after conversion and fees)
(define-read-only (get-payment-quote (amount uint) (from-currency (string-ascii 3)) (to-currency (string-ascii 3)))
  (let 
    (
      (fee (calculate-fee amount from-currency))
      (net-amount (- amount fee))
      (converted-amount (unwrap! (calculate-conversion net-amount from-currency to-currency) (err ERR-UNSUPPORTED-CURRENCY)))
    )
    (ok { 
      original-amount: amount,
      fee: fee,
      net-amount: net-amount,
      converted-amount: converted-amount,
      from-currency: from-currency,
      to-currency: to-currency
    })
  )
)

;; Public functions

;; Deposit funds to user balance
(define-public (deposit (amount uint) (currency (string-ascii 3)))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-currency-supported currency) ERR-UNSUPPORTED-CURRENCY)
    
    (let 
      (
        (current-balance (get-balance tx-sender currency))
        (new-balance (+ current-balance amount))
      )
      (map-set user-balances 
        { user: tx-sender, currency: currency } 
        { balance: new-balance }
      )
      (ok new-balance)
    )
  )
)

;; Create instant cross-border payment
(define-public (create-payment (recipient principal) (amount uint) (from-currency (string-ascii 3)) (to-currency (string-ascii 3)))
  (let 
    (
      (payment-id (+ (var-get payment-counter) u1))
      (sender-balance (get-balance tx-sender from-currency))
      (fee (calculate-fee amount from-currency))
      (total-required (+ amount fee))
      (net-amount (- amount fee))
      (converted-amount (unwrap! (calculate-conversion net-amount from-currency to-currency) ERR-UNSUPPORTED-CURRENCY))
    )
    
    ;; Validations
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq tx-sender recipient)) ERR-INVALID-RECIPIENT)
    (asserts! (is-currency-supported from-currency) ERR-UNSUPPORTED-CURRENCY)
    (asserts! (is-currency-supported to-currency) ERR-UNSUPPORTED-CURRENCY)
    (asserts! (>= sender-balance total-required) ERR-INSUFFICIENT-BALANCE)
    
    ;; Deduct amount and fee from sender
    (map-set user-balances 
      { user: tx-sender, currency: from-currency } 
      { balance: (- sender-balance total-required) }
    )
    
    ;; Add converted amount to recipient
    (let 
      (
        (recipient-balance (get-balance recipient to-currency))
        (new-recipient-balance (+ recipient-balance converted-amount))
      )
      (map-set user-balances 
        { user: recipient, currency: to-currency } 
        { balance: new-recipient-balance }
      )
    )
    
    ;; Record payment
    (map-set payments 
      { payment-id: payment-id }
      {
        sender: tx-sender,
        recipient: recipient,
        amount: amount,
        currency: from-currency,
        target-currency: to-currency,
        converted-amount: converted-amount,
        fee: fee,
        status: STATUS-COMPLETED,
        timestamp: (get-next-timestamp)
      }
    )
    
    ;; Update payment counter
    (var-set payment-counter payment-id)
    
    (ok payment-id)
  )
)

;; Withdraw funds from user balance
(define-public (withdraw (amount uint) (currency (string-ascii 3)))
  (let 
    (
      (current-balance (get-balance tx-sender currency))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (is-currency-supported currency) ERR-UNSUPPORTED-CURRENCY)
    
    (map-set user-balances 
      { user: tx-sender, currency: currency } 
      { balance: (- current-balance amount) }
    )
    (ok amount)
  )
)

;; Admin functions (only contract owner)

;; Update exchange rate
(define-public (update-exchange-rate (from-currency (string-ascii 3)) (to-currency (string-ascii 3)) (rate uint) (decimals uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-currency-supported from-currency) ERR-UNSUPPORTED-CURRENCY)
    (asserts! (is-currency-supported to-currency) ERR-UNSUPPORTED-CURRENCY)
    (asserts! (> rate u0) ERR-INVALID-AMOUNT)
    
    (map-set exchange-rates 
      { from-currency: from-currency, to-currency: to-currency } 
      { rate: rate, decimals: decimals }
    )
    (ok true)
  )
)

;; Update fee structure
(define-public (update-fee-structure (currency (string-ascii 3)) (base-fee uint) (percentage-fee uint) (min-fee uint) (max-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-currency-supported currency) ERR-UNSUPPORTED-CURRENCY)
    (asserts! (<= min-fee max-fee) ERR-INVALID-AMOUNT)
    
    (map-set fee-structures 
      { currency: currency } 
      { base-fee: base-fee, percentage-fee: percentage-fee, min-fee: min-fee, max-fee: max-fee }
    )
    (ok true)
  )
)

;; Add supported currency
(define-public (add-currency (currency (string-ascii 3)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-currency-supported currency)) ERR-UNSUPPORTED-CURRENCY)
    
    (var-set supported-currencies 
      (unwrap! (as-max-len? (append (var-get supported-currencies) currency) u10) ERR-INVALID-AMOUNT)
    )
    (ok true)
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-payments: (var-get payment-counter),
    current-timestamp: (var-get timestamp-counter),
    supported-currencies: (var-get supported-currencies),
    contract-owner: CONTRACT-OWNER
  }
)