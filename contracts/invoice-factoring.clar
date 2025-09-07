;; Invoice Factoring Smart Contract
;; A comprehensive accounts receivable financing platform with invoice verification,
;; buyer credit checks, advance payments, and collection management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-status (err u106))
(define-constant err-payment-failed (err u107))

;; Data Variables
(define-data-var invoice-counter uint u0)
(define-data-var factor-rate uint u85) ;; 85% advance rate
(define-data-var platform-fee uint u250) ;; 2.5% platform fee

;; Data Maps
(define-map invoices
  { invoice-id: uint }
  {
    seller: principal,
    buyer: principal,
    amount: uint,
    due-date: uint,
    created-at: uint,
    status: (string-ascii 20), ;; "pending", "verified", "funded", "paid", "defaulted"
    advance-amount: uint,
    fee-amount: uint,
    factor: (optional principal)
  }
)

(define-map buyer-credit-ratings
  { buyer: principal }
  {
    rating: uint, ;; 1-100 scale
    total-invoices: uint,
    paid-invoices: uint,
    default-rate: uint,
    last-updated: uint
  }
)

(define-map seller-profiles
  { seller: principal }
  {
    total-invoices: uint,
    total-factored: uint,
    total-repaid: uint,
    active-invoices: uint,
    verified: bool
  }
)

(define-map factor-pool
  { factor: principal }
  {
    available-funds: uint,
    total-invested: uint,
    active-investments: uint,
    returns-earned: uint
  }
)

;; Private Functions
(define-private (calculate-advance-amount (invoice-amount uint))
  (/ (* invoice-amount (var-get factor-rate)) u100)
)

(define-private (calculate-platform-fee (invoice-amount uint))
  (/ (* invoice-amount (var-get platform-fee)) u10000)
)

(define-private (update-buyer-rating (buyer principal) (paid bool))
  (let (
    (current-rating (default-to 
      { rating: u50, total-invoices: u0, paid-invoices: u0, default-rate: u0, last-updated: u0 }
      (map-get? buyer-credit-ratings { buyer: buyer })
    ))
    (new-total (+ (get total-invoices current-rating) u1))
    (new-paid (if paid (+ (get paid-invoices current-rating) u1) (get paid-invoices current-rating)))
    (new-default-rate (if (> new-total u0) 
                       (/ (* (- new-total new-paid) u100) new-total) 
                       u0))
    (new-rating (if (< new-default-rate u10) u90
                  (if (< new-default-rate u25) u70
                    (if (< new-default-rate u50) u50 u30))))
  )
    (map-set buyer-credit-ratings 
      { buyer: buyer }
      {
        rating: new-rating,
        total-invoices: new-total,
        paid-invoices: new-paid,
        default-rate: new-default-rate,
        last-updated: burn-block-height
      }
    )
  )
)

;; Public Functions

;; Create a new invoice for factoring
(define-public (create-invoice (buyer principal) (amount uint) (due-date uint))
  (let (
    (invoice-id (+ (var-get invoice-counter) u1))
    (fee-amount (calculate-platform-fee amount))
  )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> due-date burn-block-height) err-invalid-amount)
    
    ;; Create invoice record
    (map-set invoices
      { invoice-id: invoice-id }
      {
        seller: tx-sender,
        buyer: buyer,
        amount: amount,
        due-date: due-date,
        created-at: burn-block-height,
        status: "pending",
        advance-amount: u0,
        fee-amount: fee-amount,
        factor: none
      }
    )
    
    ;; Update seller profile
    (let (
      (current-profile (default-to 
        { total-invoices: u0, total-factored: u0, total-repaid: u0, active-invoices: u0, verified: false }
        (map-get? seller-profiles { seller: tx-sender })
      ))
    )
      (map-set seller-profiles
        { seller: tx-sender }
        {
          total-invoices: (+ (get total-invoices current-profile) u1),
          total-factored: (get total-factored current-profile),
          total-repaid: (get total-repaid current-profile),
          active-invoices: (+ (get active-invoices current-profile) u1),
          verified: (get verified current-profile)
        }
      )
    )
    
    (var-set invoice-counter invoice-id)
    (ok invoice-id)
  )
)

;; Verify invoice (admin function)
(define-public (verify-invoice (invoice-id uint))
  (let (
    (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status invoice) "pending") err-invalid-status)
    
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { status: "verified" })
    )
    (ok true)
  )
)

;; Factor (purchase) an invoice
(define-public (factor-invoice (invoice-id uint))
  (let (
    (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
    (advance-amount (calculate-advance-amount (get amount invoice)))
    (fee-amount (get fee-amount invoice))
    (total-cost (+ advance-amount fee-amount))
  )
    (asserts! (is-eq (get status invoice) "verified") err-invalid-status)
    (asserts! (is-none (get factor invoice)) err-already-exists)
    
    ;; Check buyer credit rating
    (let (
      (buyer-rating (default-to 
        { rating: u50, total-invoices: u0, paid-invoices: u0, default-rate: u0, last-updated: u0 }
        (map-get? buyer-credit-ratings { buyer: (get buyer invoice) })
      ))
    )
      (asserts! (>= (get rating buyer-rating) u30) err-unauthorized)
    )
    
    ;; Transfer advance to seller
    (try! (stx-transfer? advance-amount tx-sender (get seller invoice)))
    
    ;; Transfer fee to contract
    (try! (stx-transfer? fee-amount tx-sender (as-contract tx-sender)))
    
    ;; Update invoice
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { 
        status: "funded",
        advance-amount: advance-amount,
        factor: (some tx-sender)
      })
    )
    
    ;; Update factor pool
    (let (
      (current-pool (default-to 
        { available-funds: u0, total-invested: u0, active-investments: u0, returns-earned: u0 }
        (map-get? factor-pool { factor: tx-sender })
      ))
    )
      (map-set factor-pool
        { factor: tx-sender }
        {
          available-funds: (get available-funds current-pool),
          total-invested: (+ (get total-invested current-pool) total-cost),
          active-investments: (+ (get active-investments current-pool) u1),
          returns-earned: (get returns-earned current-pool)
        }
      )
    )
    
    ;; Update seller profile
    (let (
      (current-profile (unwrap! (map-get? seller-profiles { seller: (get seller invoice) }) err-not-found))
    )
      (map-set seller-profiles
        { seller: (get seller invoice) }
        (merge current-profile { total-factored: (+ (get total-factored current-profile) advance-amount) })
      )
    )
    
    (ok true)
  )
)

;; Pay invoice (buyer pays the full amount)
(define-public (pay-invoice (invoice-id uint))
  (let (
    (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
    (factor-principal (unwrap! (get factor invoice) err-not-found))
  )
    (asserts! (is-eq tx-sender (get buyer invoice)) err-unauthorized)
    (asserts! (is-eq (get status invoice) "funded") err-invalid-status)
    
    ;; Transfer full amount to factor
    (try! (stx-transfer? (get amount invoice) tx-sender factor-principal))
    
    ;; Update invoice status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { status: "paid" })
    )
    
    ;; Update buyer credit rating (positive payment)
    (update-buyer-rating (get buyer invoice) true)
    
    ;; Update factor pool returns
    (let (
      (current-pool (unwrap! (map-get? factor-pool { factor: factor-principal }) err-not-found))
      (profit (- (get amount invoice) (get advance-amount invoice)))
    )
      (map-set factor-pool
        { factor: factor-principal }
        (merge current-pool { 
          active-investments: (- (get active-investments current-pool) u1),
          returns-earned: (+ (get returns-earned current-pool) profit)
        })
      )
    )
    
    ;; Update seller profile
    (let (
      (current-profile (unwrap! (map-get? seller-profiles { seller: (get seller invoice) }) err-not-found))
    )
      (map-set seller-profiles
        { seller: (get seller invoice) }
        (merge current-profile { 
          total-repaid: (+ (get total-repaid current-profile) (get amount invoice)),
          active-invoices: (- (get active-invoices current-profile) u1)
        })
      )
    )
    
    (ok true)
  )
)

;; Mark invoice as defaulted (factor can call after due date)
(define-public (mark-defaulted (invoice-id uint))
  (let (
    (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (unwrap! (get factor invoice) err-unauthorized)) err-unauthorized)
    (asserts! (is-eq (get status invoice) "funded") err-invalid-status)
    (asserts! (>= burn-block-height (get due-date invoice)) err-unauthorized)
    
    ;; Update invoice status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { status: "defaulted" })
    )
    
    ;; Update buyer credit rating (negative payment)
    (update-buyer-rating (get buyer invoice) false)
    
    ;; Update factor pool
    (let (
      (current-pool (unwrap! (map-get? factor-pool { factor: tx-sender }) err-not-found))
    )
      (map-set factor-pool
        { factor: tx-sender }
        (merge current-pool { 
          active-investments: (- (get active-investments current-pool) u1)
        })
      )
    )
    
    (ok true)
  )
)

;; Admin function to update factor rate
(define-public (set-factor-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u100) err-invalid-amount)
    (var-set factor-rate new-rate)
    (ok true)
  )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee new-fee)
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-invoice (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-buyer-rating (buyer principal))
  (map-get? buyer-credit-ratings { buyer: buyer })
)

(define-read-only (get-seller-profile (seller principal))
  (map-get? seller-profiles { seller: seller })
)

(define-read-only (get-factor-pool (factor principal))
  (map-get? factor-pool { factor: factor })
)

(define-read-only (get-factor-rate)
  (var-get factor-rate)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

(define-read-only (get-invoice-counter)
  (var-get invoice-counter)
)


;; title: invoice-factoring
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

