;; Invoice Trading - Manages invoice submission, discount calculation, investor bidding, payout distribution
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid (err u103))
(define-data-var invoice-id-nonce uint u0)
(define-data-var total-volume uint u0)
(define-map invoices uint {
    supplier: principal, buyer: principal, amount: uint, due-date: uint,
    discount-rate: uint, status: (string-ascii 20), investor: (optional principal)
})
(define-map bids { invoice-id: uint, investor: principal } {
    discount-rate: uint, placed-at: uint
})
(define-public (submit-invoice (buyer principal) (amount uint) (due-date uint))
    (let ((new-id (+ (var-get invoice-id-nonce) u1)))
        (asserts! (> amount u0) err-invalid)
        (map-set invoices new-id {
            supplier: tx-sender, buyer: buyer, amount: amount, due-date: due-date,
            discount-rate: u0, status: "pending", investor: none
        })
        (var-set invoice-id-nonce new-id)
        (ok new-id)
    )
)
(define-public (place-bid (invoice-id uint) (discount-rate uint))
    (let ((invoice (unwrap! (map-get? invoices invoice-id) err-not-found)))
        (asserts! (is-eq (get status invoice) "pending") err-invalid)
        (map-set bids { invoice-id: invoice-id, investor: tx-sender } {
            discount-rate: discount-rate, placed-at: block-height
        })
        (ok true)
    )
)
(define-public (accept-bid (invoice-id uint) (investor principal))
    (let ((invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
          (bid (unwrap! (map-get? bids { invoice-id: invoice-id, investor: investor }) err-not-found))
          (amount (get amount invoice))
          (discount (/ (* amount (get discount-rate bid)) u100))
          (payout (- amount discount)))
        (asserts! (is-eq tx-sender (get supplier invoice)) err-unauthorized)
        (try! (stx-transfer? payout investor tx-sender))
        (map-set invoices invoice-id (merge invoice {
            investor: (some investor), discount-rate: (get discount-rate bid), status: "sold"
        }))
        (var-set total-volume (+ (var-get total-volume) amount))
        (ok payout)
    )
)
(define-public (settle-invoice (invoice-id uint))
    (let ((invoice (unwrap! (map-get? invoices invoice-id) err-not-found))
          (amount (get amount invoice)))
        (asserts! (is-eq tx-sender (get buyer invoice)) err-unauthorized)
        (try! (stx-transfer? amount tx-sender (unwrap! (get investor invoice) err-not-found)))
        (map-set invoices invoice-id (merge invoice { status: "settled" }))
        (ok true)
    )
)
(define-read-only (get-invoice (invoice-id uint)) (ok (map-get? invoices invoice-id)))
(define-read-only (get-bid (invoice-id uint) (investor principal)) (ok (map-get? bids { invoice-id: invoice-id, investor: investor })))
(define-read-only (get-total-volume) (ok (var-get total-volume)))
