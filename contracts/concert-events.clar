;; Concert Promotion Services Contract
;; Manages event platform with venue booking, artist coordination, and ticket sales

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-sold-out (err u104))

(define-map events
  { event-id: uint }
  {
    venue: (string-ascii 128),
    artist: (string-ascii 128),
    promoter: principal,
    date: uint,
    total-tickets: uint,
    tickets-sold: uint,
    ticket-price: uint,
    status: (string-ascii 20)
  }
)

(define-map ticket-purchases
  { purchase-id: uint }
  {
    event-id: uint,
    buyer: principal,
    quantity: uint,
    total-paid: uint,
    timestamp: uint
  }
)

(define-data-var event-nonce uint u0)
(define-data-var purchase-nonce uint u0)

(define-read-only (get-event (event-id uint))
  (ok (map-get? events { event-id: event-id }))
)

(define-read-only (get-purchase (purchase-id uint))
  (ok (map-get? ticket-purchases { purchase-id: purchase-id }))
)

(define-public (create-event
  (venue (string-ascii 128))
  (artist (string-ascii 128))
  (date uint)
  (total-tickets uint)
  (ticket-price uint))
  (let
    (
      (event-id (+ (var-get event-nonce) u1))
    )
    (map-set events
      { event-id: event-id }
      {
        venue: venue,
        artist: artist,
        promoter: tx-sender,
        date: date,
        total-tickets: total-tickets,
        tickets-sold: u0,
        ticket-price: ticket-price,
        status: "scheduled"
      }
    )
    (var-set event-nonce event-id)
    (ok event-id)
  )
)

(define-public (purchase-tickets
  (event-id uint)
  (quantity uint))
  (let
    (
      (event (unwrap! (map-get? events { event-id: event-id }) err-not-found))
      (available (- (get total-tickets event) (get tickets-sold event)))
      (purchase-id (+ (var-get purchase-nonce) u1))
      (total-cost (* quantity (get ticket-price event)))
    )
    (asserts! (>= available quantity) err-sold-out)
    (map-set events
      { event-id: event-id }
      (merge event { tickets-sold: (+ (get tickets-sold event) quantity) })
    )
    (map-set ticket-purchases
      { purchase-id: purchase-id }
      {
        event-id: event-id,
        buyer: tx-sender,
        quantity: quantity,
        total-paid: total-cost,
        timestamp: burn-block-height
      }
    )
    (var-set purchase-nonce purchase-id)
    (ok purchase-id)
  )
)

(define-public (update-event-status
  (event-id uint)
  (new-status (string-ascii 20)))
  (let
    (
      (event (unwrap! (map-get? events { event-id: event-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get promoter event)) err-owner-only)
    (map-set events
      { event-id: event-id }
      (merge event { status: new-status })
    )
    (ok true)
  )
)

