;; title: guest_lodging_registry
;; version: 1.0.0
;; summary: Smart contract for Guest Lodging Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-CAPACITY-FULL u503)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-property-id uint u1)
(define-data-var next-booking-id uint u1)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    capacity: uint,
    price-per-night: uint,
    created-at: uint,
    active: bool
  }
)

(define-map bookings
  { booking-id: uint }
  {
    property-id: uint,
    guest: principal,
    check-in: uint,
    check-out: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map property-availability
  { property-id: uint, date: uint }
  { available: bool }
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

(define-public (register-property
  (name (string-ascii 100))
  (location (string-ascii 200))
  (capacity uint)
  (price-per-night uint)
)
  (let ((property-id (var-get next-property-id)))
    (if (or (is-eq capacity u0) (is-eq price-per-night u0))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set properties
          { property-id: property-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            capacity: capacity,
            price-per-night: price-per-night,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set next-property-id (+ property-id u1))
        (ok property-id)
      )
    )
  )
)

(define-public (book-property
  (property-id uint)
  (check-in uint)
  (check-out uint)
)
  (let (
    (property (map-get? properties { property-id: property-id }))
    (booking-id (var-get next-booking-id))
    (nights (- check-out check-in))
  )
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (or (is-eq nights u0) (> check-in check-out))
        (err ERR-INVALID-INPUT)
        (let ((total-cost (* nights (get price-per-night (unwrap-panic property)))))
          (begin
            (map-set bookings
              { booking-id: booking-id }
              {
                property-id: property-id,
                guest: tx-sender,
                check-in: check-in,
                check-out: check-out,
                total-cost: total-cost,
                status: "confirmed",
                created-at: burn-block-height
              }
            )
            (var-set next-booking-id (+ booking-id u1))
            (ok booking-id)
          )
        )
      )
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get guest (unwrap-panic booking)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set bookings
            { booking-id: booking-id }
            (merge (unwrap-panic booking) { status: "cancelled" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-property (property-id uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic property)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set properties
            { property-id: property-id }
            (merge (unwrap-panic property) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-nightly-rate (property-id uint) (new-price uint))
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic property)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (is-eq new-price u0)
          (err ERR-INVALID-INPUT)
          (begin
            (map-set properties
              { property-id: property-id }
              (merge (unwrap-panic property) { price-per-night: new-price })
            )
            (ok true)
          )
        )
      )
    )
  )
)
