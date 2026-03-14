;; title: banquet_hall_management_registry
;; version: 1.0.0
;; summary: Smart contract for Banquet Hall Management Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var total-halls uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map halls
  { hall-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    capacity: uint,
    price-per-hour: uint,
    is-active: bool,
    created-at: uint,
    location: (string-ascii 150)
  }
)

(define-map bookings
  { booking-id: uint }
  {
    hall-id: uint,
    booker: principal,
    booking-date: uint,
    hours: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map hall-reviews
  { review-id: uint }
  {
    hall-id: uint,
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 256),
    created-at: uint
  }
)

(define-data-var total-bookings uint u0)
(define-data-var total-reviews uint u0)

(define-public (register-hall
  (name (string-ascii 100))
  (capacity uint)
  (price-per-hour uint)
  (location (string-ascii 150))
)
  (let (
    (hall-id (+ (var-get total-halls) u1))
  )
    (if (or (is-eq capacity u0) (is-eq price-per-hour u0))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set halls
          { hall-id: hall-id }
          {
            name: name,
            owner: tx-sender,
            capacity: capacity,
            price-per-hour: price-per-hour,
            is-active: true,
            created-at: burn-block-height,
            location: location
          }
        )
        (var-set total-halls hall-id)
        (ok hall-id)
      )
    )
  )
)

(define-public (deactivate-hall (hall-id uint))
  (let (
    (hall (map-get? halls { hall-id: hall-id }))
  )
    (match hall
      hall-data
        (if (is-eq (get owner hall-data) tx-sender)
          (begin
            (map-set halls
              { hall-id: hall-id }
              (merge hall-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (book-hall
  (hall-id uint)
  (booking-date uint)
  (hours uint)
)
  (let (
    (hall (map-get? halls { hall-id: hall-id }))
    (booking-id (+ (var-get total-bookings) u1))
    (total-cost u0)
  )
    (match hall
      hall-data
        (if (get is-active hall-data)
          (let (
            (calculated-cost (* (get price-per-hour hall-data) hours))
          )
            (begin
              (map-set bookings
                { booking-id: booking-id }
                {
                  hall-id: hall-id,
                  booker: tx-sender,
                  booking-date: booking-date,
                  hours: hours,
                  total-cost: calculated-cost,
                  status: "confirmed",
                  created-at: burn-block-height
                }
              )
              (var-set total-bookings booking-id)
              (ok booking-id)
            )
          )
          (err ERR-NOT-FOUND)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-review
  (hall-id uint)
  (rating uint)
  (comment (string-ascii 256))
)
  (let (
    (hall (map-get? halls { hall-id: hall-id }))
    (review-id (+ (var-get total-reviews) u1))
  )
    (if (or (< rating u1) (> rating u5))
      (err ERR-INVALID-INPUT)
      (match hall
        hall-data
          (begin
            (map-set hall-reviews
              { review-id: review-id }
              {
                hall-id: hall-id,
                reviewer: tx-sender,
                rating: rating,
                comment: comment,
                created-at: burn-block-height
              }
            )
            (var-set total-reviews review-id)
            (ok review-id)
          )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-read-only (get-hall (hall-id uint))
  (map-get? halls { hall-id: hall-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-hall-count)
  (ok (var-get total-halls))
)
