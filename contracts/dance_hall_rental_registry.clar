;; title: dance_hall_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Dance Hall Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DATE u400)

(define-map dance-halls
  { hall-id: uint }
  { owner: principal, name: (string-ascii 100), capacity: uint, hourly-rate: uint, created-at: uint }
)

(define-map rental-bookings
  { booking-id: uint }
  { hall-id: uint, tenant: principal, start-time: uint, end-time: uint, total-cost: uint, status: (string-ascii 20) }
)

(define-map hall-availability
  { hall-id: uint, time-slot: uint }
  { is-available: bool }
)

(define-data-var next-hall-id uint u1)
(define-data-var next-booking-id uint u1)

(define-public (register-dance-hall (name (string-ascii 100)) (capacity uint) (hourly-rate uint))
  (let ((hall-id (var-get next-hall-id)))
    (map-set dance-halls
      { hall-id: hall-id }
      { owner: tx-sender, name: name, capacity: capacity, hourly-rate: hourly-rate, created-at: burn-block-height }
    )
    (var-set next-hall-id (+ hall-id u1))
    (ok hall-id)
  )
)

(define-public (book-dance-hall (hall-id uint) (start-time uint) (end-time uint))
  (let ((hall (map-get? dance-halls { hall-id: hall-id })))
    (if (is-none hall)
      (err ERR-NOT-FOUND)
      (let ((unwrapped-hall (unwrap! hall (err ERR-NOT-FOUND))))
        (let ((duration (- end-time start-time)))
          (let ((total-cost (* duration (get hourly-rate unwrapped-hall))))
            (let ((booking-id (var-get next-booking-id)))
              (map-set rental-bookings
                { booking-id: booking-id }
                { hall-id: hall-id, tenant: tx-sender, start-time: start-time, end-time: end-time, total-cost: total-cost, status: "confirmed" }
              )
              (var-set next-booking-id (+ booking-id u1))
              (ok booking-id)
            )
          )
        )
      )
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? rental-bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (let ((unwrapped-booking (unwrap! booking (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get tenant unwrapped-booking)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set rental-bookings
              { booking-id: booking-id }
              (merge unwrapped-booking { status: "cancelled" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-hall-rate (hall-id uint) (new-rate uint))
  (let ((hall (map-get? dance-halls { hall-id: hall-id })))
    (if (is-none hall)
      (err ERR-NOT-FOUND)
      (let ((unwrapped-hall (unwrap! hall (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner unwrapped-hall)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set dance-halls
              { hall-id: hall-id }
              (merge unwrapped-hall { hourly-rate: new-rate })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-dance-hall (hall-id uint))
  (map-get? dance-halls { hall-id: hall-id })
)

(define-read-only (get-booking-details (booking-id uint))
  (map-get? rental-bookings { booking-id: booking-id })
)

(define-read-only (get-next-hall-id)
  (var-get next-hall-id)
)
