;; title: ice_rink_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Ice Rink Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-rink-id uint u0)
(define-data-var next-booking-id uint u0)

(define-map rinks
  { rink-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    hourly-rate: uint,
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    rink-id: uint,
    tenant: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map rink-availability
  { rink-id: uint, block-height: uint }
  { is-available: bool }
)

(define-public (register-rink (name (string-ascii 100)) (location (string-ascii 200)) (hourly-rate uint))
  (let ((rink-id (var-get next-rink-id)))
    (map-set rinks
      { rink-id: rink-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        hourly-rate: hourly-rate,
        created-at: burn-block-height
      }
    )
    (var-set next-rink-id (+ rink-id u1))
    (ok rink-id)
  )
)

(define-public (book-rink (rink-id uint) (start-block uint) (end-block uint))
  (let (
    (rink (map-get? rinks { rink-id: rink-id }))
    (duration (- end-block start-block))
    (booking-id (var-get next-booking-id))
  )
    (if (is-none rink)
      (err ERR-NOT-FOUND)
      (let ((unwrapped-rink (unwrap-panic rink)))
        (let ((cost (* duration (get hourly-rate unwrapped-rink))))
          (if (>= start-block end-block)
            (err ERR-INVALID-TIME)
            (begin
              (map-set bookings
                { booking-id: booking-id }
                {
                  rink-id: rink-id,
                  tenant: tx-sender,
                  start-block: start-block,
                  end-block: end-block,
                  total-cost: cost,
                  status: "active",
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
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? bookings { booking-id: booking-id })))
    (if (is-none booking)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get tenant (unwrap-panic booking))))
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

(define-public (update-hourly-rate (rink-id uint) (new-rate uint))
  (let ((rink (map-get? rinks { rink-id: rink-id })))
    (if (is-none rink)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic rink))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set rinks
            { rink-id: rink-id }
            (merge (unwrap-panic rink) { hourly-rate: new-rate })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-rink (rink-id uint))
  (map-get? rinks { rink-id: rink-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-next-rink-id)
  (var-get next-rink-id)
)
