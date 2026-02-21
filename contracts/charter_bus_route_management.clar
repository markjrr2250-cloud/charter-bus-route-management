;; title: charter_bus_route_management
;; version: 1.0.0
;; summary: Smart contract for Charter Bus Route Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ROUTE-EXISTS u409)
(define-constant ERR-BOOKING-FAILED u500)

(define-data-var next-route-id uint u0)
(define-data-var next-booking-id uint u0)

(define-map routes
  { route-id: uint }
  {
    name: (string-ascii 100),
    origin: (string-ascii 50),
    destination: (string-ascii 50),
    capacity: uint,
    price-per-seat: uint,
    active: bool,
    created-at: uint,
    operator: principal
  }
)

(define-map route-bookings
  { booking-id: uint }
  {
    route-id: uint,
    passenger: principal,
    seats-booked: uint,
    total-cost: uint,
    booking-date: uint,
    status: (string-ascii 20)
  }
)

(define-map route-availability
  { route-id: uint }
  {
    seats-available: uint,
    seats-booked: uint
  }
)

(define-public (create-route (name (string-ascii 100)) (origin (string-ascii 50)) (destination (string-ascii 50)) (capacity uint) (price-per-seat uint))
  (begin
    (asserts! (> capacity u0) (err ERR-INVALID-INPUT))
    (asserts! (> price-per-seat u0) (err ERR-INVALID-INPUT))
    (let ((route-id (var-get next-route-id)))
      (map-set routes
        { route-id: route-id }
        {
          name: name,
          origin: origin,
          destination: destination,
          capacity: capacity,
          price-per-seat: price-per-seat,
          active: true,
          created-at: burn-block-height,
          operator: tx-sender
        }
      )
      (map-set route-availability
        { route-id: route-id }
        {
          seats-available: capacity,
          seats-booked: u0
        }
      )
      (var-set next-route-id (+ route-id u1))
      (ok route-id)
    )
  )
)

(define-public (book-seats (route-id uint) (seats-to-book uint))
  (begin
    (asserts! (> seats-to-book u0) (err ERR-INVALID-INPUT))
    (let ((route (map-get? routes { route-id: route-id })))
      (asserts! (is-some route) (err ERR-NOT-FOUND))
      (let ((route-data (unwrap! route (err ERR-NOT-FOUND)))
            (availability (map-get? route-availability { route-id: route-id }))
            (booking-id (var-get next-booking-id)))
        (asserts! (is-some availability) (err ERR-BOOKING-FAILED))
        (let ((avail-data (unwrap! availability (err ERR-BOOKING-FAILED)))
              (total-cost (* seats-to-book (get price-per-seat route-data))))
          (asserts! (>= (get seats-available avail-data) seats-to-book) (err ERR-BOOKING-FAILED))
          (map-set route-bookings
            { booking-id: booking-id }
            {
              route-id: route-id,
              passenger: tx-sender,
              seats-booked: seats-to-book,
              total-cost: total-cost,
              booking-date: burn-block-height,
              status: "confirmed"
            }
          )
          (map-set route-availability
            { route-id: route-id }
            {
              seats-available: (- (get seats-available avail-data) seats-to-book),
              seats-booked: (+ (get seats-booked avail-data) seats-to-book)
            }
          )
          (var-set next-booking-id (+ booking-id u1))
          (ok booking-id)
        )
      )
    )
  )
)

(define-public (cancel-booking (booking-id uint))
  (let ((booking (map-get? route-bookings { booking-id: booking-id })))
    (asserts! (is-some booking) (err ERR-NOT-FOUND))
    (let ((booking-data (unwrap! booking (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get passenger booking-data) tx-sender) (err ERR-UNAUTHORIZED))
      (let ((route-id (get route-id booking-data))
            (seats-booked (get seats-booked booking-data))
            (availability (map-get? route-availability { route-id: route-id })))
        (asserts! (is-some availability) (err ERR-BOOKING-FAILED))
        (let ((avail-data (unwrap! availability (err ERR-BOOKING-FAILED))))
          (map-set route-bookings
            { booking-id: booking-id }
            (merge booking-data { status: "cancelled" })
          )
          (map-set route-availability
            { route-id: route-id }
            {
              seats-available: (+ (get seats-available avail-data) seats-booked),
              seats-booked: (- (get seats-booked avail-data) seats-booked)
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-route (route-id uint))
  (let ((route (map-get? routes { route-id: route-id })))
    (asserts! (is-some route) (err ERR-NOT-FOUND))
    (let ((route-data (unwrap! route (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get operator route-data) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set routes
        { route-id: route-id }
        (merge route-data { active: false })
      )
      (ok true)
    )
  )
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-route-availability (route-id uint))
  (map-get? route-availability { route-id: route-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? route-bookings { booking-id: booking-id })
)
