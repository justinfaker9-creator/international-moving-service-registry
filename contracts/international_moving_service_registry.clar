;; title: international_moving_service_registry
;; version: 1.0.0
;; summary: Smart contract for International Moving Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-FUNDS u500)

(define-map services
  { service-id: uint }
  {
    company-name: (string-ascii 100),
    owner: principal,
    origin-country: (string-ascii 50),
    destination-country: (string-ascii 50),
    price-per-unit: uint,
    rating: uint,
    active: bool,
    created-at: uint
  }
)

(define-map service-bookings
  { booking-id: uint }
  {
    service-id: uint,
    customer: principal,
    origin-address: (string-ascii 200),
    destination-address: (string-ascii 200),
    units: uint,
    total-cost: uint,
    status: (string-ascii 20),
    booked-at: uint
  }
)

(define-data-var next-service-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-service
  (company-name (string-ascii 100))
  (origin-country (string-ascii 50))
  (destination-country (string-ascii 50))
  (price-per-unit uint)
)
  (let ((service-id (var-get next-service-id)))
    (map-set services
      { service-id: service-id }
      {
        company-name: company-name,
        owner: tx-sender,
        origin-country: origin-country,
        destination-country: destination-country,
        price-per-unit: price-per-unit,
        rating: u0,
        active: true,
        created-at: burn-block-height
      }
    )
    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

(define-public (book-service
  (service-id uint)
  (origin-address (string-ascii 200))
  (destination-address (string-ascii 200))
  (units uint)
)
  (let (
    (service (map-get? services { service-id: service-id }))
    (booking-id (var-get next-booking-id))
  )
    (match service
      service-data
      (let ((total-cost (* units (get price-per-unit service-data))))
        (map-set service-bookings
          { booking-id: booking-id }
          {
            service-id: service-id,
            customer: tx-sender,
            origin-address: origin-address,
            destination-address: destination-address,
            units: units,
            total-cost: total-cost,
            status: "pending",
            booked-at: burn-block-height
          }
        )
        (var-set next-booking-id (+ booking-id u1))
        (ok booking-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-service-rating
  (service-id uint)
  (new-rating uint)
)
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
      (if (is-eq (get owner service-data) tx-sender)
        (begin
          (map-set services
            { service-id: service-id }
            (merge service-data { rating: new-rating })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-booking-status
  (booking-id uint)
  (new-status (string-ascii 20))
)
  (let ((booking (map-get? service-bookings { booking-id: booking-id })))
    (match booking
      booking-data
      (let ((service (map-get? services { service-id: (get service-id booking-data) })))
        (match service
          service-data
          (if (is-eq (get owner service-data) tx-sender)
            (begin
              (map-set service-bookings
                { booking-id: booking-id }
                (merge booking-data { status: new-status })
              )
              (ok true)
            )
            (err ERR-UNAUTHORIZED)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? service-bookings { booking-id: booking-id })
)

(define-read-only (get-service-count)
  (var-get next-service-id)
)
