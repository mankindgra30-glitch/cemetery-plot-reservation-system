;; title: cemetery_plot_reservation_system
;; version: 1.0.0
;; summary: Smart contract for Cemetery Plot Reservation System

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-RESERVED (err u409))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-INVALID-STATUS (err u422))

(define-data-var total-plots uint u0)
(define-data-var next-plot-id uint u1)

(define-map plots
  { plot-id: uint }
  {
    location: (string-ascii 100),
    status: (string-ascii 20),
    owner: principal,
    reserved-at: uint,
    expiration: uint
  }
)

(define-map reservations
  { reservation-id: uint }
  {
    plot-id: uint,
    customer: principal,
    customer-name: (string-ascii 100),
    reservation-date: uint,
    status: (string-ascii 20)
  }
)

(define-map plot-availability
  { plot-id: uint }
  { is-available: bool }
)

(define-public (add-plot (location (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (let ((plot-id (var-get next-plot-id)))
      (map-set plots
        { plot-id: plot-id }
        {
          location: location,
          status: "available",
          owner: tx-sender,
          reserved-at: u0,
          expiration: u0
        }
      )
      (map-set plot-availability { plot-id: plot-id } { is-available: true })
      (var-set total-plots (+ (var-get total-plots) u1))
      (var-set next-plot-id (+ plot-id u1))
      (ok plot-id)
    )
  )
)

(define-public (reserve-plot (plot-id uint) (customer-name (string-ascii 100)) (duration-blocks uint))
  (let ((plot (map-get? plots { plot-id: plot-id })))
    (asserts! (is-some plot) ERR-NOT-FOUND)
    (let ((plot-data (unwrap! plot ERR-NOT-FOUND)))
      (asserts! (is-eq (get status plot-data) "available") ERR-ALREADY-RESERVED)
      (let ((reservation-id (var-get next-plot-id)))
        (map-set plots
          { plot-id: plot-id }
          {
            location: (get location plot-data),
            status: "reserved",
            owner: tx-sender,
            reserved-at: burn-block-height,
            expiration: (+ burn-block-height duration-blocks)
          }
        )
        (map-set reservations
          { reservation-id: reservation-id }
          {
            plot-id: plot-id,
            customer: tx-sender,
            customer-name: customer-name,
            reservation-date: burn-block-height,
            status: "active"
          }
        )
        (map-set plot-availability { plot-id: plot-id } { is-available: false })
        (var-set next-plot-id (+ reservation-id u1))
        (ok reservation-id)
      )
    )
  )
)

(define-public (release-plot (plot-id uint))
  (let ((plot (map-get? plots { plot-id: plot-id })))
    (asserts! (is-some plot) ERR-NOT-FOUND)
    (let ((plot-data (unwrap! plot ERR-NOT-FOUND)))
      (asserts! (is-eq (get owner plot-data) tx-sender) ERR-UNAUTHORIZED)
      (map-set plots
        { plot-id: plot-id }
        {
          location: (get location plot-data),
          status: "available",
          owner: tx-sender,
          reserved-at: u0,
          expiration: u0
        }
      )
      (map-set plot-availability { plot-id: plot-id } { is-available: true })
      (ok true)
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let ((reservation (map-get? reservations { reservation-id: reservation-id })))
    (asserts! (is-some reservation) ERR-NOT-FOUND)
    (let ((res-data (unwrap! reservation ERR-NOT-FOUND)))
      (asserts! (is-eq (get customer res-data) tx-sender) ERR-UNAUTHORIZED)
      (let ((plot-id (get plot-id res-data)))
        (map-set reservations
          { reservation-id: reservation-id }
          {
            plot-id: plot-id,
            customer: (get customer res-data),
            customer-name: (get customer-name res-data),
            reservation-date: (get reservation-date res-data),
            status: "cancelled"
          }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-plot-info (plot-id uint))
  (map-get? plots { plot-id: plot-id })
)

(define-read-only (is-plot-available (plot-id uint))
  (default-to false (get is-available (map-get? plot-availability { plot-id: plot-id })))
)

(define-read-only (get-reservation-details (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)
