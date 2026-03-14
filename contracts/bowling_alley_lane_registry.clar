;; title: bowling_alley_lane_registry
;; version: 1.0.0
;; summary: Smart contract for Bowling Alley Lane Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-LANE u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map lanes
  { lane-id: uint }
  {
    alley-name: (string-ascii 100),
    lane-number: uint,
    availability: bool,
    hourly-rate: uint,
    owner: principal,
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    lane-id: uint,
    customer: principal,
    booking-time: uint,
    duration-hours: uint,
    total-cost: uint,
    booked-at: uint
  }
)

(define-data-var next-lane-id uint u1)
(define-data-var next-booking-id uint u1)

(define-public (register-lane (alley-name (string-ascii 100)) (lane-number uint) (hourly-rate uint))
  (let
    ((lane-id (var-get next-lane-id)))
    (map-set lanes
      { lane-id: lane-id }
      {
        alley-name: alley-name,
        lane-number: lane-number,
        availability: true,
        hourly-rate: hourly-rate,
        owner: tx-sender,
        created-at: burn-block-height
      }
    )
    (var-set next-lane-id (+ lane-id u1))
    (ok lane-id)
  )
)

(define-public (book-lane (lane-id uint) (duration-hours uint))
  (match (map-get? lanes { lane-id: lane-id })
    lane-data
      (if (get availability lane-data)
        (let
          (
            (total-cost (* (get hourly-rate lane-data) duration-hours))
            (booking-id (var-get next-booking-id))
          )
          (map-set lanes { lane-id: lane-id } (merge lane-data { availability: false }))
          (map-set bookings
            { booking-id: booking-id }
            {
              lane-id: lane-id,
              customer: tx-sender,
              booking-time: burn-block-height,
              duration-hours: duration-hours,
              total-cost: total-cost,
              booked-at: burn-block-height
            }
          )
          (var-set next-booking-id (+ booking-id u1))
          (ok booking-id)
        )
        (err ERR-ALREADY-BOOKED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (release-lane (lane-id uint))
  (match (map-get? lanes { lane-id: lane-id })
    lane-data
      (if (is-eq (get owner lane-data) tx-sender)
        (begin
          (map-set lanes { lane-id: lane-id } (merge lane-data { availability: true }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-lane-rate (lane-id uint) (new-rate uint))
  (match (map-get? lanes { lane-id: lane-id })
    lane-data
      (if (is-eq (get owner lane-data) tx-sender)
        (begin
          (map-set lanes { lane-id: lane-id } (merge lane-data { hourly-rate: new-rate }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-lane (lane-id uint))
  (map-get? lanes { lane-id: lane-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (is-lane-available (lane-id uint))
  (match (map-get? lanes { lane-id: lane-id })
    lane-data (ok (get availability lane-data))
    (err ERR-NOT-FOUND)
  )
)
