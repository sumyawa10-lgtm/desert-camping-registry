;; title: desert_camping_registry
;; version: 1.0.0
;; summary: Smart contract for Desert Camping Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-site-id uint u1)
(define-data-var total-registrations uint u0)

(define-map camping-sites
  { site-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    owner: principal,
    capacity: uint,
    price-per-night: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map registrations
  { registration-id: uint }
  {
    site-id: uint,
    camper: principal,
    check-in: uint,
    check-out: uint,
    nights: uint,
    total-cost: uint,
    registered-at: uint
  }
)

(define-map site-reviews
  { site-id: uint, reviewer: principal }
  {
    rating: uint,
    comment: (string-ascii 256),
    reviewed-at: uint
  }
)

(define-public (register-camping-site (name (string-ascii 100)) (location (string-ascii 100)) (capacity uint) (price-per-night uint))
  (let ((site-id (var-get next-site-id)))
    (if (and (> capacity u0) (> price-per-night u0))
      (begin
        (map-set camping-sites
          { site-id: site-id }
          {
            name: name,
            location: location,
            owner: tx-sender,
            capacity: capacity,
            price-per-night: price-per-night,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set next-site-id (+ site-id u1))
        (ok site-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (book-camping-site (site-id uint) (check-in uint) (check-out uint))
  (let (
    (site (map-get? camping-sites { site-id: site-id }))
    (nights (- check-out check-in))
    (reg-id (+ (var-get total-registrations) u1))
  )
    (if (is-some site)
      (if (> nights u0)
        (let ((site-data (unwrap! site (err ERR-NOT-FOUND))))
          (if (get is-active site-data)
            (let ((total-cost (* nights (get price-per-night site-data))))
              (map-set registrations
                { registration-id: reg-id }
                {
                  site-id: site-id,
                  camper: tx-sender,
                  check-in: check-in,
                  check-out: check-out,
                  nights: nights,
                  total-cost: total-cost,
                  registered-at: burn-block-height
                }
              )
              (var-set total-registrations reg-id)
              (ok reg-id)
            )
            (err ERR-UNAUTHORIZED)
          )
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-site (site-id uint))
  (let ((site (map-get? camping-sites { site-id: site-id })))
    (if (is-some site)
      (let ((site-data (unwrap! site (err ERR-NOT-FOUND))))
        (if (is-eq (get owner site-data) tx-sender)
          (begin
            (map-set camping-sites
              { site-id: site-id }
              (merge site-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (leave-review (site-id uint) (rating uint) (comment (string-ascii 256)))
  (if (and (>= rating u1) (<= rating u5))
    (begin
      (map-set site-reviews
        { site-id: site-id, reviewer: tx-sender }
        {
          rating: rating,
          comment: comment,
          reviewed-at: burn-block-height
        }
      )
      (ok true)
    )
    (err ERR-INVALID-INPUT)
  )
)

(define-read-only (get-site-info (site-id uint))
  (map-get? camping-sites { site-id: site-id })
)

(define-read-only (get-registration (registration-id uint))
  (map-get? registrations { registration-id: registration-id })
)

(define-read-only (get-site-review (site-id uint) (reviewer principal))
  (map-get? site-reviews { site-id: site-id, reviewer: reviewer })
)
