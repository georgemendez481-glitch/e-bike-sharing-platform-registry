;; title: e_bike_sharing_platform_registry
;; version: 1.0.0
;; summary: Smart contract for E-Bike Sharing Platform Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var platform-count uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map platforms
  { platform-id: uint }
  {
    name: (string-ascii 100),
    operator: principal,
    city: (string-ascii 50),
    bike-count: uint,
    created-at: uint,
    active: bool
  }
)

(define-map bikes
  { bike-id: uint }
  {
    platform-id: uint,
    status: (string-ascii 20),
    location: (string-ascii 100),
    last-maintenance: uint,
    owner: principal
  }
)

(define-map user-rentals
  { user: principal, rental-id: uint }
  {
    bike-id: uint,
    platform-id: uint,
    start-time: uint,
    end-time: (optional uint),
    cost: uint
  }
)

(define-public (register-platform (name (string-ascii 100)) (city (string-ascii 50)))
  (let ((new-id (+ (var-get platform-count) u1)))
    (if (> (len name) u0)
      (begin
        (map-set platforms
          { platform-id: new-id }
          {
            name: name,
            operator: tx-sender,
            city: city,
            bike-count: u0,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set platform-count new-id)
        (ok new-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-bike (platform-id uint) (location (string-ascii 100)))
  (match (map-get? platforms { platform-id: platform-id })
    platform (if (is-eq (get operator platform) tx-sender)
      (let ((bike-id (+ platform-id u1000)))
        (map-set bikes
          { bike-id: bike-id }
          {
            platform-id: platform-id,
            status: "available",
            location: location,
            last-maintenance: burn-block-height,
            owner: tx-sender
          }
        )
        (map-set platforms
          { platform-id: platform-id }
          (merge platform { bike-count: (+ (get bike-count platform) u1) })
        )
        (ok bike-id)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (start-rental (bike-id uint) (rental-id uint))
  (match (map-get? bikes { bike-id: bike-id })
    bike (if (is-eq (get status bike) "available")
      (begin
        (map-set bikes
          { bike-id: bike-id }
          (merge bike { status: "rented" })
        )
        (map-set user-rentals
          { user: tx-sender, rental-id: rental-id }
          {
            bike-id: bike-id,
            platform-id: (get platform-id bike),
            start-time: burn-block-height,
            end-time: none,
            cost: u0
          }
        )
        (ok rental-id)
      )
      (err ERR-INVALID-INPUT)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (end-rental (rental-id uint) (cost uint))
  (match (map-get? user-rentals { user: tx-sender, rental-id: rental-id })
    rental (begin
      (map-set user-rentals
        { user: tx-sender, rental-id: rental-id }
        (merge rental { end-time: (some burn-block-height), cost: cost })
      )
      (match (map-get? bikes { bike-id: (get bike-id rental) })
        bike (map-set bikes
          { bike-id: (get bike-id rental) }
          (merge bike { status: "available" })
        )
        true
      )
      (ok rental-id)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-platform (platform-id uint))
  (match (map-get? platforms { platform-id: platform-id })
    platform (if (is-eq (get operator platform) tx-sender)
      (begin
        (map-set platforms
          { platform-id: platform-id }
          (merge platform { active: false })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-platform (platform-id uint))
  (map-get? platforms { platform-id: platform-id })
)

(define-read-only (get-bike-status (bike-id uint))
  (map-get? bikes { bike-id: bike-id })
)

(define-read-only (get-rental-info (user principal) (rental-id uint))
  (map-get? user-rentals { user: user, rental-id: rental-id })
)
