;; title: freight_container_leasing_registry
;; version: 1.0.0
;; summary: Smart contract for Freight Container Leasing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATE u422)
(define-constant ERR-LEASE-EXPIRED u403)

(define-data-var container-counter uint u0)
(define-data-var lease-counter uint u0)

(define-map containers
  { container-id: uint }
  {
    owner: principal,
    container-number: (string-ascii 20),
    container-type: (string-ascii 10),
    condition: (string-ascii 20),
    location: (string-ascii 50),
    created-at: uint
  }
)

(define-map leases
  { lease-id: uint }
  {
    container-id: uint,
    lessee: principal,
    lessor: principal,
    monthly-rate: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool
  }
)

(define-map container-availability
  { container-id: uint }
  { is-available: bool }
)

(define-read-only (get-container (container-id uint))
  (map-get? containers { container-id: container-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (is-container-available (container-id uint))
  (match (map-get? container-availability { container-id: container-id })
    availability (get is-available availability)
    false
  )
)

(define-public (register-container (container-number (string-ascii 20)) (container-type (string-ascii 10)) (location (string-ascii 50)))
  (let ((new-id (+ (var-get container-counter) u1)))
    (map-set containers
      { container-id: new-id }
      {
        owner: tx-sender,
        container-number: container-number,
        container-type: container-type,
        condition: "excellent",
        location: location,
        created-at: burn-block-height
      }
    )
    (map-set container-availability { container-id: new-id } { is-available: true })
    (var-set container-counter new-id)
    (ok new-id)
  )
)

(define-public (create-lease (container-id uint) (lessee principal) (monthly-rate uint) (duration-blocks uint))
  (match (map-get? containers { container-id: container-id })
    container
    (if (and (is-eq (get owner container) tx-sender) (is-container-available container-id))
      (let ((new-lease-id (+ (var-get lease-counter) u1)))
        (map-set leases
          { lease-id: new-lease-id }
          {
            container-id: container-id,
            lessee: lessee,
            lessor: tx-sender,
            monthly-rate: monthly-rate,
            start-block: burn-block-height,
            end-block: (+ burn-block-height duration-blocks),
            is-active: true
          }
        )
        (map-set container-availability { container-id: container-id } { is-available: false })
        (var-set lease-counter new-lease-id)
        (ok new-lease-id)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (return-container (lease-id uint) (new-condition (string-ascii 20)))
  (match (map-get? leases { lease-id: lease-id })
    lease
    (if (is-eq (get lessee lease) tx-sender)
      (let ((container-id (get container-id lease)))
        (map-set leases
          { lease-id: lease-id }
          (merge lease { is-active: false })
        )
        (map-set container-availability { container-id: container-id } { is-available: true })
        (map-set containers
          { container-id: container-id }
          (merge
            (unwrap! (map-get? containers { container-id: container-id }) (err ERR-NOT-FOUND))
            { condition: new-condition }
          )
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-container-location (container-id uint) (new-location (string-ascii 50)))
  (match (map-get? containers { container-id: container-id })
    container
    (if (is-eq (get owner container) tx-sender)
      (begin
        (map-set containers
          { container-id: container-id }
          (merge container { location: new-location })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)
