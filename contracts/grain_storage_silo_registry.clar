;; title: grain_storage_silo_registry
;; version: 1.0.0
;; summary: Smart contract for Grain Storage Silo Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-CAPACITY u422)

(define-data-var silo-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map silos
  { silo-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    capacity: uint,
    current-grain: uint,
    grain-type: (string-ascii 50),
    created-at: uint,
    last-updated: uint
  }
)

(define-map silo-owners
  { owner: principal }
  { silo-ids: (list 50 uint) }
)

(define-read-only (get-silo (silo-id uint))
  (map-get? silos { silo-id: silo-id })
)

(define-read-only (get-silo-capacity-status (silo-id uint))
  (let ((silo (map-get? silos { silo-id: silo-id })))
    (if (is-some silo)
      (ok {
        capacity: (get capacity (unwrap! silo (err ERR-NOT-FOUND))),
        current: (get current-grain (unwrap! silo (err ERR-NOT-FOUND))),
        available: (- (get capacity (unwrap! silo (err ERR-NOT-FOUND))) (get current-grain (unwrap! silo (err ERR-NOT-FOUND))))
      })
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-owner-silos (owner principal))
  (map-get? silo-owners { owner: owner })
)

(define-public (register-silo (location (string-ascii 100)) (capacity uint) (grain-type (string-ascii 50)))
  (let ((new-id (+ (var-get silo-counter) u1)))
    (if (or (is-eq capacity u0) (> (len location) u100))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set silos
          { silo-id: new-id }
          {
            owner: tx-sender,
            location: location,
            capacity: capacity,
            current-grain: u0,
            grain-type: grain-type,
            created-at: burn-block-height,
            last-updated: burn-block-height
          }
        )
        (let ((owner-silos (default-to { silo-ids: (list) } (map-get? silo-owners { owner: tx-sender }))))
          (map-set silo-owners
            { owner: tx-sender }
            { silo-ids: (unwrap! (as-max-len? (append (get silo-ids owner-silos) new-id) u50) (err ERR-INVALID-INPUT)) }
          )
        )
        (var-set silo-counter new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (update-grain-level (silo-id uint) (new-level uint))
  (let ((silo (map-get? silos { silo-id: silo-id })))
    (if (is-none silo)
      (err ERR-NOT-FOUND)
      (let ((silo-data (unwrap! silo (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner silo-data)))
          (err ERR-UNAUTHORIZED)
          (if (> new-level (get capacity silo-data))
            (err ERR-INSUFFICIENT-CAPACITY)
            (ok (map-set silos
              { silo-id: silo-id }
              (merge silo-data {
                current-grain: new-level,
                last-updated: burn-block-height
              })
            ))
          )
        )
      )
    )
  )
)

(define-public (transfer-silo (silo-id uint) (new-owner principal))
  (let ((silo (map-get? silos { silo-id: silo-id })))
    (if (is-none silo)
      (err ERR-NOT-FOUND)
      (let ((silo-data (unwrap! silo (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner silo-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set silos
              { silo-id: silo-id }
              (merge silo-data { owner: new-owner })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (delete-silo (silo-id uint))
  (let ((silo (map-get? silos { silo-id: silo-id })))
    (if (is-none silo)
      (err ERR-NOT-FOUND)
      (let ((silo-data (unwrap! silo (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner silo-data)))
          (err ERR-UNAUTHORIZED)
          (ok (map-delete silos { silo-id: silo-id }))
        )
      )
    )
  )
)
