;; title: kombucha_brewery_registry
;; version: 1.0.0
;; summary: Smart contract for Kombucha Brewery Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-brewery-id uint u0)
(define-data-var registry-owner principal tx-sender)

(define-map breweries
  { id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 100),
    created-at: uint,
    batch-count: uint,
    is-active: bool
  }
)

(define-map brewery-batches
  { brewery-id: uint, batch-id: uint }
  {
    flavor: (string-ascii 50),
    fermentation-days: uint,
    ph-level: uint,
    timestamp: uint
  }
)

(define-map owner-breweries
  { owner: principal }
  { brewery-ids: (list 50 uint) }
)

(define-public (register-brewery (name (string-ascii 100)) (location (string-ascii 100)))
  (let ((brewery-id (var-get next-brewery-id)))
    (map-set breweries
      { id: brewery-id }
      {
        name: name,
        owner: tx-sender,
        location: location,
        created-at: burn-block-height,
        batch-count: u0,
        is-active: true
      }
    )
    (var-set next-brewery-id (+ brewery-id u1))
    (ok brewery-id)
  )
)

(define-public (record-batch (brewery-id uint) (flavor (string-ascii 50)) (fermentation-days uint) (ph-level uint))
  (let ((brewery (map-get? breweries { id: brewery-id })))
    (match brewery
      brewery-data
        (if (is-eq (get owner brewery-data) tx-sender)
          (let ((batch-id (get batch-count brewery-data)))
            (map-set brewery-batches
              { brewery-id: brewery-id, batch-id: batch-id }
              {
                flavor: flavor,
                fermentation-days: fermentation-days,
                ph-level: ph-level,
                timestamp: burn-block-height
              }
            )
            (map-set breweries
              { id: brewery-id }
              (merge brewery-data { batch-count: (+ batch-id u1) })
            )
            (ok batch-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-brewery (brewery-id uint))
  (let ((brewery (map-get? breweries { id: brewery-id })))
    (match brewery
      brewery-data
        (if (is-eq (get owner brewery-data) tx-sender)
          (begin
            (map-set breweries
              { id: brewery-id }
              (merge brewery-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-brewery-location (brewery-id uint) (new-location (string-ascii 100)))
  (let ((brewery (map-get? breweries { id: brewery-id })))
    (match brewery
      brewery-data
        (if (is-eq (get owner brewery-data) tx-sender)
          (begin
            (map-set breweries
              { id: brewery-id }
              (merge brewery-data { location: new-location })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-brewery (brewery-id uint))
  (map-get? breweries { id: brewery-id })
)

(define-read-only (get-batch (brewery-id uint) (batch-id uint))
  (map-get? brewery-batches { brewery-id: brewery-id, batch-id: batch-id })
)

(define-read-only (get-total-breweries)
  (ok (var-get next-brewery-id))
)
