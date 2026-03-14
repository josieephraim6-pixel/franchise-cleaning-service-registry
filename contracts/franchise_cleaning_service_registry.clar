;; title: franchise_cleaning_service_registry
;; version: 1.0.0
;; summary: Smart contract for Franchise Cleaning Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE-FRANCHISE u409)
(define-constant ERR-INACTIVE-FRANCHISE u403)

(define-data-var franchise-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map franchises
  { franchise-id: uint }
  { 
    owner: principal,
    name: (string-ascii 100),
    service-area: (string-ascii 100),
    status: (string-ascii 20),
    rating: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map franchise-by-owner
  { owner: principal }
  { franchise-id: uint }
)

(define-map service-history
  { service-id: uint }
  {
    franchise-id: uint,
    customer: principal,
    service-date: uint,
    cost: uint,
    completed: bool
  }
)

(define-data-var service-counter uint u0)

(define-public (register-franchise (name (string-ascii 100)) (service-area (string-ascii 100)))
  (let ((franchise-id (+ (var-get franchise-counter) u1)))
    (asserts! (> (len name) u0) (err ERR-INVALID-INPUT))
    (asserts! (> (len service-area) u0) (err ERR-INVALID-INPUT))
    (map-set franchises
      { franchise-id: franchise-id }
      {
        owner: tx-sender,
        name: name,
        service-area: service-area,
        status: "active",
        rating: u0,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (map-set franchise-by-owner
      { owner: tx-sender }
      { franchise-id: franchise-id }
    )
    (var-set franchise-counter franchise-id)
    (ok franchise-id)
  )
)

(define-public (update-franchise-rating (franchise-id uint) (new-rating uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (asserts! (is-some franchise) (err ERR-NOT-FOUND))
    (asserts! (<= new-rating u5) (err ERR-INVALID-INPUT))
    (let ((current-franchise (unwrap-panic franchise)))
      (asserts! (is-eq (get owner current-franchise) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set franchises
        { franchise-id: franchise-id }
        (merge current-franchise {
          rating: new-rating,
          updated-at: burn-block-height
        })
      )
      (ok true)
    )
  )
)

(define-public (deactivate-franchise (franchise-id uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (asserts! (is-some franchise) (err ERR-NOT-FOUND))
    (let ((current-franchise (unwrap-panic franchise)))
      (asserts! (is-eq (get owner current-franchise) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set franchises
        { franchise-id: franchise-id }
        (merge current-franchise {
          status: "inactive",
          updated-at: burn-block-height
        })
      )
      (ok true)
    )
  )
)

(define-public (log-service (franchise-id uint) (customer principal) (cost uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id }))
        (service-id (+ (var-get service-counter) u1)))
    (asserts! (is-some franchise) (err ERR-NOT-FOUND))
    (let ((current-franchise (unwrap-panic franchise)))
      (asserts! (is-eq (get owner current-franchise) tx-sender) (err ERR-UNAUTHORIZED))
      (asserts! (is-eq (get status current-franchise) "active") (err ERR-INACTIVE-FRANCHISE))
      (map-set service-history
        { service-id: service-id }
        {
          franchise-id: franchise-id,
          customer: customer,
          service-date: burn-block-height,
          cost: cost,
          completed: true
        }
      )
      (var-set service-counter service-id)
      (ok service-id)
    )
  )
)

(define-read-only (get-franchise (franchise-id uint))
  (map-get? franchises { franchise-id: franchise-id })
)

(define-read-only (get-franchise-by-owner (owner principal))
  (map-get? franchise-by-owner { owner: owner })
)

(define-read-only (get-service-record (service-id uint))
  (map-get? service-history { service-id: service-id })
)
