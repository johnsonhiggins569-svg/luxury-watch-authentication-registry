;; title: luxury_watch_authentication_registry
;; version: 1.0.0
;; summary: Smart contract for Luxury Watch Authentication Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-watches uint u0)

(define-map watches
  { watch-serial: (string-ascii 64) }
  {
    brand: (string-ascii 32),
    model: (string-ascii 64),
    owner: principal,
    authenticated: bool,
    registered-block: uint,
    certifier: principal
  }
)

(define-map certifiers
  { certifier-address: principal }
  {
    name: (string-ascii 64),
    active: bool,
    registered-block: uint
  }
)

(define-read-only (get-watch-details (serial (string-ascii 64)))
  (map-get? watches { watch-serial: serial })
)

(define-read-only (is-watch-authenticated (serial (string-ascii 64)))
  (let ((watch (map-get? watches { watch-serial: serial })))
    (if (is-some watch)
      (ok (get authenticated (unwrap-panic watch)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-certifier-info (certifier principal))
  (map-get? certifiers { certifier-address: certifier })
)

(define-public (register-certifier (certifier principal) (name (string-ascii 64)))
  (if (is-eq tx-sender (var-get contract-owner))
    (begin
      (map-set certifiers
        { certifier-address: certifier }
        {
          name: name,
          active: true,
          registered-block: burn-block-height
        }
      )
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (register-watch (serial (string-ascii 64)) (brand (string-ascii 32)) (model (string-ascii 64)))
  (if (is-some (map-get? watches { watch-serial: serial }))
    (err ERR-ALREADY-REGISTERED)
    (begin
      (map-set watches
        { watch-serial: serial }
        {
          brand: brand,
          model: model,
          owner: tx-sender,
          authenticated: false,
          registered-block: burn-block-height,
          certifier: (as-contract tx-sender)
        }
      )
      (var-set total-watches (+ (var-get total-watches) u1))
      (ok true)
    )
  )
)

(define-public (authenticate-watch (serial (string-ascii 64)))
  (let ((watch (map-get? watches { watch-serial: serial })))
    (if (is-some watch)
      (let ((watch-data (unwrap-panic watch)))
        (if (is-eq (get certifier watch-data) tx-sender)
          (begin
            (map-set watches
              { watch-serial: serial }
              (merge watch-data { authenticated: true, certifier: tx-sender })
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

(define-public (transfer-watch (serial (string-ascii 64)) (new-owner principal))
  (let ((watch (map-get? watches { watch-serial: serial })))
    (if (is-some watch)
      (let ((watch-data (unwrap-panic watch)))
        (if (is-eq (get owner watch-data) tx-sender)
          (begin
            (map-set watches
              { watch-serial: serial }
              (merge watch-data { owner: new-owner })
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
