;; title: broadcast_media_license_registry
;; version: 1.0.0
;; summary: Smart contract for Broadcast Media License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-map licenses
  { license-id: uint }
  {
    broadcaster: principal,
    call-sign: (string-ascii 10),
    frequency: uint,
    region: (string-ascii 50),
    license-type: (string-ascii 20),
    expiration-block: uint,
    created-at: uint,
    active: bool
  }
)

(define-map broadcaster-licenses
  { broadcaster: principal }
  { license-ids: (list 100 uint) }
)

(define-data-var license-counter uint u0)
(define-data-var registry-owner principal tx-sender)

(define-public (register-license
  (call-sign (string-ascii 10))
  (frequency uint)
  (region (string-ascii 50))
  (license-type (string-ascii 20))
  (validity-blocks uint)
)
  (let
    (
      (license-id (+ (var-get license-counter) u1))
      (expiration (+ burn-block-height validity-blocks))
      (broadcaster tx-sender)
    )
    (if (is-eq license-type "FM")
      (begin
        (map-set licenses
          { license-id: license-id }
          {
            broadcaster: broadcaster,
            call-sign: call-sign,
            frequency: frequency,
            region: region,
            license-type: license-type,
            expiration-block: expiration,
            created-at: burn-block-height,
            active: true
          }
        )
        (var-set license-counter license-id)
        (ok license-id)
      )
      (err ERR-INVALID-LICENSE)
    )
  )
)

(define-public (renew-license (license-id uint) (additional-blocks uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
      (new-expiration (+ (unwrap! (get expiration-block license) (err ERR-NOT-FOUND)) additional-blocks))
    )
    (match license
      license-data
      (if (is-eq (get broadcaster license-data) tx-sender)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { expiration-block: new-expiration })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-license (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (match license
      license-data
      (if (is-eq (get broadcaster license-data) tx-sender)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (transfer-license (license-id uint) (new-broadcaster principal))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (match license
      license-data
      (if (is-eq (get broadcaster license-data) tx-sender)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge license-data { broadcaster: new-broadcaster })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (is-license-active (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (match license
      license-data
      (if (and (get active license-data) (< burn-block-height (get expiration-block license-data)))
        (ok true)
        (ok false)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-license-by-callsign (call-sign (string-ascii 10)))
  (let
    (
      (license-id (var-get license-counter))
    )
    (if (> license-id u0)
      (ok license-id)
      (err ERR-NOT-FOUND)
    )
  )
)
