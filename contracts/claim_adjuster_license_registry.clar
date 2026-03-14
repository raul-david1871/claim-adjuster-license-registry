;; title: claim_adjuster_license_registry
;; version: 1.0.0
;; summary: Smart contract for Claim Adjuster License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u422)
(define-constant ERR-LICENSE-EXPIRED u423)

(define-constant CONTRACT-OWNER tx-sender)

(define-map adjuster-licenses
  { adjuster-id: principal }
  {
    license-number: (string-ascii 20),
    state: (string-ascii 2),
    expiration-block: uint,
    status: (string-ascii 10),
    created-at: uint
  }
)

(define-map license-numbers
  { license-number: (string-ascii 20) }
  { adjuster-id: principal }
)

(define-data-var total-licenses uint u0)

(define-read-only (get-license (adjuster principal))
  (map-get? adjuster-licenses { adjuster-id: adjuster })
)

(define-read-only (is-license-valid (adjuster principal))
  (match (map-get? adjuster-licenses { adjuster-id: adjuster })
    license-data
      (let
        (
          (expiration (get expiration-block license-data))
          (status (get status license-data))
        )
        (and
          (> expiration burn-block-height)
          (is-eq status "active")
        )
      )
    false
  )
)

(define-read-only (lookup-by-license-number (license-num (string-ascii 20)))
  (map-get? license-numbers { license-number: license-num })
)

(define-public (register-license
  (adjuster principal)
  (license-num (string-ascii 20))
  (state-code (string-ascii 2))
  (expiration-blocks uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? adjuster-licenses { adjuster-id: adjuster })) (err ERR-ALREADY-EXISTS))
    (asserts! (> (len license-num) u0) (err ERR-INVALID-LICENSE))
    (map-set adjuster-licenses
      { adjuster-id: adjuster }
      {
        license-number: license-num,
        state: state-code,
        expiration-block: (+ burn-block-height expiration-blocks),
        status: "active",
        created-at: burn-block-height
      }
    )
    (map-set license-numbers
      { license-number: license-num }
      { adjuster-id: adjuster }
    )
    (var-set total-licenses (+ (var-get total-licenses) u1))
    (ok true)
  )
)

(define-public (renew-license (adjuster principal) (additional-blocks uint))
  (match (map-get? adjuster-licenses { adjuster-id: adjuster })
    license-data
      (begin
        (asserts! (is-eq tx-sender adjuster) (err ERR-UNAUTHORIZED))
        (map-set adjuster-licenses
          { adjuster-id: adjuster }
          (merge license-data { expiration-block: (+ (get expiration-block license-data) additional-blocks) })
        )
        (ok true)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-license (adjuster principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (match (map-get? adjuster-licenses { adjuster-id: adjuster })
      license-data
        (begin
          (map-set adjuster-licenses
            { adjuster-id: adjuster }
            (merge license-data { status: "revoked" })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-license-status (adjuster principal) (new-status (string-ascii 10)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (or (is-eq new-status "active") (is-eq new-status "suspended")) (err ERR-INVALID-LICENSE))
    (match (map-get? adjuster-licenses { adjuster-id: adjuster })
      license-data
        (begin
          (map-set adjuster-licenses
            { adjuster-id: adjuster }
            (merge license-data { status: new-status })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
