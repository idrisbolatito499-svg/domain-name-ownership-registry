;; title: domain_name_ownership_registry
;; version: 1.0.0
;; summary: Smart contract for Domain Name Ownership Registry

(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-DOMAIN u400)

(define-map domains
  { domain-name: (string-ascii 253) }
  { owner: principal, registered-at: uint, expires-at: uint }
)

(define-map domain-resolvers
  { domain-name: (string-ascii 253) }
  { resolver-address: (string-ascii 42) }
)

(define-data-var total-domains uint u0)
(define-data-var registration-cost uint u1000000)
(define-data-var domain-duration uint u31536000)

(define-read-only (get-domain-owner (domain-name (string-ascii 253)))
  (let ((domain-info (map-get? domains { domain-name: domain-name })))
    (if (is-some domain-info)
      (ok (get owner (unwrap-panic domain-info)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (is-domain-available (domain-name (string-ascii 253)))
  (let ((domain-info (map-get? domains { domain-name: domain-name })))
    (if (is-none domain-info)
      (ok true)
      (ok false)
    )
  )
)

(define-read-only (get-domain-info (domain-name (string-ascii 253)))
  (match (map-get? domains { domain-name: domain-name })
    domain-data (ok domain-data)
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-domain (domain-name (string-ascii 253)))
  (let (
    (caller tx-sender)
    (current-block burn-block-height)
    (expiry (+ current-block (var-get domain-duration)))
  )
    (if (is-none (map-get? domains { domain-name: domain-name }))
      (begin
        (try! (stx-transfer? (var-get registration-cost) caller (as-contract tx-sender)))
        (map-set domains
          { domain-name: domain-name }
          { owner: caller, registered-at: current-block, expires-at: expiry }
        )
        (var-set total-domains (+ (var-get total-domains) u1))
        (ok true)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (renew-domain (domain-name (string-ascii 253)))
  (let (
    (caller tx-sender)
    (domain-data (unwrap! (map-get? domains { domain-name: domain-name }) (err ERR-NOT-FOUND)))
    (owner (get owner domain-data))
    (current-expiry (get expires-at domain-data))
    (new-expiry (+ current-expiry (var-get domain-duration)))
  )
    (if (is-eq owner caller)
      (begin
        (try! (stx-transfer? (var-get registration-cost) caller (as-contract tx-sender)))
        (map-set domains
          { domain-name: domain-name }
          { owner: owner, registered-at: (get registered-at domain-data), expires-at: new-expiry }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (set-resolver (domain-name (string-ascii 253)) (resolver-address (string-ascii 42)))
  (let (
    (caller tx-sender)
    (domain-data (unwrap! (map-get? domains { domain-name: domain-name }) (err ERR-NOT-FOUND)))
    (owner (get owner domain-data))
  )
    (if (is-eq owner caller)
      (begin
        (map-set domain-resolvers
          { domain-name: domain-name }
          { resolver-address: resolver-address }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (transfer-domain (domain-name (string-ascii 253)) (new-owner principal))
  (let (
    (caller tx-sender)
    (domain-data (unwrap! (map-get? domains { domain-name: domain-name }) (err ERR-NOT-FOUND)))
    (owner (get owner domain-data))
  )
    (if (is-eq owner caller)
      (begin
        (map-set domains
          { domain-name: domain-name }
          { owner: new-owner, registered-at: (get registered-at domain-data), expires-at: (get expires-at domain-data) }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)
