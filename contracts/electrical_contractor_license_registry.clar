;; title: electrical_contractor_license_registry
;; version: 1.0.0
;; summary: Smart contract for Electrical Contractor License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u403)

(define-constant ADMIN tx-sender)
(define-constant LICENSE-DURATION u52560)

(define-map contractors
  { license-id: uint }
  {
    contractor-address: principal,
    business-name: (string-ascii 100),
    license-number: (string-ascii 50),
    status: (string-ascii 20),
    issued-at: uint,
    expires-at: uint
  }
)

(define-map contractor-lookup
  { contractor-address: principal }
  { license-id: uint }
)

(define-data-var next-license-id uint u1)
(define-data-var total-active-licenses uint u0)

(define-public (register-contractor (business-name (string-ascii 100)) (license-number (string-ascii 50)))
  (let
    (
      (license-id (var-get next-license-id))
      (caller tx-sender)
      (exists (map-get? contractor-lookup { contractor-address: caller }))
    )
    (asserts! (is-none exists) (err ERR-ALREADY-EXISTS))
    (map-set contractors
      { license-id: license-id }
      {
        contractor-address: caller,
        business-name: business-name,
        license-number: license-number,
        status: "active",
        issued-at: burn-block-height,
        expires-at: (+ burn-block-height LICENSE-DURATION)
      }
    )
    (map-set contractor-lookup
      { contractor-address: caller }
      { license-id: license-id }
    )
    (var-set next-license-id (+ license-id u1))
    (var-set total-active-licenses (+ (var-get total-active-licenses) u1))
    (ok license-id)
  )
)

(define-public (renew-license (license-id uint))
  (let
    (
      (license (map-get? contractors { license-id: license-id }))
      (caller tx-sender)
    )
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get contractor-address (unwrap! license (err ERR-NOT-FOUND))) caller) (err ERR-UNAUTHORIZED))
    (map-set contractors
      { license-id: license-id }
      (merge
        (unwrap! license (err ERR-NOT-FOUND))
        {
          status: "active",
          issued-at: burn-block-height,
          expires-at: (+ burn-block-height LICENSE-DURATION)
        }
      )
    )
    (ok true)
  )
)

(define-public (revoke-license (license-id uint))
  (let
    (
      (license (map-get? contractors { license-id: license-id }))
    )
    (asserts! (is-eq tx-sender ADMIN) (err ERR-UNAUTHORIZED))
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (map-set contractors
      { license-id: license-id }
      (merge
        (unwrap! license (err ERR-NOT-FOUND))
        { status: "revoked" }
      )
    )
    (var-set total-active-licenses (- (var-get total-active-licenses) u1))
    (ok true)
  )
)

(define-read-only (get-contractor-license (contractor-address principal))
  (let
    (
      (lookup (map-get? contractor-lookup { contractor-address: contractor-address }))
    )
    (match lookup
      license-lookup (map-get? contractors { license-id: (get license-id license-lookup) })
      none
    )
  )
)

(define-read-only (get-license-details (license-id uint))
  (map-get? contractors { license-id: license-id })
)

(define-read-only (is-license-active (license-id uint))
  (let
    (
      (license (map-get? contractors { license-id: license-id }))
    )
    (match license
      license-data (and
        (is-eq (get status license-data) "active")
        (>= (get expires-at license-data) burn-block-height)
      )
      false
    )
  )
)
