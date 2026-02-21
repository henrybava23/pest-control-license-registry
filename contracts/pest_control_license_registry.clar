;; title: pest_control_license_registry
;; version: 1.0.0
;; summary: Smart contract for Pest Control License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u403)

(define-data-var contract-owner principal tx-sender)
(define-data-var license-counter uint u0)

(define-map licenses
  { license-id: uint }
  {
    owner: principal,
    business-name: (string-ascii 100),
    license-type: (string-ascii 50),
    status: (string-ascii 20),
    expiry-block: uint,
    created-at: uint,
    service-areas: (string-ascii 200)
  }
)

(define-map license-owners
  { owner: principal }
  { license-ids: (list 20 uint) }
)

(define-map inspector-approvals
  { inspector: principal }
  { is-approved: bool, approved-at: uint }
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-owner-licenses (owner principal))
  (map-get? license-owners { owner: owner })
)

(define-read-only (is-license-valid (license-id uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (if (is-some license)
      (let ((lic (unwrap-panic license)))
        (ok (and
          (is-eq (get status lic) "active")
          (> (get expiry-block lic) burn-block-height)
        ))
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-license (business-name (string-ascii 100)) (license-type (string-ascii 50)) (validity-blocks uint) (service-areas (string-ascii 200)))
  (let (
    (new-id (+ (var-get license-counter) u1))
    (expiry (+ burn-block-height validity-blocks))
  )
    (map-set licenses
      { license-id: new-id }
      {
        owner: tx-sender,
        business-name: business-name,
        license-type: license-type,
        status: "active",
        expiry-block: expiry,
        created-at: burn-block-height,
        service-areas: service-areas
      }
    )
    (var-set license-counter new-id)
    (ok new-id)
  )
)

(define-public (renew-license (license-id uint) (additional-blocks uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (let ((lic (unwrap-panic license)))
        (if (not (is-eq (get owner lic) tx-sender))
          (err ERR-UNAUTHORIZED)
          (ok (map-set licenses
            { license-id: license-id }
            (merge lic { expiry-block: (+ (get expiry-block lic) additional-blocks) })
          ))
        )
      )
    )
  )
)

(define-public (revoke-license (license-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((license (map-get? licenses { license-id: license-id })))
      (if (is-none license)
        (err ERR-NOT-FOUND)
        (ok (map-set licenses
          { license-id: license-id }
          (merge (unwrap-panic license) { status: "revoked" })
        ))
      )
    )
  )
)

(define-public (approve-inspector (inspector principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (ok (map-set inspector-approvals
      { inspector: inspector }
      { is-approved: true, approved-at: burn-block-height }
    ))
  )
)

(define-read-only (get-inspector-status (inspector principal))
  (map-get? inspector-approvals { inspector: inspector })
)
