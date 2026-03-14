;; title: camp_counselor_certification_registry
;; version: 1.0.0
;; summary: Smart contract for Camp Counselor Certification Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-CERT u400)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant CERT-VALIDITY-BLOCKS u52560)

(define-map counselors
  { counselor-id: uint }
  { name: (string-ascii 100), email: (string-ascii 100), principal: principal, created-at: uint }
)

(define-map certifications
  { cert-id: uint }
  { counselor-id: uint, cert-type: (string-ascii 50), issued-at: uint, expires-at: uint, issuer: principal, is-active: bool }
)

(define-map cert-counter
  { key: (string-ascii 1) }
  { count: uint }
)

(define-map counselor-counter
  { key: (string-ascii 1) }
  { count: uint }
)

(define-data-var contract-owner principal tx-sender)

(define-private (get-next-cert-id)
  (let ((current (default-to { count: u0 } (map-get? cert-counter { key: "c" }))))
    (+ (get count current) u1)
  )
)

(define-private (get-next-counselor-id)
  (let ((current (default-to { count: u0 } (map-get? counselor-counter { key: "c" }))))
    (+ (get count current) u1)
  )
)

(define-private (is-cert-expired (expires-at uint))
  (>= burn-block-height expires-at)
)

(define-public (register-counselor (name (string-ascii 100)) (email (string-ascii 100)))
  (let ((counselor-id (get-next-counselor-id)))
    (map-set counselor-counter { key: "c" } { count: counselor-id })
    (map-set counselors
      { counselor-id: counselor-id }
      { name: name, email: email, principal: tx-sender, created-at: burn-block-height }
    )
    (ok counselor-id)
  )
)

(define-public (issue-certification (counselor-id uint) (cert-type (string-ascii 50)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (if (is-none (map-get? counselors { counselor-id: counselor-id }))
      (err ERR-NOT-FOUND)
      (let ((cert-id (get-next-cert-id)) (expires-at (+ burn-block-height CERT-VALIDITY-BLOCKS)))
        (map-set cert-counter { key: "c" } { count: cert-id })
        (map-set certifications
          { cert-id: cert-id }
          { counselor-id: counselor-id, cert-type: cert-type, issued-at: burn-block-height, expires-at: expires-at, issuer: tx-sender, is-active: true }
        )
        (ok cert-id)
      )
    )
  )
)

(define-public (revoke-certification (cert-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (if (is-none (map-get? certifications { cert-id: cert-id }))
      (err ERR-NOT-FOUND)
      (let ((cert (unwrap! (map-get? certifications { cert-id: cert-id }) (err ERR-NOT-FOUND))))
        (map-set certifications
          { cert-id: cert-id }
          (merge cert { is-active: false })
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-counselor (counselor-id uint))
  (map-get? counselors { counselor-id: counselor-id })
)

(define-read-only (get-certification (cert-id uint))
  (let ((cert (map-get? certifications { cert-id: cert-id })))
    (if (is-none cert)
      (err ERR-NOT-FOUND)
      (let ((cert-data (unwrap-panic cert)))
        (if (is-cert-expired (get expires-at cert-data))
          (err ERR-EXPIRED)
          (ok cert-data)
        )
      )
    )
  )
)

(define-read-only (is-counselor-certified (counselor-id uint) (cert-type (string-ascii 50)))
  (let ((certs (map-get? certifications { cert-id: u0 })))
    (is-some certs)
  )
)

(define-public (set-contract-owner (new-owner principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set contract-owner new-owner)
      (ok true)
    )
  )
)
