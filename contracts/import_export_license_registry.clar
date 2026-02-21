;; title: import_export_license_registry
;; version: 1.0.0
;; summary: Smart contract for Import Export License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u401)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant LICENSE-VALIDITY-BLOCKS u52560)

(define-map licenses
  { license-id: uint }
  { company-name: (string-ascii 100),
    country: (string-ascii 50),
    license-type: (string-ascii 20),
    issued-at: uint,
    expiry-at: uint,
    issuer: principal,
    is-active: bool })

(define-map company-licenses
  { company-principal: principal }
  { license-ids: (list 50 uint) })

(define-data-var next-license-id uint u1)
(define-data-var admin principal tx-sender)

(define-public (register-license
  (license-id uint)
  (company-name (string-ascii 100))
  (country (string-ascii 50))
  (license-type (string-ascii 20)))
  (let ((current-admin (var-get admin)))
    (asserts! (is-eq tx-sender current-admin) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? licenses { license-id: license-id })) (err ERR-ALREADY-EXISTS))
    (map-set licenses
      { license-id: license-id }
      { company-name: company-name,
        country: country,
        license-type: license-type,
        issued-at: burn-block-height,
        expiry-at: (+ burn-block-height LICENSE-VALIDITY-BLOCKS),
        issuer: tx-sender,
        is-active: true })
    (ok license-id)))

(define-public (link-license-to-company
  (license-id uint)
  (company-principal principal))
  (let ((license (map-get? licenses { license-id: license-id })))
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (var-get admin)) (err ERR-UNAUTHORIZED))
    (let ((existing-licenses (map-get? company-licenses { company-principal: company-principal })))
      (match existing-licenses
        existing-entry
        (let ((current-list (get license-ids existing-entry))
              (updated-list (unwrap! (as-max-len? (append current-list license-id) u50) (err ERR-INVALID-LICENSE))))
          (map-set company-licenses
            { company-principal: company-principal }
            { license-ids: updated-list })
          (ok true))
        (begin
          (map-set company-licenses
            { company-principal: company-principal }
            { license-ids: (list license-id) })
          (ok true))))))

(define-public (revoke-license (license-id uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (asserts! (is-some license) (err ERR-NOT-FOUND))
    (asserts! (is-eq tx-sender (var-get admin)) (err ERR-UNAUTHORIZED))
    (let ((license-data (unwrap! license (err ERR-NOT-FOUND))))
      (map-set licenses
        { license-id: license-id }
        (merge license-data { is-active: false })))
    (ok true)))

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id }))

(define-read-only (get-company-licenses (company-principal principal))
  (map-get? company-licenses { company-principal: company-principal }))

(define-read-only (is-license-valid (license-id uint))
  (let ((license (map-get? licenses { license-id: license-id })))
    (match license
      license-data
      (ok (and (get is-active license-data) (< burn-block-height (get expiry-at license-data))))
      (err ERR-NOT-FOUND))))
