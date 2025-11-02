;; IP Registry Manager
;; Decentralized intellectual property registration and management

(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-already-registered (err u103))

(define-data-var ip-counter uint u0)

(define-map ip-registry
  uint
  { owner: principal, ip-type: (string-ascii 20), description: (string-utf8 200), priority-date: uint, hash: (buff 32) }
)

(define-map ip-ownership-history
  { ip-id: uint, transfer-id: uint }
  { from: principal, to: principal, timestamp: uint }
)

(define-map owner-ips
  principal
  (list 100 uint)
)

(define-read-only (get-ip (ip-id uint))
  (map-get? ip-registry ip-id)
)

(define-read-only (verify-ownership (ip-id uint) (owner principal))
  (match (map-get? ip-registry ip-id)
    ip (ok (is-eq (get owner ip) owner))
    err-not-found
  )
)

(define-read-only (get-priority-date (ip-id uint))
  (match (map-get? ip-registry ip-id)
    ip (ok (get priority-date ip))
    err-not-found
  )
)

(define-public (register-ip (ip-type (string-ascii 20)) (description (string-utf8 200)) (hash (buff 32)))
  (let ((ip-id (+ (var-get ip-counter) u1)))
    (map-set ip-registry ip-id {
      owner: tx-sender,
      ip-type: ip-type,
      description: description,
      priority-date: stacks-block-height,
      hash: hash
    })
    (map-set owner-ips tx-sender
      (unwrap-panic (as-max-len? (append (default-to (list) (map-get? owner-ips tx-sender)) ip-id) u100))
    )
    (var-set ip-counter ip-id)
    (ok ip-id)
  )
)

(define-public (transfer-ownership (ip-id uint) (new-owner principal) (transfer-id uint))
  (let ((ip (unwrap! (map-get? ip-registry ip-id) err-not-found)))
    (asserts! (is-eq (get owner ip) tx-sender) err-not-authorized)
    (map-set ip-registry ip-id (merge ip { owner: new-owner }))
    (map-set ip-ownership-history
      { ip-id: ip-id, transfer-id: transfer-id }
      { from: tx-sender, to: new-owner, timestamp: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (update-description (ip-id uint) (new-description (string-utf8 200)))
  (let ((ip (unwrap! (map-get? ip-registry ip-id) err-not-found)))
    (asserts! (is-eq (get owner ip) tx-sender) err-not-authorized)
    (map-set ip-registry ip-id (merge ip { description: new-description }))
    (ok true)
  )
)
