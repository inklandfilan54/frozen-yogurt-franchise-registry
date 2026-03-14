;; title: frozen_yogurt_franchise_registry
;; version: 1.0.0
;; summary: Smart contract for Frozen Yogurt Franchise Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var total-franchises uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map franchises
  { franchise-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    status: (string-ascii 20),
    royalty-rate: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map franchise-counter
  { owner: principal }
  { count: uint }
)

(define-map franchise-approvals
  { franchise-id: uint }
  { approved: bool, approved-at: uint }
)

(define-read-only (get-franchise (franchise-id uint))
  (ok (map-get? franchises { franchise-id: franchise-id }))
)

(define-read-only (get-franchise-count (owner principal))
  (default-to { count: u0 } (map-get? franchise-counter { owner: owner }))
)

(define-read-only (is-franchise-approved (franchise-id uint))
  (match (map-get? franchise-approvals { franchise-id: franchise-id })
    approval (ok (get approved approval))
    (err ERR-NOT-FOUND)
  )
)

(define-public (register-franchise (name (string-ascii 100)) (location (string-ascii 100)) (royalty-rate uint))
  (let
    (
      (franchise-id (+ (var-get total-franchises) u1))
      (current-count (get count (get-franchise-count tx-sender)))
    )
    (if (or (> royalty-rate u100) (is-eq royalty-rate u0))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            status: "pending",
            royalty-rate: royalty-rate,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set franchise-counter
          { owner: tx-sender }
          { count: (+ current-count u1) }
        )
        (var-set total-franchises franchise-id)
        (ok franchise-id)
      )
    )
  )
)

(define-public (approve-franchise (franchise-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? franchises { franchise-id: franchise-id })
      franchise
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          (merge franchise { status: "approved", updated-at: burn-block-height })
        )
        (map-set franchise-approvals
          { franchise-id: franchise-id }
          { approved: true, approved-at: burn-block-height }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-royalty-rate (franchise-id uint) (new-rate uint))
  (if (> new-rate u100)
    (err ERR-INVALID-INPUT)
    (match (map-get? franchises { franchise-id: franchise-id })
      franchise
      (if (not (is-eq (get owner franchise) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set franchises
            { franchise-id: franchise-id }
            (merge franchise { royalty-rate: new-rate, updated-at: burn-block-height })
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-franchise (franchise-id uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (match (map-get? franchises { franchise-id: franchise-id })
      franchise
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          (merge franchise { status: "revoked", updated-at: burn-block-height })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
