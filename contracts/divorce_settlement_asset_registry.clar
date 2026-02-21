;; title: divorce_settlement_asset_registry
;; version: 1.0.0
;; summary: Smart contract for Divorce Settlement Asset Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var settlement-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map settlements
  {settlement-id: uint}
  {
    party-a: principal,
    party-b: principal,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map settlement-assets
  {settlement-id: uint, asset-id: uint}
  {
    asset-name: (string-ascii 100),
    asset-value: uint,
    assigned-to: principal,
    description: (string-ascii 200),
    verified: bool
  }
)

(define-map asset-counter
  {settlement-id: uint}
  {count: uint}
)

(define-public (create-settlement (party-a principal) (party-b principal))
  (let ((settlement-id (var-get settlement-counter)))
    (if (is-eq party-a party-b)
      (err ERR-INVALID-STATUS)
      (begin
        (map-set settlements
          {settlement-id: settlement-id}
          {
            party-a: party-a,
            party-b: party-b,
            status: "pending",
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set asset-counter
          {settlement-id: settlement-id}
          {count: u0}
        )
        (var-set settlement-counter (+ settlement-id u1))
        (ok settlement-id)
      )
    )
  )
)

(define-public (add-asset (settlement-id uint) (asset-name (string-ascii 100)) (asset-value uint) (assigned-to principal) (description (string-ascii 200)))
  (let ((settlement (map-get? settlements {settlement-id: settlement-id}))
        (current-count (map-get? asset-counter {settlement-id: settlement-id})))
    (match settlement
      settlement-data
      (let ((new-asset-id (match current-count count-tuple (get count count-tuple) u0)))
        (if (or (is-eq tx-sender (get party-a settlement-data)) (is-eq tx-sender (get party-b settlement-data)))
          (begin
            (map-set settlement-assets
              {settlement-id: settlement-id, asset-id: new-asset-id}
              {
                asset-name: asset-name,
                asset-value: asset-value,
                assigned-to: assigned-to,
                description: description,
                verified: false
              }
            )
            (map-set asset-counter
              {settlement-id: settlement-id}
              {count: (+ new-asset-id u1)}
            )
            (ok new-asset-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (verify-asset (settlement-id uint) (asset-id uint))
  (let ((settlement (map-get? settlements {settlement-id: settlement-id}))
        (asset (map-get? settlement-assets {settlement-id: settlement-id, asset-id: asset-id})))
    (match asset
      asset-data
      (if (is-eq tx-sender (var-get contract-owner))
        (begin
          (map-set settlement-assets
            {settlement-id: settlement-id, asset-id: asset-id}
            (merge asset-data {verified: true})
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (finalize-settlement (settlement-id uint))
  (let ((settlement (map-get? settlements {settlement-id: settlement-id})))
    (match settlement
      settlement-data
      (if (or (is-eq tx-sender (get party-a settlement-data)) (is-eq tx-sender (var-get contract-owner)))
        (begin
          (map-set settlements
            {settlement-id: settlement-id}
            (merge settlement-data {status: "finalized", updated-at: burn-block-height})
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-settlement (settlement-id uint))
  (map-get? settlements {settlement-id: settlement-id})
)

(define-read-only (get-asset (settlement-id uint) (asset-id uint))
  (map-get? settlement-assets {settlement-id: settlement-id, asset-id: asset-id})
)

(define-read-only (get-asset-count (settlement-id uint))
  (map-get? asset-counter {settlement-id: settlement-id})
)
