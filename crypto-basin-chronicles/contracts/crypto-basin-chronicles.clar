;; Crypto Basin Chronicles - Living Cards & Basins
;; A cross-chain gaming ecosystem with evolving NFTs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-not-found (err u102))
(define-constant err-basin-not-found (err u103))
(define-constant err-invalid-mutation (err u104))
(define-constant err-already-exists (err u105))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var last-basin-id uint u0)

;; NFT Definition for Living Cards
(define-non-fungible-token living-card uint)

;; Data Maps
(define-map basins
  uint
  {
    name: (string-ascii 50),
    environment-type: (string-ascii 30),
    active: bool,
    created-at: uint
  }
)

(define-map living-cards
  uint
  {
    name: (string-ascii 50),
    current-basin: uint,
    evolution-level: uint,
    mutation-count: uint,
    created-at: uint,
    last-mutation: uint
  }
)

(define-map card-mutations
  {token-id: uint, mutation-index: uint}
  {
    from-basin: uint,
    to-basin: uint,
    timestamp: uint,
    mutation-type: (string-ascii 30)
  }
)

(define-map basin-visits
  {token-id: uint, basin-id: uint}
  {
    visit-count: uint,
    first-visit: uint,
    last-visit: uint
  }
)

;; Read-only functions
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-last-basin-id)
  (ok (var-get last-basin-id))
)

(define-read-only (get-basin (basin-id uint))
  (ok (map-get? basins basin-id))
)

(define-read-only (get-living-card (token-id uint))
  (ok (map-get? living-cards token-id))
)

(define-read-only (get-card-mutation (token-id uint) (mutation-index uint))
  (ok (map-get? card-mutations {token-id: token-id, mutation-index: mutation-index}))
)

(define-read-only (get-basin-visit (token-id uint) (basin-id uint))
  (ok (map-get? basin-visits {token-id: token-id, basin-id: basin-id}))
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? living-card token-id))
)

;; Public functions - Basin Management
(define-public (create-basin (name (string-ascii 50)) (environment-type (string-ascii 30)))
  (let
    (
      (basin-id (+ (var-get last-basin-id) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set basins basin-id {
      name: name,
      environment-type: environment-type,
      active: true,
      created-at: block-height
    })
    (var-set last-basin-id basin-id)
    (ok basin-id)
  )
)

(define-public (toggle-basin (basin-id uint))
  (let
    (
      (basin (unwrap! (map-get? basins basin-id) err-basin-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set basins basin-id (merge basin {active: (not (get active basin))}))
    (ok true)
  )
)

;; Public functions - Living Card Management
(define-public (mint-living-card (name (string-ascii 50)) (starting-basin uint))
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
      (basin (unwrap! (map-get? basins starting-basin) err-basin-not-found))
    )
    (asserts! (get active basin) err-basin-not-found)
    (try! (nft-mint? living-card token-id tx-sender))
    (map-set living-cards token-id {
      name: name,
      current-basin: starting-basin,
      evolution-level: u1,
      mutation-count: u0,
      created-at: block-height,
      last-mutation: block-height
    })
    (map-set basin-visits {token-id: token-id, basin-id: starting-basin} {
      visit-count: u1,
      first-visit: block-height,
      last-visit: block-height
    })
    (var-set last-token-id token-id)
    (ok token-id)
  )
)

(define-public (transfer-card (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (nft-transfer? living-card token-id sender recipient)
  )
)

(define-public (bridge-to-basin (token-id uint) (target-basin uint) (mutation-type (string-ascii 30)))
  (let
    (
      (card (unwrap! (map-get? living-cards token-id) err-token-not-found))
      (target (unwrap! (map-get? basins target-basin) err-basin-not-found))
      (current-basin (get current-basin card))
      (mutation-count (get mutation-count card))
      (existing-visit (map-get? basin-visits {token-id: token-id, basin-id: target-basin}))
    )
    (asserts! (is-eq (some tx-sender) (nft-get-owner? living-card token-id)) err-not-token-owner)
    (asserts! (get active target) err-basin-not-found)
    (asserts! (not (is-eq current-basin target-basin)) err-invalid-mutation)
    
    ;; Record the mutation
    (map-set card-mutations {token-id: token-id, mutation-index: mutation-count} {
      from-basin: current-basin,
      to-basin: target-basin,
      timestamp: block-height,
      mutation-type: mutation-type
    })
    
    ;; Update card state
    (map-set living-cards token-id (merge card {
      current-basin: target-basin,
      evolution-level: (+ (get evolution-level card) u1),
      mutation-count: (+ mutation-count u1),
      last-mutation: block-height
    }))
    
    ;; Update basin visit tracking
    (match existing-visit
      visit
      (map-set basin-visits {token-id: token-id, basin-id: target-basin} {
        visit-count: (+ (get visit-count visit) u1),
        first-visit: (get first-visit visit),
        last-visit: block-height
      })
      (map-set basin-visits {token-id: token-id, basin-id: target-basin} {
        visit-count: u1,
        first-visit: block-height,
        last-visit: block-height
      })
    )
    
    (ok true)
  )
)

;; Initialize with genesis basin
(map-set basins u1 {
  name: "Genesis Basin",
  environment-type: "Primordial",
  active: true,
  created-at: u0
})
(var-set last-basin-id u1)
