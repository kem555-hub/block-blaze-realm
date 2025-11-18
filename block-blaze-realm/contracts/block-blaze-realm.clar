;; BlockBlazeRealm - Cross-Game Metaverse Protocol
;; A dynamic NFT gaming platform with asset evolution, staking, and governance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-not-authorized (err u104))
(define-constant err-staking-locked (err u105))
(define-constant err-invalid-evolution (err u106))

;; Data Variables
(define-data-var last-token-id uint u0)
(define-data-var marketplace-fee uint u250) ;; 2.5% fee
(define-data-var min-staking-period uint u144) ;; ~1 day in blocks

;; NFT Definition - Dynamic Gaming Assets
(define-non-fungible-token blockblaze-asset uint)

;; Asset Evolution Data
(define-map asset-metadata
  { token-id: uint }
  {
    name: (string-ascii 50),
    asset-type: (string-ascii 20),
    level: uint,
    experience: uint,
    rarity: (string-ascii 10),
    evolution-stage: uint,
    creator: principal,
    created-at: uint
  }
)

;; Cross-Game Usage Tracking
(define-map asset-usage
  { token-id: uint }
  {
    games-played: uint,
    total-playtime: uint,
    last-used: uint,
    mutation-points: uint
  }
)

;; Temporal Staking System
(define-map staked-assets
  { token-id: uint }
  {
    owner: principal,
    staked-at: uint,
    unlock-height: uint,
    rewards-accumulated: uint
  }
)

;; Reputation-Weighted Governance
(define-map user-reputation
  { user: principal }
  {
    governance-power: uint,
    achievements: uint,
    items-owned: uint,
    community-score: uint
  }
)

;; Marketplace Listings
(define-map asset-listings
  { token-id: uint }
  {
    price: uint,
    seller: principal,
    listed-at: uint
  }
)

;; Guild System
(define-map guild-members
  { guild-id: uint, member: principal }
  { joined-at: uint, contribution: uint }
)

(define-map guild-stakes
  { guild-id: uint }
  { total-staked: uint, reward-pool: uint }
)

;; Read-only functions

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-asset-owner (token-id uint))
  (ok (nft-get-owner? blockblaze-asset token-id))
)

(define-read-only (get-asset-metadata (token-id uint))
  (ok (map-get? asset-metadata { token-id: token-id }))
)

(define-read-only (get-asset-usage (token-id uint))
  (ok (map-get? asset-usage { token-id: token-id }))
)

(define-read-only (get-staking-info (token-id uint))
  (ok (map-get? staked-assets { token-id: token-id }))
)

(define-read-only (get-user-reputation (user principal))
  (ok (map-get? user-reputation { user: user }))
)

(define-read-only (get-listing (token-id uint))
  (ok (map-get? asset-listings { token-id: token-id }))
)

(define-read-only (calculate-governance-power (user principal))
  (let (
    (rep (default-to 
      { governance-power: u0, achievements: u0, items-owned: u0, community-score: u0 }
      (map-get? user-reputation { user: user })))
  )
    (ok (+ 
      (get governance-power rep)
      (* (get achievements rep) u10)
      (* (get items-owned rep) u5)
      (get community-score rep)
    ))
  )
)

;; Public functions

;; Mint new dynamic asset
(define-public (mint-asset (name (string-ascii 50)) (asset-type (string-ascii 20)) (rarity (string-ascii 10)))
  (let (
    (token-id (+ (var-get last-token-id) u1))
  )
    (try! (nft-mint? blockblaze-asset token-id tx-sender))
    (map-set asset-metadata
      { token-id: token-id }
      {
        name: name,
        asset-type: asset-type,
        level: u1,
        experience: u0,
        rarity: rarity,
        evolution-stage: u1,
        creator: tx-sender,
        created-at: block-height
      }
    )
    (map-set asset-usage
      { token-id: token-id }
      {
        games-played: u0,
        total-playtime: u0,
        last-used: block-height,
        mutation-points: u0
      }
    )
    (var-set last-token-id token-id)
    (update-user-reputation tx-sender u1 u0 u0)
    (ok token-id)
  )
)

;; Transfer asset
(define-public (transfer-asset (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-authorized)
    (asserts! (is-none (map-get? staked-assets { token-id: token-id })) err-staking-locked)
    (try! (nft-transfer? blockblaze-asset token-id sender recipient))
    (update-user-reputation sender u0 u0 u0)
    (update-user-reputation recipient u1 u0 u0)
    (ok true)
  )
)

;; Record gameplay and evolve asset
(define-public (record-gameplay (token-id uint) (experience-gained uint) (playtime uint))
  (let (
    (metadata (unwrap! (map-get? asset-metadata { token-id: token-id }) err-not-found))
    (usage (unwrap! (map-get? asset-usage { token-id: token-id }) err-not-found))
    (owner (unwrap! (nft-get-owner? blockblaze-asset token-id) err-not-found))
    (new-exp (+ (get experience metadata) experience-gained))
    (new-level (+ (get level metadata) (/ new-exp u1000)))
  )
    (asserts! (is-eq tx-sender owner) err-not-authorized)
    (map-set asset-metadata
      { token-id: token-id }
      (merge metadata {
        experience: new-exp,
        level: new-level,
        evolution-stage: (if (> new-level u10) (+ (get evolution-stage metadata) u1) (get evolution-stage metadata))
      })
    )
    (map-set asset-usage
      { token-id: token-id }
      (merge usage {
        games-played: (+ (get games-played usage) u1),
        total-playtime: (+ (get total-playtime usage) playtime),
        last-used: block-height,
        mutation-points: (+ (get mutation-points usage) (/ experience-gained u100))
      })
    )
    (update-user-reputation owner u0 u1 u0)
    (ok new-level)
  )
)

;; Temporal Staking - Lock assets for rewards
(define-public (stake-asset (token-id uint) (lock-periods uint))
  (let (
    (owner (unwrap! (nft-get-owner? blockblaze-asset token-id) err-not-found))
    (unlock-height (+ block-height (* lock-periods (var-get min-staking-period))))
  )
    (asserts! (is-eq tx-sender owner) err-not-authorized)
    (asserts! (is-none (map-get? staked-assets { token-id: token-id })) err-already-exists)
    (map-set staked-assets
      { token-id: token-id }
      {
        owner: owner,
        staked-at: block-height,
        unlock-height: unlock-height,
        rewards-accumulated: u0
      }
    )
    (ok unlock-height)
  )
)

;; Unstake and claim rewards
(define-public (unstake-asset (token-id uint))
  (let (
    (stake-info (unwrap! (map-get? staked-assets { token-id: token-id }) err-not-found))
    (owner (get owner stake-info))
    (rewards (calculate-staking-rewards token-id))
  )
    (asserts! (is-eq tx-sender owner) err-not-authorized)
    (asserts! (>= block-height (get unlock-height stake-info)) err-staking-locked)
    (map-delete staked-assets { token-id: token-id })
    (update-user-reputation owner u0 u0 u10)
    (ok rewards)
  )
)

;; Marketplace - List asset for sale
(define-public (list-asset (token-id uint) (price uint))
  (let (
    (owner (unwrap! (nft-get-owner? blockblaze-asset token-id) err-not-found))
  )
    (asserts! (is-eq tx-sender owner) err-not-authorized)
    (asserts! (is-none (map-get? staked-assets { token-id: token-id })) err-staking-locked)
    (map-set asset-listings
      { token-id: token-id }
      {
        price: price,
        seller: owner,
        listed-at: block-height
      }
    )
    (ok true)
  )
)

;; Purchase listed asset
(define-public (purchase-asset (token-id uint))
  (let (
    (listing (unwrap! (map-get? asset-listings { token-id: token-id }) err-not-found))
    (seller (get seller listing))
    (price (get price listing))
    (fee (/ (* price (var-get marketplace-fee)) u10000))
    (seller-amount (- price fee))
  )
    (try! (stx-transfer? price tx-sender seller))
    (try! (nft-transfer? blockblaze-asset token-id seller tx-sender))
    (map-delete asset-listings { token-id: token-id })
    (update-user-reputation tx-sender u1 u0 u5)
    (ok true)
  )
)

;; Guild Functions - Join guild
(define-public (join-guild (guild-id uint))
  (begin
    (map-set guild-members
      { guild-id: guild-id, member: tx-sender }
      { joined-at: block-height, contribution: u0 }
    )
    (ok true)
  )
)

;; Private functions

(define-private (calculate-staking-rewards (token-id uint))
  (let (
    (stake-info (unwrap! (map-get? staked-assets { token-id: token-id }) u0))
    (metadata (unwrap! (map-get? asset-metadata { token-id: token-id }) u0))
    (staking-duration (- block-height (get staked-at stake-info)))
    (rarity-multiplier (if (is-eq (get rarity metadata) "legendary") u3
                       (if (is-eq (get rarity metadata) "epic") u2 u1)))
  )
    (* staking-duration rarity-multiplier (get level metadata))
  )
)

(define-private (update-user-reputation (user principal) (items-delta uint) (achievements-delta uint) (community-delta uint))
  (let (
    (current-rep (default-to 
      { governance-power: u0, achievements: u0, items-owned: u0, community-score: u0 }
      (map-get? user-reputation { user: user })))
  )
    (map-set user-reputation
      { user: user }
      {
        governance-power: (get governance-power current-rep),
        achievements: (+ (get achievements current-rep) achievements-delta),
        items-owned: (+ (get items-owned current-rep) items-delta),
        community-score: (+ (get community-score current-rep) community-delta)
      }
    )
    true
  )
)

;; Admin functions

(define-public (set-marketplace-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set marketplace-fee new-fee)
    (ok true)
  )
)

(define-public (set-min-staking-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-staking-period new-period)
    (ok true)
  )
)