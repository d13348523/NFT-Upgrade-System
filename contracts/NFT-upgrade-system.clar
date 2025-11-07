(define-trait nft-contract-trait
  (
    (transfer (uint principal principal) (response bool uint))
  )
)

(define-non-fungible-token upgradeable-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-not-found (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-max-level-reached (err u104))
(define-constant err-token-exists (err u105))

(define-non-fungible-token marketplace-nft uint)

(define-constant err-not-authorized (err u201))
(define-constant err-listing-not-found (err u202))
(define-constant err-auction-ended (err u204))
(define-constant err-auction-active (err u205))
(define-constant err-invalid-bid (err u206))
(define-constant err-self-bid (err u207))
(define-constant err-level-too-low (err u208))
(define-constant err-already-prestiged (err u209))
(define-constant err-nft-staked (err u210))
(define-constant err-nft-not-staked (err u211))
(define-constant err-cooldown-active (err u212))
(define-constant err-no-rewards (err u213))

(define-constant err-not-approved (err u214))

(define-data-var listing-id-nonce uint u1)
(define-data-var marketplace-fee-rate uint u250)

(define-data-var token-id-nonce uint u1)

(define-map token-levels uint uint)
(define-map token-experience uint uint)
(define-map token-metadata uint {name: (string-ascii 50), description: (string-ascii 200)})

(define-map token-attributes uint {
  strength: uint,
  agility: uint,
  intelligence: uint,
  vitality: uint,
  luck: uint
})

(define-map attribute-points uint uint)

(define-map operator-approvals {owner: principal, operator: principal} bool)

(define-map token-prestige uint uint)
(define-map prestige-bonuses uint {
  exp-multiplier: uint,
  cost-reduction: uint,
  bonus-attributes: uint
})
(define-map daily-prestige-claims {user: principal, day: uint} bool)

(define-non-fungible-token prestige-token uint)
(define-data-var prestige-token-nonce uint u1)

(define-map staked-nfts uint {
  owner: principal,
  staked-at: uint,
  last-claim: uint
})

(define-map staking-pool principal uint)
(define-data-var total-staked uint u0)
(define-data-var reward-pool-balance uint u0)

(define-read-only (get-last-token-id)
  (- (var-get token-id-nonce) u1)
)

(define-read-only (get-token-level (token-id uint))
  (default-to u1 (map-get? token-levels token-id))
)

(define-read-only (get-token-experience (token-id uint))
  (default-to u0 (map-get? token-experience token-id))
)

(define-read-only (get-token-metadata (token-id uint))
  (map-get? token-metadata token-id)
)

(define-read-only (get-token-attributes (token-id uint))
  (default-to {strength: u10, agility: u10, intelligence: u10, vitality: u10, luck: u10}
    (map-get? token-attributes token-id))
)

(define-read-only (get-attribute-points (token-id uint))
  (default-to u0 (map-get? attribute-points token-id))
)

(define-read-only (get-token-prestige (token-id uint))
  (default-to u0 (map-get? token-prestige token-id))
)

(define-read-only (get-prestige-bonuses (prestige-level uint))
  (default-to {exp-multiplier: u100, cost-reduction: u0, bonus-attributes: u0}
    (map-get? prestige-bonuses prestige-level))
)

(define-read-only (calculate-prestige-multiplier (token-id uint))
  (let (
    (prestige-level (get-token-prestige token-id))
    (bonuses (get-prestige-bonuses prestige-level))
  )
    (get exp-multiplier bonuses)
  )
)

(define-read-only (get-current-day)
  (/ stacks-block-height u144)
)

(define-read-only (get-staking-info (token-id uint))
  (map-get? staked-nfts token-id)
)

(define-read-only (is-nft-staked (token-id uint))
  (is-some (map-get? staked-nfts token-id))
)

(define-read-only (get-total-staked)
  (var-get total-staked)
)

(define-read-only (calculate-staking-rewards (token-id uint))
  (let (
    (staking-info (unwrap! (map-get? staked-nfts token-id) (ok u0)))
    (current-block stacks-block-height)
    (staked-at (get staked-at staking-info))
    (last-claim (get last-claim staking-info))
    (blocks-since-claim (- current-block last-claim))
    (level (get-token-level token-id))
    (prestige-level (get-token-prestige token-id))
    (base-reward-per-block u10)
    (level-multiplier (+ u100 (* level u5)))
    (prestige-multiplier (+ u100 (* prestige-level u25)))
    (total-multiplier (/ (* level-multiplier prestige-multiplier) u10000))
    (reward (/ (* (* blocks-since-claim base-reward-per-block) total-multiplier) u100))
  )
    (ok reward)
  )
)

(define-read-only (get-token-owner (token-id uint))
  (nft-get-owner? upgradeable-nft token-id)
)

(define-read-only (get-upgrade-cost (current-level uint))
  (if (<= current-level u1)
    u1000000
    (if (<= current-level u5)
      (* current-level u2000000)
      (if (<= current-level u10)
        (* current-level u5000000)
        (* current-level u10000000)
      )
    )
  )
)

(define-read-only (get-experience-needed (current-level uint))
  (* current-level u100)
)

(define-read-only (can-level-up (token-id uint))
  (let (
    (current-level (get-token-level token-id))
    (current-exp (get-token-experience token-id))
    (exp-needed (get-experience-needed current-level))
  )
    (and 
      (>= current-exp exp-needed)
      (< current-level u50)
    )
  )
)

(define-public (mint-nft (recipient principal) (name (string-ascii 50)) (description (string-ascii 200)))
  (let (
    (token-id (var-get token-id-nonce))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (nft-mint? upgradeable-nft token-id recipient))
    (map-set token-levels token-id u1)
    (map-set token-experience token-id u0)
    (map-set token-metadata token-id {name: name, description: description})
    (map-set token-attributes token-id {strength: u10, agility: u10, intelligence: u10, vitality: u10, luck: u10})
    (map-set attribute-points token-id u5)
    (map-set token-prestige token-id u0)
    (var-set token-id-nonce (+ token-id u1))
    (ok token-id)
  )
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (nft-transfer? upgradeable-nft token-id sender recipient)
  )
)

(define-read-only (is-approved-operator (owner principal) (operator principal))
  (default-to false (map-get? operator-approvals {owner: owner, operator: operator}))
)

(define-public (set-operator-approval (operator principal) (approved bool))
  (begin
    (map-set operator-approvals {owner: tx-sender, operator: operator} approved)
    (ok approved)
  )
)

(define-public (operator-transfer (token-id uint) (owner principal) (recipient principal))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (approved (is-approved-operator owner tx-sender))
  )
    (asserts! (is-eq token-owner owner) err-not-token-owner)
    (asserts! (or (is-eq tx-sender owner) approved) err-not-approved)
    (nft-transfer? upgradeable-nft token-id owner recipient)
  )
)

(define-public (gain-experience (token-id uint) (exp-amount uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-exp (get-token-experience token-id))
    (multiplier (calculate-prestige-multiplier token-id))
    (boosted-exp (/ (* exp-amount multiplier) u100))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (map-set token-experience token-id (+ current-exp boosted-exp))
    (ok true)
  )
)

(define-public (level-up (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-level (get-token-level token-id))
    (current-exp (get-token-experience token-id))
    (exp-needed (get-experience-needed current-level))
    (upgrade-cost (get-upgrade-cost current-level))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (asserts! (>= current-exp exp-needed) err-insufficient-payment)
    (asserts! (< current-level u50) err-max-level-reached)
    (try! (stx-transfer? upgrade-cost tx-sender contract-owner))
    (map-set token-levels token-id (+ current-level u1))
    (map-set token-experience token-id (- current-exp exp-needed))
    (map-set attribute-points token-id (+ (get-attribute-points token-id) u3))
    (ok (+ current-level u1))
  )
)

(define-public (battle-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u500000)
    (exp-gained u25)
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (ok exp-gained)
  )
)

(define-public (meditation-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u300000)
    (exp-gained u15)
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (ok exp-gained)
  )
)

(define-public (quest-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u800000)
    (exp-gained u40)
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (ok exp-gained)
  )
)

(define-public (bulk-training (token-id uint) (training-type (string-ascii 20)) (sessions uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (asserts! (<= sessions u10) err-insufficient-payment)
    (if (is-eq training-type "battle")
      (bulk-battle-training token-id sessions)
      (if (is-eq training-type "meditation")
        (bulk-meditation-training token-id sessions)
        (if (is-eq training-type "quest")
          (bulk-quest-training token-id sessions)
          (err u999)
        )
      )
    )
  )
)

(define-private (bulk-battle-training (token-id uint) (sessions uint))
  (let (
    (total-cost (* sessions u500000))
    (total-exp (* sessions u25))
  )
    (try! (stx-transfer? total-cost tx-sender contract-owner))
    (try! (gain-experience token-id total-exp))
    (ok total-exp)
  )
)

(define-private (bulk-meditation-training (token-id uint) (sessions uint))
  (let (
    (total-cost (* sessions u300000))
    (total-exp (* sessions u15))
  )
    (try! (stx-transfer? total-cost tx-sender contract-owner))
    (try! (gain-experience token-id total-exp))
    (ok total-exp)
  )
)

(define-private (bulk-quest-training (token-id uint) (sessions uint))
  (let (
    (total-cost (* sessions u800000))
    (total-exp (* sessions u40))
  )
    (try! (stx-transfer? total-cost tx-sender contract-owner))
    (try! (gain-experience token-id total-exp))
    (ok total-exp)
  )
)

(define-public (get-token-stats (token-id uint))
  (let (
    (level (get-token-level token-id))
    (experience (get-token-experience token-id))
    (exp-needed (get-experience-needed level))
    (can-upgrade (can-level-up token-id))
    (upgrade-cost (get-upgrade-cost level))
    (attributes (get-token-attributes token-id))
    (attribute-pts (get-attribute-points token-id))
    (prestige-level (get-token-prestige token-id))
    (prestige-bonus-data (get-prestige-bonuses prestige-level))
  )
    (ok {
      level: level,
      experience: experience,
      experience-needed: exp-needed,
      can-level-up: can-upgrade,
      upgrade-cost: upgrade-cost,
      attributes: attributes,
      attribute-points: attribute-pts,
      prestige-level: prestige-level,
      prestige-bonuses: prestige-bonus-data
    })
  )
)

(define-public (allocate-attribute-point (token-id uint) (attribute (string-ascii 20)) (points uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-points (get-attribute-points token-id))
    (current-attrs (get-token-attributes token-id))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (asserts! (>= current-points points) err-insufficient-payment)
    (asserts! (<= points u10) err-invalid-bid)
    (if (is-eq attribute "strength")
      (begin
        (map-set token-attributes token-id (merge current-attrs {strength: (+ (get strength current-attrs) points)}))
        (map-set attribute-points token-id (- current-points points))
        (ok points)
      )
      (if (is-eq attribute "agility")
        (begin
          (map-set token-attributes token-id (merge current-attrs {agility: (+ (get agility current-attrs) points)}))
          (map-set attribute-points token-id (- current-points points))
          (ok points)
        )
        (if (is-eq attribute "intelligence")
          (begin
            (map-set token-attributes token-id (merge current-attrs {intelligence: (+ (get intelligence current-attrs) points)}))
            (map-set attribute-points token-id (- current-points points))
            (ok points)
          )
          (if (is-eq attribute "vitality")
            (begin
              (map-set token-attributes token-id (merge current-attrs {vitality: (+ (get vitality current-attrs) points)}))
              (map-set attribute-points token-id (- current-points points))
              (ok points)
            )
            (if (is-eq attribute "luck")
              (begin
                (map-set token-attributes token-id (merge current-attrs {luck: (+ (get luck current-attrs) points)}))
                (map-set attribute-points token-id (- current-points points))
                (ok points)
              )
              (err u999)
            )
          )
        )
      )
    )
  )
)

(define-public (strength-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u600000)
    (exp-gained u20)
    (current-attrs (get-token-attributes token-id))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (map-set token-attributes token-id (merge current-attrs {strength: (+ (get strength current-attrs) u2)}))
    (ok exp-gained)
  )
)

(define-public (agility-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u500000)
    (exp-gained u15)
    (current-attrs (get-token-attributes token-id))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (map-set token-attributes token-id (merge current-attrs {agility: (+ (get agility current-attrs) u2)}))
    (ok exp-gained)
  )
)

(define-public (intelligence-training (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (training-cost u400000)
    (exp-gained u18)
    (current-attrs (get-token-attributes token-id))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (try! (stx-transfer? training-cost tx-sender contract-owner))
    (try! (gain-experience token-id exp-gained))
    (map-set token-attributes token-id (merge current-attrs {intelligence: (+ (get intelligence current-attrs) u2)}))
    (ok exp-gained)
  )
)

(define-public (prestige-nft (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-level (get-token-level token-id))
    (current-prestige (get-token-prestige token-id))
    (prestige-token-id (var-get prestige-token-nonce))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (asserts! (>= current-level u30) err-level-too-low)
    (map-set token-levels token-id u1)
    (map-set token-experience token-id u0)
    (map-set attribute-points token-id (+ u5 (* current-prestige u2)))
    (map-set token-prestige token-id (+ current-prestige u1))
    (map-set prestige-bonuses (+ current-prestige u1) {
      exp-multiplier: (+ u100 (* (+ current-prestige u1) u20)),
      cost-reduction: (* (+ current-prestige u1) u5),
      bonus-attributes: (* (+ current-prestige u1) u3)
    })
    (try! (nft-mint? prestige-token prestige-token-id token-owner))
    (var-set prestige-token-nonce (+ prestige-token-id u1))
    (ok (+ current-prestige u1))
  )
)

(define-public (claim-daily-prestige-bonus)
  (let (
    (current-day (get-current-day))
    (claim-key {user: tx-sender, day: current-day})
    (already-claimed (default-to false (map-get? daily-prestige-claims claim-key)))
  )
    (asserts! (not already-claimed) err-already-prestiged)
    (map-set daily-prestige-claims claim-key true)
    (try! (stx-transfer? u100000 contract-owner tx-sender))
    (ok u100000)
  )
)

(define-public (set-prestige-bonuses (prestige-level uint) (exp-mult uint) (cost-red uint) (bonus-attrs uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set prestige-bonuses prestige-level {
      exp-multiplier: exp-mult,
      cost-reduction: cost-red,
      bonus-attributes: bonus-attrs
    })
    (ok true)
  )
)

(define-public (stake-nft (token-id uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (asserts! (not (is-nft-staked token-id)) err-nft-staked)
    (map-set staked-nfts token-id {
      owner: tx-sender,
      staked-at: current-block,
      last-claim: current-block
    })
    (var-set total-staked (+ (var-get total-staked) u1))
    (ok true)
  )
)

(define-public (unstake-nft (token-id uint))
  (let (
    (staking-info (unwrap! (map-get? staked-nfts token-id) err-nft-not-staked))
    (staker (get owner staking-info))
    (staked-at (get staked-at staking-info))
    (current-block stacks-block-height)
    (blocks-staked (- current-block staked-at))
    (min-staking-period u144)
  )
    (asserts! (is-eq tx-sender staker) err-not-token-owner)
    (asserts! (>= blocks-staked min-staking-period) err-cooldown-active)
    (try! (claim-staking-rewards token-id))
    (map-delete staked-nfts token-id)
    (var-set total-staked (- (var-get total-staked) u1))
    (ok true)
  )
)

(define-public (claim-staking-rewards (token-id uint))
  (let (
    (staking-info (unwrap! (map-get? staked-nfts token-id) err-nft-not-staked))
    (staker (get owner staking-info))
    (reward (unwrap! (calculate-staking-rewards token-id) err-no-rewards))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender staker) err-not-token-owner)
    (asserts! (> reward u0) err-no-rewards)
    (try! (as-contract (stx-transfer? reward tx-sender staker)))
    (map-set staked-nfts token-id (merge staking-info {last-claim: current-block}))
    (ok reward)
  )
)

(define-public (fund-reward-pool (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
    (ok true)
  )
)

(define-public (withdraw-reward-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get reward-pool-balance)) err-insufficient-payment)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set reward-pool-balance (- (var-get reward-pool-balance) amount))
    (ok true)
  )
)

(define-public (emergency-withdraw)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? (stx-get-balance tx-sender) tx-sender contract-owner)))
    (ok true)
  )
)




(define-map listings uint {
  seller: principal,
  nft-contract: principal,
  token-id: uint,
  price: uint,
  auction-end: (optional uint),
  highest-bidder: (optional principal),
  highest-bid: uint,
  active: bool
})

(define-map user-bids {listing-id: uint, bidder: principal} uint)
(define-map nft-royalties principal uint)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings listing-id)
)

(define-read-only (get-marketplace-fee-rate)
  (var-get marketplace-fee-rate)
)

(define-read-only (get-user-bid (listing-id uint) (bidder principal))
  (default-to u0 (map-get? user-bids {listing-id: listing-id, bidder: bidder}))
)

(define-read-only (calculate-fees (price uint))
  (let (
    (marketplace-fee (/ (* price (var-get marketplace-fee-rate)) u10000))
    (seller-amount (- price marketplace-fee))
  )
    {
      marketplace-fee: marketplace-fee,
      seller-amount: seller-amount
    }
  )
)

(define-public (set-marketplace-fee (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-bid)
    (var-set marketplace-fee-rate new-rate)
    (ok true)
  )
)

(define-public (set-nft-royalty (nft-contract principal) (royalty-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= royalty-rate u1000) err-invalid-bid)
    (map-set nft-royalties nft-contract royalty-rate)
    (ok true)
  )
)

;; (define-public (create-listing (nft-contract principal) (token-id uint) (price uint))
;;   (let (
;;     (listing-id (var-get listing-id-nonce))
;;   )
;;     (try! (contract-call? nft-contract "transfer" token-id tx-sender (as-contract tx-sender)))
;;     (map-set listings listing-id {
;;       seller: tx-sender,
;;       nft-contract: nft-contract,
;;       token-id: token-id,
;;       price: price,
;;       auction-end: none,
;;       highest-bidder: none,
;;       highest-bid: u0,
;;       active: true
;;     })
;;     (var-set listing-id-nonce (+ listing-id u1))
;;     (ok listing-id)
;;   )
;; )

;; (define-public (create-auction (nft-contract principal) (token-id uint) (starting-price uint) (duration uint))
;;   (let (
;;     (listing-id (var-get listing-id-nonce))
;;     (auction-end (+ stacks-block-height duration))
;;   )
;;     (try! (contract-call? nft-contract "transfer" token-id tx-sender (as-contract tx-sender)))
;;     (map-set listings listing-id {
;;       seller: tx-sender,
;;       nft-contract: nft-contract,
;;       token-id: token-id,
;;       price: starting-price,
;;       auction-end: (some auction-end),
;;       highest-bidder: none,
;;       highest-bid: starting-price,
;;       active: true
;;     })
;;     (var-set listing-id-nonce (+ listing-id u1))
;;     (ok listing-id)
;;   )
;; )

;; (define-public (buy-now (listing-id uint))
;;   (let (
;;     (listing (unwrap! (map-get? listings listing-id) err-listing-not-found))
;;     (fees (calculate-fees (get price listing)))
;;   )
;;     (asserts! (get active listing) err-listing-not-found)
;;     (asserts! (is-none (get auction-end listing)) err-auction-active)
;;     (try! (stx-transfer? (get price listing) tx-sender (as-contract tx-sender)))
;;     (try! (as-contract (stx-transfer? (get seller-amount fees) tx-sender (get seller listing))))
;;     (try! (as-contract (stx-transfer? (get marketplace-fee fees) tx-sender contract-owner)))
;;     (try! (as-contract (contract-call? (get nft-contract listing) "transfer" (get token-id listing) (as-contract tx-sender) tx-sender)))
;;     (map-set listings listing-id (merge listing {active: false}))
;;     (ok true)
;;   )
;; )

(define-public (place-bid (listing-id uint) (bid-amount uint))
  (let (
    (listing (unwrap! (map-get? listings listing-id) err-listing-not-found))
    (auction-end (unwrap! (get auction-end listing) err-auction-active))
    (current-bid (get-user-bid listing-id tx-sender))
    (total-bid (+ current-bid bid-amount))
  )
    (asserts! (get active listing) err-listing-not-found)
    (asserts! (< stacks-block-height auction-end) err-auction-ended)
    (asserts! (not (is-eq tx-sender (get seller listing))) err-self-bid)
    (asserts! (> total-bid (get highest-bid listing)) err-invalid-bid)
    (try! (stx-transfer? bid-amount tx-sender (as-contract tx-sender)))
    (map-set user-bids {listing-id: listing-id, bidder: tx-sender} total-bid)
    (map-set listings listing-id (merge listing {
      highest-bidder: (some tx-sender),
      highest-bid: total-bid
    }))
    (ok total-bid)
  )
)

;; (define-public (finalize-auction (listing-id uint))
;;   (let (
;;     (listing (unwrap! (map-get? listings listing-id) err-listing-not-found))
;;     (auction-end (unwrap! (get auction-end listing) err-auction-active))
;;     (winner (get highest-bidder listing))
;;     (winning-bid (get highest-bid listing))
;;     (fees (calculate-fees winning-bid))
;;   )
;;     (asserts! (get active listing) err-listing-not-found)
;;     (asserts! (>= stacks-block-height auction-end) err-auction-active)
;;     (if (is-some winner)
;;       (begin
;;         (try! (as-contract (stx-transfer? (get seller-amount fees) tx-sender (get seller listing))))
;;         (try! (as-contract (stx-transfer? (get marketplace-fee fees) tx-sender contract-owner)))
;;         (try! (as-contract (contract-call? (get nft-contract listing) "transfer" (get token-id listing) tx-sender (unwrap-panic winner))))
;;         (map-set listings listing-id (merge listing {active: false}))
;;         (ok true)
;;       )
;;       (begin
;;         (try! (as-contract (contract-call? (get nft-contract listing) "transfer" (get token-id listing) tx-sender (get seller listing))))
;;         (map-set listings listing-id (merge listing {active: false}))
;;         (ok false)
;;       )
;;     )
;;   )
;; )

(define-public (withdraw-bid (listing-id uint))
  (let (
    (listing (unwrap! (map-get? listings listing-id) err-listing-not-found))
    (user-bid (get-user-bid listing-id tx-sender))
    (is-winner (is-eq (some tx-sender) (get highest-bidder listing)))
    (auction-end (get auction-end listing))
  )
    (asserts! (> user-bid u0) err-invalid-bid)
    (asserts! (or 
      (not (get active listing))
      (and (is-some auction-end) (>= stacks-block-height (unwrap-panic auction-end)) (not is-winner))
    ) err-auction-active)
    (try! (as-contract (stx-transfer? user-bid tx-sender tx-sender)))
    (map-delete user-bids {listing-id: listing-id, bidder: tx-sender})
    (ok user-bid)
  )
)

;; (define-public (cancel-listing (listing-id uint))
;;   (let (
;;     (listing (unwrap! (map-get? listings listing-id) err-listing-not-found))
;;   )
;;     (asserts! (is-eq tx-sender (get seller listing)) err-not-authorized)
;;     (asserts! (get active listing) err-listing-not-found)
;;     (asserts! (is-none (get auction-end listing)) err-auction-active)
;;     (try! (as-contract (contract-call? (get nft-contract listing) "transfer" (get token-id listing) (as-contract tx-sender) (get seller listing))))
;;     (map-set listings listing-id (merge listing {active: false}))
;;     (ok true)
;;   )
;; )

;; (define-public (get-active-listings (start uint) (limit uint))
;;   (let (
;;     (current-nonce (var-get listing-id-nonce))
;;     (end (min (+ start limit) current-nonce))
;;   )
;;     (ok (filter-active-listings start end))
;;   )
;; )

(define-private (filter-active-listings (start uint) (end uint))
  (map get-listing-if-active (list start))
)

(define-private (get-listing-if-active (listing-id uint))
  (let (
    (listing (map-get? listings listing-id))
  )
    (if (and (is-some listing) (get active (unwrap-panic listing)))
      listing
      none
    )
  )
)

(define-public (emergency-withdraw-fees)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? (stx-get-balance tx-sender) tx-sender contract-owner)))
    (ok true)
  )
)
