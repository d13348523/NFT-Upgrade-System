(define-non-fungible-token upgradeable-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-not-found (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-max-level-reached (err u104))
(define-constant err-token-exists (err u105))

(define-data-var token-id-nonce uint u1)

(define-map token-levels uint uint)
(define-map token-experience uint uint)
(define-map token-metadata uint {name: (string-ascii 50), description: (string-ascii 200)})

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

(define-public (gain-experience (token-id uint) (exp-amount uint))
  (let (
    (token-owner (unwrap! (nft-get-owner? upgradeable-nft token-id) err-token-not-found))
    (current-exp (get-token-experience token-id))
  )
    (asserts! (is-eq tx-sender token-owner) err-not-token-owner)
    (map-set token-experience token-id (+ current-exp exp-amount))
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
  )
    (ok {
      level: level,
      experience: experience,
      experience-needed: exp-needed,
      can-level-up: can-upgrade,
      upgrade-cost: upgrade-cost
    })
  )
)

(define-public (emergency-withdraw)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? (stx-get-balance tx-sender) tx-sender contract-owner)))
    (ok true)
  )
)