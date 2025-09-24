;; volcanic-research-rewards
;; Token incentives for hazard monitoring, ecological research, and community early warning participation

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-already-exists (err u402))
(define-constant err-invalid-amount (err u403))
(define-constant err-insufficient-balance (err u404))
(define-constant err-unauthorized (err u405))
(define-constant err-reward-not-claimable (err u406))

;; Reward types
(define-constant reward-thermal-monitoring u1)
(define-constant reward-air-quality u2)
(define-constant reward-vegetation-assessment u3)
(define-constant reward-recovery-tracking u4)
(define-constant reward-early-warning u5)
(define-constant reward-research-milestone u6)
(define-constant reward-community-participation u7)
(define-constant reward-data-validation u8)

;; Reward amounts (in micro-tokens)
(define-constant base-monitoring-reward u1000000)
(define-constant base-assessment-reward u1500000)
(define-constant base-tracking-reward u2000000)
(define-constant base-warning-reward u5000000)
(define-constant base-milestone-reward u10000000)
(define-constant base-validation-reward u500000)

;; Token economics constants
(define-constant total-supply u1000000000000000) ;; 1 billion tokens with 6 decimals
(define-constant daily-reward-pool u10000000000) ;; 10,000 tokens per day
(define-constant min-stake-amount u100000000) ;; 100 tokens minimum stake

;; data vars
(define-data-var total-tokens-issued uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var next-reward-id uint u1)
(define-data-var active-researchers uint u0)
(define-data-var daily-pool-remaining uint u0)
(define-data-var current-day uint u0)

;; Token balances
(define-map token-balances
  { holder: principal }
  { balance: uint }
)

;; Staking positions
(define-map staking-positions
  { staker: principal }
  {
    staked-amount: uint,
    stake-date: uint,
    last-reward-claim: uint,
    multiplier: uint
  }
)

;; Reward records
(define-map reward-records
  { reward-id: uint }
  {
    recipient: principal,
    reward-type: uint,
    amount: uint,
    activity-reference: uint,
    earned-date: uint,
    claimed: bool,
    validator: (optional principal)
  }
)

;; Research contributions
(define-map research-contributions
  { contributor: principal, month: uint }
  {
    thermal-readings: uint,
    air-assessments: uint,
    vegetation-surveys: uint,
    recovery-observations: uint,
    early-warnings: uint,
    total-contribution-score: uint,
    rewards-earned: uint
  }
)

;; Community participation
(define-map community-participation
  { participant: principal }
  {
    join-date: uint,
    participation-level: uint,
    total-contributions: uint,
    reputation-score: uint,
    badges-earned: (list 10 (string-ascii 32)),
    mentor-status: bool
  }
)

;; Reward multipliers
(define-map reward-multipliers
  { multiplier-type: (string-ascii 32) }
  {
    base-multiplier: uint,
    requirements: (string-ascii 128),
    active: bool
  }
)

;; Achievement badges
(define-map achievement-badges
  { badge-name: (string-ascii 32) }
  {
    description: (string-ascii 128),
    requirements: (string-ascii 256),
    reward-amount: uint,
    holders-count: uint
  }
)

;; Governance proposals for reward adjustments
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    proposal-type: (string-ascii 32),
    description: (string-ascii 512),
    new-reward-amount: uint,
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint,
    executed: bool
  }
)

;; private functions
(define-private (min-val (a uint) (b uint))
  (if (<= a b) a b)
)
(define-private (get-token-balance (holder principal))
  (default-to u0 (get balance (map-get? token-balances { holder: holder })))
)

(define-private (set-token-balance (holder principal) (new-balance uint))
  (map-set token-balances { holder: holder } { balance: new-balance })
)

(define-private (calculate-reward-amount (base-amount uint) (contribution-score uint) (multiplier uint))
  (let (
    (score-bonus (/ (* base-amount contribution-score) u100))
    (multiplied-amount (/ (* (+ base-amount score-bonus) multiplier) u100))
  )
    (min-val multiplied-amount (* base-amount u5)) ;; Cap at 5x base amount
  )
)

(define-private (update-daily-pool)
  (let (
    (today (/ stacks-block-height u144))
  )
    (if (> today (var-get current-day))
      (begin
        (var-set current-day today)
        (var-set daily-pool-remaining daily-reward-pool)
        true
      )
      true
    )
  )
)

(define-private (calculate-contribution-score (thermal uint) (air uint) (vegetation uint) (recovery uint) (warnings uint))
  (let (
    (weighted-score (+ (* thermal u1) (* air u2) (* vegetation u2) (* recovery u3) (* warnings u5)))
  )
    (min-val weighted-score u1000) ;; Cap at 1000 points
  )
)

(define-private (get-reputation-multiplier (reputation-score uint))
  (if (<= reputation-score u100) u100
    (if (<= reputation-score u500) u110
      (if (<= reputation-score u1000) u125
        (if (<= reputation-score u2000) u150
          u200))))
)

(define-private (award-badge-if-eligible (participant principal) (badge-name (string-ascii 32)))
  (match (map-get? community-participation { participant: participant })
    participation
      (match (map-get? achievement-badges { badge-name: badge-name })
        badge
          (if (and (>= (get total-contributions participation) u100)
                   (not (is-some (index-of (get badges-earned participation) badge-name))))
            (begin
              ;; Award badge reward  
              (match (mint-tokens participant (get reward-amount badge))
                success true
                error false
              )
            )
            false
          )
        false
      )
    false
  )
)

;; Internal token operations
(define-private (mint-tokens (recipient principal) (amount uint))
  (let (
    (current-balance (get-token-balance recipient))
    (new-balance (+ current-balance amount))
  )
    (asserts! (<= (+ (var-get total-tokens-issued) amount) total-supply) err-invalid-amount)
    (set-token-balance recipient new-balance)
    (var-set total-tokens-issued (+ (var-get total-tokens-issued) amount))
    (ok amount)
  )
)

(define-private (transfer-tokens (sender principal) (recipient principal) (amount uint))
  (let (
    (sender-balance (get-token-balance sender))
    (recipient-balance (get-token-balance recipient))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    (set-token-balance sender (- sender-balance amount))
    (set-token-balance recipient (+ recipient-balance amount))
    (ok amount)
  )
)

;; public functions

;; Initialize reward system
(define-public (initialize-system)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set daily-pool-remaining daily-reward-pool)
    (var-set current-day (/ stacks-block-height u144))
    
    ;; Set up initial achievement badges
    (map-set achievement-badges { badge-name: "first-monitor" }
      {
        description: "First thermal monitoring submission",
        requirements: "Submit one thermal reading",
        reward-amount: u1000000,
        holders-count: u0
      }
    )
    
    (map-set achievement-badges { badge-name: "data-validator" }
      {
        description: "Validated 100 data submissions",
        requirements: "Validate 100 community submissions",
        reward-amount: u10000000,
        holders-count: u0
      }
    )
    (ok true)
  )
)

;; Register as a researcher/contributor
(define-public (register-researcher)
  (begin
    (asserts! (is-none (map-get? community-participation { participant: tx-sender })) err-already-exists)
    
    (map-set community-participation { participant: tx-sender }
      {
        join-date: stacks-block-height,
        participation-level: u1,
        total-contributions: u0,
        reputation-score: u0,
        badges-earned: (list),
        mentor-status: false
      }
    )
    
    ;; Award registration bonus
    (unwrap! (mint-tokens tx-sender u5000000) err-invalid-amount)
    (var-set active-researchers (+ (var-get active-researchers) u1))
    (ok true)
  )
)

;; Award reward for thermal monitoring
(define-public (award-monitoring-reward (recipient principal) (activity-reference uint))
  (let (
    (reward-id (var-get next-reward-id))
    (participation (unwrap! (map-get? community-participation { participant: recipient }) err-not-found))
    (contribution-score (get reputation-score participation))
    (multiplier (get-reputation-multiplier contribution-score))
    (reward-amount (calculate-reward-amount base-monitoring-reward contribution-score multiplier))
  )
    (asserts! (update-daily-pool) err-invalid-amount)
    (asserts! (<= reward-amount (var-get daily-pool-remaining)) err-insufficient-balance)
    
    (map-set reward-records { reward-id: reward-id }
      {
        recipient: recipient,
        reward-type: reward-thermal-monitoring,
        amount: reward-amount,
        activity-reference: activity-reference,
        earned-date: stacks-block-height,
        claimed: false,
        validator: (some tx-sender)
      }
    )
    
    ;; Update contribution tracking
    (let (
      (current-month (/ stacks-block-height u4320)) ;; Approximate blocks per month
      (current-contributions (default-to 
        { thermal-readings: u0, air-assessments: u0, vegetation-surveys: u0, recovery-observations: u0, early-warnings: u0, total-contribution-score: u0, rewards-earned: u0 }
        (map-get? research-contributions { contributor: recipient, month: current-month })
      ))
    )
      (map-set research-contributions { contributor: recipient, month: current-month }
        (merge current-contributions {
          thermal-readings: (+ (get thermal-readings current-contributions) u1),
          total-contribution-score: (+ (get total-contribution-score current-contributions) u10),
          rewards-earned: (+ (get rewards-earned current-contributions) reward-amount)
        })
      )
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (var-set daily-pool-remaining (- (var-get daily-pool-remaining) reward-amount))
    (ok reward-id)
  )
)

;; Award reward for air quality assessment
(define-public (award-assessment-reward (recipient principal) (activity-reference uint))
  (let (
    (reward-id (var-get next-reward-id))
    (participation (unwrap! (map-get? community-participation { participant: recipient }) err-not-found))
    (contribution-score (get reputation-score participation))
    (multiplier (get-reputation-multiplier contribution-score))
    (reward-amount (calculate-reward-amount base-assessment-reward contribution-score multiplier))
  )
    (asserts! (update-daily-pool) err-invalid-amount)
    (asserts! (<= reward-amount (var-get daily-pool-remaining)) err-insufficient-balance)
    
    (map-set reward-records { reward-id: reward-id }
      {
        recipient: recipient,
        reward-type: reward-air-quality,
        amount: reward-amount,
        activity-reference: activity-reference,
        earned-date: stacks-block-height,
        claimed: false,
        validator: (some tx-sender)
      }
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (var-set daily-pool-remaining (- (var-get daily-pool-remaining) reward-amount))
    (ok reward-id)
  )
)

;; Award reward for early warning contribution
(define-public (award-early-warning-reward (recipient principal) (activity-reference uint))
  (let (
    (reward-id (var-get next-reward-id))
    (participation (unwrap! (map-get? community-participation { participant: recipient }) err-not-found))
    (reward-amount (* base-warning-reward u2)) ;; Early warnings get 2x multiplier
  )
    (asserts! (update-daily-pool) err-invalid-amount)
    (asserts! (<= reward-amount (var-get daily-pool-remaining)) err-insufficient-balance)
    
    (map-set reward-records { reward-id: reward-id }
      {
        recipient: recipient,
        reward-type: reward-early-warning,
        amount: reward-amount,
        activity-reference: activity-reference,
        earned-date: stacks-block-height,
        claimed: false,
        validator: (some tx-sender)
      }
    )
    
    ;; Update reputation for early warning
    (map-set community-participation { participant: recipient }
      (merge participation {
        reputation-score: (+ (get reputation-score participation) u50),
        total-contributions: (+ (get total-contributions participation) u1)
      })
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (var-set daily-pool-remaining (- (var-get daily-pool-remaining) reward-amount))
    (ok reward-id)
  )
)

;; Claim earned reward
(define-public (claim-reward (reward-id uint))
  (let (
    (reward (unwrap! (map-get? reward-records { reward-id: reward-id }) err-not-found))
  )
    (asserts! (is-eq (get recipient reward) tx-sender) err-unauthorized)
    (asserts! (not (get claimed reward)) err-already-exists)
    
    (unwrap! (mint-tokens tx-sender (get amount reward)) err-invalid-amount)
    
    (map-set reward-records { reward-id: reward-id }
      (merge reward { claimed: true })
    )
    
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) (get amount reward)))
    (ok (get amount reward))
  )
)

;; Stake tokens for additional rewards
(define-public (stake-tokens (amount uint))
  (let (
    (current-balance (get-token-balance tx-sender))
    (existing-stake (default-to 
      { staked-amount: u0, stake-date: u0, last-reward-claim: u0, multiplier: u100 }
      (map-get? staking-positions { staker: tx-sender })
    ))
  )
    (asserts! (>= amount min-stake-amount) err-invalid-amount)
    (asserts! (>= current-balance amount) err-insufficient-balance)
    
    (set-token-balance tx-sender (- current-balance amount))
    
    (map-set staking-positions { staker: tx-sender }
      {
        staked-amount: (+ (get staked-amount existing-stake) amount),
        stake-date: stacks-block-height,
        last-reward-claim: stacks-block-height,
        multiplier: (+ u100 (/ amount u1000000)) ;; 1% bonus per 1 token staked
      }
    )
    (ok amount)
  )
)

;; Unstake tokens
(define-public (unstake-tokens (amount uint))
  (let (
    (staking-position (unwrap! (map-get? staking-positions { staker: tx-sender }) err-not-found))
    (current-balance (get-token-balance tx-sender))
  )
    (asserts! (<= amount (get staked-amount staking-position)) err-insufficient-balance)
    ;; Require minimum staking period (7 days)
    (asserts! (> (- stacks-block-height (get stake-date staking-position)) u1008) err-reward-not-claimable)
    
    (set-token-balance tx-sender (+ current-balance amount))
    
    (map-set staking-positions { staker: tx-sender }
      (merge staking-position {
        staked-amount: (- (get staked-amount staking-position) amount)
      })
    )
    (ok amount)
  )
)

;; Update community participation level
(define-public (update-participation-level (participant principal) (new-level uint))
  (let (
    (participation (unwrap! (map-get? community-participation { participant: participant }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= new-level u1) (<= new-level u5)) err-invalid-amount)
    
    (map-set community-participation { participant: participant }
      (merge participation { participation-level: new-level })
    )
    
    ;; Check for badge eligibility
    (award-badge-if-eligible participant "active-contributor")
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-token-balance-of (holder principal))
  (get-token-balance holder)
)

(define-read-only (get-reward-record (reward-id uint))
  (map-get? reward-records { reward-id: reward-id })
)

(define-read-only (get-research-contributions (contributor principal) (month uint))
  (map-get? research-contributions { contributor: contributor, month: month })
)

(define-read-only (get-community-participation (participant principal))
  (map-get? community-participation { participant: participant })
)

(define-read-only (get-staking-position (staker principal))
  (map-get? staking-positions { staker: staker })
)

(define-read-only (get-achievement-badge (badge-name (string-ascii 32)))
  (map-get? achievement-badges { badge-name: badge-name })
)

(define-read-only (get-system-stats)
  {
    total-tokens-issued: (var-get total-tokens-issued),
    total-rewards-distributed: (var-get total-rewards-distributed),
    active-researchers: (var-get active-researchers),
    daily-pool-remaining: (var-get daily-pool-remaining),
    next-reward-id: (var-get next-reward-id)
  }
)

(define-read-only (get-daily-pool-status)
  {
    current-day: (var-get current-day),
    pool-remaining: (var-get daily-pool-remaining),
    total-daily-pool: daily-reward-pool
  }
)
