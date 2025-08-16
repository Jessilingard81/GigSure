
;; title: GigSure
;; version:
;; summary:
;; description:




(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_FUNDS (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_CLAIM_NOT_FOUND (err u103))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u104))
(define-constant ERR_INVALID_COVERAGE_TYPE (err u105))
(define-constant ERR_MEMBER_NOT_FOUND (err u106))
(define-constant ERR_ALREADY_MEMBER (err u107))
(define-constant ERR_INSUFFICIENT_COVERAGE (err u108))
(define-constant ERR_VOTING_ENDED (err u109))
(define-constant ERR_ALREADY_VOTED (err u110))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u111))
(define-constant ERR_INSUFFICIENT_REWARD_BALANCE (err u112))
(define-constant ERR_INVALID_REWARD_PERIOD (err u113))
(define-constant ERR_PREMIUM_CALCULATION_FAILED (err u114))
(define-constant ERR_INVALID_RISK_TIER (err u115))
(define-constant ERR_ADJUSTMENT_TOO_FREQUENT (err u116))

(define-constant COVERAGE_HEALTH u1)
(define-constant COVERAGE_EQUIPMENT u2)
(define-constant COVERAGE_LIABILITY u3)

(define-constant CLAIM_STATUS_PENDING u0)
(define-constant CLAIM_STATUS_APPROVED u1)
(define-constant CLAIM_STATUS_REJECTED u2)

(define-constant REPUTATION_SCALE u1000)
(define-constant REWARD_PERCENTAGE u5)
(define-constant BLOCKS_PER_REWARD_PERIOD u1008)

(define-constant RISK_TIER_LOW u1)
(define-constant RISK_TIER_MEDIUM u2)
(define-constant RISK_TIER_HIGH u3)
(define-constant PREMIUM_ADJUSTMENT_PERIOD u504)
(define-constant BASE_PREMIUM_MULTIPLIER u100)

(define-data-var total-pool-balance uint u0)
(define-data-var next-member-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var min-contribution uint u1000000)
(define-data-var voting-period uint u144)
(define-data-var reward-pool-balance uint u0)
(define-data-var current-reward-period uint u1)
(define-data-var last-premium-adjustment uint u0)
(define-data-var pool-health-score uint u100)

(define-map members
  { member-id: uint }
  {
    address: principal,
    total-contributed: uint,
    coverage-types: (list 3 uint),
    active: bool,
    join-block: uint
  }
)

(define-map member-lookup
  { address: principal }
  { member-id: uint }
)

(define-map claims
  { claim-id: uint }
  {
    claimant: principal,
    amount: uint,
    coverage-type: uint,
    description: (string-ascii 500),
    status: uint,
    votes-for: uint,
    votes-against: uint,
    created-block: uint,
    processed-block: (optional uint)
  }
)

(define-map claim-votes
  { claim-id: uint, voter: principal }
  { vote: bool }
)

(define-map coverage-limits
  { coverage-type: uint }
  { max-amount: uint }
)

(define-map member-reputation
  { member-id: uint }
  {
    reputation-score: uint,
    total-votes-cast: uint,
    accurate-votes: uint,
    claims-submitted: uint,
    claims-approved: uint,
    last-activity-block: uint
  }
)

(define-map member-rewards
  { member-id: uint, reward-period: uint }
  {
    contribution-score: uint,
    voting-score: uint,
    total-reward: uint,
    claimed: bool
  }
)

(define-map period-metrics
  { reward-period: uint }
  {
    total-contributions: uint,
    total-votes: uint,
    period-start-block: uint,
    period-end-block: uint,
    reward-pool-amount: uint
  }
)

(define-map member-risk-profile
  { member-id: uint }
  {
    risk-tier: uint,
    claims-frequency: uint,
    total-claims-amount: uint,
    membership-duration: uint,
    premium-multiplier: uint,
    last-risk-assessment: uint
  }
)

(define-map premium-history
  { adjustment-period: uint }
  {
    base-premium: uint,
    pool-health: uint,
    total-claims: uint,
    total-members: uint,
    adjustment-factor: uint,
    adjustment-block: uint
  }
)

(define-map coverage-risk-metrics
  { coverage-type: uint, assessment-period: uint }
  {
    claims-count: uint,
    total-payout: uint,
    member-count: uint,
    risk-multiplier: uint
  }
)

(define-private (get-member-by-address (address principal))
  (match (map-get? member-lookup { address: address })
    lookup (map-get? members { member-id: (get member-id lookup) })
    none
  )
)

(define-private (is-member (address principal))
  (match (get-member-by-address address)
    member (get active member)
    false
  )
)

(define-private (get-member-id-by-address (address principal))
  (match (map-get? member-lookup { address: address })
    lookup (some (get member-id lookup))
    none
  )
)

(define-private (has-coverage-type (member-address principal) (coverage-type uint))
  (match (get-member-by-address member-address)
    member (is-some (index-of (get coverage-types member) coverage-type))
    false
  )
)

(define-private (calculate-voting-power (member-address principal))
  (match (get-member-by-address member-address)
    member (/ (get total-contributed member) u1000000)
    u0
  )
)

(define-private (is-voting-active (claim-id uint))
  (match (map-get? claims { claim-id: claim-id })
    claim (< stacks-block-height (+ (get created-block claim) (var-get voting-period)))
    false
  )
)

(define-private (get-current-reward-period)
  (+ (/ (- stacks-block-height u1) BLOCKS_PER_REWARD_PERIOD) u1)
)

(define-private (update-member-reputation (member-id uint) (vote-accurate bool))
  (let
    (
      (current-reputation (default-to 
        {
          reputation-score: REPUTATION_SCALE,
          total-votes-cast: u0,
          accurate-votes: u0,
          claims-submitted: u0,
          claims-approved: u0,
          last-activity-block: u0
        }
        (map-get? member-reputation { member-id: member-id })
      ))
    )
    (map-set member-reputation
      { member-id: member-id }
      (merge current-reputation {
        total-votes-cast: (+ (get total-votes-cast current-reputation) u1),
        accurate-votes: (if vote-accurate 
          (+ (get accurate-votes current-reputation) u1) 
          (get accurate-votes current-reputation)
        ),
        last-activity-block: stacks-block-height,
        reputation-score: (calculate-reputation-score 
          (+ (get total-votes-cast current-reputation) u1)
          (if vote-accurate 
            (+ (get accurate-votes current-reputation) u1) 
            (get accurate-votes current-reputation)
          )
          (get claims-submitted current-reputation)
          (get claims-approved current-reputation)
        )
      })
    )
  )
)

(define-private (calculate-reputation-score (total-votes uint) (accurate-votes uint) (claims-submitted uint) (claims-approved uint))
  (let
    (
      (voting-accuracy (if (> total-votes u0) 
        (/ (* accurate-votes REPUTATION_SCALE) total-votes) 
        REPUTATION_SCALE
      ))
      (claim-success-rate (if (> claims-submitted u0) 
        (/ (* claims-approved REPUTATION_SCALE) claims-submitted) 
        REPUTATION_SCALE
      ))
      (activity-bonus (if (> total-votes u10) u100 u0))
    )
    (+ (/ voting-accuracy u2) (/ claim-success-rate u2) activity-bonus)
  )
)

(define-private (update-period-metrics (reward-period uint) (contribution-amount uint) (vote-count uint))
  (let
    (
      (current-metrics (default-to 
        {
          total-contributions: u0,
          total-votes: u0,
          period-start-block: (* (- reward-period u1) BLOCKS_PER_REWARD_PERIOD),
          period-end-block: (- (* reward-period BLOCKS_PER_REWARD_PERIOD) u1),
          reward-pool-amount: u0
        }
        (map-get? period-metrics { reward-period: reward-period })
      ))
    )
    (map-set period-metrics
      { reward-period: reward-period }
      (merge current-metrics {
        total-contributions: (+ (get total-contributions current-metrics) contribution-amount),
        total-votes: (+ (get total-votes current-metrics) vote-count)
      })
    )
  )
)

(define-private (calculate-member-reward (member-id uint) (reward-period uint))
  (let
    (
      (member-reputation-data (map-get? member-reputation { member-id: member-id }))
      (period-data (map-get? period-metrics { reward-period: reward-period }))
      (member-data (map-get? members { member-id: member-id }))
    )
    (match member-reputation-data
      reputation (match period-data
        period (match member-data
          member (let
            (
              (contribution-score (if (> (get total-contributions period) u0)
                (/ (* (get total-contributed member) REPUTATION_SCALE) (get total-contributions period))
                u0
              ))
              (voting-score (if (> (get total-votes period) u0)
                (/ (* (get total-votes-cast reputation) REPUTATION_SCALE) (get total-votes period))
                u0
              ))
              (reputation-multiplier (/ (get reputation-score reputation) REPUTATION_SCALE))
              (base-reward (/ (get reward-pool-amount period) u100))
              (total-reward (/ (* base-reward (+ contribution-score voting-score) reputation-multiplier) REPUTATION_SCALE))
            )
            (ok {
              contribution-score: contribution-score,
              voting-score: voting-score,
              total-reward: total-reward,
              claimed: false
            })
          )
          (err ERR_MEMBER_NOT_FOUND)
        )
        (err ERR_INVALID_REWARD_PERIOD)
      )
      (err ERR_MEMBER_NOT_FOUND)
    )
  )
)

(define-private (calculate-pool-health)
  (let
    (
      (total-balance (var-get total-pool-balance))
      (current-claims (get-active-claims-total))
      (member-count (- (var-get next-member-id) u1))
    )
    (if (is-eq total-balance u0)
      u50
      (let
        (
          (balance-ratio (if (> current-claims u0) (/ (* total-balance u100) current-claims) u100))
          (coverage-ratio (if (> member-count u0) (/ total-balance member-count) u0))
          (health-score (/ (+ balance-ratio coverage-ratio) u2))
        )
        (if (> health-score u100) u100 health-score)
      )
    )
  )
)

(define-private (get-active-claims-total)
  (let
    (
      (claim-id u1)
      (total-pending u0)
    )
    (fold check-claim-amount (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) u0)
  )
)

(define-private (check-claim-amount (claim-id uint) (acc uint))
  (match (map-get? claims { claim-id: claim-id })
    claim (if (is-eq (get status claim) CLAIM_STATUS_PENDING)
      (+ acc (get amount claim))
      acc
    )
    acc
  )
)

(define-private (calculate-member-risk-tier (member-id uint))
  (let
    (
      (risk-profile (default-to
        {
          risk-tier: RISK_TIER_MEDIUM,
          claims-frequency: u0,
          total-claims-amount: u0,
          membership-duration: u0,
          premium-multiplier: BASE_PREMIUM_MULTIPLIER,
          last-risk-assessment: u0
        }
        (map-get? member-risk-profile { member-id: member-id })
      ))
      (member-data (map-get? members { member-id: member-id }))
    )
    (match member-data
      member (let
        (
          (membership-blocks (- stacks-block-height (get join-block member)))
          (claims-ratio (if (> membership-blocks u0)
            (/ (* (get claims-frequency risk-profile) u1000) membership-blocks)
            u0
          ))
          (amount-ratio (if (> (get total-contributed member) u0)
            (/ (* (get total-claims-amount risk-profile) u100) (get total-contributed member))
            u0
          ))
        )
        (if (and (< claims-ratio u50) (< amount-ratio u30))
          RISK_TIER_LOW
          (if (and (< claims-ratio u150) (< amount-ratio u70))
            RISK_TIER_MEDIUM
            RISK_TIER_HIGH
          )
        )
      )
      RISK_TIER_MEDIUM
    )
  )
)

(define-private (calculate-premium-multiplier (risk-tier uint) (pool-health uint))
  (let
    (
      (base-multiplier (if (is-eq risk-tier RISK_TIER_LOW)
        u80
        (if (is-eq risk-tier RISK_TIER_MEDIUM)
          u100
          (if (is-eq risk-tier RISK_TIER_HIGH)
            u130
            u100
          )
        )
      ))
      (health-adjustment (if (< pool-health u30)
        u150
        (if (< pool-health u50)
          u120
          (if (< pool-health u80)
            u100
            u90
          )
        )
      ))
    )
    (/ (* base-multiplier health-adjustment) u100)
  )
)

(define-private (update-member-risk-profile (member-id uint) (claim-amount uint))
  (let
    (
      (current-profile (default-to
        {
          risk-tier: RISK_TIER_MEDIUM,
          claims-frequency: u0,
          total-claims-amount: u0,
          membership-duration: u0,
          premium-multiplier: BASE_PREMIUM_MULTIPLIER,
          last-risk-assessment: u0
        }
        (map-get? member-risk-profile { member-id: member-id })
      ))
      (new-tier (calculate-member-risk-tier member-id))
      (pool-health (calculate-pool-health))
    )
    (map-set member-risk-profile
      { member-id: member-id }
      (merge current-profile {
        risk-tier: new-tier,
        claims-frequency: (+ (get claims-frequency current-profile) u1),
        total-claims-amount: (+ (get total-claims-amount current-profile) claim-amount),
        premium-multiplier: (calculate-premium-multiplier new-tier pool-health),
        last-risk-assessment: stacks-block-height
      })
    )
  )
)

(define-private (update-coverage-risk-metrics (coverage-type uint) (claim-amount uint))
  (let
    (
      (current-period (/ stacks-block-height PREMIUM_ADJUSTMENT_PERIOD))
      (current-metrics (default-to
        {
          claims-count: u0,
          total-payout: u0,
          member-count: u0,
          risk-multiplier: u100
        }
        (map-get? coverage-risk-metrics { coverage-type: coverage-type, assessment-period: current-period })
      ))
    )
    (map-set coverage-risk-metrics
      { coverage-type: coverage-type, assessment-period: current-period }
      (merge current-metrics {
        claims-count: (+ (get claims-count current-metrics) u1),
        total-payout: (+ (get total-payout current-metrics) claim-amount),
        risk-multiplier: (calculate-coverage-risk-multiplier 
          (+ (get claims-count current-metrics) u1)
          (+ (get total-payout current-metrics) claim-amount)
          (get member-count current-metrics)
        )
      })
    )
  )
)

(define-private (calculate-coverage-risk-multiplier (claims-count uint) (total-payout uint) (member-count uint))
  (if (and (> member-count u0) (> claims-count u0))
    (let
      (
        (claims-rate (/ (* claims-count u100) member-count))
        (average-claim (/ total-payout claims-count))
      )
      (+ u100 (/ (+ claims-rate (/ average-claim u10000)) u2))
    )
    u100
  )
)

(define-public (initialize)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set coverage-limits { coverage-type: COVERAGE_HEALTH } { max-amount: u50000000 })
    (map-set coverage-limits { coverage-type: COVERAGE_EQUIPMENT } { max-amount: u25000000 })
    (map-set coverage-limits { coverage-type: COVERAGE_LIABILITY } { max-amount: u100000000 })
    (ok true)
  )
)

(define-public (join-dao (coverage-types (list 3 uint)))
  (let
    (
      (member-id (var-get next-member-id))
      (contribution-amount (var-get min-contribution))
    )
    (asserts! (not (is-member tx-sender)) ERR_ALREADY_MEMBER)
    (asserts! (> (len coverage-types) u0) ERR_INVALID_COVERAGE_TYPE)
    (asserts! (>= (stx-get-balance tx-sender) contribution-amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
    
    (map-set members
      { member-id: member-id }
      {
        address: tx-sender,
        total-contributed: contribution-amount,
        coverage-types: coverage-types,
        active: true,
        join-block: stacks-block-height
      }
    )
    
    (map-set member-lookup
      { address: tx-sender }
      { member-id: member-id }
    )
    
    (var-set next-member-id (+ member-id u1))
    (var-set total-pool-balance (+ (var-get total-pool-balance) contribution-amount))
    
    (let
      (
        (reward-fee (/ (* contribution-amount REWARD_PERCENTAGE) u100))
        (current-period (get-current-reward-period))
      )
      (var-set reward-pool-balance (+ (var-get reward-pool-balance) reward-fee))
      (update-period-metrics current-period contribution-amount u0)
      (map-set member-reputation
        { member-id: member-id }
        {
          reputation-score: REPUTATION_SCALE,
          total-votes-cast: u0,
          accurate-votes: u0,
          claims-submitted: u0,
          claims-approved: u0,
          last-activity-block: stacks-block-height
        }
      )
      (map-set member-risk-profile
        { member-id: member-id }
        {
          risk-tier: RISK_TIER_MEDIUM,
          claims-frequency: u0,
          total-claims-amount: u0,
          membership-duration: u0,
          premium-multiplier: BASE_PREMIUM_MULTIPLIER,
          last-risk-assessment: stacks-block-height
        }
      )
    )
    
    (ok member-id)
  )
)

(define-public (contribute (amount uint))
  (let
    (
      (member-id-opt (get-member-id-by-address tx-sender))
    )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-some member-id-opt) ERR_MEMBER_NOT_FOUND)
    (asserts! (>= (stx-get-balance tx-sender) amount) ERR_INSUFFICIENT_FUNDS)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (let
      (
        (member-id (unwrap-panic member-id-opt))
        (current-member (unwrap-panic (map-get? members { member-id: member-id })))
      )
      (map-set members
        { member-id: member-id }
        (merge current-member { total-contributed: (+ (get total-contributed current-member) amount) })
      )
      
      (var-set total-pool-balance (+ (var-get total-pool-balance) amount))
      
      (let
        (
          (reward-fee (/ (* amount REWARD_PERCENTAGE) u100))
          (current-period (get-current-reward-period))
        )
        (var-set reward-pool-balance (+ (var-get reward-pool-balance) reward-fee))
        (update-period-metrics current-period amount u0)
      )
      
      (ok true)
    )
  )
)

(define-public (submit-claim (amount uint) (coverage-type uint) (description (string-ascii 500)))
  (let
    (
      (claim-id (var-get next-claim-id))
      (coverage-limit-opt (map-get? coverage-limits { coverage-type: coverage-type }))
    )
    (asserts! (is-member tx-sender) ERR_MEMBER_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (has-coverage-type tx-sender coverage-type) ERR_INSUFFICIENT_COVERAGE)
    (asserts! (is-some coverage-limit-opt) ERR_INVALID_COVERAGE_TYPE)
    
    (let
      (
        (max-coverage (get max-amount (unwrap-panic coverage-limit-opt)))
      )
      (asserts! (<= amount max-coverage) ERR_INVALID_AMOUNT)
      
      (map-set claims
        { claim-id: claim-id }
        {
          claimant: tx-sender,
          amount: amount,
          coverage-type: coverage-type,
          description: description,
          status: CLAIM_STATUS_PENDING,
          votes-for: u0,
          votes-against: u0,
          created-block: stacks-block-height,
          processed-block: none
        }
      )
      
      (var-set next-claim-id (+ claim-id u1))
      
      (let
        (
          (claimant-member-id (unwrap-panic (get-member-id-by-address tx-sender)))
          (current-reputation (default-to 
            {
              reputation-score: REPUTATION_SCALE,
              total-votes-cast: u0,
              accurate-votes: u0,
              claims-submitted: u0,
              claims-approved: u0,
              last-activity-block: u0
            }
            (map-get? member-reputation { member-id: claimant-member-id })
          ))
        )
        (map-set member-reputation
          { member-id: claimant-member-id }
          (merge current-reputation {
            claims-submitted: (+ (get claims-submitted current-reputation) u1),
            last-activity-block: stacks-block-height
          })
        )
        (update-member-risk-profile claimant-member-id amount)
        (update-coverage-risk-metrics coverage-type amount)
      )
      
      (ok claim-id)
    )
  )
)

(define-public (vote-on-claim (claim-id uint) (approve bool))
  (let
    (
      (claim-opt (map-get? claims { claim-id: claim-id }))
      (existing-vote (map-get? claim-votes { claim-id: claim-id, voter: tx-sender }))
      (voting-power (calculate-voting-power tx-sender))
    )
    (asserts! (is-member tx-sender) ERR_MEMBER_NOT_FOUND)
    (asserts! (is-some claim-opt) ERR_CLAIM_NOT_FOUND)
    (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
    (asserts! (is-voting-active claim-id) ERR_VOTING_ENDED)
    (asserts! (> voting-power u0) ERR_INSUFFICIENT_FUNDS)
    
    (let
      (
        (claim (unwrap-panic claim-opt))
      )
      (asserts! (is-eq (get status claim) CLAIM_STATUS_PENDING) ERR_CLAIM_ALREADY_PROCESSED)
      
      (map-set claim-votes
        { claim-id: claim-id, voter: tx-sender }
        { vote: approve }
      )
      
      (if approve
        (map-set claims
          { claim-id: claim-id }
          (merge claim { votes-for: (+ (get votes-for claim) voting-power) })
        )
        (map-set claims
          { claim-id: claim-id }
          (merge claim { votes-against: (+ (get votes-against claim) voting-power) })
        )
      )
      
      (let
        (
          (voter-member-id (unwrap-panic (get-member-id-by-address tx-sender)))
          (current-period (get-current-reward-period))
        )
        (update-period-metrics current-period u0 u1)
      )
      
      (ok true)
    )
  )
)

(define-public (process-claim (claim-id uint))
  (let
    (
      (claim-opt (map-get? claims { claim-id: claim-id }))
    )
    (asserts! (is-some claim-opt) ERR_CLAIM_NOT_FOUND)
    
    (let
      (
        (claim (unwrap-panic claim-opt))
      )
      (asserts! (is-eq (get status claim) CLAIM_STATUS_PENDING) ERR_CLAIM_ALREADY_PROCESSED)
      (asserts! (not (is-voting-active claim-id)) ERR_VOTING_ENDED)
      
      (let
        (
          (approved (> (get votes-for claim) (get votes-against claim)))
          (claim-amount (get amount claim))
          (claimant (get claimant claim))
        )
        (if approved
          (begin
            (asserts! (>= (var-get total-pool-balance) claim-amount) ERR_INSUFFICIENT_FUNDS)
            (try! (as-contract (stx-transfer? claim-amount tx-sender claimant)))
            (var-set total-pool-balance (- (var-get total-pool-balance) claim-amount))
            (map-set claims
              { claim-id: claim-id }
              (merge claim { 
                status: CLAIM_STATUS_APPROVED,
                processed-block: (some stacks-block-height)
              })
            )
            (let
              (
                (claimant-member-id (unwrap-panic (get-member-id-by-address claimant)))
                (current-reputation (default-to 
                  {
                    reputation-score: REPUTATION_SCALE,
                    total-votes-cast: u0,
                    accurate-votes: u0,
                    claims-submitted: u0,
                    claims-approved: u0,
                    last-activity-block: u0
                  }
                  (map-get? member-reputation { member-id: claimant-member-id })
                ))
              )
              (map-set member-reputation
                { member-id: claimant-member-id }
                (merge current-reputation {
                  claims-approved: (+ (get claims-approved current-reputation) u1),
                  last-activity-block: stacks-block-height
                })
              )
            )
          )
          (map-set claims
            { claim-id: claim-id }
            (merge claim { 
              status: CLAIM_STATUS_REJECTED,
              processed-block: (some stacks-block-height)
            })
          )
        )
        
        (ok approved)
      )
    )
  )
)

(define-read-only (get-pool-balance)
  (var-get total-pool-balance)
)

(define-read-only (get-member-info (member-address principal))
  (get-member-by-address member-address)
)

(define-read-only (get-claim-info (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-coverage-limit (coverage-type uint))
  (map-get? coverage-limits { coverage-type: coverage-type })
)

(define-read-only (get-member-voting-power (member-address principal))
  (calculate-voting-power member-address)
)

(define-read-only (is-member-active (member-address principal))
  (is-member member-address)
)

(define-public (claim-reward (reward-period uint))
  (let
    (
      (member-id-opt (get-member-id-by-address tx-sender))
      (existing-reward (map-get? member-rewards { member-id: (unwrap! member-id-opt ERR_MEMBER_NOT_FOUND), reward-period: reward-period }))
    )
    (asserts! (is-some member-id-opt) ERR_MEMBER_NOT_FOUND)
    (asserts! (< reward-period (get-current-reward-period)) ERR_INVALID_REWARD_PERIOD)
    
    (let
      (
        (member-id (unwrap-panic member-id-opt))
        (reward-data (if (is-some existing-reward)
          (unwrap-panic existing-reward)
          (unwrap! (calculate-member-reward member-id reward-period) ERR_INVALID_REWARD_PERIOD)
        ))
      )
      (asserts! (not (get claimed reward-data)) ERR_REWARD_ALREADY_CLAIMED)
      (asserts! (>= (var-get reward-pool-balance) (get total-reward reward-data)) ERR_INSUFFICIENT_REWARD_BALANCE)
      
      (if (is-none existing-reward)
        (map-set member-rewards
          { member-id: member-id, reward-period: reward-period }
          reward-data
        )
        true
      )
      
      (try! (as-contract (stx-transfer? (get total-reward reward-data) tx-sender tx-sender)))
      (var-set reward-pool-balance (- (var-get reward-pool-balance) (get total-reward reward-data)))
      
      (map-set member-rewards
        { member-id: member-id, reward-period: reward-period }
        (merge reward-data { claimed: true })
      )
      
      (ok (get total-reward reward-data))
    )
  )
)

(define-public (finalize-reward-period (reward-period uint))
  (let
    (
      (current-period (get-current-reward-period))
      (period-data (map-get? period-metrics { reward-period: reward-period }))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (< reward-period current-period) ERR_INVALID_REWARD_PERIOD)
    (asserts! (is-some period-data) ERR_INVALID_REWARD_PERIOD)
    
    (let
      (
        (period-reward-amount (/ (var-get reward-pool-balance) u4))
      )
      (map-set period-metrics
        { reward-period: reward-period }
        (merge (unwrap-panic period-data) { reward-pool-amount: period-reward-amount })
      )
      
      (ok period-reward-amount)
    )
  )
)

(define-read-only (get-member-reputation (member-id uint))
  (map-get? member-reputation { member-id: member-id })
)

(define-read-only (get-member-reward-info (member-id uint) (reward-period uint))
  (map-get? member-rewards { member-id: member-id, reward-period: reward-period })
)

(define-read-only (get-period-metrics (reward-period uint))
  (map-get? period-metrics { reward-period: reward-period })
)

(define-read-only (get-reward-pool-balance)
  (var-get reward-pool-balance)
)

(define-read-only (get-current-period)
  (get-current-reward-period)
)

(define-read-only (calculate-reward-preview (member-id uint) (reward-period uint))
  (calculate-member-reward member-id reward-period)
)

(define-public (adjust-premiums)
  (let
    (
      (current-block stacks-block-height)
      (last-adjustment (var-get last-premium-adjustment))
      (pool-health (calculate-pool-health))
      (current-period (/ current-block PREMIUM_ADJUSTMENT_PERIOD))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= (- current-block last-adjustment) PREMIUM_ADJUSTMENT_PERIOD) ERR_ADJUSTMENT_TOO_FREQUENT)
    
    (let
      (
        (member-count (- (var-get next-member-id) u1))
        (total-claims (get-active-claims-total))
        (adjustment-factor (calculate-adjustment-factor pool-health total-claims member-count))
        (new-min-contribution (/ (* (var-get min-contribution) adjustment-factor) u100))
      )
      (var-set min-contribution new-min-contribution)
      (var-set last-premium-adjustment current-block)
      (var-set pool-health-score pool-health)
      
      (map-set premium-history
        { adjustment-period: current-period }
        {
          base-premium: new-min-contribution,
          pool-health: pool-health,
          total-claims: total-claims,
          total-members: member-count,
          adjustment-factor: adjustment-factor,
          adjustment-block: current-block
        }
      )
      
      (ok new-min-contribution)
    )
  )
)

(define-public (get-member-premium (member-address principal))
  (let
    (
      (member-id-opt (get-member-id-by-address member-address))
      (base-premium (var-get min-contribution))
    )
    (match member-id-opt
      member-id (let
        (
          (risk-profile (map-get? member-risk-profile { member-id: member-id }))
        )
        (match risk-profile
          profile (ok (/ (* base-premium (get premium-multiplier profile)) u100))
          (ok base-premium)
        )
      )
      (err ERR_MEMBER_NOT_FOUND)
    )
  )
)

(define-public (update-member-risk-assessment (member-address principal))
  (let
    (
      (member-id-opt (get-member-id-by-address member-address))
    )
    (asserts! (is-some member-id-opt) ERR_MEMBER_NOT_FOUND)
    
    (let
      (
        (member-id (unwrap-panic member-id-opt))
        (new-tier (calculate-member-risk-tier member-id))
        (pool-health (calculate-pool-health))
        (new-multiplier (calculate-premium-multiplier new-tier pool-health))
        (current-profile (default-to
          {
            risk-tier: RISK_TIER_MEDIUM,
            claims-frequency: u0,
            total-claims-amount: u0,
            membership-duration: u0,
            premium-multiplier: BASE_PREMIUM_MULTIPLIER,
            last-risk-assessment: u0
          }
          (map-get? member-risk-profile { member-id: member-id })
        ))
      )
      (map-set member-risk-profile
        { member-id: member-id }
        (merge current-profile {
          risk-tier: new-tier,
          premium-multiplier: new-multiplier,
          last-risk-assessment: stacks-block-height
        })
      )
      
      (ok new-tier)
    )
  )
)

(define-private (calculate-adjustment-factor (pool-health uint) (total-claims uint) (member-count uint))
  (let
    (
      (health-factor (if (< pool-health u30)
        u150
        (if (< pool-health u50)
          u125
          (if (< pool-health u70)
            u110
            (if (< pool-health u90)
              u100
              u95
            )
          )
        )
      ))
      (claims-factor (if (and (> member-count u0) (> total-claims u0))
        (let
          (
            (claims-per-member (/ total-claims member-count))
            (avg-contribution (/ (var-get total-pool-balance) member-count))
          )
          (if (> claims-per-member (/ avg-contribution u2))
            u120
            u100
          )
        )
        u100
      ))
    )
    (/ (+ health-factor claims-factor) u2)
  )
)

(define-read-only (get-member-risk-profile (member-id uint))
  (map-get? member-risk-profile { member-id: member-id })
)

(define-read-only (get-premium-history (adjustment-period uint))
  (map-get? premium-history { adjustment-period: adjustment-period })
)

(define-read-only (get-coverage-risk-metrics (coverage-type uint) (assessment-period uint))
  (map-get? coverage-risk-metrics { coverage-type: coverage-type, assessment-period: assessment-period })
)

(define-read-only (get-pool-health-score)
  (calculate-pool-health)
)

(define-read-only (get-current-adjustment-period)
  (/ stacks-block-height PREMIUM_ADJUSTMENT_PERIOD)
)

(define-read-only (can-adjust-premiums)
  (>= (- stacks-block-height (var-get last-premium-adjustment)) PREMIUM_ADJUSTMENT_PERIOD)
)



