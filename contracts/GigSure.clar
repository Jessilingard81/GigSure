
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

(define-constant COVERAGE_HEALTH u1)
(define-constant COVERAGE_EQUIPMENT u2)
(define-constant COVERAGE_LIABILITY u3)

(define-constant CLAIM_STATUS_PENDING u0)
(define-constant CLAIM_STATUS_APPROVED u1)
(define-constant CLAIM_STATUS_REJECTED u2)

(define-data-var total-pool-balance uint u0)
(define-data-var next-member-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var min-contribution uint u1000000)
(define-data-var voting-period uint u144)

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