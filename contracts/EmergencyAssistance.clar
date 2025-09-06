;; Emergency Assistance Network for GigSure
;; Provides immediate aid for members facing urgent situations

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-MEMBER-NOT-FOUND (err u201))
(define-constant ERR-INSUFFICIENT-EMERGENCY-FUNDS (err u202))
(define-constant ERR-EMERGENCY-REQUEST-NOT-FOUND (err u203))
(define-constant ERR-ALREADY-RESPONDED (err u204))
(define-constant ERR-REQUEST-EXPIRED (err u205))
(define-constant ERR-INVALID-EMERGENCY-LEVEL (err u206))
(define-constant ERR-DAILY-LIMIT_EXCEEDED (err u207))
(define-constant ERR-REPAYMENT-OVERDUE (err u208))
(define-constant ERR-ALREADY_HELPED (err u209))

(define-constant EMERGENCY_LEVEL_LOW u1)
(define-constant EMERGENCY_LEVEL_MEDIUM u2)
(define-constant EMERGENCY_LEVEL_HIGH u3)
(define-constant EMERGENCY_LEVEL_CRITICAL u4)

(define-constant REQUEST_STATUS_PENDING u0)
(define-constant REQUEST_STATUS_FUNDED u1)
(define-constant REQUEST_STATUS_EXPIRED u2)

(define-data-var emergency-pool-balance uint u0)
(define-data-var next-emergency-request-id uint u1)
(define-data-var emergency-fund-percentage uint u3) ;; 3% of contributions go to emergency fund
(define-data-var max-emergency-loan-ratio uint u20) ;; Max 20% of pool per loan

;; Emergency assistance requests
(define-map emergency-requests
  { request-id: uint }
  {
    requester: principal,
    emergency-level: uint,
    amount-needed: uint,
    description: (string-ascii 300),
    category: (string-ascii 50), ;; "medical", "equipment", "income-loss", "accident"
    urgency-hours: uint,
    created-at: uint,
    expires-at: uint,
    status: uint,
    amount-funded: uint,
    helpers-count: uint,
    loan-amount: uint,
    repayment-due: (optional uint)
  }
)

;; Emergency assistance responses from community members
(define-map emergency-responses
  { request-id: uint, helper: principal }
  {
    response-type: (string-ascii 20), ;; "funding", "resource", "service"
    contribution-amount: uint,
    message: (string-ascii 200),
    responded-at: uint,
    verified: bool
  }
)

;; Member emergency profile and history
(define-map member-emergency-profile
  { member: principal }
  {
    emergency-requests-count: uint,
    total-emergency-received: uint,
    total-emergency-given: uint,
    emergency-reputation: uint,
    last-emergency-request: uint,
    outstanding-loans: uint,
    help-response-rate: uint,
    emergency-tier: uint
  }
)

;; Daily emergency limits per member
(define-map daily-emergency-limits
  { member: principal, day: uint }
  { amount-requested: uint, requests-count: uint }
)

;; Emergency loan repayment tracking
(define-map emergency-loans
  { loan-id: uint }
  {
    borrower: principal,
    original-amount: uint,
    remaining-balance: uint,
    interest-rate: uint,
    repayment-schedule: uint, ;; blocks between payments
    next-payment-due: uint,
    payments-made: uint,
    is-active: bool
  }
)

;; Community emergency pool contributions
(define-map emergency-fund-contributors
  { contributor: principal }
  { total-contributed: uint, contribution-count: uint, last-contribution: uint }
)

;; Fund the emergency pool (called from main GigSure contract)
(define-public (fund-emergency-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INSUFFICIENT-EMERGENCY-FUNDS)
    (var-set emergency-pool-balance (+ (var-get emergency-pool-balance) amount))
    (ok true)
  )
)

;; Submit an emergency assistance request
(define-public (submit-emergency-request
  (emergency-level uint)
  (amount-needed uint)
  (description (string-ascii 300))
  (category (string-ascii 50))
  (urgency-hours uint))
  (let (
    (request-id (var-get next-emergency-request-id))
    (requester tx-sender)
    (current-day (/ stacks-block-height u144))
    (member-profile (default-to
      {
        emergency-requests-count: u0,
        total-emergency-received: u0,
        total-emergency-given: u0,
        emergency-reputation: u100,
        last-emergency-request: u0,
        outstanding-loans: u0,
        help-response-rate: u0,
        emergency-tier: u1
      }
      (map-get? member-emergency-profile { member: requester })))
    (daily-limits (default-to
      { amount-requested: u0, requests-count: u0 }
      (map-get? daily-emergency-limits { member: requester, day: current-day })))
  )
    ;; Validate emergency request
    (asserts! (>= emergency-level EMERGENCY_LEVEL_LOW) ERR-INVALID-EMERGENCY-LEVEL)
    (asserts! (<= emergency-level EMERGENCY_LEVEL_CRITICAL) ERR-INVALID-EMERGENCY-LEVEL)
    (asserts! (> amount-needed u0) ERR-INSUFFICIENT-EMERGENCY-FUNDS)
    (asserts! (< (get requests-count daily-limits) u3) ERR-DAILY-LIMIT_EXCEEDED) ;; Max 3 requests per day
    (asserts! (> urgency-hours u0) ERR-REQUEST-EXPIRED)
    (asserts! (<= urgency-hours u72) ERR-REQUEST-EXPIRED) ;; Max 72 hours urgency
    
    ;; Check if member has overdue loans
    (asserts! (is-eq (get outstanding-loans member-profile) u0) ERR-REPAYMENT-OVERDUE)
    
    ;; Calculate expiry time
    (let (
      (expires-at (+ stacks-block-height (* urgency-hours u6))) ;; Approx 6 blocks per hour
    )
      ;; Create emergency request
      (map-set emergency-requests
        { request-id: request-id }
        {
          requester: requester,
          emergency-level: emergency-level,
          amount-needed: amount-needed,
          description: description,
          category: category,
          urgency-hours: urgency-hours,
          created-at: stacks-block-height,
          expires-at: expires-at,
          status: REQUEST_STATUS_PENDING,
          amount-funded: u0,
          helpers-count: u0,
          loan-amount: u0,
          repayment-due: none
        }
      )
      
      ;; Update member profile
      (map-set member-emergency-profile
        { member: requester }
        (merge member-profile {
          emergency-requests-count: (+ (get emergency-requests-count member-profile) u1),
          last-emergency-request: stacks-block-height
        })
      )
      
      ;; Update daily limits
      (map-set daily-emergency-limits
        { member: requester, day: current-day }
        {
          amount-requested: (+ (get amount-requested daily-limits) amount-needed),
          requests-count: (+ (get requests-count daily-limits) u1)
        }
      )
      
      (var-set next-emergency-request-id (+ request-id u1))
      (ok request-id)
    )
  )
)

;; Provide emergency assistance to a request
(define-public (provide-emergency-assistance
  (request-id uint)
  (response-type (string-ascii 20))
  (contribution-amount uint)
  (message (string-ascii 200)))
  (let (
    (request-data (unwrap! (map-get? emergency-requests { request-id: request-id }) ERR-EMERGENCY-REQUEST-NOT-FOUND))
    (helper tx-sender)
    (helper-profile (default-to
      {
        emergency-requests-count: u0,
        total-emergency-received: u0,
        total-emergency-given: u0,
        emergency-reputation: u100,
        last-emergency-request: u0,
        outstanding-loans: u0,
        help-response-rate: u0,
        emergency-tier: u1
      }
      (map-get? member-emergency-profile { member: helper })))
  )
    ;; Validate assistance
    (asserts! (is-eq (get status request-data) REQUEST_STATUS_PENDING) ERR-REQUEST-EXPIRED)
    (asserts! (< stacks-block-height (get expires-at request-data)) ERR-REQUEST-EXPIRED)
    (asserts! (is-none (map-get? emergency-responses { request-id: request-id, helper: helper })) ERR-ALREADY-RESPONDED)
    (asserts! (not (is-eq helper (get requester request-data))) ERR-NOT-AUTHORIZED)
    
    ;; Record the response
    (map-set emergency-responses
      { request-id: request-id, helper: helper }
      {
        response-type: response-type,
        contribution-amount: contribution-amount,
        message: message,
        responded-at: stacks-block-height,
        verified: false
      }
    )
    
    ;; Update request with new funding
    (let (
      (new-amount-funded (+ (get amount-funded request-data) contribution-amount))
      (new-helpers-count (+ (get helpers-count request-data) u1))
      (is-fully-funded (>= new-amount-funded (get amount-needed request-data)))
    )
      (map-set emergency-requests
        { request-id: request-id }
        (merge request-data {
          amount-funded: new-amount-funded,
          helpers-count: new-helpers-count,
          status: (if is-fully-funded REQUEST_STATUS_FUNDED REQUEST_STATUS_PENDING)
        })
      )
      
      ;; Update helper profile
      (map-set member-emergency-profile
        { member: helper }
        (merge helper-profile {
          total-emergency-given: (+ (get total-emergency-given helper-profile) contribution-amount),
          help-response-rate: (calculate-help-response-rate helper),
          emergency-reputation: (+ (get emergency-reputation helper-profile) u5)
        })
      )
      
      (ok is-fully-funded)
    )
  )
)

;; Provide emergency loan from pool for critical situations
(define-public (provide-emergency-loan (request-id uint))
  (let (
    (request-data (unwrap! (map-get? emergency-requests { request-id: request-id }) ERR-EMERGENCY-REQUEST-NOT-FOUND))
    (pool-balance (var-get emergency-pool-balance))
    (max-loan-amount (/ (* pool-balance (var-get max-emergency-loan-ratio)) u100))
    (loan-amount (if (< (get amount-needed request-data) max-loan-amount) (get amount-needed request-data) max-loan-amount))
  )
    ;; Only critical emergencies get instant loans
    (asserts! (is-eq (get emergency-level request-data) EMERGENCY_LEVEL_CRITICAL) ERR-INVALID-EMERGENCY-LEVEL)
    (asserts! (is-eq (get status request-data) REQUEST_STATUS_PENDING) ERR-REQUEST-EXPIRED)
    (asserts! (>= pool-balance loan-amount) ERR-INSUFFICIENT-EMERGENCY-FUNDS)
    (asserts! (< stacks-block-height (get expires-at request-data)) ERR-REQUEST-EXPIRED)
    
    ;; Transfer emergency loan
    (try! (as-contract (stx-transfer? loan-amount tx-sender (get requester request-data))))
    
    ;; Update emergency pool balance
    (var-set emergency-pool-balance (- pool-balance loan-amount))
    
    ;; Update request status
    (map-set emergency-requests
      { request-id: request-id }
      (merge request-data {
        status: REQUEST_STATUS_FUNDED,
        loan-amount: loan-amount,
        repayment-due: (some (+ stacks-block-height u4320)) ;; 30 days to repay
      })
    )
    
    ;; Update borrower profile
    (let (
      (borrower-profile (unwrap! (map-get? member-emergency-profile { member: (get requester request-data) }) ERR-MEMBER-NOT-FOUND))
    )
      (map-set member-emergency-profile
        { member: (get requester request-data) }
        (merge borrower-profile {
          total-emergency-received: (+ (get total-emergency-received borrower-profile) loan-amount),
          outstanding-loans: (+ (get outstanding-loans borrower-profile) u1)
        })
      )
    )
    
    (ok loan-amount)
  )
)

;; Calculate help response rate for a member
(define-private (calculate-help-response-rate (member principal))
  (let (
    ;; Simplified calculation - in full implementation would track response history
    (profile (unwrap! (map-get? member-emergency-profile { member: member }) u50))
    (new-rate (+ (get help-response-rate profile) u10))
  )
    (if (> new-rate u100) u100 new-rate)
  )
)

;; Mark emergency assistance as verified
(define-public (verify-emergency-assistance (request-id uint) (helper principal))
  (let (
    (request-data (unwrap! (map-get? emergency-requests { request-id: request-id }) ERR-EMERGENCY-REQUEST-NOT-FOUND))
    (response-data (unwrap! (map-get? emergency-responses { request-id: request-id, helper: helper }) ERR-MEMBER-NOT-FOUND))
  )
    ;; Only the requester can verify assistance received
    (asserts! (is-eq tx-sender (get requester request-data)) ERR-NOT-AUTHORIZED)
    
    ;; Mark response as verified
    (map-set emergency-responses
      { request-id: request-id, helper: helper }
      (merge response-data { verified: true })
    )
    
    ;; Update helper's reputation
    (let (
      (helper-profile (unwrap! (map-get? member-emergency-profile { member: helper }) ERR-MEMBER-NOT-FOUND))
    )
      (map-set member-emergency-profile
        { member: helper }
        (merge helper-profile {
          emergency-reputation: (+ (get emergency-reputation helper-profile) u10)
        })
      )
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-emergency-request (request-id uint))
  (map-get? emergency-requests { request-id: request-id })
)

(define-read-only (get-emergency-response (request-id uint) (helper principal))
  (map-get? emergency-responses { request-id: request-id, helper: helper })
)

(define-read-only (get-member-emergency-profile (member principal))
  (map-get? member-emergency-profile { member: member })
)

(define-read-only (get-emergency-pool-balance)
  (var-get emergency-pool-balance)
)

(define-read-only (is-emergency-request-active (request-id uint))
  (match (map-get? emergency-requests { request-id: request-id })
    request-data
      (and
        (is-eq (get status request-data) REQUEST_STATUS_PENDING)
        (< stacks-block-height (get expires-at request-data))
      )
    false
  )
)

(define-read-only (calculate-emergency-eligibility (member principal))
  (let (
    (profile (default-to
      {
        emergency-requests-count: u0,
        total-emergency-received: u0,
        total-emergency-given: u0,
        emergency-reputation: u100,
        last-emergency-request: u0,
        outstanding-loans: u0,
        help-response-rate: u0,
        emergency-tier: u1
      }
      (map-get? member-emergency-profile { member: member })))
  )
    {
      can-request-emergency: (is-eq (get outstanding-loans profile) u0),
      emergency-reputation: (get emergency-reputation profile),
      max-emergency-amount: (* (get emergency-tier profile) u5000000), ;; 5 STX per tier
      help-response-rate: (get help-response-rate profile)
    }
  )
)

(define-read-only (get-active-emergency-requests-count)
  (var-get next-emergency-request-id)
)

;; Calculate suggested emergency response based on request urgency and member capacity
(define-read-only (calculate-suggested-response (request-id uint) (potential-helper principal))
  (match (map-get? emergency-requests { request-id: request-id })
    request-data
      (let (
        (helper-profile (map-get? member-emergency-profile { member: potential-helper }))
        (urgency-multiplier (if (is-eq (get emergency-level request-data) EMERGENCY_LEVEL_CRITICAL)
          u200
          (if (is-eq (get emergency-level request-data) EMERGENCY_LEVEL_HIGH)
            u150
            u100)))
        (base-suggestion (/ (get amount-needed request-data) u10))
      )
        (match helper-profile
          profile (let (
            (calculated-amount (/ (* base-suggestion urgency-multiplier) u100))
            (max-amount u1000000)
          ) (some {
            suggested-amount: (if (< calculated-amount max-amount) calculated-amount max-amount),
            reputation-impact: (+ u5 (/ urgency-multiplier u50)),
            time-remaining-hours: (/ (- (get expires-at request-data) stacks-block-height) u6)
          }))
          (some {
            suggested-amount: (if (< base-suggestion u500000) base-suggestion u500000),
            reputation-impact: u5,
            time-remaining-hours: (/ (- (get expires-at request-data) stacks-block-height) u6)
          })
        )
      )
    none
  )
)
