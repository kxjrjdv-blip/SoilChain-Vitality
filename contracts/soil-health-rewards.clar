;; soil-health-rewards
;; Smart contract for token incentives, soil testing participation rewards, conservation practices bonuses, and organic matter improvement recognition

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_USER_NOT_FOUND (err u103))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u104))
(define-constant ERR_INVALID_PARAMETERS (err u105))
(define-constant ERR_REWARD_EXPIRED (err u106))
(define-constant ERR_INSUFFICIENT_SCORE (err u107))
(define-constant ERR_POOL_DEPLETED (err u108))

;; Token and reward constants
(define-constant TOKEN_DECIMALS u6) ;; 6 decimal places
(define-constant TOTAL_SUPPLY u100000000000000) ;; 100M tokens with 6 decimals
(define-constant REWARD_POOL_ALLOCATION u30000000000000) ;; 30M tokens for rewards

;; Base reward amounts (scaled by TOKEN_DECIMALS)
(define-constant SOIL_TEST_BASE_REWARD u50000000) ;; 50 tokens
(define-constant PRACTICE_BASE_REWARD u100000000) ;; 100 tokens
(define-constant IMPROVEMENT_BASE_REWARD u200000000) ;; 200 tokens
(define-constant VERIFICATION_REWARD u25000000) ;; 25 tokens for verifiers

;; Multipliers and thresholds
(define-constant ORGANIC_MATTER_THRESHOLD u200) ;; 2% increase minimum
(define-constant EXCELLENT_HEALTH_THRESHOLD u85) ;; 85% soil health score
(define-constant CONTINUOUS_PRACTICE_BONUS u150) ;; 1.5x multiplier for 3+ years
(define-constant COMMUNITY_LEADER_THRESHOLD u10) ;; 10 successful verifications
(define-constant REWARD_DECAY_PERIOD u52560) ;; 1 year in blocks (365 days)

;; Reward multipliers (scaled by 100)
(define-constant EXCELLENT_MULTIPLIER u200) ;; 2x for excellent scores
(define-constant CONTINUOUS_MULTIPLIER u150) ;; 1.5x for continuous practices
(define-constant LEADER_MULTIPLIER u120) ;; 1.2x for community leaders
(define-constant EARLY_ADOPTER_MULTIPLIER u130) ;; 1.3x for early participants
(define-constant COMPREHENSIVE_MULTIPLIER u250) ;; 2.5x for multiple practices

;; data maps and vars
(define-map token-balances
  principal
  uint
)

(define-map user-profiles
  principal
  {
    total-earned: uint,
    total-claimed: uint,
    tests-completed: uint,
    practices-verified: uint,
    improvements-achieved: uint,
    verifications-performed: uint,
    registration-date: uint,
    reputation-score: uint, ;; 0-100 scale
    community-status: (string-ascii 20), ;; "newcomer", "contributor", "leader", "champion"
    last-activity: uint,
    achievements: (list 20 (string-ascii 50))
  }
)

(define-map reward-claims
  {user: principal, reward-id: uint}
  {
    reward-type: (string-ascii 30), ;; "soil_test", "practice_verification", "improvement", "leadership"
    amount: uint,
    multiplier: uint, ;; scaled by 100
    reference-id: uint, ;; links to specific test/practice/improvement
    claimed-date: uint,
    claim-period: uint, ;; block height when reward becomes available
    expires-at: uint,
    status: (string-ascii 20), ;; "pending", "claimed", "expired"
    evidence-hash: (optional (string-ascii 64))
  }
)

(define-map soil-test-rewards
  uint ;; reward-id
  {
    participant: principal,
    sample-id: uint, ;; reference to soil sample
    health-score: uint,
    test-type: (string-ascii 50), ;; "microbiome", "chemical", "physical", "comprehensive"
    reward-amount: uint,
    bonus-multiplier: uint,
    created-date: uint,
    claimed: bool,
    lab-verified: bool
  }
)

(define-map practice-rewards
  uint ;; reward-id
  {
    practitioner: principal,
    practice-type: (string-ascii 30), ;; "cover_crop", "no_till", "composting", "erosion_control"
    area-covered: uint, ;; hectares scaled by 100
    duration-months: uint,
    effectiveness-score: uint, ;; 0-100
    reward-amount: uint,
    continuous-bonus: bool,
    created-date: uint,
    verified-by: principal,
    claimed: bool
  }
)

(define-map improvement-rewards
  uint ;; reward-id
  {
    improver: principal,
    improvement-type: (string-ascii 50), ;; "organic_matter", "ph_balance", "biodiversity", "carbon_sequestration"
    baseline-measurement: uint,
    improved-measurement: uint,
    improvement-percentage: uint,
    reward-amount: uint,
    verification-date: uint,
    measurement-period: uint, ;; months
    created-date: uint,
    claimed: bool
  }
)

(define-map seasonal-campaigns
  uint ;; campaign-id
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    reward-pool: uint,
    reward-per-participant: uint,
    start-block: uint,
    end-block: uint,
    target-participants: uint,
    current-participants: uint,
    campaign-type: (string-ascii 30), ;; "spring_testing", "cover_crop_challenge", "carbon_quest"
    active: bool,
    bonus-multiplier: uint
  }
)

(define-map leaderboard-rankings
  {period: uint, rank: uint} ;; period in months since contract start
  {
    user: principal,
    total-points: uint,
    category: (string-ascii 30), ;; "soil_health", "conservation", "verification", "overall"
    achievements: uint,
    reward-earned: uint
  }
)

;; Global state variables
(define-data-var next-reward-id uint u1)
(define-data-var next-campaign-id uint u1)
(define-data-var total-distributed uint u0)
(define-data-var reward-pool-remaining uint REWARD_POOL_ALLOCATION)
(define-data-var contract-active bool true)
(define-data-var current-season uint u1)

;; Administrative settings
(define-data-var reward-rate-multiplier uint u100) ;; Global multiplier for all rewards
(define-data-var min-claim-amount uint u1000000) ;; Minimum 1 token to claim
(define-data-var max-monthly-rewards-per-user uint u1000000000) ;; 1000 tokens max per user per month

;; private functions
(define-private (distribute-tokens (recipient principal) (amount uint))
  (let (
    (current-balance (default-to u0 (map-get? token-balances recipient)))
  )
    (asserts! (>= (var-get reward-pool-remaining) amount) ERR_POOL_DEPLETED)
    (map-set token-balances recipient (+ current-balance amount))
    (var-set reward-pool-remaining (- (var-get reward-pool-remaining) amount))
    (var-set total-distributed (+ (var-get total-distributed) amount))
    (ok true)
  )
)

(define-private (calculate-test-reward (health-score uint) (test-type (string-ascii 50)))
  (let (
    (base-reward SOIL_TEST_BASE_REWARD)
    (type-multiplier (if (is-eq test-type "comprehensive")
      u200 ;; 2x for comprehensive tests
      (if (is-eq test-type "microbiome")
        u150 ;; 1.5x for microbiome analysis
        (if (is-eq test-type "chemical")
          u120 ;; 1.2x for chemical analysis
          u100 ;; 1x for basic tests
        )
      )
    ))
    (quality-bonus (if (>= health-score EXCELLENT_HEALTH_THRESHOLD) EXCELLENT_MULTIPLIER u100))
    (global-multiplier (var-get reward-rate-multiplier))
  )
    (/ (* (* (* base-reward type-multiplier) quality-bonus) global-multiplier) u1000000)
  )
)

(define-private (calculate-practice-reward (practice-type (string-ascii 30)) (area uint) (effectiveness uint) (continuous bool))
  (let (
    (base-reward PRACTICE_BASE_REWARD)
    (area-multiplier (+ u100 (if (< (/ area u10) u200) (/ area u10) u200))) ;; Up to 3x for large areas
    (effectiveness-bonus (+ u50 (/ effectiveness u2))) ;; 50-100% bonus based on effectiveness
    (continuity-bonus (if continuous CONTINUOUS_MULTIPLIER u100))
    (global-multiplier (var-get reward-rate-multiplier))
  )
    (/ (* (* (* (* base-reward area-multiplier) effectiveness-bonus) continuity-bonus) global-multiplier) u100000000)
  )
)

(define-private (calculate-improvement-reward (improvement-percentage uint) (improvement-type (string-ascii 50)))
  (let (
    (base-reward IMPROVEMENT_BASE_REWARD)
    (improvement-multiplier (+ u100 (* improvement-percentage u5))) ;; 5% bonus per 1% improvement
    (type-bonus (if (is-eq improvement-type "carbon_sequestration")
      u150
      (if (is-eq improvement-type "biodiversity")
        u130
        (if (is-eq improvement-type "organic_matter")
          u120
          u100
        )
      )
    ))
    (global-multiplier (var-get reward-rate-multiplier))
  )
    (/ (* (* (* base-reward improvement-multiplier) type-bonus) global-multiplier) u1000000)
  )
)

(define-private (update-user-profile (user principal) (reward-type (string-ascii 30)) (amount uint))
  (let (
    (profile (default-to
      {
        total-earned: u0,
        total-claimed: u0,
        tests-completed: u0,
        practices-verified: u0,
        improvements-achieved: u0,
        verifications-performed: u0,
        registration-date: burn-block-height,
        reputation-score: u50,
        community-status: "newcomer",
        last-activity: burn-block-height,
        achievements: (list)
      }
      (map-get? user-profiles user)
    ))
    (updated-profile (merge profile {
      total-earned: (+ (get total-earned profile) amount),
      last-activity: burn-block-height,
      tests-completed: (if (is-eq reward-type "soil_test") 
        (+ (get tests-completed profile) u1)
        (get tests-completed profile)
      ),
      practices-verified: (if (is-eq reward-type "practice_verification")
        (+ (get practices-verified profile) u1)
        (get practices-verified profile)
      ),
      improvements-achieved: (if (is-eq reward-type "improvement")
        (+ (get improvements-achieved profile) u1)
        (get improvements-achieved profile)
      )
    }))
  )
    (map-set user-profiles user updated-profile)
    (ok true)
  )
)

(define-private (get-user-multiplier (user principal))
  (match (map-get? user-profiles user)
    profile
    (let (
      (reputation (get reputation-score profile))
      (status (get community-status profile))
      (early-adopter (< (get registration-date profile) (+ (var-get current-season) u26280))) ;; 6 months early adopter window
    )
      (+ u100
        (if early-adopter u30 u0) ;; 30% bonus for early adopters
        (if (is-eq status "champion")
          u50 ;; 50% bonus for champions
          (if (is-eq status "leader")
            u30 ;; 30% bonus for leaders
            (if (is-eq status "contributor")
              u15 ;; 15% bonus for contributors
              u0
            )
          )
        )
        (/ reputation u5) ;; Up to 20% bonus based on reputation
      )
    )
    u100 ;; Default multiplier for new users
  )
)

;; public functions

;; Initialize user profile
(define-public (register-user)
  (begin
    (asserts! (is-none (map-get? user-profiles tx-sender)) ERR_INVALID_PARAMETERS)
    
    (map-set user-profiles tx-sender
      {
        total-earned: u0,
        total-claimed: u0,
        tests-completed: u0,
        practices-verified: u0,
        improvements-achieved: u0,
        verifications-performed: u0,
        registration-date: burn-block-height,
        reputation-score: u50,
        community-status: "newcomer",
        last-activity: burn-block-height,
        achievements: (list)
      }
    )
    
    ;; Welcome bonus for new users
    (try! (distribute-tokens tx-sender u10000000)) ;; 10 tokens welcome bonus
    
    (ok true)
  )
)

;; Create soil test reward
(define-public (create-soil-test-reward
    (participant principal)
    (sample-id uint)
    (health-score uint)
    (test-type (string-ascii 50))
    (lab-verified bool)
  )
  (let (
    (reward-id (var-get next-reward-id))
    (reward-amount (calculate-test-reward health-score test-type))
    (user-multiplier (get-user-multiplier participant))
    (final-amount (/ (* reward-amount user-multiplier) u100))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (<= health-score u100) ERR_INVALID_PARAMETERS)
    
    (map-set soil-test-rewards reward-id
      {
        participant: participant,
        sample-id: sample-id,
        health-score: health-score,
        test-type: test-type,
        reward-amount: final-amount,
        bonus-multiplier: user-multiplier,
        created-date: burn-block-height,
        claimed: false,
        lab-verified: lab-verified
      }
    )
    
    ;; Auto-distribute if lab verified
    (if lab-verified
      (begin
        (try! (distribute-tokens participant final-amount))
        (try! (update-user-profile participant "soil_test" final-amount))
        (map-set soil-test-rewards reward-id
          (merge (unwrap-panic (map-get? soil-test-rewards reward-id)) {claimed: true})
        )
      )
      true
    )
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

;; Create practice verification reward
(define-public (create-practice-reward
    (practitioner principal)
    (practice-type (string-ascii 30))
    (area-covered uint)
    (duration-months uint)
    (effectiveness-score uint)
    (continuous-bonus bool)
  )
  (let (
    (reward-id (var-get next-reward-id))
    (reward-amount (calculate-practice-reward practice-type area-covered effectiveness-score continuous-bonus))
    (user-multiplier (get-user-multiplier practitioner))
    (final-amount (/ (* reward-amount user-multiplier) u100))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (<= effectiveness-score u100) ERR_INVALID_PARAMETERS)
    (asserts! (> area-covered u0) ERR_INVALID_PARAMETERS)
    
    (map-set practice-rewards reward-id
      {
        practitioner: practitioner,
        practice-type: practice-type,
        area-covered: area-covered,
        duration-months: duration-months,
        effectiveness-score: effectiveness-score,
        reward-amount: final-amount,
        continuous-bonus: continuous-bonus,
        created-date: burn-block-height,
        verified-by: tx-sender,
        claimed: false
      }
    )
    
    (try! (distribute-tokens practitioner final-amount))
    (try! (update-user-profile practitioner "practice_verification" final-amount))
    
    ;; Reward the verifier
    (try! (distribute-tokens tx-sender VERIFICATION_REWARD))
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

;; Create improvement reward
(define-public (create-improvement-reward
    (improver principal)
    (improvement-type (string-ascii 50))
    (baseline-measurement uint)
    (improved-measurement uint)
    (measurement-period uint)
  )
  (let (
    (reward-id (var-get next-reward-id))
    (improvement-percentage (if (> baseline-measurement u0)
      (/ (* (- improved-measurement baseline-measurement) u100) baseline-measurement)
      u0
    ))
    (reward-amount (calculate-improvement-reward improvement-percentage improvement-type))
    (user-multiplier (get-user-multiplier improver))
    (final-amount (/ (* reward-amount user-multiplier) u100))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (> improved-measurement baseline-measurement) ERR_INVALID_PARAMETERS)
    (asserts! (>= improvement-percentage ORGANIC_MATTER_THRESHOLD) ERR_INSUFFICIENT_SCORE)
    
    (map-set improvement-rewards reward-id
      {
        improver: improver,
        improvement-type: improvement-type,
        baseline-measurement: baseline-measurement,
        improved-measurement: improved-measurement,
        improvement-percentage: improvement-percentage,
        reward-amount: final-amount,
        verification-date: burn-block-height,
        measurement-period: measurement-period,
        created-date: burn-block-height,
        claimed: false
      }
    )
    
    (try! (distribute-tokens improver final-amount))
    (try! (update-user-profile improver "improvement" final-amount))
    
    (var-set next-reward-id (+ reward-id u1))
    (ok reward-id)
  )
)

;; Claim pending rewards
(define-public (claim-reward (reward-id uint))
  (let (
    (test-reward (map-get? soil-test-rewards reward-id))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    
    (match test-reward
      reward-data
      (begin
        (asserts! (is-eq (get participant reward-data) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (not (get claimed reward-data)) ERR_REWARD_ALREADY_CLAIMED)
        (asserts! (get lab-verified reward-data) ERR_INSUFFICIENT_SCORE)
        
        (try! (distribute-tokens tx-sender (get reward-amount reward-data)))
        (try! (update-user-profile tx-sender "soil_test" (get reward-amount reward-data)))
        
        (map-set soil-test-rewards reward-id
          (merge reward-data {claimed: true})
        )
        
        (ok (get reward-amount reward-data))
      )
      ERR_USER_NOT_FOUND
    )
  )
)

;; Create seasonal campaign
(define-public (create-campaign
    (name (string-ascii 100))
    (description (string-ascii 500))
    (reward-pool uint)
    (duration-blocks uint)
    (target-participants uint)
    (campaign-type (string-ascii 30))
    (bonus-multiplier uint)
  )
  (let (
    (campaign-id (var-get next-campaign-id))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (>= (var-get reward-pool-remaining) reward-pool) ERR_INSUFFICIENT_BALANCE)
    
    (map-set seasonal-campaigns campaign-id
      {
        name: name,
        description: description,
        reward-pool: reward-pool,
        reward-per-participant: (if (> target-participants u0) (/ reward-pool target-participants) u0),
        start-block: burn-block-height,
        end-block: (+ burn-block-height duration-blocks),
        target-participants: target-participants,
        current-participants: u0,
        campaign-type: campaign-type,
        active: true,
        bonus-multiplier: bonus-multiplier
      }
    )
    
    (var-set reward-pool-remaining (- (var-get reward-pool-remaining) reward-pool))
    (var-set next-campaign-id (+ campaign-id u1))
    
    (ok campaign-id)
  )
)

;; Administrative functions
(define-public (set-reward-multiplier (new-multiplier uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (>= new-multiplier u10) (<= new-multiplier u500)) ERR_INVALID_PARAMETERS)
    (var-set reward-rate-multiplier new-multiplier)
    (ok true)
  )
)

(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set reward-pool-remaining (+ (var-get reward-pool-remaining) amount))
    (ok true)
  )
)

;; Read functions
(define-read-only (get-balance (user principal))
  (default-to u0 (map-get? token-balances user))
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

(define-read-only (get-soil-test-reward (reward-id uint))
  (map-get? soil-test-rewards reward-id)
)

(define-read-only (get-practice-reward (reward-id uint))
  (map-get? practice-rewards reward-id)
)

(define-read-only (get-improvement-reward (reward-id uint))
  (map-get? improvement-rewards reward-id)
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? seasonal-campaigns campaign-id)
)

(define-read-only (get-contract-stats)
  {
    total-distributed: (var-get total-distributed),
    reward-pool-remaining: (var-get reward-pool-remaining),
    next-reward-id: (var-get next-reward-id),
    current-season: (var-get current-season),
    contract-active: (var-get contract-active),
    reward-multiplier: (var-get reward-rate-multiplier)
  }
)

;; Emergency functions
(define-public (emergency-pause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-active false)
    (ok true)
  )
)

(define-public (emergency-resume)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-active true)
    (ok true)
  )
)
