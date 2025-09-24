;; soil-microbiome-analysis
;; Smart contract for DNA sequencing and microbial diversity assessment for soil health evaluation

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_SAMPLE (err u101))
(define-constant ERR_SAMPLE_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_DATA (err u104))
(define-constant ERR_INSUFFICIENT_DIVERSITY (err u105))
(define-constant ERR_ANALYSIS_PENDING (err u106))
(define-constant ERR_INVALID_PARAMETERS (err u107))

;; Minimum diversity indices for healthy soil
(define-constant MIN_SHANNON_INDEX u200) ;; Representing 2.00 (scaled by 100)
(define-constant MIN_SPECIES_COUNT u10)
(define-constant MAX_SAMPLE_AGE u8640) ;; 144 blocks per day * 60 days
(define-constant MAX_DNA_SEQUENCE_LENGTH u1000)

;; data maps and vars
(define-map soil-samples
  uint ;; sample-id
  {
    owner: principal,
    location: {latitude: int, longitude: int},
    collection-date: uint,
    lab-id: (string-ascii 50),
    status: (string-ascii 20), ;; "pending", "analyzed", "verified", "rejected"
    metadata: (string-ascii 500),
    verified-by: (optional principal),
    verification-date: (optional uint)
  }
)

(define-map microbial-analysis
  uint ;; sample-id
  {
    dna-sequences: (list 50 (string-ascii 200)),
    species-count: uint,
    shannon-diversity: uint, ;; scaled by 100 for precision (e.g., 250 = 2.50)
    simpson-index: uint, ;; scaled by 100
    microbial-biomass: uint, ;; in micrograms per gram
    dominant-phyla: (list 10 (string-ascii 50)),
    beneficial-microbes: uint, ;; percentage scaled by 100
    pathogen-count: uint,
    ph-level: uint, ;; scaled by 100 (e.g., 650 = 6.50)
    organic-carbon: uint, ;; percentage scaled by 100
    analysis-date: uint,
    analyst: principal
  }
)

(define-map soil-health-scores
  uint ;; sample-id
  {
    overall-score: uint, ;; 0-100 scale
    diversity-score: uint,
    biomass-score: uint,
    pathogen-score: uint,
    ph-score: uint,
    carbon-score: uint,
    calculated-by: principal,
    calculation-date: uint
  }
)

(define-map authorized-labs
  principal
  {
    name: (string-ascii 100),
    certification: (string-ascii 100),
    active: bool,
    authorized-by: principal,
    authorization-date: uint
  }
)

(define-map sample-history
  {sample-id: uint, entry: uint}
  {
    action: (string-ascii 50),
    performer: principal,
    timestamp: uint,
    notes: (optional (string-ascii 200))
  }
)

;; Global counters and state
(define-data-var next-sample-id uint u1)
(define-data-var total-samples uint u0)
(define-data-var total-analyzed uint u0)
(define-data-var contract-active bool true)

;; private functions
(define-private (is-authorized-lab (lab principal))
  (match (map-get? authorized-labs lab)
    lab-data (get active lab-data)
    false
  )
)

(define-private (calculate-diversity-score (shannon uint) (species uint))
  (let (
    (shannon-score (if (>= shannon MIN_SHANNON_INDEX) u40 u0))
    (species-score (if (>= species MIN_SPECIES_COUNT) u30 u0))
    (bonus (if (and (>= shannon u300) (>= species u20)) u10 u0))
  )
    (+ shannon-score species-score bonus)
  )
)

(define-private (calculate-biomass-score (biomass uint))
  (if (>= biomass u500)
    u25
    (if (>= biomass u300)
      u20
      (if (>= biomass u200)
        u15
        (if (>= biomass u100)
          u10
          u0
        )
      )
    )
  )
)

(define-private (calculate-pathogen-score (pathogen-count uint))
  (if (is-eq pathogen-count u0)
    u20
    (if (<= pathogen-count u5)
      u15
      (if (<= pathogen-count u10)
        u10
        (if (<= pathogen-count u20)
          u5
          u0
        )
      )
    )
  )
)

(define-private (calculate-ph-score (ph uint))
  (if (and (>= ph u600) (<= ph u750))
    u15
    (if (and (>= ph u550) (<= ph u800))
      u10
      (if (and (>= ph u500) (<= ph u850))
        u5
        u0
      )
    )
  )
)

(define-private (calculate-carbon-score (carbon uint))
  (if (>= carbon u300)
    u20
    (if (>= carbon u200)
      u15
      (if (>= carbon u150)
        u10
        (if (>= carbon u100)
          u5
          u0
        )
      )
    )
  )
)

(define-private (add-sample-history (sample-id uint) (action (string-ascii 50)) (notes (optional (string-ascii 200))))
  (let (
    (history-count (get-sample-history-count sample-id))
  )
    (map-set sample-history
      {sample-id: sample-id, entry: history-count}
      {
        action: action,
        performer: tx-sender,
        timestamp: burn-block-height,
        notes: notes
      }
    )
    (ok true)
  )
)

(define-private (get-sample-history-count (sample-id uint))
  (let ((count u0))
    count ;; This is a simplified version - would need proper iteration in production
  )
)

;; public functions

;; Register a new soil sample for analysis
(define-public (register-sample
    (location-lat int)
    (location-lon int)
    (lab-id (string-ascii 50))
    (metadata (string-ascii 500))
  )
  (let (
    (sample-id (var-get next-sample-id))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (and (>= location-lat -9000000) (<= location-lat 9000000)) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= location-lon -18000000) (<= location-lon 18000000)) ERR_INVALID_PARAMETERS)
    
    (map-set soil-samples sample-id
      {
        owner: tx-sender,
        location: {latitude: location-lat, longitude: location-lon},
        collection-date: burn-block-height,
        lab-id: lab-id,
        status: "pending",
        metadata: metadata,
        verified-by: none,
        verification-date: none
      }
    )
    
    (var-set next-sample-id (+ sample-id u1))
    (var-set total-samples (+ (var-get total-samples) u1))
    
    (unwrap-panic (add-sample-history sample-id "sample_registered" (some "Sample registered for analysis")))
    
    (ok sample-id)
  )
)

;; Submit microbial analysis results (authorized labs only)
(define-public (submit-analysis
    (sample-id uint)
    (dna-sequences (list 50 (string-ascii 200)))
    (species-count uint)
    (shannon-diversity uint)
    (simpson-index uint)
    (microbial-biomass uint)
    (dominant-phyla (list 10 (string-ascii 50)))
    (beneficial-microbes uint)
    (pathogen-count uint)
    (ph-level uint)
    (organic-carbon uint)
  )
  (let (
    (sample (unwrap! (map-get? soil-samples sample-id) ERR_SAMPLE_NOT_FOUND))
  )
    (asserts! (is-authorized-lab tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status sample) "pending") ERR_INVALID_SAMPLE)
    (asserts! (> species-count u0) ERR_INVALID_DATA)
    (asserts! (> shannon-diversity u0) ERR_INVALID_DATA)
    (asserts! (<= (len dna-sequences) u50) ERR_INVALID_DATA)
    (asserts! (<= beneficial-microbes u10000) ERR_INVALID_DATA) ;; max 100%
    
    ;; Store analysis results
    (map-set microbial-analysis sample-id
      {
        dna-sequences: dna-sequences,
        species-count: species-count,
        shannon-diversity: shannon-diversity,
        simpson-index: simpson-index,
        microbial-biomass: microbial-biomass,
        dominant-phyla: dominant-phyla,
        beneficial-microbes: beneficial-microbes,
        pathogen-count: pathogen-count,
        ph-level: ph-level,
        organic-carbon: organic-carbon,
        analysis-date: burn-block-height,
        analyst: tx-sender
      }
    )
    
    ;; Update sample status
    (map-set soil-samples sample-id
      (merge sample {status: "analyzed"})
    )
    
    ;; Calculate and store health scores
    (let (
      (diversity-score (calculate-diversity-score shannon-diversity species-count))
      (biomass-score (calculate-biomass-score microbial-biomass))
      (pathogen-score (calculate-pathogen-score pathogen-count))
      (ph-score (calculate-ph-score ph-level))
      (carbon-score (calculate-carbon-score organic-carbon))
      (overall-score (+ diversity-score biomass-score pathogen-score ph-score carbon-score))
    )
      (map-set soil-health-scores sample-id
        {
          overall-score: overall-score,
          diversity-score: diversity-score,
          biomass-score: biomass-score,
          pathogen-score: pathogen-score,
          ph-score: ph-score,
          carbon-score: carbon-score,
          calculated-by: tx-sender,
          calculation-date: burn-block-height
        }
      )
    )
    
    (var-set total-analyzed (+ (var-get total-analyzed) u1))
    (unwrap-panic (add-sample-history sample-id "analysis_submitted" (some "Microbial analysis completed")))
    
    (ok true)
  )
)

;; Verify analysis results (contract owner only)
(define-public (verify-analysis (sample-id uint) (approved bool))
  (let (
    (sample (unwrap! (map-get? soil-samples sample-id) ERR_SAMPLE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status sample) "analyzed") ERR_INVALID_SAMPLE)
    
    (map-set soil-samples sample-id
      (merge sample {
        status: (if approved "verified" "rejected"),
        verified-by: (some tx-sender),
        verification-date: (some burn-block-height)
      })
    )
    
    (try! (add-sample-history sample-id 
      (if approved "analysis_verified" "analysis_rejected")
      (if approved (some "Analysis verified and approved") (some "Analysis rejected - quality issues"))
    ))
    
    (ok approved)
  )
)

;; Authorize a laboratory for analysis
(define-public (authorize-lab
    (lab principal)
    (name (string-ascii 100))
    (certification (string-ascii 100))
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? authorized-labs lab)) ERR_ALREADY_EXISTS)
    
    (map-set authorized-labs lab
      {
        name: name,
        certification: certification,
        active: true,
        authorized-by: tx-sender,
        authorization-date: burn-block-height
      }
    )
    
    (ok true)
  )
)

;; Deactivate a laboratory
(define-public (deactivate-lab (lab principal))
  (let (
    (lab-data (unwrap! (map-get? authorized-labs lab) ERR_SAMPLE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set authorized-labs lab
      (merge lab-data {active: false})
    )
    
    (ok true)
  )
)

;; Read functions
(define-read-only (get-sample (sample-id uint))
  (map-get? soil-samples sample-id)
)

(define-read-only (get-analysis (sample-id uint))
  (map-get? microbial-analysis sample-id)
)

(define-read-only (get-health-score (sample-id uint))
  (map-get? soil-health-scores sample-id)
)

(define-read-only (get-lab-info (lab principal))
  (map-get? authorized-labs lab)
)

(define-read-only (get-contract-stats)
  {
    total-samples: (var-get total-samples),
    total-analyzed: (var-get total-analyzed),
    next-sample-id: (var-get next-sample-id),
    contract-active: (var-get contract-active)
  }
)

(define-read-only (is-sample-healthy (sample-id uint))
  (match (map-get? soil-health-scores sample-id)
    score-data (>= (get overall-score score-data) u70)
    false
  )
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
