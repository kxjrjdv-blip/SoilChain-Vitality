;; regenerative-practice-verification
;; Smart contract for validating and tracking sustainable farming practices including cover cropping, no-till farming, and composting initiatives

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_FARM_NOT_FOUND (err u101))
(define-constant ERR_PRACTICE_NOT_FOUND (err u102))
(define-constant ERR_INVALID_DATA (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_PARAMETERS (err u105))
(define-constant ERR_FARM_INACTIVE (err u106))
(define-constant ERR_INSUFFICIENT_EVIDENCE (err u107))
(define-constant ERR_PRACTICE_EXPIRED (err u108))

;; Practice thresholds and requirements
(define-constant MIN_COVER_CROP_COVERAGE u7000) ;; 70% coverage required
(define-constant MIN_COVER_CROP_DURATION u90) ;; 90 days minimum
(define-constant MAX_SOIL_DISTURBANCE u500) ;; 5% max disturbance for no-till
(define-constant MIN_COMPOST_APPLICATION_RATE u200) ;; 2 tons per hectare minimum
(define-constant PRACTICE_VERIFICATION_PERIOD u4320) ;; 30 days for verification
(define-constant MAX_EVIDENCE_FILES u10)

;; Reward multipliers (scaled by 100)
(define-constant COVER_CROP_MULTIPLIER u150) ;; 1.5x
(define-constant NO_TILL_MULTIPLIER u200) ;; 2.0x
(define-constant COMPOSTING_MULTIPLIER u120) ;; 1.2x
(define-constant COMPREHENSIVE_BONUS u300) ;; 3.0x for multiple practices

;; data maps and vars
(define-map registered-farms
  uint ;; farm-id
  {
    owner: principal,
    farm-name: (string-ascii 100),
    location: {latitude: int, longitude: int},
    total-area: uint, ;; hectares scaled by 100
    farm-type: (string-ascii 50), ;; "crop", "livestock", "mixed", "orchard"
    organic-certified: bool,
    registration-date: uint,
    active: bool,
    description: (string-ascii 500),
    authorized-verifiers: (list 5 principal)
  }
)

(define-map cover-crop-practices
  {farm-id: uint, practice-id: uint}
  {
    crop-species: (list 10 (string-ascii 50)),
    planting-date: uint,
    harvest-date: (optional uint),
    area-covered: uint, ;; hectares scaled by 100
    coverage-percentage: uint, ;; scaled by 100
    biomass-production: uint, ;; tons per hectare scaled by 100
    nitrogen-fixation: bool,
    pest-suppression-rating: uint, ;; 1-10 scale scaled by 10
    soil-improvement-score: uint, ;; 1-100 scale
    implemented-by: principal,
    verification-status: (string-ascii 20), ;; "pending", "verified", "rejected"
    verification-date: (optional uint),
    verifier: (optional principal),
    evidence-hashes: (list 10 (string-ascii 64)) ;; IPFS hashes
  }
)

(define-map no-till-practices
  {farm-id: uint, practice-id: uint}
  {
    field-area: uint, ;; hectares scaled by 100
    crop-type: (string-ascii 50),
    planting-method: (string-ascii 100), ;; "direct_seeding", "strip_till", "zone_till"
    soil-disturbance-percentage: uint, ;; scaled by 100
    residue-coverage: uint, ;; percentage scaled by 100
    years-continuous: uint,
    yield-comparison: int, ;; percentage change from conventional, can be negative
    soil-compaction-measurement: uint, ;; PSI scaled by 10
    water-infiltration-rate: uint, ;; mm/hr scaled by 100
    implemented-by: principal,
    start-date: uint,
    verification-status: (string-ascii 20),
    verification-date: (optional uint),
    verifier: (optional principal),
    monitoring-data: (list 5 {date: uint, measurement: uint, type: (string-ascii 20)})
  }
)

(define-map composting-practices
  {farm-id: uint, practice-id: uint}
  {
    compost-type: (string-ascii 50), ;; "farm_waste", "municipal", "vermicompost", "biochar"
    source-materials: (list 10 (string-ascii 50)),
    application-rate: uint, ;; tons per hectare scaled by 100
    application-area: uint, ;; hectares scaled by 100
    application-date: uint,
    composting-duration: uint, ;; days
    temperature-records: (list 20 uint), ;; degrees Celsius
    ph-level: uint, ;; scaled by 100
    nutrient-content: {nitrogen: uint, phosphorus: uint, potassium: uint}, ;; percentages scaled by 100
    pathogen-testing: bool,
    heavy-metal-testing: bool,
    implemented-by: principal,
    verification-status: (string-ascii 20),
    verification-date: (optional uint),
    verifier: (optional principal),
    quality-certificates: (list 5 (string-ascii 64)) ;; IPFS hashes
  }
)

(define-map practice-impact-scores
  {farm-id: uint, practice-type: (string-ascii 20), period: uint}
  {
    soil-health-improvement: uint, ;; 0-100 scale
    carbon-sequestration: uint, ;; tons CO2 equivalent scaled by 100
    biodiversity-enhancement: uint, ;; species count increase
    water-conservation: uint, ;; percentage water saved scaled by 100
    yield-impact: int, ;; percentage change, can be negative
    economic-benefit: uint, ;; USD saved/earned scaled by 100
    environmental-score: uint, ;; composite score 0-100
    calculated-by: principal,
    calculation-date: uint,
    data-quality: (string-ascii 20)
  }
)

(define-map authorized-verifiers
  principal
  {
    name: (string-ascii 100),
    certification: (string-ascii 100),
    specializations: (list 5 (string-ascii 50)),
    verification-count: uint,
    success-rate: uint, ;; percentage scaled by 100
    active: bool,
    authorized-by: principal,
    authorization-date: uint
  }
)

(define-map farm-certifications
  {farm-id: uint, cert-id: uint}
  {
    certification-type: (string-ascii 50), ;; "organic", "biodynamic", "regenerative", "carbon_neutral"
    issuing-body: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    certificate-hash: (string-ascii 64), ;; IPFS hash
    verification-status: bool,
    annual-audit-required: bool,
    last-audit-date: (optional uint)
  }
)

;; Global state variables
(define-data-var next-farm-id uint u1)
(define-data-var total-farms uint u0)
(define-data-var total-practices uint u0)
(define-data-var contract-active bool true)

;; Practice counters per farm
(define-data-var farm-practice-counters (list 1000 {farm-id: uint, cover-crop: uint, no-till: uint, compost: uint}) (list))

;; private functions
(define-private (is-authorized-verifier (verifier principal))
  (match (map-get? authorized-verifiers verifier)
    verifier-data (get active verifier-data)
    false
  )
)

(define-private (is-farm-verifier (farm-id uint) (verifier principal))
  (match (map-get? registered-farms farm-id)
    farm-data (is-some (index-of (get authorized-verifiers farm-data) verifier))
    false
  )
)

(define-private (calculate-practice-score (practice-type (string-ascii 20)) (area uint) (quality-score uint))
  (let (
    (base-score (* area quality-score))
    (multiplier (if (is-eq practice-type "cover-crop")
      COVER_CROP_MULTIPLIER
      (if (is-eq practice-type "no-till")
        NO_TILL_MULTIPLIER
        (if (is-eq practice-type "composting")
          COMPOSTING_MULTIPLIER
          u100
        )
      )
    ))
  )
    (/ (* base-score multiplier) u10000)
  )
)

(define-private (validate-cover-crop-data (coverage uint) (duration uint))
  (and
    (>= coverage MIN_COVER_CROP_COVERAGE)
    (>= duration MIN_COVER_CROP_DURATION)
  )
)

(define-private (validate-no-till-data (disturbance uint) (residue-coverage uint))
  (and
    (<= disturbance MAX_SOIL_DISTURBANCE)
    (>= residue-coverage u3000) ;; 30% minimum residue coverage
  )
)

(define-private (validate-compost-data (application-rate uint) (ph-level uint))
  (and
    (>= application-rate MIN_COMPOST_APPLICATION_RATE)
    (and (>= ph-level u600) (<= ph-level u800)) ;; pH 6.0-8.0
  )
)

(define-private (get-next-practice-id (farm-id uint) (practice-type (string-ascii 20)))
  ;; Simplified - in production would use proper farm-specific counters
  u1
)

(define-private (update-verifier-stats (verifier principal) (success bool))
  (match (map-get? authorized-verifiers verifier)
    verifier-data
    (let (
      (new-count (+ (get verification-count verifier-data) u1))
      (current-successes (/ (* (get verification-count verifier-data) (get success-rate verifier-data)) u100))
      (new-successes (if success (+ current-successes u1) current-successes))
      (new-success-rate (if (> new-count u0) (/ (* new-successes u100) new-count) u0))
    )
      (map-set authorized-verifiers verifier
        (merge verifier-data {
          verification-count: new-count,
          success-rate: new-success-rate
        })
      )
    )
    false
  )
)

;; public functions

;; Register a new farm
(define-public (register-farm
    (farm-name (string-ascii 100))
    (location-lat int)
    (location-lon int)
    (total-area uint)
    (farm-type (string-ascii 50))
    (organic-certified bool)
    (description (string-ascii 500))
  )
  (let (
    (farm-id (var-get next-farm-id))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (and (>= location-lat -9000000) (<= location-lat 9000000)) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= location-lon -18000000) (<= location-lon 18000000)) ERR_INVALID_PARAMETERS)
    (asserts! (> total-area u0) ERR_INVALID_PARAMETERS)
    
    (map-set registered-farms farm-id
      {
        owner: tx-sender,
        farm-name: farm-name,
        location: {latitude: location-lat, longitude: location-lon},
        total-area: total-area,
        farm-type: farm-type,
        organic-certified: organic-certified,
        registration-date: burn-block-height,
        active: true,
        description: description,
        authorized-verifiers: (list)
      }
    )
    
    (var-set next-farm-id (+ farm-id u1))
    (var-set total-farms (+ (var-get total-farms) u1))
    
    (ok farm-id)
  )
)

;; Implement cover crop practice
(define-public (implement-cover-crop
    (farm-id uint)
    (crop-species (list 10 (string-ascii 50)))
    (area-covered uint)
    (coverage-percentage uint)
    (biomass-production uint)
    (nitrogen-fixation bool)
    (pest-suppression-rating uint)
    (evidence-hashes (list 10 (string-ascii 64)))
  )
  (let (
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
    (practice-id (get-next-practice-id farm-id "cover-crop"))
  )
    (asserts! (get active farm) ERR_FARM_INACTIVE)
    (asserts! (is-eq tx-sender (get owner farm)) ERR_UNAUTHORIZED)
    (asserts! (validate-cover-crop-data coverage-percentage MIN_COVER_CROP_DURATION) ERR_INVALID_DATA)
    (asserts! (<= area-covered (get total-area farm)) ERR_INVALID_PARAMETERS)
    (asserts! (<= (len evidence-hashes) MAX_EVIDENCE_FILES) ERR_INVALID_PARAMETERS)
    
    (map-set cover-crop-practices
      {farm-id: farm-id, practice-id: practice-id}
      {
        crop-species: crop-species,
        planting-date: burn-block-height,
        harvest-date: none,
        area-covered: area-covered,
        coverage-percentage: coverage-percentage,
        biomass-production: biomass-production,
        nitrogen-fixation: nitrogen-fixation,
        pest-suppression-rating: pest-suppression-rating,
        soil-improvement-score: u0, ;; Will be calculated during verification
        implemented-by: tx-sender,
        verification-status: "pending",
        verification-date: none,
        verifier: none,
        evidence-hashes: evidence-hashes
      }
    )
    
    (var-set total-practices (+ (var-get total-practices) u1))
    (ok practice-id)
  )
)

;; Implement no-till practice
(define-public (implement-no-till
    (farm-id uint)
    (field-area uint)
    (crop-type (string-ascii 50))
    (planting-method (string-ascii 100))
    (soil-disturbance-percentage uint)
    (residue-coverage uint)
    (years-continuous uint)
  )
  (let (
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
    (practice-id (get-next-practice-id farm-id "no-till"))
  )
    (asserts! (get active farm) ERR_FARM_INACTIVE)
    (asserts! (is-eq tx-sender (get owner farm)) ERR_UNAUTHORIZED)
    (asserts! (validate-no-till-data soil-disturbance-percentage residue-coverage) ERR_INVALID_DATA)
    (asserts! (<= field-area (get total-area farm)) ERR_INVALID_PARAMETERS)
    
    (map-set no-till-practices
      {farm-id: farm-id, practice-id: practice-id}
      {
        field-area: field-area,
        crop-type: crop-type,
        planting-method: planting-method,
        soil-disturbance-percentage: soil-disturbance-percentage,
        residue-coverage: residue-coverage,
        years-continuous: years-continuous,
        yield-comparison: 0, ;; Will be updated with harvest data
        soil-compaction-measurement: u0,
        water-infiltration-rate: u0,
        implemented-by: tx-sender,
        start-date: burn-block-height,
        verification-status: "pending",
        verification-date: none,
        verifier: none,
        monitoring-data: (list)
      }
    )
    
    (var-set total-practices (+ (var-get total-practices) u1))
    (ok practice-id)
  )
)

;; Implement composting practice
(define-public (implement-composting
    (farm-id uint)
    (compost-type (string-ascii 50))
    (source-materials (list 10 (string-ascii 50)))
    (application-rate uint)
    (application-area uint)
    (composting-duration uint)
    (ph-level uint)
    (nutrient-content {nitrogen: uint, phosphorus: uint, potassium: uint})
    (quality-certificates (list 5 (string-ascii 64)))
  )
  (let (
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
    (practice-id (get-next-practice-id farm-id "composting"))
  )
    (asserts! (get active farm) ERR_FARM_INACTIVE)
    (asserts! (is-eq tx-sender (get owner farm)) ERR_UNAUTHORIZED)
    (asserts! (validate-compost-data application-rate ph-level) ERR_INVALID_DATA)
    (asserts! (<= application-area (get total-area farm)) ERR_INVALID_PARAMETERS)
    
    (map-set composting-practices
      {farm-id: farm-id, practice-id: practice-id}
      {
        compost-type: compost-type,
        source-materials: source-materials,
        application-rate: application-rate,
        application-area: application-area,
        application-date: burn-block-height,
        composting-duration: composting-duration,
        temperature-records: (list),
        ph-level: ph-level,
        nutrient-content: nutrient-content,
        pathogen-testing: false, ;; Will be updated during verification
        heavy-metal-testing: false,
        implemented-by: tx-sender,
        verification-status: "pending",
        verification-date: none,
        verifier: none,
        quality-certificates: quality-certificates
      }
    )
    
    (var-set total-practices (+ (var-get total-practices) u1))
    (ok practice-id)
  )
)

;; Verify cover crop practice
(define-public (verify-cover-crop
    (farm-id uint)
    (practice-id uint)
    (approved bool)
    (soil-improvement-score uint)
    (verification-notes (string-ascii 500))
  )
  (let (
    (practice (unwrap! (map-get? cover-crop-practices {farm-id: farm-id, practice-id: practice-id}) ERR_PRACTICE_NOT_FOUND))
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
  )
    (asserts! (or (is-authorized-verifier tx-sender) (is-farm-verifier farm-id tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get verification-status practice) "pending") ERR_INVALID_DATA)
    (asserts! (<= soil-improvement-score u100) ERR_INVALID_PARAMETERS)
    
    (map-set cover-crop-practices
      {farm-id: farm-id, practice-id: practice-id}
      (merge practice {
        soil-improvement-score: soil-improvement-score,
        verification-status: (if approved "verified" "rejected"),
        verification-date: (some burn-block-height),
        verifier: (some tx-sender)
      })
    )
    
    ;; Update verifier statistics
    (update-verifier-stats tx-sender approved)
    
    (ok approved)
  )
)

;; Authorize a verifier
(define-public (authorize-verifier
    (verifier principal)
    (name (string-ascii 100))
    (certification (string-ascii 100))
    (specializations (list 5 (string-ascii 50)))
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set authorized-verifiers verifier
      {
        name: name,
        certification: certification,
        specializations: specializations,
        verification-count: u0,
        success-rate: u100, ;; Start with 100% success rate
        active: true,
        authorized-by: tx-sender,
        authorization-date: burn-block-height
      }
    )
    
    (ok true)
  )
)

;; Add verifier to farm
(define-public (add-farm-verifier (farm-id uint) (verifier principal))
  (let (
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
    (current-verifiers (get authorized-verifiers farm))
  )
    (asserts! (is-eq tx-sender (get owner farm)) ERR_UNAUTHORIZED)
    (asserts! (is-none (index-of current-verifiers verifier)) ERR_ALREADY_EXISTS)
    (asserts! (< (len current-verifiers) u5) ERR_INVALID_PARAMETERS)
    
    (map-set registered-farms farm-id
      (merge farm {authorized-verifiers: (unwrap! (as-max-len? (append current-verifiers verifier) u5) ERR_INVALID_PARAMETERS)})
    )
    
    (ok true)
  )
)

;; Read functions
(define-read-only (get-farm (farm-id uint))
  (map-get? registered-farms farm-id)
)

(define-read-only (get-cover-crop-practice (farm-id uint) (practice-id uint))
  (map-get? cover-crop-practices {farm-id: farm-id, practice-id: practice-id})
)

(define-read-only (get-no-till-practice (farm-id uint) (practice-id uint))
  (map-get? no-till-practices {farm-id: farm-id, practice-id: practice-id})
)

(define-read-only (get-composting-practice (farm-id uint) (practice-id uint))
  (map-get? composting-practices {farm-id: farm-id, practice-id: practice-id})
)

(define-read-only (get-verifier-info (verifier principal))
  (map-get? authorized-verifiers verifier)
)

(define-read-only (get-contract-stats)
  {
    total-farms: (var-get total-farms),
    total-practices: (var-get total-practices),
    next-farm-id: (var-get next-farm-id),
    contract-active: (var-get contract-active)
  }
)

;; Emergency functions
(define-public (deactivate-farm (farm-id uint))
  (let (
    (farm (unwrap! (map-get? registered-farms farm-id) ERR_FARM_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get owner farm)) 
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set registered-farms farm-id
      (merge farm {active: false})
    )
    
    (ok true)
  )
)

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
