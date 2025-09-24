;; erosion-prevention-tracking
;; Smart contract for ground cover monitoring and sediment loss measurement in agricultural and natural areas

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_SITE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_PARAMETERS (err u104))
(define-constant ERR_SITE_INACTIVE (err u105))
(define-constant ERR_INVALID_MEASUREMENT (err u106))
(define-constant ERR_MEASUREMENT_TOO_RECENT (err u107))

;; Thresholds and limits
(define-constant MIN_MEASUREMENT_INTERVAL u144) ;; 1 day in blocks
(define-constant MAX_VEGETATION_COVERAGE u10000) ;; 100% scaled by 100
(define-constant CRITICAL_EROSION_RATE u500) ;; 5.00 tons per hectare scaled by 100
(define-constant EXCELLENT_COVERAGE_THRESHOLD u8500) ;; 85% coverage
(define-constant MIN_SLOPE_DEGREE u0)
(define-constant MAX_SLOPE_DEGREE u9000) ;; 90 degrees scaled by 100

;; data maps and vars
(define-map monitoring-sites
  uint ;; site-id
  {
    owner: principal,
    location: {latitude: int, longitude: int},
    area-hectares: uint, ;; scaled by 100 (e.g., 150 = 1.50 hectares)
    slope-degree: uint, ;; scaled by 100 (e.g., 1500 = 15.00 degrees)
    land-use-type: (string-ascii 50), ;; "agriculture", "pasture", "forest", "urban"
    soil-type: (string-ascii 50),
    creation-date: uint,
    active: bool,
    description: (string-ascii 300),
    authorized-monitors: (list 10 principal)
  }
)

(define-map ground-cover-measurements
  {site-id: uint, measurement-id: uint}
  {
    vegetation-coverage: uint, ;; percentage scaled by 100 (0-10000)
    bare-soil-percentage: uint,
    canopy-cover: uint,
    ground-litter-depth: uint, ;; in millimeters
    root-density-score: uint, ;; 1-10 scale scaled by 10
    measurement-date: uint,
    measurer: principal,
    measurement-method: (string-ascii 100),
    weather-conditions: (string-ascii 200),
    photo-hash: (optional (string-ascii 64)), ;; IPFS hash
    notes: (optional (string-ascii 500))
  }
)

(define-map sediment-loss-data
  {site-id: uint, period-id: uint}
  {
    sediment-loss-rate: uint, ;; tons per hectare per year, scaled by 100
    measurement-period-days: uint,
    collection-method: (string-ascii 100), ;; "sediment_trap", "usle_calculation", "field_survey"
    rainfall-amount: uint, ;; millimeters during period
    runoff-coefficient: uint, ;; percentage scaled by 100
    soil-loss-tolerance: uint, ;; acceptable loss rate scaled by 100
    measured-by: principal,
    measurement-date: uint,
    data-quality: (string-ascii 20), ;; "excellent", "good", "fair", "poor"
    verified: bool
  }
)

(define-map erosion-control-measures
  {site-id: uint, measure-id: uint}
  {
    measure-type: (string-ascii 100), ;; "terracing", "contour_farming", "buffer_strips", "cover_crops"
    implementation-date: uint,
    area-covered: uint, ;; hectares scaled by 100
    effectiveness-rating: uint, ;; 1-10 scale scaled by 10
    maintenance-frequency: uint, ;; days between maintenance
    installation-cost: uint, ;; STX scaled by 1000000
    implemented-by: principal,
    status: (string-ascii 20), ;; "active", "maintenance_needed", "failed"
    last-maintenance: (optional uint)
  }
)

(define-map site-performance-scores
  uint ;; site-id
  {
    overall-score: uint, ;; 0-100 scale
    vegetation-score: uint,
    erosion-control-score: uint,
    sediment-retention-score: uint,
    stability-score: uint,
    improvement-trend: int, ;; can be negative for declining trend
    last-updated: uint,
    calculated-by: principal
  }
)

(define-map authorized-monitors
  principal
  {
    name: (string-ascii 100),
    certification: (string-ascii 100),
    specialization: (string-ascii 100),
    active: bool,
    authorized-by: principal,
    authorization-date: uint,
    total-measurements: uint
  }
)

;; Global state variables
(define-data-var next-site-id uint u1)
(define-data-var total-sites uint u0)
(define-data-var total-measurements uint u0)
(define-data-var contract-active bool true)

;; Site-specific counters
(define-data-var site-measurement-counters (list 1000 {site-id: uint, counter: uint}) (list))
(define-data-var site-period-counters (list 1000 {site-id: uint, counter: uint}) (list))
(define-data-var site-measure-counters (list 1000 {site-id: uint, counter: uint}) (list))

;; private functions
(define-private (is-authorized-monitor (monitor principal))
  (match (map-get? authorized-monitors monitor)
    monitor-data (get active monitor-data)
    false
  )
)

(define-private (is-site-monitor (site-id uint) (monitor principal))
  (match (map-get? monitoring-sites site-id)
    site-data (is-some (index-of (get authorized-monitors site-data) monitor))
    false
  )
)

(define-private (calculate-vegetation-score (coverage uint) (canopy uint))
  (let (
    (coverage-score (if (>= coverage u9000)
      u40
      (if (>= coverage u7500)
        u30
        (if (>= coverage u5000)
          u20
          (if (>= coverage u2500)
            u10
            u0
          )
        )
      )
    ))
    (canopy-score (if (>= canopy u8000)
      u20
      (if (>= canopy u6000)
        u15
        (if (>= canopy u4000)
          u10
          (if (>= canopy u2000)
            u5
            u0
          )
        )
      )
    ))
  )
    (+ coverage-score canopy-score)
  )
)

(define-private (calculate-erosion-control-score (sediment-rate uint) (tolerance uint))
  (let (
    (ratio (if (> tolerance u0) (/ (* sediment-rate u100) tolerance) u10000))
  )
    (if (<= ratio u50)
      u25 ;; Much better than tolerance
      (if (<= ratio u100)
        u20 ;; Within tolerance
        (if (<= ratio u200)
          u15 ;; Slightly above tolerance
          (if (<= ratio u400)
            u10 ;; Moderately above tolerance
            (if (<= ratio u800)
              u5 ;; Significantly above tolerance
              u0 ;; Critically above tolerance
            )
          )
        )
      )
    )
  )
)

(define-private (calculate-stability-score (root-density uint) (litter-depth uint))
  (let (
    (root-score (if (>= root-density u80)
      u15
      (if (>= root-density u60)
        u12
        (if (>= root-density u40)
          u8
          (if (>= root-density u20)
            u4
            u0
          )
        )
      )
    ))
    (litter-score (if (>= litter-depth u50)
      u10
      (if (>= litter-depth u30)
        u8
        (if (>= litter-depth u20)
          u6
          (if (>= litter-depth u10)
            u3
            u0
          )
        )
      )
    ))
  )
    (+ root-score litter-score)
  )
)

(define-private (get-next-measurement-id (site-id uint))
  ;; Simplified counter - in production would use proper site-specific counters
  u1
)

(define-private (get-next-period-id (site-id uint))
  ;; Simplified counter - in production would use proper site-specific counters
  u1
)

(define-private (get-next-measure-id (site-id uint))
  ;; Simplified counter - in production would use proper site-specific counters
  u1
)

;; public functions

;; Register a new monitoring site
(define-public (register-site
    (location-lat int)
    (location-lon int)
    (area-hectares uint)
    (slope-degree uint)
    (land-use-type (string-ascii 50))
    (soil-type (string-ascii 50))
    (description (string-ascii 300))
  )
  (let (
    (site-id (var-get next-site-id))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (and (>= location-lat -9000000) (<= location-lat 9000000)) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= location-lon -18000000) (<= location-lon 18000000)) ERR_INVALID_PARAMETERS)
    (asserts! (> area-hectares u0) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= slope-degree MIN_SLOPE_DEGREE) (<= slope-degree MAX_SLOPE_DEGREE)) ERR_INVALID_PARAMETERS)
    
    (map-set monitoring-sites site-id
      {
        owner: tx-sender,
        location: {latitude: location-lat, longitude: location-lon},
        area-hectares: area-hectares,
        slope-degree: slope-degree,
        land-use-type: land-use-type,
        soil-type: soil-type,
        creation-date: burn-block-height,
        active: true,
        description: description,
        authorized-monitors: (list tx-sender)
      }
    )
    
    (var-set next-site-id (+ site-id u1))
    (var-set total-sites (+ (var-get total-sites) u1))
    
    (ok site-id)
  )
)

;; Record ground cover measurement
(define-public (record-ground-cover
    (site-id uint)
    (vegetation-coverage uint)
    (bare-soil-percentage uint)
    (canopy-cover uint)
    (ground-litter-depth uint)
    (root-density-score uint)
    (measurement-method (string-ascii 100))
    (weather-conditions (string-ascii 200))
    (photo-hash (optional (string-ascii 64)))
    (notes (optional (string-ascii 500)))
  )
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
    (measurement-id (get-next-measurement-id site-id))
  )
    (asserts! (get active site) ERR_SITE_INACTIVE)
    (asserts! (or (is-eq tx-sender (get owner site)) 
                  (is-site-monitor site-id tx-sender)
                  (is-authorized-monitor tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (<= vegetation-coverage MAX_VEGETATION_COVERAGE) ERR_INVALID_DATA)
    (asserts! (<= bare-soil-percentage MAX_VEGETATION_COVERAGE) ERR_INVALID_DATA)
    (asserts! (<= canopy-cover MAX_VEGETATION_COVERAGE) ERR_INVALID_DATA)
    (asserts! (and (>= root-density-score u10) (<= root-density-score u100)) ERR_INVALID_DATA)
    
    (map-set ground-cover-measurements
      {site-id: site-id, measurement-id: measurement-id}
      {
        vegetation-coverage: vegetation-coverage,
        bare-soil-percentage: bare-soil-percentage,
        canopy-cover: canopy-cover,
        ground-litter-depth: ground-litter-depth,
        root-density-score: root-density-score,
        measurement-date: burn-block-height,
        measurer: tx-sender,
        measurement-method: measurement-method,
        weather-conditions: weather-conditions,
        photo-hash: photo-hash,
        notes: notes
      }
    )
    
    (var-set total-measurements (+ (var-get total-measurements) u1))
    
    ;; Update monitor's total measurements if applicable
    (if (is-authorized-monitor tx-sender)
      (let (
        (monitor-data (unwrap-panic (map-get? authorized-monitors tx-sender)))
      )
        (map-set authorized-monitors tx-sender
          (merge monitor-data {total-measurements: (+ (get total-measurements monitor-data) u1)})
        )
      )
      true
    )
    
    (ok measurement-id)
  )
)

;; Record sediment loss measurement
(define-public (record-sediment-loss
    (site-id uint)
    (sediment-loss-rate uint)
    (measurement-period-days uint)
    (collection-method (string-ascii 100))
    (rainfall-amount uint)
    (runoff-coefficient uint)
    (soil-loss-tolerance uint)
    (data-quality (string-ascii 20))
  )
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
    (period-id (get-next-period-id site-id))
  )
    (asserts! (get active site) ERR_SITE_INACTIVE)
    (asserts! (or (is-eq tx-sender (get owner site)) 
                  (is-authorized-monitor tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (> measurement-period-days u0) ERR_INVALID_DATA)
    (asserts! (<= runoff-coefficient u10000) ERR_INVALID_DATA) ;; max 100%
    
    (map-set sediment-loss-data
      {site-id: site-id, period-id: period-id}
      {
        sediment-loss-rate: sediment-loss-rate,
        measurement-period-days: measurement-period-days,
        collection-method: collection-method,
        rainfall-amount: rainfall-amount,
        runoff-coefficient: runoff-coefficient,
        soil-loss-tolerance: soil-loss-tolerance,
        measured-by: tx-sender,
        measurement-date: burn-block-height,
        data-quality: data-quality,
        verified: false
      }
    )
    
    (ok period-id)
  )
)

;; Install erosion control measure
(define-public (install-control-measure
    (site-id uint)
    (measure-type (string-ascii 100))
    (area-covered uint)
    (effectiveness-rating uint)
    (maintenance-frequency uint)
    (installation-cost uint)
  )
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
    (measure-id (get-next-measure-id site-id))
  )
    (asserts! (get active site) ERR_SITE_INACTIVE)
    (asserts! (is-eq tx-sender (get owner site)) ERR_UNAUTHORIZED)
    (asserts! (> area-covered u0) ERR_INVALID_DATA)
    (asserts! (and (>= effectiveness-rating u10) (<= effectiveness-rating u100)) ERR_INVALID_DATA)
    
    (map-set erosion-control-measures
      {site-id: site-id, measure-id: measure-id}
      {
        measure-type: measure-type,
        implementation-date: burn-block-height,
        area-covered: area-covered,
        effectiveness-rating: effectiveness-rating,
        maintenance-frequency: maintenance-frequency,
        installation-cost: installation-cost,
        implemented-by: tx-sender,
        status: "active",
        last-maintenance: none
      }
    )
    
    (ok measure-id)
  )
)

;; Calculate and update site performance score
(define-public (update-site-score (site-id uint))
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
    ;; In production, would fetch latest measurements
    (vegetation-score u30) ;; Simplified - would calculate from latest ground cover data
    (erosion-control-score u25) ;; Simplified - would calculate from sediment loss data
    (stability-score u20) ;; Simplified - would calculate from root density and litter
    (overall-score (+ vegetation-score erosion-control-score stability-score))
  )
    (asserts! (or (is-eq tx-sender (get owner site)) 
                  (is-authorized-monitor tx-sender)) ERR_UNAUTHORIZED)
    
    (map-set site-performance-scores site-id
      {
        overall-score: overall-score,
        vegetation-score: vegetation-score,
        erosion-control-score: erosion-control-score,
        sediment-retention-score: u15,
        stability-score: stability-score,
        improvement-trend: 0, ;; Would calculate trend from historical data
        last-updated: burn-block-height,
        calculated-by: tx-sender
      }
    )
    
    (ok overall-score)
  )
)

;; Authorize a monitor
(define-public (authorize-monitor
    (monitor principal)
    (name (string-ascii 100))
    (certification (string-ascii 100))
    (specialization (string-ascii 100))
  )
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set authorized-monitors monitor
      {
        name: name,
        certification: certification,
        specialization: specialization,
        active: true,
        authorized-by: tx-sender,
        authorization-date: burn-block-height,
        total-measurements: u0
      }
    )
    
    (ok true)
  )
)

;; Add monitor to site
(define-public (add-site-monitor (site-id uint) (monitor principal))
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
    (current-monitors (get authorized-monitors site))
  )
    (asserts! (is-eq tx-sender (get owner site)) ERR_UNAUTHORIZED)
    (asserts! (is-none (index-of current-monitors monitor)) ERR_ALREADY_EXISTS)
    (asserts! (< (len current-monitors) u10) ERR_INVALID_PARAMETERS)
    
    (map-set monitoring-sites site-id
      (merge site {authorized-monitors: (unwrap! (as-max-len? (append current-monitors monitor) u10) ERR_INVALID_PARAMETERS)})
    )
    
    (ok true)
  )
)

;; Read functions
(define-read-only (get-site (site-id uint))
  (map-get? monitoring-sites site-id)
)

(define-read-only (get-ground-cover (site-id uint) (measurement-id uint))
  (map-get? ground-cover-measurements {site-id: site-id, measurement-id: measurement-id})
)

(define-read-only (get-sediment-loss (site-id uint) (period-id uint))
  (map-get? sediment-loss-data {site-id: site-id, period-id: period-id})
)

(define-read-only (get-control-measure (site-id uint) (measure-id uint))
  (map-get? erosion-control-measures {site-id: site-id, measure-id: measure-id})
)

(define-read-only (get-site-performance (site-id uint))
  (map-get? site-performance-scores site-id)
)

(define-read-only (get-monitor-info (monitor principal))
  (map-get? authorized-monitors monitor)
)

(define-read-only (get-contract-stats)
  {
    total-sites: (var-get total-sites),
    total-measurements: (var-get total-measurements),
    next-site-id: (var-get next-site-id),
    contract-active: (var-get contract-active)
  }
)

(define-read-only (is-site-performing-well (site-id uint))
  (match (map-get? site-performance-scores site-id)
    score-data (>= (get overall-score score-data) u70)
    false
  )
)

;; Emergency functions
(define-public (deactivate-site (site-id uint))
  (let (
    (site (unwrap! (map-get? monitoring-sites site-id) ERR_SITE_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender (get owner site)) 
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set monitoring-sites site-id
      (merge site {active: false})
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
