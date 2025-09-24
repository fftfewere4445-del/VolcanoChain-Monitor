;; ash-impact-assessment
;; Air quality monitoring and vegetation damage evaluation from volcanic ash deposition

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-data (err u203))
(define-constant err-unauthorized (err u204))
(define-constant err-invalid-location (err u205))

;; Air Quality Index thresholds
(define-constant aqi-good u50)
(define-constant aqi-moderate u100)
(define-constant aqi-unhealthy-sensitive u150)
(define-constant aqi-unhealthy u200)
(define-constant aqi-very-unhealthy u300)
(define-constant aqi-hazardous u500)

;; Vegetation damage severity levels
(define-constant damage-minimal u1)
(define-constant damage-light u2)
(define-constant damage-moderate u3)
(define-constant damage-severe u4)
(define-constant damage-critical u5)

;; data vars
(define-data-var next-assessment-id uint u1)
(define-data-var next-location-id uint u1)
(define-data-var total-assessments uint u0)
(define-data-var active-monitoring-sites uint u0)

;; Monitoring locations
(define-map monitoring-locations
  { location-id: uint }
  {
    name: (string-ascii 64),
    coordinates: (string-ascii 32),
    area-type: (string-ascii 32),
    baseline-aqi: uint,
    baseline-vegetation: uint,
    established-date: uint,
    last-assessment: uint,
    assessor: principal
  }
)

;; Air quality measurements
(define-map air-quality-data
  { assessment-id: uint }
  {
    location-id: uint,
    pm25-level: uint,
    pm10-level: uint,
    so2-level: uint,
    ash-concentration: uint,
    visibility-km: uint,
    aqi-score: uint,
    timestamp: uint,
    assessor: principal,
    validated: bool
  }
)

;; Vegetation damage assessments
(define-map vegetation-damage
  { assessment-id: uint }
  {
    location-id: uint,
    damage-percentage: uint,
    affected-species: (string-ascii 128),
    damage-severity: uint,
    recovery-estimate: uint,
    ash-thickness: uint,
    timestamp: uint,
    assessor: principal,
    photo-hash: (string-ascii 64)
  }
)

;; Impact assessments combining air and vegetation data
(define-map impact-assessments
  { assessment-id: uint }
  {
    location-id: uint,
    overall-score: uint,
    air-quality-impact: uint,
    vegetation-impact: uint,
    economic-impact-estimate: uint,
    health-risk-level: uint,
    recommended-actions: (string-ascii 256),
    assessment-date: uint,
    assessor: principal
  }
)

;; Assessment validations
(define-map assessment-validations
  { assessment-id: uint }
  {
    validator: principal,
    validation-date: uint,
    accuracy-score: uint,
    notes: (string-ascii 256)
  }
)

;; Regional impact summaries
(define-map regional-summaries
  { region: (string-ascii 64), date: uint }
  {
    total-locations: uint,
    avg-aqi: uint,
    avg-vegetation-damage: uint,
    total-area-affected: uint,
    population-at-risk: uint,
    economic-loss-estimate: uint
  }
)

;; private functions
(define-private (min-val (a uint) (b uint))
  (if (<= a b) a b)
)
(define-private (is-authorized-assessor (assessor principal))
  ;; For now, any principal can be an assessor
  ;; In a production system, this would check against an authorized list
  true
)

(define-private (calculate-aqi (pm25 uint) (pm10 uint) (so2 uint))
  (let (
    (pm25-aqi (if (<= pm25 u12) (/ (* pm25 u50) u12)
                (if (<= pm25 u35) (+ u50 (/ (* (- pm25 u12) u50) u23))
                  (if (<= pm25 u55) (+ u100 (/ (* (- pm25 u35) u50) u20))
                    (if (<= pm25 u150) (+ u150 (/ (* (- pm25 u55) u100) u95))
                      u300)))))
    (pm10-aqi (if (<= pm10 u54) (/ (* pm10 u50) u54)
                (if (<= pm10 u154) (+ u50 (/ (* (- pm10 u54) u50) u100))
                  (if (<= pm10 u254) (+ u100 (/ (* (- pm10 u154) u50) u100))
                    u300))))
    (so2-aqi (if (<= so2 u35) (/ (* so2 u50) u35)
               (if (<= so2 u75) (+ u50 (/ (* (- so2 u35) u50) u40))
                 u150)))
  )
    ;; Return the highest AQI value
    (if (>= pm25-aqi pm10-aqi)
      (if (>= pm25-aqi so2-aqi) pm25-aqi so2-aqi)
      (if (>= pm10-aqi so2-aqi) pm10-aqi so2-aqi)
    )
  )
)

(define-private (calculate-vegetation-impact (damage-percent uint) (ash-thickness uint))
  (let (
    (base-impact (if (<= damage-percent u10) damage-minimal
                   (if (<= damage-percent u25) damage-light
                     (if (<= damage-percent u50) damage-moderate
                       (if (<= damage-percent u75) damage-severe
                         damage-critical)))))
    (ash-modifier (if (>= ash-thickness u50) u2 u1))
  )
    (min-val (* base-impact ash-modifier) damage-critical)
  )
)

(define-private (calculate-health-risk (aqi uint) (ash-concentration uint))
  (let (
    (aqi-risk (if (<= aqi aqi-good) u1
                (if (<= aqi aqi-moderate) u2
                  (if (<= aqi aqi-unhealthy-sensitive) u3
                    (if (<= aqi aqi-unhealthy) u4
                      u5)))))
    (ash-risk (if (<= ash-concentration u100) u1
                (if (<= ash-concentration u500) u2
                  (if (<= ash-concentration u1000) u3
                    u4))))
  )
    (min-val (+ aqi-risk ash-risk) u5)
  )
)

(define-private (estimate-economic-impact (vegetation-dmg uint) (aqi uint) (area-size uint))
  ;; Simplified economic impact calculation
  ;; Returns estimated loss in thousands of USD
  (let (
    (vegetation-loss (* vegetation-dmg area-size u10))
    (health-cost (if (> aqi aqi-unhealthy) (* area-size u50) u0))
    (cleanup-cost (* area-size u5))
  )
    (+ vegetation-loss health-cost cleanup-cost)
  )
)

;; public functions

;; Establish a new monitoring location
(define-public (establish-monitoring-location 
    (name (string-ascii 64)) 
    (coordinates (string-ascii 32)) 
    (area-type (string-ascii 32))
    (baseline-aqi uint)
    (baseline-vegetation uint))
  (let (
    (location-id (var-get next-location-id))
  )
    (asserts! (> (len name) u0) err-invalid-location)
    (asserts! (> (len coordinates) u0) err-invalid-location)
    (asserts! (is-authorized-assessor tx-sender) err-unauthorized)
    
    (map-set monitoring-locations { location-id: location-id }
      {
        name: name,
        coordinates: coordinates,
        area-type: area-type,
        baseline-aqi: baseline-aqi,
        baseline-vegetation: baseline-vegetation,
        established-date: stacks-block-height,
        last-assessment: u0,
        assessor: tx-sender
      }
    )
    
    (var-set next-location-id (+ location-id u1))
    (var-set active-monitoring-sites (+ (var-get active-monitoring-sites) u1))
    (ok location-id)
  )
)

;; Submit air quality assessment
(define-public (submit-air-quality-assessment
    (location-id uint)
    (pm25-level uint)
    (pm10-level uint)
    (so2-level uint)
    (ash-concentration uint)
    (visibility-km uint))
  (let (
    (assessment-id (var-get next-assessment-id))
    (aqi-score (calculate-aqi pm25-level pm10-level so2-level))
    (location (unwrap! (map-get? monitoring-locations { location-id: location-id }) err-not-found))
  )
    (asserts! (is-authorized-assessor tx-sender) err-unauthorized)
    (asserts! (and (<= pm25-level u500) (<= pm10-level u1000) (<= so2-level u1000)) err-invalid-data)
    
    (map-set air-quality-data { assessment-id: assessment-id }
      {
        location-id: location-id,
        pm25-level: pm25-level,
        pm10-level: pm10-level,
        so2-level: so2-level,
        ash-concentration: ash-concentration,
        visibility-km: visibility-km,
        aqi-score: aqi-score,
        timestamp: stacks-block-height,
        assessor: tx-sender,
        validated: false
      }
    )
    
    ;; Update location's last assessment
    (map-set monitoring-locations { location-id: location-id }
      (merge location { last-assessment: stacks-block-height })
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Submit vegetation damage assessment
(define-public (submit-vegetation-assessment
    (location-id uint)
    (damage-percentage uint)
    (affected-species (string-ascii 128))
    (ash-thickness uint)
    (recovery-estimate uint)
    (photo-hash (string-ascii 64)))
  (let (
    (assessment-id (var-get next-assessment-id))
    (damage-severity (calculate-vegetation-impact damage-percentage ash-thickness))
    (location (unwrap! (map-get? monitoring-locations { location-id: location-id }) err-not-found))
  )
    (asserts! (is-authorized-assessor tx-sender) err-unauthorized)
    (asserts! (and (<= damage-percentage u100) (<= recovery-estimate u365)) err-invalid-data)
    
    (map-set vegetation-damage { assessment-id: assessment-id }
      {
        location-id: location-id,
        damage-percentage: damage-percentage,
        affected-species: affected-species,
        damage-severity: damage-severity,
        recovery-estimate: recovery-estimate,
        ash-thickness: ash-thickness,
        timestamp: stacks-block-height,
        assessor: tx-sender,
        photo-hash: photo-hash
      }
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Create comprehensive impact assessment
(define-public (create-impact-assessment
    (location-id uint)
    (air-quality-id uint)
    (vegetation-id uint)
    (recommended-actions (string-ascii 256)))
  (let (
    (assessment-id (var-get next-assessment-id))
    (air-data (unwrap! (map-get? air-quality-data { assessment-id: air-quality-id }) err-not-found))
    (vegetation-data (unwrap! (map-get? vegetation-damage { assessment-id: vegetation-id }) err-not-found))
    (location (unwrap! (map-get? monitoring-locations { location-id: location-id }) err-not-found))
    (health-risk (calculate-health-risk (get aqi-score air-data) (get ash-concentration air-data)))
    (economic-impact (estimate-economic-impact (get damage-percentage vegetation-data) (get aqi-score air-data) u100))
  )
    (asserts! (is-authorized-assessor tx-sender) err-unauthorized)
    (asserts! (and (is-eq (get location-id air-data) location-id) 
                   (is-eq (get location-id vegetation-data) location-id)) err-invalid-data)
    
    (map-set impact-assessments { assessment-id: assessment-id }
      {
        location-id: location-id,
        overall-score: (+ (get aqi-score air-data) (* (get damage-severity vegetation-data) u50)),
        air-quality-impact: (get aqi-score air-data),
        vegetation-impact: (get damage-severity vegetation-data),
        economic-impact-estimate: economic-impact,
        health-risk-level: health-risk,
        recommended-actions: recommended-actions,
        assessment-date: stacks-block-height,
        assessor: tx-sender
      }
    )
    
    (var-set total-assessments (+ (var-get total-assessments) u1))
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Validate an assessment
(define-public (validate-assessment (assessment-id uint) (accuracy-score uint) (notes (string-ascii 256)))
  (let (
    (assessment (unwrap! (map-get? impact-assessments { assessment-id: assessment-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= accuracy-score u100) err-invalid-data)
    
    (map-set assessment-validations { assessment-id: assessment-id }
      {
        validator: tx-sender,
        validation-date: stacks-block-height,
        accuracy-score: accuracy-score,
        notes: notes
      }
    )
    (ok true)
  )
)

;; Update regional summary
(define-public (update-regional-summary
    (region (string-ascii 64))
    (avg-aqi uint)
    (avg-vegetation-damage uint)
    (total-area-affected uint)
    (population-at-risk uint))
  (let (
    (current-date (/ stacks-block-height u144))
    (economic-loss (estimate-economic-impact avg-vegetation-damage avg-aqi total-area-affected))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set regional-summaries { region: region, date: current-date }
      {
        total-locations: (var-get active-monitoring-sites),
        avg-aqi: avg-aqi,
        avg-vegetation-damage: avg-vegetation-damage,
        total-area-affected: total-area-affected,
        population-at-risk: population-at-risk,
        economic-loss-estimate: economic-loss
      }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-monitoring-location (location-id uint))
  (map-get? monitoring-locations { location-id: location-id })
)

(define-read-only (get-air-quality-data (assessment-id uint))
  (map-get? air-quality-data { assessment-id: assessment-id })
)

(define-read-only (get-vegetation-damage (assessment-id uint))
  (map-get? vegetation-damage { assessment-id: assessment-id })
)

(define-read-only (get-impact-assessment (assessment-id uint))
  (map-get? impact-assessments { assessment-id: assessment-id })
)

(define-read-only (get-assessment-validation (assessment-id uint))
  (map-get? assessment-validations { assessment-id: assessment-id })
)

(define-read-only (get-regional-summary (region (string-ascii 64)) (date uint))
  (map-get? regional-summaries { region: region, date: date })
)

(define-read-only (get-system-stats)
  {
    total-assessments: (var-get total-assessments),
    active-monitoring-sites: (var-get active-monitoring-sites),
    next-assessment-id: (var-get next-assessment-id),
    next-location-id: (var-get next-location-id)
  }
)
