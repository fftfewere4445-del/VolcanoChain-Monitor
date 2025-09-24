;; post-eruption-recovery-tracking
;; Succession monitoring and species recolonization patterns in volcanic recovery zones

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-not-found (err u301))
(define-constant err-already-exists (err u302))
(define-constant err-invalid-data (err u303))
(define-constant err-unauthorized (err u304))
(define-constant err-zone-not-active (err u305))

;; Recovery stages
(define-constant stage-devastation u1)
(define-constant stage-pioneer u2)
(define-constant stage-early-succession u3)
(define-constant stage-mature-succession u4)
(define-constant stage-climax u5)

;; Ecosystem health levels
(define-constant health-critical u1)
(define-constant health-poor u2)
(define-constant health-fair u3)
(define-constant health-good u4)
(define-constant health-excellent u5)

;; data vars
(define-data-var next-zone-id uint u1)
(define-data-var next-observation-id uint u1)
(define-data-var total-recovery-zones uint u0)
(define-data-var active-recovery-zones uint u0)
(define-data-var total-species-recorded uint u0)

;; Recovery zone registry
(define-map recovery-zones
  { zone-id: uint }
  {
    name: (string-ascii 64),
    location: (string-ascii 128),
    area-hectares: uint,
    eruption-date: uint,
    devastation-level: uint,
    baseline-established: uint,
    current-stage: uint,
    zone-manager: principal,
    status: (string-ascii 16)
  }
)

;; Species observations
(define-map species-observations
  { observation-id: uint }
  {
    zone-id: uint,
    species-name: (string-ascii 128),
    species-type: (string-ascii 32),
    population-count: uint,
    coverage-percentage: uint,
    first-observed: uint,
    observation-date: uint,
    observer: principal,
    photo-evidence: (string-ascii 64),
    verified: bool
  }
)

;; Recovery milestones
(define-map recovery-milestones
  { zone-id: uint, milestone-type: (string-ascii 32) }
  {
    achieved-date: uint,
    description: (string-ascii 256),
    significance: uint,
    recorded-by: principal,
    verification-status: bool
  }
)

;; Ecosystem health assessments
(define-map health-assessments
  { zone-id: uint, assessment-date: uint }
  {
    biodiversity-index: uint,
    vegetation-cover: uint,
    soil-quality: uint,
    water-availability: uint,
    overall-health: uint,
    recovery-rate: uint,
    assessor: principal,
    notes: (string-ascii 512)
  }
)

;; Species recolonization patterns
(define-map recolonization-patterns
  { zone-id: uint, species-type: (string-ascii 32) }
  {
    first-appearance: uint,
    colonization-rate: uint,
    peak-population: uint,
    current-trend: (string-ascii 16),
    source-populations: (string-ascii 128),
    dispersal-method: (string-ascii 64)
  }
)

;; Recovery timeline tracking
(define-map recovery-timelines
  { zone-id: uint }
  {
    devastation-period: uint,
    pioneer-period: uint,
    early-succession-period: uint,
    mature-succession-period: uint,
    projected-climax: uint,
    current-phase-start: uint,
    next-milestone: (string-ascii 128)
  }
)

;; Research collaborations
(define-map research-collaborations
  { collaboration-id: uint }
  {
    zone-id: uint,
    institution: (string-ascii 128),
    lead-researcher: principal,
    research-focus: (string-ascii 256),
    start-date: uint,
    duration: uint,
    data-sharing: bool
  }
)

;; private functions
(define-private (min-val (a uint) (b uint))
  (if (<= a b) a b)
)
(define-private (is-zone-manager (zone-id uint) (caller principal))
  (match (map-get? recovery-zones { zone-id: zone-id })
    zone (is-eq (get zone-manager zone) caller)
    false
  )
)

(define-private (is-zone-active (zone-id uint))
  (match (map-get? recovery-zones { zone-id: zone-id })
    zone (is-eq (get status zone) "active")
    false
  )
)

(define-private (calculate-recovery-stage (years-since-eruption uint) (vegetation-cover uint) (species-count uint))
  (let (
    (base-stage (if (< years-since-eruption u1) stage-devastation
                   (if (< years-since-eruption u5) stage-pioneer
                     (if (< years-since-eruption u15) stage-early-succession
                       (if (< years-since-eruption u50) stage-mature-succession
                         stage-climax)))))
    (vegetation-modifier (if (>= vegetation-cover u80) u1 u0))
    (species-modifier (if (>= species-count u50) u1 u0))
  )
    (min-val (+ base-stage vegetation-modifier species-modifier) stage-climax)
  )
)

(define-private (calculate-biodiversity-index (species-count uint) (total-population uint))
  ;; Simplified Shannon diversity calculation
  (if (is-eq total-population u0)
    u0
    (let (
      (evenness (if (> species-count u0) (/ total-population species-count) u0))
    )
      (min-val (+ species-count evenness) u100)
    )
  )
)

(define-private (assess-ecosystem-health (biodiversity uint) (vegetation uint) (soil uint) (water uint))
  (let (
    (weighted-score (+ (* biodiversity u3) (* vegetation u3) (* soil u2) (* water u2)))
    (normalized-score (/ weighted-score u10))
  )
    (if (<= normalized-score u20) health-critical
      (if (<= normalized-score u40) health-poor
        (if (<= normalized-score u60) health-fair
          (if (<= normalized-score u80) health-good
            health-excellent))))
  )
)

(define-private (calculate-recovery-rate (current-stage uint) (years-since-eruption uint))
  (if (is-eq years-since-eruption u0) u0
    (let (
      (expected-stage (if (<= years-since-eruption u5) stage-pioneer
                        (if (<= years-since-eruption u15) stage-early-succession
                          stage-mature-succession)))
    )
      (if (>= current-stage expected-stage) u100
        (* (/ (* current-stage u100) expected-stage) u1))
    )
  )
)

;; public functions

;; Establish a new recovery zone
(define-public (establish-recovery-zone
    (name (string-ascii 64))
    (location (string-ascii 128))
    (area-hectares uint)
    (eruption-date uint)
    (devastation-level uint))
  (let (
    (zone-id (var-get next-zone-id))
  )
    (asserts! (> (len name) u0) err-invalid-data)
    (asserts! (> area-hectares u0) err-invalid-data)
    (asserts! (and (>= devastation-level u1) (<= devastation-level u5)) err-invalid-data)
    
    (map-set recovery-zones { zone-id: zone-id }
      {
        name: name,
        location: location,
        area-hectares: area-hectares,
        eruption-date: eruption-date,
        devastation-level: devastation-level,
        baseline-established: stacks-block-height,
        current-stage: stage-devastation,
        zone-manager: tx-sender,
        status: "active"
      }
    )
    
    ;; Initialize recovery timeline
    (map-set recovery-timelines { zone-id: zone-id }
      {
        devastation-period: eruption-date,
        pioneer-period: u0,
        early-succession-period: u0,
        mature-succession-period: u0,
        projected-climax: (+ eruption-date u1825), ;; 5 years estimate
        current-phase-start: eruption-date,
        next-milestone: "First pioneer species establishment"
      }
    )
    
    (var-set next-zone-id (+ zone-id u1))
    (var-set total-recovery-zones (+ (var-get total-recovery-zones) u1))
    (var-set active-recovery-zones (+ (var-get active-recovery-zones) u1))
    (ok zone-id)
  )
)

;; Record species observation
(define-public (record-species-observation
    (zone-id uint)
    (species-name (string-ascii 128))
    (species-type (string-ascii 32))
    (population-count uint)
    (coverage-percentage uint)
    (photo-evidence (string-ascii 64)))
  (let (
    (observation-id (var-get next-observation-id))
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
  )
    (asserts! (is-zone-active zone-id) err-zone-not-active)
    (asserts! (> (len species-name) u0) err-invalid-data)
    (asserts! (<= coverage-percentage u100) err-invalid-data)
    
    ;; Check if this is a first observation of this species
    (let (
      (is-first-observation (is-none (map-get? species-observations { observation-id: observation-id })))
    )
      (map-set species-observations { observation-id: observation-id }
        {
          zone-id: zone-id,
          species-name: species-name,
          species-type: species-type,
          population-count: population-count,
          coverage-percentage: coverage-percentage,
          first-observed: (if is-first-observation stacks-block-height (get baseline-established zone)),
          observation-date: stacks-block-height,
          observer: tx-sender,
          photo-evidence: photo-evidence,
          verified: false
        }
      )
      
      (if is-first-observation
        (var-set total-species-recorded (+ (var-get total-species-recorded) u1))
        true
      )
    )
    
    (var-set next-observation-id (+ observation-id u1))
    (ok observation-id)
  )
)

;; Record recovery milestone
(define-public (record-milestone
    (zone-id uint)
    (milestone-type (string-ascii 32))
    (description (string-ascii 256))
    (significance uint))
  (let (
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
  )
    (asserts! (is-zone-active zone-id) err-zone-not-active)
    (asserts! (is-zone-manager zone-id tx-sender) err-unauthorized)
    (asserts! (and (>= significance u1) (<= significance u5)) err-invalid-data)
    
    (map-set recovery-milestones { zone-id: zone-id, milestone-type: milestone-type }
      {
        achieved-date: stacks-block-height,
        description: description,
        significance: significance,
        recorded-by: tx-sender,
        verification-status: false
      }
    )
    (ok true)
  )
)

;; Conduct ecosystem health assessment
(define-public (conduct-health-assessment
    (zone-id uint)
    (biodiversity-index uint)
    (vegetation-cover uint)
    (soil-quality uint)
    (water-availability uint)
    (notes (string-ascii 512)))
  (let (
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
    (overall-health (assess-ecosystem-health biodiversity-index vegetation-cover soil-quality water-availability))
    (years-since (/ (- stacks-block-height (get eruption-date zone)) u365))
    (recovery-rate (calculate-recovery-rate (get current-stage zone) years-since))
  )
    (asserts! (is-zone-active zone-id) err-zone-not-active)
    (asserts! (and (<= biodiversity-index u100) (<= vegetation-cover u100) 
                   (<= soil-quality u100) (<= water-availability u100)) err-invalid-data)
    
    (map-set health-assessments { zone-id: zone-id, assessment-date: stacks-block-height }
      {
        biodiversity-index: biodiversity-index,
        vegetation-cover: vegetation-cover,
        soil-quality: soil-quality,
        water-availability: water-availability,
        overall-health: overall-health,
        recovery-rate: recovery-rate,
        assessor: tx-sender,
        notes: notes
      }
    )
    
    ;; Update zone's current stage if necessary
    (let (
      (new-stage (calculate-recovery-stage years-since vegetation-cover biodiversity-index))
    )
      (if (> new-stage (get current-stage zone))
        (map-set recovery-zones { zone-id: zone-id }
          (merge zone { current-stage: new-stage })
        )
        true
      )
    )
    (ok overall-health)
  )
)

;; Track species recolonization pattern
(define-public (track-recolonization-pattern
    (zone-id uint)
    (species-type (string-ascii 32))
    (colonization-rate uint)
    (peak-population uint)
    (current-trend (string-ascii 16))
    (source-populations (string-ascii 128))
    (dispersal-method (string-ascii 64)))
  (let (
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
  )
    (asserts! (is-zone-active zone-id) err-zone-not-active)
    (asserts! (is-zone-manager zone-id tx-sender) err-unauthorized)
    
    (map-set recolonization-patterns { zone-id: zone-id, species-type: species-type }
      {
        first-appearance: stacks-block-height,
        colonization-rate: colonization-rate,
        peak-population: peak-population,
        current-trend: current-trend,
        source-populations: source-populations,
        dispersal-method: dispersal-method
      }
    )
    (ok true)
  )
)

;; Update recovery timeline
(define-public (update-recovery-timeline
    (zone-id uint)
    (phase (string-ascii 32))
    (next-milestone (string-ascii 128)))
  (let (
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
    (timeline (unwrap! (map-get? recovery-timelines { zone-id: zone-id }) err-not-found))
  )
    (asserts! (is-zone-manager zone-id tx-sender) err-unauthorized)
    
    (map-set recovery-timelines { zone-id: zone-id }
      (merge timeline 
        {
          current-phase-start: stacks-block-height,
          next-milestone: next-milestone
        }
      )
    )
    (ok true)
  )
)

;; Verify species observation
(define-public (verify-observation (observation-id uint))
  (let (
    (observation (unwrap! (map-get? species-observations { observation-id: observation-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get verified observation)) err-already-exists)
    
    (map-set species-observations { observation-id: observation-id }
      (merge observation { verified: true })
    )
    (ok true)
  )
)

;; Establish research collaboration
(define-public (establish-research-collaboration
    (zone-id uint)
    (institution (string-ascii 128))
    (research-focus (string-ascii 256))
    (duration uint))
  (let (
    (collaboration-id (+ zone-id (* stacks-block-height u1000)))
    (zone (unwrap! (map-get? recovery-zones { zone-id: zone-id }) err-not-found))
  )
    (asserts! (is-zone-manager zone-id tx-sender) err-unauthorized)
    
    (map-set research-collaborations { collaboration-id: collaboration-id }
      {
        zone-id: zone-id,
        institution: institution,
        lead-researcher: tx-sender,
        research-focus: research-focus,
        start-date: stacks-block-height,
        duration: duration,
        data-sharing: true
      }
    )
    (ok collaboration-id)
  )
)

;; Read-only functions
(define-read-only (get-recovery-zone (zone-id uint))
  (map-get? recovery-zones { zone-id: zone-id })
)

(define-read-only (get-species-observation (observation-id uint))
  (map-get? species-observations { observation-id: observation-id })
)

(define-read-only (get-recovery-milestone (zone-id uint) (milestone-type (string-ascii 32)))
  (map-get? recovery-milestones { zone-id: zone-id, milestone-type: milestone-type })
)

(define-read-only (get-health-assessment (zone-id uint) (assessment-date uint))
  (map-get? health-assessments { zone-id: zone-id, assessment-date: assessment-date })
)

(define-read-only (get-recolonization-pattern (zone-id uint) (species-type (string-ascii 32)))
  (map-get? recolonization-patterns { zone-id: zone-id, species-type: species-type })
)

(define-read-only (get-recovery-timeline (zone-id uint))
  (map-get? recovery-timelines { zone-id: zone-id })
)

(define-read-only (get-research-collaboration (collaboration-id uint))
  (map-get? research-collaborations { collaboration-id: collaboration-id })
)

(define-read-only (get-system-stats)
  {
    total-recovery-zones: (var-get total-recovery-zones),
    active-recovery-zones: (var-get active-recovery-zones),
    total-species-recorded: (var-get total-species-recorded),
    next-zone-id: (var-get next-zone-id),
    next-observation-id: (var-get next-observation-id)
  }
)
