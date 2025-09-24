;; volcanic-thermal-surveillance
;; Thermal cameras and gas sensors monitoring volcanic activity and ecosystem temperature changes

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-sensor (err u103))
(define-constant err-invalid-reading (err u104))
(define-constant err-sensor-inactive (err u105))
(define-constant err-threshold-exceeded (err u106))

;; Alert severity levels
(define-constant alert-low u1)
(define-constant alert-medium u2)
(define-constant alert-high u3)
(define-constant alert-critical u4)

;; Temperature thresholds in Celsius
(define-constant temp-warning-threshold u800)
(define-constant temp-danger-threshold u1000)
(define-constant temp-critical-threshold u1200)

;; data maps and vars
(define-data-var next-sensor-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var alert-count uint u0)
(define-data-var total-sensors uint u0)
(define-data-var active-sensors uint u0)

;; Sensor registry
(define-map sensors
  { sensor-id: uint }
  {
    owner: principal,
    location: (string-ascii 128),
    sensor-type: (string-ascii 64),
    status: (string-ascii 16),
    installation-date: uint,
    last-maintenance: uint,
    calibration-date: uint
  }
)

;; Thermal readings
(define-map thermal-readings
  { reading-id: uint }
  {
    sensor-id: uint,
    temperature: uint,
    gas-concentration: uint,
    timestamp: uint,
    location: (string-ascii 128),
    validated: bool
  }
)

;; Alert history
(define-map alerts
  { alert-id: uint }
  {
    sensor-id: uint,
    alert-type: (string-ascii 32),
    severity: uint,
    temperature: uint,
    gas-level: uint,
    timestamp: uint,
    acknowledged: bool,
    responder: (optional principal)
  }
)

;; Sensor authorization list
(define-map authorized-sensors
  { sensor-id: uint }
  { authorized: bool }
)

;; Daily statistics
(define-map daily-stats
  { date: uint }
  {
    avg-temperature: uint,
    max-temperature: uint,
    min-temperature: uint,
    total-readings: uint,
    alerts-generated: uint
  }
)

;; private functions
(define-private (min-val (a uint) (b uint))
  (if (<= a b) a b)
)
(define-private (is-sensor-owner (sensor-id uint) (caller principal))
  (match (map-get? sensors { sensor-id: sensor-id })
    sensor (is-eq (get owner sensor) caller)
    false
  )
)

(define-private (is-sensor-active (sensor-id uint))
  (match (map-get? sensors { sensor-id: sensor-id })
    sensor (is-eq (get status sensor) "active")
    false
  )
)

(define-private (calculate-alert-severity (temperature uint) (gas-level uint))
  (if (or (>= temperature temp-critical-threshold) (>= gas-level u9000))
    alert-critical
    (if (or (>= temperature temp-danger-threshold) (>= gas-level u7000))
      alert-high
      (if (or (>= temperature temp-warning-threshold) (>= gas-level u5000))
        alert-medium
        alert-low
      )
    )
  )
)

(define-private (should-trigger-alert (temperature uint) (gas-level uint))
  (or (>= temperature temp-warning-threshold) (>= gas-level u5000))
)

(define-private (update-daily-stats (temperature uint) (date uint))
  (let (
    (current-stats (default-to 
      { avg-temperature: u0, max-temperature: u0, min-temperature: u9999, total-readings: u0, alerts-generated: u0 }
      (map-get? daily-stats { date: date })
    ))
    (readings (+ (get total-readings current-stats) u1))
    (new-avg (/ (+ (* (get avg-temperature current-stats) (get total-readings current-stats)) temperature) readings))
  )
    (map-set daily-stats { date: date }
      {
        avg-temperature: new-avg,
        max-temperature: (if (> temperature (get max-temperature current-stats)) temperature (get max-temperature current-stats)),
        min-temperature: (if (< temperature (get min-temperature current-stats)) temperature (get min-temperature current-stats)),
        total-readings: readings,
        alerts-generated: (get alerts-generated current-stats)
      }
    )
  )
)

;; public functions

;; Register a new thermal sensor
(define-public (register-sensor (location (string-ascii 128)) (sensor-type (string-ascii 64)))
  (let (
    (sensor-id (var-get next-sensor-id))
  )
    (asserts! (> (len location) u0) err-invalid-sensor)
    (asserts! (> (len sensor-type) u0) err-invalid-sensor)
    
    (map-set sensors { sensor-id: sensor-id }
      {
        owner: tx-sender,
        location: location,
        sensor-type: sensor-type,
        status: "inactive",
        installation-date: stacks-block-height,
        last-maintenance: stacks-block-height,
        calibration-date: stacks-block-height
      }
    )
    
    (var-set next-sensor-id (+ sensor-id u1))
    (var-set total-sensors (+ (var-get total-sensors) u1))
    (ok sensor-id)
  )
)

;; Activate a registered sensor
(define-public (activate-sensor (sensor-id uint))
  (let (
    (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) err-not-found))
  )
    (asserts! (is-sensor-owner sensor-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status sensor) "inactive") err-invalid-sensor)
    
    (map-set sensors { sensor-id: sensor-id }
      (merge sensor { status: "active" })
    )
    
    (map-set authorized-sensors { sensor-id: sensor-id } { authorized: true })
    (var-set active-sensors (+ (var-get active-sensors) u1))
    (ok true)
  )
)

;; Submit thermal reading from sensor
(define-public (submit-reading (sensor-id uint) (temperature uint) (gas-concentration uint))
  (let (
    (reading-id (var-get next-reading-id))
    (current-date (/ stacks-block-height u144)) ;; Approximate daily blocks
  )
    (asserts! (is-sensor-active sensor-id) err-sensor-inactive)
    (asserts! (is-sensor-owner sensor-id tx-sender) err-owner-only)
    (asserts! (and (<= temperature u2000) (<= gas-concentration u10000)) err-invalid-reading)
    
    ;; Store the reading
    (map-set thermal-readings { reading-id: reading-id }
      {
        sensor-id: sensor-id,
        temperature: temperature,
        gas-concentration: gas-concentration,
        timestamp: stacks-block-height,
        location: (get location (unwrap-panic (map-get? sensors { sensor-id: sensor-id }))),
        validated: false
      }
    )
    
    ;; Update daily statistics
    (update-daily-stats temperature current-date)
    
    ;; Check for alert conditions
    (if (should-trigger-alert temperature gas-concentration)
      (begin
        (unwrap-panic (generate-alert sensor-id temperature gas-concentration))
        (var-set next-reading-id (+ reading-id u1))
        (ok { reading-id: reading-id, alert-triggered: true })
      )
      (begin
        (var-set next-reading-id (+ reading-id u1))
        (ok { reading-id: reading-id, alert-triggered: false })
      )
    )
  )
)

;; Generate alert for dangerous conditions
(define-public (generate-alert (sensor-id uint) (temperature uint) (gas-level uint))
  (let (
    (alert-id (var-get alert-count))
    (severity (calculate-alert-severity temperature gas-level))
  )
    (asserts! (is-sensor-active sensor-id) err-sensor-inactive)
    (asserts! (should-trigger-alert temperature gas-level) err-threshold-exceeded)
    
    (map-set alerts { alert-id: alert-id }
      {
        sensor-id: sensor-id,
        alert-type: "thermal-anomaly",
        severity: severity,
        temperature: temperature,
        gas-level: gas-level,
        timestamp: stacks-block-height,
        acknowledged: false,
        responder: none
      }
    )
    
    (var-set alert-count (+ alert-id u1))
    (ok alert-id)
  )
)

;; Acknowledge an alert
(define-public (acknowledge-alert (alert-id uint))
  (let (
    (alert (unwrap! (map-get? alerts { alert-id: alert-id }) err-not-found))
  )
    (asserts! (not (get acknowledged alert)) err-already-exists)
    
    (map-set alerts { alert-id: alert-id }
      (merge alert { acknowledged: true, responder: (some tx-sender) })
    )
    (ok true)
  )
)

;; Validate a thermal reading
(define-public (validate-reading (reading-id uint))
  (let (
    (reading (unwrap! (map-get? thermal-readings { reading-id: reading-id }) err-not-found))
    (sensor (unwrap! (map-get? sensors { sensor-id: (get sensor-id reading) }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get validated reading)) err-already-exists)
    
    (map-set thermal-readings { reading-id: reading-id }
      (merge reading { validated: true })
    )
    (ok true)
  )
)

;; Deactivate a sensor
(define-public (deactivate-sensor (sensor-id uint))
  (let (
    (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) err-not-found))
  )
    (asserts! (is-sensor-owner sensor-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status sensor) "active") err-invalid-sensor)
    
    (map-set sensors { sensor-id: sensor-id }
      (merge sensor { status: "inactive" })
    )
    
    (map-set authorized-sensors { sensor-id: sensor-id } { authorized: false })
    (var-set active-sensors (- (var-get active-sensors) u1))
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-sensor (sensor-id uint))
  (map-get? sensors { sensor-id: sensor-id })
)

(define-read-only (get-reading (reading-id uint))
  (map-get? thermal-readings { reading-id: reading-id })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? alerts { alert-id: alert-id })
)

(define-read-only (get-daily-stats (date uint))
  (map-get? daily-stats { date: date })
)

(define-read-only (get-system-stats)
  {
    total-sensors: (var-get total-sensors),
    active-sensors: (var-get active-sensors),
    total-alerts: (var-get alert-count),
    next-sensor-id: (var-get next-sensor-id),
    next-reading-id: (var-get next-reading-id)
  }
)
