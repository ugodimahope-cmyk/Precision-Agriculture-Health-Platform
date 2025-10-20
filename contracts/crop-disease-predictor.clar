;; Crop Disease Predictor Contract
;; Computer vision and weather data analysis for early disease detection and targeted treatment

;; Data structures
(define-map crop-fields
  { field-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    crop-type: (string-ascii 50),
    variety: (string-ascii 50),
    planting-date: uint,
    area-hectares: uint,
    growth-stage: (string-ascii 30),
    created-at: uint
  }
)

(define-map disease-detections
  { detection-id: uint }
  {
    field-id: uint,
    image-hash: (string-ascii 64),
    disease-type: (string-ascii 50),
    confidence-level: uint,
    severity-score: uint,
    affected-area: uint,
    detection-date: uint,
    detected-by: principal,
    verified: bool
  }
)

(define-map weather-data
  { weather-id: uint }
  {
    field-id: uint,
    temperature-avg: uint,
    humidity: uint,
    rainfall: uint,
    wind-speed: uint,
    uv-index: uint,
    date: uint,
    recorded-by: principal
  }
)

(define-map disease-predictions
  { prediction-id: uint }
  {
    field-id: uint,
    disease-type: (string-ascii 50),
    risk-level: uint,
    probability: uint,
    contributing-factors: (string-ascii 200),
    recommended-action: (string-ascii 200),
    prediction-date: uint,
    valid-until: uint,
    generated-by: principal
  }
)

(define-map treatments
  { treatment-id: uint }
  {
    field-id: uint,
    detection-id: uint,
    treatment-type: (string-ascii 50),
    pesticide-name: (string-ascii 50),
    application-method: (string-ascii 30),
    dosage: uint,
    coverage-area: uint,
    application-date: uint,
    cost: uint,
    applied-by: principal,
    effectiveness-score: uint
  }
)

(define-map disease-history
  { history-id: uint }
  {
    field-id: uint,
    season: (string-ascii 20),
    disease-type: (string-ascii 50),
    outbreak-severity: uint,
    treatment-success: bool,
    yield-impact: uint,
    recorded-at: uint
  }
)

(define-map monitoring-alerts
  { alert-id: uint }
  {
    field-id: uint,
    alert-type: (string-ascii 50),
    priority: (string-ascii 10),
    message: (string-ascii 200),
    conditions: (string-ascii 100),
    created-at: uint,
    acknowledged: bool,
    resolved: bool
  }
)

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-FIELD-NOT-FOUND (err u201))
(define-constant ERR-DETECTION-NOT-FOUND (err u202))
(define-constant ERR-INVALID-DATA (err u203))
(define-constant ERR-PREDICTION-NOT-FOUND (err u204))
(define-constant ERR-TREATMENT-NOT-FOUND (err u205))
(define-constant ERR-ALERT-NOT-FOUND (err u206))
(define-constant MAX-CONFIDENCE u100)
(define-constant MAX-SEVERITY u10)
(define-constant MAX-RISK-LEVEL u5)

;; Variables
(define-data-var next-field-id uint u1)
(define-data-var next-detection-id uint u1)
(define-data-var next-weather-id uint u1)
(define-data-var next-prediction-id uint u1)
(define-data-var next-treatment-id uint u1)
(define-data-var next-history-id uint u1)
(define-data-var next-alert-id uint u1)

;; Public functions
(define-public (register-field (location (string-ascii 100)) (crop-type (string-ascii 50)) (variety (string-ascii 50)) (planting-date uint) (area-hectares uint) (growth-stage (string-ascii 30)))
  (let
    ((field-id (var-get next-field-id)))
    (map-set crop-fields
      { field-id: field-id }
      {
        owner: tx-sender,
        location: location,
        crop-type: crop-type,
        variety: variety,
        planting-date: planting-date,
        area-hectares: area-hectares,
        growth-stage: growth-stage,
        created-at: stacks-block-height
      }
    )
    (var-set next-field-id (+ field-id u1))
    (ok field-id)
  )
)

(define-public (record-disease-detection (field-id uint) (image-hash (string-ascii 64)) (disease-type (string-ascii 50)) (confidence-level uint) (severity-score uint) (affected-area uint))
  (let
    ((detection-id (var-get next-detection-id))
     (field (map-get? crop-fields { field-id: field-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner (unwrap-panic field))) ERR-NOT-AUTHORIZED)
    (asserts! (<= confidence-level MAX-CONFIDENCE) ERR-INVALID-DATA)
    (asserts! (<= severity-score MAX-SEVERITY) ERR-INVALID-DATA)
    (map-set disease-detections
      { detection-id: detection-id }
      {
        field-id: field-id,
        image-hash: image-hash,
        disease-type: disease-type,
        confidence-level: confidence-level,
        severity-score: severity-score,
        affected-area: affected-area,
        detection-date: stacks-block-height,
        detected-by: tx-sender,
        verified: false
      }
    )
    (var-set next-detection-id (+ detection-id u1))
    (ok detection-id)
  )
)

(define-public (record-weather-data (field-id uint) (temperature-avg uint) (humidity uint) (rainfall uint) (wind-speed uint) (uv-index uint))
  (let
    ((weather-id (var-get next-weather-id))
     (field (map-get? crop-fields { field-id: field-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner (unwrap-panic field))) ERR-NOT-AUTHORIZED)
    (asserts! (and (<= humidity u100) (<= uv-index u12)) ERR-INVALID-DATA)
    (map-set weather-data
      { weather-id: weather-id }
      {
        field-id: field-id,
        temperature-avg: temperature-avg,
        humidity: humidity,
        rainfall: rainfall,
        wind-speed: wind-speed,
        uv-index: uv-index,
        date: stacks-block-height,
        recorded-by: tx-sender
      }
    )
    (var-set next-weather-id (+ weather-id u1))
    (ok weather-id)
  )
)

(define-public (generate-disease-prediction (field-id uint) (disease-type (string-ascii 50)) (risk-level uint) (probability uint) (contributing-factors (string-ascii 200)) (recommended-action (string-ascii 200)) (valid-until uint))
  (let
    ((prediction-id (var-get next-prediction-id))
     (field (map-get? crop-fields { field-id: field-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner (unwrap-panic field))) ERR-NOT-AUTHORIZED)
    (asserts! (<= risk-level MAX-RISK-LEVEL) ERR-INVALID-DATA)
    (asserts! (<= probability u100) ERR-INVALID-DATA)
    (map-set disease-predictions
      { prediction-id: prediction-id }
      {
        field-id: field-id,
        disease-type: disease-type,
        risk-level: risk-level,
        probability: probability,
        contributing-factors: contributing-factors,
        recommended-action: recommended-action,
        prediction-date: stacks-block-height,
        valid-until: valid-until,
        generated-by: tx-sender
      }
    )
    (var-set next-prediction-id (+ prediction-id u1))
    (ok prediction-id)
  )
)

(define-public (apply-treatment (field-id uint) (detection-id uint) (treatment-type (string-ascii 50)) (pesticide-name (string-ascii 50)) (application-method (string-ascii 30)) (dosage uint) (coverage-area uint) (cost uint))
  (let
    ((treatment-id (var-get next-treatment-id))
     (field (map-get? crop-fields { field-id: field-id }))
     (detection (map-get? disease-detections { detection-id: detection-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (asserts! (is-some detection) ERR-DETECTION-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner (unwrap-panic field))) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq field-id (get field-id (unwrap-panic detection))) ERR-NOT-AUTHORIZED)
    (map-set treatments
      { treatment-id: treatment-id }
      {
        field-id: field-id,
        detection-id: detection-id,
        treatment-type: treatment-type,
        pesticide-name: pesticide-name,
        application-method: application-method,
        dosage: dosage,
        coverage-area: coverage-area,
        application-date: stacks-block-height,
        cost: cost,
        applied-by: tx-sender,
        effectiveness-score: u0
      }
    )
    (var-set next-treatment-id (+ treatment-id u1))
    (ok treatment-id)
  )
)

(define-public (update-treatment-effectiveness (treatment-id uint) (effectiveness-score uint))
  (let
    ((treatment (map-get? treatments { treatment-id: treatment-id })))
    (asserts! (is-some treatment) ERR-TREATMENT-NOT-FOUND)
    (asserts! (is-eq tx-sender (get applied-by (unwrap-panic treatment))) ERR-NOT-AUTHORIZED)
    (asserts! (<= effectiveness-score u100) ERR-INVALID-DATA)
    (map-set treatments
      { treatment-id: treatment-id }
      (merge (unwrap-panic treatment) { effectiveness-score: effectiveness-score })
    )
    (ok true)
  )
)

(define-public (record-historical-data (field-id uint) (season (string-ascii 20)) (disease-type (string-ascii 50)) (outbreak-severity uint) (treatment-success bool) (yield-impact uint))
  (let
    ((history-id (var-get next-history-id))
     (field (map-get? crop-fields { field-id: field-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (asserts! (is-eq tx-sender (get owner (unwrap-panic field))) ERR-NOT-AUTHORIZED)
    (asserts! (<= outbreak-severity u10) ERR-INVALID-DATA)
    (map-set disease-history
      { history-id: history-id }
      {
        field-id: field-id,
        season: season,
        disease-type: disease-type,
        outbreak-severity: outbreak-severity,
        treatment-success: treatment-success,
        yield-impact: yield-impact,
        recorded-at: stacks-block-height
      }
    )
    (var-set next-history-id (+ history-id u1))
    (ok history-id)
  )
)

(define-public (create-monitoring-alert (field-id uint) (alert-type (string-ascii 50)) (priority (string-ascii 10)) (message (string-ascii 200)) (conditions (string-ascii 100)))
  (let
    ((alert-id (var-get next-alert-id))
     (field (map-get? crop-fields { field-id: field-id })))
    (asserts! (is-some field) ERR-FIELD-NOT-FOUND)
    (map-set monitoring-alerts
      { alert-id: alert-id }
      {
        field-id: field-id,
        alert-type: alert-type,
        priority: priority,
        message: message,
        conditions: conditions,
        created-at: stacks-block-height,
        acknowledged: false,
        resolved: false
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

(define-public (acknowledge-alert (alert-id uint))
  (let
    ((alert (map-get? monitoring-alerts { alert-id: alert-id }))
     (field-id (get field-id (unwrap! alert ERR-ALERT-NOT-FOUND)))
     (field (unwrap! (map-get? crop-fields { field-id: field-id }) ERR-FIELD-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner field)) ERR-NOT-AUTHORIZED)
    (map-set monitoring-alerts
      { alert-id: alert-id }
      (merge alert { acknowledged: true })
    )
    (ok true)
  )
)

(define-public (resolve-alert (alert-id uint))
  (let
    ((alert (map-get? monitoring-alerts { alert-id: alert-id }))
     (field-id (get field-id (unwrap! alert ERR-ALERT-NOT-FOUND)))
     (field (unwrap! (map-get? crop-fields { field-id: field-id }) ERR-FIELD-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner field)) ERR-NOT-AUTHORIZED)
    (map-set monitoring-alerts
      { alert-id: alert-id }
      (merge alert { resolved: true })
    )
    (ok true)
  )
)

(define-public (verify-detection (detection-id uint))
  (let
    ((detection (map-get? disease-detections { detection-id: detection-id })))
    (asserts! (is-some detection) ERR-DETECTION-NOT-FOUND)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set disease-detections
      { detection-id: detection-id }
      (merge (unwrap-panic detection) { verified: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-field (field-id uint))
  (map-get? crop-fields { field-id: field-id })
)

(define-read-only (get-detection (detection-id uint))
  (map-get? disease-detections { detection-id: detection-id })
)

(define-read-only (get-weather-data (weather-id uint))
  (map-get? weather-data { weather-id: weather-id })
)

(define-read-only (get-prediction (prediction-id uint))
  (map-get? disease-predictions { prediction-id: prediction-id })
)

(define-read-only (get-treatment (treatment-id uint))
  (map-get? treatments { treatment-id: treatment-id })
)

(define-read-only (get-historical-data (history-id uint))
  (map-get? disease-history { history-id: history-id })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? monitoring-alerts { alert-id: alert-id })
)

(define-read-only (calculate-risk-score (temperature-avg uint) (humidity uint) (rainfall uint) (historical-severity uint))
  (let
    ((temp-factor (if (and (>= temperature-avg u20) (<= temperature-avg u30)) u2 u1))
     (humidity-factor (if (>= humidity u80) u2 u1))
     (rain-factor (if (>= rainfall u50) u2 u1))
     (history-factor (if (>= historical-severity u5) u2 u1)))
    (+ temp-factor humidity-factor rain-factor history-factor)
  )
)

(define-read-only (get-field-statistics (field-id uint))
  (ok field-id)
)

;; Private functions
(define-private (is-field-owner (field-id uint) (user principal))
  (match (map-get? crop-fields { field-id: field-id })
    field (is-eq user (get owner field))
    false
  )
)