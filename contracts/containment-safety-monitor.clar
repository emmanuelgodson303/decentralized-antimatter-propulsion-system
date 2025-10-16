
;; title: containment-safety-monitor
;; version: 1.0.0
;; summary: Monitor antimatter containment systems and safety protocols
;; description: Advanced containment safety monitoring system that prevents containment failures,
;;              tracks storage integrity, manages magnetic confinement, and ensures safe
;;              antimatter handling with emergency containment procedures

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-insufficient-access (err u204))
(define-constant err-containment-failure (err u205))
(define-constant err-emergency-shutdown (err u206))
(define-constant min-containment-integrity u90)
(define-constant critical-temperature-threshold u300)
(define-constant min-magnetic-field-strength u95)
(define-constant max-radiation-level u10)

;; data vars
(define-data-var total-containment-units uint u0)
(define-data-var active-monitoring-systems uint u0)
(define-data-var global-safety-level uint u99)
(define-data-var emergency-protocols-active bool false)
(define-data-var containment-incidents uint u0)
(define-data-var safety-officer principal contract-owner)

;; data maps
(define-map containment-units
  { unit-id: uint }
  {
    facility-operator: principal,
    containment-type: (string-ascii 32),
    antimatter-amount: uint,
    containment-integrity: uint,
    magnetic-field-strength: uint,
    storage-temperature: uint,
    radiation-level: uint,
    pressure-level: uint,
    last-inspection: uint,
    safety-status: (string-ascii 16),
    emergency-protocols: bool,
    containment-material: (string-ascii 32),
    installation-block: uint
  }
)

(define-map safety-monitoring
  { monitor-id: uint }
  {
    unit-id: uint,
    monitoring-timestamp: uint,
    containment-stability: uint,
    magnetic-confinement-status: bool,
    temperature-reading: uint,
    pressure-reading: uint,
    radiation-measurement: uint,
    structural-integrity: uint,
    alert-level: (string-ascii 16),
    automated-response: bool,
    technician: principal,
    inspection-notes: (string-ascii 128)
  }
)

(define-map emergency-protocols
  { protocol-id: uint }
  {
    protocol-name: (string-ascii 64),
    trigger-conditions: (string-ascii 128),
    response-procedures: (string-ascii 256),
    activation-threshold: uint,
    automatic-activation: bool,
    containment-shutdown: bool,
    evacuation-required: bool,
    notification-list: (list 10 principal),
    protocol-status: (string-ascii 16),
    last-activated: uint
  }
)

(define-map safety-incidents
  { incident-id: uint }
  {
    unit-id: uint,
    incident-type: (string-ascii 32),
    severity-level: uint,
    containment-breach: bool,
    radiation-leak: bool,
    magnetic-failure: bool,
    structural-damage: bool,
    incident-timestamp: uint,
    response-time: uint,
    resolution-status: (string-ascii 16),
    investigating-officer: principal,
    incident-report: (string-ascii 256)
  }
)

(define-map technician-certifications
  { technician: principal }
  {
    certification-level: uint,
    specialization: (string-ascii 64),
    safety-clearance: uint,
    training-completion: uint,
    inspection-count: uint,
    incident-response_count: uint,
    certification-expiry: uint,
    active-status: bool,
    emergency-responder: bool,
    supervisor-authorization: bool
  }
)

;; public functions

;; Register containment unit
(define-public (register-containment-unit
    (containment-type (string-ascii 32))
    (antimatter-amount uint)
    (containment-material (string-ascii 32))
    (initial-safety-rating uint)
  )
  (let
    (
      (unit-id (+ (var-get total-containment-units) u1))
      (facility-operator tx-sender)
    )
    (asserts! (> (len containment-type) u0) err-invalid-input)
    (asserts! (> antimatter-amount u0) err-invalid-input)
    (asserts! (> (len containment-material) u0) err-invalid-input)
    (asserts! (<= initial-safety-rating u100) err-invalid-input)
    
    (map-set containment-units
      { unit-id: unit-id }
      {
        facility-operator: facility-operator,
        containment-type: containment-type,
        antimatter-amount: antimatter-amount,
        containment-integrity: u100,
        magnetic-field-strength: u100,
        storage-temperature: u273,
        radiation-level: u0,
        pressure-level: u100,
        last-inspection: block-height,
        safety-status: "operational",
        emergency-protocols: true,
        containment-material: containment-material,
        installation-block: block-height
      }
    )
    
    (var-set total-containment-units unit-id)
    (ok unit-id)
  )
)

;; Conduct safety monitoring
(define-public (conduct-safety-monitoring
    (unit-id uint)
    (containment-stability uint)
    (temperature-reading uint)
    (pressure-reading uint)
    (radiation-measurement uint)
    (inspection-notes (string-ascii 128))
  )
  (let
    (
      (monitor-id (+ (var-get total-containment-units) u200))
      (technician tx-sender)
      (containment-unit (unwrap! (map-get? containment-units { unit-id: unit-id }) err-not-found))
    )
    (asserts! (or (is-eq technician (get facility-operator containment-unit)) 
                  (is-some (map-get? technician-certifications { technician: technician }))) err-insufficient-access)
    (asserts! (<= containment-stability u100) err-invalid-input)
    (asserts! (< radiation-measurement u50) err-invalid-input)
    
    ;; Check for critical conditions
    (asserts! (>= containment-stability min-containment-integrity) err-containment-failure)
    (asserts! (< temperature-reading critical-temperature-threshold) err-containment-failure)
    (asserts! (<= radiation-measurement max-radiation-level) err-containment-failure)
    
    (map-set safety-monitoring
      { monitor-id: monitor-id }
      {
        unit-id: unit-id,
        monitoring-timestamp: block-height,
        containment-stability: containment-stability,
        magnetic-confinement-status: (>= containment-stability min-containment-integrity),
        temperature-reading: temperature-reading,
        pressure-reading: pressure-reading,
        radiation-measurement: radiation-measurement,
        structural-integrity: containment-stability,
        alert-level: (determine-alert-level containment-stability temperature-reading radiation-measurement),
        automated-response: false,
        technician: technician,
        inspection-notes: inspection-notes
      }
    )
    
    ;; Update containment unit status
    (map-set containment-units
      { unit-id: unit-id }
      (merge containment-unit {
        containment-integrity: containment-stability,
        storage-temperature: temperature-reading,
        radiation-level: radiation-measurement,
        pressure-level: pressure-reading,
        last-inspection: block-height
      })
    )
    
    (ok monitor-id)
  )
)

;; Activate emergency protocol
(define-public (activate-emergency-protocol
    (unit-id uint)
    (protocol-id uint)
    (manual-override bool)
  )
  (let
    (
      (containment-unit (unwrap! (map-get? containment-units { unit-id: unit-id }) err-not-found))
      (protocol (unwrap! (map-get? emergency-protocols { protocol-id: protocol-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get facility-operator containment-unit))
                  (is-eq tx-sender (var-get safety-officer))
                  (is-eq tx-sender contract-owner)) err-insufficient-access)
    
    ;; Update containment unit to emergency status
    (map-set containment-units
      { unit-id: unit-id }
      (merge containment-unit {
        safety-status: "emergency",
        emergency-protocols: true
      })
    )
    
    ;; Update protocol activation
    (map-set emergency-protocols
      { protocol-id: protocol-id }
      (merge protocol {
        protocol-status: "active",
        last-activated: block-height
      })
    )
    
    ;; If containment shutdown required
    (if (get containment-shutdown protocol)
      (unwrap-panic (emergency-containment-shutdown unit-id))
      true
    )
    
    (var-set emergency-protocols-active true)
    (ok true)
  )
)

;; Report safety incident
(define-public (report-safety-incident
    (unit-id uint)
    (incident-type (string-ascii 32))
    (severity-level uint)
    (containment-breach bool)
    (radiation-leak bool)
    (incident-report (string-ascii 256))
  )
  (let
    (
      (incident-id (+ (var-get containment-incidents) u1))
      (investigating-officer tx-sender)
    )
    (asserts! (is-some (map-get? containment-units { unit-id: unit-id })) err-not-found)
    (asserts! (> (len incident-type) u0) err-invalid-input)
    (asserts! (<= severity-level u10) err-invalid-input)
    (asserts! (> (len incident-report) u0) err-invalid-input)
    
    (map-set safety-incidents
      { incident-id: incident-id }
      {
        unit-id: unit-id,
        incident-type: incident-type,
        severity-level: severity-level,
        containment-breach: containment-breach,
        radiation-leak: radiation-leak,
        magnetic-failure: false,
        structural-damage: (>= severity-level u7),
        incident-timestamp: block-height,
        response-time: u0,
        resolution-status: "investigating",
        investigating-officer: investigating-officer,
        incident-report: incident-report
      }
    )
    
    (var-set containment-incidents incident-id)
    
    ;; Auto-activate emergency protocols for severe incidents
    (if (>= severity-level u8)
      (begin
        (var-set emergency-protocols-active true)
        (var-set global-safety-level (- (var-get global-safety-level) (* severity-level u5)))
      )
      true
    )
    
    (ok incident-id)
  )
)

;; Certify technician
(define-public (certify-technician
    (technician principal)
    (certification-level uint)
    (specialization (string-ascii 64))
    (safety-clearance uint)
  )
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= certification-level u10) err-invalid-input)
    (asserts! (> (len specialization) u0) err-invalid-input)
    (asserts! (<= safety-clearance u100) err-invalid-input)
    
    (map-set technician-certifications
      { technician: technician }
      {
        certification-level: certification-level,
        specialization: specialization,
        safety-clearance: safety-clearance,
        training-completion: block-height,
        inspection-count: u0,
        incident-response_count: u0,
        certification-expiry: (+ block-height u1000),
        active-status: true,
        emergency-responder: (>= certification-level u7),
        supervisor-authorization: (>= certification-level u8)
      }
    )
    
    (ok true)
  )
)

;; Create emergency protocol
(define-public (create-emergency-protocol
    (protocol-name (string-ascii 64))
    (trigger-conditions (string-ascii 128))
    (response-procedures (string-ascii 256))
    (activation-threshold uint)
  )
  (let
    (
      (protocol-id (+ (var-get total-containment-units) u300))
    )
    (asserts! (or (is-eq tx-sender contract-owner) 
                  (is-eq tx-sender (var-get safety-officer))) err-insufficient-access)
    (asserts! (> (len protocol-name) u0) err-invalid-input)
    (asserts! (> (len trigger-conditions) u0) err-invalid-input)
    (asserts! (<= activation-threshold u100) err-invalid-input)
    
    (map-set emergency-protocols
      { protocol-id: protocol-id }
      {
        protocol-name: protocol-name,
        trigger-conditions: trigger-conditions,
        response-procedures: response-procedures,
        activation-threshold: activation-threshold,
        automatic-activation: true,
        containment-shutdown: (>= activation-threshold u90),
        evacuation-required: (>= activation-threshold u95),
        notification-list: (list contract-owner),
        protocol-status: "standby",
        last-activated: u0
      }
    )
    
    (ok protocol-id)
  )
)

;; read only functions

;; Get containment unit status
(define-read-only (get-containment-unit (unit-id uint))
  (map-get? containment-units { unit-id: unit-id })
)

;; Get monitoring data
(define-read-only (get-monitoring-data (monitor-id uint))
  (map-get? safety-monitoring { monitor-id: monitor-id })
)

;; Get emergency protocol
(define-read-only (get-emergency-protocol (protocol-id uint))
  (map-get? emergency-protocols { protocol-id: protocol-id })
)

;; Get safety incident
(define-read-only (get-safety-incident (incident-id uint))
  (map-get? safety-incidents { incident-id: incident-id })
)

;; Get technician certification
(define-read-only (get-technician-certification (technician principal))
  (map-get? technician-certifications { technician: technician })
)

;; Get platform safety stats
(define-read-only (get-safety-statistics)
  {
    total-containment-units: (var-get total-containment-units),
    active-monitoring-systems: (var-get active-monitoring-systems),
    global-safety-level: (var-get global-safety-level),
    emergency-protocols-active: (var-get emergency-protocols-active),
    containment-incidents: (var-get containment-incidents),
    safety-officer: (var-get safety-officer)
  }
)

;; Check containment safety level
(define-read-only (check-containment-safety
    (unit-id uint)
  )
  (match (map-get? containment-units { unit-id: unit-id })
    unit
    {
      safety-compliant: (and 
        (>= (get containment-integrity unit) min-containment-integrity)
        (< (get storage-temperature unit) critical-temperature-threshold)
        (<= (get radiation-level unit) max-radiation-level)
      ),
      integrity-level: (get containment-integrity unit),
      temperature-status: (< (get storage-temperature unit) critical-temperature-threshold),
      radiation-safe: (<= (get radiation-level unit) max-radiation-level),
      emergency-ready: (get emergency-protocols unit)
    }
    {
      safety-compliant: false,
      integrity-level: u0,
      temperature-status: false,
      radiation-safe: false,
      emergency-ready: false
    }
  )
)

;; private functions

;; Emergency containment shutdown
(define-private (emergency-containment-shutdown (unit-id uint))
  (begin
    (match (map-get? containment-units { unit-id: unit-id })
      unit (map-set containment-units
        { unit-id: unit-id }
        (merge unit {
          safety-status: "shutdown",
          magnetic-field-strength: u0,
          emergency-protocols: true
        })
      )
      false
    )
    (ok true)
  )
)

;; Determine alert level based on readings
(define-private (determine-alert-level
    (integrity uint)
    (temperature uint)
    (radiation uint)
  )
  (if (or (< integrity u95) (> temperature u280) (> radiation u5))
    "critical"
    (if (or (< integrity u98) (> temperature u275) (> radiation u3))
      "high"
      "normal"
    )
  )
)

