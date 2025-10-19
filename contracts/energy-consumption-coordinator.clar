;; Energy Consumption Coordinator
;; Coordinate building energy consumption and optimization strategies, manage smart building systems,
;; optimize HVAC operations, control lighting systems, and minimize energy usage

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_BUILDING (err u101))
(define-constant ERR_BUILDING_EXISTS (err u102))
(define-constant ERR_BUILDING_NOT_FOUND (err u103))
(define-constant ERR_INVALID_SYSTEM (err u104))
(define-constant ERR_SYSTEM_NOT_FOUND (err u105))
(define-constant ERR_INVALID_READING (err u106))

;; Data structures
(define-map building-systems
  { building-id: uint }
  {
    building-name: (string-ascii 100),
    address: (string-ascii 200),
    system-type: (string-ascii 50),
    capacity-kwh: uint,
    baseline-consumption: uint,
    target-reduction: uint,
    current-consumption: uint,
    optimization-status: (string-ascii 20),
    manager: principal,
    last-updated: uint,
    active: bool
  }
)

(define-map hvac-systems
  { system-id: uint }
  {
    building-id: uint,
    zone-name: (string-ascii 50),
    temperature-setpoint: uint,
    current-temperature: uint,
    energy-consumption: uint,
    efficiency-rating: uint,
    auto-optimization: bool,
    schedule-active: bool,
    last-maintenance: uint,
    performance-score: uint
  }
)

(define-map lighting-systems
  { light-id: uint }
  {
    building-id: uint,
    zone-name: (string-ascii 50),
    light-type: (string-ascii 30),
    brightness-level: uint,
    energy-usage: uint,
    occupancy-controlled: bool,
    daylight-harvesting: bool,
    schedule-enabled: bool,
    energy-savings: uint,
    status: (string-ascii 20)
  }
)

(define-map energy-readings
  { reading-id: uint }
  {
    building-id: uint,
    timestamp: uint,
    total-consumption: uint,
    hvac-consumption: uint,
    lighting-consumption: uint,
    other-consumption: uint,
    peak-demand: uint,
    cost-per-kwh: uint,
    total-cost: uint,
    recorded-by: principal
  }
)

(define-map demand-response-events
  { event-id: uint }
  {
    building-id: uint,
    event-type: (string-ascii 50),
    start-time: uint,
    duration-hours: uint,
    requested-reduction: uint,
    actual-reduction: uint,
    incentive-amount: uint,
    participation-status: (string-ascii 20),
    compliance-score: uint
  }
)

(define-map building-managers principal bool)

;; Data variables
(define-data-var next-building-id uint u1)
(define-data-var next-system-id uint u1)
(define-data-var next-light-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var total-buildings uint u0)
(define-data-var total-energy-saved uint u0)
(define-data-var current-timestamp uint u0)

;; Authorization functions
(define-public (authorize-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set building-managers manager true))
  )
)

(define-public (revoke-manager (manager principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set building-managers manager false))
  )
)

(define-read-only (is-authorized-manager (manager principal))
  (default-to false (map-get? building-managers manager))
)

;; Building management functions
(define-public (register-building
  (building-name (string-ascii 100))
  (address (string-ascii 200))
  (system-type (string-ascii 50))
  (capacity-kwh uint)
  (baseline-consumption uint)
  (target-reduction uint)
)
  (let
    (
      (building-id (var-get next-building-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> capacity-kwh u0) ERR_INVALID_BUILDING)
    (asserts! (is-none (map-get? building-systems { building-id: building-id })) ERR_BUILDING_EXISTS)
    
    (map-set building-systems
      { building-id: building-id }
      {
        building-name: building-name,
        address: address,
        system-type: system-type,
        capacity-kwh: capacity-kwh,
        baseline-consumption: baseline-consumption,
        target-reduction: target-reduction,
        current-consumption: baseline-consumption,
        optimization-status: "initializing",
        manager: tx-sender,
        last-updated: current-time,
        active: true
      }
    )
    
    (var-set next-building-id (+ building-id u1))
    (var-set total-buildings (+ (var-get total-buildings) u1))
    (var-set current-timestamp current-time)
    
    (ok building-id)
  )
)

(define-public (add-hvac-system
  (building-id uint)
  (zone-name (string-ascii 50))
  (temperature-setpoint uint)
  (efficiency-rating uint)
)
  (let
    (
      (system-id (var-get next-system-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? building-systems { building-id: building-id })) ERR_BUILDING_NOT_FOUND)
    (asserts! (and (>= temperature-setpoint u60) (<= temperature-setpoint u80)) ERR_INVALID_SYSTEM)
    
    (map-set hvac-systems
      { system-id: system-id }
      {
        building-id: building-id,
        zone-name: zone-name,
        temperature-setpoint: temperature-setpoint,
        current-temperature: temperature-setpoint,
        energy-consumption: u0,
        efficiency-rating: efficiency-rating,
        auto-optimization: true,
        schedule-active: false,
        last-maintenance: current-time,
        performance-score: u100
      }
    )
    
    (var-set next-system-id (+ system-id u1))
    (var-set current-timestamp current-time)
    
    (ok system-id)
  )
)

(define-public (add-lighting-system
  (building-id uint)
  (zone-name (string-ascii 50))
  (light-type (string-ascii 30))
  (brightness-level uint)
)
  (let
    (
      (light-id (var-get next-light-id))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? building-systems { building-id: building-id })) ERR_BUILDING_NOT_FOUND)
    (asserts! (and (>= brightness-level u0) (<= brightness-level u100)) ERR_INVALID_SYSTEM)
    
    (map-set lighting-systems
      { light-id: light-id }
      {
        building-id: building-id,
        zone-name: zone-name,
        light-type: light-type,
        brightness-level: brightness-level,
        energy-usage: u0,
        occupancy-controlled: true,
        daylight-harvesting: true,
        schedule-enabled: true,
        energy-savings: u0,
        status: "active"
      }
    )
    
    (var-set next-light-id (+ light-id u1))
    
    (ok light-id)
  )
)

(define-public (record-energy-reading
  (building-id uint)
  (total-consumption uint)
  (hvac-consumption uint)
  (lighting-consumption uint)
  (other-consumption uint)
  (peak-demand uint)
  (cost-per-kwh uint)
)
  (let
    (
      (reading-id (var-get next-reading-id))
      (current-time (+ (var-get current-timestamp) u1))
      (total-cost (* total-consumption cost-per-kwh))
      (building-data (unwrap! (map-get? building-systems { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> total-consumption u0) ERR_INVALID_READING)
    
    ;; Record energy reading
    (map-set energy-readings
      { reading-id: reading-id }
      {
        building-id: building-id,
        timestamp: current-time,
        total-consumption: total-consumption,
        hvac-consumption: hvac-consumption,
        lighting-consumption: lighting-consumption,
        other-consumption: other-consumption,
        peak-demand: peak-demand,
        cost-per-kwh: cost-per-kwh,
        total-cost: total-cost,
        recorded-by: tx-sender
      }
    )
    
    ;; Update building current consumption
    (map-set building-systems
      { building-id: building-id }
      (merge building-data {
        current-consumption: total-consumption,
        last-updated: current-time
      })
    )
    
    ;; Calculate and update energy savings
    (let
      (
        (baseline (get baseline-consumption building-data))
        (savings (if (> baseline total-consumption) (- baseline total-consumption) u0))
      )
      (var-set total-energy-saved (+ (var-get total-energy-saved) savings))
    )
    
    (var-set next-reading-id (+ reading-id u1))
    (var-set current-timestamp current-time)
    
    (ok reading-id)
  )
)

(define-public (optimize-hvac-system
  (system-id uint)
  (new-setpoint uint)
  (optimization-mode (string-ascii 20))
)
  (let
    (
      (system-data (unwrap! (map-get? hvac-systems { system-id: system-id }) ERR_SYSTEM_NOT_FOUND))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (and (>= new-setpoint u60) (<= new-setpoint u80)) ERR_INVALID_SYSTEM)
    
    (map-set hvac-systems
      { system-id: system-id }
      (merge system-data {
        temperature-setpoint: new-setpoint,
        auto-optimization: (is-eq optimization-mode "auto"),
        performance-score: (calculate-hvac-performance system-id new-setpoint)
      })
    )
    
    (var-set current-timestamp current-time)
    
    (ok true)
  )
)

(define-public (participate-demand-response
  (building-id uint)
  (event-type (string-ascii 50))
  (duration-hours uint)
  (requested-reduction uint)
  (incentive-amount uint)
)
  (let
    (
      (event-id (var-get next-event-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-manager tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? building-systems { building-id: building-id })) ERR_BUILDING_NOT_FOUND)
    (asserts! (> requested-reduction u0) ERR_INVALID_READING)
    
    (map-set demand-response-events
      { event-id: event-id }
      {
        building-id: building-id,
        event-type: event-type,
        start-time: current-time,
        duration-hours: duration-hours,
        requested-reduction: requested-reduction,
        actual-reduction: u0,
        incentive-amount: incentive-amount,
        participation-status: "registered",
        compliance-score: u0
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (var-set current-timestamp current-time)
    
    (ok event-id)
  )
)

;; Helper functions
(define-private (calculate-hvac-performance (system-id uint) (setpoint uint))
  (let
    (
      (base-efficiency u100)
      (temp-adjustment (if (> setpoint u72) (- setpoint u72) u0))
    )
    (if (> temp-adjustment u0)
      (- base-efficiency (* temp-adjustment u2))
      base-efficiency
    )
  )
)

;; Read-only functions
(define-read-only (get-building-system (building-id uint))
  (map-get? building-systems { building-id: building-id })
)

(define-read-only (get-hvac-system (system-id uint))
  (map-get? hvac-systems { system-id: system-id })
)

(define-read-only (get-lighting-system (light-id uint))
  (map-get? lighting-systems { light-id: light-id })
)

(define-read-only (get-energy-reading (reading-id uint))
  (map-get? energy-readings { reading-id: reading-id })
)

(define-read-only (get-demand-response-event (event-id uint))
  (map-get? demand-response-events { event-id: event-id })
)

(define-read-only (get-system-stats)
  {
    total-buildings: (var-get total-buildings),
    total-energy-saved: (var-get total-energy-saved),
    next-building-id: (var-get next-building-id),
    next-system-id: (var-get next-system-id),
    next-reading-id: (var-get next-reading-id)
  }
)

(define-read-only (calculate-energy-efficiency (baseline uint) (current uint))
  (if (and (> baseline u0) (> baseline current))
    (/ (* (- baseline current) u100) baseline)
    u0
  )
)

