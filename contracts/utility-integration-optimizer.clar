;; Utility Integration Optimizer
;; Optimize building integration with utility systems, manage demand response participation,
;; coordinate peak load reduction, track energy savings, and maximize cost benefits

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_UTILITY (err u101))
(define-constant ERR_UTILITY_EXISTS (err u102))
(define-constant ERR_UTILITY_NOT_FOUND (err u103))
(define-constant ERR_INVALID_PROGRAM (err u104))
(define-constant ERR_PROGRAM_NOT_FOUND (err u105))
(define-constant ERR_INVALID_SAVINGS (err u106))

;; Data structures
(define-map utility-connections
  { connection-id: uint }
  {
    building-id: uint,
    utility-provider: (string-ascii 100),
    service-type: (string-ascii 50),
    rate-structure: (string-ascii 30),
    base-rate: uint,
    peak-rate: uint,
    off-peak-rate: uint,
    connection-status: (string-ascii 20),
    integration-level: uint,
    last-sync: uint,
    active: bool
  }
)

(define-map demand-response-programs
  { program-id: uint }
  {
    utility-provider: (string-ascii 100),
    program-name: (string-ascii 100),
    program-type: (string-ascii 50),
    incentive-rate: uint,
    minimum-reduction: uint,
    maximum-duration: uint,
    participation-requirements: (string-ascii 200),
    enrollment-deadline: uint,
    program-status: (string-ascii 20),
    total-participants: uint
  }
)

(define-map peak-load-events
  { load-event-id: uint }
  {
    building-id: uint,
    utility-provider: (string-ascii 100),
    event-date: uint,
    peak-time-start: uint,
    peak-time-end: uint,
    baseline-demand: uint,
    actual-demand: uint,
    demand-reduction: uint,
    cost-avoidance: uint,
    performance-score: uint
  }
)

(define-map energy-savings-tracking
  { savings-id: uint }
  {
    building-id: uint,
    tracking-period: (string-ascii 20),
    period-start: uint,
    period-end: uint,
    baseline-consumption: uint,
    actual-consumption: uint,
    energy-saved: uint,
    cost-savings: uint,
    carbon-reduction: uint,
    verified: bool,
    verified-by: principal
  }
)

(define-map cost-benefit-analysis
  { analysis-id: uint }
  {
    building-id: uint,
    analysis-period: (string-ascii 20),
    total-energy-costs: uint,
    optimization-savings: uint,
    demand-response-earnings: uint,
    infrastructure-costs: uint,
    net-benefits: uint,
    roi-percentage: uint,
    payback-period: uint,
    analysis-date: uint
  }
)

(define-map authorized-optimizers principal bool)

;; Data variables
(define-data-var next-connection-id uint u1)
(define-data-var next-program-id uint u1)
(define-data-var next-load-event-id uint u1)
(define-data-var next-savings-id uint u1)
(define-data-var next-analysis-id uint u1)
(define-data-var total-connections uint u0)
(define-data-var total-cost-savings uint u0)
(define-data-var current-timestamp uint u0)

;; Authorization functions
(define-public (authorize-optimizer (optimizer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-optimizers optimizer true))
  )
)

(define-public (revoke-optimizer (optimizer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ok (map-set authorized-optimizers optimizer false))
  )
)

(define-read-only (is-authorized-optimizer (optimizer principal))
  (default-to false (map-get? authorized-optimizers optimizer))
)

;; Utility connection management
(define-public (establish-utility-connection
  (building-id uint)
  (utility-provider (string-ascii 100))
  (service-type (string-ascii 50))
  (rate-structure (string-ascii 30))
  (base-rate uint)
  (peak-rate uint)
  (off-peak-rate uint)
)
  (let
    (
      (connection-id (var-get next-connection-id))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> base-rate u0) ERR_INVALID_UTILITY)
    (asserts! (is-none (map-get? utility-connections { connection-id: connection-id })) ERR_UTILITY_EXISTS)
    
    (map-set utility-connections
      { connection-id: connection-id }
      {
        building-id: building-id,
        utility-provider: utility-provider,
        service-type: service-type,
        rate-structure: rate-structure,
        base-rate: base-rate,
        peak-rate: peak-rate,
        off-peak-rate: off-peak-rate,
        connection-status: "active",
        integration-level: u100,
        last-sync: current-time,
        active: true
      }
    )
    
    (var-set next-connection-id (+ connection-id u1))
    (var-set total-connections (+ (var-get total-connections) u1))
    (var-set current-timestamp current-time)
    
    (ok connection-id)
  )
)

(define-public (register-demand-response-program
  (utility-provider (string-ascii 100))
  (program-name (string-ascii 100))
  (program-type (string-ascii 50))
  (incentive-rate uint)
  (minimum-reduction uint)
  (maximum-duration uint)
  (participation-requirements (string-ascii 200))
  (enrollment-deadline uint)
)
  (let
    (
      (program-id (var-get next-program-id))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> incentive-rate u0) ERR_INVALID_PROGRAM)
    
    (map-set demand-response-programs
      { program-id: program-id }
      {
        utility-provider: utility-provider,
        program-name: program-name,
        program-type: program-type,
        incentive-rate: incentive-rate,
        minimum-reduction: minimum-reduction,
        maximum-duration: maximum-duration,
        participation-requirements: participation-requirements,
        enrollment-deadline: enrollment-deadline,
        program-status: "active",
        total-participants: u0
      }
    )
    
    (var-set next-program-id (+ program-id u1))
    
    (ok program-id)
  )
)

(define-public (record-peak-load-reduction
  (building-id uint)
  (utility-provider (string-ascii 100))
  (event-date uint)
  (peak-time-start uint)
  (peak-time-end uint)
  (baseline-demand uint)
  (actual-demand uint)
)
  (let
    (
      (load-event-id (var-get next-load-event-id))
      (current-time (+ (var-get current-timestamp) u1))
      (demand-reduction (if (> baseline-demand actual-demand) (- baseline-demand actual-demand) u0))
      (cost-avoidance (* demand-reduction u150)) ;; Approximate cost per kW avoided
      (performance-score (calculate-load-reduction-score baseline-demand actual-demand))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> baseline-demand u0) ERR_INVALID_SAVINGS)
    
    (map-set peak-load-events
      { load-event-id: load-event-id }
      {
        building-id: building-id,
        utility-provider: utility-provider,
        event-date: event-date,
        peak-time-start: peak-time-start,
        peak-time-end: peak-time-end,
        baseline-demand: baseline-demand,
        actual-demand: actual-demand,
        demand-reduction: demand-reduction,
        cost-avoidance: cost-avoidance,
        performance-score: performance-score
      }
    )
    
    ;; Update total cost savings
    (var-set total-cost-savings (+ (var-get total-cost-savings) cost-avoidance))
    
    (var-set next-load-event-id (+ load-event-id u1))
    (var-set current-timestamp current-time)
    
    (ok load-event-id)
  )
)

(define-public (track-energy-savings
  (building-id uint)
  (tracking-period (string-ascii 20))
  (period-start uint)
  (period-end uint)
  (baseline-consumption uint)
  (actual-consumption uint)
  (cost-per-kwh uint)
)
  (let
    (
      (savings-id (var-get next-savings-id))
      (energy-saved (if (> baseline-consumption actual-consumption) (- baseline-consumption actual-consumption) u0))
      (cost-savings (* energy-saved cost-per-kwh))
      (carbon-reduction (/ (* energy-saved u4) u10)) ;; Approximate 0.4 kg CO2 per kWh
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> baseline-consumption u0) ERR_INVALID_SAVINGS)
    
    (map-set energy-savings-tracking
      { savings-id: savings-id }
      {
        building-id: building-id,
        tracking-period: tracking-period,
        period-start: period-start,
        period-end: period-end,
        baseline-consumption: baseline-consumption,
        actual-consumption: actual-consumption,
        energy-saved: energy-saved,
        cost-savings: cost-savings,
        carbon-reduction: carbon-reduction,
        verified: false,
        verified-by: tx-sender
      }
    )
    
    (var-set next-savings-id (+ savings-id u1))
    
    (ok savings-id)
  )
)

(define-public (perform-cost-benefit-analysis
  (building-id uint)
  (analysis-period (string-ascii 20))
  (total-energy-costs uint)
  (optimization-savings uint)
  (demand-response-earnings uint)
  (infrastructure-costs uint)
)
  (let
    (
      (analysis-id (var-get next-analysis-id))
      (current-time (+ (var-get current-timestamp) u1))
      (total-benefits (+ optimization-savings demand-response-earnings))
      (net-benefits (if (> total-benefits infrastructure-costs) 
                      (- total-benefits infrastructure-costs)
                      u0))
      (roi-percentage (if (> infrastructure-costs u0) (/ (* net-benefits u100) infrastructure-costs) u0))
      (payback-period (if (> net-benefits u0) (/ infrastructure-costs net-benefits) u999))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> total-energy-costs u0) ERR_INVALID_SAVINGS)
    
    (map-set cost-benefit-analysis
      { analysis-id: analysis-id }
      {
        building-id: building-id,
        analysis-period: analysis-period,
        total-energy-costs: total-energy-costs,
        optimization-savings: optimization-savings,
        demand-response-earnings: demand-response-earnings,
        infrastructure-costs: infrastructure-costs,
        net-benefits: net-benefits,
        roi-percentage: roi-percentage,
        payback-period: payback-period,
        analysis-date: current-time
      }
    )
    
    (var-set next-analysis-id (+ analysis-id u1))
    (var-set current-timestamp current-time)
    
    (ok analysis-id)
  )
)

(define-public (optimize-utility-billing
  (connection-id uint)
  (new-rate-structure (string-ascii 30))
  (projected-savings uint)
)
  (let
    (
      (connection-data (unwrap! (map-get? utility-connections { connection-id: connection-id }) ERR_UTILITY_NOT_FOUND))
      (current-time (+ (var-get current-timestamp) u1))
    )
    (asserts! (is-authorized-optimizer tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> projected-savings u0) ERR_INVALID_SAVINGS)
    
    (map-set utility-connections
      { connection-id: connection-id }
      (merge connection-data {
        rate-structure: new-rate-structure,
        integration-level: u100,
        last-sync: current-time
      })
    )
    
    (var-set current-timestamp current-time)
    (var-set total-cost-savings (+ (var-get total-cost-savings) projected-savings))
    
    (ok true)
  )
)

;; Helper functions
(define-private (calculate-load-reduction-score (baseline uint) (actual uint))
  (if (and (> baseline u0) (> baseline actual))
    (/ (* (- baseline actual) u100) baseline)
    u0
  )
)

;; Read-only functions
(define-read-only (get-utility-connection (connection-id uint))
  (map-get? utility-connections { connection-id: connection-id })
)

(define-read-only (get-demand-response-program (program-id uint))
  (map-get? demand-response-programs { program-id: program-id })
)

(define-read-only (get-peak-load-event (load-event-id uint))
  (map-get? peak-load-events { load-event-id: load-event-id })
)

(define-read-only (get-energy-savings-record (savings-id uint))
  (map-get? energy-savings-tracking { savings-id: savings-id })
)

(define-read-only (get-cost-benefit-analysis (analysis-id uint))
  (map-get? cost-benefit-analysis { analysis-id: analysis-id })
)

(define-read-only (get-optimization-stats)
  {
    total-connections: (var-get total-connections),
    total-cost-savings: (var-get total-cost-savings),
    next-connection-id: (var-get next-connection-id),
    next-program-id: (var-get next-program-id),
    next-savings-id: (var-get next-savings-id)
  }
)

(define-read-only (calculate-savings-rate (baseline uint) (current uint))
  (if (and (> baseline u0) (> baseline current))
    (/ (* (- baseline current) u100) baseline)
    u0
  )
)

