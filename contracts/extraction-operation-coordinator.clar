;; Extraction Operation Coordinator Contract
;; Coordinate mining extraction operations and resource management
;; Optimize equipment deployment, track production metrics, ensure safety protocols, and maximize operational efficiency

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u700))
(define-constant ERR-SITE-NOT-FOUND (err u701))
(define-constant ERR-EQUIPMENT-NOT-AVAILABLE (err u702))
(define-constant ERR-INVALID-OPERATION (err u703))
(define-constant ERR-SAFETY-VIOLATION (err u704))
(define-constant ERR-INSUFFICIENT-RESOURCES (err u705))
(define-constant ERR-OPERATION-NOT-FOUND (err u706))

;; Data Variables
(define-data-var site-id-counter uint u0)
(define-data-var operation-id-counter uint u0)
(define-data-var equipment-id-counter uint u0)
(define-data-var production-record-counter uint u0)

;; Data Maps
(define-map mining-sites
  { site-id: uint }
  {
    site-name: (string-ascii 200),
    location: (string-ascii 300),
    coordinates: { lat: uint, lng: uint },
    site-type: (string-ascii 50),
    operator: principal,
    license-number: (string-ascii 100),
    operational-status: (string-ascii 20),
    safety-rating: uint,
    environmental-clearance: bool,
    estimated-reserves: uint,
    current-capacity: uint,
    registration-date: uint
  }
)

(define-map extraction-operations
  { operation-id: uint }
  {
    site-id: uint,
    operation-type: (string-ascii 100),
    resource-target: (string-ascii 100),
    planned-start-date: uint,
    actual-start-date: (optional uint),
    planned-end-date: uint,
    actual-end-date: (optional uint),
    status: (string-ascii 50),
    coordinator: principal,
    safety-protocols: (list 10 (string-ascii 100)),
    estimated-yield: uint,
    actual-yield: uint,
    efficiency-score: uint
  }
)

(define-map mining-equipment
  { equipment-id: uint }
  {
    equipment-type: (string-ascii 100),
    manufacturer: (string-ascii 100),
    model: (string-ascii 100),
    owner: principal,
    current-site: (optional uint),
    operational-status: (string-ascii 20),
    capacity: uint,
    maintenance-due: uint,
    safety-certification: bool,
    hourly-rate: uint,
    availability-schedule: (list 30 uint)
  }
)

(define-map equipment-allocations
  { site-id: uint, equipment-id: uint }
  {
    allocation-date: uint,
    planned-duration: uint,
    actual-duration: (optional uint),
    usage-cost: uint,
    performance-rating: uint,
    maintenance-required: bool,
    allocation-status: (string-ascii 20)
  }
)

(define-map production-records
  { record-id: uint }
  {
    site-id: uint,
    operation-id: uint,
    production-date: uint,
    resource-type: (string-ascii 100),
    quantity-extracted: uint,
    quality-grade: (string-ascii 50),
    processing-status: (string-ascii 50),
    market-value: uint,
    extraction-cost: uint,
    profit-margin: uint
  }
)

(define-map safety-protocols
  { site-id: uint, protocol-id: uint }
  {
    protocol-name: (string-ascii 200),
    description: (string-ascii 500),
    compliance-level: (string-ascii 50),
    last-inspection: uint,
    next-inspection: uint,
    violation-count: uint,
    corrective-actions: (string-ascii 300)
  }
)

(define-map operational-efficiency
  { site-id: uint, period: uint }
  {
    target-production: uint,
    actual-production: uint,
    efficiency-percentage: uint,
    downtime-hours: uint,
    equipment-utilization: uint,
    cost-per-unit: uint,
    optimization-suggestions: (string-ascii 400)
  }
)

(define-map authorized-coordinators
  { coordinator: principal }
  { is-authorized: bool }
)

;; Private Functions
(define-private (is-authorized-coordinator (coordinator principal))
  (or (is-eq coordinator CONTRACT-OWNER)
      (default-to false (get is-authorized (map-get? authorized-coordinators { coordinator: coordinator }))))
)

(define-private (increment-site-id)
  (let ((current-id (var-get site-id-counter)))
    (var-set site-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (increment-operation-id)
  (let ((current-id (var-get operation-id-counter)))
    (var-set operation-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (increment-equipment-id)
  (let ((current-id (var-get equipment-id-counter)))
    (var-set equipment-id-counter (+ current-id u1))
    current-id
  )
)

(define-private (increment-production-id)
  (let ((current-id (var-get production-record-counter)))
    (var-set production-record-counter (+ current-id u1))
    current-id
  )
)

(define-private (calculate-efficiency (target uint) (actual uint))
  (if (> target u0)
    (/ (* actual u100) target)
    u0
  )
)

(define-private (validate-safety-compliance (site-id uint))
  ;; Simplified safety validation - would integrate with actual safety systems
  (match (map-get? mining-sites { site-id: site-id })
    site-data (>= (get safety-rating site-data) u75)
    false
  )
)

;; Public Functions

;; Register a new mining site
(define-public (register-mining-site
    (site-name (string-ascii 200))
    (location (string-ascii 300))
    (lat uint)
    (lng uint)
    (site-type (string-ascii 50))
    (license-number (string-ascii 100))
    (estimated-reserves uint)
    (current-capacity uint)
  )
  (let ((new-site-id (increment-site-id)))
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (map-set mining-sites
      { site-id: new-site-id }
      {
        site-name: site-name,
        location: location,
        coordinates: { lat: lat, lng: lng },
        site-type: site-type,
        operator: tx-sender,
        license-number: license-number,
        operational-status: "registered",
        safety-rating: u80,
        environmental-clearance: true,
        estimated-reserves: estimated-reserves,
        current-capacity: current-capacity,
        registration-date: stacks-block-height
      }
    )
    (ok new-site-id)
  )
)

;; Register mining equipment
(define-public (register-equipment
    (equipment-type (string-ascii 100))
    (manufacturer (string-ascii 100))
    (model (string-ascii 100))
    (capacity uint)
    (hourly-rate uint)
  )
  (let ((new-equipment-id (increment-equipment-id)))
    (map-set mining-equipment
      { equipment-id: new-equipment-id }
      {
        equipment-type: equipment-type,
        manufacturer: manufacturer,
        model: model,
        owner: tx-sender,
        current-site: none,
        operational-status: "available",
        capacity: capacity,
        maintenance-due: (+ stacks-block-height u4320), ;; ~30 days
        safety-certification: true,
        hourly-rate: hourly-rate,
        availability-schedule: (list)
      }
    )
    (ok new-equipment-id)
  )
)

;; Coordinate extraction operation
(define-public (coordinate-extraction
    (site-id uint)
    (operation-type (string-ascii 100))
    (resource-target (string-ascii 100))
    (planned-duration uint)
    (safety-protocol-list (list 10 (string-ascii 100)))
    (estimated-yield uint)
  )
  (let ((new-operation-id (increment-operation-id)))
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? mining-sites { site-id: site-id })) ERR-SITE-NOT-FOUND)
    (asserts! (validate-safety-compliance site-id) ERR-SAFETY-VIOLATION)
    
    (map-set extraction-operations
      { operation-id: new-operation-id }
      {
        site-id: site-id,
        operation-type: operation-type,
        resource-target: resource-target,
        planned-start-date: stacks-block-height,
        actual-start-date: none,
        planned-end-date: (+ stacks-block-height planned-duration),
        actual-end-date: none,
        status: "planned",
        coordinator: tx-sender,
        safety-protocols: safety-protocol-list,
        estimated-yield: estimated-yield,
        actual-yield: u0,
        efficiency-score: u0
      }
    )
    (ok new-operation-id)
  )
)

;; Allocate equipment to mining site
(define-public (allocate-equipment
    (site-id uint)
    (equipment-id uint)
    (planned-duration uint)
  )
  (begin
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? mining-sites { site-id: site-id })) ERR-SITE-NOT-FOUND)
    (asserts! (is-some (map-get? mining-equipment { equipment-id: equipment-id })) ERR-EQUIPMENT-NOT-AVAILABLE)
    
    ;; Check equipment availability
    (match (map-get? mining-equipment { equipment-id: equipment-id })
      equipment-data
      (asserts! (is-eq (get operational-status equipment-data) "available") ERR-EQUIPMENT-NOT-AVAILABLE)
      false
    )
    
    ;; Update equipment status
    (match (map-get? mining-equipment { equipment-id: equipment-id })
      equipment-data
      (map-set mining-equipment
        { equipment-id: equipment-id }
        (merge equipment-data {
          current-site: (some site-id),
          operational-status: "allocated"
        })
      )
      false
    )
    
    ;; Create allocation record
    (map-set equipment-allocations
      { site-id: site-id, equipment-id: equipment-id }
      {
        allocation-date: stacks-block-height,
        planned-duration: planned-duration,
        actual-duration: none,
        usage-cost: u0,
        performance-rating: u0,
        maintenance-required: false,
        allocation-status: "active"
      }
    )
    (ok true)
  )
)

;; Track production metrics
(define-public (track-production
    (site-id uint)
    (operation-id uint)
    (resource-type (string-ascii 100))
    (quantity-extracted uint)
    (quality-grade (string-ascii 50))
    (market-value uint)
    (extraction-cost uint)
  )
  (let (
    (record-id (increment-production-id))
    (profit-margin (if (> market-value extraction-cost) (- market-value extraction-cost) u0))
  )
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? mining-sites { site-id: site-id })) ERR-SITE-NOT-FOUND)
    (asserts! (is-some (map-get? extraction-operations { operation-id: operation-id })) ERR-OPERATION-NOT-FOUND)
    
    (map-set production-records
      { record-id: record-id }
      {
        site-id: site-id,
        operation-id: operation-id,
        production-date: stacks-block-height,
        resource-type: resource-type,
        quantity-extracted: quantity-extracted,
        quality-grade: quality-grade,
        processing-status: "extracted",
        market-value: market-value,
        extraction-cost: extraction-cost,
        profit-margin: profit-margin
      }
    )
    (ok record-id)
  )
)

;; Ensure safety compliance
(define-public (ensure-safety-compliance
    (site-id uint)
    (protocol-id uint)
    (protocol-name (string-ascii 200))
    (compliance-level (string-ascii 50))
    (corrective-actions (string-ascii 300))
  )
  (begin
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? mining-sites { site-id: site-id })) ERR-SITE-NOT-FOUND)
    
    (map-set safety-protocols
      { site-id: site-id, protocol-id: protocol-id }
      {
        protocol-name: protocol-name,
        description: "",
        compliance-level: compliance-level,
        last-inspection: stacks-block-height,
        next-inspection: (+ stacks-block-height u1440), ;; ~10 days
        violation-count: u0,
        corrective-actions: corrective-actions
      }
    )
    (ok true)
  )
)

;; Optimize operations
(define-public (optimize-operations
    (site-id uint)
    (period uint)
    (target-production uint)
    (actual-production uint)
    (downtime-hours uint)
    (cost-per-unit uint)
  )
  (let (
    (efficiency (calculate-efficiency target-production actual-production))
    (equipment-util (if (> downtime-hours u0) (- u100 (/ (* downtime-hours u100) u720)) u100)) ;; Assuming 720 hours per period
  )
    (asserts! (is-authorized-coordinator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? mining-sites { site-id: site-id })) ERR-SITE-NOT-FOUND)
    
    (map-set operational-efficiency
      { site-id: site-id, period: period }
      {
        target-production: target-production,
        actual-production: actual-production,
        efficiency-percentage: efficiency,
        downtime-hours: downtime-hours,
        equipment-utilization: equipment-util,
        cost-per-unit: cost-per-unit,
        optimization-suggestions: (if (< efficiency u80) "Increase equipment efficiency" "Maintain current performance")
      }
    )
    (ok efficiency)
  )
)

;; Authorize coordinator
(define-public (authorize-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set authorized-coordinators
      { coordinator: coordinator }
      { is-authorized: true }
    )
    (ok true)
  )
)

;; Read-only functions

;; Get mining site information
(define-read-only (get-mining-site (site-id uint))
  (map-get? mining-sites { site-id: site-id })
)

;; Get extraction operation details
(define-read-only (get-extraction-operation (operation-id uint))
  (map-get? extraction-operations { operation-id: operation-id })
)

;; Get equipment information
(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? mining-equipment { equipment-id: equipment-id })
)

;; Get equipment allocation details
(define-read-only (get-equipment-allocation (site-id uint) (equipment-id uint))
  (map-get? equipment-allocations { site-id: site-id, equipment-id: equipment-id })
)

;; Get production record
(define-read-only (get-production-record (record-id uint))
  (map-get? production-records { record-id: record-id })
)

;; Get safety protocol
(define-read-only (get-safety-protocol (site-id uint) (protocol-id uint))
  (map-get? safety-protocols { site-id: site-id, protocol-id: protocol-id })
)

;; Get operational efficiency data
(define-read-only (get-operational-efficiency (site-id uint) (period uint))
  (map-get? operational-efficiency { site-id: site-id, period: period })
)

;; Get counters
(define-read-only (get-site-counter)
  (var-get site-id-counter)
)

(define-read-only (get-operation-counter)
  (var-get operation-id-counter)
)

(define-read-only (get-equipment-counter)
  (var-get equipment-id-counter)
)

(define-read-only (get-production-counter)
  (var-get production-record-counter)
)
