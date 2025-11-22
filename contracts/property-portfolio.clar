
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-PROPERTY-EXISTS (err u101))
(define-constant ERR-PROPERTY-NOT-FOUND (err u102))
(define-constant ERR-INVALID-OCCUPANCY (err u103))
(define-constant ERR-INSUFFICIENT-CAPITAL (err u104))

(define-data-var portfolio-manager principal tx-sender)
(define-data-var total-properties uint u0)
(define-data-var total-capital-allocated uint u0)

(define-map properties
  { property-id: uint }
  {
    address: (string-ascii 256),
    square-footage: uint,
    occupancy-rate: uint,
    lease-status: (string-ascii 32),
    acquisition-cost: uint,
    current-value: uint,
    tenant-count: uint
  }
)

(define-map lease-contracts
  { property-id: uint, lease-id: uint }
  {
    tenant-name: (string-ascii 128),
    start-date: uint,
    end-date: uint,
    monthly-rent: uint,
    status: (string-ascii 32)
  }
)

(define-map capital-allocation
  { property-id: uint }
  {
    maintenance-budget: uint,
    improvement-budget: uint,
    allocated-date: uint
  }
)

(define-read-only (is-manager (caller principal))
  (is-eq caller (var-get portfolio-manager))
)

(define-public (add-property 
  (property-id uint)
  (address (string-ascii 256))
  (square-footage uint)
  (acquisition-cost uint))
  (begin
    (asserts! (is-manager tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? properties { property-id: property-id })) ERR-PROPERTY-EXISTS)
    (map-set properties
      { property-id: property-id }
      {
        address: address,
        square-footage: square-footage,
        occupancy-rate: u0,
        lease-status: "available",
        acquisition-cost: acquisition-cost,
        current-value: acquisition-cost,
        tenant-count: u0
      }
    )
    (var-set total-properties (+ (var-get total-properties) u1))
    (ok true)
  )
)

(define-public (update-occupancy 
  (property-id uint)
  (occupancy-rate uint))
  (begin
    (asserts! (is-manager tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? properties { property-id: property-id })) ERR-PROPERTY-NOT-FOUND)
    (asserts! (<= occupancy-rate u100) ERR-INVALID-OCCUPANCY)
    (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND)))
      (map-set properties
        { property-id: property-id }
        (merge property { occupancy-rate: occupancy-rate })
      )
      (ok true)
    )
  )
)

(define-public (add-lease 
  (property-id uint)
  (lease-id uint)
  (tenant-name (string-ascii 128))
  (end-date uint)
  (monthly-rent uint))
  (begin
    (asserts! (is-manager tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? properties { property-id: property-id })) ERR-PROPERTY-NOT-FOUND)
    (map-set lease-contracts
      { property-id: property-id, lease-id: lease-id }
      {
        tenant-name: tenant-name,
        start-date: u0,
        end-date: end-date,
        monthly-rent: monthly-rent,
        status: "active"
      }
    )
    (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND)))
      (map-set properties
        { property-id: property-id }
        (merge property { tenant-count: (+ (get tenant-count property) u1) })
      )
      (ok true)
    )
  )
)

(define-public (allocate-capital 
  (property-id uint)
  (maintenance-budget uint)
  (improvement-budget uint))
  (begin
    (asserts! (is-manager tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? properties { property-id: property-id })) ERR-PROPERTY-NOT-FOUND)
    (map-set capital-allocation
      { property-id: property-id }
      {
        maintenance-budget: maintenance-budget,
        improvement-budget: improvement-budget,
        allocated-date: u0
      }
    )
    (var-set total-capital-allocated (+ (var-get total-capital-allocated) (+ maintenance-budget improvement-budget)))
    (ok true)
  )
)

(define-public (update-property-value 
  (property-id uint)
  (new-value uint))
  (begin
    (asserts! (is-manager tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? properties { property-id: property-id })) ERR-PROPERTY-NOT-FOUND)
    (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND)))
      (map-set properties
        { property-id: property-id }
        (merge property { current-value: new-value })
      )
      (ok true)
    )
  )
)

(define-read-only (get-property-info (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-lease-info 
  (property-id uint)
  (lease-id uint))
  (map-get? lease-contracts { property-id: property-id, lease-id: lease-id })
)

(define-read-only (get-capital-allocation (property-id uint))
  (map-get? capital-allocation { property-id: property-id })
)

(define-read-only (get-portfolio-stats)
  {
    total-properties: (var-get total-properties),
    total-capital: (var-get total-capital-allocated)
  }
)

