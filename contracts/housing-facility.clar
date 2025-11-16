(define-map housing-developments
  { facility-id: uint }
  {
    operator: principal,
    location: (string-ascii 200),
    unit-count: uint,
    year-built: uint,
    occupancy-rate: uint,
    facility-status: (string-ascii 30)
  }
)

(define-map regulatory-compliance
  { compliance-id: uint }
  {
    facility-id: uint,
    standard-code: (string-ascii 50),
    inspection-date: uint,
    passed: bool,
    inspector: principal
  }
)

(define-map maintenance-records
  { maintenance-id: uint }
  {
    facility-id: uint,
    maintenance-type: (string-ascii 50),
    completion-date: uint,
    cost: uint,
    contractor: principal
  }
)

(define-map tenant-management
  { tenant-id: uint }
  {
    facility-id: uint,
    tenant-address: principal,
    lease-start: uint,
    lease-end: uint,
    rent-paid: uint,
    status: (string-ascii 20)
  }
)

(define-data-var facility-counter uint u0)
(define-data-var compliance-counter uint u0)
(define-data-var maintenance-counter uint u0)
(define-data-var tenant-counter uint u0)
(define-data-var sequence-id uint u0)

(define-constant min-units u1)
(define-constant max-occupancy u100)

(define-public (register-facility
  (location (string-ascii 200))
  (unit-count uint)
  (year-built uint)
)
  (let ((facility-id (var-get facility-counter)))
    (asserts! (>= unit-count min-units) (err u101))
    (map-set housing-developments
      { facility-id: facility-id }
      {
        operator: tx-sender,
        location: location,
        unit-count: unit-count,
        year-built: year-built,
        occupancy-rate: u0,
        facility-status: "active"
      }
    )
    (var-set facility-counter (+ facility-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok facility-id)
  )
)

(define-public (record-compliance
  (facility-id uint)
  (standard-code (string-ascii 50))
  (passed bool)
)
  (let ((compliance-id (var-get compliance-counter)))
    (map-set regulatory-compliance
      { compliance-id: compliance-id }
      {
        facility-id: facility-id,
        standard-code: standard-code,
        inspection-date: (var-get sequence-id),
        passed: passed,
        inspector: tx-sender
      }
    )
    (var-set compliance-counter (+ compliance-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok compliance-id)
  )
)

(define-public (schedule-maintenance
  (facility-id uint)
  (maintenance-type (string-ascii 50))
  (completion-date uint)
  (cost uint)
)
  (let ((maintenance-id (var-get maintenance-counter)))
    (asserts! (> cost u0) (err u201))
    (map-set maintenance-records
      { maintenance-id: maintenance-id }
      {
        facility-id: facility-id,
        maintenance-type: maintenance-type,
        completion-date: completion-date,
        cost: cost,
        contractor: tx-sender
      }
    )
    (var-set maintenance-counter (+ maintenance-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok maintenance-id)
  )
)

(define-public (add-tenant
  (facility-id uint)
  (tenant-address principal)
  (lease-start uint)
  (lease-end uint)
  (rent-paid uint)
)
  (let ((tenant-id (var-get tenant-counter)))
    (asserts! (< lease-start lease-end) (err u301))
    (asserts! (> rent-paid u0) (err u302))
    (map-set tenant-management
      { tenant-id: tenant-id }
      {
        facility-id: facility-id,
        tenant-address: tenant-address,
        lease-start: lease-start,
        lease-end: lease-end,
        rent-paid: rent-paid,
        status: "active"
      }
    )
    (var-set tenant-counter (+ tenant-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok tenant-id)
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? housing-developments { facility-id: facility-id })
)

(define-read-only (get-compliance-record (compliance-id uint))
  (map-get? regulatory-compliance { compliance-id: compliance-id })
)

(define-read-only (get-maintenance-record (maintenance-id uint))
  (map-get? maintenance-records { maintenance-id: maintenance-id })
)

(define-read-only (get-tenant (tenant-id uint))
  (map-get? tenant-management { tenant-id: tenant-id })
)

