;; Decentralized Medical Device Maintenance Network
;; Device Lifecycle Manager Contract
;; Tracks device lifecycles, maintenance schedules, service history, compliance

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))

;; Device status constants
(define-constant status-active u1)
(define-constant status-maintenance u2)
(define-constant status-offline u3)
(define-constant status-decommissioned u4)

;; Maintenance priority
(define-constant priority-routine u1)
(define-constant priority-urgent u2)
(define-constant priority-critical u3)

(define-data-var device-nonce uint u0)
(define-data-var maintenance-nonce uint u0)
(define-data-var service-nonce uint u0)

;; Authorized facilities
(define-map facilities { facility-id: uint } { name: (string-ascii 100), authorized: bool })

;; Authorized technicians
(define-map technicians { technician: principal } { certified: bool, facility-id: uint })

;; Medical devices
(define-map devices
  { device-id: uint }
  {
    device-type: (string-ascii 50),
    manufacturer: (string-ascii 100),
    model: (string-ascii 100),
    serial-number: (string-ascii 100),
    facility-id: uint,
    location: (string-ascii 100),
    installation-date: uint,
    last-maintenance: uint,
    usage-hours: uint,
    status: uint,
    compliance-expiry: uint
  }
)

;; Maintenance schedules
(define-map maintenance-schedules
  { schedule-id: uint }
  {
    device-id: uint,
    scheduled-date: uint,
    maintenance-type: (string-ascii 50),
    priority: uint,
    technician: (optional principal),
    completed: bool,
    completed-date: (optional uint)
  }
)

;; Service records
(define-map service-records
  { record-id: uint }
  {
    device-id: uint,
    technician: principal,
    service-type: (string-ascii 50),
    description: (string-ascii 200),
    parts-replaced: (string-ascii 200),
    service-date: uint,
    next-service-due: uint,
    cost: uint
  }
)

;; Public functions

(define-public (register-facility (facility-id uint) (name (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set facilities { facility-id: facility-id } { name: name, authorized: true }))
  )
)

(define-public (certify-technician (technician principal) (facility-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set technicians { technician: technician } { certified: true, facility-id: facility-id }))
  )
)

(define-public (register-device
  (device-type (string-ascii 50))
  (manufacturer (string-ascii 100))
  (model (string-ascii 100))
  (serial-number (string-ascii 100))
  (facility-id uint)
  (location (string-ascii 100))
  (compliance-expiry uint))
  (let ((device-id (+ (var-get device-nonce) u1)))
    (asserts! (is-facility-authorized facility-id) err-not-authorized)
    (asserts! (> (len serial-number) u0) err-invalid-data)
    (map-set devices
      { device-id: device-id }
      {
        device-type: device-type,
        manufacturer: manufacturer,
        model: model,
        serial-number: serial-number,
        facility-id: facility-id,
        location: location,
        installation-date: stacks-block-height,
        last-maintenance: stacks-block-height,
        usage-hours: u0,
        status: status-active,
        compliance-expiry: compliance-expiry
      }
    )
    (var-set device-nonce device-id)
    (ok device-id)
  )
)

(define-public (schedule-maintenance
  (device-id uint)
  (scheduled-date uint)
  (maintenance-type (string-ascii 50))
  (priority uint))
  (let
    (
      (schedule-id (+ (var-get maintenance-nonce) u1))
      (device (unwrap! (map-get? devices { device-id: device-id }) err-not-found))
    )
    (asserts! (is-facility-authorized (get facility-id device)) err-not-authorized)
    (map-set maintenance-schedules
      { schedule-id: schedule-id }
      {
        device-id: device-id,
        scheduled-date: scheduled-date,
        maintenance-type: maintenance-type,
        priority: priority,
        technician: none,
        completed: false,
        completed-date: none
      }
    )
    (var-set maintenance-nonce schedule-id)
    (ok schedule-id)
  )
)

(define-public (assign-technician (schedule-id uint) (technician principal))
  (let
    (
      (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
    )
    (asserts! (is-technician-certified technician) err-not-authorized)
    (ok (map-set maintenance-schedules
      { schedule-id: schedule-id }
      (merge schedule { technician: (some technician) })
    ))
  )
)

(define-public (record-service
  (device-id uint)
  (service-type (string-ascii 50))
  (description (string-ascii 200))
  (parts-replaced (string-ascii 200))
  (next-service-due uint)
  (cost uint))
  (let
    (
      (record-id (+ (var-get service-nonce) u1))
      (device (unwrap! (map-get? devices { device-id: device-id }) err-not-found))
    )
    (asserts! (is-technician-certified tx-sender) err-not-authorized)
    (map-set service-records
      { record-id: record-id }
      {
        device-id: device-id,
        technician: tx-sender,
        service-type: service-type,
        description: description,
        parts-replaced: parts-replaced,
        service-date: stacks-block-height,
        next-service-due: next-service-due,
        cost: cost
      }
    )
    (map-set devices
      { device-id: device-id }
      (merge device { last-maintenance: stacks-block-height })
    )
    (var-set service-nonce record-id)
    (ok record-id)
  )
)

(define-public (complete-maintenance (schedule-id uint))
  (let
    (
      (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
    )
    (asserts! (is-technician-certified tx-sender) err-not-authorized)
    (ok (map-set maintenance-schedules
      { schedule-id: schedule-id }
      (merge schedule { completed: true, completed-date: (some stacks-block-height) })
    ))
  )
)

(define-public (update-device-status (device-id uint) (new-status uint))
  (let
    (
      (device (unwrap! (map-get? devices { device-id: device-id }) err-not-found))
    )
    (asserts! (is-facility-authorized (get facility-id device)) err-not-authorized)
    (ok (map-set devices { device-id: device-id } (merge device { status: new-status })))
  )
)

(define-public (update-usage-hours (device-id uint) (hours uint))
  (let
    (
      (device (unwrap! (map-get? devices { device-id: device-id }) err-not-found))
    )
    (asserts! (is-technician-certified tx-sender) err-not-authorized)
    (ok (map-set devices { device-id: device-id } (merge device { usage-hours: hours })))
  )
)

;; Read-only functions

(define-read-only (is-facility-authorized (facility-id uint))
  (default-to false (get authorized (map-get? facilities { facility-id: facility-id })))
)

(define-read-only (is-technician-certified (technician principal))
  (default-to false (get certified (map-get? technicians { technician: technician })))
)

(define-read-only (get-device (device-id uint))
  (map-get? devices { device-id: device-id })
)

(define-read-only (get-maintenance-schedule (schedule-id uint))
  (map-get? maintenance-schedules { schedule-id: schedule-id })
)

(define-read-only (get-service-record (record-id uint))
  (map-get? service-records { record-id: record-id })
)

(define-read-only (get-device-nonce) (var-get device-nonce))
(define-read-only (get-maintenance-nonce) (var-get maintenance-nonce))
(define-read-only (get-service-nonce) (var-get service-nonce))

;; title: device-lifecycle-manager
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

