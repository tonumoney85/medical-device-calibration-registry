;; title: medical_device_calibration_registry
;; version: 1.0.0
;; summary: Smart contract for Medical Device Calibration Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-CALIBRATION-EXPIRED u410)

(define-map devices
  { device-id: (string-ascii 50) }
  {
    manufacturer: (string-ascii 100),
    model: (string-ascii 100),
    owner: principal,
    created-at: uint
  }
)

(define-map calibrations
  { device-id: (string-ascii 50), calibration-id: uint }
  {
    technician: principal,
    calibration-date: uint,
    next-due-date: uint,
    status: (string-ascii 20),
    certified: bool
  }
)

(define-data-var calibration-counter uint u0)

(define-public (register-device (device-id (string-ascii 50)) (manufacturer (string-ascii 100)) (model (string-ascii 100)))
  (let ((existing (map-get? devices { device-id: device-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set devices
          { device-id: device-id }
          {
            manufacturer: manufacturer,
            model: model,
            owner: tx-sender,
            created-at: burn-block-height
          }
        )
        (ok device-id)
      )
    )
  )
)

(define-public (record-calibration (device-id (string-ascii 50)) (next-due-blocks uint))
  (let (
    (device (map-get? devices { device-id: device-id }))
    (cal-id (var-get calibration-counter))
  )
    (if (is-none device)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! device (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set calibrations
            { device-id: device-id, calibration-id: cal-id }
            {
              technician: tx-sender,
              calibration-date: burn-block-height,
              next-due-date: (+ burn-block-height next-due-blocks),
              status: "active",
              certified: true
            }
          )
          (var-set calibration-counter (+ cal-id u1))
          (ok cal-id)
        )
      )
    )
  )
)

(define-public (mark-calibration-expired (device-id (string-ascii 50)) (calibration-id uint))
  (let ((calibration (map-get? calibrations { device-id: device-id, calibration-id: calibration-id })))
    (if (is-none calibration)
      (err ERR-NOT-FOUND)
      (begin
        (map-set calibrations
          { device-id: device-id, calibration-id: calibration-id }
          (merge (unwrap! calibration (err ERR-NOT-FOUND)) { status: "expired" })
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-device-info (device-id (string-ascii 50)))
  (map-get? devices { device-id: device-id })
)

(define-read-only (get-calibration-status (device-id (string-ascii 50)) (calibration-id uint))
  (let ((calibration (map-get? calibrations { device-id: device-id, calibration-id: calibration-id })))
    (if (is-some calibration)
      (let ((cal-data (unwrap! calibration (err ERR-NOT-FOUND))))
        (if (>= burn-block-height (get next-due-date cal-data))
          (ok { status: "overdue", certified: (get certified cal-data) })
          (ok { status: (get status cal-data), certified: (get certified cal-data) })
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (is-device-registered (device-id (string-ascii 50)))
  (is-some (map-get? devices { device-id: device-id }))
)
