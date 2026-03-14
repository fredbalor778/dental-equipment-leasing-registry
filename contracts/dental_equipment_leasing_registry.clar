;; title: dental_equipment_leasing_registry
;; version: 1.0.0
;; summary: Smart contract for Dental Equipment Leasing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LEASE u400)
(define-constant ERR-NOT-ACTIVE u403)

(define-data-var next-lease-id uint u1)
(define-data-var registry-owner principal tx-sender)

(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 100),
    manufacturer: (string-ascii 50),
    serial-number: (string-ascii 50),
    condition: (string-ascii 20),
    created-at: uint
  }
)

(define-map leases
  { lease-id: uint }
  {
    equipment-id: uint,
    lessee: principal,
    lessor: principal,
    monthly-rate: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool
  }
)

(define-map equipment-count
  { lessee: principal }
  { count: uint }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (get-lessee-equipment-count (lessee principal))
  (default-to
    { count: u0 }
    (map-get? equipment-count { lessee: lessee })
  )
)

(define-public (register-equipment (name (string-ascii 100)) (manufacturer (string-ascii 50)) (serial-number (string-ascii 50)) (condition (string-ascii 20)))
  (let ((new-id (var-get next-lease-id)))
    (map-set equipment
      { equipment-id: new-id }
      {
        name: name,
        manufacturer: manufacturer,
        serial-number: serial-number,
        condition: condition,
        created-at: burn-block-height
      }
    )
    (var-set next-lease-id (+ new-id u1))
    (ok new-id)
  )
)

(define-public (create-lease (equipment-id uint) (lessee principal) (monthly-rate uint) (duration-blocks uint))
  (let ((lease-id (var-get next-lease-id)))
    (if (is-none (map-get? equipment { equipment-id: equipment-id }))
      (err ERR-NOT-FOUND)
      (begin
        (map-set leases
          { lease-id: lease-id }
          {
            equipment-id: equipment-id,
            lessee: lessee,
            lessor: tx-sender,
            monthly-rate: monthly-rate,
            start-block: burn-block-height,
            end-block: (+ burn-block-height duration-blocks),
            is-active: true
          }
        )
        (let ((current-count (default-to u0 (get count (map-get? equipment-count { lessee: lessee })))))
          (map-set equipment-count
            { lessee: lessee }
            { count: (+ current-count u1) }
          )
        )
        (var-set next-lease-id (+ lease-id u1))
        (ok lease-id)
      )
    )
  )
)

(define-public (terminate-lease (lease-id uint))
  (let ((lease (map-get? leases { lease-id: lease-id })))
    (if (is-none lease)
      (err ERR-NOT-FOUND)
      (let ((lease-data (unwrap-panic lease)))
        (if (and (is-eq tx-sender (get lessor lease-data)) (get is-active lease-data))
          (begin
            (map-set leases
              { lease-id: lease-id }
              (merge lease-data { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
    )
  )
)

(define-public (update-equipment-condition (equipment-id uint) (new-condition (string-ascii 20)))
  (let ((equip (map-get? equipment { equipment-id: equipment-id })))
    (if (is-none equip)
      (err ERR-NOT-FOUND)
      (begin
        (map-set equipment
          { equipment-id: equipment-id }
          (merge (unwrap-panic equip) { condition: new-condition })
        )
        (ok true)
      )
    )
  )
)

(define-public (renew-lease (lease-id uint) (additional-blocks uint))
  (let ((lease (map-get? leases { lease-id: lease-id })))
    (if (is-none lease)
      (err ERR-NOT-FOUND)
      (let ((lease-data (unwrap-panic lease)))
        (if (is-eq tx-sender (get lessee lease-data))
          (begin
            (map-set leases
              { lease-id: lease-id }
              (merge lease-data { end-block: (+ (get end-block lease-data) additional-blocks) })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
    )
  )
)
