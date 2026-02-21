;; title: mining_equipment_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Mining Equipment Rental Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-RENTAL (err u400))
(define-constant ERR-RENTAL-ACTIVE (err u403))

(define-data-var next-equipment-id uint u0)
(define-data-var next-rental-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map equipment
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    equipment-type: (string-ascii 50),
    daily-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rentals
  { id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    daily-rate: uint,
    total-cost: uint,
    active: bool
  }
)

(define-map equipment-rentals
  { equipment-id: uint }
  { active-rental-id: (optional uint) }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rentals { id: rental-id })
)

(define-read-only (get-active-rental (equipment-id uint))
  (map-get? equipment-rentals { equipment-id: equipment-id })
)

(define-public (register-equipment (name (string-ascii 100)) (equipment-type (string-ascii 50)) (daily-rate uint))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (map-set equipment
      { id: equipment-id }
      {
        owner: tx-sender,
        name: name,
        equipment-type: equipment-type,
        daily-rate: daily-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (rent-equipment (equipment-id uint) (duration-days uint))
  (let
    (
      (equipment-record (unwrap! (map-get? equipment { id: equipment-id }) ERR-NOT-FOUND))
      (rental-id (var-get next-rental-id))
      (total-cost (* (get daily-rate equipment-record) duration-days))
      (end-block (+ burn-block-height (* duration-days u144)))
    )
    (asserts! (get available equipment-record) ERR-RENTAL-ACTIVE)
    (asserts! (> duration-days u0) ERR-INVALID-RENTAL)
    (map-set rentals
      { id: rental-id }
      {
        equipment-id: equipment-id,
        renter: tx-sender,
        start-block: burn-block-height,
        end-block: end-block,
        daily-rate: (get daily-rate equipment-record),
        total-cost: total-cost,
        active: true
      }
    )
    (map-set equipment
      { id: equipment-id }
      (merge equipment-record { available: false })
    )
    (map-set equipment-rentals
      { equipment-id: equipment-id }
      { active-rental-id: (some rental-id) }
    )
    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

(define-public (end-rental (rental-id uint))
  (let
    (
      (rental (unwrap! (map-get? rentals { id: rental-id }) ERR-NOT-FOUND))
      (equipment-record (unwrap! (map-get? equipment { id: (get equipment-id rental) }) ERR-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get owner equipment-record)) (is-eq tx-sender (get renter rental))) ERR-UNAUTHORIZED)
    (asserts! (get active rental) ERR-INVALID-RENTAL)
    (map-set rentals
      { id: rental-id }
      (merge rental { active: false })
    )
    (map-set equipment
      { id: (get equipment-id rental) }
      (merge equipment-record { available: true })
    )
    (map-set equipment-rentals
      { equipment-id: (get equipment-id rental) }
      { active-rental-id: none }
    )
    (ok true)
  )
)

(define-public (update-daily-rate (equipment-id uint) (new-rate uint))
  (let
    (
      (equipment-record (unwrap! (map-get? equipment { id: equipment-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner equipment-record)) ERR-UNAUTHORIZED)
    (asserts! (get available equipment-record) ERR-RENTAL-ACTIVE)
    (map-set equipment
      { id: equipment-id }
      (merge equipment-record { daily-rate: new-rate })
    )
    (ok true)
  )
)

(define-public (remove-equipment (equipment-id uint))
  (let
    (
      (equipment-record (unwrap! (map-get? equipment { id: equipment-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner equipment-record)) ERR-UNAUTHORIZED)
    (asserts! (get available equipment-record) ERR-RENTAL-ACTIVE)
    (map-delete equipment { id: equipment-id })
    (map-delete equipment-rentals { equipment-id: equipment-id })
    (ok true)
  )
)
