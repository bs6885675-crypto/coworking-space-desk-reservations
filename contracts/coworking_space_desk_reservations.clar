;; title: coworking_space_desk_reservations
;; version: 1.0.0
;; summary: Smart contract for Coworking Space Desk Reservations

(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-DESK-UNAVAILABLE (err u102))
(define-constant ERR-INVALID-TIME-RANGE (err u103))
(define-constant ERR-RESERVATION-NOT-FOUND (err u104))
(define-constant ERR-ALREADY-RESERVED (err u105))

(define-data-var next-reservation-id uint u0)
(define-data-var contract-owner principal tx-sender)
(define-data-var daily-desk-rate uint u5000000)

(define-map desks
  { desk-id: uint }
  {
    desk-number: (string-ascii 10),
    floor: uint,
    capacity: uint,
    available: bool,
    created-at: uint
  }
)

(define-map reservations
  { reservation-id: uint }
  {
    desk-id: uint,
    member: principal,
    start-block: uint,
    end-block: uint,
    status: (string-ascii 20),
    created-at: uint,
    cost: uint
  }
)

(define-map desk-availability
  { desk-id: uint, block-index: uint }
  { reserved: bool }
)

(define-map member-reservations
  { member: principal }
  { reservation-ids: (list 100 uint) }
)

(define-read-only (get-next-reservation-id)
  (var-get next-reservation-id)
)

(define-read-only (get-desk (desk-id uint))
  (map-get? desks { desk-id: desk-id })
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (is-desk-available (desk-id uint) (block-index uint))
  (match (map-get? desk-availability { desk-id: desk-id, block-index: block-index })
    availability (not (get reserved availability))
    true
  )
)

(define-read-only (get-member-reservations (member principal))
  (default-to (list) (get reservation-ids (map-get? member-reservations { member: member })))
)

(define-public (register-desk (desk-number (string-ascii 10)) (floor uint) (capacity uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> (len desk-number) u0) ERR-NOT-FOUND)
    (asserts! (> floor u0) ERR-NOT-FOUND)
    (asserts! (> capacity u0) ERR-NOT-FOUND)
    (let ((desk-id (+ (var-get next-reservation-id) u1000)))
      (map-set desks
        { desk-id: desk-id }
        {
          desk-number: desk-number,
          floor: floor,
          capacity: capacity,
          available: true,
          created-at: burn-block-height
        }
      )
      (ok desk-id)
    )
  )
)

(define-public (reserve-desk (desk-id uint) (duration-blocks uint))
  (let
    ((reservation-id (var-get next-reservation-id))
     (start-block burn-block-height)
     (end-block (+ burn-block-height duration-blocks))
     (cost (* duration-blocks (var-get daily-desk-rate))))
    (begin
      (asserts! (is-some (map-get? desks { desk-id: desk-id })) ERR-NOT-FOUND)
      (asserts! (> duration-blocks u0) ERR-INVALID-TIME-RANGE)
      (asserts! (is-desk-available desk-id start-block) ERR-DESK-UNAVAILABLE)
      
      (map-set reservations
        { reservation-id: reservation-id }
        {
          desk-id: desk-id,
          member: tx-sender,
          start-block: start-block,
          end-block: end-block,
          status: "active",
          created-at: burn-block-height,
          cost: cost
        }
      )
      
      (map-set desk-availability
        { desk-id: desk-id, block-index: start-block }
        { reserved: true }
      )
      
      (let ((current-reservations (get-member-reservations tx-sender)))
        (map-set member-reservations
          { member: tx-sender }
          { reservation-ids: (unwrap! (as-max-len? (append current-reservations reservation-id) u100) ERR-UNAUTHORIZED) }
        )
      )
      
      (var-set next-reservation-id (+ reservation-id u1))
      (ok reservation-id)
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (begin
    (asserts! (< reservation-id (+ (var-get next-reservation-id) u1)) ERR-RESERVATION-NOT-FOUND)
    (match (map-get? reservations { reservation-id: reservation-id })
      reservation (begin
        (asserts! (is-eq tx-sender (get member reservation)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status reservation) "active") ERR-RESERVATION-NOT-FOUND)
        
        (map-set reservations
          { reservation-id: reservation-id }
          (merge reservation { status: "cancelled" })
        )
        
        (map-set desk-availability
          { desk-id: (get desk-id reservation), block-index: (get start-block reservation) }
          { reserved: false }
        )
        
        (ok true)
      )
      ERR-RESERVATION-NOT-FOUND
    )
  )
)

(define-public (complete-reservation (reservation-id uint))
  (begin
    (asserts! (< reservation-id (+ (var-get next-reservation-id) u1)) ERR-RESERVATION-NOT-FOUND)
    (match (map-get? reservations { reservation-id: reservation-id })
      reservation (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (asserts! (>= burn-block-height (get end-block reservation)) ERR-INVALID-TIME-RANGE)
        
        (map-set reservations
          { reservation-id: reservation-id }
          (merge reservation { status: "completed" })
        )
        
        (ok true)
      )
      ERR-RESERVATION-NOT-FOUND
    )
  )
)

(define-public (update-daily-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (> new-rate u0) ERR-INVALID-TIME-RANGE)
    (var-set daily-desk-rate new-rate)
    (ok new-rate)
  )
)

(define-public (toggle-desk-availability (desk-id uint) (available bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? desks { desk-id: desk-id })) ERR-NOT-FOUND)
    (asserts! (> desk-id u0) ERR-NOT-FOUND)
    
    (let ((desk (unwrap! (map-get? desks { desk-id: desk-id }) ERR-NOT-FOUND)))
      (map-set desks
        { desk-id: desk-id }
        (merge desk { available: available })
      )
    )
    
    (ok true)
  )
)
