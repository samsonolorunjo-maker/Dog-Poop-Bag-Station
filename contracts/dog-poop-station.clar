;; Dog Poop Bag Station Contract
;; Simple neighborhood pet waste supply system with refill coordination

(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_STATION_NOT_FOUND (err u404))
(define-constant ERR_INVALID_QUANTITY (err u400))
(define-constant ERR_INSUFFICIENT_BAGS (err u402))

(define-data-var station-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map stations
  { station-id: uint }
  {
    location-name: (string-ascii 64),
    current-bags: uint,
    max-capacity: uint,
    last-restocked: uint,
    restocked-by: principal,
    needs-refill: bool
  }
)

(define-map volunteer-schedule
  { station-id: uint, volunteer: principal }
  { assigned-block: uint, completed: bool }
)

;; Add new station
(define-public (add-station (location-name (string-ascii 64)) (max-capacity uint))
  (let ((station-id (+ (var-get station-counter) u1)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR_NOT_AUTHORIZED)
    (asserts! (> max-capacity u0) ERR_INVALID_QUANTITY)
    (map-set stations
      { station-id: station-id }
      {
        location-name: location-name,
        current-bags: u0,
        max-capacity: max-capacity,
        last-restocked: stacks-block-height,
        restocked-by: tx-sender,
        needs-refill: true
      }
    )
    (var-set station-counter station-id)
    (ok station-id)
  )
)

;; Restock station
(define-public (restock-station (station-id uint) (quantity uint))
  (let (
    (station (unwrap! (map-get? stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
    (new-total (+ (get current-bags station) quantity))
  )
    (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
    (asserts! (<= new-total (get max-capacity station)) ERR_INVALID_QUANTITY)
    (map-set stations
      { station-id: station-id }
      (merge station {
        current-bags: new-total,
        last-restocked: stacks-block-height,
        restocked-by: tx-sender,
        needs-refill: (< new-total (/ (get max-capacity station) u4))
      })
    )
    (ok new-total)
  )
)

;; Use bags from station
(define-public (use-bags (station-id uint) (quantity uint))
  (let (
    (station (unwrap! (map-get? stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
    (remaining (- (get current-bags station) quantity))
  )
    (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
    (asserts! (>= (get current-bags station) quantity) ERR_INSUFFICIENT_BAGS)
    (map-set stations
      { station-id: station-id }
      (merge station {
        current-bags: remaining,
        needs-refill: (< remaining (/ (get max-capacity station) u4))
      })
    )
    (ok remaining)
  )
)

;; Assign volunteer to restock
(define-public (assign-volunteer (station-id uint) (volunteer principal))
  (begin
    (asserts! (is-some (map-get? stations { station-id: station-id })) ERR_STATION_NOT_FOUND)
    (map-set volunteer-schedule
      { station-id: station-id, volunteer: volunteer }
      { assigned-block: stacks-block-height, completed: false }
    )
    (ok true)
  )
)

;; Complete volunteer assignment
(define-public (complete-assignment (station-id uint))
  (let (
    (assignment (map-get? volunteer-schedule { station-id: station-id, volunteer: tx-sender }))
  )
    (asserts! (is-some assignment) ERR_NOT_AUTHORIZED)
    (map-set volunteer-schedule
      { station-id: station-id, volunteer: tx-sender }
      (merge (unwrap-panic assignment) { completed: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-station (station-id uint))
  (map-get? stations { station-id: station-id })
)

(define-read-only (get-station-count)
  (var-get station-counter)
)

(define-read-only (get-volunteer-assignment (station-id uint) (volunteer principal))
  (map-get? volunteer-schedule { station-id: station-id, volunteer: volunteer })
)

(define-read-only (station-needs-refill (station-id uint))
  (match (map-get? stations { station-id: station-id })
    station (get needs-refill station)
    false
  )
)
