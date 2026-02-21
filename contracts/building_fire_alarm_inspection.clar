;; title: building_fire_alarm_inspection
;; version: 1.0.0
;; summary: Smart contract for Building Fire Alarm Inspection

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u422)

(define-data-var inspector-count uint u0)

(define-map buildings
  { building-id: uint }
  {
    address: (string-ascii 100),
    owner: principal,
    created-at: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    building-id: uint,
    inspector: principal,
    status: (string-ascii 20),
    passed: bool,
    notes: (string-ascii 256),
    scheduled-at: uint,
    completed-at: uint
  }
)

(define-map inspectors
  { inspector-address: principal }
  {
    name: (string-ascii 100),
    certified: bool,
    approved-by: principal
  }
)

(define-map inspection-schedules
  { schedule-id: uint }
  {
    building-id: uint,
    scheduled-date: uint,
    inspector: principal,
    status: (string-ascii 20)
  }
)

(define-read-only (get-building (building-id uint))
  (map-get? buildings { building-id: building-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (is-certified-inspector (inspector-address principal))
  (let
    ((inspector-data (map-get? inspectors { inspector-address: inspector-address })))
    (match inspector-data
      inspector-info (get certified inspector-info)
      false
    )
  )
)

(define-public (register-building (building-id uint) (address (string-ascii 100)))
  (let
    ((existing (map-get? buildings { building-id: building-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set buildings
          { building-id: building-id }
          {
            address: address,
            owner: tx-sender,
            created-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (approve-inspector (inspector principal) (name (string-ascii 100)))
  (let
    ((existing (map-get? inspectors { inspector-address: inspector })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set inspectors
          { inspector-address: inspector }
          {
            name: name,
            certified: true,
            approved-by: tx-sender
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (schedule-inspection (schedule-id uint) (building-id uint) (inspector principal) (scheduled-date uint))
  (let
    ((building (map-get? buildings { building-id: building-id }))
     (is-certified (is-certified-inspector inspector)))
    (if (is-none building)
      (err ERR-NOT-FOUND)
      (if (not is-certified)
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set inspection-schedules
            { schedule-id: schedule-id }
            {
              building-id: building-id,
              scheduled-date: scheduled-date,
              inspector: inspector,
              status: "scheduled"
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (complete-inspection (inspection-id uint) (building-id uint) (passed bool) (notes (string-ascii 256)))
  (let
    ((building (map-get? buildings { building-id: building-id }))
     (is-certified (is-certified-inspector tx-sender)))
    (if (is-none building)
      (err ERR-NOT-FOUND)
      (if (not is-certified)
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set inspections
            { inspection-id: inspection-id }
            {
              building-id: building-id,
              inspector: tx-sender,
              status: "completed",
              passed: passed,
              notes: notes,
              scheduled-at: burn-block-height,
              completed-at: burn-block-height
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (revoke-inspector (inspector principal))
  (let
    ((inspector-data (map-get? inspectors { inspector-address: inspector })))
    (if (is-none inspector-data)
      (err ERR-NOT-FOUND)
      (begin
        (map-set inspectors
          { inspector-address: inspector }
          {
            name: (get name (unwrap! inspector-data (err ERR-NOT-FOUND))),
            certified: false,
            approved-by: tx-sender
          }
        )
        (ok true)
      )
    )
  )
)
