;; title: egg_farm_production_registry
;; version: 1.0.0
;; summary: Smart contract for Egg Farm Production Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-PRODUCTION u400)
(define-constant ERR-FARM-EXISTS u409)

(define-data-var total-farms uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map farms
  { farm-id: uint }
  { 
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 150),
    created-at: uint,
    active: bool
  }
)

(define-map production-records
  { farm-id: uint, record-id: uint }
  {
    eggs-produced: uint,
    eggs-sold: uint,
    recording-date: uint,
    quality-score: uint
  }
)

(define-map farm-production-count
  { farm-id: uint }
  { count: uint }
)

(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 150)))
  (let ((farm-id (+ (var-get total-farms) u1)))
    (map-set farms
      { farm-id: farm-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        created-at: burn-block-height,
        active: true
      }
    )
    (map-set farm-production-count { farm-id: farm-id } { count: u0 })
    (var-set total-farms farm-id)
    (ok farm-id)
  )
)

(define-public (record-production (farm-id uint) (eggs-produced uint) (eggs-sold uint) (quality-score uint))
  (let (
    (farm (map-get? farms { farm-id: farm-id }))
    (count-record (map-get? farm-production-count { farm-id: farm-id }))
    (new-record-id (+ (get count (unwrap! count-record (err ERR-NOT-FOUND))) u1))
  )
    (if (is-none farm)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! farm (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (or (> eggs-sold eggs-produced) (> quality-score u100))
          (err ERR-INVALID-PRODUCTION)
          (begin
            (map-set production-records
              { farm-id: farm-id, record-id: new-record-id }
              {
                eggs-produced: eggs-produced,
                eggs-sold: eggs-sold,
                recording-date: burn-block-height,
                quality-score: quality-score
              }
            )
            (map-set farm-production-count { farm-id: farm-id } { count: new-record-id })
            (ok new-record-id)
          )
        )
      )
    )
  )
)

(define-public (deactivate-farm (farm-id uint))
  (let ((farm (map-get? farms { farm-id: farm-id })))
    (if (is-none farm)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! farm (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set farms
            { farm-id: farm-id }
            (merge (unwrap! farm (err ERR-NOT-FOUND)) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-production-record (farm-id uint) (record-id uint))
  (map-get? production-records { farm-id: farm-id, record-id: record-id })
)

(define-read-only (get-farm-production-count (farm-id uint))
  (map-get? farm-production-count { farm-id: farm-id })
)
