;; title: campus_food_stall_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Campus Food Stall Permit Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-INVALID-INPUT u422)

(define-data-var permit-counter uint u0)
(define-data-var total-active-permits uint u0)

(define-map permits
  { permit-id: uint }
  {
    vendor-name: (string-ascii 100),
    vendor-address: principal,
    stall-location: (string-ascii 100),
    cuisine-type: (string-ascii 50),
    permit-expiry: uint,
    created-at: uint,
    is-active: bool,
    inspection-status: (string-ascii 20)
  }
)

(define-map vendor-permits
  { vendor: principal }
  { permit-ids: (list 20 uint) }
)

(define-map inspections
  { permit-id: uint }
  {
    last-inspection-date: uint,
    inspection-result: (string-ascii 20),
    violations-count: uint
  }
)

(define-read-only (get-permit (permit-id uint))
  (ok (map-get? permits { permit-id: permit-id }))
)

(define-read-only (get-vendor-permits (vendor principal))
  (ok (map-get? vendor-permits { vendor: vendor }))
)

(define-read-only (is-permit-valid (permit-id uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (ok (and
        (get is-active permit-data)
        (>= (get permit-expiry permit-data) burn-block-height)
      ))
    (err ERR-NOT-FOUND)
  )
)

(define-public (issue-permit
  (vendor-name (string-ascii 100))
  (stall-location (string-ascii 100))
  (cuisine-type (string-ascii 50))
  (expiry-blocks uint)
)
  (let
    (
      (new-permit-id (+ (var-get permit-counter) u1))
      (expiry-height (+ burn-block-height expiry-blocks))
    )
    (if (not (is-eq tx-sender CONTRACT-OWNER))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set permits
          { permit-id: new-permit-id }
          {
            vendor-name: vendor-name,
            vendor-address: tx-sender,
            stall-location: stall-location,
            cuisine-type: cuisine-type,
            permit-expiry: expiry-height,
            created-at: burn-block-height,
            is-active: true,
            inspection-status: "pending"
          }
        )
        (var-set permit-counter new-permit-id)
        (var-set total-active-permits (+ (var-get total-active-permits) u1))
        (ok new-permit-id)
      )
    )
  )
)

(define-public (renew-permit (permit-id uint) (additional-blocks uint))
  (match (map-get? permits { permit-id: permit-id })
    permit-data
      (if (not (is-eq (get vendor-address permit-data) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let
          (
            (new-expiry (+ (get permit-expiry permit-data) additional-blocks))
          )
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { permit-expiry: new-expiry })
          )
          (ok true)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-permit (permit-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? permits { permit-id: permit-id })
      permit-data
        (begin
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { is-active: false })
          )
          (var-set total-active-permits (- (var-get total-active-permits) u1))
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-inspection
  (permit-id uint)
  (result (string-ascii 20))
  (violations uint)
)
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? permits { permit-id: permit-id })
      permit-data
        (begin
          (map-set inspections
            { permit-id: permit-id }
            {
              last-inspection-date: burn-block-height,
              inspection-result: result,
              violations-count: violations
            }
          )
          (map-set permits
            { permit-id: permit-id }
            (merge permit-data { inspection-status: result })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-inspection-record (permit-id uint))
  (ok (map-get? inspections { permit-id: permit-id }))
)
