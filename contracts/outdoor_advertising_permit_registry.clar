;; title: outdoor_advertising_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Outdoor Advertising Permit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-PERMIT-EXPIRED u410)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-permit-id uint u1)
(define-data-var total-permits uint u0)

(define-map permits
  { permit-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    permit-type: (string-ascii 50),
    status: (string-ascii 20),
    expiration-block: uint,
    created-at: uint,
    renewal-count: uint
  }
)

(define-map permit-approvals
  { permit-id: uint }
  {
    approved-by: principal,
    approval-date: uint,
    approved: bool
  }
)

(define-map location-index
  { location: (string-ascii 100) }
  { permit-ids: (list 50 uint) }
)

(define-public (create-permit
  (location (string-ascii 100))
  (permit-type (string-ascii 50))
  (validity-blocks uint)
)
  (let (
    (permit-id (var-get next-permit-id))
    (expiration (+ burn-block-height validity-blocks))
  )
    (map-set permits
      { permit-id: permit-id }
      {
        owner: tx-sender,
        location: location,
        permit-type: permit-type,
        status: "pending",
        expiration-block: expiration,
        created-at: burn-block-height,
        renewal-count: u0
      }
    )
    (var-set next-permit-id (+ permit-id u1))
    (var-set total-permits (+ (var-get total-permits) u1))
    (ok permit-id)
  )
)

(define-public (approve-permit (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (begin
        (map-set permit-approvals
          { permit-id: permit-id }
          {
            approved-by: tx-sender,
            approval-date: burn-block-height,
            approved: true
          }
        )
        (map-set permits
          { permit-id: permit-id }
          (merge
            (unwrap-panic permit)
            { status: "approved" }
          )
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-permit (permit-id uint) (additional-blocks uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (let (
        (current-permit (unwrap-panic permit))
      )
        (if (is-eq (get owner current-permit) tx-sender)
          (begin
            (map-set permits
              { permit-id: permit-id }
              (merge
                current-permit
                {
                  expiration-block: (+ (get expiration-block current-permit) additional-blocks),
                  renewal-count: (+ (get renewal-count current-permit) u1)
                }
              )
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-permit (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (begin
        (map-set permits
          { permit-id: permit-id }
          (merge
            (unwrap-panic permit)
            { status: "revoked" }
          )
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-permit-status (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (ok (get status (unwrap-panic permit)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (is-permit-valid (permit-id uint))
  (let (
    (permit (map-get? permits { permit-id: permit-id }))
  )
    (if (is-some permit)
      (let (
        (current-permit (unwrap-panic permit))
      )
        (and
          (is-eq (get status current-permit) "approved")
          (> (get expiration-block current-permit) burn-block-height)
        )
      )
      false
    )
  )
)
