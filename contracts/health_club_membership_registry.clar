;; title: health_club_membership_registry
;; version: 1.0.0
;; summary: Smart contract for Health Club Membership Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-members uint u0)
(define-data-var membership-fee uint u50000000)

(define-map members
  { member-id: principal }
  {
    name: (string-ascii 100),
    status: (string-ascii 10),
    join-date: uint,
    expiry-date: uint,
    balance: uint
  }
)

(define-map membership-plans
  { plan-name: (string-ascii 50) }
  {
    duration-months: uint,
    cost-ustx: uint,
    features: (string-ascii 200)
  }
)

(define-map payment-history
  { tx-id: uint }
  {
    member: principal,
    amount: uint,
    paid-at: uint
  }
)

(define-read-only (get-member-info (member principal))
  (ok (map-get? members { member-id: member }))
)

(define-read-only (get-membership-plan (plan-name (string-ascii 50)))
  (ok (map-get? membership-plans { plan-name: plan-name }))
)

(define-read-only (is-active-member (member principal))
  (let ((member-data (map-get? members { member-id: member })))
    (if (is-none member-data)
      (ok false)
      (ok (and
        (is-eq (get status (unwrap! member-data (err ERR-NOT-FOUND))) "active")
        (>= (get expiry-date (unwrap! member-data (err ERR-NOT-FOUND))) burn-block-height)
      ))
    )
  )
)

(define-public (register-membership (name (string-ascii 100)) (plan-name (string-ascii 50)))
  (let (
    (plan (unwrap! (map-get? membership-plans { plan-name: plan-name }) (err ERR-NOT-FOUND)))
    (cost (get cost-ustx plan))
    (duration (* (get duration-months plan) u2628000))
  )
    (asserts! (is-none (map-get? members { member-id: tx-sender })) (err ERR-ALREADY-EXISTS))
    (try! (stx-transfer? cost tx-sender CONTRACT-OWNER))
    (map-set members
      { member-id: tx-sender }
      {
        name: name,
        status: "active",
        join-date: burn-block-height,
        expiry-date: (+ burn-block-height duration),
        balance: cost
      }
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (renew-membership (member principal) (plan-name (string-ascii 50)))
  (let (
    (member-data (unwrap! (map-get? members { member-id: member }) (err ERR-NOT-FOUND)))
    (plan (unwrap! (map-get? membership-plans { plan-name: plan-name }) (err ERR-NOT-FOUND)))
    (cost (get cost-ustx plan))
    (duration (* (get duration-months plan) u2628000))
  )
    (asserts! (is-eq tx-sender member) (err ERR-UNAUTHORIZED))
    (try! (stx-transfer? cost member CONTRACT-OWNER))
    (map-set members
      { member-id: member }
      (merge member-data {
        status: "active",
        expiry-date: (+ burn-block-height duration),
        balance: (+ (get balance member-data) cost)
      })
    )
    (ok true)
  )
)

(define-public (deactivate-membership (member principal))
  (let ((member-data (unwrap! (map-get? members { member-id: member }) (err ERR-NOT-FOUND))))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set members
      { member-id: member }
      (merge member-data { status: "inactive" })
    )
    (ok true)
  )
)

(define-public (add-membership-plan (plan-name (string-ascii 50)) (duration-months uint) (cost-ustx uint) (features (string-ascii 200)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set membership-plans
      { plan-name: plan-name }
      {
        duration-months: duration-months,
        cost-ustx: cost-ustx,
        features: features
      }
    )
    (ok true)
  )
)
