;; title: airport_lounge_membership_registry
;; version: 1.0.0
;; summary: Smart contract for Airport Lounge Membership Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MEMBERSHIP-ACTIVE u1)
(define-constant MEMBERSHIP-INACTIVE u0)
(define-constant MEMBERSHIP-EXPIRED u2)

(define-map memberships
  {member-id: principal}
  {name: (string-ascii 100), lounge-access: (string-ascii 50), status: uint, created-at: uint, expires-at: uint}
)

(define-map member-count
  {member-id: principal}
  {visits: uint, last-visit: uint}
)

(define-data-var total-members uint u0)

(define-data-var registry-active bool true)

(define-read-only (get-membership (member principal))
  (map-get? memberships {member-id: member})
)

(define-read-only (get-member-visits (member principal))
  (map-get? member-count {member-id: member})
)

(define-read-only (is-member-active (member principal))
  (match (map-get? memberships {member-id: member})
    membership (and (is-eq (get status membership) MEMBERSHIP-ACTIVE) (>= (get expires-at membership) burn-block-height))
    false
  )
)

(define-public (register-membership (member principal) (name (string-ascii 100)) (lounge (string-ascii 50)) (duration-blocks uint))
  (if (not (var-get registry-active))
    (err ERR-UNAUTHORIZED)
    (if (is-some (map-get? memberships {member-id: member}))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set memberships
          {member-id: member}
          {name: name, lounge-access: lounge, status: MEMBERSHIP-ACTIVE, created-at: burn-block-height, expires-at: (+ burn-block-height duration-blocks)}
        )
        (map-set member-count
          {member-id: member}
          {visits: u0, last-visit: u0}
        )
        (var-set total-members (+ (var-get total-members) u1))
        (ok true)
      )
    )
  )
)

(define-public (record-lounge-visit (member principal))
  (if (not (is-member-active member))
    (err ERR-NOT-FOUND)
    (match (map-get? member-count {member-id: member})
      visits-data (begin
        (map-set member-count
          {member-id: member}
          {visits: (+ (get visits visits-data) u1), last-visit: burn-block-height}
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (renew-membership (member principal) (additional-blocks uint))
  (if (not (is-eq tx-sender member))
    (err ERR-UNAUTHORIZED)
    (match (map-get? memberships {member-id: member})
      membership (begin
        (map-set memberships
          {member-id: member}
          {name: (get name membership), lounge-access: (get lounge-access membership), status: MEMBERSHIP-ACTIVE, created-at: (get created-at membership), expires-at: (+ (get expires-at membership) additional-blocks)}
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-lounge-access (member principal) (new-lounge (string-ascii 50)))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? memberships {member-id: member})
      membership (begin
        (map-set memberships
          {member-id: member}
          {name: (get name membership), lounge-access: new-lounge, status: (get status membership), created-at: (get created-at membership), expires-at: (get expires-at membership)}
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-membership (member principal))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? memberships {member-id: member})
      membership (begin
        (map-set memberships
          {member-id: member}
          {name: (get name membership), lounge-access: (get lounge-access membership), status: MEMBERSHIP-INACTIVE, created-at: (get created-at membership), expires-at: (get expires-at membership)}
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
