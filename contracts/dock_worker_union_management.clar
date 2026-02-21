;; title: dock_worker_union_management
;; version: 1.0.0
;; summary: Smart contract for Dock Worker Union Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-MEMBER u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MEMBER-DUES u1000)

(define-data-var total-members uint u0)
(define-data-var union-treasury uint u0)

(define-map members
  {member-id: uint}
  {name: (string-ascii 50), status: (string-ascii 20), dues-paid: uint, joined-at: uint}
)

(define-map member-balance
  {member-id: uint}
  {balance: uint}
)

(define-map shift-assignments
  {shift-id: uint}
  {member-id: uint, shift-date: uint, hours: uint, completed: bool}
)

(define-map dues-records
  {member-id: uint}
  {last-paid-at: uint, next-due-at: uint, paid-amount: uint}
)

(define-public (register-member (member-id uint) (name (string-ascii 50)))
  (let ((existing (map-get? members {member-id: member-id})))
    (asserts! (is-none existing) (err ERR-ALREADY-EXISTS))
    (map-set members
      {member-id: member-id}
      {name: name, status: "active", dues-paid: u0, joined-at: burn-block-height}
    )
    (map-set dues-records
      {member-id: member-id}
      {last-paid-at: burn-block-height, next-due-at: (+ burn-block-height u100000), paid-amount: u0}
    )
    (map-set member-balance
      {member-id: member-id}
      {balance: u0}
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok member-id)
  )
)

(define-public (pay-dues (member-id uint) (amount uint))
  (let ((member (map-get? members {member-id: member-id})))
    (asserts! (is-some member) (err ERR-NOT-FOUND))
    (asserts! (>= amount MEMBER-DUES) (err ERR-INSUFFICIENT-BALANCE))
    (let ((current-dues (unwrap-panic (map-get? dues-records {member-id: member-id}))))
      (map-set dues-records
        {member-id: member-id}
        {last-paid-at: burn-block-height, next-due-at: (+ burn-block-height u100000), paid-amount: amount}
      )
      (var-set union-treasury (+ (var-get union-treasury) amount))
      (ok amount)
    )
  )
)

(define-public (assign-shift (shift-id uint) (member-id uint) (hours uint))
  (let ((member (map-get? members {member-id: member-id})))
    (asserts! (is-some member) (err ERR-NOT-FOUND))
    (asserts! (> hours u0) (err ERR-INVALID-MEMBER))
    (map-set shift-assignments
      {shift-id: shift-id}
      {member-id: member-id, shift-date: burn-block-height, hours: hours, completed: false}
    )
    (ok shift-id)
  )
)

(define-public (complete-shift (shift-id uint))
  (let ((shift (map-get? shift-assignments {shift-id: shift-id})))
    (asserts! (is-some shift) (err ERR-NOT-FOUND))
    (let ((shift-data (unwrap-panic shift)))
      (map-set shift-assignments
        {shift-id: shift-id}
        {member-id: (get member-id shift-data), shift-date: (get shift-date shift-data), hours: (get hours shift-data), completed: true}
      )
      (ok true)
    )
  )
)

(define-public (suspend-member (member-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (let ((member (map-get? members {member-id: member-id})))
      (asserts! (is-some member) (err ERR-NOT-FOUND))
      (let ((member-data (unwrap-panic member)))
        (map-set members
          {member-id: member-id}
          {name: (get name member-data), status: "suspended", dues-paid: (get dues-paid member-data), joined-at: (get joined-at member-data)}
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-member-info (member-id uint))
  (map-get? members {member-id: member-id})
)

(define-read-only (get-dues-status (member-id uint))
  (map-get? dues-records {member-id: member-id})
)

(define-read-only (get-union-treasury)
  (var-get union-treasury)
)
