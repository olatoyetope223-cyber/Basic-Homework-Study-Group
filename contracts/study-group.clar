;; Study Groups Contract
;; Enables students to create subject-specific study groups with session scheduling

;; Data structures
(define-map groups
  { group-id: uint }
  {
    creator: principal,
    subject: (string-ascii 50),
    name: (string-ascii 100),
    max-members: uint,
    member-count: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map group-members
  { group-id: uint, member: principal }
  { joined-at: uint, progress-points: uint }
)

(define-map study-sessions
  { group-id: uint, session-id: uint }
  {
    scheduled-at: uint,
    duration-minutes: uint,
    topic: (string-ascii 100),
    created-by: principal,
    attendee-count: uint
  }
)

(define-map session-attendance
  { group-id: uint, session-id: uint, member: principal }
  { attended: bool, joined-at: uint }
)

;; Storage
(define-data-var next-group-id uint u1)
(define-data-var next-session-id uint u1)

;; Constants
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-GROUP-FULL (err u400))
(define-constant ERR-ALREADY-MEMBER (err u409))
(define-constant ERR-INVALID-INPUT (err u422))

;; Create study group
(define-public (create-group (subject (string-ascii 50)) (name (string-ascii 100)) (max-members uint))
  (let ((group-id (var-get next-group-id)))
    (asserts! (and (> (len subject) u0) (> (len name) u0) (> max-members u0)) ERR-INVALID-INPUT)
    (map-set groups
      { group-id: group-id }
      {
        creator: tx-sender,
        subject: subject,
        name: name,
        max-members: max-members,
        member-count: u1,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    (map-set group-members
      { group-id: group-id, member: tx-sender }
      { joined-at: stacks-block-height, progress-points: u0 }
    )
    (var-set next-group-id (+ group-id u1))
    (ok group-id)
  )
)

;; Join study group
(define-public (join-group (group-id uint))
  (let ((group (unwrap! (map-get? groups { group-id: group-id }) ERR-NOT-FOUND)))
    (asserts! (get is-active group) ERR-NOT-FOUND)
    (asserts! (< (get member-count group) (get max-members group)) ERR-GROUP-FULL)
    (asserts! (is-none (map-get? group-members { group-id: group-id, member: tx-sender })) ERR-ALREADY-MEMBER)

    (map-set group-members
      { group-id: group-id, member: tx-sender }
      { joined-at: stacks-block-height, progress-points: u0 }
    )
    (map-set groups
      { group-id: group-id }
      (merge group { member-count: (+ (get member-count group) u1) })
    )
    (ok true)
  )
)

;; Schedule study session
(define-public (schedule-session (group-id uint) (scheduled-at uint) (duration-minutes uint) (topic (string-ascii 100)))
  (let (
    (group (unwrap! (map-get? groups { group-id: group-id }) ERR-NOT-FOUND))
    (session-id (var-get next-session-id))
  )
    (asserts! (get is-active group) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? group-members { group-id: group-id, member: tx-sender })) ERR-UNAUTHORIZED)
    (asserts! (and (> scheduled-at stacks-block-height) (> duration-minutes u0) (> (len topic) u0)) ERR-INVALID-INPUT)

    (map-set study-sessions
      { group-id: group-id, session-id: session-id }
      {
        scheduled-at: scheduled-at,
        duration-minutes: duration-minutes,
        topic: topic,
        created-by: tx-sender,
        attendee-count: u0
      }
    )
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

;; Record session attendance
(define-public (record-attendance (group-id uint) (session-id uint))
  (let (
    (group (unwrap! (map-get? groups { group-id: group-id }) ERR-NOT-FOUND))
    (session (unwrap! (map-get? study-sessions { group-id: group-id, session-id: session-id }) ERR-NOT-FOUND))
    (member-data (unwrap! (map-get? group-members { group-id: group-id, member: tx-sender }) ERR-UNAUTHORIZED))
  )
    (asserts! (get is-active group) ERR-NOT-FOUND)
    (asserts! (>= stacks-block-height (get scheduled-at session)) ERR-INVALID-INPUT)

    (map-set session-attendance
      { group-id: group-id, session-id: session-id, member: tx-sender }
      { attended: true, joined-at: stacks-block-height }
    )
    (map-set group-members
      { group-id: group-id, member: tx-sender }
      (merge member-data { progress-points: (+ (get progress-points member-data) u10) })
    )
    (map-set study-sessions
      { group-id: group-id, session-id: session-id }
      (merge session { attendee-count: (+ (get attendee-count session) u1) })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-group (group-id uint))
  (map-get? groups { group-id: group-id })
)

(define-read-only (get-member-info (group-id uint) (member principal))
  (map-get? group-members { group-id: group-id, member: member })
)

(define-read-only (get-session (group-id uint) (session-id uint))
  (map-get? study-sessions { group-id: group-id, session-id: session-id })
)

(define-read-only (check-attendance (group-id uint) (session-id uint) (member principal))
  (map-get? session-attendance { group-id: group-id, session-id: session-id, member: member })
)
