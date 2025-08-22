;; Basic Umbrella Stand - Weather Emergency Sharing System
;; Core functionality: umbrella tracking, weather alerts, return reminders

(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-umbrella-not-found (err u101))
(define-constant err-umbrella-already-borrowed (err u102))
(define-constant err-umbrella-not-borrowed (err u103))
(define-constant err-invalid-weather-level (err u104))

;; Data structures
(define-map umbrellas
  { umbrella-id: uint }
  {
    borrower: (optional principal),
    borrowed-at: (optional uint),
    location: (string-ascii 50),
    status: (string-ascii 20)
  }
)

(define-map weather-alerts
  { alert-id: uint }
  {
    level: uint,
    message: (string-ascii 200),
    created-at: uint,
    active: bool
  }
)

(define-map user-borrows
  { user: principal }
  {
    umbrella-id: (optional uint),
    borrowed-at: (optional uint),
    reminder-sent: bool
  }
)

(define-data-var next-umbrella-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var current-weather-level uint u0)

;; Umbrella management
(define-public (add-umbrella (location (string-ascii 50)))
  (let ((umbrella-id (var-get next-umbrella-id)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (map-set umbrellas
      { umbrella-id: umbrella-id }
      {
        borrower: none,
        borrowed-at: none,
        location: location,
        status: "available"
      }
    )
    (var-set next-umbrella-id (+ umbrella-id u1))
    (ok umbrella-id)
  )
)

(define-public (borrow-umbrella (umbrella-id uint))
  (let ((umbrella (unwrap! (map-get? umbrellas { umbrella-id: umbrella-id }) err-umbrella-not-found)))
    (asserts! (is-none (get borrower umbrella)) err-umbrella-already-borrowed)
    (map-set umbrellas
      { umbrella-id: umbrella-id }
      (merge umbrella {
        borrower: (some tx-sender),
        borrowed-at: (some stacks-block-height),
        status: "borrowed"
      })
    )
    (map-set user-borrows
      { user: tx-sender }
      {
        umbrella-id: (some umbrella-id),
        borrowed-at: (some stacks-block-height),
        reminder-sent: false
      }
    )
    (ok true)
  )
)

(define-public (return-umbrella (umbrella-id uint))
  (let ((umbrella (unwrap! (map-get? umbrellas { umbrella-id: umbrella-id }) err-umbrella-not-found)))
    (asserts! (is-eq (get borrower umbrella) (some tx-sender)) err-umbrella-not-borrowed)
    (map-set umbrellas
      { umbrella-id: umbrella-id }
      (merge umbrella {
        borrower: none,
        borrowed-at: none,
        status: "available"
      })
    )
    (map-delete user-borrows { user: tx-sender })
    (ok true)
  )
)

;; Weather alerts
(define-public (create-weather-alert (level uint) (message (string-ascii 200)))
  (let ((alert-id (var-get next-alert-id)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (asserts! (<= level u5) err-invalid-weather-level)
    (map-set weather-alerts
      { alert-id: alert-id }
      {
        level: level,
        message: message,
        created-at: stacks-block-height,
        active: true
      }
    )
    (var-set next-alert-id (+ alert-id u1))
    (var-set current-weather-level level)
    (ok alert-id)
  )
)

(define-public (deactivate-alert (alert-id uint))
  (let ((alert (unwrap! (map-get? weather-alerts { alert-id: alert-id }) err-umbrella-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (map-set weather-alerts
      { alert-id: alert-id }
      (merge alert { active: false })
    )
    (ok true)
  )
)

;; Return reminder system
(define-public (mark-reminder-sent (user principal))
  (let ((user-borrow (unwrap! (map-get? user-borrows { user: user }) err-umbrella-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (map-set user-borrows
      { user: user }
      (merge user-borrow { reminder-sent: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-umbrella (umbrella-id uint))
  (map-get? umbrellas { umbrella-id: umbrella-id })
)

(define-read-only (get-user-borrow (user principal))
  (map-get? user-borrows { user: user })
)

(define-read-only (get-weather-alert (alert-id uint))
  (map-get? weather-alerts { alert-id: alert-id })
)

(define-read-only (get-current-weather-level)
  (var-get current-weather-level)
)

(define-read-only (needs-return-reminder (user principal))
  (match (map-get? user-borrows { user: user })
    user-borrow
      (and
        (is-some (get umbrella-id user-borrow))
        (not (get reminder-sent user-borrow))
        (> stacks-block-height (+ (default-to u0 (get borrowed-at user-borrow)) u144))
      )
    false
  )
)
