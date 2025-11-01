;; hype-to-habit-transpiler
;; Converts initial excitement into recurring 30-minute build sessions

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-SCHEDULED u200)
(define-constant ERR-ALREADY-DONE u201)
(define-constant ERR-DUPLICATE-SCHEDULE u202)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data maps and vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; schedule a single 30-min session per day per user (day is an app-defined uint)
(define-map schedules
  { user: principal, day: uint }
  { planned: bool }
)

;; per-day completion
(define-map completions
  { user: principal, day: uint }
  { done: bool, completed-day: (optional uint) }
)

;; user habit aggregate
(define-map habits
  { user: principal }
  { streak: uint, last-day: (optional uint), total: uint, score: uint }
)

;; simple activity log
(define-map habit-logs
  { user: principal, seq: uint }
  { action: (buff 24), day: uint }
)

(define-map last-log
  { user: principal }
  { seq: uint }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (log! (user principal) (action (buff 24)) (day uint))
  (let ((meta (default-to { seq: u0 } (map-get? last-log { user: user })))
        (next (+ u1 (get seq meta))))
    (begin
      (map-set last-log { user: user } { seq: next })
      (map-set habit-logs { user: user, seq: next } { action: action, day: day })
      true)))

(define-private (get-habit-or-default (user principal))
  (default-to { streak: u0, last-day: none, total: u0, score: u0 }
              (map-get? habits { user: user })))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; public
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (schedule (day uint))
  (let ((key { user: tx-sender, day: day }))
    (if (is-some (map-get? schedules key))
        (err ERR-DUPLICATE-SCHEDULE)
        (begin
          (map-set schedules key { planned: true })
          (log! tx-sender 0x73636820 day)
          (ok true)))))

(define-public (complete (day uint))
  (let ((key { user: tx-sender, day: day }))
    (if (is-none (map-get? schedules key))
        (err ERR-NOT-SCHEDULED)
        (if (and (is-some (map-get? completions key))
                 (get done (unwrap-panic (map-get? completions key))))
            (err ERR-ALREADY-DONE)
            (let ((h (get-habit-or-default tx-sender)))
              (let (
                     (contiguous (and (is-some (get last-day h))
                                      (is-eq (+ (unwrap-panic (get last-day h)) u1) day)))
                     (new-streak (if contiguous (+ (get streak h) u1) u1))
                     (new-total (+ (get total h) u1))
                     (new-score (+ (* new-streak u10) new-total))
                   )
                (begin
                  (map-set completions key { done: true, completed-day: (some day) })
                  (map-set habits { user: tx-sender }
                    { streak: new-streak, last-day: (some day), total: new-total, score: new-score })
                  (log! tx-sender 0x646f6e65 day)
                  (ok true))))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-only
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-habit (user principal))
  (map-get? habits { user: user }))

(define-read-only (get-day-status (user principal) (day uint))
  (let ((sch (map-get? schedules { user: user, day: day }))
        (cmp (map-get? completions { user: user, day: day })))
    { scheduled: (is-some sch),
      completed: (if (is-some cmp) (get done (unwrap-panic cmp)) false) }))

(define-read-only (get-log-entry (user principal) (seq uint))
  (map-get? habit-logs { user: user, seq: seq }))
