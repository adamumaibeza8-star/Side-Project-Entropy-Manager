;; scope-shrink-ray
;; Auto-minimizes features until something actually ships

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-ALREADY-INIT u101)
(define-constant ERR-FEATURE-NOT-FOUND u102)
(define-constant ERR-BAD-STATUS u103)
(define-constant ERR-NO-CHANGE u104)

(define-constant STATUS-PLANNED u0)
(define-constant STATUS-OPTIONAL u1)
(define-constant STATUS-DEFERRED u2)
(define-constant STATUS-SHIPPED u3)

(define-constant LOG-ACTION-ADD 0x616464)                ;; "add"
(define-constant LOG-ACTION-SHRINK-OPT 0x736f)          ;; "so"
(define-constant LOG-ACTION-SHRINK-DEF 0x7364)          ;; "sd"
(define-constant LOG-ACTION-SHIP 0x736870)              ;; "shp"

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data vars
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-data-var project-owner (optional principal) none)
(define-data-var last-feature-id uint u0)
(define-data-var count-planned uint u0)
(define-data-var count-optional uint u0)
(define-data-var count-deferred uint u0)
(define-data-var count-shipped uint u0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-map features
  { id: uint }
  {
    name: (buff 64),
    description: (optional (buff 160)),
    priority: uint,
    status: uint,
    created-at: uint,
    shipped-at: (optional uint)
  }
)

(define-map feature-meta
  { id: uint }
  { last-seq: uint }
)

(define-map feature-logs
  { id: uint, seq: uint }
  { action: (buff 32), by: principal, note: (optional (buff 80)) }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-private (assert-owner)
  (if (and (is-some (var-get project-owner)) (is-eq (unwrap-panic (var-get project-owner)) tx-sender))
      (ok true)
      (err ERR-NOT-OWNER)))

(define-private (feature-exists (id uint))
  (is-some (map-get? features { id: id })))

(define-private (log! (id uint) (action (buff 32)) (note (optional (buff 80))))
  (let
    (
      (meta (default-to { last-seq: u0 } (map-get? feature-meta { id: id })))
      (next (+ u1 (get last-seq meta)))
    )
    (begin
      (map-set feature-meta { id: id } { last-seq: next })
      (map-set feature-logs { id: id, seq: next }
        { action: action, by: tx-sender, note: note })
      true)))

(define-private (shift-count! (from uint) (to uint))
  (begin
    (if (is-eq from STATUS-PLANNED) (begin (var-set count-planned (- (var-get count-planned) u1)) true) true)
    (if (is-eq from STATUS-OPTIONAL) (begin (var-set count-optional (- (var-get count-optional) u1)) true) true)
    (if (is-eq from STATUS-DEFERRED) (begin (var-set count-deferred (- (var-get count-deferred) u1)) true) true)
    (if (is-eq from STATUS-SHIPPED) (begin (var-set count-shipped (- (var-get count-shipped) u1)) true) true)
    (if (is-eq to STATUS-PLANNED) (begin (var-set count-planned (+ (var-get count-planned) u1)) true) true)
    (if (is-eq to STATUS-OPTIONAL) (begin (var-set count-optional (+ (var-get count-optional) u1)) true) true)
    (if (is-eq to STATUS-DEFERRED) (begin (var-set count-deferred (+ (var-get count-deferred) u1)) true) true)
    (if (is-eq to STATUS-SHIPPED) (begin (var-set count-shipped (+ (var-get count-shipped) u1)) true) true)
    true))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; public functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-public (init-project)
  (if (is-none (var-get project-owner))
      (begin (var-set project-owner (some tx-sender)) (ok true))
      (err ERR-ALREADY-INIT)))

(define-public (add-feature (name (buff 64)) (description (optional (buff 160))) (priority uint))
  (if (is-ok (assert-owner))
      (let ((id (+ (var-get last-feature-id) u1)))
        (begin
          (var-set last-feature-id id)
          (map-set features { id: id }
            { name: name,
              description: description,
              priority: priority,
              status: STATUS-PLANNED,
              created-at: id,
              shipped-at: none })
          (map-set feature-meta { id: id } { last-seq: u0 })
          (var-set count-planned (+ (var-get count-planned) u1))
          (log! id 0x616464 none)
          (ok id)))
      (err ERR-NOT-OWNER)))

(define-public (shrink-to-optional (id uint))
  (if (is-ok (assert-owner))
      (if (not (feature-exists id)) (err ERR-FEATURE-NOT-FOUND)
        (let ((ft (unwrap-panic (map-get? features { id: id }))))
          (if (is-eq (get status ft) STATUS-PLANNED)
              (begin
                (map-set features { id: id } (merge ft { status: STATUS-OPTIONAL }))
                (shift-count! STATUS-PLANNED STATUS-OPTIONAL)
                (log! id 0x736f none)
                (ok true))
              (err ERR-BAD-STATUS))))
      (err ERR-NOT-OWNER)))

(define-public (shrink-to-deferred (id uint))
  (if (is-ok (assert-owner))
      (if (not (feature-exists id)) (err ERR-FEATURE-NOT-FOUND)
        (let ((ft (unwrap-panic (map-get? features { id: id }))) (st (get status (unwrap-panic (map-get? features { id: id })))) )
          (if (or (is-eq st STATUS-PLANNED) (is-eq st STATUS-OPTIONAL))
              (begin
                (map-set features { id: id } (merge ft { status: STATUS-DEFERRED }))
                (shift-count! st STATUS-DEFERRED)
                (log! id 0x7364 none)
                (ok true))
              (err ERR-BAD-STATUS))))
      (err ERR-NOT-OWNER)))

(define-public (ship-feature (id uint) (tag (buff 32)))
  (if (is-ok (assert-owner))
      (if (not (feature-exists id)) (err ERR-FEATURE-NOT-FOUND)
        (let ((ft (unwrap-panic (map-get? features { id: id }))) (st (get status (unwrap-panic (map-get? features { id: id })))) )
          (if (or (is-eq st STATUS-PLANNED) (is-eq st STATUS-OPTIONAL))
              (begin
                (map-set features { id: id } (merge ft { status: STATUS-SHIPPED, shipped-at: (some id) }))
                (shift-count! st STATUS-SHIPPED)
                (log! id 0x736870 (some tag))
                (ok true))
              (err ERR-BAD-STATUS))))
      (err ERR-NOT-OWNER)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-only functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-read-only (get-feature (id uint))
  (map-get? features { id: id }))

(define-read-only (get-owner)
  (var-get project-owner))

(define-read-only (get-counts)
  { planned: (var-get count-planned),
    optional: (var-get count-optional),
    deferred: (var-get count-deferred),
    shipped: (var-get count-shipped) })

(define-read-only (get-entropy)
  (let ((p (var-get count-planned)) (o (var-get count-optional)) (d (var-get count-deferred)) (s (var-get count-shipped)))
    { planned: p,
      optional: o,
      deferred: d,
      shipped: s,
      ;; naive entropy: heavier weight on earlier-stage work; shipping lowers pressure in reporting
      score: (+ (+ (* p u3) (* o u2)) (+ d (* s u0))) }))

(define-read-only (get-log-entry (id uint) (seq uint))
  (map-get? feature-logs { id: id, seq: seq }))
