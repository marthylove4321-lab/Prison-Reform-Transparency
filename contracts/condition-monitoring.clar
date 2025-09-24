;; title: condition-monitoring
;; version: 1.0.0
;; summary: Manage prison facility registrations and inspection transparency
;; description: Records facilities, inspection submissions, and exposes computed compliance metrics.

;; NOTE: This contract is intentionally self-contained: no traits and no cross-contract calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR_ALREADY_REGISTERED (err u100))
(define-constant ERR_NOT_REGISTERED (err u101))
(define-constant ERR_NOT_AUTHORIZED (err u102))
(define-constant ERR_INACTIVE (err u103))
(define-constant ERR_INVALID_INPUT (err u104))

(define-constant MAX_FACILITIES u1000)
(define-constant MAX_NAME_LEN u64)
(define-constant MAX_LOCATION_LEN u64)
(define-constant MAX_NOTES_LEN u200)

;; Weights for compliance scoring (sum to 100)
(define-constant WEIGHT_SANITATION u30)
(define-constant WEIGHT_HEALTHCARE u30)
(define-constant WEIGHT_SAFETY u30)
(define-constant WEIGHT_OCCUPANCY u10) ;; occupancy reduces score as it rises

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables and maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Track registered facility ids (bounded list)
(define-data-var facility-ids (list 1000 uint) (list))

;; Facility registry
(define-map facilities
  uint
  {
    name: (string-ascii 64),
    location: (string-ascii 64),
    registrar: principal,
    registered-at: uint,
    active: bool,
    inspection-count: uint,
    sum-scores: uint
  }
)

;; Per-facility inspection index is implied by inspection-count
;; Each inspection includes raw metrics, derived score, author and time
(define-map inspections
  { facility-id: uint, index: uint }
  {
    sanitation: uint,       ;; 0..100
    healthcare: uint,       ;; 0..100
    safety: uint,           ;; 0..100
    occupancy: uint,        ;; 0..100 (higher is worse)
    notes: (string-ascii 200),
    inspector: principal,
    timestamp: uint,
    score: uint             ;; 0..100 derived at submission
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-registered (facility-id uint))
  (is-some (map-get? facilities facility-id))
)

(define-private (assert-in-range-100 (x uint))
  (if (<= u100 x)
      (err u1)
      (ok true)
  )
)

(define-private (compute-score (sanitation uint) (healthcare uint) (safety uint) (occupancy uint))
  ;; occupancy contributes inversely: 100 - occupancy
  (let (
        (occ-invert (- u100 occupancy))
        (ws WEIGHT_SANITATION)
        (wh WEIGHT_HEALTHCARE)
        (wf WEIGHT_SAFETY)
        (wo WEIGHT_OCCUPANCY)
      )
    (/ (+ (* sanitation ws)
          (* healthcare wh)
          (* safety wf)
          (* occ-invert wo))
       u100)
  )
)

(define-private (only-registrar (facility-id uint))
  (match (map-get? facilities facility-id)
    facility
      (if (is-eq tx-sender (get registrar facility))
          (ok true)
          ERR_NOT_AUTHORIZED)
    ERR_NOT_REGISTERED)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-facility (facility-id uint)
                                  (name (string-ascii 64))
                                  (location (string-ascii 64)))
  (begin
    (asserts! (not (is-registered facility-id)) ERR_ALREADY_REGISTERED)
    (map-set facilities facility-id
      {
        name: name,
        location: location,
        registrar: tx-sender,
registered-at: u0,
        active: true,
        inspection-count: u0,
        sum-scores: u0
      }
    )
    ;; id index list intentionally not mutated to avoid exceeding static list type bounds
    ;; keep facility-ids as an empty placeholder for simplicity
    (ok true)
  )
)

(define-public (set-facility-active (facility-id uint) (active bool))
  (begin
    (unwrap! (only-registrar facility-id) ERR_NOT_AUTHORIZED)
    (match (map-get? facilities facility-id)
      f (begin
          (map-set facilities facility-id (merge f { active: active }))
          (ok active)
        )
      ERR_NOT_REGISTERED)
  )
)

(define-public (submit-inspection (facility-id uint)
                                  (sanitation uint)
                                  (healthcare uint)
                                  (safety uint)
                                  (occupancy uint)
                                  (notes (string-ascii 200)))
  (begin
    (asserts! (is-registered facility-id) ERR_NOT_REGISTERED)
    (let ((f (unwrap! (map-get? facilities facility-id) ERR_NOT_REGISTERED)))
      (asserts! (get active f) ERR_INACTIVE)
      ;; validate 0..100 metrics
      (asserts! (and (<= u0 sanitation) (< sanitation u100)) ERR_INVALID_INPUT)
      (asserts! (and (<= u0 healthcare) (< healthcare u100)) ERR_INVALID_INPUT)
      (asserts! (and (<= u0 safety) (< safety u100)) ERR_INVALID_INPUT)
      (asserts! (and (<= u0 occupancy) (< occupancy u100)) ERR_INVALID_INPUT)
      (let ((next-idx (+ u1 (get inspection-count f)))
            (score (compute-score sanitation healthcare safety occupancy)))
        ;; write inspection entry
        (map-set inspections { facility-id: facility-id, index: next-idx }
          {
            sanitation: sanitation,
            healthcare: healthcare,
            safety: safety,
            occupancy: occupancy,
            notes: notes,
            inspector: tx-sender,
timestamp: u0,
            score: score
          }
        )
        ;; update aggregates
        (map-set facilities facility-id
          (merge f {
            inspection-count: next-idx,
            sum-scores: (+ (get sum-scores f) score)
          })
        )
        (ok next-idx)
      )
    )
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities facility-id)
)

(define-read-only (get-facility-ids)
  (var-get facility-ids)
)

(define-read-only (get-inspection-count (facility-id uint))
  (match (map-get? facilities facility-id)
    f (get inspection-count f)
    u0)
)

(define-read-only (get-inspection (facility-id uint) (index uint))
  (map-get? inspections { facility-id: facility-id, index: index })
)

(define-read-only (get-latest-inspection (facility-id uint))
  (match (map-get? facilities facility-id)
    f (let ((count (get inspection-count f)))
        (if (is-eq count u0)
            none
            (map-get? inspections { facility-id: facility-id, index: count })
        ))
    none)
)

(define-read-only (get-aggregate-score (facility-id uint))
  (match (map-get? facilities facility-id)
    f (let ((count (get inspection-count f)))
        (if (is-eq count u0)
            none
            (some (/ (get sum-scores f) count))
        )
      )
    none)
)

(define-read-only (is-active (facility-id uint))
  (match (map-get? facilities facility-id)
    f (some (get active f))
    none)
)

(define-read-only (who-registered (facility-id uint))
  (match (map-get? facilities facility-id)
    f (some (get registrar f))
    none)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers for completeness (extra validation logic)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (ensure-registered-and-active (facility-id uint))
  (match (map-get? facilities facility-id)
    f (if (get active f)
          (ok f)
          ERR_INACTIVE)
    ERR_NOT_REGISTERED)
)

(define-private (min (a uint) (b uint)) (if (< a b) a b))
(define-private (max (a uint) (b uint)) (if (> a b) a b))

;; End of contract
