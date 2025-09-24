;; title: rehabilitation-success
;; version: 1.0.0
;; summary: Track rehabilitation program participation and post-release outcomes
;; description: Enroll participants, log sessions and check-ins, and compute a simple success score.

;; NOTE: Self-contained Clarity code with no traits and no cross-contract calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(define-constant ERR_ALREADY_ENROLLED (err u200))
(define-constant ERR_NOT_ENROLLED (err u201))
(define-constant ERR_INVALID (err u202))
(define-constant ERR_NOT_AUTHORIZED (err u203))

(define-constant MAX_NAME_LEN u64)
(define-constant MAX_NOTES_LEN u200)
(define-constant MAX_PARTICIPANTS u5000)

;; Scoring weights (sum to 100)
(define-constant W_SESSION_AVG u60)
(define-constant W_CHECKIN_POS u40)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data definitions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var participant-ids (list 5000 uint) (list))

(define-map participants
  uint
  {
    name: (string-ascii 64),
    program-id: uint,
    enrolled-by: principal,
    enrolled-at: uint,
    status: (string-ascii 16),          ;; "ongoing", "completed", "dropped"
    session-count: uint,
    session-score-sum: uint,
    checkin-count: uint,
    positive-checkins: uint
  }
)

(define-map sessions
  { participant-id: uint, index: uint }
  {
    attended: bool,
    score: uint,                           ;; 0..100
    notes: (string-ascii 200),
    timestamp: uint
  }
)

(define-map checkins
  { participant-id: uint, index: uint }
  {
    employed: bool,
    housing-stable: bool,
    recidivism: bool,                      ;; true means recidivism occurred
    notes: (string-ascii 200),
    timestamp: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (exists? (participant-id uint))
  (is-some (map-get? participants participant-id))
)

(define-private (status-valid? (s (string-ascii 16)))
  (or (is-eq s "ongoing") (is-eq s "completed") (is-eq s "dropped"))
)

(define-private (bool->u (b bool)) (if b u1 u0))

(define-private (compute-success (pid uint))
  (match (map-get? participants pid)
    p (let (
             (sc (get session-count p))
             (ss (get session-score-sum p))
             (cc (get checkin-count p))
             (pc (get positive-checkins p))
           )
        (let (
              (avg-session (if (is-eq sc u0) u0 (/ ss sc)))
              (pos-rate (if (is-eq cc u0) u0 (/ (* u100 pc) cc)))
             )
          (/ (+ (* avg-session W_SESSION_AVG)
                (* pos-rate W_CHECKIN_POS))
             u100)
        )
      )
    u0)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public entrypoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (enroll-participant (participant-id uint)
                                   (program-id uint)
                                   (name (string-ascii 64)))
  (begin
    (asserts! (not (exists? participant-id)) ERR_ALREADY_ENROLLED)
    (map-set participants participant-id
      {
        name: name,
        program-id: program-id,
        enrolled-by: tx-sender,
enrolled-at: u0,
        status: "ongoing",
        session-count: u0,
        session-score-sum: u0,
        checkin-count: u0,
        positive-checkins: u0
      }
    )
    ;; participant id index intentionally not mutated; keep placeholder empty list to simplify design
    (ok true)
  )
)

(define-public (set-status (participant-id uint) (status (string-ascii 16)))
  (begin
    (asserts! (status-valid? status) ERR_INVALID)
    (match (map-get? participants participant-id)
      p (if (is-eq tx-sender (get enrolled-by p))
            (begin
              (map-set participants participant-id (merge p { status: status }))
              (ok status))
            ERR_NOT_AUTHORIZED)
      ERR_NOT_ENROLLED)
  )
)

(define-public (complete-session (participant-id uint)
                                 (attended bool)
                                 (score uint)
                                 (notes (string-ascii 200)))
  (begin
    (match (map-get? participants participant-id)
      p (let ((next-idx (+ u1 (get session-count p)))
              (bounded-score (if (> score u100) u100 score)))
          (map-set sessions { participant-id: participant-id, index: next-idx }
            {
              attended: attended,
              score: bounded-score,
              notes: notes,
timestamp: u0
            }
          )
          (map-set participants participant-id
            (merge p {
              session-count: next-idx,
              session-score-sum: (+ (get session-score-sum p) bounded-score)
            })
          )
          (ok next-idx)
        )
      ERR_NOT_ENROLLED)
  )
)

(define-public (add-checkin (participant-id uint)
                            (employed bool)
                            (housing-stable bool)
                            (recidivism bool)
                            (notes (string-ascii 200)))
  (begin
    (match (map-get? participants participant-id)
      p (let ((next-idx (+ u1 (get checkin-count p)))
              (positive (if recidivism u0 (+ (bool->u employed) (bool->u housing-stable)))))
          (map-set checkins { participant-id: participant-id, index: next-idx }
            {
              employed: employed,
              housing-stable: housing-stable,
              recidivism: recidivism,
              notes: notes,
timestamp: u0
            }
          )
          (map-set participants participant-id
            (merge p {
              checkin-count: next-idx,
              positive-checkins: (+ (get positive-checkins p) (if (> positive u0) u1 u0))
            })
          )
          (ok next-idx)
        )
      ERR_NOT_ENROLLED)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only endpoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-participant (participant-id uint))
  (map-get? participants participant-id)
)

(define-read-only (get-participant-ids)
  (var-get participant-ids)
)

(define-read-only (get-session (participant-id uint) (index uint))
  (map-get? sessions { participant-id: participant-id, index: index })
)

(define-read-only (get-checkin (participant-id uint) (index uint))
  (map-get? checkins { participant-id: participant-id, index: index })
)

(define-read-only (get-session-count (participant-id uint))
  (match (map-get? participants participant-id)
    p (get session-count p)
    u0)
)

(define-read-only (get-checkin-count (participant-id uint))
  (match (map-get? participants participant-id)
    p (get checkin-count p)
    u0)
)

(define-read-only (get-success-score (participant-id uint))
  (some (compute-success participant-id))
)

(define-read-only (is-enrolled (participant-id uint))
  (some (exists? participant-id))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers (extra utilities)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (min (a uint) (b uint)) (if (< a b) a b))
(define-private (max (a uint) (b uint)) (if (> a b) a b))

;; End of contract
