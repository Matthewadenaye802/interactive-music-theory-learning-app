
;; Achievement Reward System
;; Manages achievements, points, and rewards for music theory learning

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-claimed (err u202))
(define-constant err-insufficient-points (err u203))

;; Data Variables
(define-data-var points-per-completion uint u10)
(define-data-var points-per-perfect-score uint u20)
(define-data-var level-up-threshold uint u100)

;; Data Maps
(define-map achievement-definitions
  { achievement-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    points-required: uint,
    badge-level: uint
  }
)

(define-map user-achievements
  { student-id: principal, achievement-id: uint }
  {
    claimed: bool,
    claimed-at: uint,
    points-earned: uint
  }
)

(define-map user-points
  { student-id: principal }
  {
    total-points: uint,
    current-level: uint,
    achievements-count: uint
  }
)

(define-map badges
  { badge-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    level-required: uint
  }
)

;; Public Functions

;; Initialize user points
(define-public (initialize-user-points)
  (begin
    (asserts! (is-none (get-user-points tx-sender)) (err u204))
    (ok (map-set user-points
      { student-id: tx-sender }
      {
        total-points: u0,
        current-level: u1,
        achievements-count: u0
      }))))

;; Award points for exercise completion
(define-public (award-exercise-points (score uint))
  (let
    ((user-data (unwrap! (get-user-points tx-sender) err-not-found))
     (points-earned (if (>= score u100)
                       (var-get points-per-perfect-score)
                       (var-get points-per-completion))))
    (begin
    (unwrap! (update-user-points points-earned user-data) err-not-found)
      (unwrap! (check-level-up user-data points-earned) err-not-found)
      (ok points-earned))))

;; Claim achievement
(define-public (claim-achievement (achievement-id uint))
  (let
    ((achievement (unwrap! (get-achievement-definition achievement-id) err-not-found))
     (user-data (unwrap! (get-user-points tx-sender) err-not-found)))
    (begin
      (asserts! (>= (get total-points user-data) (get points-required achievement)) err-insufficient-points)
      (asserts! (is-none (get-user-achievement tx-sender achievement-id)) err-already-claimed)
      (try! (record-achievement achievement-id (get points-required achievement)))
      (ok true))))

;; Private Functions

;; Update user points
(define-private (update-user-points
    (points uint)
    (user-data {
      total-points: uint,
      current-level: uint,
      achievements-count: uint
    }))
  (ok (map-set user-points
    { student-id: tx-sender }
    {
      total-points: (+ (get total-points user-data) points),
      current-level: (get current-level user-data),
      achievements-count: (get achievements-count user-data)
    })))

;; Check and process level up
(define-private (check-level-up
    (user-data {
      total-points: uint,
      current-level: uint,
      achievements-count: uint
    })
    (new-points uint))
  (let
    ((total-points (+ (get total-points user-data) new-points))
     (level-threshold (* (get current-level user-data) (var-get level-up-threshold))))
    (if (>= total-points level-threshold)
        (ok (map-set user-points
          { student-id: tx-sender }
          {
            total-points: total-points,
            current-level: (+ (get current-level user-data) u1),
            achievements-count: (get achievements-count user-data)
          }))
        (ok true))))

;; Record achievement claim
(define-private (record-achievement (achievement-id uint) (points uint))
  (begin
    (map-set user-achievements
      { student-id: tx-sender, achievement-id: achievement-id }
      {
        claimed: true,
        claimed-at: u0,
        points-earned: points
      })
    (ok (map-set user-points
      { student-id: tx-sender }
      {
        total-points: (get total-points (unwrap! (get-user-points tx-sender) err-not-found)),
        current-level: (get current-level (unwrap! (get-user-points tx-sender) err-not-found)),
        achievements-count: (+ (get achievements-count (unwrap! (get-user-points tx-sender) err-not-found)) u1)
      }))))

;; Getter Functions

;; Get achievement definition
(define-read-only (get-achievement-definition (achievement-id uint))
  (map-get? achievement-definitions { achievement-id: achievement-id }))

;; Get user achievement
(define-read-only (get-user-achievement (student principal) (achievement-id uint))
  (map-get? user-achievements { student-id: student, achievement-id: achievement-id }))

;; Get user points
(define-read-only (get-user-points (student principal))
  (map-get? user-points { student-id: student }))

;; Get badge details
(define-read-only (get-badge (badge-id uint))
  (map-get? badges { badge-id: badge-id }))

;; Administrative Functions

;; Add new achievement definition
(define-public (add-achievement-definition 
    (achievement-id uint)
    (name (string-ascii 50))
    (description (string-ascii 200))
    (points-required uint)
    (badge-level uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set achievement-definitions
      { achievement-id: achievement-id }
      {
        name: name,
        description: description,
        points-required: points-required,
        badge-level: badge-level
      }))))

;; Update points configuration
(define-public (update-points-config
    (completion-points uint)
    (perfect-score-points uint)
    (level-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set points-per-completion completion-points)
    (var-set points-per-perfect-score perfect-score-points)
    (var-set level-up-threshold level-threshold)
    (ok true)))

