
;; Adaptive Learning Engine
;; Manages student progress and dynamic difficulty adjustment

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-invalid-domain (err u102))
(define-constant err-invalid-difficulty (err u103))

;; Data Variables
(define-data-var minimum-pass-score uint u70)
(define-data-var maximum-difficulty uint u10)

;; Data Maps
(define-map student-profiles
  { student-id: principal }
  {
    total-score: uint,
    exercises-completed: uint,
    current-level: uint,
    last-assessment: uint
  }
)

(define-map domain-progress
  { student-id: principal, domain: (string-ascii 24) }
  {
    proficiency-level: uint,
    exercises-completed: uint,
    average-score: uint,
    current-difficulty: uint
  }
)

(define-map learning-paths
  { student-id: principal }
  {
    current-domain: (string-ascii 24),
    recommended-topics: (list 10 (string-ascii 24)),
    difficulty-level: uint
  }
)

;; Public Functions

;; Register new student
(define-public (register-student)
  (begin
    (asserts! (is-none (get-student-profile tx-sender)) (err u104))
    (ok (map-set student-profiles
      { student-id: tx-sender }
      {
        total-score: u0,
        exercises-completed: u0,
        current-level: u1,
        last-assessment: u0
      }))))

;; Initialize domain progress
(define-public (initialize-domain (domain (string-ascii 24)))
  (begin
    (asserts! (is-some (get-student-profile tx-sender)) err-not-registered)
    (ok (map-set domain-progress
      { student-id: tx-sender, domain: domain }
      {
        proficiency-level: u1,
        exercises-completed: u0,
        average-score: u0,
        current-difficulty: u1
      }))))

;; Record exercise completion
(define-public (record-exercise-completion 
    (domain (string-ascii 24))
    (score uint))
  (let
    ((student-data (unwrap! (get-student-profile tx-sender) err-not-registered))
     (domain-data (unwrap! (get-domain-progress tx-sender domain) err-invalid-domain)))
    (begin
      (unwrap! (update-domain-progress domain score domain-data) err-invalid-domain)
      (unwrap! (update-student-profile score student-data) err-invalid-domain)
      (unwrap! (adjust-difficulty domain score domain-data) err-invalid-domain)
      (ok true))))

;; Private Functions

;; Update domain progress
(define-private (update-domain-progress 
    (domain (string-ascii 24))
    (score uint)
    (domain-data {
      proficiency-level: uint,
      exercises-completed: uint,
      average-score: uint,
      current-difficulty: uint
    }))
  (let
    ((new-completed (+ (get exercises-completed domain-data) u1))
     (new-average (/ (+ (* (get average-score domain-data)
                          (get exercises-completed domain-data))
                       score)
                    new-completed)))
    (ok (map-set domain-progress
      { student-id: tx-sender, domain: domain }
      {
        proficiency-level: (get proficiency-level domain-data),
        exercises-completed: new-completed,
        average-score: new-average,
        current-difficulty: (get current-difficulty domain-data)
      }))))

;; Update student profile
(define-private (update-student-profile
    (score uint)
    (student-data {
      total-score: uint,
      exercises-completed: uint,
      current-level: uint,
      last-assessment: uint
    }))
  (ok (map-set student-profiles
    { student-id: tx-sender }
    {
      total-score: (+ (get total-score student-data) score),
      exercises-completed: (+ (get exercises-completed student-data) u1),
      current-level: (get current-level student-data),
      last-assessment: (get last-assessment student-data)
    })))

;; Adjust difficulty based on performance
(define-private (adjust-difficulty
    (domain (string-ascii 24))
    (score uint)
    (domain-data {
      proficiency-level: uint,
      exercises-completed: uint,
      average-score: uint,
      current-difficulty: uint
    }))
  (let
    ((new-difficulty (if (>= score (var-get minimum-pass-score))
                        (if (> (+ (get current-difficulty domain-data) u1) (var-get maximum-difficulty))
                            (var-get maximum-difficulty)
                            (+ (get current-difficulty domain-data) u1))
                        (if (> (- (get current-difficulty domain-data) u1) u1)
                            (- (get current-difficulty domain-data) u1)
                            u1))))
    (ok (map-set domain-progress
      { student-id: tx-sender, domain: domain }
      {
        proficiency-level: (get proficiency-level domain-data),
        exercises-completed: (get exercises-completed domain-data),
        average-score: (get average-score domain-data),
        current-difficulty: new-difficulty
      }))))

;; Getter Functions

;; Get student profile
(define-read-only (get-student-profile (student principal))
  (map-get? student-profiles { student-id: student }))

;; Get domain progress
(define-read-only (get-domain-progress (student principal) (domain (string-ascii 24)))
  (map-get? domain-progress { student-id: student, domain: domain }))

;; Get learning path
(define-read-only (get-learning-path (student principal))
  (map-get? learning-paths { student-id: student }))

;; Administrative Functions

;; Update minimum pass score
(define-public (set-minimum-pass-score (new-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set minimum-pass-score new-score))))

;; Update maximum difficulty
(define-public (set-maximum-difficulty (new-max uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set maximum-difficulty new-max))))

