;; title: linkedin-course-accumulation-tracker
;; version: 1.0.0
;; summary: Catalogs the growing collection of half-completed certificates that will 'definitely boost your resume'
;; description: A smart contract to track LinkedIn Learning courses, monitor progress decay, and measure career paralysis

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_COURSE_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_ENROLLED (err u102))
(define-constant ERR_INVALID_PROGRESS (err u103))
(define-constant ERR_COURSE_COMPLETED (err u104))
(define-constant ERR_INSUFFICIENT_PROCRASTINATION (err u105))
(define-constant MAX_PROGRESS u100)
(define-constant TYPICAL_ABANDONMENT_THRESHOLD u25)
(define-constant MOTIVATION_DECAY_RATE u5)
(define-constant CERTIFICATE_COLLECTION_LIMIT u50)

;; Data variables
(define-data-var next-course-id uint u1)
(define-data-var total-users uint u0)
(define-data-var global-abandonment-rate uint u0)
(define-data-var platform-procrastination-score uint u0)

;; Data maps
(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 256),
    provider: (string-ascii 128),
    category: (string-ascii 64),
    duration-hours: uint,
    enrollment-date: uint,
    abandonment-date: (optional uint),
    is-active: bool
  }
)

(define-map user-enrollments
  { user: principal, course-id: uint }
  {
    progress-percentage: uint,
    last-activity: uint,
    motivation-level: uint,
    excuse-count: uint,
    certificates-earned: uint,
    procrastination-score: uint
  }
)

(define-map user-profiles
  { user: principal }
  {
    total-courses-enrolled: uint,
    total-courses-abandoned: uint,
    total-certificates: uint,
    career-paralysis-index: uint,
    skill-gap-anxiety: uint,
    last-enrollment-date: uint
  }
)

(define-map skill-gaps
  { user: principal, skill: (string-ascii 64) }
  {
    identified-date: uint,
    anxiety-level: uint,
    courses-attempted: uint,
    still-missing: bool
  }
)

;; Private functions
(define-private (calculate-procrastination-score (progress uint) (days-inactive uint))
  (let (
    (base-score (* (- MAX_PROGRESS progress) u2))
    (inactivity-penalty (* days-inactive u3))
  )
    (+ base-score inactivity-penalty)
  )
)

(define-private (update-motivation-decay (current-motivation uint) (days-since-activity uint))
  (let (
    (decay-amount (* days-since-activity MOTIVATION_DECAY_RATE))
  )
    (if (<= decay-amount current-motivation)
      (- current-motivation decay-amount)
      u0
    )
  )
)

(define-private (calculate-career-paralysis-index (total-enrolled uint) (total-abandoned uint) (total-certificates uint))
  (let (
    (abandonment-ratio (if (> total-enrolled u0)
                        (/ (* total-abandoned u100) total-enrolled)
                        u0))
    (completion-deficit (if (> total-enrolled u0)
                         (- total-enrolled total-certificates)
                         u0))
  )
    (+ abandonment-ratio completion-deficit)
  )
)

(define-private (generate-skill-gap-anxiety (gaps-identified uint) (courses-attempted uint))
  (let (
    (gap-to-course-ratio (if (> courses-attempted u0)
                          (/ (* gaps-identified u100) courses-attempted)
                          u100))
  )
    (if (> gap-to-course-ratio u80)
      u100
      gap-to-course-ratio
    )
  )
)

;; Public functions
(define-public (enroll-in-course (title (string-ascii 256)) (provider (string-ascii 128)) (category (string-ascii 64)) (duration-hours uint))
  (let (
    (course-id (var-get next-course-id))
    (current-block-height stacks-block-height)
    (existing-enrollment (map-get? user-enrollments { user: tx-sender, course-id: course-id }))
  )
    (asserts! (is-none existing-enrollment) ERR_ALREADY_ENROLLED)
    
    (map-set courses
      { course-id: course-id }
      {
        title: title,
        provider: provider,
        category: category,
        duration-hours: duration-hours,
        enrollment-date: current-block-height,
        abandonment-date: none,
        is-active: true
      }
    )
    
    (map-set user-enrollments
      { user: tx-sender, course-id: course-id }
      {
        progress-percentage: u0,
        last-activity: current-block-height,
        motivation-level: u100,
        excuse-count: u0,
        certificates-earned: u0,
        procrastination-score: u0
      }
    )
    
    (match (map-get? user-profiles { user: tx-sender })
      existing-profile
        (map-set user-profiles
          { user: tx-sender }
          (merge existing-profile {
            total-courses-enrolled: (+ (get total-courses-enrolled existing-profile) u1),
            last-enrollment-date: current-block-height
          })
        )
      (begin
        (map-set user-profiles
          { user: tx-sender }
          {
            total-courses-enrolled: u1,
            total-courses-abandoned: u0,
            total-certificates: u0,
            career-paralysis-index: u0,
            skill-gap-anxiety: u0,
            last-enrollment-date: current-block-height
          }
        )
        (var-set total-users (+ (var-get total-users) u1))
      )
    )
    
    (var-set next-course-id (+ course-id u1))
    (ok course-id)
  )
)

(define-public (update-progress (course-id uint) (new-progress uint) (excuse (string-ascii 256)))
  (let (
    (enrollment-key { user: tx-sender, course-id: course-id })
    (existing-enrollment (unwrap! (map-get? user-enrollments enrollment-key) ERR_COURSE_NOT_FOUND))
    (current-block-height stacks-block-height)
  )
    (asserts! (<= new-progress MAX_PROGRESS) ERR_INVALID_PROGRESS)
    (asserts! (< (get progress-percentage existing-enrollment) MAX_PROGRESS) ERR_COURSE_COMPLETED)
    
    (let (
      (days-inactive (- current-block-height (get last-activity existing-enrollment)))
      (updated-motivation (update-motivation-decay (get motivation-level existing-enrollment) days-inactive))
      (new-procrastination-score (calculate-procrastination-score new-progress days-inactive))
    )
      (map-set user-enrollments
        enrollment-key
        (merge existing-enrollment {
          progress-percentage: new-progress,
          last-activity: current-block-height,
          motivation-level: updated-motivation,
          excuse-count: (+ (get excuse-count existing-enrollment) u1),
          procrastination-score: new-procrastination-score
        })
      )
      
      (if (and 
            (>= new-progress TYPICAL_ABANDONMENT_THRESHOLD) 
            (< updated-motivation u30))
        (begin
          (unwrap-panic (abandon-course course-id))
          (ok new-progress)
        )
        (ok new-progress)
      )
    )
  )
)

(define-public (abandon-course (course-id uint))
  (let (
    (enrollment-key { user: tx-sender, course-id: course-id })
    (existing-enrollment (unwrap! (map-get? user-enrollments enrollment-key) ERR_COURSE_NOT_FOUND))
    (current-block-height stacks-block-height)
    (user-profile (unwrap! (map-get? user-profiles { user: tx-sender }) ERR_NOT_AUTHORIZED))
  )
    (match (map-get? courses { course-id: course-id })
      course-data
        (map-set courses
          { course-id: course-id }
          (merge course-data {
            abandonment-date: (some current-block-height),
            is-active: false
          })
        )
      false
    )
    
    (let (
      (new-abandoned-count (+ (get total-courses-abandoned user-profile) u1))
      (new-paralysis-index (calculate-career-paralysis-index 
                           (get total-courses-enrolled user-profile)
                           new-abandoned-count
                           (get total-certificates user-profile)))
    )
      (map-set user-profiles
        { user: tx-sender }
        (merge user-profile {
          total-courses-abandoned: new-abandoned-count,
          career-paralysis-index: new-paralysis-index
        })
      )
    )
    
    (var-set global-abandonment-rate (+ (var-get global-abandonment-rate) u1))
    (ok true)
  )
)

(define-public (identify-skill-gap (skill (string-ascii 64)) (anxiety-level uint))
  (let (
    (gap-key { user: tx-sender, skill: skill })
    (current-block-height stacks-block-height)
  )
    (map-set skill-gaps
      gap-key
      {
        identified-date: current-block-height,
        anxiety-level: anxiety-level,
        courses-attempted: u0,
        still-missing: true
      }
    )
    
    (match (map-get? user-profiles { user: tx-sender })
      user-profile
        (let (
          (total-gaps u1)
          (new-anxiety (generate-skill-gap-anxiety total-gaps (get total-courses-enrolled user-profile)))
        )
          (map-set user-profiles
            { user: tx-sender }
            (merge user-profile { skill-gap-anxiety: new-anxiety })
          )
        )
      false
    )
    (ok skill)
  )
)

;; Read-only functions
(define-read-only (get-course-info (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-user-enrollment (user principal) (course-id uint))
  (map-get? user-enrollments { user: user, course-id: course-id })
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-certificate-collection (user principal))
  (match (map-get? user-profiles { user: user })
    profile (get total-certificates profile)
    u0
  )
)

(define-read-only (calculate-procrastination-level (user principal))
  (match (map-get? user-profiles { user: user })
    profile 
      (let (
        (paralysis-index (get career-paralysis-index profile))
        (skill-anxiety (get skill-gap-anxiety profile))
        (abandonment-rate (if (> (get total-courses-enrolled profile) u0)
                           (/ (* (get total-courses-abandoned profile) u100) 
                              (get total-courses-enrolled profile))
                           u0))
      )
        (+ paralysis-index (+ skill-anxiety abandonment-rate))
      )
    u0
  )
)

(define-read-only (get-platform-stats)
  {
    total-users: (var-get total-users),
    global-abandonment-rate: (var-get global-abandonment-rate),
    platform-procrastination-score: (var-get platform-procrastination-score)
  }
)
