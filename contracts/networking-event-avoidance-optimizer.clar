;; title: networking-event-avoidance-optimizer
;; version: 1.0.0
;; summary: Perfectly times work emergencies to coincide with industry meetups you reluctantly RSVPed to
;; description: An intelligent system for strategic social avoidance and career opportunity deflection

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_EVENT_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_RSVPED (err u202))
(define-constant ERR_INVALID_DATE (err u203))
(define-constant ERR_EMERGENCY_EXISTS (err u204))
(define-constant ERR_NO_EXCUSE_AVAILABLE (err u205))
(define-constant MAX_EVENTS_PER_MONTH u20)
(define-constant COMFORT_ZONE_PROTECTION_LEVEL u85)
(define-constant EMERGENCY_GENERATION_THRESHOLD u48)
(define-constant SOCIAL_ANXIETY_MULTIPLIER u3)
(define-constant MAXIMUM_AVOIDANCE_SCORE u100)

;; Data variables
(define-data-var next-event-id uint u1)
(define-data-var total-events uint u0)
(define-data-var total-emergencies-generated uint u0)
(define-data-var platform-avoidance-rate uint u0)
(define-data-var collective-comfort-zone-preservation uint u95)

;; Data maps
(define-map networking-events
  { event-id: uint }
  {
    title: (string-ascii 256),
    venue: (string-ascii 128),
    event-type: (string-ascii 64),
    date: uint,
    rsvp-deadline: uint,
    networking-potential: uint,
    career-advancement-risk: uint,
    social-anxiety-trigger: uint,
    is-active: bool
  }
)

(define-map user-rsvps
  { user: principal, event-id: uint }
  {
    rsvp-date: uint,
    commitment-level: uint,
    excuse-ready: bool,
    emergency-scheduled: (optional uint),
    attendance-likelihood: uint,
    anxiety-level: uint,
    last-minute-panic: bool
  }
)

(define-map emergency-scenarios
  { emergency-id: uint }
  {
    scenario-type: (string-ascii 128),
    believability-score: uint,
    frequency-used: uint,
    effectiveness-rating: uint,
    cooldown-period: uint,
    is-available: bool
  }
)

(define-map user-avoidance-profiles
  { user: principal }
  {
    total-rsvps: uint,
    total-attendances: uint,
    total-excuses-used: uint,
    comfort-zone-integrity: uint,
    social-anxiety-index: uint,
    career-stagnation-score: uint,
    preferred-excuse-type: (string-ascii 64),
    last-networking-attempt: uint
  }
)

(define-map excuse-catalog
  { excuse-id: uint }
  {
    excuse-text: (string-ascii 512),
    category: (string-ascii 64),
    believability: uint,
    usage-count: uint,
    effectiveness: uint,
    requires-preparation: bool
  }
)

(define-map scheduled-emergencies
  { user: principal, event-id: uint }
  {
    emergency-type: (string-ascii 128),
    scheduled-timing: uint,
    excuse-message: (string-ascii 512),
    preparation-required: bool,
    execution-date: uint,
    success-probability: uint
  }
)

;; Private functions
(define-private (calculate-avoidance-probability (social-anxiety uint) (career-risk uint) (comfort-zone uint))
  (let (
    (anxiety-factor (* social-anxiety SOCIAL_ANXIETY_MULTIPLIER))
    (risk-avoidance (* career-risk u2))
    (comfort-preservation comfort-zone)
  )
    (if (< (+ anxiety-factor (+ risk-avoidance comfort-preservation)) MAXIMUM_AVOIDANCE_SCORE)
      (+ anxiety-factor (+ risk-avoidance comfort-preservation))
      MAXIMUM_AVOIDANCE_SCORE)
  )
)

(define-private (generate-emergency-timing (event-date uint) (user-anxiety uint))
  (let (
    (hours-before-event (if (> user-anxiety u75)
                         u2  ;; High anxiety: emergency 2 hours before
                         (if (> user-anxiety u50)
                           u24  ;; Medium anxiety: day before
                           u168  ;; Low anxiety: week before
                         )
                       ))
  )
    (- event-date hours-before-event)
  )
)

(define-private (select-optimal-excuse (user principal) (event-type (string-ascii 64)))
  (let (
    (user-profile (default-to {
      total-rsvps: u0,
      total-attendances: u0,
      total-excuses-used: u0,
      comfort-zone-integrity: u95,
      social-anxiety-index: u50,
      career-stagnation-score: u0,
      preferred-excuse-type: "work-emergency",
      last-networking-attempt: u0
    } (map-get? user-avoidance-profiles { user: user })))
  )
    (if (is-eq event-type "tech-meetup")
      "sudden-production-incident"
      (if (is-eq event-type "conference")
        "family-emergency"
        "feeling-unwell"
      )
    )
  )
)

(define-private (update-comfort-zone-metrics (user principal) (avoidance-success bool))
  (let (
    (current-profile (default-to {
      total-rsvps: u0,
      total-attendances: u0,
      total-excuses-used: u0,
      comfort-zone-integrity: u95,
      social-anxiety-index: u50,
      career-stagnation-score: u0,
      preferred-excuse-type: "work-emergency",
      last-networking-attempt: u0
    } (map-get? user-avoidance-profiles { user: user })))
  )
    (if avoidance-success
      (merge current-profile {
        comfort-zone-integrity: (if (< (+ (get comfort-zone-integrity current-profile) u5) u100)
                                  (+ (get comfort-zone-integrity current-profile) u5)
                                  u100),
        career-stagnation-score: (+ (get career-stagnation-score current-profile) u10)
      })
      (merge current-profile {
        comfort-zone-integrity: (if (>= (get comfort-zone-integrity current-profile) u10)
                                 (- (get comfort-zone-integrity current-profile) u10)
                                 u0),
        social-anxiety-index: (+ (get social-anxiety-index current-profile) u15)
      })
    )
  )
)

;; Public functions
(define-public (rsvp-networking-event (title (string-ascii 256)) (venue (string-ascii 128)) (event-type (string-ascii 64)) (event-date uint) (networking-potential uint))
  (let (
    (event-id (var-get next-event-id))
    (current-block-height stacks-block-height)
    (career-risk (* networking-potential u2))
    (social-anxiety-trigger (+ networking-potential u25))
  )
    ;; Create event record
    (map-set networking-events
      { event-id: event-id }
      {
        title: title,
        venue: venue,
        event-type: event-type,
        date: event-date,
        rsvp-deadline: (- event-date u168),  ;; 1 week before
        networking-potential: networking-potential,
        career-advancement-risk: career-risk,
        social-anxiety-trigger: social-anxiety-trigger,
        is-active: true
      }
    )
    
    ;; Create RSVP record with immediate anxiety
    (map-set user-rsvps
      { user: tx-sender, event-id: event-id }
      {
        rsvp-date: current-block-height,
        commitment-level: u100,  ;; High initial commitment
        excuse-ready: false,
        emergency-scheduled: none,
        attendance-likelihood: (- u100 (calculate-avoidance-probability social-anxiety-trigger career-risk u85)),
        anxiety-level: social-anxiety-trigger,
        last-minute-panic: false
      }
    )
    
    ;; Update user profile
    (match (map-get? user-avoidance-profiles { user: tx-sender })
      existing-profile
        (map-set user-avoidance-profiles
          { user: tx-sender }
          (merge existing-profile {
            total-rsvps: (+ (get total-rsvps existing-profile) u1),
            last-networking-attempt: current-block-height
          })
        )
      ;; Create new profile
      (map-set user-avoidance-profiles
        { user: tx-sender }
        {
          total-rsvps: u1,
          total-attendances: u0,
          total-excuses-used: u0,
          comfort-zone-integrity: u95,
          social-anxiety-index: social-anxiety-trigger,
          career-stagnation-score: u0,
          preferred-excuse-type: "work-emergency",
          last-networking-attempt: current-block-height
        }
      )
    )
    
    (var-set next-event-id (+ event-id u1))
    (var-set total-events (+ (var-get total-events) u1))
    (ok event-id)
  )
)

(define-public (schedule-strategic-emergency (event-id uint) (emergency-type (string-ascii 128)))
  (let (
    (rsvp-key { user: tx-sender, event-id: event-id })
    (existing-rsvp (unwrap! (map-get? user-rsvps rsvp-key) ERR_EVENT_NOT_FOUND))
    (event-data (unwrap! (map-get? networking-events { event-id: event-id }) ERR_EVENT_NOT_FOUND))
    (current-block-height stacks-block-height)
  )
    ;; Generate optimal emergency timing
    (let (
      (emergency-timing (generate-emergency-timing 
                        (get date event-data) 
                        (get anxiety-level existing-rsvp)))
      (excuse-message (select-optimal-excuse tx-sender (get event-type event-data)))
      (success-probability (calculate-avoidance-probability 
                           (get anxiety-level existing-rsvp)
                           (get career-advancement-risk event-data)
                           (get comfort-zone-integrity 
                            (default-to { comfort-zone-integrity: u85 } 
                                       (map-get? user-avoidance-profiles { user: tx-sender })))))
    )
      ;; Schedule the emergency
      (map-set scheduled-emergencies
        rsvp-key
        {
          emergency-type: emergency-type,
          scheduled-timing: emergency-timing,
          excuse-message: excuse-message,
          preparation-required: (> (get career-advancement-risk event-data) u70),
          execution-date: emergency-timing,
          success-probability: success-probability
        }
      )
      
      ;; Update RSVP with emergency scheduling
      (map-set user-rsvps
        rsvp-key
        (merge existing-rsvp {
          excuse-ready: true,
          emergency-scheduled: (some emergency-timing),
          attendance-likelihood: (if (> success-probability u80) u5 u25),
          last-minute-panic: true
        })
      )
      
      (var-set total-emergencies-generated (+ (var-get total-emergencies-generated) u1))
      (ok emergency-timing)
    )
  )
)

(define-public (execute-emergency (event-id uint))
  (let (
    (rsvp-key { user: tx-sender, event-id: event-id })
    (scheduled-emergency (unwrap! (map-get? scheduled-emergencies rsvp-key) ERR_NO_EXCUSE_AVAILABLE))
    (current-block-height stacks-block-height)
  )
    ;; Verify timing is appropriate
    (asserts! (>= current-block-height (get execution-date scheduled-emergency)) ERR_INVALID_DATE)
    
    ;; Update user avoidance profile with successful avoidance
    (match (map-get? user-avoidance-profiles { user: tx-sender })
      user-profile
        (let (
          (updated-profile (update-comfort-zone-metrics tx-sender true))
        )
          (map-set user-avoidance-profiles
            { user: tx-sender }
            (merge user-profile {
              total-excuses-used: (+ (get total-excuses-used user-profile) u1),
              comfort-zone-integrity: (get comfort-zone-integrity updated-profile),
              career-stagnation-score: (get career-stagnation-score updated-profile)
            })
          )
        )
      false
    )
    
    ;; Update platform metrics
    (let (
      (current-avoidance-rate (var-get platform-avoidance-rate))
      (total-events-count (var-get total-events))
    )
      (var-set platform-avoidance-rate 
        (if (> total-events-count u0)
          (/ (* (var-get total-emergencies-generated) u100) total-events-count)
          u0
        )
      )
    )
    
    (ok (get excuse-message scheduled-emergency))
  )
)

(define-public (update-comfort-zone-settings (protection-level uint) (preferred-excuse-type (string-ascii 64)))
  (let (
    (current-profile (default-to {
      total-rsvps: u0,
      total-attendances: u0,
      total-excuses-used: u0,
      comfort-zone-integrity: u95,
      social-anxiety-index: u50,
      career-stagnation-score: u0,
      preferred-excuse-type: "work-emergency",
      last-networking-attempt: u0
    } (map-get? user-avoidance-profiles { user: tx-sender })))
  )
    (map-set user-avoidance-profiles
      { user: tx-sender }
      (merge current-profile {
        comfort-zone-integrity: (if (< protection-level u100) protection-level u100),
        preferred-excuse-type: preferred-excuse-type
      })
    )
    (ok protection-level)
  )
)

;; Read-only functions
(define-read-only (get-event-info (event-id uint))
  (map-get? networking-events { event-id: event-id })
)

(define-read-only (get-user-rsvp (user principal) (event-id uint))
  (map-get? user-rsvps { user: user, event-id: event-id })
)

(define-read-only (get-avoidance-profile (user principal))
  (map-get? user-avoidance-profiles { user: user })
)

(define-read-only (get-scheduled-emergency (user principal) (event-id uint))
  (map-get? scheduled-emergencies { user: user, event-id: event-id })
)

(define-read-only (calculate-career-stagnation-index (user principal))
  (match (map-get? user-avoidance-profiles { user: user })
    profile
      (let (
        (avoidance-rate (if (> (get total-rsvps profile) u0)
                         (/ (* (get total-excuses-used profile) u100) (get total-rsvps profile))
                         u0))
        (attendance-deficit (* (- (get total-rsvps profile) (get total-attendances profile)) u5))
        (comfort-zone-bonus (get comfort-zone-integrity profile))
      )
        (+ avoidance-rate (+ attendance-deficit comfort-zone-bonus))
      )
    u0
  )
)

(define-read-only (get-platform-avoidance-metrics)
  {
    total-events: (var-get total-events),
    total-emergencies: (var-get total-emergencies-generated),
    platform-avoidance-rate: (var-get platform-avoidance-rate),
    collective-comfort-zone: (var-get collective-comfort-zone-preservation)
  }
)

(define-read-only (predict-excuse-effectiveness (event-type (string-ascii 64)) (user principal))
  (let (
    (user-profile (default-to {
      total-rsvps: u0,
      total-attendances: u0,
      total-excuses-used: u0,
      comfort-zone-integrity: u95,
      social-anxiety-index: u50,
      career-stagnation-score: u0,
      preferred-excuse-type: "work-emergency",
      last-networking-attempt: u0
    } (map-get? user-avoidance-profiles { user: user })))
    (excuse-frequency (get total-excuses-used user-profile))
  )
    (if (> excuse-frequency u10)
      u60  ;; Decreased effectiveness due to overuse
      (if (is-eq event-type "conference")
        u90  ;; High effectiveness for conferences
        u75  ;; Standard effectiveness
      )
    )
  )
)
