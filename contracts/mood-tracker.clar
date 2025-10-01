;; title: mood-tracker
;; version: 1.0.0
;; summary: Mood logging and emotional pattern analysis system
;; description: Track emotions, analyze patterns, and provide mental health insights over time

;; constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-invalid-mood (err u103))
(define-constant err-invalid-rating (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-already-logged-today (err u106))
(define-constant err-insufficient-data (err u107))

;; data vars
(define-data-var contract-owner principal tx-sender)
(define-data-var entry-id-nonce uint u0)
(define-data-var pattern-id-nonce uint u0)

;; data maps
(define-map mood-entries
  { entry-id: uint }
  {
    user: principal,
    mood-rating: uint,
    primary-emotion: (string-ascii 50),
    secondary-emotions: (list 3 (string-ascii 50)),
    stress-level: uint,
    energy-level: uint,
    sleep-quality: uint,
    journal-entry: (string-ascii 1000),
    triggers: (list 5 (string-ascii 100)),
    coping-strategies: (list 3 (string-ascii 100)),
    logged-date: uint,
    weather: (string-ascii 20),
    location-type: (string-ascii 50)
  }
)

(define-map daily-mood-log
  { user: principal, date: uint }
  {
    entry-id: uint,
    mood-average: uint,
    stress-average: uint,
    energy-average: uint,
    dominant-emotion: (string-ascii 50),
    entries-count: uint
  }
)

(define-map mood-patterns
  { pattern-id: uint }
  {
    user: principal,
    pattern-type: (string-ascii 50),
    description: (string-ascii 300),
    frequency: uint,
    confidence-score: uint,
    triggers: (list 5 (string-ascii 100)),
    recommendations: (list 3 (string-ascii 200)),
    detected-at: uint
  }
)

(define-map user-analytics
  { user: principal }
  {
    total-entries: uint,
    average-mood: uint,
    mood-trend: (string-ascii 20),
    most-common-emotion: (string-ascii 50),
    stress-trend: (string-ascii 20),
    current-streak: uint,
    longest-streak: uint,
    last-entry-date: uint
  }
)

(define-map weekly-summaries
  { user: principal, week-start: uint }
  {
    week-average-mood: uint,
    week-average-stress: uint,
    week-average-energy: uint,
    entries-this-week: uint,
    mood-variance: uint,
    dominant-emotions: (list 3 (string-ascii 50)),
    improvement-score: uint
  }
)

(define-map wellness-goals
  { user: principal, goal-type: (string-ascii 50) }
  {
    target-value: uint,
    current-value: uint,
    target-date: uint,
    progress-percentage: uint,
    is-achieved: bool,
    created-at: uint
  }
)

(define-map mood-insights
  { user: principal }
  {
    happiness-factors: (list 5 (string-ascii 100)),
    stress-triggers: (list 5 (string-ascii 100)),
    energy-boosters: (list 3 (string-ascii 100)),
    optimal-conditions: (list 3 (string-ascii 100)),
    warning-signs: (list 3 (string-ascii 100)),
    recommended-activities: (list 5 (string-ascii 100))
  }
)

;; public functions
(define-public (log-mood-entry
    (mood-rating uint)
    (primary-emotion (string-ascii 50))
    (secondary-emotions (list 3 (string-ascii 50)))
    (stress-level uint)
    (energy-level uint)
    (sleep-quality uint)
    (journal-entry (string-ascii 1000))
    (triggers (list 5 (string-ascii 100)))
    (coping-strategies (list 3 (string-ascii 100)))
    (weather (string-ascii 20))
    (location-type (string-ascii 50))
  )
  (let
    (
      (entry-id (+ (var-get entry-id-nonce) u1))
      (current-date stacks-block-height)
      (existing-daily-log (map-get? daily-mood-log { user: tx-sender, date: current-date }))
    )
    (asserts! (and (>= mood-rating u1) (<= mood-rating u10)) err-invalid-mood)
    (asserts! (and (>= stress-level u1) (<= stress-level u10)) err-invalid-rating)
    (asserts! (and (>= energy-level u1) (<= energy-level u10)) err-invalid-rating)
    (asserts! (and (>= sleep-quality u1) (<= sleep-quality u10)) err-invalid-rating)
    (asserts! (> (len primary-emotion) u0) err-invalid-input)
    
    (map-set mood-entries
      { entry-id: entry-id }
      {
        user: tx-sender,
        mood-rating: mood-rating,
        primary-emotion: primary-emotion,
        secondary-emotions: secondary-emotions,
        stress-level: stress-level,
        energy-level: energy-level,
        sleep-quality: sleep-quality,
        journal-entry: journal-entry,
        triggers: triggers,
        coping-strategies: coping-strategies,
        logged-date: current-date,
        weather: weather,
        location-type: location-type
      }
    )
    
    ;; Update daily log
    (if (is-none existing-daily-log)
      (map-set daily-mood-log
        { user: tx-sender, date: current-date }
        {
          entry-id: entry-id,
          mood-average: mood-rating,
          stress-average: stress-level,
          energy-average: energy-level,
          dominant-emotion: primary-emotion,
          entries-count: u1
        }
      )
      (let
        (
          (daily-data (unwrap-panic existing-daily-log))
          (new-count (+ (get entries-count daily-data) u1))
          (new-mood-avg (/ (+ (* (get mood-average daily-data) (get entries-count daily-data)) mood-rating) new-count))
          (new-stress-avg (/ (+ (* (get stress-average daily-data) (get entries-count daily-data)) stress-level) new-count))
          (new-energy-avg (/ (+ (* (get energy-average daily-data) (get entries-count daily-data)) energy-level) new-count))
        )
        (map-set daily-mood-log
          { user: tx-sender, date: current-date }
          {
            entry-id: entry-id,
            mood-average: new-mood-avg,
            stress-average: new-stress-avg,
            energy-average: new-energy-avg,
            dominant-emotion: primary-emotion,
            entries-count: new-count
          }
        )
      )
    )
    
    ;; Update user analytics
    (unwrap-panic (update-user-analytics mood-rating primary-emotion))
    
    (var-set entry-id-nonce entry-id)
    (ok entry-id)
  )
)

(define-public (create-mood-pattern
    (pattern-type (string-ascii 50))
    (description (string-ascii 300))
    (frequency uint)
    (confidence-score uint)
    (triggers (list 5 (string-ascii 100)))
    (recommendations (list 3 (string-ascii 200)))
  )
  (let
    (
      (pattern-id (+ (var-get pattern-id-nonce) u1))
    )
    (asserts! (> (len pattern-type) u0) err-invalid-input)
    (asserts! (<= confidence-score u100) err-invalid-rating)
    
    (map-set mood-patterns
      { pattern-id: pattern-id }
      {
        user: tx-sender,
        pattern-type: pattern-type,
        description: description,
        frequency: frequency,
        confidence-score: confidence-score,
        triggers: triggers,
        recommendations: recommendations,
        detected-at: stacks-block-height
      }
    )
    
    (var-set pattern-id-nonce pattern-id)
    (ok pattern-id)
  )
)

(define-public (set-wellness-goal
    (goal-type (string-ascii 50))
    (target-value uint)
    (target-date uint)
  )
  (begin
    (asserts! (> (len goal-type) u0) err-invalid-input)
    (asserts! (> target-value u0) err-invalid-input)
    (asserts! (> target-date stacks-block-height) err-invalid-input)
    
    (map-set wellness-goals
      { user: tx-sender, goal-type: goal-type }
      {
        target-value: target-value,
        current-value: u0,
        target-date: target-date,
        progress-percentage: u0,
        is-achieved: false,
        created-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (update-wellness-goal-progress
    (goal-type (string-ascii 50))
    (current-value uint)
  )
  (let
    (
      (goal-data (unwrap! (map-get? wellness-goals { user: tx-sender, goal-type: goal-type }) err-not-found))
      (progress-pct (/ (* current-value u100) (get target-value goal-data)))
      (is-achieved (>= current-value (get target-value goal-data)))
    )
    (map-set wellness-goals
      { user: tx-sender, goal-type: goal-type }
      (merge goal-data {
        current-value: current-value,
        progress-percentage: (if (> progress-pct u100) u100 progress-pct),
        is-achieved: is-achieved
      })
    )
    (ok is-achieved)
  )
)

(define-public (generate-weekly-summary (week-start uint))
  (let
    (
      (user-data (default-to { total-entries: u0, average-mood: u5, mood-trend: "stable", most-common-emotion: "", stress-trend: "stable", current-streak: u0, longest-streak: u0, last-entry-date: u0 }
                            (map-get? user-analytics { user: tx-sender })))
    )
    (map-set weekly-summaries
      { user: tx-sender, week-start: week-start }
      {
        week-average-mood: (get average-mood user-data),
        week-average-stress: u5, ;; Simplified
        week-average-energy: u5, ;; Simplified
        entries-this-week: u7, ;; Simplified
        mood-variance: u2,
        dominant-emotions: (list "happy" "calm" "energetic"),
        improvement-score: u75
      }
    )
    (ok true)
  )
)

(define-public (update-mood-insights
    (happiness-factors (list 5 (string-ascii 100)))
    (stress-triggers (list 5 (string-ascii 100)))
    (energy-boosters (list 3 (string-ascii 100)))
    (optimal-conditions (list 3 (string-ascii 100)))
    (warning-signs (list 3 (string-ascii 100)))
    (recommended-activities (list 5 (string-ascii 100)))
  )
  (begin
    (map-set mood-insights
      { user: tx-sender }
      {
        happiness-factors: happiness-factors,
        stress-triggers: stress-triggers,
        energy-boosters: energy-boosters,
        optimal-conditions: optimal-conditions,
        warning-signs: warning-signs,
        recommended-activities: recommended-activities
      }
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-mood-entry (entry-id uint))
  (map-get? mood-entries { entry-id: entry-id })
)

(define-read-only (get-daily-mood-log (user principal) (date uint))
  (map-get? daily-mood-log { user: user, date: date })
)

(define-read-only (get-mood-pattern (pattern-id uint))
  (map-get? mood-patterns { pattern-id: pattern-id })
)

(define-read-only (get-user-analytics (user principal))
  (default-to { total-entries: u0, average-mood: u5, mood-trend: "stable", most-common-emotion: "", stress-trend: "stable", current-streak: u0, longest-streak: u0, last-entry-date: u0 }
             (map-get? user-analytics { user: user }))
)

(define-read-only (get-weekly-summary (user principal) (week-start uint))
  (map-get? weekly-summaries { user: user, week-start: week-start })
)

(define-read-only (get-wellness-goal (user principal) (goal-type (string-ascii 50)))
  (map-get? wellness-goals { user: user, goal-type: goal-type })
)

(define-read-only (get-mood-insights (user principal))
  (default-to { happiness-factors: (list), stress-triggers: (list), energy-boosters: (list), optimal-conditions: (list), warning-signs: (list), recommended-activities: (list) }
             (map-get? mood-insights { user: user }))
)

(define-read-only (get-current-entry-id)
  (var-get entry-id-nonce)
)

(define-read-only (get-current-pattern-id)
  (var-get pattern-id-nonce)
)

(define-read-only (calculate-mood-trend (user principal))
  (let
    (
      (analytics (get-user-analytics user))
    )
    (if (> (get average-mood analytics) u7)
        "positive"
        (if (< (get average-mood analytics) u4)
            "concerning"
            "stable"))
  )
)

;; private functions
(define-private (update-user-analytics (mood-rating uint) (primary-emotion (string-ascii 50)))
  (let
    (
      (current-analytics (default-to { total-entries: u0, average-mood: u5, mood-trend: "stable", most-common-emotion: "", stress-trend: "stable", current-streak: u0, longest-streak: u0, last-entry-date: u0 }
                                    (map-get? user-analytics { user: tx-sender })))
      (new-total (+ (get total-entries current-analytics) u1))
      (new-average (/ (+ (* (get average-mood current-analytics) (get total-entries current-analytics)) mood-rating) new-total))
      (new-streak (+ (get current-streak current-analytics) u1))
      (new-longest (if (> new-streak (get longest-streak current-analytics)) new-streak (get longest-streak current-analytics)))
    )
    (map-set user-analytics
      { user: tx-sender }
      {
        total-entries: new-total,
        average-mood: new-average,
        mood-trend: (calculate-trend new-average (get average-mood current-analytics)),
        most-common-emotion: primary-emotion,
        stress-trend: "stable", ;; Simplified
        current-streak: new-streak,
        longest-streak: new-longest,
        last-entry-date: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-private (calculate-trend (current-avg uint) (previous-avg uint))
  (if (> current-avg (+ previous-avg u1))
      "improving"
      (if (< current-avg (- previous-avg u1))
          "declining"
          "stable"))
)

