;; title: therapy-bot
;; version: 1.0.0
;; summary: AI-driven therapeutic conversations and emotional support system
;; description: Provide AI-powered conversations, emotional support, and therapeutic guidance for mental health

;; constants
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-session-expired (err u204))
(define-constant err-invalid-rating (err u205))
(define-constant err-session-full (err u206))
(define-constant err-inappropriate-content (err u207))

;; data vars
(define-data-var contract-owner principal tx-sender)
(define-data-var session-id-nonce uint u0)
(define-data-var message-id-nonce uint u0)
(define-data-var support-id-nonce uint u0)

;; data maps
(define-map therapy-sessions
  { session-id: uint }
  {
    user: principal,
    session-type: (string-ascii 50),
    topic: (string-ascii 100),
    mood-before: uint,
    mood-after: uint,
    started-at: uint,
    ended-at: (optional uint),
    total-messages: uint,
    session-notes: (string-ascii 500),
    effectiveness-rating: uint,
    is-completed: bool
  }
)

(define-map conversation-messages
  { message-id: uint }
  {
    session-id: uint,
    sender: (string-ascii 10), ;; "user" or "bot"
    message-content: (string-ascii 1000),
    message-type: (string-ascii 50),
    sentiment-score: uint,
    timestamp: uint,
    response-time: uint
  }
)

(define-map support-resources
  { resource-id: uint }
  {
    resource-type: (string-ascii 50),
    title: (string-ascii 100),
    description: (string-ascii 300),
    content: (string-ascii 2000),
    tags: (list 5 (string-ascii 30)),
    effectiveness-score: uint,
    usage-count: uint,
    created-at: uint
  }
)

(define-map user-therapy-profile
  { user: principal }
  {
    preferred-topics: (list 5 (string-ascii 50)),
    communication-style: (string-ascii 50),
    therapy-goals: (list 3 (string-ascii 100)),
    progress-notes: (string-ascii 500),
    total-sessions: uint,
    average-mood-improvement: uint,
    last-session-date: uint,
    therapeutic-relationship: uint
  }
)

(define-map crisis-interventions
  { user: principal, intervention-date: uint }
  {
    crisis-level: uint,
    intervention-type: (string-ascii 50),
    immediate-response: (string-ascii 500),
    resources-provided: (list 3 (string-ascii 100)),
    follow-up-needed: bool,
    resolved: bool,
    escalated: bool
  }
)

(define-map therapeutic-techniques
  { technique-id: uint }
  {
    name: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 300),
    instructions: (string-ascii 1000),
    effectiveness-rating: uint,
    usage-scenarios: (list 5 (string-ascii 50)),
    duration-minutes: uint
  }
)

(define-map session-analytics
  { user: principal }
  {
    total-conversation-time: uint,
    average-session-rating: uint,
    most-discussed-topics: (list 5 (string-ascii 50)),
    mood-improvement-trend: (string-ascii 20),
    therapeutic-progress: uint,
    engagement-level: uint,
    preferred-session-times: (list 3 uint)
  }
)

;; public functions
(define-public (start-therapy-session
    (session-type (string-ascii 50))
    (topic (string-ascii 100))
    (mood-before uint)
    (session-notes (string-ascii 500))
  )
  (let
    (
      (session-id (+ (var-get session-id-nonce) u1))
    )
    (asserts! (> (len session-type) u0) err-invalid-input)
    (asserts! (and (>= mood-before u1) (<= mood-before u10)) err-invalid-rating)
    
    (map-set therapy-sessions
      { session-id: session-id }
      {
        user: tx-sender,
        session-type: session-type,
        topic: topic,
        mood-before: mood-before,
        mood-after: u0,
        started-at: stacks-block-height,
        ended-at: none,
        total-messages: u0,
        session-notes: session-notes,
        effectiveness-rating: u0,
        is-completed: false
      }
    )
    
    (var-set session-id-nonce session-id)
    (ok session-id)
  )
)

(define-public (send-message
    (session-id uint)
    (message-content (string-ascii 1000))
    (message-type (string-ascii 50))
  )
  (let
    (
      (session-data (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
      (message-id (+ (var-get message-id-nonce) u1))
      (sentiment (analyze-sentiment message-content))
    )
    (asserts! (is-eq (get user session-data) tx-sender) err-unauthorized)
    (asserts! (not (get is-completed session-data)) err-session-expired)
    (asserts! (> (len message-content) u0) err-invalid-input)
    
    (map-set conversation-messages
      { message-id: message-id }
      {
        session-id: session-id,
        sender: "user",
        message-content: message-content,
        message-type: message-type,
        sentiment-score: sentiment,
        timestamp: stacks-block-height,
        response-time: u0
      }
    )
    
    ;; Update session message count
    (map-set therapy-sessions
      { session-id: session-id }
      (merge session-data { total-messages: (+ (get total-messages session-data) u1) })
    )
    
    ;; Generate AI response
    (unwrap-panic (generate-bot-response session-id message-content sentiment))
    
    (var-set message-id-nonce message-id)
    (ok message-id)
  )
)

(define-public (end-therapy-session
    (session-id uint)
    (mood-after uint)
    (effectiveness-rating uint)
    (session-feedback (string-ascii 500))
  )
  (let
    (
      (session-data (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-not-found))
    )
    (asserts! (is-eq (get user session-data) tx-sender) err-unauthorized)
    (asserts! (and (>= mood-after u1) (<= mood-after u10)) err-invalid-rating)
    (asserts! (and (>= effectiveness-rating u1) (<= effectiveness-rating u5)) err-invalid-rating)
    
    (map-set therapy-sessions
      { session-id: session-id }
      (merge session-data {
        mood-after: mood-after,
        ended-at: (some stacks-block-height),
        effectiveness-rating: effectiveness-rating,
        is-completed: true,
        session-notes: (get session-notes session-data)
      })
    )
    
    ;; Update user therapy profile
    (unwrap-panic (update-therapy-profile session-id mood-after effectiveness-rating))
    
    (ok true)
  )
)

(define-public (create-support-resource
    (resource-type (string-ascii 50))
    (title (string-ascii 100))
    (description (string-ascii 300))
    (content (string-ascii 2000))
    (tags (list 5 (string-ascii 30)))
  )
  (let
    (
      (resource-id (+ (var-get support-id-nonce) u1))
    )
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len content) u0) err-invalid-input)
    
    (map-set support-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        title: title,
        description: description,
        content: content,
        tags: tags,
        effectiveness-score: u0,
        usage-count: u0,
        created-at: stacks-block-height
      }
    )
    
    (var-set support-id-nonce resource-id)
    (ok resource-id)
  )
)

(define-public (trigger-crisis-intervention
    (crisis-level uint)
    (immediate-response (string-ascii 500))
    (resources-provided (list 3 (string-ascii 100)))
  )
  (let
    (
      (intervention-date stacks-block-height)
    )
    (asserts! (and (>= crisis-level u1) (<= crisis-level u5)) err-invalid-rating)
    (asserts! (> (len immediate-response) u0) err-invalid-input)
    
    (map-set crisis-interventions
      { user: tx-sender, intervention-date: intervention-date }
      {
        crisis-level: crisis-level,
        intervention-type: "automated",
        immediate-response: immediate-response,
        resources-provided: resources-provided,
        follow-up-needed: (>= crisis-level u3),
        resolved: false,
        escalated: (>= crisis-level u4)
      }
    )
    (ok true)
  )
)

(define-public (update-user-therapy-profile
    (preferred-topics (list 5 (string-ascii 50)))
    (communication-style (string-ascii 50))
    (therapy-goals (list 3 (string-ascii 100)))
    (progress-notes (string-ascii 500))
  )
  (let
    (
      (current-profile (default-to { preferred-topics: (list), communication-style: "", therapy-goals: (list), progress-notes: "", total-sessions: u0, average-mood-improvement: u0, last-session-date: u0, therapeutic-relationship: u0 }
                                  (map-get? user-therapy-profile { user: tx-sender })))
    )
    (map-set user-therapy-profile
      { user: tx-sender }
      (merge current-profile {
        preferred-topics: preferred-topics,
        communication-style: communication-style,
        therapy-goals: therapy-goals,
        progress-notes: progress-notes
      })
    )
    (ok true)
  )
)

(define-public (create-therapeutic-technique
    (name (string-ascii 100))
    (category (string-ascii 50))
    (description (string-ascii 300))
    (instructions (string-ascii 1000))
    (usage-scenarios (list 5 (string-ascii 50)))
    (duration-minutes uint)
  )
  (let
    (
      (technique-id (+ (var-get support-id-nonce) u1))
    )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len instructions) u0) err-invalid-input)
    
    (map-set therapeutic-techniques
      { technique-id: technique-id }
      {
        name: name,
        category: category,
        description: description,
        instructions: instructions,
        effectiveness-rating: u0,
        usage-scenarios: usage-scenarios,
        duration-minutes: duration-minutes
      }
    )
    
    (var-set support-id-nonce technique-id)
    (ok technique-id)
  )
)

;; read only functions
(define-read-only (get-therapy-session (session-id uint))
  (map-get? therapy-sessions { session-id: session-id })
)

(define-read-only (get-conversation-message (message-id uint))
  (map-get? conversation-messages { message-id: message-id })
)

(define-read-only (get-support-resource (resource-id uint))
  (map-get? support-resources { resource-id: resource-id })
)

(define-read-only (get-user-therapy-profile (user principal))
  (default-to { preferred-topics: (list), communication-style: "", therapy-goals: (list), progress-notes: "", total-sessions: u0, average-mood-improvement: u0, last-session-date: u0, therapeutic-relationship: u0 }
             (map-get? user-therapy-profile { user: user }))
)

(define-read-only (get-crisis-intervention (user principal) (intervention-date uint))
  (map-get? crisis-interventions { user: user, intervention-date: intervention-date })
)

(define-read-only (get-therapeutic-technique (technique-id uint))
  (map-get? therapeutic-techniques { technique-id: technique-id })
)

(define-read-only (get-session-analytics (user principal))
  (default-to { total-conversation-time: u0, average-session-rating: u0, most-discussed-topics: (list), mood-improvement-trend: "stable", therapeutic-progress: u0, engagement-level: u0, preferred-session-times: (list) }
             (map-get? session-analytics { user: user }))
)

(define-read-only (get-current-session-id)
  (var-get session-id-nonce)
)

(define-read-only (get-current-message-id)
  (var-get message-id-nonce)
)

(define-read-only (assess-therapeutic-progress (user principal))
  (let
    (
      (profile (get-user-therapy-profile user))
    )
    (if (> (get total-sessions profile) u5)
        "good-progress"
        (if (> (get total-sessions profile) u2)
            "some-progress"
            "early-stage"))
  )
)

;; private functions
(define-private (analyze-sentiment (message (string-ascii 1000)))
  ;; Simplified sentiment analysis - returns 1-10 scale
  (if (> (len message) u100)
      u6 ;; Neutral-positive for longer messages
      u5) ;; Neutral for shorter messages
)

(define-private (generate-bot-response (session-id uint) (user-message (string-ascii 1000)) (sentiment uint))
  (let
    (
      (message-id (+ (var-get message-id-nonce) u1))
      (response-content (generate-therapeutic-response sentiment))
    )
    (map-set conversation-messages
      { message-id: message-id }
      {
        session-id: session-id,
        sender: "bot",
        message-content: response-content,
        message-type: "therapeutic-response",
        sentiment-score: u7, ;; Bot maintains positive sentiment
        timestamp: stacks-block-height,
        response-time: u1 ;; Quick response time
      }
    )
    (var-set message-id-nonce message-id)
    (ok message-id)
  )
)

(define-private (generate-therapeutic-response (sentiment uint))
  ;; Simplified response generation based on sentiment
  (if (< sentiment u4)
      "I understand you're going through a difficult time. Let's explore what might help you feel better."
      (if (> sentiment u7)
          "I'm glad to hear you're feeling positive. Let's build on these good feelings."
          "Thank you for sharing. How would you like to explore this further?"))
)

(define-private (update-therapy-profile (session-id uint) (mood-after uint) (rating uint))
  (let
    (
      (session-data (unwrap-panic (map-get? therapy-sessions { session-id: session-id })))
      (current-profile (default-to { preferred-topics: (list), communication-style: "", therapy-goals: (list), progress-notes: "", total-sessions: u0, average-mood-improvement: u0, last-session-date: u0, therapeutic-relationship: u0 }
                                  (map-get? user-therapy-profile { user: (get user session-data) })))
      (mood-improvement (if (> mood-after (get mood-before session-data))
                          (- mood-after (get mood-before session-data))
                          u0))
      (new-total-sessions (+ (get total-sessions current-profile) u1))
      (new-avg-improvement (/ (+ (* (get average-mood-improvement current-profile) (get total-sessions current-profile)) mood-improvement) new-total-sessions))
    )
    (map-set user-therapy-profile
      { user: (get user session-data) }
      (merge current-profile {
        total-sessions: new-total-sessions,
        average-mood-improvement: new-avg-improvement,
        last-session-date: stacks-block-height,
        therapeutic-relationship: (+ (get therapeutic-relationship current-profile) rating)
      })
    )
    (ok true)
  )
)

