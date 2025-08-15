;; Basic Firefly Catching Club - Nature Exploration Coordination System
;; Manages club activities, safe catching protocols, and conservation education

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_ACTIVITY (err u404))
(define-constant ERR_ACTIVITY_FULL (err u409))
(define-constant ERR_ALREADY_REGISTERED (err u410))

;; Data structures
(define-map club-activities
  { activity-id: uint }
  {
    title: (string-ascii 100),
    date: uint,
    location: (string-ascii 100),
    max-participants: uint,
    current-participants: uint,
    safety-level: (string-ascii 20),
    educational-focus: (string-ascii 200)
  })

(define-map activity-participants
  { activity-id: uint, participant: principal }
  { registered-at: uint })

(define-map conservation-tips
  { tip-id: uint }
  {
    category: (string-ascii 50),
    content: (string-ascii 500),
    safety-priority: uint
  })

(define-data-var next-activity-id uint u1)
(define-data-var next-tip-id uint u1)

;; Activity management functions
(define-public (schedule-activity (title (string-ascii 100))
                                 (date uint)
                                 (location (string-ascii 100))
                                 (max-participants uint)
                                 (safety-level (string-ascii 20))
                                 (educational-focus (string-ascii 200)))
  (let ((activity-id (var-get next-activity-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set club-activities
      { activity-id: activity-id }
      {
        title: title,
        date: date,
        location: location,
        max-participants: max-participants,
        current-participants: u0,
        safety-level: safety-level,
        educational-focus: educational-focus
      })
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)))

(define-public (register-for-activity (activity-id uint))
  (let ((activity (unwrap! (map-get? club-activities { activity-id: activity-id }) ERR_INVALID_ACTIVITY)))
    (asserts! (is-none (map-get? activity-participants { activity-id: activity-id, participant: tx-sender }))
              ERR_ALREADY_REGISTERED)
    (asserts! (< (get current-participants activity) (get max-participants activity)) ERR_ACTIVITY_FULL)

    (map-set activity-participants
      { activity-id: activity-id, participant: tx-sender }
      { registered-at: u1 })

    (map-set club-activities
      { activity-id: activity-id }
      (merge activity { current-participants: (+ (get current-participants activity) u1) }))
    (ok true)))

(define-public (add-conservation-tip (category (string-ascii 50))
                                    (content (string-ascii 500))
                                    (safety-priority uint))
  (let ((tip-id (var-get next-tip-id)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set conservation-tips
      { tip-id: tip-id }
      {
        category: category,
        content: content,
        safety-priority: safety-priority
      })
    (var-set next-tip-id (+ tip-id u1))
    (ok tip-id)))

;; Read-only functions
(define-read-only (get-activity (activity-id uint))
  (map-get? club-activities { activity-id: activity-id }))

(define-read-only (get-conservation-tip (tip-id uint))
  (map-get? conservation-tips { tip-id: tip-id }))

(define-read-only (is-registered (activity-id uint) (participant principal))
  (is-some (map-get? activity-participants { activity-id: activity-id, participant: participant })))

(define-read-only (get-total-activities)
  (- (var-get next-activity-id) u1))

(define-read-only (get-total-tips)
  (- (var-get next-tip-id) u1))
