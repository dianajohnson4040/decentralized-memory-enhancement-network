;; Memory Training Coordinator Contract
;; Coordinates memory enhancement training programs, manages neural stimulation protocols,
;; tracks cognitive improvements, optimizes brain training techniques, and personalizes memory enhancement strategies.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-program-full (err u105))
(define-constant err-insufficient-balance (err u106))

;; Data Variables
(define-data-var next-program-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var total-participants uint u0)
(define-data-var program-fee uint u1000000) ;; 1 STX in microSTX

;; Data Maps
(define-map training-programs uint {
    name: (string-ascii 100),
    description: (string-ascii 500),
    coordinator: principal,
    max-participants: uint,
    current-participants: uint,
    duration-weeks: uint,
    difficulty-level: uint, ;; 1-10 scale
    neural-stimulation-type: (string-ascii 50),
    reward-tokens: uint,
    is-active: bool,
    created-at: uint
})

(define-map participant-enrollments { program-id: uint, participant: principal } {
    enrolled-at: uint,
    current-week: uint,
    completion-percentage: uint,
    baseline-score: uint,
    current-score: uint,
    improvement-rate: uint,
    last-session: uint,
    is-active: bool
})

(define-map training-sessions uint {
    program-id: uint,
    participant: principal,
    session-type: (string-ascii 50),
    duration-minutes: uint,
    intensity-level: uint,
    cognitive-score-before: uint,
    cognitive-score-after: uint,
    neural-feedback: (string-ascii 200),
    timestamp: uint,
    completed: bool
})

(define-map participant-progress { participant: principal, program-id: uint } {
    total-sessions: uint,
    completed-sessions: uint,
    average-improvement: uint,
    streak-days: uint,
    best-score: uint,
    last-updated: uint,
    achievements: (list 10 (string-ascii 50))
})

(define-map neural-protocols (string-ascii 50) {
    protocol-name: (string-ascii 100),
    stimulation-frequency: uint,
    intensity-range: { min: uint, max: uint },
    duration-minutes: uint,
    safety-rating: uint,
    effectiveness-score: uint,
    approved-by: principal,
    created-at: uint
})

;; Public Functions

;; Create new training program
(define-public (create-training-program 
    (name (string-ascii 100))
    (description (string-ascii 500))
    (max-participants uint)
    (duration-weeks uint)
    (difficulty-level uint)
    (neural-stimulation-type (string-ascii 50))
    (reward-tokens uint))
  (let ((program-id (var-get next-program-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (> difficulty-level u0) (<= difficulty-level u10)) err-invalid-input)
    (asserts! (> max-participants u0) err-invalid-input)
    (asserts! (> duration-weeks u0) err-invalid-input)
    
    (map-set training-programs program-id {
      name: name,
      description: description,
      coordinator: tx-sender,
      max-participants: max-participants,
      current-participants: u0,
      duration-weeks: duration-weeks,
      difficulty-level: difficulty-level,
      neural-stimulation-type: neural-stimulation-type,
      reward-tokens: reward-tokens,
      is-active: true,
      created-at: block-height
    })
    
    (var-set next-program-id (+ program-id u1))
    (ok program-id)))

;; Enroll participant in training program
(define-public (enroll-participant (program-id uint) (baseline-score uint))
  (let ((program (unwrap! (map-get? training-programs program-id) err-not-found))
        (enrollment-key { program-id: program-id, participant: tx-sender }))
    
    (asserts! (get is-active program) err-invalid-input)
    (asserts! (< (get current-participants program) (get max-participants program)) err-program-full)
    (asserts! (is-none (map-get? participant-enrollments enrollment-key)) err-already-exists)
    (asserts! (>= (stx-get-balance tx-sender) (var-get program-fee)) err-insufficient-balance)
    
    ;; Transfer fee to contract
    (try! (stx-transfer? (var-get program-fee) tx-sender (as-contract tx-sender)))
    
    ;; Create enrollment record
    (map-set participant-enrollments enrollment-key {
      enrolled-at: block-height,
      current-week: u0,
      completion-percentage: u0,
      baseline-score: baseline-score,
      current-score: baseline-score,
      improvement-rate: u0,
      last-session: u0,
      is-active: true
    })
    
    ;; Initialize progress tracking
    (map-set participant-progress { participant: tx-sender, program-id: program-id } {
      total-sessions: u0,
      completed-sessions: u0,
      average-improvement: u0,
      streak-days: u0,
      best-score: baseline-score,
      last-updated: block-height,
      achievements: (list)
    })
    
    ;; Update program participant count
    (map-set training-programs program-id 
      (merge program { current-participants: (+ (get current-participants program) u1) }))
    
    ;; Update total participants
    (var-set total-participants (+ (var-get total-participants) u1))
    
    (ok true)))

;; Record training session
(define-public (record-training-session 
    (program-id uint)
    (session-type (string-ascii 50))
    (duration-minutes uint)
    (intensity-level uint)
    (cognitive-score-before uint)
    (cognitive-score-after uint)
    (neural-feedback (string-ascii 200)))
  (let ((session-id (var-get next-session-id))
        (enrollment-key { program-id: program-id, participant: tx-sender })
        (enrollment (unwrap! (map-get? participant-enrollments enrollment-key) err-not-found))
        (progress-key { participant: tx-sender, program-id: program-id })
        (progress (unwrap! (map-get? participant-progress progress-key) err-not-found))
        (improvement (if (> cognitive-score-after cognitive-score-before)
                        (- cognitive-score-after cognitive-score-before)
                        u0)))
    
    (asserts! (get is-active enrollment) err-unauthorized)
    (asserts! (and (> intensity-level u0) (<= intensity-level u10)) err-invalid-input)
    
    ;; Record the session
    (map-set training-sessions session-id {
      program-id: program-id,
      participant: tx-sender,
      session-type: session-type,
      duration-minutes: duration-minutes,
      intensity-level: intensity-level,
      cognitive-score-before: cognitive-score-before,
      cognitive-score-after: cognitive-score-after,
      neural-feedback: neural-feedback,
      timestamp: block-height,
      completed: true
    })
    
    ;; Update enrollment progress
    (map-set participant-enrollments enrollment-key
      (merge enrollment {
        current-score: cognitive-score-after,
        improvement-rate: improvement,
        last-session: session-id
      }))
    
    ;; Update detailed progress
    (map-set participant-progress progress-key
      (merge progress {
        total-sessions: (+ (get total-sessions progress) u1),
        completed-sessions: (+ (get completed-sessions progress) u1),
        best-score: (if (> cognitive-score-after (get best-score progress))
                       cognitive-score-after
                       (get best-score progress)),
        last-updated: block-height
      }))
    
    (var-set next-session-id (+ session-id u1))
    (ok session-id)))

;; Add neural stimulation protocol
(define-public (add-neural-protocol
    (protocol-id (string-ascii 50))
    (protocol-name (string-ascii 100))
    (stimulation-frequency uint)
    (intensity-min uint)
    (intensity-max uint)
    (duration-minutes uint)
    (safety-rating uint)
    (effectiveness-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? neural-protocols protocol-id)) err-already-exists)
    (asserts! (and (> safety-rating u0) (<= safety-rating u10)) err-invalid-input)
    (asserts! (and (> effectiveness-score u0) (<= effectiveness-score u10)) err-invalid-input)
    
    (map-set neural-protocols protocol-id {
      protocol-name: protocol-name,
      stimulation-frequency: stimulation-frequency,
      intensity-range: { min: intensity-min, max: intensity-max },
      duration-minutes: duration-minutes,
      safety-rating: safety-rating,
      effectiveness-score: effectiveness-score,
      approved-by: tx-sender,
      created-at: block-height
    })
    
    (ok true)))

;; Update program fee
(define-public (update-program-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set program-fee new-fee)
    (ok true)))

;; Withdraw contract balance
(define-public (withdraw-balance (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (ok true)))

;; Read-only Functions

(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs program-id))

(define-read-only (get-participant-enrollment (program-id uint) (participant principal))
  (map-get? participant-enrollments { program-id: program-id, participant: participant }))

(define-read-only (get-training-session (session-id uint))
  (map-get? training-sessions session-id))

(define-read-only (get-participant-progress (participant principal) (program-id uint))
  (map-get? participant-progress { participant: participant, program-id: program-id }))

(define-read-only (get-neural-protocol (protocol-id (string-ascii 50)))
  (map-get? neural-protocols protocol-id))

(define-read-only (get-next-program-id)
  (var-get next-program-id))

(define-read-only (get-total-participants)
  (var-get total-participants))

(define-read-only (get-program-fee)
  (var-get program-fee))

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender)))


;; title: memory-training-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

