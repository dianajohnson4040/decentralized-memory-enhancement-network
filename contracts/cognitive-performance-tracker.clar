;; Cognitive Performance Tracker Contract
;; Tracks cognitive performance improvements and memory capacity gains, measures training effectiveness,
;; calculates enhancement ROI, monitors brain health metrics, and rewards successful memory enhancement.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-invalid-input (err u204))
(define-constant err-insufficient-improvement (err u205))
(define-constant err-reward-claimed (err u206))

;; Reward constants
(define-constant base-reward u500000) ;; 0.5 STX in microSTX
(define-constant milestone-multiplier u2)
(define-constant excellence-bonus u1000000) ;; 1 STX bonus for exceptional performance

;; Data Variables
(define-data-var next-assessment-id uint u1)
(define-data-var total-assessments uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var performance-threshold uint u20) ;; 20% improvement threshold for rewards

;; Data Maps
(define-map cognitive-assessments uint {
    participant: principal,
    assessment-type: (string-ascii 50),
    memory-capacity-score: uint,
    recall-accuracy: uint,
    processing-speed: uint,
    working-memory-score: uint,
    attention-span: uint,
    learning-rate: uint,
    brain-health-index: uint,
    assessment-date: uint,
    assessor: principal,
    validated: bool
})

(define-map participant-metrics { participant: principal } {
    baseline-memory-capacity: uint,
    current-memory-capacity: uint,
    peak-memory-capacity: uint,
    total-improvement: uint,
    improvement-rate: uint,
    assessment-count: uint,
    last-assessment-date: uint,
    streak-weeks: uint,
    roi-percentage: uint,
    total-training-cost: uint
})

(define-map performance-milestones { participant: principal, milestone-type: (string-ascii 50) } {
    milestone-name: (string-ascii 100),
    target-improvement: uint,
    current-progress: uint,
    reward-amount: uint,
    achieved: bool,
    achieved-date: uint,
    reward-claimed: bool
})

(define-map brain-health-metrics { participant: principal, date: uint } {
    stress-level: uint, ;; 1-10 scale
    sleep-quality: uint, ;; 1-10 scale
    focus-duration: uint, ;; minutes
    mental-fatigue: uint, ;; 1-10 scale
    neuroplasticity-index: uint,
    cognitive-load: uint,
    recovery-rate: uint,
    overall-wellness: uint
})

(define-map training-effectiveness { training-type: (string-ascii 50) } {
    total-participants: uint,
    average-improvement: uint,
    success-rate: uint,
    effectiveness-score: uint,
    cost-benefit-ratio: uint,
    recommended: bool,
    last-updated: uint
})

(define-map achievement-rewards { participant: principal } {
    total-earned: uint,
    total-claimed: uint,
    pending-rewards: uint,
    bonus-multiplier: uint,
    achievement-level: uint,
    last-reward-date: uint,
    reward-streak: uint
})

;; Public Functions

;; Record cognitive assessment
(define-public (record-assessment
    (participant principal)
    (assessment-type (string-ascii 50))
    (memory-capacity-score uint)
    (recall-accuracy uint)
    (processing-speed uint)
    (working-memory-score uint)
    (attention-span uint)
    (learning-rate uint)
    (brain-health-index uint))
  (let ((assessment-id (var-get next-assessment-id))
        (participant-key { participant: participant }))
    (begin
      ;; Validate input ranges (scores should be 0-100)
      (asserts! (<= memory-capacity-score u100) err-invalid-input)
      (asserts! (<= recall-accuracy u100) err-invalid-input)
      (asserts! (<= processing-speed u100) err-invalid-input)
      (asserts! (<= working-memory-score u100) err-invalid-input)
      (asserts! (<= brain-health-index u100) err-invalid-input)
      
      ;; Record the assessment
      (map-set cognitive-assessments assessment-id {
        participant: participant,
        assessment-type: assessment-type,
        memory-capacity-score: memory-capacity-score,
        recall-accuracy: recall-accuracy,
        processing-speed: processing-speed,
        working-memory-score: working-memory-score,
        attention-span: attention-span,
        learning-rate: learning-rate,
        brain-health-index: brain-health-index,
        assessment-date: block-height,
        assessor: tx-sender,
        validated: true
      })
      
      ;; Initialize participant metrics if first assessment
      (if (is-none (map-get? participant-metrics participant-key))
        (map-set participant-metrics participant-key {
          baseline-memory-capacity: memory-capacity-score,
          current-memory-capacity: memory-capacity-score,
          peak-memory-capacity: memory-capacity-score,
          total-improvement: u0,
          improvement-rate: u0,
          assessment-count: u1,
          last-assessment-date: block-height,
          streak-weeks: u0,
          roi-percentage: u0,
          total-training-cost: u0
        })
        ;; Update existing metrics
        (let ((existing-metrics (unwrap-panic (map-get? participant-metrics participant-key)))
              (improvement (if (> memory-capacity-score (get current-memory-capacity existing-metrics))
                              (- memory-capacity-score (get current-memory-capacity existing-metrics))
                              u0))
              (new-count (+ (get assessment-count existing-metrics) u1)))
          (map-set participant-metrics participant-key
            (merge existing-metrics {
              current-memory-capacity: memory-capacity-score,
              peak-memory-capacity: (if (> memory-capacity-score (get peak-memory-capacity existing-metrics))
                                      memory-capacity-score
                                      (get peak-memory-capacity existing-metrics)),
              total-improvement: (+ (get total-improvement existing-metrics) improvement),
              improvement-rate: (if (> new-count u0)
                                  (/ (+ (get total-improvement existing-metrics) improvement) new-count)
                                  u0),
              assessment-count: new-count,
              last-assessment-date: block-height
            })))
      )
      
      ;; Update global stats
      (var-set next-assessment-id (+ assessment-id u1))
      (var-set total-assessments (+ (var-get total-assessments) u1))
      
      (ok assessment-id))))

;; Record brain health metrics
(define-public (record-brain-health
    (participant principal)
    (stress-level uint)
    (sleep-quality uint)
    (focus-duration uint)
    (mental-fatigue uint)
    (neuroplasticity-index uint)
    (cognitive-load uint)
    (recovery-rate uint))
  (let ((health-key { participant: participant, date: block-height })
        (overall-wellness (/ (+ sleep-quality (- u10 stress-level) (- u10 mental-fatigue) 
                               neuroplasticity-index recovery-rate) u5)))
    
    ;; Validate input ranges
    (asserts! (and (<= stress-level u10) (> stress-level u0)) err-invalid-input)
    (asserts! (and (<= sleep-quality u10) (> sleep-quality u0)) err-invalid-input)
    (asserts! (and (<= mental-fatigue u10) (> mental-fatigue u0)) err-invalid-input)
    
    (map-set brain-health-metrics health-key {
      stress-level: stress-level,
      sleep-quality: sleep-quality,
      focus-duration: focus-duration,
      mental-fatigue: mental-fatigue,
      neuroplasticity-index: neuroplasticity-index,
      cognitive-load: cognitive-load,
      recovery-rate: recovery-rate,
      overall-wellness: overall-wellness
    })
    
    (ok true)))

;; Calculate and distribute performance rewards
(define-public (calculate-performance-reward (participant principal))
  (let ((metrics (unwrap! (map-get? participant-metrics { participant: participant }) err-not-found))
        (baseline (get baseline-memory-capacity metrics))
        (current (get current-memory-capacity metrics))
        (improvement-pct (if (> baseline u0)
                            (/ (* (- current baseline) u100) baseline)
                            u0))
        (rewards-key { participant: participant })
        (current-rewards (default-to { total-earned: u0, total-claimed: u0, pending-rewards: u0,
                                      bonus-multiplier: u1, achievement-level: u1,
                                      last-reward-date: u0, reward-streak: u0 }
                                    (map-get? achievement-rewards rewards-key))))
    
    ;; Check if improvement meets threshold
    (asserts! (>= improvement-pct (var-get performance-threshold)) err-insufficient-improvement)
    
    ;; Calculate reward amount based on improvement
    (let ((base-amount base-reward)
          (improvement-bonus (/ (* base-amount improvement-pct) u100))
          (streak-bonus (if (> (get reward-streak current-rewards) u5)
                          (* base-amount (get bonus-multiplier current-rewards))
                          u0))
          (total-reward (+ base-amount improvement-bonus streak-bonus)))
      
      ;; Update rewards record
      (map-set achievement-rewards rewards-key
        (merge current-rewards {
          total-earned: (+ (get total-earned current-rewards) total-reward),
          pending-rewards: (+ (get pending-rewards current-rewards) total-reward),
          reward-streak: (+ (get reward-streak current-rewards) u1),
          last-reward-date: block-height
        }))
      
      ;; Update global rewards distributed
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) total-reward))
      
      (ok total-reward))))

;; Claim pending rewards
(define-public (claim-rewards)
  (let ((rewards-key { participant: tx-sender })
        (rewards (unwrap! (map-get? achievement-rewards rewards-key) err-not-found))
        (pending-amount (get pending-rewards rewards)))
    
    (asserts! (> pending-amount u0) err-reward-claimed)
    
    ;; Transfer rewards to participant
    (try! (as-contract (stx-transfer? pending-amount tx-sender tx-sender)))
    
    ;; Update rewards record
    (map-set achievement-rewards rewards-key
      (merge rewards {
        total-claimed: (+ (get total-claimed rewards) pending-amount),
        pending-rewards: u0
      }))
    
    (ok pending-amount)))

;; Set performance milestone
(define-public (set-milestone
    (participant principal)
    (milestone-type (string-ascii 50))
    (milestone-name (string-ascii 100))
    (target-improvement uint)
    (reward-amount uint))
  (let ((milestone-key { participant: participant, milestone-type: milestone-type }))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> target-improvement u0) err-invalid-input)
    
    (map-set performance-milestones milestone-key {
      milestone-name: milestone-name,
      target-improvement: target-improvement,
      current-progress: u0,
      reward-amount: reward-amount,
      achieved: false,
      achieved-date: u0,
      reward-claimed: false
    })
    
    (ok true)))

;; Update training effectiveness data
(define-public (update-training-effectiveness
    (training-type (string-ascii 50))
    (total-participants uint)
    (average-improvement uint)
    (success-rate uint)
    (cost-benefit-ratio uint))
  (let ((effectiveness-score (/ (+ average-improvement success-rate cost-benefit-ratio) u3))
        (recommended (> effectiveness-score u70)))
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set training-effectiveness { training-type: training-type } {
      total-participants: total-participants,
      average-improvement: average-improvement,
      success-rate: success-rate,
      effectiveness-score: effectiveness-score,
      cost-benefit-ratio: cost-benefit-ratio,
      recommended: recommended,
      last-updated: block-height
    })
    
    (ok true)))

;; Update performance threshold
(define-public (update-performance-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (> new-threshold u0) (<= new-threshold u100)) err-invalid-input)
    (var-set performance-threshold new-threshold)
    (ok true)))

;; Read-only Functions

(define-read-only (get-cognitive-assessment (assessment-id uint))
  (map-get? cognitive-assessments assessment-id))

(define-read-only (get-participant-metrics (participant principal))
  (map-get? participant-metrics { participant: participant }))

(define-read-only (get-brain-health-metrics (participant principal) (date uint))
  (map-get? brain-health-metrics { participant: participant, date: date }))

(define-read-only (get-milestone (participant principal) (milestone-type (string-ascii 50)))
  (map-get? performance-milestones { participant: participant, milestone-type: milestone-type }))

(define-read-only (get-training-effectiveness (training-type (string-ascii 50)))
  (map-get? training-effectiveness { training-type: training-type }))

(define-read-only (get-achievement-rewards (participant principal))
  (map-get? achievement-rewards { participant: participant }))

(define-read-only (get-total-assessments)
  (var-get total-assessments))

(define-read-only (get-total-rewards-distributed)
  (var-get total-rewards-distributed))

(define-read-only (get-performance-threshold)
  (var-get performance-threshold))

(define-read-only (calculate-roi (participant principal) (training-cost uint))
  (match (map-get? participant-metrics { participant: participant })
    metrics (let ((improvement (get total-improvement metrics))
                  (roi-pct (if (> training-cost u0)
                             (/ (* improvement u100) training-cost)
                             u0)))
              (some roi-pct))
    none))


;; title: cognitive-performance-tracker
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

