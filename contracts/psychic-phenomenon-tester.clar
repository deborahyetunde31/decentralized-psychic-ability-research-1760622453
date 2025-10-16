;; Psychic Phenomenon Tester Contract
;; Test psychic abilities and paranormal phenomena using rigorous scientific methods
;; Manage controlled experiments, track statistical significance, verify psychic claims

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-EXPERIMENT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PARAMETERS (err u102))
(define-constant ERR-EXPERIMENT-CLOSED (err u103))
(define-constant ERR-INSUFFICIENT-TRIALS (err u104))
(define-constant ERR-PARTICIPANT-EXISTS (err u105))
(define-constant ERR-INVALID-RESULT (err u106))

;; Data Variables
(define-data-var experiment-counter uint u0)
(define-data-var total-experiments uint u0)
(define-data-var total-participants uint u0)

;; Data Maps
(define-map experiments
  uint
  {
    researcher: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    phenomenon-type: (string-ascii 50),
    target-participants: uint,
    trials-per-participant: uint,
    created-at: uint,
    status: (string-ascii 20),
    total-trials: uint,
    successful-trials: uint,
    significance-level: uint,
    is-active: bool
  }
)

(define-map experiment-participants
  { experiment-id: uint, participant: principal }
  {
    trials-completed: uint,
    successful-trials: uint,
    accuracy-rate: uint,
    joined-at: uint,
    last-trial-at: uint
  }
)

(define-map trial-results
  { experiment-id: uint, participant: principal, trial-number: uint }
  {
    prediction: (string-ascii 100),
    actual-result: (string-ascii 100),
    success: bool,
    confidence-level: uint,
    timestamp: uint,
    verification-hash: (buff 32)
  }
)

(define-map researcher-stats
  principal
  {
    total-experiments: uint,
    active-experiments: uint,
    total-participants: uint,
    reputation-score: uint,
    verified-phenomena: uint
  }
)

(define-map participant-profiles
  principal
  {
    total-experiments: uint,
    total-trials: uint,
    successful-trials: uint,
    overall-accuracy: uint,
    specialization: (string-ascii 50),
    verified-abilities: (list 10 (string-ascii 30))
  }
)

;; Private Functions

(define-private (calculate-accuracy (successful uint) (total uint))
  (if (> total u0)
    (/ (* successful u10000) total)
    u0
  )
)

(define-private (calculate-significance (successful uint) (total uint))
  (let ((accuracy (calculate-accuracy successful total))
        (expected-accuracy u2500)) ;; 25% baseline for random chance
    (if (> accuracy expected-accuracy)
      (- accuracy expected-accuracy)
      u0
    )
  )
)

(define-private (is-experiment-active (experiment-id uint))
  (match (map-get? experiments experiment-id)
    experiment (get is-active experiment)
    false
  )
)

(define-private (update-researcher-stats (researcher principal) (action (string-ascii 20)))
  (let ((current-stats (default-to 
                       { total-experiments: u0, active-experiments: u0, 
                         total-participants: u0, reputation-score: u0, verified-phenomena: u0 }
                       (map-get? researcher-stats researcher))))
    (if (is-eq action "create")
      (map-set researcher-stats researcher
        (merge current-stats 
          { total-experiments: (+ (get total-experiments current-stats) u1),
            active-experiments: (+ (get active-experiments current-stats) u1) }))
      (if (is-eq action "close")
        (map-set researcher-stats researcher
          (merge current-stats 
            { active-experiments: (- (get active-experiments current-stats) u1) }))
        true
      )
    )
  )
)

;; Public Functions

(define-public (create-experiment 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (phenomenon-type (string-ascii 50))
  (target-participants uint)
  (trials-per-participant uint)
)
  (let ((experiment-id (+ (var-get experiment-counter) u1)))
    (asserts! (> target-participants u0) ERR-INVALID-PARAMETERS)
    (asserts! (> trials-per-participant u0) ERR-INVALID-PARAMETERS)
    
    (map-set experiments experiment-id
      {
        researcher: tx-sender,
        title: title,
        description: description,
        phenomenon-type: phenomenon-type,
        target-participants: target-participants,
        trials-per-participant: trials-per-participant,
        created-at: stacks-block-height,
        status: "active",
        total-trials: u0,
        successful-trials: u0,
        significance-level: u0,
        is-active: true
      }
    )
    
    (var-set experiment-counter experiment-id)
    (var-set total-experiments (+ (var-get total-experiments) u1))
    (update-researcher-stats tx-sender "create")
    
    (ok experiment-id)
  )
)

(define-public (join-experiment (experiment-id uint))
  (let ((experiment (unwrap! (map-get? experiments experiment-id) ERR-EXPERIMENT-NOT-FOUND)))
    (asserts! (get is-active experiment) ERR-EXPERIMENT-CLOSED)
    (asserts! (is-none (map-get? experiment-participants 
                                { experiment-id: experiment-id, participant: tx-sender })) 
              ERR-PARTICIPANT-EXISTS)
    
    (map-set experiment-participants 
      { experiment-id: experiment-id, participant: tx-sender }
      {
        trials-completed: u0,
        successful-trials: u0,
        accuracy-rate: u0,
        joined-at: stacks-block-height,
        last-trial-at: u0
      }
    )
    
    (var-set total-participants (+ (var-get total-participants) u1))
    
    (ok true)
  )
)

(define-public (submit-trial-result
  (experiment-id uint)
  (trial-number uint)
  (prediction (string-ascii 100))
  (actual-result (string-ascii 100))
  (confidence-level uint)
)
  (let (
    (experiment (unwrap! (map-get? experiments experiment-id) ERR-EXPERIMENT-NOT-FOUND))
    (participant-data (unwrap! (map-get? experiment-participants 
                                       { experiment-id: experiment-id, participant: tx-sender })
                               ERR-UNAUTHORIZED))
    (is-success (is-eq prediction actual-result))
    (verification-hash (keccak256 (concat (concat (unwrap-panic (to-consensus-buff? prediction)) 
                                                 (unwrap-panic (to-consensus-buff? actual-result)))
                                         (unwrap-panic (to-consensus-buff? confidence-level)))))
  )
    (asserts! (get is-active experiment) ERR-EXPERIMENT-CLOSED)
    (asserts! (and (>= confidence-level u1) (<= confidence-level u100)) ERR-INVALID-PARAMETERS)
    
    ;; Record trial result
    (map-set trial-results
      { experiment-id: experiment-id, participant: tx-sender, trial-number: trial-number }
      {
        prediction: prediction,
        actual-result: actual-result,
        success: is-success,
        confidence-level: confidence-level,
        timestamp: stacks-block-height,
        verification-hash: verification-hash
      }
    )
    
    ;; Update participant data
    (let ((new-trials-completed (+ (get trials-completed participant-data) u1))
          (new-successful-trials (+ (get successful-trials participant-data) (if is-success u1 u0))))
      
      (map-set experiment-participants 
        { experiment-id: experiment-id, participant: tx-sender }
        (merge participant-data
          {
            trials-completed: new-trials-completed,
            successful-trials: new-successful-trials,
            accuracy-rate: (calculate-accuracy new-successful-trials new-trials-completed),
            last-trial-at: stacks-block-height
          }
        )
      )
    )
    
    ;; Update experiment statistics
    (let ((updated-experiment (merge experiment
                                   {
                                     total-trials: (+ (get total-trials experiment) u1),
                                     successful-trials: (+ (get successful-trials experiment) (if is-success u1 u0))
                                   })))
      (map-set experiments experiment-id
        (merge updated-experiment
          {
            significance-level: (calculate-significance 
                               (get successful-trials updated-experiment)
                               (get total-trials updated-experiment))
          }
        )
      )
    )
    
    (ok is-success)
  )
)

(define-public (close-experiment (experiment-id uint))
  (let ((experiment (unwrap! (map-get? experiments experiment-id) ERR-EXPERIMENT-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get researcher experiment)) ERR-UNAUTHORIZED)
    (asserts! (get is-active experiment) ERR-EXPERIMENT-CLOSED)
    
    (map-set experiments experiment-id
      (merge experiment { is-active: false, status: "completed" })
    )
    
    (update-researcher-stats tx-sender "close")
    
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-experiment (experiment-id uint))
  (map-get? experiments experiment-id)
)

(define-read-only (get-participant-data (experiment-id uint) (participant principal))
  (map-get? experiment-participants { experiment-id: experiment-id, participant: participant })
)

(define-read-only (get-trial-result (experiment-id uint) (participant principal) (trial-number uint))
  (map-get? trial-results { experiment-id: experiment-id, participant: participant, trial-number: trial-number })
)

(define-read-only (get-researcher-stats (researcher principal))
  (map-get? researcher-stats researcher)
)

(define-read-only (get-total-experiments)
  (var-get total-experiments)
)

(define-read-only (get-total-participants)
  (var-get total-participants)
)

(define-read-only (get-experiment-statistics (experiment-id uint))
  (match (map-get? experiments experiment-id)
    experiment
    (let ((total-trials (get total-trials experiment))
          (successful-trials (get successful-trials experiment)))
      (some {
        total-trials: total-trials,
        successful-trials: successful-trials,
        accuracy-rate: (calculate-accuracy successful-trials total-trials),
        significance-level: (get significance-level experiment),
        is-statistically-significant: (> (get significance-level experiment) u1000) ;; 10% above chance
      })
    )
    none
  )
)

