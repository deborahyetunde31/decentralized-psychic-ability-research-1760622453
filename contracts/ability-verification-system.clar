;; Ability Verification System Contract
;; Verify psychic abilities and supernatural phenomena, calculate statistical probabilities
;; Manage double-blind testing, track phenomenon consistency, and ensure scientific validity

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-VERIFICATION-NOT-FOUND (err u201))
(define-constant ERR-INVALID-PARAMETERS (err u202))
(define-constant ERR-VERIFICATION-CLOSED (err u203))
(define-constant ERR-INSUFFICIENT-DATA (err u204))
(define-constant ERR-VERIFIER-EXISTS (err u205))
(define-constant ERR-INVALID-SCORE (err u206))
(define-constant MIN-VERIFIERS u3)
(define-constant MAX-VERIFIERS u10)
(define-constant MIN-TRIALS-FOR-VERIFICATION u20)
(define-constant SIGNIFICANCE-THRESHOLD u9500) ;; 95% confidence level

;; Data Variables
(define-data-var verification-counter uint u0)
(define-data-var total-verifications uint u0)
(define-data-var verified-abilities uint u0)

;; Data Maps
(define-map ability-verifications
  uint
  {
    subject: principal,
    ability-type: (string-ascii 50),
    description: (string-ascii 300),
    created-at: uint,
    status: (string-ascii 20),
    total-trials: uint,
    successful-trials: uint,
    confidence-level: uint,
    statistical-significance: uint,
    is-verified: bool,
    verification-score: uint,
    double-blind-tested: bool
  }
)

(define-map verification-sessions
  { verification-id: uint, session-number: uint }
  {
    start-time: uint,
    end-time: uint,
    trials-conducted: uint,
    success-count: uint,
    conditions: (string-ascii 200),
    environmental-factors: (string-ascii 150),
    session-integrity: uint
  }
)

(define-map verifier-panel
  { verification-id: uint, verifier: principal }
  {
    expertise-area: (string-ascii 50),
    reputation-score: uint,
    assigned-at: uint,
    verification-complete: bool,
    consistency-rating: uint,
    statistical-assessment: uint
  }
)

(define-map probability-calculations
  { verification-id: uint, calculation-type: (string-ascii 30) }
  {
    base-probability: uint,
    observed-probability: uint,
    statistical-deviation: uint,
    p-value: uint,
    confidence-interval-low: uint,
    confidence-interval-high: uint,
    chi-square-value: uint
  }
)

(define-map consistency-tracking
  { subject: principal, ability-type: (string-ascii 50) }
  {
    total-sessions: uint,
    consistent-sessions: uint,
    consistency-percentage: uint,
    performance-variance: uint,
    peak-performance: uint,
    average-performance: uint,
    reliability-index: uint
  }
)

(define-map scientific-validation
  uint
  {
    peer-review-count: uint,
    methodology-score: uint,
    replication-count: uint,
    independent-verification: bool,
    publication-ready: bool,
    academic-endorsements: uint,
    criticism-count: uint
  }
)

;; Private Functions

(define-private (calculate-statistical-significance (observed uint) (expected uint) (total-trials uint))
  (if (> total-trials MIN-TRIALS-FOR-VERIFICATION)
    (let ((deviation (if (> observed expected) (- observed expected) (- expected observed)))
          (variance (/ (* expected (- u10000 expected)) total-trials)))
      (if (> variance u0)
        (/ (* deviation deviation u10000) variance)
        u0
      )
    )
    u0
  )
)

(define-private (calculate-p-value (chi-square uint) (degrees-freedom uint))
  ;; Simplified p-value calculation - in real implementation would use more complex statistical functions
  (if (> chi-square u3841) ;; Chi-square critical value for p < 0.05
    (if (> chi-square u6635) ;; p < 0.01
      (if (> chi-square u10828) ;; p < 0.001
        u9990 ;; p < 0.001
        u9900 ;; p < 0.01
      )
      u9500 ;; p < 0.05
    )
    (- u5000 (/ chi-square u100)) ;; Linear approximation for higher p-values
  )
)

(define-private (calculate-consistency (current-sessions uint) (consistent-sessions uint))
  (if (> current-sessions u0)
    (/ (* consistent-sessions u10000) current-sessions)
    u0
  )
)

(define-private (update-consistency-tracking (subject principal) (ability-type (string-ascii 50)) (session-success bool))
  (let ((current-tracking (default-to 
                         { total-sessions: u0, consistent-sessions: u0, consistency-percentage: u0,
                           performance-variance: u0, peak-performance: u0, average-performance: u0, reliability-index: u0 }
                         (map-get? consistency-tracking { subject: subject, ability-type: ability-type }))))
    (let ((new-total-sessions (+ (get total-sessions current-tracking) u1))
          (new-consistent-sessions (+ (get consistent-sessions current-tracking) (if session-success u1 u0))))
      
      (map-set consistency-tracking { subject: subject, ability-type: ability-type }
        (merge current-tracking
          {
            total-sessions: new-total-sessions,
            consistent-sessions: new-consistent-sessions,
            consistency-percentage: (calculate-consistency new-total-sessions new-consistent-sessions)
          }
        )
      )
    )
  )
)

;; Public Functions

(define-public (initiate-ability-verification
  (subject principal)
  (ability-type (string-ascii 50))
  (description (string-ascii 300))
  (double-blind-required bool)
)
  (let ((verification-id (+ (var-get verification-counter) u1)))
    (asserts! (> (len ability-type) u0) ERR-INVALID-PARAMETERS)
    (asserts! (> (len description) u0) ERR-INVALID-PARAMETERS)
    
    (map-set ability-verifications verification-id
      {
        subject: subject,
        ability-type: ability-type,
        description: description,
        created-at: stacks-block-height,
        status: "initiated",
        total-trials: u0,
        successful-trials: u0,
        confidence-level: u0,
        statistical-significance: u0,
        is-verified: false,
        verification-score: u0,
        double-blind-tested: double-blind-required
      }
    )
    
    (var-set verification-counter verification-id)
    (var-set total-verifications (+ (var-get total-verifications) u1))
    
    (ok verification-id)
  )
)

(define-public (assign-verifier
  (verification-id uint)
  (verifier principal)
  (expertise-area (string-ascii 50))
  (reputation-score uint)
)
  (let ((verification (unwrap! (map-get? ability-verifications verification-id) ERR-VERIFICATION-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get subject verification)) ERR-UNAUTHORIZED)
    (asserts! (and (>= reputation-score u1) (<= reputation-score u100)) ERR-INVALID-PARAMETERS)
    (asserts! (is-none (map-get? verifier-panel { verification-id: verification-id, verifier: verifier })) 
              ERR-VERIFIER-EXISTS)
    
    (map-set verifier-panel { verification-id: verification-id, verifier: verifier }
      {
        expertise-area: expertise-area,
        reputation-score: reputation-score,
        assigned-at: stacks-block-height,
        verification-complete: false,
        consistency-rating: u0,
        statistical-assessment: u0
      }
    )
    
    (ok true)
  )
)

(define-public (record-verification-session
  (verification-id uint)
  (session-number uint)
  (trials-conducted uint)
  (success-count uint)
  (conditions (string-ascii 200))
  (environmental-factors (string-ascii 150))
)
  (let ((verification (unwrap! (map-get? ability-verifications verification-id) ERR-VERIFICATION-NOT-FOUND)))
    (asserts! (> trials-conducted u0) ERR-INVALID-PARAMETERS)
    (asserts! (<= success-count trials-conducted) ERR-INVALID-PARAMETERS)
    
    (map-set verification-sessions { verification-id: verification-id, session-number: session-number }
      {
        start-time: stacks-block-height,
        end-time: (+ stacks-block-height u1),
        trials-conducted: trials-conducted,
        success-count: success-count,
        conditions: conditions,
        environmental-factors: environmental-factors,
        session-integrity: u100 ;; Default high integrity
      }
    )
    
    ;; Update main verification record
    (let ((updated-verification (merge verification
                               {
                                 total-trials: (+ (get total-trials verification) trials-conducted),
                                 successful-trials: (+ (get successful-trials verification) success-count),
                                 status: "in-progress"
                               })))
      (map-set ability-verifications verification-id updated-verification)
    )
    
    ;; Update consistency tracking
    (let ((session-success-rate (/ (* success-count u100) trials-conducted)))
      (update-consistency-tracking (get subject verification) (get ability-type verification) 
                                 (> session-success-rate u25)) ;; Above chance performance
    )
    
    (ok true)
  )
)

(define-public (calculate-verification-probability
  (verification-id uint)
  (calculation-type (string-ascii 30))
  (base-probability uint)
)
  (let ((verification (unwrap! (map-get? ability-verifications verification-id) ERR-VERIFICATION-NOT-FOUND)))
    (asserts! (> (get total-trials verification) u0) ERR-INSUFFICIENT-DATA)
    
    (let ((observed-probability (/ (* (get successful-trials verification) u10000) (get total-trials verification)))
          (chi-square (calculate-statistical-significance 
                      (get successful-trials verification)
                      (/ (* base-probability (get total-trials verification)) u10000)
                      (get total-trials verification)))
          (p-value (calculate-p-value chi-square u1)))
      
      (map-set probability-calculations { verification-id: verification-id, calculation-type: calculation-type }
        {
          base-probability: base-probability,
          observed-probability: observed-probability,
          statistical-deviation: (if (> observed-probability base-probability) 
                                   (- observed-probability base-probability)
                                   (- base-probability observed-probability)),
          p-value: p-value,
          confidence-interval-low: (if (> observed-probability u200) (- observed-probability u200) u0),
          confidence-interval-high: (+ observed-probability u200),
          chi-square-value: chi-square
        }
      )
      
      (ok p-value)
    )
  )
)

(define-public (finalize-verification (verification-id uint))
  (let ((verification (unwrap! (map-get? ability-verifications verification-id) ERR-VERIFICATION-NOT-FOUND)))
    (asserts! (>= (get total-trials verification) MIN-TRIALS-FOR-VERIFICATION) ERR-INSUFFICIENT-DATA)
    
    (let ((final-confidence (/ (* (get successful-trials verification) u10000) (get total-trials verification)))
          (is-significant (> final-confidence SIGNIFICANCE-THRESHOLD))
          (verification-score (if is-significant 
                               (+ u7000 (/ (- final-confidence SIGNIFICANCE-THRESHOLD) u100))
                               (/ final-confidence u2))))
      
      (map-set ability-verifications verification-id
        (merge verification
          {
            status: (if is-significant "verified" "unverified"),
            confidence-level: final-confidence,
            is-verified: is-significant,
            verification-score: verification-score,
            statistical-significance: (calculate-statistical-significance 
                                     (get successful-trials verification)
                                     (/ (get total-trials verification) u4)
                                     (get total-trials verification))
          }
        )
      )
      
      ;; Update scientific validation record
      (map-set scientific-validation verification-id
        {
          peer-review-count: u0,
          methodology-score: u85, ;; Default methodology score
          replication-count: u0,
          independent-verification: false,
          publication-ready: is-significant,
          academic-endorsements: u0,
          criticism-count: u0
        }
      )
      
      (if is-significant
        (var-set verified-abilities (+ (var-get verified-abilities) u1))
        true
      )
      
      (ok is-significant)
    )
  )
)

;; Read-only Functions

(define-read-only (get-ability-verification (verification-id uint))
  (map-get? ability-verifications verification-id)
)

(define-read-only (get-verification-session (verification-id uint) (session-number uint))
  (map-get? verification-sessions { verification-id: verification-id, session-number: session-number })
)

(define-read-only (get-verifier-data (verification-id uint) (verifier principal))
  (map-get? verifier-panel { verification-id: verification-id, verifier: verifier })
)

(define-read-only (get-probability-calculation (verification-id uint) (calculation-type (string-ascii 30)))
  (map-get? probability-calculations { verification-id: verification-id, calculation-type: calculation-type })
)

(define-read-only (get-consistency-data (subject principal) (ability-type (string-ascii 50)))
  (map-get? consistency-tracking { subject: subject, ability-type: ability-type })
)

(define-read-only (get-scientific-validation (verification-id uint))
  (map-get? scientific-validation verification-id)
)

(define-read-only (get-verification-statistics)
  {
    total-verifications: (var-get total-verifications),
    verified-abilities: (var-get verified-abilities),
    verification-success-rate: (if (> (var-get total-verifications) u0)
                              (/ (* (var-get verified-abilities) u10000) (var-get total-verifications))
                              u0)
  }
)

(define-read-only (is-ability-verified (verification-id uint))
  (match (map-get? ability-verifications verification-id)
    verification (get is-verified verification)
    false
  )
)

