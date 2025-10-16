;; Particle Interaction Analyzer Smart Contract
;; Analyzes dark matter particle interactions and detection signals
;; Calculates interaction probabilities, verifies experimental results, and coordinates research collaboration

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-PARAMETERS (err u203))
(define-constant ERR-INSUFFICIENT-DATA (err u204))
(define-constant ERR-ANALYSIS-IN-PROGRESS (err u205))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Analysis constants
(define-constant MIN-CONFIDENCE-THRESHOLD u75)
(define-constant MAX-ENERGY-LEVEL u10000)
(define-constant ANALYSIS-TIMEOUT-BLOCKS u144) ;; ~24 hours

;; Data structures
(define-map interactions
    { interaction-id: uint }
    {
        particle-signature: (string-ascii 100),
        energy-range: { min: uint, max: uint },
        cross-section: uint,
        probability: uint,
        discovered-by: principal,
        discovery-height: uint,
        verification-count: uint,
        status: (string-ascii 20)
    }
)

(define-map analysis-sessions
    { session-id: uint }
    {
        analyzer: principal,
        interaction-id: uint,
        data-points: (list 10 uint),
        algorithm-used: (string-ascii 50),
        confidence-score: uint,
        start-height: uint,
        completion-height: uint,
        status: (string-ascii 20),
        results: (string-ascii 1000)
    }
)

(define-map collaboration-requests
    { request-id: uint }
    {
        requester: principal,
        target-researcher: principal,
        research-topic: (string-ascii 200),
        data-requirements: (string-ascii 300),
        priority-level: uint,
        status: (string-ascii 20),
        created-height: uint,
        response-deadline: uint
    }
)

(define-map research-papers
    { paper-id: uint }
    {
        title: (string-ascii 200),
        authors: (list 5 principal),
        abstract: (string-ascii 1000),
        interaction-ids: (list 10 uint),
        peer-review-status: (string-ascii 20),
        publication-height: uint,
        citation-count: uint,
        impact-score: uint
    }
)

(define-map signal-patterns
    { pattern-id: uint }
    {
        pattern-type: (string-ascii 50),
        frequency-range: { min: uint, max: uint },
        amplitude-threshold: uint,
        detection-rate: uint,
        false-positive-rate: uint,
        discovered-by: principal,
        validation-status: (string-ascii 20)
    }
)

;; Data variables
(define-data-var next-interaction-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var next-paper-id uint u1)
(define-data-var next-pattern-id uint u1)
(define-data-var total-interactions uint u0)
(define-data-var total-analyses uint u0)
(define-data-var active-collaborations uint u0)
(define-data-var verified-discoveries uint u0)

;; Authorization helpers
(define-map authorized-analysts
    { analyst: principal }
    {
        expertise-level: uint,
        specialization: (string-ascii 50),
        active: bool,
        analysis-count: uint,
        accuracy-rating: uint
    }
)

;; Authorization check
(define-private (is-authorized-analyst (caller principal) (min-level uint))
    (match (map-get? authorized-analysts { analyst: caller })
        analyst (and (get active analyst) (>= (get expertise-level analyst) min-level))
        false
    )
)

;; Register a new particle interaction
(define-public (register-interaction 
    (particle-signature (string-ascii 100))
    (energy-min uint)
    (energy-max uint)
    (cross-section uint)
    (initial-probability uint)
    )
    (let (
        (interaction-id (var-get next-interaction-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized-analyst caller u2) ERR-UNAUTHORIZED)
        (asserts! (< energy-min energy-max) ERR-INVALID-PARAMETERS)
        (asserts! (<= initial-probability u100) ERR-INVALID-PARAMETERS)
        (asserts! (> (len particle-signature) u0) ERR-INVALID-PARAMETERS)
        
        (map-set interactions
            { interaction-id: interaction-id }
            {
                particle-signature: particle-signature,
                energy-range: { min: energy-min, max: energy-max },
                cross-section: cross-section,
                probability: initial-probability,
                discovered-by: caller,
                discovery-height: stacks-block-height,
                verification-count: u0,
                status: "pending-verification"
            }
        )
        
        (var-set next-interaction-id (+ interaction-id u1))
        (var-set total-interactions (+ (var-get total-interactions) u1))
        
        (ok interaction-id)
    )
)

;; Start analysis session
(define-public (start-analysis-session 
    (interaction-id uint)
    (data-points (list 10 uint))
    (algorithm (string-ascii 50))
    )
    (let (
        (session-id (var-get next-session-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized-analyst caller u1) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? interactions { interaction-id: interaction-id })) ERR-NOT-FOUND)
        (asserts! (> (len data-points) u0) ERR-INSUFFICIENT-DATA)
        
        (map-set analysis-sessions
            { session-id: session-id }
            {
                analyzer: caller,
                interaction-id: interaction-id,
                data-points: data-points,
                algorithm-used: algorithm,
                confidence-score: u0,
                start-height: stacks-block-height,
                completion-height: u0,
                status: "in-progress",
                results: ""
            }
        )
        
        (var-set next-session-id (+ session-id u1))
        (var-set total-analyses (+ (var-get total-analyses) u1))
        
        (ok session-id)
    )
)

;; Complete analysis session
(define-public (complete-analysis 
    (session-id uint)
    (confidence-score uint)
    (results (string-ascii 1000))
    )
    (let (
        (caller tx-sender)
    )
        (asserts! (is-authorized-analyst caller u1) ERR-UNAUTHORIZED)
        (asserts! (<= confidence-score u100) ERR-INVALID-PARAMETERS)
        
        (let (
            (session (unwrap! (map-get? analysis-sessions { session-id: session-id }) ERR-NOT-FOUND))
        )
            (asserts! (is-eq (get analyzer session) caller) ERR-UNAUTHORIZED)
            (asserts! (is-eq (get status session) "in-progress") ERR-INVALID-PARAMETERS)
            
            (map-set analysis-sessions
                { session-id: session-id }
                (merge session {
                    confidence-score: confidence-score,
                    completion-height: stacks-block-height,
                    status: "completed",
                    results: results
                })
            )
            
            ;; Update analyst stats
            (match (map-get? authorized-analysts { analyst: caller })
                analyst (map-set authorized-analysts
                    { analyst: caller }
                    (merge analyst {
                        analysis-count: (+ (get analysis-count analyst) u1)
                    })
                )
                false
            )
            
            (ok true)
        )
    )
)

;; Verify interaction
(define-public (verify-interaction (interaction-id uint))
    (let (
        (caller tx-sender)
        (interaction (unwrap! (map-get? interactions { interaction-id: interaction-id }) ERR-NOT-FOUND))
        (new-verification-count (+ (get verification-count interaction) u1))
    )
        (asserts! (is-authorized-analyst caller u3) ERR-UNAUTHORIZED)
        (map-set interactions
            { interaction-id: interaction-id }
            (merge interaction {
                verification-count: new-verification-count,
                status: (if (>= new-verification-count u3)
                            "verified"
                            (get status interaction))
            })
        )
        
        ;; Increment verified discoveries if newly verified
        (if (and 
                (is-eq (get status interaction) "pending-verification")
                (>= new-verification-count u3)
            )
            (var-set verified-discoveries (+ (var-get verified-discoveries) u1))
            false
        )
        
        (ok true)
    )
)

;; Create collaboration request
(define-public (create-collaboration-request 
    (target-researcher principal)
    (research-topic (string-ascii 200))
    (data-requirements (string-ascii 300))
    (priority-level uint)
    (deadline-blocks uint)
    )
    (let (
        (request-id (var-get next-request-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized-analyst caller u1) ERR-UNAUTHORIZED)
        (asserts! (<= priority-level u5) ERR-INVALID-PARAMETERS)
        (asserts! (> deadline-blocks u0) ERR-INVALID-PARAMETERS)
        
        (map-set collaboration-requests
            { request-id: request-id }
            {
                requester: caller,
                target-researcher: target-researcher,
                research-topic: research-topic,
                data-requirements: data-requirements,
                priority-level: priority-level,
                status: "pending",
                created-height: stacks-block-height,
                response-deadline: (+ stacks-block-height deadline-blocks)
            }
        )
        
        (var-set next-request-id (+ request-id u1))
        
        (ok request-id)
    )
)

;; Respond to collaboration request
(define-public (respond-to-collaboration (request-id uint) (accept bool))
    (let (
        (caller tx-sender)
        (request (unwrap! (map-get? collaboration-requests { request-id: request-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq (get target-researcher request) caller) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status request) "pending") ERR-INVALID-PARAMETERS)
        (asserts! (<= stacks-block-height (get response-deadline request)) ERR-INVALID-PARAMETERS)
        
        (map-set collaboration-requests
            { request-id: request-id }
            (merge request {
                status: (if accept "accepted" "rejected")
            })
        )
        
        (if accept
            (var-set active-collaborations (+ (var-get active-collaborations) u1))
            false
        )
        
        (ok accept)
    )
)

;; Register analyst
(define-public (register-analyst 
    (analyst principal)
    (expertise-level uint)
    (specialization (string-ascii 50))
    )
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (<= expertise-level u5) ERR-INVALID-PARAMETERS)
        (asserts! (> (len specialization) u0) ERR-INVALID-PARAMETERS)
        
        (map-set authorized-analysts
            { analyst: analyst }
            {
                expertise-level: expertise-level,
                specialization: specialization,
                active: true,
                analysis-count: u0,
                accuracy-rating: u100
            }
        )
        
        (ok true)
    )
)

;; Calculate interaction probability
(define-public (calculate-probability 
    (energy-level uint)
    (cross-section uint)
    (detector-efficiency uint)
    )
    (let (
        (base-probability (/ (* cross-section detector-efficiency) u10000))
        (energy-factor (if (> energy-level u1000) (/ energy-level u1000) u1))
        (final-probability (min (/ (* base-probability energy-factor) u100) u100))
    )
        (asserts! (<= energy-level MAX-ENERGY-LEVEL) ERR-INVALID-PARAMETERS)
        (asserts! (<= detector-efficiency u100) ERR-INVALID-PARAMETERS)
        
        (ok final-probability)
    )
)

;; Read-only functions

;; Get interaction details
(define-read-only (get-interaction (interaction-id uint))
    (map-get? interactions { interaction-id: interaction-id })
)

;; Get analysis session
(define-read-only (get-analysis-session (session-id uint))
    (map-get? analysis-sessions { session-id: session-id })
)

;; Get collaboration request
(define-read-only (get-collaboration-request (request-id uint))
    (map-get? collaboration-requests { request-id: request-id })
)

;; Get analyst info
(define-read-only (get-analyst (analyst principal))
    (map-get? authorized-analysts { analyst: analyst })
)

;; Get platform analytics
(define-read-only (get-analytics)
    {
        total-interactions: (var-get total-interactions),
        total-analyses: (var-get total-analyses),
        active-collaborations: (var-get active-collaborations),
        verified-discoveries: (var-get verified-discoveries),
        next-interaction-id: (var-get next-interaction-id),
        next-session-id: (var-get next-session-id)
    }
)

;; Get interaction statistics
(define-read-only (get-interaction-stats (interaction-id uint))
    (match (map-get? interactions { interaction-id: interaction-id })
        interaction (some {
            verification-count: (get verification-count interaction),
            probability: (get probability interaction),
            status: (get status interaction),
            cross-section: (get cross-section interaction)
        })
        none
    )
)

;; Check if analysis is valid
(define-read-only (is-analysis-valid (session-id uint))
    (match (map-get? analysis-sessions { session-id: session-id })
        session (and
            (is-eq (get status session) "completed")
            (>= (get confidence-score session) MIN-CONFIDENCE-THRESHOLD)
        )
        false
    )
)

;; Helper function for minimum
(define-private (min (a uint) (b uint))
    (if (< a b) a b)
)

;; title: particle-interaction-analyzer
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

