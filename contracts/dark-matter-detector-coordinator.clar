;; Dark Matter Detector Coordinator Smart Contract
;; Coordinates dark matter detection experiments across underground laboratories
;; Manages particle detection systems, tracks interaction events, and enables real-time monitoring

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMETERS (err u103))
(define-constant ERR-FACILITY-INACTIVE (err u104))
(define-constant ERR-DETECTOR-OFFLINE (err u105))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map facilities
    { facility-id: uint }
    {
        name: (string-ascii 100),
        location: (string-ascii 100),
        depth-meters: uint,
        status: (string-ascii 20),
        registered-by: principal,
        registration-height: uint,
        last-update: uint
    }
)

(define-map detectors
    { detector-id: uint }
    {
        facility-id: uint,
        detector-type: (string-ascii 50),
        sensitivity: uint,
        status: (string-ascii 20),
        calibration-date: uint,
        last-maintenance: uint,
        operator: principal
    }
)

(define-map detection-events
    { event-id: uint }
    {
        detector-id: uint,
        timestamp: uint,
        energy-level: uint,
        particle-type: (string-ascii 30),
        confidence-level: uint,
        verified: bool,
        recorded-by: principal,
        analysis-notes: (string-ascii 500)
    }
)

(define-map researchers
    { researcher-id: principal }
    {
        name: (string-ascii 100),
        institution: (string-ascii 100),
        clearance-level: uint,
        active: bool,
        registered-height: uint
    }
)

;; Data variables
(define-data-var next-facility-id uint u1)
(define-data-var next-detector-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var total-facilities uint u0)
(define-data-var total-detectors uint u0)
(define-data-var total-events uint u0)
(define-data-var active-experiments uint u0)

;; Authorization check
(define-private (is-authorized (caller principal) (required-level uint))
    (match (map-get? researchers { researcher-id: caller })
        researcher (and (get active researcher) (>= (get clearance-level researcher) required-level))
        false
    )
)

;; Register a new research facility
(define-public (register-facility (name (string-ascii 100)) (location (string-ascii 100)) (depth-meters uint))
    (let (
        (facility-id (var-get next-facility-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized caller u2) ERR-UNAUTHORIZED)
        (asserts! (> (len name) u0) ERR-INVALID-PARAMETERS)
        (asserts! (> depth-meters u0) ERR-INVALID-PARAMETERS)
        
        (map-set facilities
            { facility-id: facility-id }
            {
                name: name,
                location: location,
                depth-meters: depth-meters,
                status: "active",
                registered-by: caller,
                registration-height: stacks-block-height,
                last-update: stacks-block-height
            }
        )
        
        (var-set next-facility-id (+ facility-id u1))
        (var-set total-facilities (+ (var-get total-facilities) u1))
        
        (ok facility-id)
    )
)

;; Register a new detector
(define-public (register-detector (facility-id uint) (detector-type (string-ascii 50)) (sensitivity uint))
    (let (
        (detector-id (var-get next-detector-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized caller u2) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? facilities { facility-id: facility-id })) ERR-NOT-FOUND)
        (asserts! (> sensitivity u0) ERR-INVALID-PARAMETERS)
        
        (map-set detectors
            { detector-id: detector-id }
            {
                facility-id: facility-id,
                detector-type: detector-type,
                sensitivity: sensitivity,
                status: "online",
                calibration-date: stacks-block-height,
                last-maintenance: stacks-block-height,
                operator: caller
            }
        )
        
        (var-set next-detector-id (+ detector-id u1))
        (var-set total-detectors (+ (var-get total-detectors) u1))
        
        (ok detector-id)
    )
)

;; Record a detection event
(define-public (record-detection-event 
    (detector-id uint) 
    (energy-level uint) 
    (particle-type (string-ascii 30)) 
    (confidence-level uint)
    (analysis-notes (string-ascii 500))
    )
    (let (
        (event-id (var-get next-event-id))
        (caller tx-sender)
    )
        (asserts! (is-authorized caller u1) ERR-UNAUTHORIZED)
        (asserts! (is-some (map-get? detectors { detector-id: detector-id })) ERR-NOT-FOUND)
        (asserts! (and (>= confidence-level u1) (<= confidence-level u100)) ERR-INVALID-PARAMETERS)
        
        ;; Check if detector is online
        (let (
            (detector-info (unwrap! (map-get? detectors { detector-id: detector-id }) ERR-NOT-FOUND))
        )
            (asserts! (is-eq (get status detector-info) "online") ERR-DETECTOR-OFFLINE)
            
            (map-set detection-events
            { event-id: event-id }
            {
                detector-id: detector-id,
                timestamp: stacks-block-height,
                energy-level: energy-level,
                particle-type: particle-type,
                confidence-level: confidence-level,
                verified: false,
                recorded-by: caller,
                analysis-notes: analysis-notes
            }
        )
        
            (var-set next-event-id (+ event-id u1))
            (var-set total-events (+ (var-get total-events) u1))
            
            (ok event-id)
        )
    )
)

;; Verify a detection event
(define-public (verify-event (event-id uint))
    (let (
        (caller tx-sender)
        (event (unwrap! (map-get? detection-events { event-id: event-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-authorized caller u3) ERR-UNAUTHORIZED)
        (map-set detection-events
            { event-id: event-id }
            (merge event { verified: true })
        )
        (ok true)
    )
)

;; Register a researcher
(define-public (register-researcher (researcher principal) (name (string-ascii 100)) (institution (string-ascii 100)) (clearance-level uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (> (len name) u0) ERR-INVALID-PARAMETERS)
        (asserts! (<= clearance-level u5) ERR-INVALID-PARAMETERS)
        
        (map-set researchers
            { researcher-id: researcher }
            {
                name: name,
                institution: institution,
                clearance-level: clearance-level,
                active: true,
                registered-height: stacks-block-height
            }
        )
        
        (ok true)
    )
)

;; Update facility status
(define-public (update-facility-status (facility-id uint) (new-status (string-ascii 20)))
    (let (
        (caller tx-sender)
        (facility (unwrap! (map-get? facilities { facility-id: facility-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-authorized caller u2) ERR-UNAUTHORIZED)
        (map-set facilities
            { facility-id: facility-id }
            (merge facility { status: new-status, last-update: stacks-block-height })
        )
        (ok true)
    )
)

;; Update detector status
(define-public (update-detector-status (detector-id uint) (new-status (string-ascii 20)))
    (let (
        (caller tx-sender)
        (detector (unwrap! (map-get? detectors { detector-id: detector-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-authorized caller u2) ERR-UNAUTHORIZED)
        (map-set detectors
            { detector-id: detector-id }
            (merge detector { status: new-status })
        )
        (ok true)
    )
)

;; Perform detector maintenance
(define-public (perform-maintenance (detector-id uint))
    (let (
        (caller tx-sender)
        (detector (unwrap! (map-get? detectors { detector-id: detector-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-authorized caller u2) ERR-UNAUTHORIZED)
        (map-set detectors
            { detector-id: detector-id }
            (merge detector { 
                last-maintenance: stacks-block-height,
                status: "online"
            })
        )
        (ok true)
    )
)

;; Read-only functions

;; Get facility info
(define-read-only (get-facility (facility-id uint))
    (map-get? facilities { facility-id: facility-id })
)

;; Get detector info
(define-read-only (get-detector (detector-id uint))
    (map-get? detectors { detector-id: detector-id })
)

;; Get detection event
(define-read-only (get-detection-event (event-id uint))
    (map-get? detection-events { event-id: event-id })
)

;; Get researcher info
(define-read-only (get-researcher (researcher principal))
    (map-get? researchers { researcher-id: researcher })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-facilities: (var-get total-facilities),
        total-detectors: (var-get total-detectors),
        total-events: (var-get total-events),
        active-experiments: (var-get active-experiments),
        next-facility-id: (var-get next-facility-id),
        next-detector-id: (var-get next-detector-id),
        next-event-id: (var-get next-event-id)
    }
)

;; Get events by detector
(define-read-only (count-events-by-detector (detector-id uint))
    (let (
        (current-event-id (var-get next-event-id))
    )
        (fold check-detector-events (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10) { detector: detector-id, count: u0 })
    )
)

;; Helper function for counting events
(define-private (check-detector-events (event-id uint) (acc { detector: uint, count: uint }))
    (match (map-get? detection-events { event-id: event-id })
        event (if (is-eq (get detector-id event) (get detector acc))
                 (merge acc { count: (+ (get count acc) u1) })
                 acc)
        acc
    )
)

;; title: dark-matter-detector-coordinator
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

