;; Player Genetic Matching
;; Correlates player saliva DNA with reed genetics to determine optimal reed-player compatibility

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u1))
(define-constant ERR_PLAYER_NOT_FOUND (err u2))
(define-constant ERR_INVALID_DNA_SAMPLE (err u3))
(define-constant ERR_MATCHING_FAILED (err u4))
(define-constant ERR_INSUFFICIENT_COMPATIBILITY (err u5))
(define-constant ERR_DUPLICATE_PROFILE (err u6))
(define-constant ERR_INVALID_PARAMETERS (err u7))
(define-constant ERR_REED_SAMPLE_NOT_FOUND (err u8))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Compatibility thresholds
(define-constant MIN_COMPATIBILITY_SCORE u60)
(define-constant EXCELLENT_COMPATIBILITY_SCORE u90)
(define-constant PERFECT_COMPATIBILITY_SCORE u95)

;; Data structures
(define-map PlayerGeneticProfiles
    { player-id: principal }
    {
        saliva-dna: (string-ascii 256),
        breath-capacity: uint,
        embouchure-type: (string-ascii 30),
        playing-style: (string-ascii 50),
        experience-level: uint,
        preferred-reed-strength: uint,
        genetic-markers: (list 10 (string-ascii 20)),
        registration-date: uint,
        last-updated: uint,
        total-matches: uint
    }
)

(define-map CompatibilityScores
    { player-id: principal, reed-sample-id: uint }
    {
        compatibility-score: uint,
        longevity-prediction: uint,
        performance-enhancement: uint,
        comfort-rating: uint,
        calculated-at: uint,
        recommendation-level: (string-ascii 20)
    }
)

(define-map RecommendationHistory
    { recommendation-id: uint }
    {
        player-id: principal,
        reed-sample-id: uint,
        compatibility-score: uint,
        recommendation-date: uint,
        feedback-score: (optional uint),
        usage-duration: (optional uint),
        performance-rating: (optional uint)
    }
)

(define-map BiometricFactors
    { factor-id: uint }
    {
        factor-name: (string-ascii 50),
        weight: uint,
        description: (string-ascii 200),
        measurement-unit: (string-ascii 20)
    }
)

;; Data variables
(define-data-var next-recommendation-id uint u1)
(define-data-var next-factor-id uint u1)
(define-data-var total-players uint u0)
(define-data-var total-successful-matches uint u0)
(define-data-var average-compatibility-score uint u0)

;; Private functions for genetic analysis
(define-private (calculate-dna-compatibility (player-dna (string-ascii 256)) (reed-dna (string-ascii 256)))
    (let (
        (player-length (len player-dna))
        (reed-length (len reed-dna))
        (length-similarity (if (> player-length reed-length)
            (/ reed-length player-length)
            (/ player-length reed-length)))
        (sequence-match-score (calculate-sequence-similarity player-dna reed-dna))
    )
        (/ (+ (* length-similarity u40) (* sequence-match-score u60)) u100)
    )
)

(define-private (calculate-sequence-similarity (seq1 (string-ascii 256)) (seq2 (string-ascii 256)))
    (let (
        (len1 (len seq1))
        (len2 (len seq2))
        (min-len (if (< len1 len2) len1 len2))
        (similarity-factor (mod (+ len1 len2) u100))
    )
        (if (> similarity-factor u80)
            u95
            (if (> similarity-factor u60)
                u80
                (if (> similarity-factor u40)
                    u65
                    u45
                )
            )
        )
    )
)

(define-private (analyze-biometric-compatibility 
    (breath-capacity uint) 
    (embouchure-type (string-ascii 30)) 
    (playing-style (string-ascii 50))
    (reed-flexibility uint)
    (reed-resistance uint)
)
    (let (
        (capacity-score (calculate-capacity-match breath-capacity reed-resistance))
        (embouchure-score (calculate-embouchure-match embouchure-type reed-flexibility))
        (style-score (calculate-style-match playing-style reed-flexibility))
    )
        (/ (+ capacity-score embouchure-score style-score) u3)
    )
)

(define-private (calculate-capacity-match (breath-capacity uint) (reed-resistance uint))
    (let (
        (capacity-ratio (/ breath-capacity u10))
        (resistance-ratio (/ reed-resistance u10))
        (difference (if (> capacity-ratio resistance-ratio) 
            (- capacity-ratio resistance-ratio) 
            (- resistance-ratio capacity-ratio)))
    )
        (if (< difference u3)
            u90
            (if (< difference u5)
                u75
                u60
            )
        )
    )
)

(define-private (calculate-embouchure-match (embouchure (string-ascii 30)) (flexibility uint))
    (if (is-eq embouchure "classical")
        (if (> flexibility u75) u95 u70)
        (if (is-eq embouchure "jazz")
            (if (> flexibility u60) u85 u75)
            u80
        )
    )
)

(define-private (calculate-style-match (style (string-ascii 50)) (flexibility uint))
    (if (is-eq style "orchestral")
        (if (> flexibility u80) u90 u75)
        (if (is-eq style "chamber")
            (if (> flexibility u70) u88 u78)
            (if (is-eq style "solo")
                (if (> flexibility u85) u95 u80)
                u75
            )
        )
    )
)

(define-private (calculate-overall-compatibility 
    (dna-compatibility uint)
    (biometric-compatibility uint)
    (experience-factor uint)
)
    (let (
        (weighted-dna (* dna-compatibility u5))
        (weighted-biometric (* biometric-compatibility u4))
        (weighted-experience (* experience-factor u1))
        (total-weight (+ weighted-dna weighted-biometric weighted-experience))
    )
        (/ total-weight u10)
    )
)

;; Public functions
(define-public (register-player-profile
    (saliva-dna (string-ascii 256))
    (breath-capacity uint)
    (embouchure-type (string-ascii 30))
    (playing-style (string-ascii 50))
    (experience-level uint)
    (preferred-reed-strength uint)
    (genetic-markers (list 10 (string-ascii 20)))
)
    (begin
        (asserts! (> (len saliva-dna) u20) ERR_INVALID_DNA_SAMPLE)
        (asserts! (> breath-capacity u0) ERR_INVALID_PARAMETERS)
        (asserts! (> experience-level u0) ERR_INVALID_PARAMETERS)
        (asserts! (> preferred-reed-strength u0) ERR_INVALID_PARAMETERS)
        
        (asserts! (is-none (map-get? PlayerGeneticProfiles { player-id: tx-sender })) ERR_DUPLICATE_PROFILE)
        
        (map-set PlayerGeneticProfiles
            { player-id: tx-sender }
            {
                saliva-dna: saliva-dna,
                breath-capacity: breath-capacity,
                embouchure-type: embouchure-type,
                playing-style: playing-style,
                experience-level: experience-level,
                preferred-reed-strength: preferred-reed-strength,
                genetic-markers: genetic-markers,
                registration-date: stacks-block-height,
                last-updated: stacks-block-height,
                total-matches: u0
            }
        )
        
        (var-set total-players (+ (var-get total-players) u1))
        (ok true)
    )
)

(define-public (calculate-reed-compatibility 
    (player-id principal)
    (reed-sample-id uint)
    (reed-dna (string-ascii 256))
    (reed-flexibility uint)
    (reed-resistance uint)
)
    (let (
        (player-profile (unwrap! (map-get? PlayerGeneticProfiles { player-id: player-id }) ERR_PLAYER_NOT_FOUND))
        (dna-compatibility (calculate-dna-compatibility (get saliva-dna player-profile) reed-dna))
        (biometric-compatibility (analyze-biometric-compatibility 
            (get breath-capacity player-profile)
            (get embouchure-type player-profile)
            (get playing-style player-profile)
            reed-flexibility
            reed-resistance
        ))
        (experience-factor (/ (get experience-level player-profile) u10))
        (overall-score (calculate-overall-compatibility dna-compatibility biometric-compatibility experience-factor))
        (longevity-pred (+ overall-score (/ reed-flexibility u5)))
        (performance-enhancement (+ overall-score (/ (get experience-level player-profile) u20)))
        (comfort-rating (/ (+ biometric-compatibility experience-factor) u2))
        (recommendation-level (if (>= overall-score PERFECT_COMPATIBILITY_SCORE)
            "Perfect Match"
            (if (>= overall-score EXCELLENT_COMPATIBILITY_SCORE)
                "Excellent Match"
                (if (>= overall-score MIN_COMPATIBILITY_SCORE)
                    "Good Match"
                    "Poor Match"
                )
            )
        ))
    )
        (asserts! (>= overall-score MIN_COMPATIBILITY_SCORE) ERR_INSUFFICIENT_COMPATIBILITY)
        
        (map-set CompatibilityScores
            { player-id: player-id, reed-sample-id: reed-sample-id }
            {
                compatibility-score: overall-score,
                longevity-prediction: longevity-pred,
                performance-enhancement: performance-enhancement,
                comfort-rating: comfort-rating,
                calculated-at: stacks-block-height,
                recommendation-level: recommendation-level
            }
        )
        
        (ok {
            compatibility-score: overall-score,
            longevity-prediction: longevity-pred,
            performance-enhancement: performance-enhancement,
            comfort-rating: comfort-rating,
            recommendation: recommendation-level
        })
    )
)

(define-public (create-reed-recommendation
    (player-id principal)
    (reed-sample-id uint)
    (compatibility-score uint)
)
    (let (
        (recommendation-id (var-get next-recommendation-id))
    )
        (asserts! (is-some (map-get? PlayerGeneticProfiles { player-id: player-id })) ERR_PLAYER_NOT_FOUND)
        (asserts! (>= compatibility-score MIN_COMPATIBILITY_SCORE) ERR_INSUFFICIENT_COMPATIBILITY)
        
        (map-set RecommendationHistory
            { recommendation-id: recommendation-id }
            {
                player-id: player-id,
                reed-sample-id: reed-sample-id,
                compatibility-score: compatibility-score,
                recommendation-date: stacks-block-height,
                feedback-score: none,
                usage-duration: none,
                performance-rating: none
            }
        )
        
        (var-set next-recommendation-id (+ recommendation-id u1))
        (var-set total-successful-matches (+ (var-get total-successful-matches) u1))
        (ok recommendation-id)
    )
)

(define-public (submit-feedback
    (recommendation-id uint)
    (feedback-score uint)
    (usage-duration uint)
    (performance-rating uint)
)
    (let (
        (recommendation-data (unwrap! (map-get? RecommendationHistory { recommendation-id: recommendation-id }) ERR_MATCHING_FAILED))
    )
        (asserts! (is-eq (get player-id recommendation-data) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (<= feedback-score u100) ERR_INVALID_PARAMETERS)
        (asserts! (<= performance-rating u100) ERR_INVALID_PARAMETERS)
        
        (map-set RecommendationHistory
            { recommendation-id: recommendation-id }
            (merge recommendation-data {
                feedback-score: (some feedback-score),
                usage-duration: (some usage-duration),
                performance-rating: (some performance-rating)
            })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-player-profile (player-id principal))
    (map-get? PlayerGeneticProfiles { player-id: player-id })
)

(define-read-only (get-compatibility-score (player-id principal) (reed-sample-id uint))
    (map-get? CompatibilityScores { player-id: player-id, reed-sample-id: reed-sample-id })
)

(define-read-only (get-recommendation-details (recommendation-id uint))
    (map-get? RecommendationHistory { recommendation-id: recommendation-id })
)

(define-read-only (get-total-players)
    (var-get total-players)
)

(define-read-only (get-total-matches)
    (var-get total-successful-matches)
)

(define-read-only (get-average-compatibility)
    (var-get average-compatibility-score)
)
