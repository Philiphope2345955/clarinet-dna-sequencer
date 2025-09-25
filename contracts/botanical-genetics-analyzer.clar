;; Botanical Genetics Analyzer
;; Advanced DNA sequencing technology that maps cane plant genetics to identify superior reed-making properties

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u1))
(define-constant ERR_SAMPLE_NOT_FOUND (err u2))
(define-constant ERR_INVALID_DNA_SEQUENCE (err u3))
(define-constant ERR_ANALYSIS_FAILED (err u4))
(define-constant ERR_DUPLICATE_SAMPLE (err u5))
(define-constant ERR_INSUFFICIENT_DATA (err u6))
(define-constant ERR_QUALITY_THRESHOLD_NOT_MET (err u7))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Data structures
(define-map CaneGeneticProfiles
    { sample-id: uint }
    {
        dna-sequence: (string-ascii 256),
        growth-location: (string-ascii 100),
        harvest-date: uint,
        fiber-density: uint,
        moisture-content: uint,
        flexibility-index: uint,
        sound-quality-rating: uint,
        longevity-prediction: uint,
        analyzed-by: principal,
        analysis-timestamp: uint,
        quality-score: uint
    }
)

(define-map GeneticMarkers
    { marker-id: uint }
    {
        sequence-pattern: (string-ascii 50),
        quality-correlation: uint,
        frequency: uint,
        significance: uint
    }
)

(define-map QualityMetrics
    { metric-id: uint }
    {
        metric-name: (string-ascii 50),
        weight: uint,
        threshold: uint,
        description: (string-ascii 200)
    }
)

;; Data variables
(define-data-var next-sample-id uint u1)
(define-data-var next-marker-id uint u1)
(define-data-var next-metric-id uint u1)
(define-data-var total-samples-analyzed uint u0)
(define-data-var average-quality-score uint u0)

;; Authorization check
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

;; Validation functions
(define-private (validate-dna-sequence (sequence (string-ascii 256)))
    (and
        (> (len sequence) u10)
        (< (len sequence) u257)
    )
)

(define-private (calculate-quality-score (fiber-density uint) (moisture-content uint) (flexibility-index uint) (sound-quality uint))
    (let (
        (weighted-fiber (* fiber-density u3))
        (weighted-moisture (* moisture-content u2))
        (weighted-flexibility (* flexibility-index u4))
        (weighted-sound (* sound-quality u5))
        (total-weight (+ weighted-fiber weighted-moisture weighted-flexibility weighted-sound))
    )
        (/ total-weight u14)
    )
)

(define-private (analyze-genetic-markers (dna-sequence (string-ascii 256)))
    (let (
        (sequence-length (len dna-sequence))
        (complexity-score (mod sequence-length u100))
    )
        (if (> complexity-score u70)
            u95
            (if (> complexity-score u50)
                u80
                u60
            )
        )
    )
)

(define-private (predict-longevity (quality-score uint) (fiber-density uint) (flexibility-index uint))
    (let (
        (base-longevity (* quality-score u2))
        (fiber-bonus (/ fiber-density u10))
        (flexibility-bonus (/ flexibility-index u5))
    )
        (+ base-longevity fiber-bonus flexibility-bonus)
    )
)

;; Public functions
(define-public (submit-cane-sample 
    (dna-sequence (string-ascii 256))
    (growth-location (string-ascii 100))
    (harvest-date uint)
    (fiber-density uint)
    (moisture-content uint)
    (flexibility-index uint)
    (sound-quality-rating uint)
)
    (let (
        (sample-id (var-get next-sample-id))
        (quality-score (calculate-quality-score fiber-density moisture-content flexibility-index sound-quality-rating))
        (longevity-pred (predict-longevity quality-score fiber-density flexibility-index))
    )
        (asserts! (validate-dna-sequence dna-sequence) ERR_INVALID_DNA_SEQUENCE)
        (asserts! (> fiber-density u0) ERR_INSUFFICIENT_DATA)
        (asserts! (> moisture-content u0) ERR_INSUFFICIENT_DATA)
        (asserts! (> flexibility-index u0) ERR_INSUFFICIENT_DATA)
        (asserts! (> sound-quality-rating u0) ERR_INSUFFICIENT_DATA)
        
        (asserts! (is-none (map-get? CaneGeneticProfiles { sample-id: sample-id })) ERR_DUPLICATE_SAMPLE)
        
        (map-set CaneGeneticProfiles
            { sample-id: sample-id }
            {
                dna-sequence: dna-sequence,
                growth-location: growth-location,
                harvest-date: harvest-date,
                fiber-density: fiber-density,
                moisture-content: moisture-content,
                flexibility-index: flexibility-index,
                sound-quality-rating: sound-quality-rating,
                longevity-prediction: longevity-pred,
                analyzed-by: tx-sender,
                analysis-timestamp: stacks-block-height,
                quality-score: quality-score
            }
        )
        
        (var-set next-sample-id (+ sample-id u1))
        (var-set total-samples-analyzed (+ (var-get total-samples-analyzed) u1))
        (ok sample-id)
    )
)

(define-public (register-genetic-marker
    (sequence-pattern (string-ascii 50))
    (quality-correlation uint)
    (frequency uint)
    (significance uint)
)
    (let (
        (marker-id (var-get next-marker-id))
    )
        (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
        (asserts! (> (len sequence-pattern) u5) ERR_INVALID_DNA_SEQUENCE)
        (asserts! (> quality-correlation u0) ERR_INSUFFICIENT_DATA)
        
        (map-set GeneticMarkers
            { marker-id: marker-id }
            {
                sequence-pattern: sequence-pattern,
                quality-correlation: quality-correlation,
                frequency: frequency,
                significance: significance
            }
        )
        
        (var-set next-marker-id (+ marker-id u1))
        (ok marker-id)
    )
)

(define-public (analyze-sample-quality (sample-id uint))
    (let (
        (sample-data (unwrap! (map-get? CaneGeneticProfiles { sample-id: sample-id }) ERR_SAMPLE_NOT_FOUND))
        (dna-analysis (analyze-genetic-markers (get dna-sequence sample-data)))
        (quality-score (get quality-score sample-data))
    )
        (asserts! (> quality-score u50) ERR_QUALITY_THRESHOLD_NOT_MET)
        (ok {
            sample-id: sample-id,
            quality-score: quality-score,
            genetic-analysis: dna-analysis,
            longevity-prediction: (get longevity-prediction sample-data),
            recommendation: (if (> quality-score u80) "Premium Quality" "Standard Quality")
        })
    )
)

(define-public (update-quality-metrics
    (metric-name (string-ascii 50))
    (weight uint)
    (threshold uint)
    (description (string-ascii 200))
)
    (let (
        (metric-id (var-get next-metric-id))
    )
        (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
        (asserts! (> weight u0) ERR_INSUFFICIENT_DATA)
        (asserts! (> threshold u0) ERR_INSUFFICIENT_DATA)
        
        (map-set QualityMetrics
            { metric-id: metric-id }
            {
                metric-name: metric-name,
                weight: weight,
                threshold: threshold,
                description: description
            }
        )
        
        (var-set next-metric-id (+ metric-id u1))
        (ok metric-id)
    )
)

;; Read-only functions
(define-read-only (get-sample-profile (sample-id uint))
    (map-get? CaneGeneticProfiles { sample-id: sample-id })
)

(define-read-only (get-genetic-marker (marker-id uint))
    (map-get? GeneticMarkers { marker-id: marker-id })
)

(define-read-only (get-quality-metrics (metric-id uint))
    (map-get? QualityMetrics { metric-id: metric-id })
)

(define-read-only (get-total-samples)
    (var-get total-samples-analyzed)
)

(define-read-only (get-average-quality)
    (var-get average-quality-score)
)

(define-read-only (get-next-sample-id)
    (var-get next-sample-id)
)
