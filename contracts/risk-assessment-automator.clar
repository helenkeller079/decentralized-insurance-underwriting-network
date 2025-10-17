;; Risk Assessment Automator Contract
;; Automates insurance risk assessment using multiple data sources, analyzes risk factors,
;; calculates premium rates, predicts claim likelihood, and optimizes underwriting decisions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-insufficient-data (err u103))
(define-constant err-calculation-error (err u104))

;; Risk scoring constants
(define-constant min-risk-score u1)
(define-constant max-risk-score u100)
(define-constant base-premium-rate u1000) ;; Base rate in basis points
(define-constant max-premium-multiplier u500) ;; 5x maximum multiplier

;; Data Variables
(define-data-var risk-assessment-counter uint u0)
(define-data-var total-assessments-completed uint u0)
(define-data-var system-active bool true)

;; Data Maps
(define-map risk-assessments
  { assessment-id: uint }
  {
    applicant: principal,
    risk-score: uint,
    premium-rate: uint,
    claim-probability: uint,
    assessment-date: uint,
    data-sources-used: uint,
    status: (string-ascii 20),
    underwriter: principal
  }
)

(define-map applicant-profiles
  { applicant: principal }
  {
    total-assessments: uint,
    average-risk-score: uint,
    last-assessment-date: uint,
    profile-status: (string-ascii 15)
  }
)

(define-map data-sources
  { source-id: uint }
  {
    source-name: (string-ascii 50),
    reliability-score: uint,
    last-updated: uint,
    active: bool
  }
)

(define-map risk-factors
  { factor-id: uint }
  {
    factor-name: (string-ascii 40),
    weight: uint,
    impact-level: uint,
    category: (string-ascii 25)
  }
)

(define-map underwriter-performance
  { underwriter: principal }
  {
    assessments-completed: uint,
    accuracy-rating: uint,
    last-activity: uint,
    active: bool
  }
)

;; Private Functions

;; Calculate risk score based on multiple factors
(define-private (calculate-risk-score (age uint) (location-risk uint) (history-score uint) (financial-score uint))
  (let (
    (weighted-age (* age u15))
    (weighted-location (* location-risk u25))
    (weighted-history (* history-score u35))
    (weighted-financial (* financial-score u25))
    (total-score (+ weighted-age (+ weighted-location (+ weighted-history weighted-financial))))
    (normalized-score (/ total-score u100))
  )
    (if (and (>= normalized-score min-risk-score) (<= normalized-score max-risk-score))
        (ok normalized-score)
        (ok (if (< normalized-score min-risk-score) min-risk-score max-risk-score))
    )
  )
)

;; Calculate premium rate based on risk score
(define-private (calculate-premium-rate (risk-score uint))
  (let (
    (risk-multiplier (+ u100 (* risk-score u4))) ;; Risk multiplier: 100 + (score * 4)
    (premium-rate (/ (* base-premium-rate risk-multiplier) u100))
  )
    (ok (if (> premium-rate (* base-premium-rate max-premium-multiplier))
            (* base-premium-rate max-premium-multiplier)
            premium-rate))
  )
)

;; Predict claim probability based on risk factors
(define-private (predict-claim-probability (risk-score uint) (historical-claims uint) (market-conditions uint))
  (let (
    (base-probability (* risk-score u40)) ;; Base probability from risk score
    (historical-adjustment (* historical-claims u30)) ;; Historical claims impact
    (market-adjustment (* market-conditions u30)) ;; Market conditions impact
    (total-probability (+ base-probability (+ historical-adjustment market-adjustment)))
    (normalized-probability (/ total-probability u100))
  )
    (ok (if (> normalized-probability u100) u100 normalized-probability))
  )
)

;; Validate data source reliability
(define-private (validate-data-source (source-id uint))
  (match (map-get? data-sources { source-id: source-id })
    source (if (get active source)
               (ok (get reliability-score source))
               (err u200))
    (err u201)
  )
)

;; Calculate assessment quality score
(define-private (calculate-assessment-quality (data-sources-count uint) (risk-score uint) (premium-rate uint))
  (let (
    (data-quality (* data-sources-count u20))
    (risk-consistency (if (and (>= risk-score u10) (<= risk-score u90)) u30 u10))
    (premium-reasonableness (if (and (>= premium-rate u500) (<= premium-rate u5000)) u30 u15))
    (total-quality (+ data-quality (+ risk-consistency premium-reasonableness)))
  )
    (if (> total-quality u100) u100 total-quality)
  )
)

;; Public Functions

;; Initialize a new risk assessment
(define-public (initialize-risk-assessment (applicant principal) (age uint) (location-risk uint) (history-score uint) (financial-score uint))
  (let (
    (assessment-id (+ (var-get risk-assessment-counter) u1))
    (current-block stacks-block-height)
  )
    (asserts! (var-get system-active) (err u300))
    (asserts! (and (> age u0) (<= age u100)) err-invalid-input)
    (asserts! (and (> location-risk u0) (<= location-risk u100)) err-invalid-input)
    
    (let (
      (risk-score (unwrap! (calculate-risk-score age location-risk history-score financial-score) (err u303)))
      (premium-rate (unwrap! (calculate-premium-rate risk-score) (err u302)))
      (claim-prob (unwrap! (predict-claim-probability risk-score history-score location-risk) (err u301)))
    )
      (map-set risk-assessments
        { assessment-id: assessment-id }
        {
          applicant: applicant,
          risk-score: risk-score,
          premium-rate: premium-rate,
          claim-probability: claim-prob,
          assessment-date: current-block,
          data-sources-used: u3,
          status: "pending",
          underwriter: tx-sender
        }
      )
      (var-set risk-assessment-counter assessment-id)
      (ok assessment-id)
    )
  )
)

;; Complete risk assessment with final decision
(define-public (complete-assessment (assessment-id uint) (approved bool) (final-premium uint))
  (let (
    (assessment (unwrap! (map-get? risk-assessments { assessment-id: assessment-id }) err-not-found))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get underwriter assessment) tx-sender) err-owner-only)
    (asserts! (is-eq (get status assessment) "pending") (err u400))
    
    (map-set risk-assessments
      { assessment-id: assessment-id }
      (merge assessment {
        status: (if approved "approved" "rejected"),
        premium-rate: final-premium
      })
    )
    
    ;; Update applicant profile
    (let (
      (applicant (get applicant assessment))
      (current-profile (default-to 
        { total-assessments: u0, average-risk-score: u0, last-assessment-date: u0, profile-status: "new" }
        (map-get? applicant-profiles { applicant: applicant })
      ))
    )
      (map-set applicant-profiles
        { applicant: applicant }
        {
          total-assessments: (+ (get total-assessments current-profile) u1),
          average-risk-score: (/ (+ (* (get average-risk-score current-profile) (get total-assessments current-profile)) (get risk-score assessment)) 
                                 (+ (get total-assessments current-profile) u1)),
          last-assessment-date: current-block,
          profile-status: (if approved "approved" "active")
        }
      )
    )
    
    ;; Update system counters
    (var-set total-assessments-completed (+ (var-get total-assessments-completed) u1))
    
    (ok true)
  )
)

;; Add new data source
(define-public (add-data-source (source-id uint) (source-name (string-ascii 50)) (reliability-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (> reliability-score u0) (<= reliability-score u100)) err-invalid-input)
    
    (map-set data-sources
      { source-id: source-id }
      {
        source-name: source-name,
        reliability-score: reliability-score,
        last-updated: stacks-block-height,
        active: true
      }
    )
    
    (ok source-id)
  )
)

;; Register underwriter
(define-public (register-underwriter (underwriter principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set underwriter-performance
      { underwriter: underwriter }
      {
        assessments-completed: u0,
        accuracy-rating: u50, ;; Start with average rating
        last-activity: stacks-block-height,
        active: true
      }
    )
    
    (ok true)
  )
)

;; Update underwriter performance
(define-public (update-underwriter-performance (underwriter principal) (accuracy-rating uint))
  (let (
    (current-performance (unwrap! (map-get? underwriter-performance { underwriter: underwriter }) err-not-found))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (> accuracy-rating u0) (<= accuracy-rating u100)) err-invalid-input)
    
    (map-set underwriter-performance
      { underwriter: underwriter }
      (merge current-performance {
        assessments-completed: (+ (get assessments-completed current-performance) u1),
        accuracy-rating: accuracy-rating,
        last-activity: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Read Functions

;; Get risk assessment details
(define-read-only (get-assessment (assessment-id uint))
  (map-get? risk-assessments { assessment-id: assessment-id })
)

;; Get applicant profile
(define-read-only (get-applicant-profile (applicant principal))
  (map-get? applicant-profiles { applicant: applicant })
)

;; Get data source information
(define-read-only (get-data-source (source-id uint))
  (map-get? data-sources { source-id: source-id })
)

;; Get underwriter performance
(define-read-only (get-underwriter-performance (underwriter principal))
  (map-get? underwriter-performance { underwriter: underwriter })
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-assessments: (var-get risk-assessment-counter),
    completed-assessments: (var-get total-assessments-completed),
    system-active: (var-get system-active)
  }
)

;; System control functions (owner only)

;; Toggle system status
(define-public (toggle-system-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set system-active (not (var-get system-active)))
    (ok (var-get system-active))
  )
)

