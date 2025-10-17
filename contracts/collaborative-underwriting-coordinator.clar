;; Collaborative Underwriting Coordinator Contract
;; Coordinates collaborative underwriting decisions among multiple insurers,
;; enables risk data sharing, coverage distribution, and reinsurance management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-insufficient-capacity (err u104))
(define-constant err-already-exists (err u105))

;; Collaboration constants
(define-constant min-insurers-required u2)
(define-constant max-insurers-per-pool u10)
(define-constant min-coverage-amount u10000)
(define-constant max-coverage-amount u10000000)
(define-constant reinsurance-threshold u1000000)

;; Data Variables
(define-data-var consortium-id-counter uint u0)
(define-data-var total-risk-pools uint u0)
(define-data-var total-coverage-distributed uint u0)
(define-data-var platform-active bool true)

;; Data Maps

;; Insurer registry and capabilities
(define-map insurers
  { insurer: principal }
  {
    company-name: (string-ascii 50),
    capacity-limit: uint,
    current-exposure: uint,
    risk-appetite: uint, ;; 1-100 scale
    rating: (string-ascii 10),
    active: bool,
    joined-date: uint
  }
)

;; Risk sharing consortiums
(define-map risk-consortiums
  { consortium-id: uint }
  {
    lead-insurer: principal,
    total-capacity: uint,
    current-utilization: uint,
    risk-category: (string-ascii 30),
    members-count: uint,
    status: (string-ascii 15),
    created-date: uint
  }
)

;; Consortium membership
(define-map consortium-members
  { consortium-id: uint, member: principal }
  {
    capacity-commitment: uint,
    risk-share-percentage: uint,
    status: (string-ascii 15),
    joined-date: uint
  }
)

;; Coverage distribution records
(define-map coverage-distributions
  { distribution-id: uint }
  {
    policy-id: uint,
    total-coverage: uint,
    lead-insurer: principal,
    consortium-id: uint,
    status: (string-ascii 20),
    created-date: uint
  }
)

;; Individual insurer coverage allocations
(define-map coverage-allocations
  { distribution-id: uint, insurer: principal }
  {
    allocated-amount: uint,
    percentage-share: uint,
    premium-share: uint,
    status: (string-ascii 15)
  }
)

;; Reinsurance arrangements
(define-map reinsurance-contracts
  { reinsurance-id: uint }
  {
    ceding-insurer: principal,
    reinsurer: principal,
    coverage-amount: uint,
    premium-rate: uint,
    contract-type: (string-ascii 20), ;; "quota-share", "surplus", "catastrophe"
    effective-date: uint,
    status: (string-ascii 15)
  }
)

;; Risk data sharing permissions
(define-map data-sharing-permissions
  { data-owner: principal, data-requester: principal }
  {
    permission-level: (string-ascii 15), ;; "full", "limited", "restricted"
    granted-date: uint,
    expiry-date: uint,
    active: bool
  }
)

;; Shared risk assessments
(define-map shared-risk-data
  { assessment-id: uint }
  {
    sharing-insurer: principal,
    risk-score: uint,
    claim-history: uint,
    market-data: uint,
    sharing-date: uint,
    access-level: (string-ascii 15)
  }
)

;; Private Functions

;; Calculate optimal risk distribution
(define-private (calculate-risk-distribution (total-coverage uint) (consortium-id uint))
  (let (
    (consortium-info (unwrap! (map-get? risk-consortiums { consortium-id: consortium-id }) (err u404)))
    (total-capacity (get total-capacity consortium-info))
    (utilization-ratio (/ (* total-coverage u100) total-capacity))
  )
    (if (<= utilization-ratio u80) ;; Ensure utilization stays below 80%
        (ok utilization-ratio)
        (err u405)
    )
  )
)

;; Validate insurer capacity
(define-private (validate-insurer-capacity (insurer principal) (required-amount uint))
  (match (map-get? insurers { insurer: insurer })
    insurer-info
      (let (
        (available-capacity (- (get capacity-limit insurer-info) (get current-exposure insurer-info)))
      )
        (>= available-capacity required-amount)
      )
    false
  )
)

;; Calculate consortium total capacity
(define-private (calculate-consortium-capacity (consortium-id uint))
  (match (map-get? risk-consortiums { consortium-id: consortium-id })
    consortium (ok (get total-capacity consortium))
    (err u404)
  )
)

;; Determine reinsurance need
(define-private (needs-reinsurance (coverage-amount uint))
  (>= coverage-amount reinsurance-threshold)
)

;; Calculate fair premium distribution
(define-private (calculate-premium-share (risk-share uint) (total-premium uint))
  (/ (* risk-share total-premium) u100)
)

;; Public Functions

;; Register new insurer
(define-public (register-insurer (insurer principal) (company-name (string-ascii 50)) (capacity-limit uint) (risk-appetite uint) (rating (string-ascii 10)))
  (begin
    (asserts! (var-get platform-active) (err u500))
    (asserts! (and (> capacity-limit u0) (<= capacity-limit max-coverage-amount)) err-invalid-input)
    (asserts! (and (>= risk-appetite u1) (<= risk-appetite u100)) err-invalid-input)
    (asserts! (is-none (map-get? insurers { insurer: insurer })) err-already-exists)
    
    (map-set insurers
      { insurer: insurer }
      {
        company-name: company-name,
        capacity-limit: capacity-limit,
        current-exposure: u0,
        risk-appetite: risk-appetite,
        rating: rating,
        active: true,
        joined-date: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Create risk sharing consortium
(define-public (create-consortium (risk-category (string-ascii 30)) (initial-capacity uint))
  (let (
    (consortium-id (+ (var-get consortium-id-counter) u1))
    (lead-insurer tx-sender)
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-some (map-get? insurers { insurer: lead-insurer })) err-unauthorized)
    (asserts! (>= initial-capacity min-coverage-amount) err-invalid-input)
    
    ;; Create consortium
    (map-set risk-consortiums
      { consortium-id: consortium-id }
      {
        lead-insurer: lead-insurer,
        total-capacity: initial-capacity,
        current-utilization: u0,
        risk-category: risk-category,
        members-count: u1,
        status: "active",
        created-date: stacks-block-height
      }
    )
    
    ;; Add lead insurer as first member
    (map-set consortium-members
      { consortium-id: consortium-id, member: lead-insurer }
      {
        capacity-commitment: initial-capacity,
        risk-share-percentage: u100,
        status: "active",
        joined-date: stacks-block-height
      }
    )
    
    (var-set consortium-id-counter consortium-id)
    (var-set total-risk-pools (+ (var-get total-risk-pools) u1))
    
    (ok consortium-id)
  )
)

;; Join existing consortium
(define-public (join-consortium (consortium-id uint) (capacity-commitment uint))
  (let (
    (consortium (unwrap! (map-get? risk-consortiums { consortium-id: consortium-id }) err-not-found))
    (member tx-sender)
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-some (map-get? insurers { insurer: member })) err-unauthorized)
    (asserts! (< (get members-count consortium) max-insurers-per-pool) (err u506))
    (asserts! (is-eq (get status consortium) "active") (err u507))
    (asserts! (is-none (map-get? consortium-members { consortium-id: consortium-id, member: member })) err-already-exists)
    (asserts! (validate-insurer-capacity member capacity-commitment) err-insufficient-capacity)
    
    ;; Calculate new risk share percentages
    (let (
      (new-total-capacity (+ (get total-capacity consortium) capacity-commitment))
      (new-members-count (+ (get members-count consortium) u1))
      (member-share-percentage (/ (* capacity-commitment u100) new-total-capacity))
    )
      ;; Add member to consortium
      (map-set consortium-members
        { consortium-id: consortium-id, member: member }
        {
          capacity-commitment: capacity-commitment,
          risk-share-percentage: member-share-percentage,
          status: "active",
          joined-date: stacks-block-height
        }
      )
      
      ;; Update consortium info
      (map-set risk-consortiums
        { consortium-id: consortium-id }
        (merge consortium {
          total-capacity: new-total-capacity,
          members-count: new-members-count
        })
      )
      
      (ok true)
    )
  )
)

;; Distribute coverage among consortium members
(define-public (distribute-coverage (policy-id uint) (total-coverage uint) (consortium-id uint) (premium-amount uint))
  (let (
    (distribution-id (+ (var-get total-coverage-distributed) u1))
    (lead-insurer tx-sender)
    (consortium (unwrap! (map-get? risk-consortiums { consortium-id: consortium-id }) err-not-found))
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-eq (get lead-insurer consortium) lead-insurer) err-unauthorized)
    (asserts! (is-eq (get status consortium) "active") (err u507))
    (asserts! (and (>= total-coverage min-coverage-amount) (<= total-coverage max-coverage-amount)) err-invalid-input)
    (asserts! (<= total-coverage (get total-capacity consortium)) err-insufficient-capacity)
    
    ;; Create distribution record
    (map-set coverage-distributions
      { distribution-id: distribution-id }
      {
        policy-id: policy-id,
        total-coverage: total-coverage,
        lead-insurer: lead-insurer,
        consortium-id: consortium-id,
        status: "active",
        created-date: stacks-block-height
      }
    )
    
    ;; Update consortium utilization
    (map-set risk-consortiums
      { consortium-id: consortium-id }
      (merge consortium {
        current-utilization: (+ (get current-utilization consortium) total-coverage)
      })
    )
    
    (var-set total-coverage-distributed distribution-id)
    
    (ok distribution-id)
  )
)

;; Create reinsurance arrangement
(define-public (create-reinsurance (reinsurance-id uint) (reinsurer principal) (coverage-amount uint) (premium-rate uint) (contract-type (string-ascii 20)))
  (let (
    (ceding-insurer tx-sender)
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-some (map-get? insurers { insurer: ceding-insurer })) err-unauthorized)
    (asserts! (is-some (map-get? insurers { insurer: reinsurer })) (err u508))
    (asserts! (>= coverage-amount reinsurance-threshold) err-invalid-input)
    (asserts! (is-none (map-get? reinsurance-contracts { reinsurance-id: reinsurance-id })) err-already-exists)
    
    (map-set reinsurance-contracts
      { reinsurance-id: reinsurance-id }
      {
        ceding-insurer: ceding-insurer,
        reinsurer: reinsurer,
        coverage-amount: coverage-amount,
        premium-rate: premium-rate,
        contract-type: contract-type,
        effective-date: stacks-block-height,
        status: "active"
      }
    )
    
    (ok reinsurance-id)
  )
)

;; Grant data sharing permission
(define-public (grant-data-sharing (data-requester principal) (permission-level (string-ascii 15)) (duration-blocks uint))
  (let (
    (data-owner tx-sender)
    (expiry-date (+ stacks-block-height duration-blocks))
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-some (map-get? insurers { insurer: data-owner })) err-unauthorized)
    (asserts! (is-some (map-get? insurers { insurer: data-requester })) (err u508))
    
    (map-set data-sharing-permissions
      { data-owner: data-owner, data-requester: data-requester }
      {
        permission-level: permission-level,
        granted-date: stacks-block-height,
        expiry-date: expiry-date,
        active: true
      }
    )
    
    (ok true)
  )
)

;; Share risk assessment data
(define-public (share-risk-assessment (assessment-id uint) (risk-score uint) (claim-history uint) (market-data uint) (access-level (string-ascii 15)))
  (let (
    (sharing-insurer tx-sender)
  )
    (asserts! (var-get platform-active) (err u500))
    (asserts! (is-some (map-get? insurers { insurer: sharing-insurer })) err-unauthorized)
    (asserts! (and (>= risk-score u1) (<= risk-score u100)) err-invalid-input)
    
    (map-set shared-risk-data
      { assessment-id: assessment-id }
      {
        sharing-insurer: sharing-insurer,
        risk-score: risk-score,
        claim-history: claim-history,
        market-data: market-data,
        sharing-date: stacks-block-height,
        access-level: access-level
      }
    )
    
    (ok assessment-id)
  )
)

;; Read-only Functions

;; Get insurer information
(define-read-only (get-insurer-info (insurer principal))
  (map-get? insurers { insurer: insurer })
)

;; Get consortium details
(define-read-only (get-consortium-details (consortium-id uint))
  (map-get? risk-consortiums { consortium-id: consortium-id })
)

;; Get consortium member info
(define-read-only (get-consortium-member (consortium-id uint) (member principal))
  (map-get? consortium-members { consortium-id: consortium-id, member: member })
)

;; Get coverage distribution
(define-read-only (get-coverage-distribution (distribution-id uint))
  (map-get? coverage-distributions { distribution-id: distribution-id })
)

;; Get reinsurance contract
(define-read-only (get-reinsurance-contract (reinsurance-id uint))
  (map-get? reinsurance-contracts { reinsurance-id: reinsurance-id })
)

;; Get shared risk data
(define-read-only (get-shared-risk-data (assessment-id uint))
  (map-get? shared-risk-data { assessment-id: assessment-id })
)

;; Get data sharing permission
(define-read-only (get-data-sharing-permission (data-owner principal) (data-requester principal))
  (map-get? data-sharing-permissions { data-owner: data-owner, data-requester: data-requester })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-consortiums: (var-get consortium-id-counter),
    total-risk-pools: (var-get total-risk-pools),
    total-distributions: (var-get total-coverage-distributed),
    platform-active: (var-get platform-active)
  }
)

;; System control functions (owner only)

;; Toggle platform status
(define-public (toggle-platform-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set platform-active (not (var-get platform-active)))
    (ok (var-get platform-active))
  )
)

