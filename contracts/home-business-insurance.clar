;; Home Business Insurance Smart Contract
;; Manages residential business coverage with risk evaluation, policy management, claim handling, and compliance tracking

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1001))
(define-constant ERR_POLICY_NOT_FOUND (err u1002))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u1003))
(define-constant ERR_CLAIM_NOT_FOUND (err u1004))
(define-constant ERR_INVALID_PARAMETERS (err u1005))
(define-constant ERR_POLICY_EXPIRED (err u1006))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u1007))

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-premiums-collected uint u0)
(define-data-var total-claims-paid uint u0)

;; Data Maps
(define-map Policies
  { policy-id: uint }
  {
    owner: principal,
    business-type: (string-ascii 50),
    coverage-amount: uint,
    premium-amount: uint,
    risk-score: uint,
    start-block: uint,
    end-block: uint,
    is-active: bool,
    compliance-status: (string-ascii 20)
  }
)

(define-map Claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    incident-type: (string-ascii 50),
    claim-amount: uint,
    submission-block: uint,
    status: (string-ascii 20),
    adjuster-notes: (string-ascii 200)
  }
)

(define-map RiskFactors
  { business-type: (string-ascii 50) }
  { base-risk-score: uint, multiplier: uint }
)

(define-map PolicyHolders
  { holder: principal }
  { policy-count: uint, total-premiums-paid: uint, claim-count: uint }
)

;; Read-only functions
(define-read-only (get-policy (policy-id uint))
  (map-get? Policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? Claims { claim-id: claim-id })
)

(define-read-only (get-risk-factor (business-type (string-ascii 50)))
  (default-to { base-risk-score: u50, multiplier: u100 }
    (map-get? RiskFactors { business-type: business-type })
  )
)

(define-read-only (get-policy-holder-info (holder principal))
  (default-to { policy-count: u0, total-premiums-paid: u0, claim-count: u0 }
    (map-get? PolicyHolders { holder: holder })
  )
)

(define-read-only (calculate-premium (business-type (string-ascii 50)) (coverage-amount uint))
  (let (
    (risk-data (get-risk-factor business-type))
    (base-premium (/ coverage-amount u1000))
    (risk-multiplier (get multiplier risk-data))
  )
    (/ (* base-premium risk-multiplier) u100)
  )
)

(define-read-only (is-policy-active (policy-id uint))
  (match (get-policy policy-id)
    policy (and 
      (get is-active policy)
      (>= stacks-block-height (get start-block policy))
      (<= stacks-block-height (get end-block policy))
    )
    false
  )
)

(define-read-only (get-contract-stats)
  {
    total-premiums-collected: (var-get total-premiums-collected),
    total-claims-paid: (var-get total-claims-paid),
    next-policy-id: (var-get next-policy-id),
    next-claim-id: (var-get next-claim-id)
  }
)

;; Public functions
(define-public (initialize-risk-factors)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set RiskFactors { business-type: "consulting" } { base-risk-score: u20, multiplier: u80 })
    (map-set RiskFactors { business-type: "retail" } { base-risk-score: u40, multiplier: u120 })
    (map-set RiskFactors { business-type: "food-service" } { base-risk-score: u60, multiplier: u150 })
    (map-set RiskFactors { business-type: "manufacturing" } { base-risk-score: u80, multiplier: u180 })
    (map-set RiskFactors { business-type: "healthcare" } { base-risk-score: u30, multiplier: u90 })
    (ok true)
  )
)

(define-public (create-policy (business-type (string-ascii 50)) (coverage-amount uint) (duration-blocks uint))
  (let (
    (policy-id (var-get next-policy-id))
    (premium (calculate-premium business-type coverage-amount))
    (risk-data (get-risk-factor business-type))
    (holder-info (get-policy-holder-info tx-sender))
  )
    (asserts! (> coverage-amount u0) ERR_INVALID_PARAMETERS)
    (asserts! (> duration-blocks u0) ERR_INVALID_PARAMETERS)
    (asserts! (>= (stx-get-balance tx-sender) premium) ERR_INSUFFICIENT_PAYMENT)
    
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    (map-set Policies
      { policy-id: policy-id }
      {
        owner: tx-sender,
        business-type: business-type,
        coverage-amount: coverage-amount,
        premium-amount: premium,
        risk-score: (get base-risk-score risk-data),
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        is-active: true,
        compliance-status: "active"
      }
    )
    
    (map-set PolicyHolders
      { holder: tx-sender }
      {
        policy-count: (+ (get policy-count holder-info) u1),
        total-premiums-paid: (+ (get total-premiums-paid holder-info) premium),
        claim-count: (get claim-count holder-info)
      }
    )
    
    (var-set next-policy-id (+ policy-id u1))
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) premium))
    
    (ok policy-id)
  )
)

(define-public (submit-claim (policy-id uint) (incident-type (string-ascii 50)) (claim-amount uint))
  (let (
    (claim-id (var-get next-claim-id))
    (policy-data (unwrap! (get-policy policy-id) ERR_POLICY_NOT_FOUND))
    (holder-info (get-policy-holder-info tx-sender))
  )
    (asserts! (is-eq (get owner policy-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-policy-active policy-id) ERR_POLICY_EXPIRED)
    (asserts! (<= claim-amount (get coverage-amount policy-data)) ERR_INVALID_PARAMETERS)
    (asserts! (> claim-amount u0) ERR_INVALID_PARAMETERS)
    
    (map-set Claims
      { claim-id: claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        incident-type: incident-type,
        claim-amount: claim-amount,
        submission-block: stacks-block-height,
        status: "pending",
        adjuster-notes: ""
      }
    )
    
    (map-set PolicyHolders
      { holder: tx-sender }
      {
        policy-count: (get policy-count holder-info),
        total-premiums-paid: (get total-premiums-paid holder-info),
        claim-count: (+ (get claim-count holder-info) u1)
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    
    (ok claim-id)
  )
)

(define-public (process-claim (claim-id uint) (approved bool) (payout-amount uint) (notes (string-ascii 200)))
  (let (
    (claim-data (unwrap! (get-claim claim-id) ERR_CLAIM_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    
    (if approved
      (begin
        (asserts! (<= payout-amount (get claim-amount claim-data)) ERR_INVALID_PARAMETERS)
        (try! (as-contract (stx-transfer? payout-amount tx-sender (get claimant claim-data))))
        (var-set total-claims-paid (+ (var-get total-claims-paid) payout-amount))
        (map-set Claims
          { claim-id: claim-id }
          (merge claim-data { status: "approved", adjuster-notes: notes })
        )
      )
      (map-set Claims
        { claim-id: claim-id }
        (merge claim-data { status: "denied", adjuster-notes: notes })
      )
    )
    
    (ok approved)
  )
)

(define-public (update-compliance-status (policy-id uint) (status (string-ascii 20)))
  (let (
    (policy-data (unwrap! (get-policy policy-id) ERR_POLICY_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set Policies
      { policy-id: policy-id }
      (merge policy-data { compliance-status: status })
    )
    
    (ok true)
  )
)

(define-public (renew-policy (policy-id uint) (duration-blocks uint))
  (let (
    (policy-data (unwrap! (get-policy policy-id) ERR_POLICY_NOT_FOUND))
    (renewal-premium (get premium-amount policy-data))
  )
    (asserts! (is-eq (get owner policy-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (>= (stx-get-balance tx-sender) renewal-premium) ERR_INSUFFICIENT_PAYMENT)
    (asserts! (> duration-blocks u0) ERR_INVALID_PARAMETERS)
    
    (try! (stx-transfer? renewal-premium tx-sender (as-contract tx-sender)))
    
    (map-set Policies
      { policy-id: policy-id }
      (merge policy-data {
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height duration-blocks),
        is-active: true,
        compliance-status: "active"
      })
    )
    
    (var-set total-premiums-collected (+ (var-get total-premiums-collected) renewal-premium))
    
    (ok true)
  )
)

(define-public (cancel-policy (policy-id uint))
  (let (
    (policy-data (unwrap! (get-policy policy-id) ERR_POLICY_NOT_FOUND))
  )
    (asserts! (is-eq (get owner policy-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active policy-data) ERR_POLICY_EXPIRED)
    
    (map-set Policies
      { policy-id: policy-id }
      (merge policy-data { is-active: false, compliance-status: "cancelled" })
    )
    
    (ok true)
  )
)


;; title: home-business-insurance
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

