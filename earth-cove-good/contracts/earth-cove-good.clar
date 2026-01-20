;; EarthCove Good - Impact Verification Smart Contract
;; A decentralized platform for verifiable social and environmental impact

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-verified (err u103))
(define-constant err-insufficient-stake (err u104))
(define-constant err-milestone-not-reached (err u105))
(define-constant err-already-validated (err u106))

;; Minimum stake required for validators (in microSTX)
(define-constant min-validator-stake u1000000)

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var certificate-nonce uint u0)

;; Data Maps
(define-map projects
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    category: (string-ascii 50),
    target-amount: uint,
    raised-amount: uint,
    milestones-completed: uint,
    total-milestones: uint,
    is-active: bool
  }
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    funding-amount: uint,
    is-verified: bool,
    verification-count: uint,
    required-verifications: uint
  }
)

(define-map donations
  { project-id: uint, donor: principal }
  { amount: uint }
)

(define-map validators
  principal
  {
    stake-amount: uint,
    validations-completed: uint,
    reputation-score: uint
  }
)

(define-map milestone-validations
  { project-id: uint, milestone-id: uint, validator: principal }
  { validated: bool }
)

(define-map impact-certificates
  uint
  {
    project-id: uint,
    milestone-id: uint,
    impact-data: (string-ascii 500),
    issued-at: uint,
    owner: principal
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-validator (validator principal))
  (map-get? validators validator)
)

(define-read-only (get-donation (project-id uint) (donor principal))
  (map-get? donations { project-id: project-id, donor: donor })
)

(define-read-only (get-certificate (cert-id uint))
  (map-get? impact-certificates cert-id)
)

;; Public functions

;; Create a new impact project
(define-public (create-project 
  (title (string-ascii 100))
  (category (string-ascii 50))
  (target-amount uint)
  (total-milestones uint))
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
    )
    (map-set projects project-id
      {
        creator: tx-sender,
        title: title,
        category: category,
        target-amount: target-amount,
        raised-amount: u0,
        milestones-completed: u0,
        total-milestones: total-milestones,
        is-active: true
      }
    )
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

;; Add milestone to a project
(define-public (add-milestone
  (project-id uint)
  (milestone-id uint)
  (description (string-ascii 200))
  (funding-amount uint)
  (required-verifications uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (map-set project-milestones 
      { project-id: project-id, milestone-id: milestone-id }
      {
        description: description,
        funding-amount: funding-amount,
        is-verified: false,
        verification-count: u0,
        required-verifications: required-verifications
      }
    )
    (ok true)
  )
)

;; Donate to a project
(define-public (donate-to-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (current-donation (default-to { amount: u0 } 
        (map-get? donations { project-id: project-id, donor: tx-sender })))
    )
    (asserts! (get is-active project) err-unauthorized)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set donations 
      { project-id: project-id, donor: tx-sender }
      { amount: (+ (get amount current-donation) amount) }
    )
    (map-set projects project-id
      (merge project { raised-amount: (+ (get raised-amount project) amount) })
    )
    (ok true)
  )
)

;; Register as validator
(define-public (register-validator (stake-amount uint))
  (begin
    (asserts! (>= stake-amount min-validator-stake) err-insufficient-stake)
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    (map-set validators tx-sender
      {
        stake-amount: stake-amount,
        validations-completed: u0,
        reputation-score: u100
      }
    )
    (ok true)
  )
)

;; Validate a milestone
(define-public (validate-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (validator-info (unwrap! (map-get? validators tx-sender) err-unauthorized))
      (milestone (unwrap! (map-get? project-milestones 
        { project-id: project-id, milestone-id: milestone-id }) err-not-found))
      (already-validated (default-to { validated: false }
        (map-get? milestone-validations 
          { project-id: project-id, milestone-id: milestone-id, validator: tx-sender })))
    )
    (asserts! (not (get validated already-validated)) err-already-validated)
    (asserts! (not (get is-verified milestone)) err-already-verified)
    
    (map-set milestone-validations
      { project-id: project-id, milestone-id: milestone-id, validator: tx-sender }
      { validated: true }
    )
    
    (let
      (
        (new-count (+ (get verification-count milestone) u1))
      )
      (map-set project-milestones
        { project-id: project-id, milestone-id: milestone-id }
        (merge milestone { verification-count: new-count })
      )
      
      (map-set validators tx-sender
        (merge validator-info { 
          validations-completed: (+ (get validations-completed validator-info) u1)
        })
      )
      
      (if (>= new-count (get required-verifications milestone))
        (finalize-milestone project-id milestone-id)
        (ok true)
      )
    )
  )
)

;; Finalize milestone and release funds
(define-private (finalize-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (milestone (unwrap! (map-get? project-milestones 
        { project-id: project-id, milestone-id: milestone-id }) err-not-found))
    )
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { is-verified: true })
    )
    
    (try! (as-contract (stx-transfer? 
      (get funding-amount milestone)
      tx-sender
      (get creator project))))
    
    (map-set projects project-id
      (merge project { 
        milestones-completed: (+ (get milestones-completed project) u1)
      })
    )
    
    (ok true)
  )
)

;; Issue impact certificate
(define-public (issue-certificate 
  (project-id uint)
  (milestone-id uint)
  (impact-data (string-ascii 500)))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (milestone (unwrap! (map-get? project-milestones 
        { project-id: project-id, milestone-id: milestone-id }) err-not-found))
      (cert-id (+ (var-get certificate-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (get is-verified milestone) err-milestone-not-reached)
    
    (map-set impact-certificates cert-id
      {
        project-id: project-id,
        milestone-id: milestone-id,
        impact-data: impact-data,
        issued-at: block-height,
        owner: tx-sender
      }
    )
    (var-set certificate-nonce cert-id)
    (ok cert-id)
  )
)