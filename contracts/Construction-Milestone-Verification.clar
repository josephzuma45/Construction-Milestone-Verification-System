(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATE (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-MILESTONE-NOT-READY (err u105))
(define-constant ERR-INVALID-MILESTONE (err u106))

(define-data-var next-claim-id uint u1)
(define-constant INSURANCE-FUND (as-contract tx-sender))
(define-constant ERR-INSURANCE-EXISTS (err u200))
(define-constant ERR-INVALID-COVERAGE (err u201))
(define-constant ERR-CLAIM-NOT-VALID (err u202))

(define-map projects
  { project-id: uint } 
  {
    owner: principal,
    contractor: principal,
    verifier: principal,
    total-amount: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 100),
    amount: uint,
    deadline: uint,
    status: (string-ascii 20),
    verified-at: (optional uint),
    verifier: (optional principal)
  }
)

(define-map project-balances
  { project-id: uint }
  { balance: uint }
)

(define-data-var next-project-id uint u1)

(define-private (setup-milestone (project-id uint) (index uint) (description (string-ascii 100)) (amount uint) (deadline uint))
  (map-set milestones
    { project-id: project-id, milestone-id: index }
    {
      description: description,
      amount: amount,
      deadline: deadline,
      status: "pending",
      verified-at: none,
      verifier: none
    } 
  )
)

(define-public (create-project (contractor principal) (verifier principal) (total-amount uint) (milestone-descriptions (list 10 (string-ascii 100))) (milestone-amounts (list 10 uint)) (milestone-deadlines (list 10 uint)))
  (let (
    (project-id (var-get next-project-id))
    (current-block stacks-block-height)
    (desc-count (len milestone-descriptions))
  )
    (asserts! (> total-amount u0) ERR-INSUFFICIENT-FUNDS)
    (asserts! (is-eq desc-count (len milestone-amounts)) ERR-INVALID-MILESTONE)
    (asserts! (is-eq (len milestone-amounts) (len milestone-deadlines)) ERR-INVALID-MILESTONE)
    (asserts! (is-eq (fold + milestone-amounts u0) total-amount) ERR-INVALID-MILESTONE)
    
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (map-set projects
      { project-id: project-id }
      {
        owner: tx-sender,
        contractor: contractor,
        verifier: verifier,
        total-amount: total-amount,
        created-at: current-block,
        status: "active"
      }
    )
    
    (map-set project-balances
      { project-id: project-id }
      { balance: total-amount }
    )
    
    (if (> desc-count u0) (setup-milestone project-id u0 (unwrap-panic (element-at milestone-descriptions u0)) (unwrap-panic (element-at milestone-amounts u0)) (unwrap-panic (element-at milestone-deadlines u0))) true)
    (if (> desc-count u1) (setup-milestone project-id u1 (unwrap-panic (element-at milestone-descriptions u1)) (unwrap-panic (element-at milestone-amounts u1)) (unwrap-panic (element-at milestone-deadlines u1))) true)
    (if (> desc-count u2) (setup-milestone project-id u2 (unwrap-panic (element-at milestone-descriptions u2)) (unwrap-panic (element-at milestone-amounts u2)) (unwrap-panic (element-at milestone-deadlines u2))) true)
    (if (> desc-count u3) (setup-milestone project-id u3 (unwrap-panic (element-at milestone-descriptions u3)) (unwrap-panic (element-at milestone-amounts u3)) (unwrap-panic (element-at milestone-deadlines u3))) true)
    (if (> desc-count u4) (setup-milestone project-id u4 (unwrap-panic (element-at milestone-descriptions u4)) (unwrap-panic (element-at milestone-amounts u4)) (unwrap-panic (element-at milestone-deadlines u4))) true)
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

(define-public (submit-milestone (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get contractor project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATE)
    
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { status: "submitted" })
    )
    (ok true)
  )
)

(define-public (verify-milestone (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq tx-sender (get verifier project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "submitted") ERR-INVALID-STATE)
    
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { 
        status: "verified", 
        verified-at: (some current-block),
        verifier: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (release-payment (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (project-balance (unwrap! (map-get? project-balances { project-id: project-id }) ERR-NOT-FOUND))
    (milestone-amount (get amount milestone))
  )
    (asserts! (or (is-eq tx-sender (get owner project)) (is-eq tx-sender (get verifier project))) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "verified") ERR-INVALID-STATE)
    (asserts! (>= (get balance project-balance) milestone-amount) ERR-INSUFFICIENT-FUNDS)
    
    (try! (as-contract (stx-transfer? milestone-amount tx-sender (get contractor project))))
    
    (map-set project-balances
      { project-id: project-id }
      { balance: (- (get balance project-balance) milestone-amount) }
    )
    
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { status: "paid" })
    )
    (ok true)
  )
) 

(define-public (dispute-milestone (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (or (is-eq tx-sender (get owner project)) (is-eq tx-sender (get contractor project))) ERR-UNAUTHORIZED)
    (asserts! (or (is-eq (get status milestone) "submitted") (is-eq (get status milestone) "verified")) ERR-INVALID-STATE)
    
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { status: "disputed" })
    )
    (ok true)
  )
)

(define-public (resolve-dispute (project-id uint) (milestone-id uint) (approve bool))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get verifier project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "disputed") ERR-INVALID-STATE)
    
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { 
        status: (if approve "verified" "rejected"),
        verified-at: (if approve (some stacks-block-height) none),
        verifier: (if approve (some tx-sender) none)
      })
    )
    (ok true)
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-project-balance (project-id uint))
  (map-get? project-balances { project-id: project-id })
)

(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-map milestone-insurance
  { project-id: uint, milestone-id: uint }
  {
    policy-holder: principal,
    coverage-amount: uint,
    premium-paid: uint,
    coverage-type: (string-ascii 20),
    created-at: uint,
    active: bool
  }
)

(define-map insurance-claims
  { project-id: uint, milestone-id: uint, claim-id: uint }
  {
    claimant: principal,
    claim-amount: uint,
    claim-reason: (string-ascii 50),
    filed-at: uint,
    status: (string-ascii 20),
    processed-at: (optional uint)
  }
)

(define-public (purchase-milestone-insurance (project-id uint) (milestone-id uint) (coverage-amount uint) (coverage-type (string-ascii 20)))
  (let (
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (premium (/ coverage-amount u20))
    (current-block stacks-block-height)
  )
    (asserts! (is-none (map-get? milestone-insurance { project-id: project-id, milestone-id: milestone-id })) ERR-INSURANCE-EXISTS)
    (asserts! (> coverage-amount u0) ERR-INVALID-COVERAGE)
    (asserts! (<= coverage-amount (get amount milestone)) ERR-INVALID-COVERAGE)
    
    (try! (stx-transfer? premium tx-sender INSURANCE-FUND))
    
    (map-set milestone-insurance
      { project-id: project-id, milestone-id: milestone-id }
      {
        policy-holder: tx-sender,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        coverage-type: coverage-type,
        created-at: current-block,
        active: true
      }
    )
    (ok true)
  )
)

(define-public (file-insurance-claim (project-id uint) (milestone-id uint) (claim-amount uint) (claim-reason (string-ascii 50)))
  (let (
    (insurance (unwrap! (map-get? milestone-insurance { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (claim-id (var-get next-claim-id))
    (current-block stacks-block-height)
  )
    (asserts! (get active insurance) ERR-INVALID-STATE)
    (asserts! (is-eq tx-sender (get policy-holder insurance)) ERR-UNAUTHORIZED)
    (asserts! (<= claim-amount (get coverage-amount insurance)) ERR-INVALID-COVERAGE)
    (asserts! (or (is-eq (get status milestone) "disputed") (> current-block (get deadline milestone))) ERR-CLAIM-NOT-VALID)
    
    (map-set insurance-claims
      { project-id: project-id, milestone-id: milestone-id, claim-id: claim-id }
      {
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-reason: claim-reason,
        filed-at: current-block,
        status: "pending",
        processed-at: none
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-insurance-claim (project-id uint) (milestone-id uint) (claim-id uint) (approve bool))
  (let (
    (claim (unwrap! (map-get? insurance-claims { project-id: project-id, milestone-id: milestone-id, claim-id: claim-id }) ERR-NOT-FOUND))
    (insurance (unwrap! (map-get? milestone-insurance { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (current-block stacks-block-height)
  )
    (asserts! (is-eq (get status claim) "pending") ERR-INVALID-STATE)
    
    (if approve
      (begin
        (try! (as-contract (stx-transfer? (get claim-amount claim) tx-sender (get claimant claim))))
        (map-set milestone-insurance
          { project-id: project-id, milestone-id: milestone-id }
          (merge insurance { active: false })
        )
      )
      true
    )
    
    (map-set insurance-claims
      { project-id: project-id, milestone-id: milestone-id, claim-id: claim-id }
      (merge claim { 
        status: (if approve "approved" "denied"),
        processed-at: (some current-block)
      })
    )
    (ok true)
  )
)

(define-read-only (get-milestone-insurance (project-id uint) (milestone-id uint))
  (map-get? milestone-insurance { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-insurance-claim (project-id uint) (milestone-id uint) (claim-id uint))
  (map-get? insurance-claims { project-id: project-id, milestone-id: milestone-id, claim-id: claim-id })
)