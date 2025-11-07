(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATE (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-MILESTONE-NOT-READY (err u105))
(define-constant ERR-INVALID-MILESTONE (err u106))

(define-constant MIN-BOND-PERCENTAGE u10)
(define-constant ERR-BOND-EXISTS (err u300))
(define-constant ERR-INSUFFICIENT-BOND (err u301))
(define-constant ERR-NO-BOND (err u302))
(define-constant ERR-BOND-LOCKED (err u303))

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

(define-map contractor-ratings
  { contractor: principal }
  {
    total-projects: uint,
    completed-milestones: uint,
    disputed-milestones: uint,
    on-time-completions: uint,
    total-value: uint,
    rating: uint
  }
)

(define-map verifier-ratings
  { verifier: principal }
  {
    total-verifications: uint,
    disputed-decisions: uint,
    upheld-decisions: uint,
    response-time-avg: uint,
    rating: uint
  }
)

(define-private (update-contractor-rating (contractor principal) (milestone-amount uint) (on-time bool) (disputed bool))
  (let (
    (current-rating (default-to { total-projects: u0, completed-milestones: u0, disputed-milestones: u0, on-time-completions: u0, total-value: u0, rating: u50 }
                    (map-get? contractor-ratings { contractor: contractor })))
    (new-completed (+ (get completed-milestones current-rating) u1))
    (new-disputed (if disputed (+ (get disputed-milestones current-rating) u1) (get disputed-milestones current-rating)))
    (new-on-time (if on-time (+ (get on-time-completions current-rating) u1) (get on-time-completions current-rating)))
    (new-value (+ (get total-value current-rating) milestone-amount))
    (dispute-rate (if (> new-completed u0) (/ (* new-disputed u100) new-completed) u0))
    (on-time-rate (if (> new-completed u0) (/ (* new-on-time u100) new-completed) u100))
    (new-rating (if (< dispute-rate u20) (if (> on-time-rate u80) u100 (+ u50 (/ on-time-rate u2))) (if (> dispute-rate u80) u1 (- u50 dispute-rate))))
  )
    (map-set contractor-ratings
      { contractor: contractor }
      {
        total-projects: (get total-projects current-rating),
        completed-milestones: new-completed,
        disputed-milestones: new-disputed,
        on-time-completions: new-on-time,
        total-value: new-value,
        rating: new-rating
      }
    )
  )
)

(define-private (update-verifier-rating (verifier principal) (dispute-resolved bool) (decision-upheld bool))
  (let (
    (current-rating (default-to { total-verifications: u0, disputed-decisions: u0, upheld-decisions: u0, response-time-avg: u0, rating: u50 }
                    (map-get? verifier-ratings { verifier: verifier })))
    (new-verifications (+ (get total-verifications current-rating) u1))
    (new-disputed (if dispute-resolved (+ (get disputed-decisions current-rating) u1) (get disputed-decisions current-rating)))
    (new-upheld (if (and dispute-resolved decision-upheld) (+ (get upheld-decisions current-rating) u1) (get upheld-decisions current-rating)))
    (accuracy-rate (if (> new-disputed u0) (/ (* new-upheld u100) new-disputed) u100))
    (new-rating (if (> accuracy-rate u80) u100 (/ accuracy-rate u2)))
  )
    (map-set verifier-ratings
      { verifier: verifier }
      {
        total-verifications: new-verifications,
        disputed-decisions: new-disputed,
        upheld-decisions: new-upheld,
        response-time-avg: (get response-time-avg current-rating),
        rating: new-rating
      }
    )
  )
)

(define-read-only (get-contractor-rating (contractor principal))
  (map-get? contractor-ratings { contractor: contractor })
)

(define-read-only (get-verifier-rating (verifier principal))
  (map-get? verifier-ratings { verifier: verifier })
)

(define-read-only (is-trusted-contractor (contractor principal) (min-rating uint))
  (match (map-get? contractor-ratings { contractor: contractor })
    rating (>= (get rating rating) min-rating)
    false
  )
)

(define-read-only (is-trusted-verifier (verifier principal) (min-rating uint))
  (match (map-get? verifier-ratings { verifier: verifier })
    rating (>= (get rating rating) min-rating)
    false
  )
)

(define-data-var next-amendment-id uint u1)

(define-map milestone-amendments
  { amendment-id: uint }
  {
    project-id: uint,
    milestone-id: uint,
    proposer: principal,
    new-amount: (optional uint),
    new-deadline: (optional uint),
    new-description: (optional (string-ascii 100)),
    owner-approved: bool,
    contractor-approved: bool,
    verifier-approved: bool,
    status: (string-ascii 20),
    created-at: uint,
    executed-at: (optional uint)
  }
)

(define-public (propose-milestone-amendment (project-id uint) (milestone-id uint) (new-amount (optional uint)) (new-deadline (optional uint)) (new-description (optional (string-ascii 100))))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (amendment-id (var-get next-amendment-id))
  )
    (asserts! (or (is-eq tx-sender (get owner project)) (or (is-eq tx-sender (get contractor project)) (is-eq tx-sender (get verifier project)))) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATE)
    (asserts! (or (is-some new-amount) (or (is-some new-deadline) (is-some new-description))) ERR-INVALID-MILESTONE)
    
    (map-set milestone-amendments
      { amendment-id: amendment-id }
      {
        project-id: project-id,
        milestone-id: milestone-id,
        proposer: tx-sender,
        new-amount: new-amount,
        new-deadline: new-deadline,
        new-description: new-description,
        owner-approved: (is-eq tx-sender (get owner project)),
        contractor-approved: (is-eq tx-sender (get contractor project)),
        verifier-approved: (is-eq tx-sender (get verifier project)),
        status: "pending",
        created-at: stacks-block-height,
        executed-at: none
      }
    )
    
    (var-set next-amendment-id (+ amendment-id u1))
    (ok amendment-id)
  )
)

(define-public (approve-amendment (amendment-id uint))
  (let (
    (amendment (unwrap! (map-get? milestone-amendments { amendment-id: amendment-id }) ERR-NOT-FOUND))
    (project (unwrap! (map-get? projects { project-id: (get project-id amendment) }) ERR-NOT-FOUND))
    (is-owner (is-eq tx-sender (get owner project)))
    (is-contractor (is-eq tx-sender (get contractor project)))
    (is-verifier (is-eq tx-sender (get verifier project)))
  )
    (asserts! (or is-owner (or is-contractor is-verifier)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status amendment) "pending") ERR-INVALID-STATE)
    
    (let (
      (updated-amendment (merge amendment {
        owner-approved: (if is-owner true (get owner-approved amendment)),
        contractor-approved: (if is-contractor true (get contractor-approved amendment)),
        verifier-approved: (if is-verifier true (get verifier-approved amendment))
      }))
    )
      (if (and (get owner-approved updated-amendment) (and (get contractor-approved updated-amendment) (get verifier-approved updated-amendment)))
        (try! (execute-amendment amendment-id updated-amendment))
        (map-set milestone-amendments { amendment-id: amendment-id } updated-amendment)
      )
    )
    (ok true)
  )
)

(define-private (execute-amendment (amendment-id uint) (amendment {project-id: uint, milestone-id: uint, proposer: principal, new-amount: (optional uint), new-deadline: (optional uint), new-description: (optional (string-ascii 100)), owner-approved: bool, contractor-approved: bool, verifier-approved: bool, status: (string-ascii 20), created-at: uint, executed-at: (optional uint)}))
  (let (
    (milestone (unwrap! (map-get? milestones { project-id: (get project-id amendment), milestone-id: (get milestone-id amendment) }) ERR-NOT-FOUND))
    (updated-milestone (merge milestone {
      amount: (default-to (get amount milestone) (get new-amount amendment)),
      deadline: (default-to (get deadline milestone) (get new-deadline amendment)),
      description: (default-to (get description milestone) (get new-description amendment))
    }))
  )
    (map-set milestones { project-id: (get project-id amendment), milestone-id: (get milestone-id amendment) } updated-milestone)
    (map-set milestone-amendments
      { amendment-id: amendment-id }
      (merge amendment { status: "executed", executed-at: (some stacks-block-height) })
    )
    (ok true)
  )
)

(define-read-only (get-amendment (amendment-id uint))
  (map-get? milestone-amendments { amendment-id: amendment-id })
)

(define-read-only (get-next-amendment-id)
  (var-get next-amendment-id)
)

(define-map milestone-bonds
  { project-id: uint, milestone-id: uint }
  {
    contractor: principal,
    bond-amount: uint,
    staked-at: uint,
    status: (string-ascii 20)
  }
)

(define-public (stake-performance-bond (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (required-bond (/ (* (get amount milestone) MIN-BOND-PERCENTAGE) u100))
  )
    (asserts! (is-eq tx-sender (get contractor project)) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? milestone-bonds { project-id: project-id, milestone-id: milestone-id })) ERR-BOND-EXISTS)
    (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATE)
    
    (try! (stx-transfer? required-bond tx-sender (as-contract tx-sender)))
    
    (map-set milestone-bonds
      { project-id: project-id, milestone-id: milestone-id }
      {
        contractor: tx-sender,
        bond-amount: required-bond,
        staked-at: stacks-block-height,
        status: "active"
      }
    )
    (ok required-bond)
  )
)

(define-public (return-performance-bond (project-id uint) (milestone-id uint))
  (let (
    (bond (unwrap! (map-get? milestone-bonds { project-id: project-id, milestone-id: milestone-id }) ERR-NO-BOND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get status bond) "active") ERR-BOND-LOCKED)
    (asserts! (is-eq (get status milestone) "paid") ERR-INVALID-STATE)
    
    (try! (as-contract (stx-transfer? (get bond-amount bond) tx-sender (get contractor bond))))
    
    (map-set milestone-bonds
      { project-id: project-id, milestone-id: milestone-id }
      (merge bond { status: "returned" })
    )
    (ok true)
  )
)

(define-public (forfeit-performance-bond (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (bond (unwrap! (map-get? milestone-bonds { project-id: project-id, milestone-id: milestone-id }) ERR-NO-BOND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status bond) "active") ERR-BOND-LOCKED)
    (asserts! (or (> stacks-block-height (get deadline milestone)) (is-eq (get status milestone) "rejected")) ERR-INVALID-STATE)
    
    (try! (as-contract (stx-transfer? (get bond-amount bond) tx-sender (get owner project))))
    
    (map-set milestone-bonds
      { project-id: project-id, milestone-id: milestone-id }
      (merge bond { status: "forfeited" })
    )
    (ok true)
  )
)

(define-read-only (get-performance-bond (project-id uint) (milestone-id uint))
  (map-get? milestone-bonds { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (calculate-required-bond (project-id uint) (milestone-id uint))
  (match (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
    milestone (ok (/ (* (get amount milestone) MIN-BOND-PERCENTAGE) u100))
    ERR-NOT-FOUND
  )
)