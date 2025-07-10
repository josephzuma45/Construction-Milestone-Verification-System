(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATE (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-MILESTONE-NOT-READY (err u105))
(define-constant ERR-INVALID-MILESTONE (err u106))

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
