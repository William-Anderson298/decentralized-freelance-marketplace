;; title: freelance-project-escrow
;; version: 1.0.0
;; summary: Freelance marketplace with escrow, milestones, and dispute resolution
;; description: Zero-fee platform for project management, skill verification,
;;              milestone payments, community arbitration, and reputation tracking

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-BID-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-BID (err u103))
(define-constant ERR-PROJECT-STARTED (err u104))
(define-constant ERR-INVALID-STATUS (err u105))
(define-constant ERR-MILESTONE-NOT-FOUND (err u106))
(define-constant ERR-INSUFFICIENT-FUNDS (err u107))
(define-constant ERR-DISPUTE-EXISTS (err u108))

;; Status constants
(define-constant STATUS-OPEN u1)
(define-constant STATUS-ASSIGNED u2)
(define-constant STATUS-IN-PROGRESS u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-DISPUTED u5)
(define-constant STATUS-CANCELLED u6)

;; data vars
(define-data-var project-counter uint u0)
(define-data-var bid-counter uint u0)
(define-data-var milestone-counter uint u0)
(define-data-var dispute-counter uint u0)
(define-data-var total-projects uint u0)

;; data maps
(define-map projects
  { project-id: uint }
  {
    client: principal,
    title: (string-utf8 100),
    description: (string-utf8 500),
    budget: uint,
    assigned-freelancer: (optional principal),
    status: uint,
    created-at: uint,
    deadline: uint,
    escrow-amount: uint
  }
)

(define-map bids
  { bid-id: uint }
  {
    project-id: uint,
    freelancer: principal,
    amount: uint,
    proposal: (string-utf8 500),
    delivery-time: uint,
    accepted: bool,
    submitted-at: uint
  }
)

(define-map milestones
  { milestone-id: uint }
  {
    project-id: uint,
    description: (string-utf8 300),
    payment: uint,
    completed: bool,
    approved: bool,
    completed-at: uint
  }
)

(define-map disputes
  { dispute-id: uint }
  {
    project-id: uint,
    raised-by: principal,
    reason: (string-utf8 500),
    votes-for-client: uint,
    votes-for-freelancer: uint,
    resolved: bool,
    resolution: (optional (string-utf8 200)),
    created-at: uint
  }
)

(define-map freelancer-reputation
  { freelancer: principal }
  {
    completed-projects: uint,
    total-earned: uint,
    average-rating: uint,
    disputes-lost: uint
  }
)

(define-map client-reputation
  { client: principal }
  {
    posted-projects: uint,
    completed-projects: uint,
    average-rating: uint,
    disputes-lost: uint
  }
)

(define-map arbitrators
  { arbitrator: principal }
  { authorized: bool, cases-resolved: uint }
)

;; private functions
(define-private (is-project-client (project-id uint) (caller principal))
  (let ((project (unwrap! (map-get? projects { project-id: project-id }) false)))
    (is-eq caller (get client project))
  )
)

(define-private (is-assigned-freelancer (project-id uint) (caller principal))
  (let ((project (unwrap! (map-get? projects { project-id: project-id }) false)))
    (match (get assigned-freelancer project)
      freelancer (is-eq caller freelancer)
      false
    )
  )
)

(define-private (is-arbitrator (caller principal))
  (default-to false (get authorized (map-get? arbitrators { arbitrator: caller })))
)

;; public functions
(define-public (create-project
  (title (string-utf8 100))
  (description (string-utf8 500))
  (budget uint)
  (deadline uint)
)
  (let (
    (project-id (+ (var-get project-counter) u1))
  )
    (asserts! (> budget u0) ERR-INSUFFICIENT-FUNDS)
    (asserts! (> deadline stacks-block-height) ERR-INVALID-STATUS)
    
    (map-set projects
      { project-id: project-id }
      {
        client: tx-sender,
        title: title,
        description: description,
        budget: budget,
        assigned-freelancer: none,
        status: STATUS-OPEN,
        created-at: stacks-block-height,
        deadline: deadline,
        escrow-amount: u0
      }
    )
    
    (let ((client-rep (default-to { posted-projects: u0, completed-projects: u0, average-rating: u0, disputes-lost: u0 } (map-get? client-reputation { client: tx-sender }))))
      (map-set client-reputation
        { client: tx-sender }
        (merge client-rep { posted-projects: (+ (get posted-projects client-rep) u1) })
      )
    )
    
    (var-set project-counter project-id)
    (ok project-id)
  )
)

(define-public (submit-bid
  (project-id uint)
  (amount uint)
  (proposal (string-utf8 500))
  (delivery-time uint)
)
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    (bid-id (+ (var-get bid-counter) u1))
  )
    (asserts! (is-eq (get status project) STATUS-OPEN) ERR-PROJECT-STARTED)
    (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
    
    (map-set bids
      { bid-id: bid-id }
      {
        project-id: project-id,
        freelancer: tx-sender,
        amount: amount,
        proposal: proposal,
        delivery-time: delivery-time,
        accepted: false,
        submitted-at: stacks-block-height
      }
    )
    
    (var-set bid-counter bid-id)
    (ok bid-id)
  )
)

(define-public (accept-bid (bid-id uint))
  (let (
    (bid (unwrap! (map-get? bids { bid-id: bid-id }) ERR-BID-NOT-FOUND))
    (project (unwrap! (map-get? projects { project-id: (get project-id bid) }) ERR-PROJECT-NOT-FOUND))
  )
    (asserts! (is-project-client (get project-id bid) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-OPEN) ERR-PROJECT-STARTED)
    
    (map-set bids
      { bid-id: bid-id }
      (merge bid { accepted: true })
    )
    
    (map-set projects
      { project-id: (get project-id bid) }
      (merge project {
        assigned-freelancer: (some (get freelancer bid)),
        status: STATUS-ASSIGNED,
        escrow-amount: (get amount bid)
      })
    )
    
    (ok true)
  )
)

(define-public (start-project (project-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
  )
    (asserts! (is-assigned-freelancer project-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-ASSIGNED) ERR-INVALID-STATUS)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: STATUS-IN-PROGRESS })
    )
    
    (ok true)
  )
)

(define-public (add-milestone
  (project-id uint)
  (description (string-utf8 300))
  (payment uint)
)
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    (milestone-id (+ (var-get milestone-counter) u1))
  )
    (asserts! (is-project-client project-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq (get status project) STATUS-ASSIGNED) (is-eq (get status project) STATUS-IN-PROGRESS)) ERR-INVALID-STATUS)
    
    (map-set milestones
      { milestone-id: milestone-id }
      {
        project-id: project-id,
        description: description,
        payment: payment,
        completed: false,
        approved: false,
        completed-at: u0
      }
    )
    
    (var-set milestone-counter milestone-id)
    (ok milestone-id)
  )
)

(define-public (complete-milestone (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
    (project (unwrap! (map-get? projects { project-id: (get project-id milestone) }) ERR-PROJECT-NOT-FOUND))
  )
    (asserts! (is-assigned-freelancer (get project-id milestone) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR-INVALID-STATUS)
    
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone {
        completed: true,
        completed-at: stacks-block-height
      })
    )
    
    (ok true)
  )
)

(define-public (approve-milestone (milestone-id uint))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
    (project (unwrap! (map-get? projects { project-id: (get project-id milestone) }) ERR-PROJECT-NOT-FOUND))
    (freelancer (unwrap! (get assigned-freelancer project) ERR-NOT-AUTHORIZED))
  )
    (asserts! (is-project-client (get project-id milestone) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get completed milestone) ERR-INVALID-STATUS)
    (asserts! (not (get approved milestone)) ERR-INVALID-STATUS)
    
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone { approved: true })
    )
    
    (let ((freelancer-rep (default-to { completed-projects: u0, total-earned: u0, average-rating: u0, disputes-lost: u0 } (map-get? freelancer-reputation { freelancer: freelancer }))))
      (map-set freelancer-reputation
        { freelancer: freelancer }
        (merge freelancer-rep { total-earned: (+ (get total-earned freelancer-rep) (get payment milestone)) })
      )
    )
    
    (ok true)
  )
)

(define-public (complete-project (project-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    (freelancer (unwrap! (get assigned-freelancer project) ERR-NOT-AUTHORIZED))
  )
    (asserts! (is-project-client project-id tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: STATUS-COMPLETED })
    )
    
    (let ((freelancer-rep (default-to { completed-projects: u0, total-earned: u0, average-rating: u0, disputes-lost: u0 } (map-get? freelancer-reputation { freelancer: freelancer }))))
      (map-set freelancer-reputation
        { freelancer: freelancer }
        (merge freelancer-rep { completed-projects: (+ (get completed-projects freelancer-rep) u1) })
      )
    )
    
    (let ((client-rep (default-to { posted-projects: u0, completed-projects: u0, average-rating: u0, disputes-lost: u0 } (map-get? client-reputation { client: tx-sender }))))
      (map-set client-reputation
        { client: tx-sender }
        (merge client-rep { completed-projects: (+ (get completed-projects client-rep) u1) })
      )
    )
    
    (var-set total-projects (+ (var-get total-projects) u1))
    (ok true)
  )
)

(define-public (raise-dispute (project-id uint) (reason (string-utf8 500)))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    (dispute-id (+ (var-get dispute-counter) u1))
  )
    (asserts! (or (is-project-client project-id tx-sender) (is-assigned-freelancer project-id tx-sender)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    
    (map-set projects
      { project-id: project-id }
      (merge project { status: STATUS-DISPUTED })
    )
    
    (map-set disputes
      { dispute-id: dispute-id }
      {
        project-id: project-id,
        raised-by: tx-sender,
        reason: reason,
        votes-for-client: u0,
        votes-for-freelancer: u0,
        resolved: false,
        resolution: none,
        created-at: stacks-block-height
      }
    )
    
    (var-set dispute-counter dispute-id)
    (ok dispute-id)
  )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-utf8 200)) (in-favor-of-client bool))
  (let (
    (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR-DISPUTE-EXISTS))
    (project (unwrap! (map-get? projects { project-id: (get project-id dispute) }) ERR-PROJECT-NOT-FOUND))
  )
    (asserts! (is-arbitrator tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved dispute)) ERR-INVALID-STATUS)
    
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        resolved: true,
        resolution: (some resolution)
      })
    )
    
    (map-set projects
      { project-id: (get project-id dispute) }
      (merge project { status: (if in-favor-of-client STATUS-CANCELLED STATUS-COMPLETED) })
    )
    
    (let ((arb-data (default-to { authorized: false, cases-resolved: u0 } (map-get? arbitrators { arbitrator: tx-sender }))))
      (map-set arbitrators
        { arbitrator: tx-sender }
        (merge arb-data { cases-resolved: (+ (get cases-resolved arb-data) u1) })
      )
    )
    
    (ok true)
  )
)

(define-public (add-arbitrator (arbitrator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set arbitrators { arbitrator: arbitrator } { authorized: true, cases-resolved: u0 })
    (ok true)
  )
)

;; read only functions
(define-read-only (get-project (project-id uint))
  (ok (map-get? projects { project-id: project-id }))
)

(define-read-only (get-bid (bid-id uint))
  (ok (map-get? bids { bid-id: bid-id }))
)

(define-read-only (get-milestone (milestone-id uint))
  (ok (map-get? milestones { milestone-id: milestone-id }))
)

(define-read-only (get-dispute (dispute-id uint))
  (ok (map-get? disputes { dispute-id: dispute-id }))
)

(define-read-only (get-freelancer-reputation (freelancer principal))
  (ok (map-get? freelancer-reputation { freelancer: freelancer }))
)

(define-read-only (get-client-reputation (client principal))
  (ok (map-get? client-reputation { client: client }))
)

(define-read-only (get-project-count)
  (ok (var-get project-counter))
)

(define-read-only (get-total-completed)
  (ok (var-get total-projects))
)

(define-read-only (is-authorized-arbitrator (arbitrator principal))
  (ok (is-arbitrator arbitrator))
)

