;; title: freelance_milestone_payment_system
;; version: 1.0.0
;; summary: Smart contract for Freelance Milestone Payment System

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-MILESTONE-LOCKED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-INVALID-RECIPIENT (err u106))
(define-constant ERR-DISPUTED (err u107))

;; Data structures
(define-map projects
  { project-id: uint }
  {
    client: principal,
    freelancer: principal,
    total-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    title: (string-ascii 64),
    description: (string-ascii 256),
    amount: uint,
    status: (string-ascii 20),
    due-date: uint,
    created-at: uint,
    completed-at: (optional uint)
  }
)

(define-map escrow-balances
  { project-id: uint }
  { balance: uint }
)

(define-map disputes
  { project-id: uint, milestone-id: uint }
  {
    initiator: principal,
    reason: (string-ascii 256),
    created-at: uint,
    resolved: bool
  }
)

(define-map next-milestone-id
  { project-id: uint }
  { milestone-id: uint }
)

(define-data-var next-project-id uint u0)
(define-data-var contract-owner principal tx-sender)

;; Create a new freelance project
(define-public (create-project (freelancer principal) (total-amount uint))
  (let ((project-id (var-get next-project-id)))
    (asserts! (> total-amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    (map-set projects
      { project-id: project-id }
      {
        client: tx-sender,
        freelancer: freelancer,
        total-amount: total-amount,
        status: "active",
        created-at: burn-block-height,
        completed-at: none
      }
    )
    (map-set escrow-balances
      { project-id: project-id }
      { balance: total-amount }
    )
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Add a milestone to a project
(define-public (add-milestone (project-id uint) (title (string-ascii 64)) (description (string-ascii 256)) (amount uint) (due-date uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone-id (default-to u0 (get milestone-id (map-get? next-milestone-id { project-id: project-id }))))
  )
    (asserts! (is-eq tx-sender (get client project)) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status project) "active") ERR-INVALID-STATUS)
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      {
        title: title,
        description: description,
        amount: amount,
        status: "pending",
        due-date: due-date,
        created-at: burn-block-height,
        completed-at: none
      }
    )
    (map-set next-milestone-id { project-id: project-id } { milestone-id: (+ milestone-id u1) })
    (ok milestone-id)
  )
)

;; Complete a milestone and release payment
(define-public (complete-milestone (project-id uint) (milestone-id uint))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (escrow (unwrap! (map-get? escrow-balances { project-id: project-id }) ERR-NOT-FOUND))
    (dispute (map-get? disputes { project-id: project-id, milestone-id: milestone-id }))
  )
    (asserts! (is-eq tx-sender (get client project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATUS)
    (asserts! (is-none dispute) ERR-DISPUTED)
    (asserts! (>= (get balance escrow) (get amount milestone)) ERR-INSUFFICIENT-FUNDS)
    (try! (as-contract (stx-transfer? (get amount milestone) (as-contract tx-sender) (get freelancer project))))
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { status: "completed", completed-at: (some burn-block-height) })
    )
    (map-set escrow-balances
      { project-id: project-id }
      { balance: (- (get balance escrow) (get amount milestone)) }
    )
    (ok true)
  )
)

;; Initiate a dispute on a milestone
(define-public (initiate-dispute (project-id uint) (milestone-id uint) (reason (string-ascii 256)))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (or (is-eq tx-sender (get client project)) (is-eq tx-sender (get freelancer project))) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status milestone) "pending") ERR-INVALID-STATUS)
    (map-set disputes
      { project-id: project-id, milestone-id: milestone-id }
      {
        initiator: tx-sender,
        reason: reason,
        created-at: burn-block-height,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Resolve a dispute (contract owner only)
(define-public (resolve-dispute (project-id uint) (milestone-id uint) (payment-to-freelancer bool))
  (let (
    (project (unwrap! (map-get? projects { project-id: project-id }) ERR-NOT-FOUND))
    (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (dispute (unwrap! (map-get? disputes { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    (escrow (unwrap! (map-get? escrow-balances { project-id: project-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get resolved dispute) false) ERR-INVALID-STATUS)
    (if payment-to-freelancer
      (try! (as-contract (stx-transfer? (get amount milestone) (as-contract tx-sender) (get freelancer project))))
      true
    )
    (map-set disputes
      { project-id: project-id, milestone-id: milestone-id }
      (merge dispute { resolved: true })
    )
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { status: "resolved", completed-at: (some burn-block-height) })
    )
    (ok true)
  )
)
