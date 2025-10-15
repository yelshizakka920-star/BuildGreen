;; BuildGreen DAO Crowdfunding Contract
;; Manages eco-friendly construction project funding campaigns

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-FUNDING-CLOSED (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-DEADLINE-PASSED (err u104))
(define-constant ERR-GOAL-NOT-REACHED (err u105))
(define-constant ERR-ALREADY-REFUNDED (err u106))
(define-constant ERR-MILESTONE-NOT-FOUND (err u107))
(define-constant ERR-MILESTONE-ALREADY-COMPLETED (err u108))
(define-constant ERR-INVALID-AMOUNT (err u109))
(define-constant ERR-PROJECT-ALREADY-EXISTS (err u110))

;; Data Variables
(define-data-var project-counter uint u0)
(define-data-var platform-fee-percent uint u5) ;; 5% platform fee
(define-data-var min-project-duration uint u144) ;; Minimum 144 blocks (~24 hours)

;; Project Status Constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-FUNDED u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-FAILED u4)
(define-constant STATUS-CANCELLED u5)

;; Data Maps
(define-map projects
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    current-funding: uint,
    deadline: uint,
    status: uint,
    eco-certification: (string-ascii 50),
    milestones-completed: uint,
    total-milestones: uint,
    funds-released: uint,
    creation-block: uint
  }
)

(define-map project-contributions
  { project-id: uint, contributor: principal }
  { amount: uint, refunded: bool }
)

(define-map contributor-totals
  { project-id: uint, contributor: principal }
  uint
)

(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    funding-percent: uint,
    completed: bool,
    completion-block: uint
  }
)

;; Public Functions

;; Create a new eco-construction project
(define-public (create-project 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-goal uint)
  (duration uint)
  (eco-certification (string-ascii 50))
  (total-milestones uint))
  (let
    (
      (project-id (+ (var-get project-counter) u1))
      (deadline (+ burn-block-height duration))
    )
    (asserts! (>= duration (var-get min-project-duration)) ERR-INVALID-AMOUNT)
    (asserts! (> funding-goal u0) ERR-INVALID-AMOUNT)
    (asserts! (> total-milestones u0) ERR-INVALID-AMOUNT)
    (asserts! (<= total-milestones u10) ERR-INVALID-AMOUNT) ;; Max 10 milestones
    
    (map-set projects project-id
      {
        creator: tx-sender,
        title: title,
        description: description,
        funding-goal: funding-goal,
        current-funding: u0,
        deadline: deadline,
        status: STATUS-ACTIVE,
        eco-certification: eco-certification,
        milestones-completed: u0,
        total-milestones: total-milestones,
        funds-released: u0,
        creation-block: burn-block-height
      }
    )
    
    ;; Initialize default milestones
    (let ((milestone-result (setup-default-milestones project-id total-milestones)))
      (var-set project-counter project-id)
      (ok project-id)
    )
  )
)

;; Contribute STX to a project
(define-public (contribute-funds (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (current-contribution (default-to u0 (map-get? contributor-totals { project-id: project-id, contributor: tx-sender })))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status project) STATUS-ACTIVE) ERR-FUNDING-CLOSED)
    (asserts! (<= burn-block-height (get deadline project)) ERR-DEADLINE-PASSED)
    
    ;; Transfer STX from contributor to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set projects project-id
      (merge project { current-funding: (+ (get current-funding project) amount) })
    )
    
    ;; Record contribution
    (map-set project-contributions
      { project-id: project-id, contributor: tx-sender }
      { amount: amount, refunded: false }
    )
    
    ;; Update contributor total
    (map-set contributor-totals
      { project-id: project-id, contributor: tx-sender }
      (+ current-contribution amount)
    )
    
    ;; Check if funding goal reached
    (if (>= (+ (get current-funding project) amount) (get funding-goal project))
      (begin
        (map-set projects project-id
          (merge project { 
            status: STATUS-FUNDED,
            current-funding: (+ (get current-funding project) amount)
          })
        )
        (ok true)
      )
      (ok false)
    )
  )
)

;; Complete a project milestone (only project creator)
(define-public (complete-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (milestone (unwrap! (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator project)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR-MILESTONE-ALREADY-COMPLETED)
    (asserts! (>= (get status project) STATUS-FUNDED) ERR-FUNDING-CLOSED)
    
    ;; Mark milestone as completed
    (map-set project-milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { 
        completed: true,
        completion-block: burn-block-height
      })
    )
    
    ;; Update project milestones completed count
    (map-set projects project-id
      (merge project { 
        milestones-completed: (+ (get milestones-completed project) u1)
      })
    )
    
    ;; Release funds for this milestone
    (try! (release-milestone-funds project-id milestone-id))
    
    ;; Check if all milestones completed
    (if (is-eq (+ (get milestones-completed project) u1) (get total-milestones project))
      (begin
        (map-set projects project-id
          (merge project { 
            status: STATUS-COMPLETED,
            milestones-completed: (+ (get milestones-completed project) u1)
          })
        )
        (ok true)
      )
      (ok false)
    )
  )
)

;; Request refund if project failed to reach funding goal
(define-public (request-refund (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (contribution (unwrap! (map-get? project-contributions { project-id: project-id, contributor: tx-sender }) ERR-INSUFFICIENT-FUNDS))
    )
    (asserts! (> burn-block-height (get deadline project)) ERR-DEADLINE-PASSED)
    (asserts! (< (get current-funding project) (get funding-goal project)) ERR-GOAL-NOT-REACHED)
    (asserts! (not (get refunded contribution)) ERR-ALREADY-REFUNDED)
    
    ;; Mark as refunded
    (map-set project-contributions
      { project-id: project-id, contributor: tx-sender }
      (merge contribution { refunded: true })
    )
    
    ;; Transfer refund
    (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender))
  )
)

;; Update project status (only creator)
(define-public (update-project-status (project-id uint) (new-status uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator project)) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-CANCELLED) ERR-INVALID-AMOUNT)
    
    (map-set projects project-id
      (merge project { status: new-status })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get project information
(define-read-only (get-project-info (project-id uint))
  (map-get? projects project-id)
)

;; Get project contribution by contributor
(define-read-only (get-contribution (project-id uint) (contributor principal))
  (map-get? project-contributions { project-id: project-id, contributor: contributor })
)

;; Get milestone information
(define-read-only (get-milestone-info (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

;; Get current project counter
(define-read-only (get-project-counter)
  (var-get project-counter)
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (var-get platform-fee-percent)
)

;; Check if project is active and accepting funds
(define-read-only (is-project-active (project-id uint))
  (match (map-get? projects project-id)
    project (and 
              (is-eq (get status project) STATUS-ACTIVE)
              (<= burn-block-height (get deadline project))
            )
    false
  )
)

;; Get contributor total for a project
(define-read-only (get-contributor-total (project-id uint) (contributor principal))
  (default-to u0 (map-get? contributor-totals { project-id: project-id, contributor: contributor }))
)

;; Private Functions

;; Setup default milestones for a project
(define-private (setup-default-milestones (project-id uint) (total-milestones uint))
  (let
    (
      (milestone-percent (/ u100 total-milestones))
    )
    (begin
      (map-set project-milestones
        { project-id: project-id, milestone-id: u1 }
        {
          description: "Planning and Permits",
          funding-percent: milestone-percent,
          completed: false,
          completion-block: u0
        }
      )
      (if (> total-milestones u1)
        (map-set project-milestones
          { project-id: project-id, milestone-id: u2 }
          {
            description: "Foundation and Structure",
            funding-percent: milestone-percent,
            completed: false,
            completion-block: u0
          }
        )
        true
      )
      (if (> total-milestones u2)
        (map-set project-milestones
          { project-id: project-id, milestone-id: u3 }
          {
            description: "Construction Progress",
            funding-percent: milestone-percent,
            completed: false,
            completion-block: u0
          }
        )
        true
      )
      (ok true)
    )
  )
)


;; Release funds for completed milestone
(define-private (release-milestone-funds (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
      (milestone (unwrap! (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id }) ERR-MILESTONE-NOT-FOUND))
      (release-amount (/ (* (get current-funding project) (get funding-percent milestone)) u100))
      (platform-fee (/ (* release-amount (var-get platform-fee-percent)) u100))
      (creator-amount (- release-amount platform-fee))
    )
    ;; Transfer funds to project creator
    (try! (as-contract (stx-transfer? creator-amount tx-sender (get creator project))))
    
    ;; Update funds released
    (map-set projects project-id
      (merge project { 
        funds-released: (+ (get funds-released project) creator-amount)
      })
    )
    
    (ok creator-amount)
  )
)

