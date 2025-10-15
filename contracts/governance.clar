;; BuildGreen DAO Governance Contract
;; Manages DAO membership, proposals, and voting for eco-construction projects

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-NOT-MEMBER (err u201))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u202))
(define-constant ERR-VOTING-CLOSED (err u203))
(define-constant ERR-ALREADY-VOTED (err u204))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u205))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u206))
(define-constant ERR-PROPOSAL-NOT-PASSED (err u207))
(define-constant ERR-INVALID-VOTING-PERIOD (err u208))
(define-constant ERR-MEMBER-ALREADY-EXISTS (err u209))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u210))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var member-counter uint u0)
(define-data-var min-voting-period uint u144) ;; Minimum 144 blocks (~24 hours)
(define-data-var max-voting-period uint u4320) ;; Maximum 4320 blocks (~30 days)
(define-data-var quorum-threshold uint u25) ;; 25% of members need to vote
(define-data-var approval-threshold uint u51) ;; 51% approval needed

;; Proposal Types
(define-constant PROPOSAL-PROJECT-APPROVAL u1)
(define-constant PROPOSAL-POLICY-CHANGE u2)
(define-constant PROPOSAL-FUND-ALLOCATION u3)
(define-constant PROPOSAL-MEMBER-ACTION u4)

;; Member Tiers
(define-constant TIER-NEWCOMER u1)  ;; 0-99 reputation
(define-constant TIER-CONTRIBUTOR u2) ;; 100-499 reputation
(define-constant TIER-LEADER u3)    ;; 500-999 reputation
(define-constant TIER-EXPERT u4)    ;; 1000+ reputation

;; Data Maps
(define-map members
  principal
  {
    reputation: uint,
    join-block: uint,
    projects-created: uint,
    votes-cast: uint,
    tier: uint,
    active: bool
  }
)

(define-map proposals
  uint
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: uint,
    target-amount: uint,
    target-address: (optional principal),
    start-block: uint,
    end-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-voters: uint,
    executed: bool,
    passed: bool
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint, block-height: uint }
)

(define-map member-voting-power
  principal
  uint
)

;; Public Functions

;; Register as a DAO member
(define-public (register-member)
  (let
    (
      (existing-member (map-get? members tx-sender))
    )
    (asserts! (is-none existing-member) ERR-MEMBER-ALREADY-EXISTS)
    
    (map-set members tx-sender
      {
        reputation: u10, ;; Starting reputation
        join-block: burn-block-height,
        projects-created: u0,
        votes-cast: u0,
        tier: TIER-NEWCOMER,
        active: true
      }
    )
    
    ;; Calculate initial voting power
    (map-set member-voting-power tx-sender (calculate-voting-power tx-sender))
    
    (var-set member-counter (+ (var-get member-counter) u1))
    (ok (var-get member-counter))
  )
)

;; Create a new governance proposal
(define-public (create-proposal
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type uint)
  (target-amount uint)
  (target-address (optional principal))
  (voting-period uint))
  (let
    (
      (proposal-id (+ (var-get proposal-counter) u1))
      (member-info (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER))
      (end-block (+ burn-block-height voting-period))
    )
    (asserts! (get active member-info) ERR-NOT-MEMBER)
    (asserts! (>= voting-period (var-get min-voting-period)) ERR-INVALID-VOTING-PERIOD)
    (asserts! (<= voting-period (var-get max-voting-period)) ERR-INVALID-VOTING-PERIOD)
    (asserts! (<= proposal-type PROPOSAL-MEMBER-ACTION) ERR-INVALID-PROPOSAL-TYPE)
    (asserts! (>= (get reputation member-info) u50) ERR-INSUFFICIENT-REPUTATION) ;; Min reputation to create proposals
    
    (map-set proposals proposal-id
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        target-amount: target-amount,
        target-address: target-address,
        start-block: burn-block-height,
        end-block: end-block,
        votes-for: u0,
        votes-against: u0,
        total-voters: u0,
        executed: false,
        passed: false
      }
    )
    
    ;; Update member statistics
    (map-set members tx-sender
      (merge member-info {
        reputation: (+ (get reputation member-info) u5) ;; Bonus for creating proposals
      })
    )
    
    (var-set proposal-counter proposal-id)
    (ok proposal-id)
  )
)

;; Cast vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (member-info (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER))
      (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
      (voting-power (calculate-voting-power tx-sender))
    )
    (asserts! (get active member-info) ERR-NOT-MEMBER)
    (asserts! (<= burn-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    
    ;; Record the vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: vote,
        voting-power: voting-power,
        block-height: burn-block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals proposal-id
      (merge proposal {
        votes-for: (if vote (+ (get votes-for proposal) voting-power) (get votes-for proposal)),
        votes-against: (if vote (get votes-against proposal) (+ (get votes-against proposal) voting-power)),
        total-voters: (+ (get total-voters proposal) u1)
      })
    )
    
    ;; Update member statistics
    (map-set members tx-sender
      (merge member-info {
        votes-cast: (+ (get votes-cast member-info) u1),
        reputation: (+ (get reputation member-info) u1) ;; Small bonus for voting
      })
    )
    
    ;; Update voting power
    (map-set member-voting-power tx-sender (calculate-voting-power tx-sender))
    
    (ok true)
  )
)

;; Execute a passed proposal
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (member-info (unwrap! (map-get? members tx-sender) ERR-NOT-MEMBER))
    )
    (asserts! (get active member-info) ERR-NOT-MEMBER)
    (asserts! (> burn-block-height (get end-block proposal)) ERR-VOTING-CLOSED)
    (asserts! (not (get executed proposal)) ERR-PROPOSAL-ALREADY-EXECUTED)
    
    ;; Check if proposal passed
    (let
      (
        (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
        (total-members (var-get member-counter))
        (quorum-met (>= (* (get total-voters proposal) u100) (* total-members (var-get quorum-threshold))))
        (approval-met (>= (* (get votes-for proposal) u100) (* total-votes (var-get approval-threshold))))
        (proposal-passed (and quorum-met approval-met))
      )
      
      (asserts! proposal-passed ERR-PROPOSAL-NOT-PASSED)
      
      ;; Mark proposal as executed and passed
      (map-set proposals proposal-id
        (merge proposal {
          executed: true,
          passed: true
        })
      )
      
      ;; Execute proposal-specific actions
      (let ((action-result (execute-proposal-action proposal-id proposal)))
      
        ;; Reward proposer
        (let
          (
            (proposer-info (unwrap! (map-get? members (get proposer proposal)) ERR-NOT-MEMBER))
          )
          (map-set members (get proposer proposal)
            (merge proposer-info {
              reputation: (+ (get reputation proposer-info) u20) ;; Bonus for successful proposal
            })
          )
          (ok true)
        )
      )
    )
  )
)

;; Update member reputation (only for contract owner initially)
(define-public (update-member-reputation (member principal) (new-reputation uint))
  (let
    (
      (member-info (unwrap! (map-get? members member) ERR-NOT-MEMBER))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set members member
      (merge member-info {
        reputation: new-reputation,
        tier: (get-member-tier new-reputation)
      })
    )
    
    ;; Update voting power
    (map-set member-voting-power member (calculate-voting-power member))
    
    (ok true)
  )
)

;; Read-only Functions

;; Get member information
(define-read-only (get-member-info (member principal))
  (map-get? members member)
)

;; Get proposal information
(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get vote information
(define-read-only (get-vote-info (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

;; Get member voting power
(define-read-only (get-voting-power (member principal))
  (default-to u0 (map-get? member-voting-power member))
)

;; Get current proposal counter
(define-read-only (get-proposal-counter)
  (var-get proposal-counter)
)

;; Get current member counter
(define-read-only (get-member-counter)
  (var-get member-counter)
)

;; Check if member can create proposals
(define-read-only (can-create-proposal (member principal))
  (match (map-get? members member)
    member-info (and 
                  (get active member-info)
                  (>= (get reputation member-info) u50)
                )
    false
  )
)

;; Check if proposal is active for voting
(define-read-only (is-proposal-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal (and 
               (<= burn-block-height (get end-block proposal))
               (not (get executed proposal))
             )
    false
  )
)

;; Get member tier based on reputation
(define-read-only (get-member-tier (reputation uint))
  (if (>= reputation u1000)
    TIER-EXPERT
    (if (>= reputation u500)
      TIER-LEADER
      (if (>= reputation u100)
        TIER-CONTRIBUTOR
        TIER-NEWCOMER
      )
    )
  )
)

;; Private Functions

;; Calculate voting power based on reputation and membership duration
(define-private (calculate-voting-power (member principal))
  (match (map-get? members member)
    member-info
    (let
      (
        (base-power u100) ;; Base 100 voting power
        (reputation-multiplier (/ (get reputation member-info) u50)) ;; +1 per 50 reputation
        (membership-bonus (/ (- burn-block-height (get join-block member-info)) u1000)) ;; +1 per 1000 blocks
        (tier-bonus (if (is-eq (get tier member-info) TIER-NEWCOMER) u0
                     (if (is-eq (get tier member-info) TIER-CONTRIBUTOR) u25
                      (if (is-eq (get tier member-info) TIER-LEADER) u50
                       (if (is-eq (get tier member-info) TIER-EXPERT) u100 u0)))))
      )
      (+ base-power reputation-multiplier membership-bonus tier-bonus)
    )
    u0
  )
)

;; Execute proposal-specific actions
(define-private (execute-proposal-action (proposal-id uint) (proposal-data {proposer: principal, title: (string-ascii 100), description: (string-ascii 500), proposal-type: uint, target-amount: uint, target-address: (optional principal), start-block: uint, end-block: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, passed: bool}))
  (let
    (
      (proposal-type (get proposal-type proposal-data))
    )
    ;; Handle different proposal types
    (if (is-eq proposal-type PROPOSAL-PROJECT-APPROVAL)
      (handle-project-approval proposal-data)
      (if (is-eq proposal-type PROPOSAL-POLICY-CHANGE)
        (handle-policy-change proposal-data)
        (if (is-eq proposal-type PROPOSAL-FUND-ALLOCATION)
          (handle-fund-allocation proposal-data)
          (if (is-eq proposal-type PROPOSAL-MEMBER-ACTION)
            (handle-member-action proposal-data)
            (ok true) ;; Unknown type, do nothing
          )
        )
      )
    )
  )
)

;; Handle project approval proposal
(define-private (handle-project-approval (proposal-data {proposer: principal, title: (string-ascii 100), description: (string-ascii 500), proposal-type: uint, target-amount: uint, target-address: (optional principal), start-block: uint, end-block: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, passed: bool}))
  ;; This would integrate with the crowdfunding contract to approve projects
  (ok true)
)

;; Handle policy change proposal
(define-private (handle-policy-change (proposal-data {proposer: principal, title: (string-ascii 100), description: (string-ascii 500), proposal-type: uint, target-amount: uint, target-address: (optional principal), start-block: uint, end-block: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, passed: bool}))
  ;; This would update DAO parameters based on the proposal
  (ok true)
)

;; Handle fund allocation proposal
(define-private (handle-fund-allocation (proposal-data {proposer: principal, title: (string-ascii 100), description: (string-ascii 500), proposal-type: uint, target-amount: uint, target-address: (optional principal), start-block: uint, end-block: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, passed: bool}))
  ;; This would allocate funds from the DAO treasury
  (match (get target-address proposal-data)
    recipient (ok true) ;; Would transfer funds to recipient
    (ok true) ;; No recipient specified
  )
)

;; Handle member action proposal
(define-private (handle-member-action (proposal-data {proposer: principal, title: (string-ascii 100), description: (string-ascii 500), proposal-type: uint, target-amount: uint, target-address: (optional principal), start-block: uint, end-block: uint, votes-for: uint, votes-against: uint, total-voters: uint, executed: bool, passed: bool}))
  ;; This would handle member sanctions, promotions, etc.
  (ok true)
)

