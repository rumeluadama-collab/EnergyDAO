;; EnergyDAO Community Governance Contract
;; Manages democratic decision-making for community mini-grid operations

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-UNAUTHORIZED (err u202))
(define-constant ERR-INVALID-PROPOSAL (err u203))
(define-constant ERR-VOTING-CLOSED (err u204))
(define-constant ERR-VOTING-ACTIVE (err u205))
(define-constant ERR-ALREADY-VOTED (err u206))
(define-constant ERR-INSUFFICIENT-VOTING-POWER (err u207))
(define-constant ERR-PROPOSAL-EXECUTED (err u208))

;; Proposal types
(define-constant PROPOSAL-TYPE-INFRASTRUCTURE u1)
(define-constant PROPOSAL-TYPE-POLICY u2)
(define-constant PROPOSAL-TYPE-BUDGET u3)
(define-constant PROPOSAL-TYPE-MAINTENANCE u4)
(define-constant PROPOSAL-TYPE-EMERGENCY u5)

;; Proposal status
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-PASSED u2)
(define-constant STATUS-REJECTED u3)
(define-constant STATUS-EXECUTED u4)
(define-constant STATUS-CANCELLED u5)

;; Voting configuration
(define-constant MIN-VOTING-PERIOD u144)  ;; ~1 day in blocks
(define-constant MAX-VOTING-PERIOD u2016) ;; ~2 weeks in blocks
(define-constant MIN-QUORUM-PERCENTAGE u2000) ;; 20% minimum quorum
(define-constant SUPER-MAJORITY-THRESHOLD u6700) ;; 67% for critical decisions
(define-constant SIMPLE-MAJORITY-THRESHOLD u5100) ;; 51% for regular decisions

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var total-proposals uint u0)
(define-data-var total-votes-cast uint u0)
(define-data-var governance-treasury uint u0)

;; Data Maps

;; Community proposals registry
(define-map proposals
  uint
  {
    grid-id: uint,
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 1000),
    proposal-type: uint,
    funding-requested: uint,
    voting-start: uint,
    voting-end: uint,
    votes-for: uint,
    votes-against: uint,
    total-voting-power: uint,
    quorum-reached: bool,
    status: uint,
    execution-date: (optional uint),
    created-at: uint
  }
)

;; Individual votes tracking
(define-map votes
  { proposal-id: uint, voter: principal }
  {
    voting-power: uint,
    vote-choice: bool, ;; true = for, false = against
    vote-timestamp: uint
  }
)

;; Community member profiles
(define-map community-members
  principal
  {
    total-voting-power: uint,
    proposals-created: uint,
    votes-cast: uint,
    reputation-score: uint,
    active-since: uint,
    last-activity: uint
  }
)

;; Grid governance settings
(define-map grid-governance
  uint
  {
    voting-enabled: bool,
    quorum-threshold: uint,
    majority-threshold: uint,
    min-voting-period: uint,
    max-voting-period: uint,
    proposal-fee: uint,
    total-members: uint
  }
)

;; Proposal execution tracking
(define-map executed-proposals
  uint
  {
    execution-block: uint,
    executed-by: principal,
    execution-cost: uint,
    success: bool,
    execution-notes: (string-ascii 300)
  }
)

;; Community funds and budget allocation
(define-map budget-allocations
  { grid-id: uint, category: (string-ascii 50) }
  {
    allocated-amount: uint,
    spent-amount: uint,
    remaining-amount: uint,
    allocation-date: uint,
    last-updated: uint
  }
)

;; Read-only functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get community member profile
(define-read-only (get-member (member principal))
  (map-get? community-members member)
)

;; Get grid governance settings
(define-read-only (get-grid-governance (grid-id uint))
  (map-get? grid-governance grid-id)
)

;; Check if proposal voting is active
(define-read-only (is-voting-active (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (and
      (is-eq (get status proposal) STATUS-ACTIVE)
      (>= stacks-block-height (get voting-start proposal))
      (< stacks-block-height (get voting-end proposal))
    )
    false
  )
)

;; Calculate proposal results
(define-read-only (get-proposal-results (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (let
      (
        (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
        (approval-rate (if (> total-votes u0) 
                        (/ (* (get votes-for proposal) u10000) total-votes) 
                        u0))
        (participation-rate (if (> (get total-voting-power proposal) u0)
                              (/ (* total-votes u10000) (get total-voting-power proposal))
                              u0))
      )
      (some
        {
          votes-for: (get votes-for proposal),
          votes-against: (get votes-against proposal),
          total-votes: total-votes,
          approval-rate: approval-rate,
          participation-rate: participation-rate,
          quorum-reached: (get quorum-reached proposal),
          status: (get status proposal)
        }
      )
    )
    none
  )
)

;; Check voting eligibility
(define-read-only (get-voting-power (grid-id uint) (member principal))
  ;; This would integrate with grid-management contract in a real implementation
  ;; For now, we'll use a simplified version
  (match (map-get? community-members member)
    member-data (get total-voting-power member-data)
    u0
  )
)

;; Get governance statistics
(define-read-only (get-governance-stats)
  {
    total-proposals: (var-get total-proposals),
    total-votes-cast: (var-get total-votes-cast),
    governance-treasury: (var-get governance-treasury),
    next-proposal-id: (var-get next-proposal-id)
  }
)

;; Public functions

;; Initialize grid governance settings
(define-public (initialize-grid-governance
  (grid-id uint)
  (quorum-threshold uint)
  (majority-threshold uint)
  (min-period uint)
  (max-period uint)
  (proposal-fee uint)
)
  (if (and
    (>= quorum-threshold u1000) ;; minimum 10%
    (<= quorum-threshold u5000) ;; maximum 50%
    (>= majority-threshold u5100) ;; minimum 51%
    (<= majority-threshold u9000) ;; maximum 90%
    (>= min-period MIN-VOTING-PERIOD)
    (<= max-period MAX-VOTING-PERIOD)
  )
    (begin
      (map-set grid-governance grid-id
        {
          voting-enabled: true,
          quorum-threshold: quorum-threshold,
          majority-threshold: majority-threshold,
          min-voting-period: min-period,
          max-voting-period: max-period,
          proposal-fee: proposal-fee,
          total-members: u0
        }
      )
      (ok true)
    )
    ERR-INVALID-PROPOSAL
  )
)

;; Register community member
(define-public (register-member (grid-id uint) (voting-power uint))
  (let
    (
      (member tx-sender)
      (current-block stacks-block-height)
    )
    (map-set community-members member
      {
        total-voting-power: voting-power,
        proposals-created: u0,
        votes-cast: u0,
        reputation-score: u1000, ;; starting reputation
        active-since: current-block,
        last-activity: current-block
      }
    )
    
    ;; Update grid governance member count
    (match (map-get? grid-governance grid-id)
      governance
      (map-set grid-governance grid-id
        (merge governance
          {
            total-members: (+ (get total-members governance) u1)
          }
        )
      )
      true ;; ignore if grid governance not initialized
    )
    
    (ok true)
  )
)

;; Create new governance proposal
(define-public (create-proposal
  (grid-id uint)
  (title (string-ascii 100))
  (description (string-ascii 1000))
  (proposal-type uint)
  (funding-requested uint)
  (voting-period uint)
)
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (proposer tx-sender)
      (current-block stacks-block-height)
    )
    (match (map-get? grid-governance grid-id)
      governance
      (if (and
        (get voting-enabled governance)
        (>= voting-period (get min-voting-period governance))
        (<= voting-period (get max-voting-period governance))
        (>= proposal-type u1)
        (<= proposal-type u5)
      )
        (let
          (
            (voting-end (+ current-block voting-period))
            (member-voting-power (get-voting-power grid-id proposer))
          )
          ;; Create proposal
          (map-set proposals proposal-id
            {
              grid-id: grid-id,
              proposer: proposer,
              title: title,
              description: description,
              proposal-type: proposal-type,
              funding-requested: funding-requested,
              voting-start: current-block,
              voting-end: voting-end,
              votes-for: u0,
              votes-against: u0,
              total-voting-power: member-voting-power,
              quorum-reached: false,
              status: STATUS-ACTIVE,
              execution-date: none,
              created-at: current-block
            }
          )
          
          ;; Update member stats
          (match (map-get? community-members proposer)
            member
            (map-set community-members proposer
              (merge member
                {
                  proposals-created: (+ (get proposals-created member) u1),
                  last-activity: current-block
                }
              )
            )
            true
          )
          
          ;; Update counters
          (var-set next-proposal-id (+ proposal-id u1))
          (var-set total-proposals (+ (var-get total-proposals) u1))
          
          (ok proposal-id)
        )
        ERR-INVALID-PROPOSAL
      )
      ERR-NOT-FOUND
    )
  )
)

;; Cast vote on proposal
(define-public (cast-vote (proposal-id uint) (vote-for bool))
  (let
    (
      (voter tx-sender)
      (current-block stacks-block-height)
      (vote-key { proposal-id: proposal-id, voter: voter })
    )
    (match (map-get? proposals proposal-id)
      proposal
      (if (is-voting-active proposal-id)
        (if (is-none (map-get? votes vote-key))
          (let
            (
              (voting-power (get-voting-power (get grid-id proposal) voter))
            )
            (if (> voting-power u0)
              (begin
                ;; Record vote
                (map-set votes vote-key
                  {
                    voting-power: voting-power,
                    vote-choice: vote-for,
                    vote-timestamp: current-block
                  }
                )
                
                ;; Update proposal vote counts
                (let
                  (
                    (updated-for (if vote-for (+ (get votes-for proposal) voting-power) (get votes-for proposal)))
                    (updated-against (if vote-for (get votes-against proposal) (+ (get votes-against proposal) voting-power)))
                    (total-votes (+ updated-for updated-against))
                    (quorum-met (>= (/ (* total-votes u10000) (get total-voting-power proposal)) MIN-QUORUM-PERCENTAGE))
                  )
                  (map-set proposals proposal-id
                    (merge proposal
                      {
                        votes-for: updated-for,
                        votes-against: updated-against,
                        quorum-reached: quorum-met
                      }
                    )
                  )
                )
                
                ;; Update voter stats
                (match (map-get? community-members voter)
                  member
                  (map-set community-members voter
                    (merge member
                      {
                        votes-cast: (+ (get votes-cast member) u1),
                        last-activity: current-block,
                        reputation-score: (+ (get reputation-score member) u10)
                      }
                    )
                  )
                  true
                )
                
                ;; Update global vote count
                (var-set total-votes-cast (+ (var-get total-votes-cast) u1))
                
                (ok true)
              )
              ERR-INSUFFICIENT-VOTING-POWER
            )
          )
          ERR-ALREADY-VOTED
        )
        ERR-VOTING-CLOSED
      )
      ERR-NOT-FOUND
    )
  )
)

;; Finalize proposal after voting period
(define-public (finalize-proposal (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (if (and
      (is-eq (get status proposal) STATUS-ACTIVE)
      (>= stacks-block-height (get voting-end proposal))
    )
      (let
        (
          (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
          (approval-rate (if (> total-votes u0) (/ (* (get votes-for proposal) u10000) total-votes) u0))
          (quorum-met (get quorum-reached proposal))
          (is-emergency (is-eq (get proposal-type proposal) PROPOSAL-TYPE-EMERGENCY))
          (threshold (if is-emergency SUPER-MAJORITY-THRESHOLD SIMPLE-MAJORITY-THRESHOLD))
          (passed (and quorum-met (>= approval-rate threshold)))
        )
        ;; Update proposal status
        (map-set proposals proposal-id
          (merge proposal
            {
              status: (if passed STATUS-PASSED STATUS-REJECTED)
            }
          )
        )
        
        (ok { passed: passed, approval-rate: approval-rate, quorum-met: quorum-met })
      )
      ERR-VOTING-ACTIVE
    )
    ERR-NOT-FOUND
  )
)

;; Execute approved proposal
(define-public (execute-proposal (proposal-id uint) (execution-notes (string-ascii 300)))
  (match (map-get? proposals proposal-id)
    proposal
    (if (and
      (is-eq (get status proposal) STATUS-PASSED)
      (is-none (get execution-date proposal))
    )
      (begin
        ;; Mark proposal as executed
        (map-set proposals proposal-id
          (merge proposal
            {
              status: STATUS-EXECUTED,
              execution-date: (some stacks-block-height)
            }
          )
        )
        
        ;; Record execution details
        (map-set executed-proposals proposal-id
          {
            execution-block: stacks-block-height,
            executed-by: tx-sender,
            execution-cost: (get funding-requested proposal),
            success: true,
            execution-notes: execution-notes
          }
        )
        
        ;; Handle funding if requested
        (if (> (get funding-requested proposal) u0)
          (var-set governance-treasury (- (var-get governance-treasury) (get funding-requested proposal)))
          true
        )
        
        (ok true)
      )
      ERR-PROPOSAL-EXECUTED
    )
    ERR-NOT-FOUND
  )
)

;; Update member voting power (called by grid management contract)
(define-public (update-voting-power (member principal) (new-power uint))
  (match (map-get? community-members member)
    member-data
    (begin
      (map-set community-members member
        (merge member-data
          {
            total-voting-power: new-power,
            last-activity: stacks-block-height
          }
        )
      )
      (ok true)
    )
    ERR-NOT-FOUND
  )
)

