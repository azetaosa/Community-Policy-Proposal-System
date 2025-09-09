;; Community Policy Proposal System
;; A decentralized platform for citizens to propose and vote on local policies

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-proposal (err u103))
(define-constant err-voting-closed (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-insufficient-stake (err u106))
(define-constant err-proposal-active (err u107))
(define-constant err-invalid-duration (err u108))

;; Data Variables
(define-data-var proposal-counter uint u0)
(define-data-var min-proposal-stake uint u1000000) ;; 1 STX in microSTX
(define-data-var voting-duration uint u1440) ;; blocks (~10 days)
(define-data-var quorum-threshold uint u100) ;; minimum votes needed

;; Data Maps
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    category: (string-ascii 50),
    start-block: uint,
    end-block: uint,
    yes-votes: uint,
    no-votes: uint,
    total-stake: uint,
    status: (string-ascii 20),
    executed: bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool, stake: uint, block-height: uint }
)

(define-map citizen-reputation
  { citizen: principal }
  { reputation-score: uint, proposals-created: uint, votes-cast: uint }
)

(define-map proposal-stakes
  { proposal-id: uint, staker: principal }
  { amount: uint }
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-citizen-reputation (citizen principal))
  (default-to 
    { reputation-score: u0, proposals-created: u0, votes-cast: u0 }
    (map-get? citizen-reputation { citizen: citizen })
  )
)

(define-read-only (get-proposal-count)
  (var-get proposal-counter)
)

(define-read-only (get-voting-parameters)
  {
    min-stake: (var-get min-proposal-stake),
    voting-duration: (var-get voting-duration),
    quorum: (var-get quorum-threshold)
  }
)

(define-read-only (is-voting-active (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal (and 
               (< block-height (get end-block proposal))
               (is-eq (get status proposal) "active")
             )
    false
  )
)

(define-read-only (calculate-proposal-result (proposal-id uint))
  (match (get-proposal proposal-id)
    proposal 
      (let (
        (yes-votes (get yes-votes proposal))
        (no-votes (get no-votes proposal))
        (total-votes (+ yes-votes no-votes))
        (quorum (var-get quorum-threshold))
      )
      {
        yes-votes: yes-votes,
        no-votes: no-votes,
        total-votes: total-votes,
        passed: (and (>= total-votes quorum) (> yes-votes no-votes)),
        quorum-met: (>= total-votes quorum)
      })
    { yes-votes: u0, no-votes: u0, total-votes: u0, passed: false, quorum-met: false }
  )
)

;; Private functions
(define-private (update-citizen-reputation (citizen principal) (increment-proposals bool) (increment-votes bool))
  (let (
    (current-rep (get-citizen-reputation citizen))
    (new-proposals (if increment-proposals 
                     (+ (get proposals-created current-rep) u1)
                     (get proposals-created current-rep)))
    (new-votes (if increment-votes 
                 (+ (get votes-cast current-rep) u1)
                 (get votes-cast current-rep)))
    (new-score (+ (get reputation-score current-rep) 
                  (if increment-proposals u10 u0)
                  (if increment-votes u1 u0)))
  )
  (map-set citizen-reputation
    { citizen: citizen }
    {
      reputation-score: new-score,
      proposals-created: new-proposals,
      votes-cast: new-votes
    }
  ))
)

;; Public functions
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (category (string-ascii 50))
)
  (let (
    (proposal-id (+ (var-get proposal-counter) u1))
    (min-stake (var-get min-proposal-stake))
    (duration (var-get voting-duration))
    (end-block (+ block-height duration))
  )
  (asserts! (>= (stx-get-balance tx-sender) min-stake) err-insufficient-stake)
  (asserts! (> (len title) u0) err-invalid-proposal)
  (asserts! (> (len description) u0) err-invalid-proposal)
  
  ;; Transfer stake
  (try! (stx-transfer? min-stake tx-sender (as-contract tx-sender)))
  
  ;; Create proposal
  (map-set proposals
    { proposal-id: proposal-id }
    {
      proposer: tx-sender,
      title: title,
      description: description,
      category: category,
      start-block: block-height,
      end-block: end-block,
      yes-votes: u0,
      no-votes: u0,
      total-stake: min-stake,
      status: "active",
      executed: false
    }
  )
  
  ;; Record stake
  (map-set proposal-stakes
    { proposal-id: proposal-id, staker: tx-sender }
    { amount: min-stake }
  )
  
  ;; Update counter and reputation
  (var-set proposal-counter proposal-id)
  (update-citizen-reputation tx-sender true false)
  
  (ok proposal-id))
)

(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool) (stake-amount uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
    (existing-vote (get-vote proposal-id tx-sender))
  )
  (asserts! (is-none existing-vote) err-already-voted)
  (asserts! (is-voting-active proposal-id) err-voting-closed)
  (asserts! (>= (stx-get-balance tx-sender) stake-amount) err-insufficient-stake)
  (asserts! (> stake-amount u0) err-insufficient-stake)
  
  ;; Transfer voting stake
  (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
  
  ;; Record vote
  (map-set votes
    { proposal-id: proposal-id, voter: tx-sender }
    { vote: vote-yes, stake: stake-amount, block-height: block-height }
  )
  
  ;; Update proposal vote counts
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal {
      yes-votes: (if vote-yes 
                   (+ (get yes-votes proposal) u1)
                   (get yes-votes proposal)),
      no-votes: (if vote-yes 
                  (get no-votes proposal)
                  (+ (get no-votes proposal) u1)),
      total-stake: (+ (get total-stake proposal) stake-amount)
    })
  )
  
  ;; Update voter reputation
  (update-citizen-reputation tx-sender false true)
  
  (ok true))
)

(define-public (finalize-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
    (result (calculate-proposal-result proposal-id))
  )
  (asserts! (>= block-height (get end-block proposal)) err-voting-closed)
  (asserts! (is-eq (get status proposal) "active") err-proposal-active)
  
  ;; Update proposal status
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal {
      status: (if (get passed result) "passed" "rejected")
    })
  )
  
  ;; Return stake to proposer if proposal passed
  (if (get passed result)
    (begin
      (try! (as-contract (stx-transfer? 
                          (get total-stake proposal) 
                          tx-sender 
                          (get proposer proposal))))
      (ok "proposal-passed"))
    (ok "proposal-rejected"))
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
  )
  (asserts! (is-eq tx-sender contract-owner) err-owner-only)
  (asserts! (is-eq (get status proposal) "passed") err-unauthorized)
  (asserts! (not (get executed proposal)) err-proposal-active)
  
  ;; Mark as executed
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal { executed: true })
  )
  
  (ok true))
)

;; Admin functions
(define-public (update-voting-parameters (min-stake uint) (duration uint) (quorum uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> duration u0) err-invalid-duration)
    (var-set min-proposal-stake min-stake)
    (var-set voting-duration duration)
    (var-set quorum-threshold quorum)
    (ok true))
)

(define-public (emergency-pause-proposal (proposal-id uint))
  (let (
    (proposal (unwrap! (get-proposal proposal-id) err-not-found))
  )
  (asserts! (is-eq tx-sender contract-owner) err-owner-only)
  (asserts! (is-eq (get status proposal) "active") err-proposal-active)
  
  (map-set proposals
    { proposal-id: proposal-id }
    (merge proposal { status: "paused" })
  )
  
  (ok true))
)

;; Reward distribution for active participants
(define-public (distribute-participation-rewards (recipients (list 50 principal)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map reward-participant recipients)))
)

(define-private (reward-participant (recipient principal))
  (let (
    (reputation (get-citizen-reputation recipient))
    (reward-amount (* (get reputation-score reputation) u1000))
  )
  (if (> reward-amount u0)
    (as-contract (stx-transfer? reward-amount tx-sender recipient))
    (ok true)))
)