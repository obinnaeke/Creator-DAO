;; Influencer Marketing DAO Smart Contract
;; A decentralized platform for managing influencer marketing campaigns

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-campaign-ended (err u105))
(define-constant err-campaign-active (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-insufficient-funds (err u108))
(define-constant err-not-member (err u109))
(define-constant err-invalid-status (err u110))
(define-constant err-invalid-input (err u111))

;; Data Variables
(define-data-var campaign-nonce uint u0)
(define-data-var proposal-nonce uint u0)
(define-data-var member-count uint u0)
(define-data-var treasury-balance uint u0)
(define-data-var minimum-stake uint u1000000) ;; 1 STX in microSTX

;; Data Maps

;; DAO Members
(define-map members 
  principal 
  {
    stake: uint,
    joined-at: uint,
    reputation: uint,
    is-active: bool
  }
)

;; Marketing Campaigns
(define-map campaigns
  uint
  {
    creator: principal,
    influencer: (optional principal),
    title: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    deadline: uint,
    status: (string-ascii 20), ;; "open", "active", "completed", "cancelled"
    deliverable-url: (optional (string-ascii 200)),
    created-at: uint
  }
)

;; Campaign Applications
(define-map campaign-applications
  {campaign-id: uint, influencer: principal}
  {
    proposal-text: (string-ascii 300),
    applied-at: uint,
    status: (string-ascii 20) ;; "pending", "accepted", "rejected"
  }
)

;; Governance Proposals
(define-map proposals
  uint
  {
    proposer: principal,
    proposal-type: (string-ascii 50),
    description: (string-ascii 500),
    target: (optional principal),
    amount: (optional uint),
    yes-votes: uint,
    no-votes: uint,
    end-block: uint,
    executed: bool,
    created-at: uint
  }
)

;; Votes tracking
(define-map votes
  {proposal-id: uint, voter: principal}
  {vote: bool, voted-at: uint}
)

;; Campaign Reviews
(define-map campaign-reviews
  {campaign-id: uint, reviewer: principal}
  {
    rating: uint, ;; 1-5
    comment: (string-ascii 300),
    reviewed-at: uint
  }
)

;; Read-only functions

(define-read-only (get-member (account principal))
  (map-get? members account)
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns campaign-id)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-application (campaign-id uint) (influencer principal))
  (map-get? campaign-applications {campaign-id: campaign-id, influencer: influencer})
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-review (campaign-id uint) (reviewer principal))
  (map-get? campaign-reviews {campaign-id: campaign-id, reviewer: reviewer})
)

(define-read-only (get-treasury-balance)
  (ok (var-get treasury-balance))
)

(define-read-only (get-member-count)
  (ok (var-get member-count))
)

(define-read-only (get-minimum-stake)
  (ok (var-get minimum-stake))
)

(define-read-only (is-member (account principal))
  (match (map-get? members account)
    member (ok (get is-active member))
    (ok false)
  )
)

;; Private functions

(define-private (is-dao-member (account principal))
  (match (map-get? members account)
    member (get is-active member)
    false
  )
)

;; Validation functions
(define-private (is-valid-string (input (string-ascii 500)))
  (> (len input) u0)
)

(define-private (is-valid-principal (input principal))
  (not (is-eq input contract-owner))
)

;; Public functions

;; Join DAO by staking tokens
(define-public (join-dao (stake-amount uint))
  (let
    (
      (caller tx-sender)
      (current-block stacks-block-height)
    )
    (asserts! (>= stake-amount (var-get minimum-stake)) err-invalid-amount)
    (asserts! (is-none (map-get? members caller)) err-already-exists)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount caller (as-contract tx-sender)))
    
    ;; Add member
    (map-set members caller {
      stake: stake-amount,
      joined-at: current-block,
      reputation: u0,
      is-active: true
    })
    
    ;; Update treasury and member count
    (var-set treasury-balance (+ (var-get treasury-balance) stake-amount))
    (var-set member-count (+ (var-get member-count) u1))
    
    (ok true)
  )
)

;; Leave DAO and withdraw stake
(define-public (leave-dao)
  (let
    (
      (caller tx-sender)
      (member-data (unwrap! (map-get? members caller) err-not-member))
      (stake-amount (get stake member-data))
    )
    (asserts! (get is-active member-data) err-not-member)
    
    ;; Return stake
    (try! (as-contract (stx-transfer? stake-amount tx-sender caller)))
    
    ;; Deactivate member
    (map-set members caller (merge member-data {is-active: false}))
    
    ;; Update treasury and member count
    (var-set treasury-balance (- (var-get treasury-balance) stake-amount))
    (var-set member-count (- (var-get member-count) u1))
    
    (ok stake-amount)
  )
)

;; Create a marketing campaign
(define-public (create-campaign 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (budget uint)
    (deadline uint))
  (let
    (
      (caller tx-sender)
      (campaign-id (var-get campaign-nonce))
    )
    ;; Validate inputs
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (is-dao-member caller) err-not-member)
    (asserts! (> budget u0) err-invalid-amount)
    (asserts! (> deadline stacks-block-height) err-invalid-amount)
    
    ;; Transfer budget to contract
    (try! (stx-transfer? budget caller (as-contract tx-sender)))
    
    ;; Create campaign
    (map-set campaigns campaign-id {
      creator: caller,
      influencer: none,
      title: title,
      description: description,
      budget: budget,
      deadline: deadline,
      status: "open",
      deliverable-url: none,
      created-at: stacks-block-height
    })
    
    (var-set campaign-nonce (+ campaign-id u1))
    (ok campaign-id)
  )
)

;; Apply to a campaign as influencer
(define-public (apply-to-campaign 
    (campaign-id uint)
    (proposal-text (string-ascii 300)))
  (let
    (
      (caller tx-sender)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    ;; Validate inputs
    (asserts! (> (len proposal-text) u0) err-invalid-input)
    (asserts! (is-dao-member caller) err-not-member)
    (asserts! (is-eq (get status campaign) "open") err-invalid-status)
    (asserts! (is-none (map-get? campaign-applications 
      {campaign-id: campaign-id, influencer: caller})) err-already-exists)
    
    ;; Create application
    (map-set campaign-applications 
      {campaign-id: campaign-id, influencer: caller}
      {
        proposal-text: proposal-text,
        applied-at: stacks-block-height,
        status: "pending"
      }
    )
    
    (ok true)
  )
)

;; Accept an influencer application
(define-public (accept-application (campaign-id uint) (influencer principal))
  (let
    (
      (caller tx-sender)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
      (application (unwrap! (map-get? campaign-applications 
        {campaign-id: campaign-id, influencer: influencer}) err-not-found))
    )
    ;; Validate influencer principal
    (asserts! (not (is-eq influencer contract-owner)) err-invalid-input)
    (asserts! (is-dao-member influencer) err-not-member)
    (asserts! (is-eq caller (get creator campaign)) err-unauthorized)
    (asserts! (is-eq (get status campaign) "open") err-invalid-status)
    (asserts! (is-eq (get status application) "pending") err-invalid-status)
    
    ;; Update campaign
    (map-set campaigns campaign-id (merge campaign {
      status: "active",
      influencer: (some influencer)
    }))
    
    ;; Update application
    (map-set campaign-applications 
      {campaign-id: campaign-id, influencer: influencer}
      (merge application {status: "accepted"}))
    
    (ok true)
  )
)

;; Submit campaign deliverable
(define-public (submit-deliverable 
    (campaign-id uint)
    (deliverable-url (string-ascii 200)))
  (let
    (
      (caller tx-sender)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    ;; Validate deliverable URL
    (asserts! (> (len deliverable-url) u0) err-invalid-input)
    (asserts! (is-eq (some caller) (get influencer campaign)) err-unauthorized)
    (asserts! (is-eq (get status campaign) "active") err-invalid-status)
    
    ;; Update campaign with deliverable
    (map-set campaigns campaign-id (merge campaign {
      deliverable-url: (some deliverable-url),
      status: "completed"
    }))
    
    ;; Pay influencer
    (try! (as-contract (stx-transfer? 
      (get budget campaign) 
      tx-sender 
      caller)))
    
    ;; Update influencer reputation
    (match (map-get? members caller)
      member (map-set members caller 
        (merge member {reputation: (+ (get reputation member) u10)}))
      false
    )
    
    (ok true)
  )
)

;; Review completed campaign
(define-public (review-campaign
    (campaign-id uint)
    (rating uint)
    (comment (string-ascii 300)))
  (let
    (
      (caller tx-sender)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    ;; Validate inputs
    (asserts! (> (len comment) u0) err-invalid-input)
    (asserts! (is-dao-member caller) err-not-member)
    (asserts! (is-eq (get status campaign) "completed") err-invalid-status)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-amount)
    (asserts! (is-none (map-get? campaign-reviews 
      {campaign-id: campaign-id, reviewer: caller})) err-already-exists)
    
    ;; Add review
    (map-set campaign-reviews
      {campaign-id: campaign-id, reviewer: caller}
      {
        rating: rating,
        comment: comment,
        reviewed-at: stacks-block-height
      }
    )
    
    (ok true)
  )
)

;; Cancel campaign (only creator before acceptance)
(define-public (cancel-campaign (campaign-id uint))
  (let
    (
      (caller tx-sender)
      (campaign (unwrap! (map-get? campaigns campaign-id) err-not-found))
    )
    (asserts! (is-eq caller (get creator campaign)) err-unauthorized)
    (asserts! (is-eq (get status campaign) "open") err-campaign-active)
    
    ;; Update status
    (map-set campaigns campaign-id (merge campaign {status: "cancelled"}))
    
    ;; Refund budget
    (try! (as-contract (stx-transfer? 
      (get budget campaign) 
      tx-sender 
      caller)))
    
    (ok true)
  )
)

;; Create governance proposal
(define-public (create-proposal
    (proposal-type (string-ascii 50))
    (description (string-ascii 500))
    (target (optional principal))
    (amount (optional uint)))
  (begin
    ;; Validate basic inputs first
    (asserts! (> (len proposal-type) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (is-dao-member tx-sender) err-not-member)
    
    ;; Validate target if provided
    (asserts! 
      (match target
        target-val (not (is-eq target-val contract-owner))
        true
      )
      err-invalid-input
    )
    
    ;; Validate amount if provided
    (asserts!
      (match amount
        amount-val (> amount-val u0)
        true
      )
      err-invalid-amount
    )
    
    ;; Now create the proposal with validated inputs
    (let
      (
        (caller tx-sender)
        (proposal-id (var-get proposal-nonce))
        (voting-period u144) ;; ~1 day in blocks
      )
      
      (map-set proposals proposal-id {
        proposer: caller,
        proposal-type: proposal-type,
        description: description,
        target: target,
        amount: amount,
        yes-votes: u0,
        no-votes: u0,
        end-block: (+ stacks-block-height voting-period),
        executed: false,
        created-at: stacks-block-height
      })
      
      (var-set proposal-nonce (+ proposal-id u1))
      (ok proposal-id)
    )
  )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
  (let
    (
      (caller tx-sender)
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (member-data (unwrap! (map-get? members caller) err-not-member))
    )
    (asserts! (get is-active member-data) err-not-member)
    (asserts! (<= stacks-block-height (get end-block proposal)) err-campaign-ended)
    (asserts! (is-none (map-get? votes 
      {proposal-id: proposal-id, voter: caller})) err-already-voted)
    
    ;; Record vote
    (map-set votes
      {proposal-id: proposal-id, voter: caller}
      {vote: vote-yes, voted-at: stacks-block-height}
    )
    
    ;; Update vote counts (weighted by stake)
    (let ((vote-weight (get stake member-data)))
      (if vote-yes
        (map-set proposals proposal-id 
          (merge proposal {yes-votes: (+ (get yes-votes proposal) vote-weight)}))
        (map-set proposals proposal-id 
          (merge proposal {no-votes: (+ (get no-votes proposal) vote-weight)}))
      )
    )
    
    (ok true)
  )
)

;; Execute approved proposal
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
    (asserts! (> stacks-block-height (get end-block proposal)) err-campaign-active)
    (asserts! (not (get executed proposal)) err-already-exists)
    (asserts! (> (get yes-votes proposal) (get no-votes proposal)) err-unauthorized)
    
    ;; Mark as executed
    (map-set proposals proposal-id (merge proposal {executed: true}))
    
    ;; Execute based on proposal type (simplified - can be extended)
    (ok true)
  )
)

;; Update minimum stake (owner only)
(define-public (update-minimum-stake (new-minimum uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-minimum u0) err-invalid-amount)
    (asserts! (<= new-minimum u10000000000) err-invalid-amount) ;; Max 10000 STX
    (var-set minimum-stake new-minimum)
    (ok true)
  )
)