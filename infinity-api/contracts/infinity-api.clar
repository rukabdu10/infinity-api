;; infinity-api.clar
;; Infinity-API: Adaptive blockchain infrastructure platform
;; 
;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-OWNER             (err u100))
(define-constant ERR-NOT-REGISTERED        (err u101))
(define-constant ERR-ALREADY-REGISTERED    (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE  (err u103))
(define-constant ERR-INVALID-AMOUNT        (err u104))
(define-constant ERR-NODE-NOT-FOUND        (err u105))
(define-constant ERR-PROPOSAL-NOT-FOUND    (err u106))
(define-constant ERR-ALREADY-VOTED         (err u107))
(define-constant ERR-PROPOSAL-CLOSED       (err u108))
(define-constant ERR-INVALID-TIER          (err u109))

;; SLA tiers (requests per block window)
(define-constant TIER-BASIC    u1)
(define-constant TIER-PRO      u2)
(define-constant TIER-ENTERPRISE u3)

;; Cost per API request in microtokens (uINFI)
(define-constant COST-BASIC-REQUEST      u10)
(define-constant COST-PRO-REQUEST        u7)
(define-constant COST-ENTERPRISE-REQUEST u4)

;; Voting period in blocks (~7 days at 10 min/block)
(define-constant VOTING-PERIOD u1008)

;; Minimum stake to register an edge node
(define-constant MIN-NODE-STAKE u1000000)

;; ============================================================
;; FUNGIBLE TOKEN
;; ============================================================

;; INFI: native platform token used for billing and governance
(define-fungible-token infi-token)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Developer accounts
(define-map developers
  { address: principal }
  {
    tier:            uint,     ;; TIER-BASIC | TIER-PRO | TIER-ENTERPRISE
    balance:         uint,     ;; uINFI balance (pre-funded for usage)
    total-requests:  uint,     ;; lifetime request count
    registered-at:   uint      ;; block height of registration
  }
)

;; Edge node registry
(define-map edge-nodes
  { node-id: uint }
  {
    operator:    principal,
    stake:       uint,         ;; staked uINFI
    reputation:  uint,         ;; 0-100 score
    active:      bool,
    registered-at: uint
  }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer:     principal,
    description:  (string-ascii 256),
    param-key:    (string-ascii 64),
    param-value:  uint,
    votes-for:    uint,
    votes-against: uint,
    created-at:   uint,
    executed:     bool
  }
)

;; Track which principals have voted on a proposal
(define-map votes
  { proposal-id: uint, voter: principal }
  { vote: bool }
)

;; Request logs (last request block per developer, for rate limiting)
(define-map request-logs
  { address: principal }
  {
    last-request-block:  uint,
    requests-this-window: uint
  }
)

;; Mutable platform counters
(define-data-var next-node-id     uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-revenue    uint u0)

;; Mutable governance parameters (adjustable via proposals)
(define-data-var platform-fee-bps uint u200)   ;; 2% platform fee in basis points
(define-data-var rate-window      uint u10)    ;; blocks per rate-limit window

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (get-request-cost (tier uint))
  (if (is-eq tier TIER-ENTERPRISE)
    COST-ENTERPRISE-REQUEST
    (if (is-eq tier TIER-PRO)
      COST-PRO-REQUEST
      COST-BASIC-REQUEST))
)

(define-private (is-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

;; ============================================================
;; DEVELOPER FUNCTIONS
;; ============================================================

;; Register a new developer account
(define-public (register-developer (tier uint))
  (begin
    (asserts! (or (is-eq tier TIER-BASIC)
                  (is-eq tier TIER-PRO)
                  (is-eq tier TIER-ENTERPRISE))
              ERR-INVALID-TIER)
    (asserts! (is-none (map-get? developers { address: tx-sender }))
              ERR-ALREADY-REGISTERED)
    (map-set developers
      { address: tx-sender }
      {
        tier:           tier,
        balance:        u0,
        total-requests: u0,
        registered-at:  block-height
      }
    )
    (ok true)
  )
)

;; Deposit INFI tokens to fund API usage
(define-public (deposit (amount uint))
  (let ((dev (unwrap! (map-get? developers { address: tx-sender }) ERR-NOT-REGISTERED)))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-transfer? infi-token amount tx-sender (as-contract tx-sender)))
    (map-set developers
      { address: tx-sender }
      (merge dev { balance: (+ (get balance dev) amount) })
    )
    (ok amount)
  )
)

;; Withdraw unused INFI balance
(define-public (withdraw (amount uint))
  (let ((dev (unwrap! (map-get? developers { address: tx-sender }) ERR-NOT-REGISTERED)))
    (asserts! (>= (get balance dev) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (as-contract (ft-transfer? infi-token amount tx-sender tx-sender)))
    (map-set developers
      { address: tx-sender }
      (merge dev { balance: (- (get balance dev) amount) })
    )
    (ok amount)
  )
)

;; Record an API request and deduct balance (called by oracle/relayer)
;; In production this would be restricted to authorized relayer principals
(define-public (record-request (developer principal))
  (let (
    (dev   (unwrap! (map-get? developers { address: developer }) ERR-NOT-REGISTERED))
    (cost  (get-request-cost (get tier dev)))
    (log   (default-to
              { last-request-block: u0, requests-this-window: u0 }
              (map-get? request-logs { address: developer })))
    (window (var-get rate-window))
    (in-window (< (- block-height (get last-request-block log)) window))
    (window-count (if in-window (get requests-this-window log) u0))
  )
    (asserts! (>= (get balance dev) cost) ERR-INSUFFICIENT-BALANCE)
    ;; Deduct cost and update stats
    (map-set developers
      { address: developer }
      (merge dev {
        balance:        (- (get balance dev) cost),
        total-requests: (+ (get total-requests dev) u1)
      })
    )
    ;; Update request log
    (map-set request-logs
      { address: developer }
      {
        last-request-block:   block-height,
        requests-this-window: (+ window-count u1)
      }
    )
    ;; Accumulate platform revenue
    (var-set total-revenue (+ (var-get total-revenue) cost))
    (ok cost)
  )
)

;; Read-only: get developer info
(define-read-only (get-developer (address principal))
  (map-get? developers { address: address })
)

;; Read-only: get request log for a developer
(define-read-only (get-request-log (address principal))
  (map-get? request-logs { address: address })
)

;; ============================================================
;; EDGE NODE FUNCTIONS
;; ============================================================

;; Register an edge node by staking INFI
(define-public (register-node)
  (let ((node-id (var-get next-node-id)))
    (try! (ft-transfer? infi-token MIN-NODE-STAKE tx-sender (as-contract tx-sender)))
    (map-set edge-nodes
      { node-id: node-id }
      {
        operator:     tx-sender,
        stake:        MIN-NODE-STAKE,
        reputation:   u50,
        active:       true,
        registered-at: block-height
      }
    )
    (var-set next-node-id (+ node-id u1))
    (ok node-id)
  )
)

;; Owner can update a node's reputation score (0-100)
(define-public (update-reputation (node-id uint) (score uint))
  (let ((node (unwrap! (map-get? edge-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND)))
    (asserts! (is-owner) ERR-NOT-OWNER)
    (asserts! (<= score u100) ERR-INVALID-AMOUNT)
    (map-set edge-nodes
      { node-id: node-id }
      (merge node { reputation: score })
    )
    (ok true)
  )
)

;; Node operator can deregister and recover stake (if reputation >= 20)
(define-public (deregister-node (node-id uint))
  (let ((node (unwrap! (map-get? edge-nodes { node-id: node-id }) ERR-NODE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get operator node)) ERR-NOT-OWNER)
    (asserts! (>= (get reputation node) u20) ERR-INSUFFICIENT-BALANCE)
    (try! (as-contract (ft-transfer? infi-token (get stake node) tx-sender (get operator node))))
    (map-set edge-nodes
      { node-id: node-id }
      (merge node { active: false, stake: u0 })
    )
    (ok true)
  )
)

;; Read-only: get node info
(define-read-only (get-node (node-id uint))
  (map-get? edge-nodes { node-id: node-id })
)

;; ============================================================
;; GOVERNANCE FUNCTIONS
;; ============================================================

;; Submit a governance proposal to change a platform parameter
(define-public (submit-proposal
    (description  (string-ascii 256))
    (param-key    (string-ascii 64))
    (param-value  uint))
  (let ((pid (var-get next-proposal-id)))
    (asserts! (is-some (map-get? developers { address: tx-sender })) ERR-NOT-REGISTERED)
    (map-set proposals
      { proposal-id: pid }
      {
        proposer:      tx-sender,
        description:   description,
        param-key:     param-key,
        param-value:   param-value,
        votes-for:     u0,
        votes-against: u0,
        created-at:    block-height,
        executed:      false
      }
    )
    (var-set next-proposal-id (+ pid u1))
    (ok pid)
  )
)

;; Vote on an open proposal
(define-public (vote (proposal-id uint) (vote-for bool))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND)))
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-VOTED)
    (asserts! (< (- block-height (get created-at proposal)) VOTING-PERIOD)
              ERR-PROPOSAL-CLOSED)
    (asserts! (not (get executed proposal)) ERR-PROPOSAL-CLOSED)
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for }
    )
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for:     (if vote-for (+ (get votes-for proposal) u1) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) u1))
      })
    )
    (ok true)
  )
)

;; Execute a passed proposal (majority votes-for wins)
(define-public (execute-proposal (proposal-id uint))
  (let ((proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND)))
    (asserts! (not (get executed proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (>= (- block-height (get created-at proposal)) VOTING-PERIOD) ERR-PROPOSAL-CLOSED)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR-PROPOSAL-CLOSED)
    ;; Apply the parameter change
    (if (is-eq (get param-key proposal) "platform-fee-bps")
      (var-set platform-fee-bps (get param-value proposal))
      (if (is-eq (get param-key proposal) "rate-window")
        (var-set rate-window (get param-value proposal))
        true  ;; unknown key: no-op
      )
    )
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal { executed: true })
    )
    (ok true)
  )
)

;; Read-only: get proposal info
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; ============================================================
;; TOKEN ADMIN (OWNER ONLY)
;; ============================================================

;; Mint tokens (initial distribution / faucet for testnet)
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-owner) ERR-NOT-OWNER)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (ft-mint? infi-token amount recipient)
  )
)

;; ============================================================
;; PLATFORM READ-ONLY VIEWS
;; ============================================================

(define-read-only (get-platform-stats)
  {
    total-revenue:    (var-get total-revenue),
    platform-fee-bps: (var-get platform-fee-bps),
    rate-window:      (var-get rate-window),
    next-node-id:     (var-get next-node-id),
    next-proposal-id: (var-get next-proposal-id)
  }
)

(define-read-only (get-token-balance (address principal))
  (ft-get-balance infi-token address)
)
