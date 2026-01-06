;; Community Micro-Investment Pool Contract
;; Enables collective investment in local businesses with dividend distribution and governance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-campaign-closed (err u104))
(define-constant err-campaign-active (err u105))
(define-constant err-goal-not-met (err u106))
(define-constant err-not-business-owner (err u107))
(define-constant err-no-investment (err u108))
(define-constant err-already-claimed (err u109))
(define-constant err-insufficient-balance (err u110))
(define-constant err-campaign-expired (err u111))
(define-constant err-campaign-not-expired (err u112))
(define-constant err-already-voted (err u113))
(define-constant err-invalid-proposal (err u114))
(define-constant err-voting-closed (err u115))

(define-constant min-investment u100000000) ;; 100 STX in microSTX
(define-constant max-investment u100000000000) ;; 100,000 STX in microSTX
(define-constant min-campaign-duration u144) ;; ~1 day in blocks
(define-constant max-campaign-duration u4320) ;; ~30 days in blocks

;; Data Variables
(define-data-var business-nonce uint u0)
(define-data-var proposal-nonce uint u0)
(define-data-var dividend-round-nonce uint u0)

;; Data Maps

;; Business campaign data
(define-map businesses
  uint
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    equity-percentage: uint,
    total-raised: uint,
    investor-count: uint,
    campaign-end-block: uint,
    is-funded: bool,
    is-active: bool,
    total-revenue: uint,
    total-dividends-paid: uint
  }
)

;; Individual investment tracking
(define-map investments
  { business-id: uint, investor: principal }
  {
    amount: uint,
    ownership-percentage: uint,
    investment-block: uint,
    total-dividends-claimed: uint
  }
)

;; Dividend distribution rounds
(define-map dividend-rounds
  { business-id: uint, round-id: uint }
  {
    total-amount: uint,
    distribution-block: uint,
    revenue-reported: uint
  }
)

;; Dividend claims tracking
(define-map dividend-claims
  { business-id: uint, round-id: uint, investor: principal }
  { claimed: bool, amount: uint }
)

;; Governance proposals
(define-map proposals
  uint
  {
    business-id: uint,
    proposer: principal,
    description: (string-ascii 500),
    votes-for: uint,
    votes-against: uint,
    voting-end-block: uint,
    is-executed: bool,
    is-approved: bool
  }
)

;; Vote tracking
(define-map votes
  { proposal-id: uint, voter: principal }
  { vote-for: bool, vote-weight: uint }
)

;; Business performance metrics
(define-map business-metrics
  uint
  {
    quarterly-revenues: (list 20 uint),
    dividend-rounds: uint,
    total-investors: uint,
    average-return: uint
  }
)

;; Read-only functions

(define-read-only (get-business (business-id uint))
  (map-get? businesses business-id)
)

(define-read-only (get-investment (business-id uint) (investor principal))
  (map-get? investments { business-id: business-id, investor: investor })
)

(define-read-only (get-dividend-round (business-id uint) (round-id uint))
  (map-get? dividend-rounds { business-id: business-id, round-id: round-id })
)

(define-read-only (get-dividend-claim (business-id uint) (round-id uint) (investor principal))
  (map-get? dividend-claims { business-id: business-id, round-id: round-id, investor: investor })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-business-metrics (business-id uint))
  (map-get? business-metrics business-id)
)

(define-read-only (get-business-nonce)
  (ok (var-get business-nonce))
)

(define-read-only (get-proposal-nonce)
  (ok (var-get proposal-nonce))
)

(define-read-only (calculate-ownership-percentage (business-id uint) (investment-amount uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (total-raised (+ (get total-raised business) investment-amount))
    )
    (ok (/ (* investment-amount u10000) total-raised))
  )
)

(define-read-only (calculate-dividend-share (business-id uint) (round-id uint) (investor principal))
  (let
    (
      (investment (unwrap! (get-investment business-id investor) err-no-investment))
      (dividend-round (unwrap! (get-dividend-round business-id round-id) err-not-found))
      (ownership (get ownership-percentage investment))
      (total-amount (get total-amount dividend-round))
    )
    (ok (/ (* total-amount ownership) u10000))
  )
)

(define-read-only (is-campaign-active (business-id uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
    )
    (ok (and 
      (get is-active business)
      (< stacks-block-height (get campaign-end-block business))
      (not (get is-funded business))
    ))
  )
)

;; Public functions

(define-public (register-business 
    (name (string-ascii 100))
    (description (string-ascii 500))
    (funding-goal uint)
    (equity-percentage uint)
    (campaign-duration uint)
  )
  (let
    (
      (business-id (var-get business-nonce))
      (campaign-end (+ stacks-block-height campaign-duration))
    )
    (asserts! (>= funding-goal min-investment) err-invalid-amount)
    (asserts! (<= equity-percentage u10000) err-invalid-amount)
    (asserts! (>= campaign-duration min-campaign-duration) err-invalid-amount)
    (asserts! (<= campaign-duration max-campaign-duration) err-invalid-amount)
    
    (map-set businesses business-id {
      owner: tx-sender,
      name: name,
      description: description,
      funding-goal: funding-goal,
      equity-percentage: equity-percentage,
      total-raised: u0,
      investor-count: u0,
      campaign-end-block: campaign-end,
      is-funded: false,
      is-active: true,
      total-revenue: u0,
      total-dividends-paid: u0
    })
    
    (map-set business-metrics business-id {
      quarterly-revenues: (list),
      dividend-rounds: u0,
      total-investors: u0,
      average-return: u0
    })
    
    (var-set business-nonce (+ business-id u1))
    (ok business-id)
  )
)

(define-public (invest (business-id uint) (amount uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (existing-investment (get-investment business-id tx-sender))
      (current-investment (match existing-investment
        inv (get amount inv)
        u0
      ))
      (new-total (+ current-investment amount))
      (new-raised (+ (get total-raised business) amount))
    )
    (asserts! (get is-active business) err-campaign-closed)
    (asserts! (< stacks-block-height (get campaign-end-block business)) err-campaign-expired)
    (asserts! (not (get is-funded business)) err-campaign-active)
    (asserts! (>= amount min-investment) err-invalid-amount)
    (asserts! (<= new-total max-investment) err-invalid-amount)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (let
      (
        (ownership-pct (/ (* new-total u10000) new-raised))
      )
      (map-set investments { business-id: business-id, investor: tx-sender } {
        amount: new-total,
        ownership-percentage: ownership-pct,
        investment-block: stacks-block-height,
        total-dividends-claimed: u0
      })
      
      (map-set businesses business-id (merge business {
        total-raised: new-raised,
        investor-count: (if (is-none existing-investment) (+ (get investor-count business) u1) (get investor-count business)),
        is-funded: (>= new-raised (get funding-goal business))
      }))
      
      (ok true)
    )
  )
)

(define-public (withdraw-funds (business-id uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (contract-balance (get total-raised business))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-not-business-owner)
    (asserts! (get is-funded business) err-goal-not-met)
    (asserts! (> contract-balance u0) err-insufficient-balance)
    
    (try! (as-contract (stx-transfer? contract-balance tx-sender (get owner business))))
    
    (ok contract-balance)
  )
)

(define-public (request-refund (business-id uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (investment (unwrap! (get-investment business-id tx-sender) err-no-investment))
      (refund-amount (get amount investment))
    )
    (asserts! (>= stacks-block-height (get campaign-end-block business)) err-campaign-not-expired)
    (asserts! (not (get is-funded business)) err-campaign-active)
    (asserts! (> refund-amount u0) err-invalid-amount)
    
    (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
    
    (map-delete investments { business-id: business-id, investor: tx-sender })
    
    (ok refund-amount)
  )
)

(define-public (distribute-dividends (business-id uint) (dividend-amount uint) (revenue-amount uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (metrics (unwrap! (get-business-metrics business-id) err-not-found))
      (round-id (get dividend-rounds metrics))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-not-business-owner)
    (asserts! (get is-funded business) err-goal-not-met)
    (asserts! (> dividend-amount u0) err-invalid-amount)
    
    (try! (stx-transfer? dividend-amount tx-sender (as-contract tx-sender)))
    
    (map-set dividend-rounds { business-id: business-id, round-id: round-id } {
      total-amount: dividend-amount,
      distribution-block: stacks-block-height,
      revenue-reported: revenue-amount
    })
    
    (map-set businesses business-id (merge business {
      total-revenue: (+ (get total-revenue business) revenue-amount),
      total-dividends-paid: (+ (get total-dividends-paid business) dividend-amount)
    }))
    
    (map-set business-metrics business-id (merge metrics {
      dividend-rounds: (+ round-id u1)
    }))
    
    (ok round-id)
  )
)

(define-public (claim-dividends (business-id uint) (round-id uint))
  (let
    (
      (investment (unwrap! (get-investment business-id tx-sender) err-no-investment))
      (dividend-round (unwrap! (get-dividend-round business-id round-id) err-not-found))
      (existing-claim (get-dividend-claim business-id round-id tx-sender))
      (ownership (get ownership-percentage investment))
      (share-amount (/ (* (get total-amount dividend-round) ownership) u10000))
    )
    (asserts! (is-none existing-claim) err-already-claimed)
    (asserts! (> share-amount u0) err-invalid-amount)
    
    (try! (as-contract (stx-transfer? share-amount tx-sender tx-sender)))
    
    (map-set dividend-claims { business-id: business-id, round-id: round-id, investor: tx-sender } {
      claimed: true,
      amount: share-amount
    })
    
    (map-set investments { business-id: business-id, investor: tx-sender } (merge investment {
      total-dividends-claimed: (+ (get total-dividends-claimed investment) share-amount)
    }))
    
    (ok share-amount)
  )
)

(define-public (create-proposal (business-id uint) (description (string-ascii 500)) (voting-duration uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
      (investment (unwrap! (get-investment business-id tx-sender) err-no-investment))
      (proposal-id (var-get proposal-nonce))
      (voting-end (+ stacks-block-height voting-duration))
    )
    (asserts! (get is-funded business) err-goal-not-met)
    (asserts! (> (get amount investment) u0) err-no-investment)
    
    (map-set proposals proposal-id {
      business-id: business-id,
      proposer: tx-sender,
      description: description,
      votes-for: u0,
      votes-against: u0,
      voting-end-block: voting-end,
      is-executed: false,
      is-approved: false
    })
    
    (var-set proposal-nonce (+ proposal-id u1))
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-invalid-proposal))
      (business-id (get business-id proposal))
      (investment (unwrap! (get-investment business-id tx-sender) err-no-investment))
      (vote-weight (get ownership-percentage investment))
      (existing-vote (get-vote proposal-id tx-sender))
    )
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (< stacks-block-height (get voting-end-block proposal)) err-voting-closed)
    (asserts! (> vote-weight u0) err-no-investment)
    
    (map-set votes { proposal-id: proposal-id, voter: tx-sender } {
      vote-for: vote-for,
      vote-weight: vote-weight
    })
    
    (map-set proposals proposal-id (merge proposal {
      votes-for: (if vote-for (+ (get votes-for proposal) vote-weight) (get votes-for proposal)),
      votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) vote-weight))
    }))
    
    (ok true)
  )
)

(define-public (finalize-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-invalid-proposal))
    )
    (asserts! (>= stacks-block-height (get voting-end-block proposal)) err-voting-closed)
    (asserts! (not (get is-executed proposal)) err-already-claimed)
    
    (let
      (
        (is-approved (> (get votes-for proposal) (get votes-against proposal)))
      )
      (map-set proposals proposal-id (merge proposal {
        is-executed: true,
        is-approved: is-approved
      }))
      
      (ok is-approved)
    )
  )
)

(define-public (close-campaign (business-id uint))
  (let
    (
      (business (unwrap! (get-business business-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner business)) err-not-business-owner)
    (asserts! (>= stacks-block-height (get campaign-end-block business)) err-campaign-not-expired)
    
    (map-set businesses business-id (merge business {
      is-active: false
    }))
    
    (ok true)
  )
)

;; title: investment-pool
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

