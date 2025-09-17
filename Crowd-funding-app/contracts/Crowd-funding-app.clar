;; Crowdfunding Contract
;; A decentralized crowdfunding platform on Stacks blockchain

;; Define constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-CAMPAIGN-NOT-FOUND (err u101))
(define-constant ERR-DEADLINE-PASSED (err u102))
(define-constant ERR-DEADLINE-NOT-REACHED (err u103))
(define-constant ERR-CAMPAIGN-ENDED (err u104))
(define-constant ERR-ZERO-AMOUNT (err u105))
(define-constant ERR-GOAL-ZERO (err u106))
(define-constant ERR-DEADLINE-IN-PAST (err u107))
(define-constant ERR-NO-FUNDS-CONTRIBUTED (err u108))
(define-constant ERR-CAMPAIGN-NOT-SUCCESSFUL (err u109))
(define-constant ERR-ALREADY-CLAIMED (err u110))
(define-constant ERR-ALREADY-REFUNDED (err u111))

;; Data Maps and Variables
(define-map campaigns
  { campaign-id: uint }
  {
    creator: principal,
    title: (string-utf8 100),
    description: (string-utf8 500),
    goal: uint,
    deadline: uint,
    collected: uint,
    active: bool,
    claimed: bool
  }
)

(define-map contributions
  { campaign-id: uint, contributor: principal }
  { amount: uint, refunded: bool }
)

(define-data-var campaign-count uint u0)

;; Private Functions
(define-private (is-campaign-active (campaign-id uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (and 
              (get active campaign) 
              (<= block-height (get deadline campaign)))
    false
  )
)

(define-private (can-claim-funds (campaign-id uint) (caller principal))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (and 
              (is-eq (get creator campaign) caller)
              (>= (get collected campaign) (get goal campaign))
              (> block-height (get deadline campaign))
              (not (get claimed campaign)))
    false
  )
)

(define-private (can-refund (campaign-id uint) (contributor principal))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (and
              (> block-height (get deadline campaign))
              (< (get collected campaign) (get goal campaign))
              (match (map-get? contributions { campaign-id: campaign-id, contributor: contributor })
                contribution (and (> (get amount contribution) u0) (not (get refunded contribution)))
                false))
    false
  )
)

;; Public Functions
(define-public (create-campaign (title (string-utf8 100)) (description (string-utf8 500)) (goal uint) (deadline uint))
  (let 
    (
      (new-id (+ (var-get campaign-count) u1))
    )
    ;; Input validation
    (asserts! (> goal u0) ERR-GOAL-ZERO)
    (asserts! (> deadline block-height) ERR-DEADLINE-IN-PAST)
    
    ;; Create the campaign
    (map-set campaigns
      { campaign-id: new-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        goal: goal,
        deadline: deadline,
        collected: u0,
        active: true,
        claimed: false
      }
    )
    
    ;; Update campaign counter
    (var-set campaign-count new-id)
    (ok new-id)
  )
)

(define-public (contribute (campaign-id uint) (amount uint))
  (let 
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-CAMPAIGN-NOT-FOUND))
      (current-contribution (default-to { amount: u0, refunded: false } 
                            (map-get? contributions { campaign-id: campaign-id, contributor: tx-sender })))
      (new-amount (+ amount (get amount current-contribution)))
    )
    
    ;; Validation checks
    (asserts! (get active campaign) ERR-CAMPAIGN-ENDED)
    (asserts! (<= block-height (get deadline campaign)) ERR-DEADLINE-PASSED)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    
    ;; Transfer funds to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update contribution record
    (map-set contributions 
      { campaign-id: campaign-id, contributor: tx-sender }
      { amount: new-amount, refunded: false }
    )
    
    ;; Update campaign's collected amount
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { collected: (+ (get collected campaign) amount) })
    )
    
    (ok true)
  )
)

(define-public (claim-funds (campaign-id uint))
  (let 
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-CAMPAIGN-NOT-FOUND))
    )
    
    ;; Check if the caller can claim funds
    (asserts! (is-eq tx-sender (get creator campaign)) ERR-NOT-AUTHORIZED)
    (asserts! (> block-height (get deadline campaign)) ERR-DEADLINE-NOT-REACHED)
    (asserts! (>= (get collected campaign) (get goal campaign)) ERR-CAMPAIGN-NOT-SUCCESSFUL)
    (asserts! (not (get claimed campaign)) ERR-ALREADY-CLAIMED)
    
    ;; Transfer collected funds to campaign creator
    (try! (as-contract (stx-transfer? (get collected campaign) tx-sender (get creator campaign))))
    
    ;; Mark campaign as claimed
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { claimed: true, active: false })
    )
    
    (ok true)
  )
)

(define-public (refund (campaign-id uint))
  (let 
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-CAMPAIGN-NOT-FOUND))
      (contribution (unwrap! (map-get? contributions { campaign-id: campaign-id, contributor: tx-sender }) ERR-NO-FUNDS-CONTRIBUTED))
    )
    
    ;; Check if refund is possible
    (asserts! (> block-height (get deadline campaign)) ERR-DEADLINE-NOT-REACHED)
    (asserts! (< (get collected campaign) (get goal campaign)) ERR-CAMPAIGN-NOT-SUCCESSFUL)
    (asserts! (not (get refunded contribution)) ERR-ALREADY-REFUNDED)
    (asserts! (> (get amount contribution) u0) ERR-NO-FUNDS-CONTRIBUTED)
    
    ;; Process refund
    (try! (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender)))
    
    ;; Mark contribution as refunded
    (map-set contributions
      { campaign-id: campaign-id, contributor: tx-sender }
      (merge contribution { refunded: true })
    )
    
    (ok true)
  )
)

(define-public (cancel-campaign (campaign-id uint))
  (let 
    (
      (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) ERR-CAMPAIGN-NOT-FOUND))
    )
    
    ;; Only creator can cancel
    (asserts! (is-eq tx-sender (get creator campaign)) ERR-NOT-AUTHORIZED)
    ;; Can only cancel active campaigns
    (asserts! (get active campaign) ERR-CAMPAIGN-ENDED)
    
    ;; Mark campaign as inactive
    (map-set campaigns
      { campaign-id: campaign-id }
      (merge campaign { active: false })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-contribution (campaign-id uint) (contributor principal))
  (map-get? contributions { campaign-id: campaign-id, contributor: contributor })
)

(define-read-only (get-campaign-count)
  (var-get campaign-count)
)

(define-read-only (is-goal-reached (campaign-id uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (>= (get collected campaign) (get goal campaign))
    false
  )
)

(define-read-only (is-campaign-successful (campaign-id uint))
  (match (map-get? campaigns { campaign-id: campaign-id })
    campaign (and 
              (> block-height (get deadline campaign)) 
              (>= (get collected campaign) (get goal campaign)))
    false
  )
)
