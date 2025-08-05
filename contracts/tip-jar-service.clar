;; Simple Tip Jar Contract
;; A creator support system for tips and recurring payments

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_CREATOR_NOT_FOUND (err u101))
(define-constant ERR_CREATOR_NOT_VERIFIED (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))
(define-constant ERR_SUBSCRIPTION_NOT_FOUND (err u105))
(define-constant ERR_SUBSCRIPTION_EXPIRED (err u106))
(define-constant ERR_ALREADY_VERIFIED (err u107))
(define-constant ERR_INVALID_DURATION (err u108))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (250 basis points)
(define-data-var min-tip-amount uint u1000000) ;; 1 STX minimum
(define-data-var total-tips-processed uint u0)

;; Data Maps
(define-map creators
  { creator: principal }
  {
    verified: bool,
    total-received: uint,
    tip-count: uint,
    created-at: uint,
    bio: (string-ascii 280)
  }
)

(define-map tips
  { tip-id: uint }
  {
    tipper: principal,
    creator: principal,
    amount: uint,
    timestamp: uint,
    message: (optional (string-utf8 140))
  }
)

(define-map recurring-subscriptions
  { subscriber: principal, creator: principal }
  {
    amount: uint,
    interval-blocks: uint,
    last-payment: uint,
    next-payment: uint,
    active: bool,
    created-at: uint
  }
)

(define-map platform-earnings
  { period: uint }
  { amount: uint }
)

;; Read-only functions
(define-read-only (get-creator-info (creator principal))
  (map-get? creators { creator: creator })
)

(define-read-only (get-tip-info (tip-id uint))
  (map-get? tips { tip-id: tip-id })
)

(define-read-only (get-subscription-info (subscriber principal) (creator principal))
  (map-get? recurring-subscriptions { subscriber: subscriber, creator: creator })
)

(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

(define-read-only (get-min-tip-amount)
  (var-get min-tip-amount)
)

(define-read-only (get-total-tips-processed)
  (var-get total-tips-processed)
)

(define-read-only (is-creator-verified (creator principal))
  (match (map-get? creators { creator: creator })
    creator-data (get verified creator-data)
    false
  )
)

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-read-only (calculate-creator-amount (amount uint))
  (- amount (calculate-platform-fee amount))
)

;; Private helper functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (creator-exists (creator principal))
  (is-some (map-get? creators { creator: creator }))
)

;; Public functions

;; Creator registration
(define-public (register-creator (bio (string-ascii 280)))
  (let (
    (current-block (stacks-block-height))
  )
    (asserts! (is-none (map-get? creators { creator: tx-sender })) ERR_ALREADY_VERIFIED)
    (map-set creators
      { creator: tx-sender }
      {
        verified: false,
        total-received: u0,
        tip-count: u0,
        created-at: current-block,
        bio: bio
      }
    )
    (ok true)
  )
)

;; Creator verification (only contract owner)
(define-public (verify-creator (creator principal))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (creator-exists creator) ERR_CREATOR_NOT_FOUND)
    (map-set creators
      { creator: creator }
      (merge
        (unwrap-panic (map-get? creators { creator: creator }))
        { verified: true }
      )
    )
    (ok true)
  )
)

;; Send tip to creator
(define-public (send-tip (creator principal) (amount uint) (message (optional (string-utf8 140))))
  (let (
    (current-block (stacks-block-height))
    (tip-id (var-get total-tips-processed))
    (platform-fee (calculate-platform-fee amount))
    (creator-amount (calculate-creator-amount amount))
    (creator-data (unwrap! (map-get? creators { creator: creator }) ERR_CREATOR_NOT_FOUND))
  )
    (asserts! (>= amount (var-get min-tip-amount)) ERR_INVALID_AMOUNT)
    (asserts! (get verified creator-data) ERR_CREATOR_NOT_VERIFIED)

    ;; Transfer STX to creator
    (try! (stx-transfer? creator-amount tx-sender creator))

    ;; Transfer platform fee to contract
    (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))

    ;; Record the tip
    (map-set tips
      { tip-id: tip-id }
      {
        tipper: tx-sender,
        creator: creator,
        amount: amount,
        timestamp: current-block,
        message: message
      }
    )

    ;; Update creator stats
    (map-set creators
      { creator: creator }
      (merge creator-data
        {
          total-received: (+ (get total-received creator-data) creator-amount),
          tip-count: (+ (get tip-count creator-data) u1)
        }
      )
    )

    ;; Update platform stats
    (var-set total-tips-processed (+ tip-id u1))

    (ok tip-id)
  )
)

;; Create recurring subscription
(define-public (create-subscription (creator principal) (amount uint) (interval-blocks uint))
  (let (
    (current-block (stacks-block-height))
    (creator-data (unwrap! (map-get? creators { creator: creator }) ERR_CREATOR_NOT_FOUND))
  )
    (asserts! (>= amount (var-get min-tip-amount)) ERR_INVALID_AMOUNT)
    (asserts! (get verified creator-data) ERR_CREATOR_NOT_VERIFIED)
    (asserts! (>= interval-blocks u144) ERR_INVALID_DURATION) ;; Minimum 1 day (144 blocks)

    ;; Process first payment immediately
    (try! (send-tip creator amount none))

    ;; Create subscription
    (map-set recurring-subscriptions
      { subscriber: tx-sender, creator: creator }
      {
        amount: amount,
        interval-blocks: interval-blocks,
        last-payment: current-block,
        next-payment: (+ current-block interval-blocks),
        active: true,
        created-at: current-block
      }
    )

    (ok true)
  )
)

;; Process recurring payment
(define-public (process-recurring-payment (subscriber principal) (creator principal))
  (let (
    (current-block (stacks-block-height))
    (subscription (unwrap! (map-get? recurring-subscriptions { subscriber: subscriber, creator: creator }) ERR_SUBSCRIPTION_NOT_FOUND))
  )
    (asserts! (get active subscription) ERR_SUBSCRIPTION_EXPIRED)
    (asserts! (>= current-block (get next-payment subscription)) ERR_SUBSCRIPTION_EXPIRED)

    ;; Process payment from subscriber's balance
    (try! (as-contract (send-tip creator (get amount subscription) none)))

    ;; Update subscription
    (map-set recurring-subscriptions
      { subscriber: subscriber, creator: creator }
      (merge subscription
        {
          last-payment: current-block,
          next-payment: (+ current-block (get interval-blocks subscription))
        }
      )
    )

    (ok true)
  )
)

;; Cancel subscription
(define-public (cancel-subscription (creator principal))
  (let (
    (subscription (unwrap! (map-get? recurring-subscriptions { subscriber: tx-sender, creator: creator }) ERR_SUBSCRIPTION_NOT_FOUND))
  )
    (map-set recurring-subscriptions
      { subscriber: tx-sender, creator: creator }
      (merge subscription { active: false })
    )
    (ok true)
  )
)

;; Update creator bio
(define-public (update-creator-bio (bio (string-ascii 280)))
  (let (
    (creator-data (unwrap! (map-get? creators { creator: tx-sender }) ERR_CREATOR_NOT_FOUND))
  )
    (map-set creators
      { creator: tx-sender }
      (merge creator-data { bio: bio })
    )
    (ok true)
  )
)

;; Admin functions

;; Update platform fee (only contract owner)
(define-public (update-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee-percentage u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)

;; Update minimum tip amount (only contract owner)
(define-public (update-min-tip-amount (new-amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set min-tip-amount new-amount)
    (ok true)
  )
)

;; Withdraw platform earnings (only contract owner)
(define-public (withdraw-platform-earnings (amount uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= amount (stx-get-balance (as-contract tx-sender))) ERR_INSUFFICIENT_BALANCE)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (ok true)
  )
)
