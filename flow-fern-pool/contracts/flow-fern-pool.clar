;; FlowFern - Biomimetic Liquidity Lending Protocol
;; Core lending mechanics with tri-token system

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-pool-not-found (err u103))
(define-constant err-undercollateralized (err u104))

;; Token traits
(define-trait sip010-token
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-balance (principal) (response uint uint))
  )
)

;; Data variables
(define-data-var base-interest-rate uint u500)
(define-data-var collateral-ratio uint u15000)
(define-data-var total-liquidity uint u0)

;; Data maps
(define-map liquidity-pools
  { pool-id: uint }
  {
    total-supplied: uint,
    total-borrowed: uint,
    interest-rate: uint,
    active: bool
  }
)

(define-map user-deposits
  { user: principal, pool-id: uint }
  {
    amount: uint,
    frond-tokens: uint,
    timestamp: uint
  }
)

(define-map user-borrows
  { user: principal, pool-id: uint }
  {
    amount: uint,
    collateral: uint,
    timestamp: uint
  }
)

(define-map spore-balances
  { user: principal }
  { balance: uint }
)

;; Read-only functions
(define-read-only (get-pool-info (pool-id uint))
  (map-get? liquidity-pools { pool-id: pool-id })
)

(define-read-only (get-user-deposit (user principal) (pool-id uint))
  (map-get? user-deposits { user: user, pool-id: pool-id })
)

(define-read-only (get-user-borrow (user principal) (pool-id uint))
  (map-get? user-borrows { user: user, pool-id: pool-id })
)

(define-read-only (get-spore-balance (user principal))
  (default-to { balance: u0 } (map-get? spore-balances { user: user }))
)

(define-read-only (calculate-interest (principal-amount uint) (rate uint) (time-elapsed uint))
  (/ (* (* principal-amount rate) time-elapsed) u31536000000)
)

;; Public functions

;; Initialize liquidity pool
(define-public (create-pool (pool-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set liquidity-pools
      { pool-id: pool-id }
      {
        total-supplied: u0,
        total-borrowed: u0,
        interest-rate: (var-get base-interest-rate),
        active: true
      }
    ))
  )
)

;; Supply liquidity (receive FROND tokens)
(define-public (supply-liquidity (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
      (current-deposit (default-to { amount: u0, frond-tokens: u0, timestamp: u0 }
        (get-user-deposit tx-sender pool-id)))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (get active pool) err-pool-not-found)
    
    (map-set liquidity-pools
      { pool-id: pool-id }
      (merge pool { total-supplied: (+ (get total-supplied pool) amount) })
    )
    
    (map-set user-deposits
      { user: tx-sender, pool-id: pool-id }
      {
        amount: (+ (get amount current-deposit) amount),
        frond-tokens: (+ (get frond-tokens current-deposit) amount),
        timestamp: block-height
      }
    )
    
    (var-set total-liquidity (+ (var-get total-liquidity) amount))
    (ok true)
  )
)

;; Borrow against collateral
(define-public (borrow-liquidity (pool-id uint) (amount uint) (collateral-amount uint))
  (let
    (
      (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
      (required-collateral (/ (* amount (var-get collateral-ratio)) u10000))
      (current-borrow (default-to { amount: u0, collateral: u0, timestamp: u0 }
        (get-user-borrow tx-sender pool-id)))
    )
    (asserts! (>= collateral-amount required-collateral) err-undercollateralized)
    (asserts! (<= amount (get total-supplied pool)) err-insufficient-balance)
    
    (map-set liquidity-pools
      { pool-id: pool-id }
      (merge pool { total-borrowed: (+ (get total-borrowed pool) amount) })
    )
    
    (map-set user-borrows
      { user: tx-sender, pool-id: pool-id }
      {
        amount: (+ (get amount current-borrow) amount),
        collateral: (+ (get collateral current-borrow) collateral-amount),
        timestamp: block-height
      }
    )
    
    (ok true)
  )
)

;; Repay borrow and release collateral
(define-public (repay (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
      (borrow-info (unwrap! (get-user-borrow tx-sender pool-id) err-insufficient-balance))
      (interest (calculate-interest (get amount borrow-info) (get interest-rate pool) 
        (- block-height (get timestamp borrow-info))))
      (total-due (+ (get amount borrow-info) interest))
    )
    (asserts! (>= amount total-due) err-insufficient-balance)
    
    (map-set liquidity-pools
      { pool-id: pool-id }
      (merge pool { total-borrowed: (- (get total-borrowed pool) (get amount borrow-info)) })
    )
    
    (map-delete user-borrows { user: tx-sender, pool-id: pool-id })
    
    (award-spore-tokens tx-sender u100)
    
    (ok true)
  )
)

;; Withdraw supplied liquidity (burn FROND tokens)
(define-public (withdraw-liquidity (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
      (deposit (unwrap! (get-user-deposit tx-sender pool-id) err-insufficient-balance))
      (available-liquidity (- (get total-supplied pool) (get total-borrowed pool)))
    )
    (asserts! (<= amount (get amount deposit)) err-insufficient-balance)
    (asserts! (<= amount available-liquidity) err-insufficient-balance)
    
    (map-set liquidity-pools
      { pool-id: pool-id }
      (merge pool { total-supplied: (- (get total-supplied pool) amount) })
    )
    
    (map-set user-deposits
      { user: tx-sender, pool-id: pool-id }
      (merge deposit {
        amount: (- (get amount deposit) amount),
        frond-tokens: (- (get frond-tokens deposit) amount)
      })
    )
    
    (var-set total-liquidity (- (var-get total-liquidity) amount))
    (ok true)
  )
)

;; Award SPORE tokens for ecosystem participation
(define-private (award-spore-tokens (user principal) (amount uint))
  (let
    (
      (current-balance (get balance (get-spore-balance user)))
    )
    (map-set spore-balances
      { user: user }
      { balance: (+ current-balance amount) }
    )
  )
)

;; Admin: Update interest rate
(define-public (update-interest-rate (pool-id uint) (new-rate uint))
  (let
    (
      (pool (unwrap! (get-pool-info pool-id) err-pool-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set liquidity-pools
      { pool-id: pool-id }
      (merge pool { interest-rate: new-rate })
    ))
  )
)

;; Admin: Update collateral ratio
(define-public (set-collateral-ratio (new-ratio uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (var-set collateral-ratio new-ratio))
  )
)