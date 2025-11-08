;; RootYield - Decentralized Derivatives Protocol
;; Core smart contract implementing Root Contracts and dynamic risk management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-parameters (err u106))

;; Data Variables
(define-data-var protocol-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var total-root-contracts uint u0)
(define-data-var total-liquidity uint u0)
(define-data-var emergency-pause bool false)

;; Data Maps
(define-map root-contracts
  uint
  {
    creator: principal,
    asset-pair: (string-ascii 20),
    collateral-amount: uint,
    leverage: uint,
    risk-score: uint,
    created-at: uint,
    last-adjusted: uint,
    is-active: bool,
    yield-earned: uint
  }
)

(define-map user-positions
  { user: principal, contract-id: uint }
  {
    collateral: uint,
    entry-price: uint,
    current-value: uint,
    last-update: uint
  }
)

(define-map liquidity-pools
  (string-ascii 20)
  {
    total-liquidity: uint,
    pool-share-price: uint,
    accumulated-fees: uint,
    last-rebalance: uint
  }
)

(define-map user-pool-shares
  { user: principal, pool-id: (string-ascii 20) }
  {
    shares: uint,
    deposited-at: uint,
    rewards-claimed: uint
  }
)

(define-map root-token-balances
  principal
  uint
)

(define-map staked-positions
  principal
  {
    amount: uint,
    staked-at: uint,
    voting-power: uint,
    fee-share: uint
  }
)

(define-map behavioral-oracle-data
  (string-ascii 20)
  {
    volatility-index: uint,
    avg-liquidation-rate: uint,
    optimal-leverage: uint,
    last-update: uint
  }
)

;; Read-only functions

(define-read-only (get-root-contract (contract-id uint))
  (map-get? root-contracts contract-id)
)

(define-read-only (get-user-position (user principal) (contract-id uint))
  (map-get? user-positions { user: user, contract-id: contract-id })
)

(define-read-only (get-liquidity-pool (pool-id (string-ascii 20)))
  (map-get? liquidity-pools pool-id)
)

(define-read-only (get-pool-shares (user principal) (pool-id (string-ascii 20)))
  (map-get? user-pool-shares { user: user, pool-id: pool-id })
)

(define-read-only (get-root-balance (user principal))
  (default-to u0 (map-get? root-token-balances user))
)

(define-read-only (get-staked-position (user principal))
  (map-get? staked-positions user)
)

(define-read-only (get-protocol-stats)
  {
    total-contracts: (var-get total-root-contracts),
    total-liquidity: (var-get total-liquidity),
    fee-rate: (var-get protocol-fee-rate),
    is-paused: (var-get emergency-pause)
  }
)

(define-read-only (get-oracle-data (asset-pair (string-ascii 20)))
  (map-get? behavioral-oracle-data asset-pair)
)

(define-read-only (calculate-risk-score (collateral uint) (leverage uint) (volatility uint))
  (let
    (
      (base-risk (* leverage u100))
      (volatility-factor (/ (* volatility leverage) u1000))
      (collateral-factor (if (> collateral u1000000) u50 u100))
    )
    (+ base-risk (+ volatility-factor collateral-factor))
  )
)

;; Public functions

(define-public (create-root-contract 
  (asset-pair (string-ascii 20))
  (collateral-amount uint)
  (leverage uint))
  (let
    (
      (contract-id (+ (var-get total-root-contracts) u1))
      (current-block block-height)
      (oracle-data (default-to 
        { volatility-index: u500, avg-liquidation-rate: u10, optimal-leverage: u5, last-update: u0 }
        (get-oracle-data asset-pair)))
      (risk-score (calculate-risk-score collateral-amount leverage (get volatility-index oracle-data)))
    )
    (asserts! (not (var-get emergency-pause)) err-unauthorized)
    (asserts! (> collateral-amount u0) err-invalid-amount)
    (asserts! (and (>= leverage u1) (<= leverage u20)) err-invalid-parameters)
    
    (map-set root-contracts contract-id
      {
        creator: tx-sender,
        asset-pair: asset-pair,
        collateral-amount: collateral-amount,
        leverage: leverage,
        risk-score: risk-score,
        created-at: current-block,
        last-adjusted: current-block,
        is-active: true,
        yield-earned: u0
      }
    )
    
    (map-set user-positions 
      { user: tx-sender, contract-id: contract-id }
      {
        collateral: collateral-amount,
        entry-price: u100000, ;; Placeholder price
        current-value: (* collateral-amount leverage),
        last-update: current-block
      }
    )
    
    (var-set total-root-contracts contract-id)
    (ok contract-id)
  )
)

(define-public (add-liquidity (pool-id (string-ascii 20)) (amount uint))
  (let
    (
      (current-pool (default-to 
        { total-liquidity: u0, pool-share-price: u1000000, accumulated-fees: u0, last-rebalance: block-height }
        (get-liquidity-pool pool-id)))
      (new-total (+ (get total-liquidity current-pool) amount))
      (shares-to-mint (/ (* amount u1000000) (get pool-share-price current-pool)))
      (user-shares-data (default-to 
        { shares: u0, deposited-at: u0, rewards-claimed: u0 }
        (get-pool-shares tx-sender pool-id)))
    )
    (asserts! (not (var-get emergency-pause)) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set liquidity-pools pool-id
      (merge current-pool { total-liquidity: new-total })
    )
    
    (map-set user-pool-shares 
      { user: tx-sender, pool-id: pool-id }
      {
        shares: (+ (get shares user-shares-data) shares-to-mint),
        deposited-at: block-height,
        rewards-claimed: (get rewards-claimed user-shares-data)
      }
    )
    
    (var-set total-liquidity (+ (var-get total-liquidity) amount))
    (ok shares-to-mint)
  )
)

(define-public (stake-root-tokens (amount uint))
  (let
    (
      (current-balance (get-root-balance tx-sender))
      (current-stake (default-to 
        { amount: u0, staked-at: u0, voting-power: u0, fee-share: u0 }
        (get-staked-position tx-sender)))
      (new-amount (+ (get amount current-stake) amount))
      (voting-power (/ (* new-amount u150) u100)) ;; 1.5x voting power
    )
    (asserts! (not (var-get emergency-pause)) err-unauthorized)
    (asserts! (>= current-balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set root-token-balances tx-sender (- current-balance amount))
    
    (map-set staked-positions tx-sender
      {
        amount: new-amount,
        staked-at: block-height,
        voting-power: voting-power,
        fee-share: (/ new-amount u100) ;; 1% per token staked
      }
    )
    
    (ok new-amount)
  )
)

(define-public (adjust-contract-risk (contract-id uint) (new-leverage uint))
  (let
    (
      (contract-data (unwrap! (get-root-contract contract-id) err-not-found))
      (oracle-data (default-to 
        { volatility-index: u500, avg-liquidation-rate: u10, optimal-leverage: u5, last-update: u0 }
        (get-oracle-data (get asset-pair contract-data))))
      (new-risk (calculate-risk-score 
        (get collateral-amount contract-data) 
        new-leverage 
        (get volatility-index oracle-data)))
    )
    (asserts! (is-eq tx-sender (get creator contract-data)) err-unauthorized)
    (asserts! (get is-active contract-data) err-invalid-parameters)
    (asserts! (and (>= new-leverage u1) (<= new-leverage u20)) err-invalid-parameters)
    
    (map-set root-contracts contract-id
      (merge contract-data 
        { 
          leverage: new-leverage,
          risk-score: new-risk,
          last-adjusted: block-height
        }
      )
    )
    
    (ok true)
  )
)

(define-public (update-oracle-data 
  (asset-pair (string-ascii 20))
  (volatility uint)
  (liquidation-rate uint)
  (optimal-leverage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set behavioral-oracle-data asset-pair
      {
        volatility-index: volatility,
        avg-liquidation-rate: liquidation-rate,
        optimal-leverage: optimal-leverage,
        last-update: block-height
      }
    )
    
    (ok true)
  )
)

(define-public (mint-root-tokens (recipient principal) (amount uint))
  (let
    (
      (current-balance (get-root-balance recipient))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set root-token-balances recipient (+ current-balance amount))
    (ok amount)
  )
)

(define-public (close-position (contract-id uint))
  (let
    (
      (contract-data (unwrap! (get-root-contract contract-id) err-not-found))
      (position-data (unwrap! (get-user-position tx-sender contract-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator contract-data)) err-unauthorized)
    (asserts! (get is-active contract-data) err-invalid-parameters)
    
    (map-set root-contracts contract-id
      (merge contract-data { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (toggle-emergency-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set emergency-pause (not (var-get emergency-pause)))
    (ok (var-get emergency-pause))
  )
)

(define-public (set-protocol-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-parameters) ;; Max 10%
    (var-set protocol-fee-rate new-fee)
    (ok new-fee)
  )
)