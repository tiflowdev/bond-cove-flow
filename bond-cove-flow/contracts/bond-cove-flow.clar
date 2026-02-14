;; Bond Cove Flow - Decentralized Prediction Market
;; Simplified implementation for Stacks blockchain

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-market-closed (err u104))
(define-constant err-market-not-resolved (err u105))
(define-constant err-already-claimed (err u106))

;; Data Variables
(define-data-var market-nonce uint u0)

;; Data Maps
(define-map markets
    { market-id: uint }
    {
        creator: principal,
        description: (string-ascii 256),
        outcome-yes-pool: uint,
        outcome-no-pool: uint,
        total-liquidity: uint,
        resolved: bool,
        winning-outcome: bool,
        deadline: uint,
        resolution-time: uint
    }
)

(define-map predictions
    { market-id: uint, predictor: principal }
    {
        yes-amount: uint,
        no-amount: uint,
        claimed: bool
    }
)

(define-map user-reputation
    { user: principal }
    { 
        total-predictions: uint,
        correct-predictions: uint,
        reputation-score: uint
    }
)

;; Read-only functions
(define-read-only (get-market (market-id uint))
    (map-get? markets { market-id: market-id })
)

(define-read-only (get-prediction (market-id uint) (predictor principal))
    (map-get? predictions { market-id: market-id, predictor: predictor })
)

(define-read-only (get-user-reputation (user principal))
    (default-to 
        { total-predictions: u0, correct-predictions: u0, reputation-score: u0 }
        (map-get? user-reputation { user: user })
    )
)

(define-read-only (calculate-price (pool-size uint) (liquidity uint))
    ;; Simple bonding curve: price = pool-size / total-liquidity
    (if (is-eq liquidity u0)
        u50 ;; 50% initial price
        (/ (* pool-size u100) liquidity)
    )
)

(define-read-only (get-market-price (market-id uint) (outcome bool))
    (match (get-market market-id)
        market
        (let
            (
                (pool-size (if outcome 
                    (get outcome-yes-pool market)
                    (get outcome-no-pool market)))
                (liquidity (get total-liquidity market))
            )
            (ok (calculate-price pool-size liquidity))
        )
        err-not-found
    )
)

;; Public functions
(define-public (create-market (description (string-ascii 256)) (deadline uint))
    (let
        (
            (market-id (var-get market-nonce))
        )
        (asserts! (> deadline block-height) (err u107))
        (map-set markets
            { market-id: market-id }
            {
                creator: tx-sender,
                description: description,
                outcome-yes-pool: u0,
                outcome-no-pool: u0,
                total-liquidity: u0,
                resolved: false,
                winning-outcome: false,
                deadline: deadline,
                resolution-time: u0
            }
        )
        (var-set market-nonce (+ market-id u1))
        (ok market-id)
    )
)

(define-public (place-prediction (market-id uint) (outcome bool) (amount uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (existing-prediction (default-to 
                { yes-amount: u0, no-amount: u0, claimed: false }
                (get-prediction market-id tx-sender)
            ))
        )
        (asserts! (not (get resolved market)) err-market-closed)
        (asserts! (<= block-height (get deadline market)) err-market-closed)
        (asserts! (> amount u0) err-insufficient-balance)
        
        ;; Transfer STX to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        ;; Update market pools
        (map-set markets
            { market-id: market-id }
            (merge market {
                outcome-yes-pool: (if outcome 
                    (+ (get outcome-yes-pool market) amount)
                    (get outcome-yes-pool market)),
                outcome-no-pool: (if outcome
                    (get outcome-no-pool market)
                    (+ (get outcome-no-pool market) amount)),
                total-liquidity: (+ (get total-liquidity market) amount)
            })
        )
        
        ;; Update user prediction
        (map-set predictions
            { market-id: market-id, predictor: tx-sender }
            {
                yes-amount: (if outcome 
                    (+ (get yes-amount existing-prediction) amount)
                    (get yes-amount existing-prediction)),
                no-amount: (if outcome
                    (get no-amount existing-prediction)
                    (+ (get no-amount existing-prediction) amount)),
                claimed: false
            }
        )
        
        (ok true)
    )
)

(define-public (resolve-market (market-id uint) (winning-outcome bool))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator market)) err-owner-only)
        (asserts! (not (get resolved market)) err-market-closed)
        (asserts! (>= block-height (get deadline market)) (err u108))
        
        (map-set markets
            { market-id: market-id }
            (merge market {
                resolved: true,
                winning-outcome: winning-outcome,
                resolution-time: block-height
            })
        )
        (ok true)
    )
)

(define-public (claim-winnings (market-id uint))
    (let
        (
            (market (unwrap! (get-market market-id) err-not-found))
            (prediction (unwrap! (get-prediction market-id tx-sender) err-not-found))
        )
        (asserts! (get resolved market) err-market-not-resolved)
        (asserts! (not (get claimed prediction)) err-already-claimed)
        
        (let
            (
                (winning-pool (if (get winning-outcome market)
                    (get outcome-yes-pool market)
                    (get outcome-no-pool market)))
                (user-winning-amount (if (get winning-outcome market)
                    (get yes-amount prediction)
                    (get no-amount prediction)))
                (total-liquidity (get total-liquidity market))
                (payout (if (> winning-pool u0)
                    (/ (* user-winning-amount total-liquidity) winning-pool)
                    u0))
            )
            (asserts! (> payout u0) err-insufficient-balance)
            
            ;; Transfer winnings
            (try! (as-contract (stx-transfer? payout tx-sender tx-sender)))
            
            ;; Mark as claimed
            (map-set predictions
                { market-id: market-id, predictor: tx-sender }
                (merge prediction { claimed: true })
            )
            
            ;; Update reputation
            (update-reputation tx-sender true)
            
            (ok payout)
        )
    )
)

;; Private functions
(define-private (update-reputation (user principal) (correct bool))
    (let
        (
            (rep (get-user-reputation user))
        )
        (map-set user-reputation
            { user: user }
            {
                total-predictions: (+ (get total-predictions rep) u1),
                correct-predictions: (if correct 
                    (+ (get correct-predictions rep) u1)
                    (get correct-predictions rep)),
                reputation-score: (calculate-reputation-score
                    (+ (get total-predictions rep) u1)
                    (if correct 
                        (+ (get correct-predictions rep) u1)
                        (get correct-predictions rep)))
            }
        )
    )
)

(define-private (calculate-reputation-score (total uint) (correct uint))
    (if (is-eq total u0)
        u0
        (/ (* correct u1000) total) ;; Score out of 1000
    )
)