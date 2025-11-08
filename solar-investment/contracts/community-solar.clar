;; Community Solar Investment Pool Smart Contract
;; Enables community investment in solar projects with proportional returns

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-pool-closed (err u105))
(define-constant err-pool-active (err u106))
(define-constant err-already-exists (err u107))
(define-constant err-min-not-met (err u108))
(define-constant err-target-reached (err u109))
(define-constant err-invalid-status (err u110))

;; Data Variables
(define-data-var pool-counter uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% = 250 basis points

;; Pool Status Constants
(define-constant status-funding u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Data Maps
(define-map pools
    uint
    {
        name: (string-ascii 50),
        description: (string-ascii 200),
        target-amount: uint,
        current-amount: uint,
        min-investment: uint,
        energy-rate: uint, ;; Energy return rate in basis points
        status: uint,
        creator: principal,
        created-at: uint,
        deadline: uint,
        total-energy-generated: uint
    }
)

(define-map investments
    { pool-id: uint, investor: principal }
    {
        amount: uint,
        timestamp: uint,
        energy-claimed: uint
    }
)

(define-map investor-pools
    principal
    (list 50 uint)
)

(define-map pool-investors
    uint
    (list 100 principal)
)

;; Read-only functions
(define-read-only (get-pool (pool-id uint))
    (map-get? pools pool-id)
)

(define-read-only (get-investment (pool-id uint) (investor principal))
    (map-get? investments { pool-id: pool-id, investor: investor })
)

(define-read-only (get-investor-pools (investor principal))
    (default-to (list) (map-get? investor-pools investor))
)

(define-read-only (get-pool-investors (pool-id uint))
    (default-to (list) (map-get? pool-investors pool-id))
)

(define-read-only (get-pool-counter)
    (ok (var-get pool-counter))
)

(define-read-only (get-platform-fee-rate)
    (ok (var-get platform-fee-rate))
)

(define-read-only (calculate-share-percentage (pool-id uint) (investor principal))
    (match (get-pool pool-id)
        pool (match (get-investment pool-id investor)
            investment (if (> (get current-amount pool) u0)
                (ok (/ (* (get amount investment) u10000) (get current-amount pool)))
                (ok u0))
            (ok u0))
        err-not-found
    )
)

(define-read-only (calculate-energy-rewards (pool-id uint) (investor principal))
    (match (get-pool pool-id)
        pool (match (get-investment pool-id investor)
            investment (let
                (
                    (share (/ (* (get amount investment) u10000) (get current-amount pool)))
                    (total-energy (get total-energy-generated pool))
                    (investor-energy (/ (* total-energy share) u10000))
                    (unclaimed (- investor-energy (get energy-claimed investment)))
                )
                (ok unclaimed))
            (ok u0))
        err-not-found
    )
)

;; Private functions
(define-private (add-investor-to-pool (pool-id uint) (investor principal))
    (let
        (
            (current-investors (get-pool-investors pool-id))
        )
        (if (is-none (index-of current-investors investor))
            (map-set pool-investors pool-id (unwrap-panic (as-max-len? (append current-investors investor) u100)))
            true
        )
    )
)

(define-private (add-pool-to-investor (pool-id uint) (investor principal))
    (let
        (
            (current-pools (get-investor-pools investor))
        )
        (if (is-none (index-of current-pools pool-id))
            (map-set investor-pools investor (unwrap-panic (as-max-len? (append current-pools pool-id) u50)))
            true
        )
    )
)

;; Public functions
(define-public (create-pool (name (string-ascii 50)) (description (string-ascii 200)) 
                            (target-amount uint) (min-investment uint) 
                            (energy-rate uint) (deadline uint))
    (let
        (
            (pool-id (+ (var-get pool-counter) u1))
        )
        (asserts! (> target-amount u0) err-invalid-amount)
        (asserts! (> min-investment u0) err-invalid-amount)
        (asserts! (> deadline block-height) err-invalid-amount)
        (map-set pools pool-id {
            name: name,
            description: description,
            target-amount: target-amount,
            current-amount: u0,
            min-investment: min-investment,
            energy-rate: energy-rate,
            status: status-funding,
            creator: tx-sender,
            created-at: block-height,
            deadline: deadline,
            total-energy-generated: u0
        })
        (var-set pool-counter pool-id)
        (ok pool-id)
    )
)

(define-public (invest (pool-id uint) (amount uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
            (existing-investment (get-investment pool-id tx-sender))
        )
        (asserts! (is-eq (get status pool) status-funding) err-pool-closed)
        (asserts! (>= amount (get min-investment pool)) err-min-not-met)
        (asserts! (<= block-height (get deadline pool)) err-pool-closed)
        (asserts! (<= (+ (get current-amount pool) amount) (get target-amount pool)) err-target-reached)
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        (match existing-investment
            investment (map-set investments { pool-id: pool-id, investor: tx-sender }
                {
                    amount: (+ (get amount investment) amount),
                    timestamp: block-height,
                    energy-claimed: (get energy-claimed investment)
                })
            (begin
                (map-set investments { pool-id: pool-id, investor: tx-sender }
                    {
                        amount: amount,
                        timestamp: block-height,
                        energy-claimed: u0
                    })
                (add-investor-to-pool pool-id tx-sender)
                (add-pool-to-investor pool-id tx-sender)
            )
        )
        
        (map-set pools pool-id (merge pool { current-amount: (+ (get current-amount pool) amount) }))
        (ok true)
    )
)

(define-public (activate-pool (pool-id uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator pool)) err-unauthorized)
        (asserts! (is-eq (get status pool) status-funding) err-invalid-status)
        (asserts! (>= (get current-amount pool) (get target-amount pool)) err-min-not-met)
        
        (map-set pools pool-id (merge pool { status: status-active }))
        (ok true)
    )
)

(define-public (report-energy-generation (pool-id uint) (energy-amount uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator pool)) err-unauthorized)
        (asserts! (is-eq (get status pool) status-active) err-invalid-status)
        (asserts! (> energy-amount u0) err-invalid-amount)
        
        (map-set pools pool-id (merge pool { 
            total-energy-generated: (+ (get total-energy-generated pool) energy-amount) 
        }))
        (ok true)
    )
)

(define-public (claim-energy-rewards (pool-id uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
            (investment (unwrap! (get-investment pool-id tx-sender) err-not-found))
            (unclaimed (unwrap! (calculate-energy-rewards pool-id tx-sender) err-not-found))
        )
        (asserts! (> unclaimed u0) err-invalid-amount)
        (asserts! (is-eq (get status pool) status-active) err-invalid-status)
        
        (try! (as-contract (stx-transfer? unclaimed tx-sender tx-sender)))
        
        (map-set investments { pool-id: pool-id, investor: tx-sender }
            (merge investment { energy-claimed: (+ (get energy-claimed investment) unclaimed) }))
        (ok unclaimed)
    )
)

(define-public (withdraw-investment (pool-id uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
            (investment (unwrap! (get-investment pool-id tx-sender) err-not-found))
        )
        (asserts! (or (is-eq (get status pool) status-cancelled) 
                     (> block-height (get deadline pool))) err-pool-active)
        (asserts! (> (get amount investment) u0) err-insufficient-balance)
        
        (try! (as-contract (stx-transfer? (get amount investment) tx-sender tx-sender)))
        
        (map-delete investments { pool-id: pool-id, investor: tx-sender })
        (ok (get amount investment))
    )
)

(define-public (cancel-pool (pool-id uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator pool)) err-unauthorized)
        (asserts! (is-eq (get status pool) status-funding) err-invalid-status)
        
        (map-set pools pool-id (merge pool { status: status-cancelled }))
        (ok true)
    )
)

(define-public (complete-pool (pool-id uint))
    (let
        (
            (pool (unwrap! (get-pool pool-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator pool)) err-unauthorized)
        (asserts! (is-eq (get status pool) status-active) err-invalid-status)
        
        (map-set pools pool-id (merge pool { status: status-completed }))
        (ok true)
    )
)

(define-public (update-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-amount) ;; Max 10%
        (var-set platform-fee-rate new-fee)
        (ok true)
    )
)