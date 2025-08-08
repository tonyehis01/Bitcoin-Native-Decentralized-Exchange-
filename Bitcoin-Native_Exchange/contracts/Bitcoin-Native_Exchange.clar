;; Bitcoin-Native Decentralized Exchange (DEX)
;; A simple automated market maker (AMM) DEX for Bitcoin-based tokens

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-BALANCE (err u101))
(define-constant ERR-INVALID-AMOUNT (err u102))
(define-constant ERR-POOL-NOT-EXISTS (err u103))
(define-constant ERR-SLIPPAGE-TOO-HIGH (err u104))
(define-constant ERR-INSUFFICIENT-LIQUIDITY (err u105))
(define-constant ERR-ZERO-AMOUNT (err u106))
(define-constant ERR-IDENTICAL-TOKENS (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Fee rate (0.3% = 30 basis points)
(define-constant FEE-RATE u30)
(define-constant FEE-DENOMINATOR u10000)

;; Data structures
(define-map liquidity-pools 
  { token-a: principal, token-b: principal }
  { 
    reserve-a: uint,
    reserve-b: uint,
    total-supply: uint,
    fee-to: (optional principal)
  }
)

(define-map liquidity-positions
  { 
    pool-id: { token-a: principal, token-b: principal },
    provider: principal 
  }
  { liquidity: uint }
)

(define-map user-balances
  { user: principal, token: principal }
  { balance: uint }
)

;; Pool counter for unique identification
(define-data-var pool-counter uint u0)

;; Private helper functions (defined first to avoid interdependency)

;; Simple square root approximation function
(define-private (sqrt-approx (n uint))
  (if (<= n u1)
    n
    (if (<= n u4)
      u2
      (if (<= n u9)
        u3
        (if (<= n u16)
          u4
          (if (<= n u25)
            u5
            (if (<= n u36)
              u6
              (if (<= n u49)
                u7
                (if (<= n u64)
                  u8
                  (if (<= n u81)
                    u9
                    (if (<= n u100)
                      u10
                      ;; For larger numbers, use approximation
                      (let ((approx (/ n u10)))
                        (if (< (* approx approx) n)
                          (+ approx u1)
                          approx
                        )
                      )
                    )
                  )
                )
              )
            )
          )
        )
      )
    )
  )
)

;; Simple principal comparison for ordering
(define-private (simple-principal-compare (addr1 principal) (addr2 principal))
  ;; Use hash160 to create deterministic ordering of principals
  (< (hash160 (unwrap-panic (to-consensus-buff? addr1))) 
     (hash160 (unwrap-panic (to-consensus-buff? addr2))))
)

;; Get standardized pool ID (smaller address first)
(define-private (get-pool-id (token-a principal) (token-b principal))
  (if (simple-principal-compare token-a token-b)
    { token-a: token-a, token-b: token-b }
    { token-a: token-b, token-b: token-a }
  )
)

;; Calculate output amount using constant product formula with fees
(define-private (get-amount-out (amount-in uint) (reserve-in uint) (reserve-out uint))
  (let 
    (
      (amount-in-with-fee (- amount-in (/ (* amount-in FEE-RATE) FEE-DENOMINATOR)))
      (numerator (* amount-in-with-fee reserve-out))
      (denominator (+ reserve-in amount-in-with-fee))
    )
    (/ numerator denominator)
  )
)

;; Public functions

;; Create a new liquidity pool
(define-public (create-pool (token-a principal) (token-b principal) (amount-a uint) (amount-b uint))
  (let 
    (
      (pool-id (get-pool-id token-a token-b))
      (pool-exists (is-some (map-get? liquidity-pools pool-id)))
    )
    (asserts! (not pool-exists) ERR-POOL-NOT-EXISTS)
    (asserts! (> amount-a u0) ERR-ZERO-AMOUNT)
    (asserts! (> amount-b u0) ERR-ZERO-AMOUNT)
    (asserts! (not (is-eq token-a token-b)) ERR-IDENTICAL-TOKENS)
    
    ;; Initial liquidity is geometric mean of amounts
    (let ((initial-liquidity (sqrt-approx (* amount-a amount-b))))
      ;; Create pool
      (map-set liquidity-pools 
        pool-id
        {
          reserve-a: amount-a,
          reserve-b: amount-b,
          total-supply: initial-liquidity,
          fee-to: none
        }
      )
      
      ;; Set liquidity position
      (map-set liquidity-positions
        { pool-id: pool-id, provider: tx-sender }
        { liquidity: initial-liquidity }
      )
      
      ;; Update pool counter
      (var-set pool-counter (+ (var-get pool-counter) u1))
      
      (ok initial-liquidity)
    )
  )
)

;; Add liquidity to existing pool
(define-public (add-liquidity 
  (token-a principal) 
  (token-b principal) 
  (amount-a uint) 
  (amount-b uint)
  (min-liquidity uint))
  (let 
    (
      (pool-id (get-pool-id token-a token-b))
      (pool (unwrap! (map-get? liquidity-pools pool-id) ERR-POOL-NOT-EXISTS))
      (reserve-a (get reserve-a pool))
      (reserve-b (get reserve-b pool))
      (total-supply (get total-supply pool))
    )
    (asserts! (> amount-a u0) ERR-ZERO-AMOUNT)
    (asserts! (> amount-b u0) ERR-ZERO-AMOUNT)
    
    ;; Calculate liquidity to mint
    (let 
      (
        (liquidity-a (/ (* amount-a total-supply) reserve-a))
        (liquidity-b (/ (* amount-b total-supply) reserve-b))
        (liquidity (if (< liquidity-a liquidity-b) liquidity-a liquidity-b))
      )
      (asserts! (>= liquidity min-liquidity) ERR-SLIPPAGE-TOO-HIGH)
      
      ;; Update pool reserves
      (map-set liquidity-pools
        pool-id
        (merge pool {
          reserve-a: (+ reserve-a amount-a),
          reserve-b: (+ reserve-b amount-b),
          total-supply: (+ total-supply liquidity)
        })
      )
      
      ;; Update user liquidity position
      (let ((current-liquidity (default-to u0 (get liquidity (map-get? liquidity-positions { pool-id: pool-id, provider: tx-sender })))))
        (map-set liquidity-positions
          { pool-id: pool-id, provider: tx-sender }
          { liquidity: (+ current-liquidity liquidity) }
        )
      )
      
      (ok liquidity)
    )
  )
)

;; Remove liquidity from pool
(define-public (remove-liquidity 
  (token-a principal) 
  (token-b principal) 
  (liquidity-amount uint)
  (min-amount-a uint)
  (min-amount-b uint))
  (let 
    (
      (pool-id (get-pool-id token-a token-b))
      (pool (unwrap! (map-get? liquidity-pools pool-id) ERR-POOL-NOT-EXISTS))
      (user-liquidity (default-to u0 (get liquidity (map-get? liquidity-positions { pool-id: pool-id, provider: tx-sender }))))
      (total-supply (get total-supply pool))
      (reserve-a (get reserve-a pool))
      (reserve-b (get reserve-b pool))
    )
    (asserts! (>= user-liquidity liquidity-amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> liquidity-amount u0) ERR-ZERO-AMOUNT)
    
    ;; Calculate amounts to withdraw
    (let 
      (
        (amount-a (/ (* liquidity-amount reserve-a) total-supply))
        (amount-b (/ (* liquidity-amount reserve-b) total-supply))
      )
      (asserts! (>= amount-a min-amount-a) ERR-SLIPPAGE-TOO-HIGH)
      (asserts! (>= amount-b min-amount-b) ERR-SLIPPAGE-TOO-HIGH)
      
      ;; Update pool
      (map-set liquidity-pools
        pool-id
        (merge pool {
          reserve-a: (- reserve-a amount-a),
          reserve-b: (- reserve-b amount-b),
          total-supply: (- total-supply liquidity-amount)
        })
      )
      
      ;; Update user position
      (map-set liquidity-positions
        { pool-id: pool-id, provider: tx-sender }
        { liquidity: (- user-liquidity liquidity-amount) }
      )
      
      (ok { amount-a: amount-a, amount-b: amount-b })
    )
  )
)

;; Swap tokens
(define-public (swap 
  (token-in principal) 
  (token-out principal) 
  (amount-in uint) 
  (min-amount-out uint))
  (let 
    (
      (pool-id (get-pool-id token-in token-out))
      (pool (unwrap! (map-get? liquidity-pools pool-id) ERR-POOL-NOT-EXISTS))
      (is-token-a (is-eq token-in (get token-a pool-id)))
    )
    (asserts! (> amount-in u0) ERR-ZERO-AMOUNT)
    
    (let 
      (
        (reserve-in (if is-token-a (get reserve-a pool) (get reserve-b pool)))
        (reserve-out (if is-token-a (get reserve-b pool) (get reserve-a pool)))
        (amount-out (get-amount-out amount-in reserve-in reserve-out))
      )
      (asserts! (>= amount-out min-amount-out) ERR-SLIPPAGE-TOO-HIGH)
      (asserts! (< amount-out reserve-out) ERR-INSUFFICIENT-LIQUIDITY)
      
      ;; Update reserves
      (map-set liquidity-pools
        pool-id
        (merge pool 
          (if is-token-a 
            { 
              reserve-a: (+ (get reserve-a pool) amount-in),
              reserve-b: (- (get reserve-b pool) amount-out)
            }
            { 
              reserve-a: (- (get reserve-a pool) amount-out),
              reserve-b: (+ (get reserve-b pool) amount-in)
            }
          )
        )
      )
      
      (ok amount-out)
    )
  )
)

;; Read-only functions

;; Get pool information
(define-read-only (get-pool (token-a principal) (token-b principal))
  (map-get? liquidity-pools (get-pool-id token-a token-b))
)

;; Get user liquidity position
(define-read-only (get-liquidity-position (token-a principal) (token-b principal) (user principal))
  (map-get? liquidity-positions { pool-id: (get-pool-id token-a token-b), provider: user })
)

;; Get output amount for a given input
(define-read-only (get-amount-out-quote (token-in principal) (token-out principal) (amount-in uint))
  (let 
    (
      (pool-id (get-pool-id token-in token-out))
      (pool (unwrap! (map-get? liquidity-pools pool-id) ERR-POOL-NOT-EXISTS))
      (is-token-a (is-eq token-in (get token-a pool-id)))
    )
    (let 
      (
        (reserve-in (if is-token-a (get reserve-a pool) (get reserve-b pool)))
        (reserve-out (if is-token-a (get reserve-b pool) (get reserve-a pool)))
      )
      (ok (get-amount-out amount-in reserve-in reserve-out))
    )
  )
)