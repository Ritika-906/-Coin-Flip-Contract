;; Coin Flip Contract
;; A simple heads/tails betting contract with random outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-insufficient-bet (err u100))
(define-constant err-invalid-choice (err u101))
(define-constant err-contract-balance-low (err u102))
(define-constant err-transfer-failed (err u103))

;; Minimum bet amount (0.1 STX)
(define-constant min-bet-amount u100000)

;; Data variables
(define-data-var total-games-played uint u0)
(define-data-var total-winnings-paid uint u0)

;; Map to track player stats
(define-map player-stats principal {games-played: uint, games-won: uint, total-bet: uint, total-won: uint})

;; Function 1: Place a bet on coin flip
;; choice: u0 for heads, u1 for tails
(define-public (flip-coin (bet-amount uint) (choice uint))
  (let (
    (player tx-sender)
    ;; Create pseudo-randomness using available data
    (random-seed (+ bet-amount 
                   (var-get total-games-played) 
                   choice
                   u42)) ;; Add a constant for more entropy
    (coin-result (mod random-seed u2))
    (player-wins (is-eq choice coin-result))
    (payout-amount (* bet-amount u2))
  )
    ;; Validate bet amount
    (asserts! (>= bet-amount min-bet-amount) err-insufficient-bet)
    
    ;; Validate choice (0 or 1 only)
    (asserts! (or (is-eq choice u0) (is-eq choice u1)) err-invalid-choice)
    
    ;; Check contract has enough balance for potential payout
    (asserts! (>= (stx-get-balance (as-contract tx-sender)) payout-amount) err-contract-balance-low)
    
    ;; Transfer bet amount from player to contract
    (try! (stx-transfer? bet-amount player (as-contract tx-sender)))
    
    ;; Update game statistics
    (var-set total-games-played (+ (var-get total-games-played) u1))
    
    ;; Update player stats
    (let ((current-stats (default-to {games-played: u0, games-won: u0, total-bet: u0, total-won: u0} 
                                   (map-get? player-stats player))))
      (map-set player-stats player {
        games-played: (+ (get games-played current-stats) u1),
        games-won: (if player-wins (+ (get games-won current-stats) u1) (get games-won current-stats)),
        total-bet: (+ (get total-bet current-stats) bet-amount),
        total-won: (if player-wins (+ (get total-won current-stats) payout-amount) (get total-won current-stats))
      }))
    
    ;; Handle win/loss
    (if player-wins
      (begin
        ;; Player wins - pay out double the bet
        (try! (as-contract (stx-transfer? payout-amount tx-sender player)))
        (var-set total-winnings-paid (+ (var-get total-winnings-paid) payout-amount))
        (ok {result: "win", choice: choice, coin-result: coin-result, payout: payout-amount}))
      ;; Player loses - contract keeps the bet
      (ok {result: "lose", choice: choice, coin-result: coin-result, payout: u0}))))

;; Function 2: Get game statistics and player info
(define-read-only (get-game-stats (player (optional principal)))
  (let (
    (total-games (var-get total-games-played))
    (total-paid (var-get total-winnings-paid))
    (contract-balance (stx-get-balance (as-contract tx-sender)))
  )
    (match player
      some-player 
        (let ((player-data (map-get? player-stats some-player)))
          (ok {
            contract-stats: {
              total-games: total-games,
              total-winnings-paid: total-paid,
              contract-balance: contract-balance,
              min-bet: min-bet-amount
            },
            player-stats: player-data
          }))
      ;; If no player specified, return only contract stats
      (ok {
        contract-stats: {
          total-games: total-games,
          total-winnings-paid: total-paid,
          contract-balance: contract-balance,
          min-bet: min-bet-amount
        },
        player-stats: none
      }))))

;; Helper function to fund the contract (only owner can call)
(define-public (fund-contract (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) (err u999))
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (ok true)))