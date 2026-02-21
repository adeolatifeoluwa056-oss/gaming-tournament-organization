;; title: gaming_tournament_organization
;; version: 1.0.0
;; summary: Smart contract for Gaming Tournament Organization

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u1001))
(define-constant ERR-TOURNAMENT-NOT-FOUND (err u1002))
(define-constant ERR-PLAYER-NOT-FOUND (err u1003))
(define-constant ERR-INVALID-ENTRY-FEE (err u1004))
(define-constant ERR-TOURNAMENT-CLOSED (err u1005))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1006))
(define-constant ERR-INVALID-TOURNAMENT-STATE (err u1007))
(define-constant ERR-PLAYER-ALREADY-REGISTERED (err u1008))
(define-constant ERR-WINNER-NOT-FOUND (err u1009))

(define-data-var tournament-counter uint u0)
(define-data-var total-prize-pool uint u0)

(define-map tournaments
  { tournament-id: uint }
  {
    name: (string-ascii 100),
    organizer: principal,
    entry-fee: uint,
    max-players: uint,
    current-players: uint,
    prize-pool: uint,
    status: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    created-at: uint
  }
)

(define-map tournament-players
  { tournament-id: uint, player: principal }
  {
    score: uint,
    position: uint,
    joined-at: uint,
    status: (string-ascii 20)
  }
)

(define-map player-balances
  { player: principal }
  { balance: uint }
)

(define-map tournament-winners
  { tournament-id: uint }
  {
    winner: principal,
    prize-amount: uint,
    claimed: bool,
    claimed-at: uint
  }
)

(define-read-only (get-tournament-info (tournament-id uint))
  (map-get? tournaments { tournament-id: tournament-id })
)

(define-read-only (get-player-status (tournament-id uint) (player principal))
  (map-get? tournament-players { tournament-id: tournament-id, player: player })
)

(define-read-only (get-player-balance (player principal))
  (default-to { balance: u0 } (map-get? player-balances { player: player }))
)

(define-read-only (get-tournament-winner (tournament-id uint))
  (map-get? tournament-winners { tournament-id: tournament-id })
)

(define-read-only (get-tournament-counter)
  (var-get tournament-counter)
)

(define-public (create-tournament (name (string-ascii 100)) (entry-fee uint) (max-players uint) (duration-blocks uint))
  (let
    (
      (tournament-id (var-get tournament-counter))
      (start-block burn-block-height)
      (end-block (+ burn-block-height duration-blocks))
    )
    (asserts! (> max-players u0) ERR-INVALID-ENTRY-FEE)
    (asserts! (> entry-fee u0) ERR-INVALID-ENTRY-FEE)
    (map-insert tournaments
      { tournament-id: tournament-id }
      {
        name: name,
        organizer: tx-sender,
        entry-fee: entry-fee,
        max-players: max-players,
        current-players: u0,
        prize-pool: u0,
        status: "open",
        start-block: start-block,
        end-block: end-block,
        created-at: burn-block-height
      }
    )
    (var-set tournament-counter (+ tournament-id u1))
    (ok tournament-id)
  )
)

(define-public (register-player (tournament-id uint))
  (let
    (
      (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-TOURNAMENT-NOT-FOUND))
      (current-balance (get balance (get-player-balance tx-sender)))
      (entry-fee (get entry-fee tournament))
      (current-players (get current-players tournament))
      (max-players (get max-players tournament))
    )
    (asserts! (is-eq (get status tournament) "open") ERR-TOURNAMENT-CLOSED)
    (asserts! (< current-players max-players) ERR-TOURNAMENT-CLOSED)
    (asserts! (>= current-balance entry-fee) ERR-INSUFFICIENT-BALANCE)
    (asserts! (is-none (map-get? tournament-players { tournament-id: tournament-id, player: tx-sender })) ERR-PLAYER-ALREADY-REGISTERED)
    (map-insert tournament-players
      { tournament-id: tournament-id, player: tx-sender }
      {
        score: u0,
        position: u0,
        joined-at: burn-block-height,
        status: "active"
      }
    )
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tournament {
        current-players: (+ current-players u1),
        prize-pool: (+ (get prize-pool tournament) entry-fee)
      })
    )
    (map-set player-balances
      { player: tx-sender }
      { balance: (- current-balance entry-fee) }
    )
    (var-set total-prize-pool (+ (var-get total-prize-pool) entry-fee))
    (ok true)
  )
)

(define-public (update-player-score (tournament-id uint) (player principal) (new-score uint))
  (let
    (
      (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-TOURNAMENT-NOT-FOUND))
      (player-data (unwrap! (map-get? tournament-players { tournament-id: tournament-id, player: player }) ERR-PLAYER-NOT-FOUND))
    )
    (asserts! (is-eq (get organizer tournament) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status tournament) "active") ERR-INVALID-TOURNAMENT-STATE)
    (map-set tournament-players
      { tournament-id: tournament-id, player: player }
      (merge player-data { score: new-score })
    )
    (ok true)
  )
)

(define-public (close-tournament (tournament-id uint) (winner principal))
  (let
    (
      (tournament (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-TOURNAMENT-NOT-FOUND))
      (prize-pool (get prize-pool tournament))
      (winner-data (unwrap! (map-get? tournament-players { tournament-id: tournament-id, player: winner }) ERR-WINNER-NOT-FOUND))
    )
    (asserts! (is-eq (get organizer tournament) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status tournament) "open") ERR-INVALID-TOURNAMENT-STATE)
    (map-insert tournament-winners
      { tournament-id: tournament-id }
      {
        winner: winner,
        prize-amount: prize-pool,
        claimed: false,
        claimed-at: u0
      }
    )
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tournament { status: "closed" })
    )
    (ok true)
  )
)

(define-public (claim-prize (tournament-id uint))
  (let
    (
      (winner-info (unwrap! (map-get? tournament-winners { tournament-id: tournament-id }) ERR-WINNER-NOT-FOUND))
      (current-balance (get balance (get-player-balance tx-sender)))
      (prize-amount (get prize-amount winner-info))
    )
    (asserts! (is-eq (get winner winner-info) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (not (get claimed winner-info)) ERR-INVALID-TOURNAMENT-STATE)
    (map-set tournament-winners
      { tournament-id: tournament-id }
      (merge winner-info { claimed: true, claimed-at: burn-block-height })
    )
    (map-set player-balances
      { player: tx-sender }
      { balance: (+ current-balance prize-amount) }
    )
    (ok prize-amount)
  )
)
