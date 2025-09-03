
;; title: fantasy-league-manager
;; version: 1.0.0
;; summary: Sports Fantasy League Management System
;; description: A decentralized fantasy sports platform with player statistics integration, league management, and automated prize distribution

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-LEAGUE-NOT-FOUND (err u101))
(define-constant ERR-LEAGUE-FULL (err u102))
(define-constant ERR-ALREADY-JOINED (err u103))
(define-constant ERR-SEASON-NOT-ACTIVE (err u104))
(define-constant ERR-PLAYER-NOT-FOUND (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-INVALID-LINEUP (err u107))
(define-constant ERR-SEASON-ENDED (err u108))
(define-constant ERR-NOT-LEAGUE-MEMBER (err u109))

(define-constant MAX-LEAGUE-SIZE u12)
(define-constant LINEUP-SIZE u5)
(define-constant ENTRY-FEE u1000000) ;; 1 STX in microSTX

;; data vars
(define-data-var next-league-id uint u1)
(define-data-var next-player-id uint u1)
(define-data-var current-season uint u1)
(define-data-var season-active bool true)

;; data maps
(define-map leagues
  uint
  {
    name: (string-ascii 64),
    creator: principal,
    entry-fee: uint,
    max-members: uint,
    current-members: uint,
    prize-pool: uint,
    season: uint,
    active: bool
  }
)

(define-map league-members
  { league-id: uint, member: principal }
  {
    joined-at: uint,
    total-points: uint,
    lineup: (list 5 uint)
  }
)

(define-map players
  uint
  {
    name: (string-ascii 32),
    position: (string-ascii 16),
    team: (string-ascii 32),
    points: uint,
    games-played: uint,
    active: bool
  }
)

(define-map user-balances principal uint)

;; public functions

;; Create a new fantasy league
(define-public (create-league (name (string-ascii 64)))
  (let
    (
      (league-id (var-get next-league-id))
    )
    (asserts! (var-get season-active) ERR-SEASON-NOT-ACTIVE)
    (map-set leagues league-id
      {
        name: name,
        creator: tx-sender,
        entry-fee: ENTRY-FEE,
        max-members: MAX-LEAGUE-SIZE,
        current-members: u0,
        prize-pool: u0,
        season: (var-get current-season),
        active: true
      }
    )
    (var-set next-league-id (+ league-id u1))
    (ok league-id)
  )
)

;; Join a fantasy league
(define-public (join-league (league-id uint))
  (let
    (
      (league (unwrap! (map-get? leagues league-id) ERR-LEAGUE-NOT-FOUND))
      (user-balance (default-to u0 (map-get? user-balances tx-sender)))
    )
    (asserts! (get active league) ERR-SEASON-NOT-ACTIVE)
    (asserts! (< (get current-members league) (get max-members league)) ERR-LEAGUE-FULL)
    (asserts! (is-none (map-get? league-members { league-id: league-id, member: tx-sender })) ERR-ALREADY-JOINED)
    (asserts! (>= user-balance (get entry-fee league)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Deduct entry fee
    (map-set user-balances tx-sender (- user-balance (get entry-fee league)))
    
    ;; Update league
    (map-set leagues league-id
      (merge league
        {
          current-members: (+ (get current-members league) u1),
          prize-pool: (+ (get prize-pool league) (get entry-fee league))
        }
      )
    )
    
    ;; Add member
    (map-set league-members
      { league-id: league-id, member: tx-sender }
      {
        joined-at: stacks-block-height,
        total-points: u0,
        lineup: (list)
      }
    )
    
    (ok true)
  )
)

;; Set lineup for a league
(define-public (set-lineup (league-id uint) (player-ids (list 5 uint)))
  (let
    (
      (league (unwrap! (map-get? leagues league-id) ERR-LEAGUE-NOT-FOUND))
      (member (unwrap! (map-get? league-members { league-id: league-id, member: tx-sender }) ERR-NOT-LEAGUE-MEMBER))
    )
    (asserts! (get active league) ERR-SEASON-NOT-ACTIVE)
    (asserts! (is-eq (len player-ids) LINEUP-SIZE) ERR-INVALID-LINEUP)
    (asserts! (validate-lineup player-ids) ERR-INVALID-LINEUP)
    
    (map-set league-members
      { league-id: league-id, member: tx-sender }
      (merge member { lineup: player-ids })
    )
    
    (ok true)
  )
)

;; Add a new player (only contract owner)
(define-public (add-player (name (string-ascii 32)) (position (string-ascii 16)) (team (string-ascii 32)))
  (let
    (
      (player-id (var-get next-player-id))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set players player-id
      {
        name: name,
        position: position,
        team: team,
        points: u0,
        games-played: u0,
        active: true
      }
    )
    
    (var-set next-player-id (+ player-id u1))
    (ok player-id)
  )
)

;; Update player stats (only contract owner)
(define-public (update-player-stats (player-id uint) (points-to-add uint))
  (let
    (
      (player (unwrap! (map-get? players player-id) ERR-PLAYER-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (get active player) ERR-PLAYER-NOT-FOUND)
    
    (map-set players player-id
      (merge player
        {
          points: (+ (get points player) points-to-add),
          games-played: (+ (get games-played player) u1)
        }
      )
    )
    
    (ok true)
  )
)

;; Calculate and distribute prizes for a league
(define-public (distribute-prizes (league-id uint) (winner principal))
  (let
    (
      (league (unwrap! (map-get? leagues league-id) ERR-LEAGUE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator league)) ERR-NOT-AUTHORIZED)
    (asserts! (not (var-get season-active)) ERR-SEASON-NOT-ACTIVE)
    
    (let
      (
        (current-balance (default-to u0 (map-get? user-balances winner)))
        (prize-amount (get prize-pool league))
      )
      (map-set user-balances winner (+ current-balance prize-amount))
      (map-set leagues league-id (merge league { prize-pool: u0, active: false }))
      (ok winner)
    )
  )
)

;; Deposit STX to user balance
(define-public (deposit)
  (let
    (
      (amount (stx-get-balance tx-sender))
      (current-balance (default-to u0 (map-get? user-balances tx-sender)))
    )
    (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set user-balances tx-sender (+ current-balance amount))
    
    (ok amount)
  )
)

;; Withdraw STX from user balance
(define-public (withdraw (amount uint))
  (let
    (
      (current-balance (default-to u0 (map-get? user-balances tx-sender)))
    )
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-FUNDS)
    
    (map-set user-balances tx-sender (- current-balance amount))
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (ok amount)
  )
)

;; Season management (only contract owner)
(define-public (end-season)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set season-active false)
    (ok true)
  )
)

(define-public (start-new-season)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set current-season (+ (var-get current-season) u1))
    (var-set season-active true)
    (ok (var-get current-season))
  )
)

;; read only functions

(define-read-only (get-league (league-id uint))
  (map-get? leagues league-id)
)

(define-read-only (get-player (player-id uint))
  (map-get? players player-id)
)

(define-read-only (get-league-member (league-id uint) (member principal))
  (map-get? league-members { league-id: league-id, member: member })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user))
)

(define-read-only (get-season-info)
  {
    current-season: (var-get current-season),
    season-active: (var-get season-active)
  }
)

(define-read-only (calculate-lineup-points (lineup (list 5 uint)))
  (fold + (map get-player-points lineup) u0)
)

(define-read-only (get-league-standings (league-id uint))
  (let
    (
      (league (unwrap! (map-get? leagues league-id) ERR-LEAGUE-NOT-FOUND))
    )
    (ok (get current-members league))
  )
)

;; private functions

(define-private (validate-lineup (player-ids (list 5 uint)))
  (and
    (is-eq (len player-ids) LINEUP-SIZE)
    (fold and (map is-valid-player player-ids) true)
  )
)

(define-private (is-valid-player (player-id uint))
  (match (map-get? players player-id)
    player (get active player)
    false
  )
)

(define-private (get-player-points (player-id uint))
  (match (map-get? players player-id)
    player (get points player)
    u0
  )
)

