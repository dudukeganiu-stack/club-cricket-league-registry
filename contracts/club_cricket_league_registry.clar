;; title: club_cricket_league_registry
;; version: 1.0.0
;; summary: Smart contract for Club Cricket League Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var league-owner principal tx-sender)
(define-data-var total-clubs uint u0)

(define-map clubs
  { club-id: uint }
  { 
    name: (string-ascii 100),
    owner: principal,
    wins: uint,
    losses: uint,
    created-at: uint
  }
)

(define-map club-players
  { club-id: uint, player-index: uint }
  { 
    player-name: (string-ascii 50),
    jersey-number: uint
  }
)

(define-map matches
  { match-id: uint }
  {
    club-a: uint,
    club-b: uint,
    winner: uint,
    played-at: uint
  }
)

(define-read-only (get-club (club-id uint))
  (map-get? clubs { club-id: club-id })
)

(define-read-only (get-match (match-id uint))
  (map-get? matches { match-id: match-id })
)

(define-read-only (get-total-clubs)
  (ok (var-get total-clubs))
)

(define-public (register-club (name (string-ascii 100)))
  (let (
    (new-club-id (+ (var-get total-clubs) u1))
  )
    (if (> (len name) u0)
      (begin
        (map-set clubs
          { club-id: new-club-id }
          {
            name: name,
            owner: tx-sender,
            wins: u0,
            losses: u0,
            created-at: burn-block-height
          }
        )
        (var-set total-clubs new-club-id)
        (ok new-club-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-player (club-id uint) (player-name (string-ascii 50)) (jersey-number uint))
  (let (
    (club (map-get? clubs { club-id: club-id }))
  )
    (match club
      club-data
        (if (is-eq tx-sender (get owner club-data))
          (begin
            (map-set club-players
              { club-id: club-id, player-index: jersey-number }
              { player-name: player-name, jersey-number: jersey-number }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-match (match-id uint) (club-a uint) (club-b uint) (winner uint))
  (let (
    (club-a-data (map-get? clubs { club-id: club-a }))
    (club-b-data (map-get? clubs { club-id: club-b }))
  )
    (if (and (is-some club-a-data) (is-some club-b-data))
      (begin
        (map-set matches
          { match-id: match-id }
          {
            club-a: club-a,
            club-b: club-b,
            winner: winner,
            played-at: burn-block-height
          }
        )
        (if (is-eq winner club-a)
          (map-set clubs
            { club-id: club-a }
            (merge (unwrap-panic club-a-data) { wins: (+ (get wins (unwrap-panic club-a-data)) u1) })
          )
          (map-set clubs
            { club-id: club-b }
            (merge (unwrap-panic club-b-data) { wins: (+ (get wins (unwrap-panic club-b-data)) u1) })
          )
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-club-name (club-id uint) (new-name (string-ascii 100)))
  (let (
    (club (map-get? clubs { club-id: club-id }))
  )
    (match club
      club-data
        (if (is-eq tx-sender (get owner club-data))
          (begin
            (map-set clubs
              { club-id: club-id }
              (merge club-data { name: new-name })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
