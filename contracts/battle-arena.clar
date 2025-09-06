;; Battle Arena Contract
;; Strategic combat system for Pixelgear NFTs with turn-based battles

;; Error constants
(define-constant err-owner-only (err u400))
(define-constant err-not-authorized (err u401))
(define-constant err-battle-not-found (err u402))
(define-constant err-invalid-gear (err u403))
(define-constant err-gear-not-owned (err u404))
(define-constant err-battle-already-active (err u405))
(define-constant err-battle-finished (err u406))
(define-constant err-insufficient-wager (err u407))
(define-constant err-same-player (err u408))
(define-constant err-gear-in-battle (err u409))
(define-constant err-invalid-parameters (err u410))

;; Contract owner
(define-constant contract-owner tx-sender)

;; Battle system configuration
(define-data-var battle-counter uint u0)
(define-data-var min-battle-wager uint u100000) ;; 0.1 STX minimum
(define-data-var arena-fee-percent uint u5) ;; 5% fee
(define-data-var battle-timeout uint u1440) ;; ~10 hours timeout

;; Battle data structure
(define-map battles
  { battle-id: uint }
  {
    challenger: principal,
    defender: principal,
    challenger-gear: uint,
    defender-gear: uint,
    wager: uint,
    battle-status: (string-ascii 20), ;; "pending", "active", "finished"
    winner: (optional principal),
    battle-log: (string-ascii 500),
    created-at: uint,
    finished-at: uint,
    experience-gained: uint
  }
)

;; Player battle statistics
(define-map player-battle-stats
  { player: principal }
  {
    total-battles: uint,
    wins: uint,
    losses: uint,
    total-wagers: uint,
    total-winnings: uint,
    experience-earned: uint,
    current-ranking: uint,
    highest-win-streak: uint,
    current-win-streak: uint
  }
)

;; Gear battle experience and performance tracking
(define-map gear-battle-experience
  { token-id: uint }
  {
    battles-fought: uint,
    victories: uint,
    experience-points: uint,
    battle-rating: uint,
    damage-taken: uint,
    damage-dealt: uint,
    currently-in-battle: bool,
    last-battle: uint
  }
)

;; Active battle queue for matchmaking
(define-map battle-queue
  { queue-position: uint }
  {
    player: principal,
    gear-id: uint,
    wager: uint,
    preferred-opponent-rating: uint,
    queue-time: uint
  }
)

(define-data-var queue-length uint u0)

;; Create a new battle challenge
(define-public (challenge-to-battle (defender principal) (challenger-gear-id uint) (defender-gear-id uint) (wager uint))
  (let
    (
      (battle-id (+ (var-get battle-counter) u1))
      (challenger-gear-exp (get-gear-experience challenger-gear-id))
      (defender-gear-exp (get-gear-experience defender-gear-id))
      (min-wager (var-get min-battle-wager))
    )
    ;; Validation checks
    (asserts! (not (is-eq tx-sender defender)) err-same-player)
    (asserts! (>= wager min-wager) err-insufficient-wager)
    (asserts! (is-gear-owned-by tx-sender challenger-gear-id) err-gear-not-owned)
    (asserts! (is-gear-owned-by defender defender-gear-id) err-gear-not-owned)
    (asserts! (not (get currently-in-battle challenger-gear-exp)) err-gear-in-battle)
    (asserts! (not (get currently-in-battle defender-gear-exp)) err-gear-in-battle)
    
    ;; Transfer wager to contract
    (try! (stx-transfer? wager tx-sender (as-contract tx-sender)))
    
    ;; Mark gear as in battle
    (map-set gear-battle-experience
      { token-id: challenger-gear-id }
      (merge challenger-gear-exp { currently-in-battle: true })
    )
    
    (map-set gear-battle-experience
      { token-id: defender-gear-id }
      (merge defender-gear-exp { currently-in-battle: true })
    )
    
    ;; Create battle record
    (map-set battles
      { battle-id: battle-id }
      {
        challenger: tx-sender,
        defender: defender,
        challenger-gear: challenger-gear-id,
        defender-gear: defender-gear-id,
        wager: wager,
        battle-status: "pending",
        winner: none,
        battle-log: "",
        created-at: stacks-block-height,
        finished-at: u0,
        experience-gained: u0
      }
    )
    
    (var-set battle-counter battle-id)
    (ok battle-id)
  )
)

;; Accept a battle challenge and execute combat
(define-public (accept-battle (battle-id uint))
  (let
    (
      (battle (unwrap! (map-get? battles { battle-id: battle-id }) err-battle-not-found))
      (wager (get wager battle))
    )
    ;; Validation
    (asserts! (is-eq tx-sender (get defender battle)) err-not-authorized)
    (asserts! (is-eq (get battle-status battle) "pending") err-battle-finished)
    
    ;; Defender pays wager
    (try! (stx-transfer? wager tx-sender (as-contract tx-sender)))
    
    ;; Execute the battle
    (let
      (
        (battle-result (execute-battle-simulation battle))
        (winner (get winner battle-result))
        (battle-log (get log battle-result))
        (exp-gained (get experience battle-result))
      )
      ;; Update battle record
      (map-set battles
        { battle-id: battle-id }
        (merge battle {
          battle-status: "finished",
          winner: (some winner),
          battle-log: battle-log,
          finished-at: stacks-block-height,
          experience-gained: exp-gained
        })
      )
      
      ;; Distribute winnings
      (let
        (
          (total-pot (* wager u2))
          (arena-fee (/ (* total-pot (var-get arena-fee-percent)) u100))
          (winner-amount (- total-pot arena-fee))
        )
        (try! (as-contract (stx-transfer? winner-amount contract-caller winner)))
        (try! (as-contract (stx-transfer? arena-fee contract-caller contract-owner)))
      )
      
      ;; Update player and gear statistics
      (unwrap! (update-battle-stats (get challenger battle) (get defender battle) winner exp-gained) err-invalid-gear)
      (unwrap! (update-gear-after-battle (get challenger-gear battle) (get defender-gear battle) winner exp-gained) err-invalid-gear)
      
      (ok battle-result)
    )
  )
)

;; Execute battle simulation based on gear stats
(define-private (execute-battle-simulation (battle {challenger: principal, defender: principal, challenger-gear: uint, defender-gear: uint, wager: uint, battle-status: (string-ascii 20), winner: (optional principal), battle-log: (string-ascii 500), created-at: uint, finished-at: uint, experience-gained: uint}))
  (let
    (
      ;; Use default stats if contract calls fail
      (default-stats {attack: u10, defense: u10, durability: u100, level: u1})
      (challenger-stats (unwrap-panic (unwrap-panic (contract-call? .Pixelgear get-gear-stats (get challenger-gear battle)))))
      (defender-stats (unwrap-panic (unwrap-panic (contract-call? .Pixelgear get-gear-stats (get defender-gear battle)))))
      (challenger-power (calculate-battle-power challenger-stats))
      (defender-power (calculate-battle-power defender-stats))
      (total-power (+ challenger-power defender-power))
      (challenger-win-chance (if (> total-power u0) (/ (* challenger-power u100) total-power) u50))
      (random-factor (mod (+ stacks-block-height (get challenger-gear battle) (get defender-gear battle)) u100))
      (challenger-wins (< random-factor challenger-win-chance))
      (winner (if challenger-wins (get challenger battle) (get defender battle)))
      (exp-reward (+ u10 (/ (if (> challenger-power defender-power) challenger-power defender-power) u10)))
    )
    {
      winner: winner,
      log: (create-battle-log challenger-power defender-power challenger-wins),
      experience: exp-reward
    }
  )
)

;; Calculate total battle power from gear stats
(define-private (calculate-battle-power (stats {attack: uint, defense: uint, durability: uint, level: uint}))
  (+ 
    (* (get attack stats) u3)      ;; Attack weighted 3x
    (* (get defense stats) u2)     ;; Defense weighted 2x
    (* (get level stats) u4)       ;; Level weighted 4x
    (get durability stats)         ;; Durability weighted 1x
  )
)

;; Create battle log description
(define-private (create-battle-log (challenger-power uint) (defender-power uint) (challenger-wins bool))
  (if challenger-wins
    "Challenger's superior tactics and gear prevailed in decisive combat!"
    "Defender's stalwart resistance and strategic positioning secured victory!"
  )
)

;; Update player battle statistics
(define-private (update-battle-stats (challenger principal) (defender principal) (winner principal) (exp-gained uint))
  (let
    (
      (challenger-stats (get-player-stats challenger))
      (defender-stats (get-player-stats defender))
    )
    ;; Update challenger stats
    (map-set player-battle-stats
      { player: challenger }
      (if (is-eq winner challenger)
        (merge challenger-stats {
          total-battles: (+ (get total-battles challenger-stats) u1),
          wins: (+ (get wins challenger-stats) u1),
          experience-earned: (+ (get experience-earned challenger-stats) exp-gained),
          current-win-streak: (+ (get current-win-streak challenger-stats) u1),
          highest-win-streak: (if (> (+ (get current-win-streak challenger-stats) u1) (get highest-win-streak challenger-stats)) (+ (get current-win-streak challenger-stats) u1) (get highest-win-streak challenger-stats))
        })
        (merge challenger-stats {
          total-battles: (+ (get total-battles challenger-stats) u1),
          losses: (+ (get losses challenger-stats) u1),
          current-win-streak: u0
        })
      )
    )
    
    ;; Update defender stats
    (map-set player-battle-stats
      { player: defender }
      (if (is-eq winner defender)
        (merge defender-stats {
          total-battles: (+ (get total-battles defender-stats) u1),
          wins: (+ (get wins defender-stats) u1),
          experience-earned: (+ (get experience-earned defender-stats) exp-gained),
          current-win-streak: (+ (get current-win-streak defender-stats) u1),
          highest-win-streak: (if (> (+ (get current-win-streak defender-stats) u1) (get highest-win-streak defender-stats)) (+ (get current-win-streak defender-stats) u1) (get highest-win-streak defender-stats))
        })
        (merge defender-stats {
          total-battles: (+ (get total-battles defender-stats) u1),
          losses: (+ (get losses defender-stats) u1),
          current-win-streak: u0
        })
      )
    )
    (ok true)
  )
)

;; Update gear statistics after battle
(define-private (update-gear-after-battle (challenger-gear uint) (defender-gear uint) (winner principal) (exp-gained uint))
  (let
    (
      (challenger-exp (get-gear-experience challenger-gear))
      (defender-exp (get-gear-experience defender-gear))
      (challenger-owner (unwrap! (contract-call? .Pixelgear get-owner challenger-gear) err-invalid-gear))
      (defender-owner (unwrap! (contract-call? .Pixelgear get-owner defender-gear) err-invalid-gear))
    )
    ;; Update challenger gear
    (map-set gear-battle-experience
      { token-id: challenger-gear }
      (merge challenger-exp {
        battles-fought: (+ (get battles-fought challenger-exp) u1),
        victories: (+ (get victories challenger-exp) (if (is-eq winner (unwrap! challenger-owner err-invalid-gear)) u1 u0)),
        experience-points: (+ (get experience-points challenger-exp) exp-gained),
        battle-rating: (calculate-gear-rating challenger-gear),
        currently-in-battle: false,
        last-battle: stacks-block-height
      })
    )
    
    ;; Update defender gear
    (map-set gear-battle-experience
      { token-id: defender-gear }
      (merge defender-exp {
        battles-fought: (+ (get battles-fought defender-exp) u1),
        victories: (+ (get victories defender-exp) (if (is-eq winner (unwrap! defender-owner err-invalid-gear)) u1 u0)),
        experience-points: (+ (get experience-points defender-exp) exp-gained),
        battle-rating: (calculate-gear-rating defender-gear),
        currently-in-battle: false,
        last-battle: stacks-block-height
      })
    )
    (ok true)
  )
)

;; Calculate gear battle rating based on performance
(define-private (calculate-gear-rating (token-id uint))
  (let
    (
      (gear-exp (get-gear-experience token-id))
      (total-battles (get battles-fought gear-exp))
      (victories (get victories gear-exp))
    )
    (if (> total-battles u0)
      (+ u1000 (* (/ (* victories u100) total-battles) u10) (/ (get experience-points gear-exp) u100))
      u1000
    )
  )
)

;; Check if gear is owned by specific player
(define-private (is-gear-owned-by (player principal) (token-id uint))
  (match (unwrap-panic (contract-call? .Pixelgear get-owner token-id))
    some-owner (is-eq player some-owner)
    false
  )
)

;; Get player stats with defaults
(define-private (get-player-stats (player principal))
  (default-to
    {
      total-battles: u0,
      wins: u0,
      losses: u0,
      total-wagers: u0,
      total-winnings: u0,
      experience-earned: u0,
      current-ranking: u1000,
      highest-win-streak: u0,
      current-win-streak: u0
    }
    (map-get? player-battle-stats { player: player })
  )
)

;; Get gear experience with defaults
(define-private (get-gear-experience (token-id uint))
  (default-to
    {
      battles-fought: u0,
      victories: u0,
      experience-points: u0,
      battle-rating: u1000,
      damage-taken: u0,
      damage-dealt: u0,
      currently-in-battle: false,
      last-battle: u0
    }
    (map-get? gear-battle-experience { token-id: token-id })
  )
)

;; Admin function to configure battle system
(define-public (configure-battle-system (min-wager uint) (fee-percent uint) (timeout-blocks uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= min-wager u50000) err-invalid-parameters) ;; Min 0.05 STX
    (asserts! (<= fee-percent u20) err-invalid-parameters) ;; Max 20% fee
    (asserts! (>= timeout-blocks u144) err-invalid-parameters) ;; Min 1 hour
    (var-set min-battle-wager min-wager)
    (var-set arena-fee-percent fee-percent)
    (var-set battle-timeout timeout-blocks)
    (ok true)
  )
)

;; Forfeit an active battle (penalty applied)
(define-public (forfeit-battle (battle-id uint))
  (let
    (
      (battle (unwrap! (map-get? battles { battle-id: battle-id }) err-battle-not-found))
    )
    (asserts! (or 
      (is-eq tx-sender (get challenger battle))
      (is-eq tx-sender (get defender battle))
    ) err-not-authorized)
    (asserts! (is-eq (get battle-status battle) "pending") err-battle-finished)
    
    ;; Determine winner (opponent of person forfeiting)
    (let
      (
        (winner (if (is-eq tx-sender (get challenger battle)) (get defender battle) (get challenger battle)))
        (forfeit-penalty (/ (get wager battle) u2)) ;; 50% penalty for forfeiting
      )
      ;; Update battle status
      (map-set battles
        { battle-id: battle-id }
        (merge battle {
          battle-status: "finished",
          winner: (some winner),
          battle-log: "Battle ended by forfeit",
          finished-at: stacks-block-height,
          experience-gained: u5
        })
      )
      
      ;; Handle payouts and penalties
      (try! (as-contract (stx-transfer? (+ (get wager battle) forfeit-penalty) contract-caller winner)))
      (unwrap! (update-battle-stats (get challenger battle) (get defender battle) winner u5) err-invalid-gear)
      (unwrap! (update-gear-after-battle (get challenger-gear battle) (get defender-gear battle) winner u5) err-invalid-gear)
      
      (ok true)
    )
  )
)

;; Read-only functions

;; Get battle information
(define-read-only (get-battle (battle-id uint))
  (map-get? battles { battle-id: battle-id })
)

;; Get player battle statistics
(define-read-only (get-player-battle-stats (player principal))
  (map-get? player-battle-stats { player: player })
)

;; Get gear battle experience
(define-read-only (get-gear-battle-stats (token-id uint))
  (map-get? gear-battle-experience { token-id: token-id })
)

;; Get arena system configuration
(define-read-only (get-arena-config)
  {
    min-battle-wager: (var-get min-battle-wager),
    arena-fee-percent: (var-get arena-fee-percent),
    battle-timeout: (var-get battle-timeout),
    total-battles: (var-get battle-counter)
  }
)

;; Calculate win rate for a player
(define-read-only (calculate-player-win-rate (player principal))
  (let
    (
      (stats (get-player-stats player))
      (total (get total-battles stats))
      (wins (get wins stats))
    )
    (if (> total u0)
      (/ (* wins u100) total)
      u0
    )
  )
)

;; Get gear battle readiness status
(define-read-only (is-gear-ready-for-battle (token-id uint))
  (let
    (
      (gear-exp (get-gear-experience token-id))
    )
    (not (get currently-in-battle gear-exp))
  )
)

;; Get recommended opponents based on gear rating
(define-read-only (get-battle-recommendations (player-gear-id uint))
  (let
    (
      (gear-rating (get battle-rating (get-gear-experience player-gear-id)))
    )
    {
      gear-id: player-gear-id,
      current-rating: gear-rating,
      recommended-rating-range: { min: (- gear-rating u200), max: (+ gear-rating u200) },
      min-wager: (var-get min-battle-wager)
    }
  )
)
