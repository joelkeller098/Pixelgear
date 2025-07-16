
;; title: Pixelgear
;; version:
;; summary:
;; description:


(define-non-fungible-token pixelgear uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-listing-not-found (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-token-not-found (err u104))
(define-constant err-invalid-price (err u105))
(define-constant err-cannot-buy-own-item (err u106))
(define-constant err-guild-not-found (err u107))
(define-constant err-not-guild-master (err u108))
(define-constant err-already-in-guild (err u109))
(define-constant err-not-in-guild (err u110))
(define-constant err-guild-full (err u111))
(define-constant err-guild-name-taken (err u112))
(define-constant err-insufficient-guild-funds (err u113))
(define-constant err-invalid-guild-name (err u114))

(define-data-var last-token-id uint u0)
(define-data-var last-guild-id uint u0)
(define-data-var contract-uri (optional (string-utf8 256)) none)

(define-map token-metadata uint {
    name: (string-ascii 64),
    description: (string-ascii 256),
    image: (string-ascii 256),
    rarity: (string-ascii 16),
    game-stats: {
        attack: uint,
        defense: uint,
        durability: uint,
        level: uint
    }
})

(define-map market-listings uint {
    seller: principal,
    price: uint,
    active: bool
})

(define-map user-inventory principal (list 100 uint))

(define-map guilds uint {
    name: (string-ascii 32),
    master: principal,
    description: (string-ascii 256),
    member-count: uint,
    max-members: uint,
    treasury: uint,
    total-gear-power: uint,
    created-at: uint,
    public: bool
})

(define-map guild-members principal {
    guild-id: uint,
    joined-at: uint,
    role: (string-ascii 16),
    contributions: uint
})

(define-map guild-member-list uint (list 50 principal))

(define-map guild-vault uint (list 20 uint))

(define-map guild-names (string-ascii 32) uint)

(define-public (mint-gear (recipient principal) (name (string-ascii 64)) (description (string-ascii 256)) (image (string-ascii 256)) (rarity (string-ascii 16)) (attack uint) (defense uint) (durability uint) (level uint))
    (let ((token-id (+ (var-get last-token-id) u1)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (try! (nft-mint? pixelgear token-id recipient))
        (map-set token-metadata token-id {
            name: name,
            description: description,
            image: image,
            rarity: rarity,
            game-stats: {
                attack: attack,
                defense: defense,
                durability: durability,
                level: level
            }
        })
        (var-set last-token-id token-id)
        (update-user-inventory recipient token-id)
        (ok token-id)
    )
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-token-owner)
        (try! (nft-transfer? pixelgear token-id sender recipient))
        (remove-from-inventory sender token-id)
        (update-user-inventory recipient token-id)
        (ok true)
    )
)

(define-public (list-for-sale (token-id uint) (price uint))
    (let ((owner (unwrap! (nft-get-owner? pixelgear token-id) err-token-not-found)))
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (asserts! (> price u0) err-invalid-price)
        (map-set market-listings token-id {
            seller: tx-sender,
            price: price,
            active: true
        })
        (ok true)
    )
)

(define-public (unlist-from-sale (token-id uint))
    (let ((listing (unwrap! (map-get? market-listings token-id) err-listing-not-found)))
        (asserts! (is-eq tx-sender (get seller listing)) err-not-token-owner)
        (map-set market-listings token-id (merge listing { active: false }))
        (ok true)
    )
)

(define-public (buy-gear (token-id uint))
    (let (
        (listing (unwrap! (map-get? market-listings token-id) err-listing-not-found))
        (seller (get seller listing))
        (price (get price listing))
        (owner (unwrap! (nft-get-owner? pixelgear token-id) err-token-not-found))
    )
        (asserts! (get active listing) err-listing-not-found)
        (asserts! (not (is-eq tx-sender seller)) err-cannot-buy-own-item)
        (asserts! (is-eq seller owner) err-not-token-owner)
        (try! (stx-transfer? price tx-sender seller))
        (try! (nft-transfer? pixelgear token-id seller tx-sender))
        (map-set market-listings token-id (merge listing { active: false }))
        (remove-from-inventory seller token-id)
        (update-user-inventory tx-sender token-id)
        (ok true)
    )
)

(define-public (upgrade-gear (token-id uint) (new-attack uint) (new-defense uint) (new-durability uint) (new-level uint))
    (let (
        (owner (unwrap! (nft-get-owner? pixelgear token-id) err-token-not-found))
        (metadata (unwrap! (map-get? token-metadata token-id) err-token-not-found))
    )
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (map-set token-metadata token-id (merge metadata {
            game-stats: {
                attack: new-attack,
                defense: new-defense,
                durability: new-durability,
                level: new-level
            }
        }))
        (ok true)
    )
)

(define-public (create-guild (name (string-ascii 32)) (description (string-ascii 256)) (max-members uint) (public bool))
    (let ((guild-id (+ (var-get last-guild-id) u1)))
        (asserts! (> (len name) u0) err-invalid-guild-name)
        (asserts! (is-none (map-get? guild-names name)) err-guild-name-taken)
        (asserts! (and (>= max-members u2) (<= max-members u50)) err-invalid-guild-name)
        (map-set guilds guild-id {
            name: name,
            master: tx-sender,
            description: description,
            member-count: u1,
            max-members: max-members,
            treasury: u0,
            total-gear-power: u0,
            created-at: burn-block-height,
            public: public
        })
        (map-set guild-names name guild-id)
        (map-set guild-members tx-sender {
            guild-id: guild-id,
            joined-at: burn-block-height,
            role: "master",
            contributions: u0
        })
        (map-set guild-member-list guild-id (list tx-sender))
        (var-set last-guild-id guild-id)
        (ok guild-id)
    )
)

(define-public (join-guild (guild-id uint))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (current-membership (map-get? guild-members tx-sender))
    )
        (asserts! (is-none current-membership) err-already-in-guild)
        (asserts! (get public guild) err-guild-not-found)
        (asserts! (< (get member-count guild) (get max-members guild)) err-guild-full)
        (let (
            (member-list (default-to (list) (map-get? guild-member-list guild-id)))
            (new-member-list (as-max-len? (append member-list tx-sender) u50))
        )
            (map-set guild-members tx-sender {
                guild-id: guild-id,
                joined-at: burn-block-height,
                role: "member",
                contributions: u0
            })
            (map-set guilds guild-id (merge guild {
                member-count: (+ (get member-count guild) u1)
            }))
            (match new-member-list
                some-list (map-set guild-member-list guild-id some-list)
                false
            )
            (ok true)
        )
    )
)

(define-public (leave-guild)
    (let (
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
        (guild-id (get guild-id membership))
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
    )
        (asserts! (not (is-eq (get role membership) "master")) err-not-guild-master)
        (map-delete guild-members tx-sender)
        (map-set guilds guild-id (merge guild {
            member-count: (- (get member-count guild) u1)
        }))
        (ok true)
    )
)

(define-public (invite-to-guild (guild-id uint) (member principal))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
        (target-membership (map-get? guild-members member))
    )
        (asserts! (is-eq (get guild-id membership) guild-id) err-not-in-guild)
        (asserts! (is-eq (get role membership) "master") err-not-guild-master)
        (asserts! (is-none target-membership) err-already-in-guild)
        (asserts! (< (get member-count guild) (get max-members guild)) err-guild-full)
        (let (
            (member-list (default-to (list) (map-get? guild-member-list guild-id)))
            (new-member-list (as-max-len? (append member-list member) u50))
        )
            (map-set guild-members member {
                guild-id: guild-id,
                joined-at: burn-block-height,
                role: "member",
                contributions: u0
            })
            (map-set guilds guild-id (merge guild {
                member-count: (+ (get member-count guild) u1)
            }))
            (match new-member-list
                some-list (map-set guild-member-list guild-id some-list)
                false
            )
            (ok true)
        )
    )
)

(define-public (kick-from-guild (guild-id uint) (member principal))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (master-membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
        (target-membership (unwrap! (map-get? guild-members member) err-not-in-guild))
    )
        (asserts! (is-eq (get guild-id master-membership) guild-id) err-not-in-guild)
        (asserts! (is-eq (get role master-membership) "master") err-not-guild-master)
        (asserts! (is-eq (get guild-id target-membership) guild-id) err-not-in-guild)
        (asserts! (not (is-eq (get role target-membership) "master")) err-not-guild-master)
        (map-delete guild-members member)
        (map-set guilds guild-id (merge guild {
            member-count: (- (get member-count guild) u1)
        }))
        (ok true)
    )
)

(define-public (donate-to-guild (guild-id uint) (amount uint))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
    )
        (asserts! (is-eq (get guild-id membership) guild-id) err-not-in-guild)
        (asserts! (> amount u0) err-invalid-price)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set guilds guild-id (merge guild {
            treasury: (+ (get treasury guild) amount)
        }))
        (map-set guild-members tx-sender (merge membership {
            contributions: (+ (get contributions membership) amount)
        }))
        (ok true)
    )
)

(define-public (guild-withdraw (guild-id uint) (amount uint))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
    )
        (asserts! (is-eq (get guild-id membership) guild-id) err-not-in-guild)
        (asserts! (is-eq (get role membership) "master") err-not-guild-master)
        (asserts! (>= (get treasury guild) amount) err-insufficient-guild-funds)
        (try! (as-contract (stx-transfer? amount tx-sender (get master guild))))
        (map-set guilds guild-id (merge guild {
            treasury: (- (get treasury guild) amount)
        }))
        (ok true)
    )
)

(define-public (deposit-gear-to-guild (guild-id uint) (token-id uint))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
        (owner (unwrap! (nft-get-owner? pixelgear token-id) err-token-not-found))
        (metadata (unwrap! (map-get? token-metadata token-id) err-token-not-found))
        (gear-stats (get game-stats metadata))
        (gear-power (+ (+ (get attack gear-stats) (get defense gear-stats)) (get level gear-stats)))
    )
        (asserts! (is-eq (get guild-id membership) guild-id) err-not-in-guild)
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (try! (nft-transfer? pixelgear token-id tx-sender (as-contract tx-sender)))
        (let (
            (vault (default-to (list) (map-get? guild-vault guild-id)))
            (new-vault (as-max-len? (append vault token-id) u20))
        )
            (remove-from-inventory tx-sender token-id)
            (map-set guilds guild-id (merge guild {
                total-gear-power: (+ (get total-gear-power guild) gear-power)
            }))
            (match new-vault
                some-vault (map-set guild-vault guild-id some-vault)
                false
            )
            (ok true)
        )
    )
)

(define-public (withdraw-gear-from-guild (guild-id uint) (token-id uint))
    (let (
        (guild (unwrap! (map-get? guilds guild-id) err-guild-not-found))
        (membership (unwrap! (map-get? guild-members tx-sender) err-not-in-guild))
        (metadata (unwrap! (map-get? token-metadata token-id) err-token-not-found))
        (gear-stats (get game-stats metadata))
        (gear-power (+ (+ (get attack gear-stats) (get defense gear-stats)) (get level gear-stats)))
    )
        (asserts! (is-eq (get guild-id membership) guild-id) err-not-in-guild)
        (asserts! (is-eq (get role membership) "master") err-not-guild-master)
        (try! (as-contract (nft-transfer? pixelgear token-id tx-sender (get master guild))))
        (update-user-inventory (get master guild) token-id)
        (map-set guilds guild-id (merge guild {
            total-gear-power: (- (get total-gear-power guild) gear-power)
        }))
        (ok true)
    )
)

(define-private (update-user-inventory (user principal) (token-id uint))
    (let (
        (current-inventory (default-to (list) (map-get? user-inventory user)))
        (new-inventory (as-max-len? (append current-inventory token-id) u100))
    )
        (match new-inventory
            some-inv (map-set user-inventory user some-inv)
            (map-set user-inventory user (list token-id))
        )
        true
    )
)

(define-private (remove-from-inventory (user principal) (token-id uint))
    (let ((current-inventory (default-to (list) (map-get? user-inventory user))))
        (map-set user-inventory user (filter is-not-target-token current-inventory))
    )
)

(define-private (is-not-target-token (item uint))
    (not (is-eq item (var-get last-token-id)))
)

(define-read-only (get-last-guild-id)
    (ok (var-get last-guild-id))
)

(define-read-only (get-guild-info (guild-id uint))
    (ok (map-get? guilds guild-id))
)

(define-read-only (get-guild-by-name (name (string-ascii 32)))
    (match (map-get? guild-names name)
        guild-id (ok (map-get? guilds guild-id))
        (ok none)
    )
)

(define-read-only (get-user-guild (user principal))
    (ok (map-get? guild-members user))
)

(define-read-only (get-guild-members (guild-id uint))
    (ok (map-get? guild-member-list guild-id))
)

(define-read-only (get-guild-vault (guild-id uint))
    (ok (map-get? guild-vault guild-id))
)

(define-read-only (get-guild-stats (guild-id uint))
    (match (map-get? guilds guild-id)
        guild (ok (some {
            member-count: (get member-count guild),
            treasury: (get treasury guild),
            total-gear-power: (get total-gear-power guild),
            created-at: (get created-at guild)
        }))
        (ok none)
    )
)

(define-read-only (is-guild-master (guild-id uint) (user principal))
    (match (map-get? guild-members user)
        membership (ok (and 
            (is-eq (get guild-id membership) guild-id)
            (is-eq (get role membership) "master")
        ))
        (ok false)
    )
)

(define-read-only (get-last-token-id)
    (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
    (ok (var-get contract-uri))
)

(define-read-only (get-owner (token-id uint))
    (ok (nft-get-owner? pixelgear token-id))
)

(define-read-only (get-token-metadata (token-id uint))
    (ok (map-get? token-metadata token-id))
)

(define-read-only (get-market-listing (token-id uint))
    (ok (map-get? market-listings token-id))
)

(define-read-only (get-user-inventory (user principal))
    (ok (map-get? user-inventory user))
)

(define-read-only (get-gear-stats (token-id uint))
    (match (map-get? token-metadata token-id)
        metadata (ok (some (get game-stats metadata)))
        (ok none)
    )
)

(define-read-only (is-gear-for-sale (token-id uint))
    (match (map-get? market-listings token-id)
        listing (ok (get active listing))
        (ok false)
    )
)

(define-read-only (get-contract-info)
    (ok {
        total-supply: (var-get last-token-id),
        contract-owner: contract-owner,
        contract-uri: (var-get contract-uri)
    })
)