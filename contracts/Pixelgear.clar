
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

(define-data-var last-token-id uint u0)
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