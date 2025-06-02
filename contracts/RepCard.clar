(define-constant contract-name "Reputation Card")
(define-constant contract-version "1.0.0")
(define-constant contract-author "Queen")
(define-constant contract-description "A non-fungible token for managing reputation scores.")
(define-constant contract-license "MIT")
(define-non-fungible-token rep-card uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-invalid-score (err u103))
(define-constant err-token-not-found (err u104))

(define-data-var token-id-nonce uint u0)
(define-data-var mint-price uint u100000000)

(define-map token-metadata 
    uint 
    {
        name: (string-ascii 50),
        description: (string-ascii 500),
        image-uri: (string-ascii 250),
        score: uint,
        issuer: principal,
        created-at: uint
    }
)

(define-map reputation-scores
    principal
    {
        total-score: uint,
        reviews-count: uint,
        average-score: uint
    }
)

(define-public (mint (recipient principal) 
                    (name (string-ascii 50))
                    (description (string-ascii 500))
                    (image-uri (string-ascii 250))
                    (initial-score uint))
    (let ((token-id (var-get token-id-nonce)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< initial-score u100) err-invalid-score)
        (try! (nft-mint? rep-card token-id recipient))
        (map-set token-metadata token-id
            {
                name: name,
                description: description,
                image-uri: image-uri,
                score: initial-score,
                issuer: tx-sender,
                created-at: stacks-block-height
            }
        )
        (var-set token-id-nonce (+ token-id u1))
        (ok token-id)
    )
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-token-owner)
        (nft-transfer? rep-card token-id sender recipient)
    )
)

(define-public (update-score (token-id uint) (new-score uint))
    (let ((token-owner (unwrap! (nft-get-owner? rep-card token-id) err-token-not-found))
          (current-data (unwrap! (map-get? token-metadata token-id) err-token-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< new-score u100) err-invalid-score)
        (map-set token-metadata token-id
            (merge current-data {score: new-score})
        )
        (update-reputation-stats token-owner new-score)
        (ok true)
    )
)

(define-private (update-reputation-stats (user principal) (new-score uint))
    (let ((current-stats (default-to 
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user))))
        (map-set reputation-scores user
            {
                total-score: (+ (get total-score current-stats) new-score),
                reviews-count: (+ (get reviews-count current-stats) u1),
                average-score: (/ (+ (get total-score current-stats) new-score)
                                (+ (get reviews-count current-stats) u1))
            }
        )
    )
)

(define-read-only (get-token-metadata (token-id uint))
    (ok (unwrap! (map-get? token-metadata token-id) err-token-not-found))
)

(define-read-only (get-reputation-stats (user principal))
    (ok (unwrap! (map-get? reputation-scores user) err-token-not-found))
)

(define-read-only (get-token-uri (token-id uint))
    (ok (some (get image-uri 
        (unwrap! (map-get? token-metadata token-id) err-token-not-found))))
)

(define-read-only (get-owner (token-id uint))
    (ok (nft-get-owner? rep-card token-id))
)

(define-read-only (get-last-token-id)
    (ok (var-get token-id-nonce))
)

(define-public (set-mint-price (new-price uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set mint-price new-price)
        (ok true)
    )
)