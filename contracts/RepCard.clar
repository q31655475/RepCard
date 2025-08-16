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
(define-constant err-badge-already-exists (err u105))
(define-constant err-badge-not-found (err u106))
(define-constant err-badge-not-eligible (err u107))
(define-constant err-invalid-badge-type (err u108))
(define-constant err-category-not-found (err u109))
(define-constant err-category-already-exists (err u110))
(define-constant err-invalid-category (err u111))
(define-constant err-invalid-weight (err u112))

(define-data-var token-id-nonce uint u0)
(define-data-var mint-price uint u100000000)
(define-data-var badge-id-nonce uint u0)

(define-constant badge-rookie u1)
(define-constant badge-veteran u2)
(define-constant badge-expert u3)
(define-constant badge-master u4)
(define-constant badge-legend u5)
(define-constant badge-consistent u6)
(define-constant badge-pioneer u7)
(define-constant badge-community-champion u8)
(define-constant badge-perfect-score u9)
(define-constant badge-prolific u10)

(define-constant category-technical u1)
(define-constant category-communication u2)
(define-constant category-reliability u3)
(define-constant category-creativity u4)
(define-constant category-leadership u5)
(define-constant category-collaboration u6)
(define-constant category-problem-solving u7)
(define-constant category-customer-service u8)

(define-data-var category-id-nonce uint u0)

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

(define-map user-badges
    {user: principal, badge-type: uint}
    {
        badge-id: uint,
        name: (string-ascii 50),
        description: (string-ascii 200),
        earned-at: uint,
        criteria-met: uint
    }
)

(define-map badge-holders
    uint
    {
        holder: principal,
        badge-type: uint
    }
)

(define-map badge-definitions
    uint
    {
        name: (string-ascii 50),
        description: (string-ascii 200),
        requirement-type: (string-ascii 20),
        requirement-value: uint,
        icon-uri: (string-ascii 250)
    }
)

(define-map reputation-categories
    uint
    {
        name: (string-ascii 30),
        description: (string-ascii 100),
        weight: uint,
        active: bool,
        created-at: uint
    }
)

(define-map user-category-scores
    {user: principal, category-id: uint}
    {
        total-score: uint,
        reviews-count: uint,
        average-score: uint,
        last-updated: uint
    }
)

(define-map category-weights
    principal
    {
        technical: uint,
        communication: uint,
        reliability: uint,
        creativity: uint,
        leadership: uint,
        collaboration: uint,
        problem-solving: uint,
        customer-service: uint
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
        (try! (check-and-award-badges recipient))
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
        (try! (check-and-award-badges token-owner))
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

(define-public (initialize-badge-system)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set badge-definitions badge-rookie
            {
                name: "Rookie",
                description: "Earned your first reputation card",
                requirement-type: "first-card",
                requirement-value: u1,
                icon-uri: "https://badges.repcard.io/rookie.png"
            }
        )
        (map-set badge-definitions badge-veteran
            {
                name: "Veteran",
                description: "Achieved average score of 70+",
                requirement-type: "avg-score",
                requirement-value: u70,
                icon-uri: "https://badges.repcard.io/veteran.png"
            }
        )
        (map-set badge-definitions badge-expert
            {
                name: "Expert",
                description: "Achieved average score of 85+",
                requirement-type: "avg-score",
                requirement-value: u85,
                icon-uri: "https://badges.repcard.io/expert.png"
            }
        )
        (map-set badge-definitions badge-master
            {
                name: "Master",
                description: "Achieved average score of 95+",
                requirement-type: "avg-score",
                requirement-value: u95,
                icon-uri: "https://badges.repcard.io/master.png"
            }
        )
        (map-set badge-definitions badge-legend
            {
                name: "Legend",
                description: "Achieved perfect 100 average score",
                requirement-type: "avg-score",
                requirement-value: u100,
                icon-uri: "https://badges.repcard.io/legend.png"
            }
        )
        (map-set badge-definitions badge-consistent
            {
                name: "Consistent",
                description: "Received 10+ reputation reviews",
                requirement-type: "review-count",
                requirement-value: u10,
                icon-uri: "https://badges.repcard.io/consistent.png"
            }
        )
        (map-set badge-definitions badge-pioneer
            {
                name: "Pioneer",
                description: "Among first 100 users",
                requirement-type: "early-adopter",
                requirement-value: u100,
                icon-uri: "https://badges.repcard.io/pioneer.png"
            }
        )
        (map-set badge-definitions badge-community-champion
            {
                name: "Community Champion",
                description: "Total score exceeds 1000 points",
                requirement-type: "total-score",
                requirement-value: u1000,
                icon-uri: "https://badges.repcard.io/champion.png"
            }
        )
        (map-set badge-definitions badge-perfect-score
            {
                name: "Perfect Score",
                description: "Received a perfect 100 score",
                requirement-type: "perfect-score",
                requirement-value: u100,
                icon-uri: "https://badges.repcard.io/perfect.png"
            }
        )
        (map-set badge-definitions badge-prolific
            {
                name: "Prolific",
                description: "Received 25+ reputation reviews",
                requirement-type: "review-count",
                requirement-value: u25,
                icon-uri: "https://badges.repcard.io/prolific.png"
            }
        )
        (ok true)
    )
)

(define-public (check-and-award-badges (user principal))
    (begin
        (try! (check-rookie-badge user))
        (try! (check-score-based-badges user))
        (try! (check-review-count-badges user))
        (try! (check-pioneer-badge user))
        (try! (check-community-champion-badge user))
        (ok true)
    )
)

(define-private (check-rookie-badge (user principal))
    (let ((user-stats (default-to
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user))))
        (if (and 
                (>= (get reviews-count user-stats) u1)
                (is-none (map-get? user-badges {user: user, badge-type: badge-rookie})))
            (begin
                (try! (award-badge user badge-rookie u1))
                (ok true)
            )
            (ok true)
        )
    )
)

(define-private (check-score-based-badges (user principal))
    (let ((user-stats (default-to
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user)))
          (avg-score (get average-score user-stats)))
        (begin
            (if (and (>= avg-score u70) 
                     (is-none (map-get? user-badges {user: user, badge-type: badge-veteran})))
                (begin (try! (award-badge user badge-veteran avg-score)) true)
                true
            )
            (if (and (>= avg-score u85)
                     (is-none (map-get? user-badges {user: user, badge-type: badge-expert})))
                (begin (try! (award-badge user badge-expert avg-score)) true)
                true
            )
            (if (and (>= avg-score u95)
                     (is-none (map-get? user-badges {user: user, badge-type: badge-master})))
                (begin (try! (award-badge user badge-master avg-score)) true)
                true
            )
            (if (and (is-eq avg-score u100)
                     (is-none (map-get? user-badges {user: user, badge-type: badge-legend})))
                (begin (try! (award-badge user badge-legend avg-score)) true)
                true
            )
            (ok true)
        )
    )
)

(define-private (check-review-count-badges (user principal))
    (let ((user-stats (default-to
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user)))
          (review-count (get reviews-count user-stats)))
        (begin
            (if (and (>= review-count u10)
                     (is-none (map-get? user-badges {user: user, badge-type: badge-consistent})))
                (begin (try! (award-badge user badge-consistent review-count)) true)
                true
            )
            (if (and (>= review-count u25)
                     (is-none (map-get? user-badges {user: user, badge-type: badge-prolific})))
                (begin (try! (award-badge user badge-prolific review-count)) true)
                true
            )
            (ok true)
        )
    )
)

(define-private (check-pioneer-badge (user principal))
    (let ((current-token-id (var-get token-id-nonce)))
        (if (and 
                (<= current-token-id u100)
                (is-none (map-get? user-badges {user: user, badge-type: badge-pioneer})))
            (begin
                (try! (award-badge user badge-pioneer current-token-id))
                (ok true)
            )
            (ok true)
        )
    )
)

(define-private (check-community-champion-badge (user principal))
    (let ((user-stats (default-to
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user)))
          (total-score (get total-score user-stats)))
        (if (and (>= total-score u1000)
                 (is-none (map-get? user-badges {user: user, badge-type: badge-community-champion})))
            (begin
                (try! (award-badge user badge-community-champion total-score))
                (ok true)
            )
            (ok true)
        )
    )
)

(define-private (award-badge (user principal) (badge-type uint) (criteria-value uint))
    (let ((badge-id (var-get badge-id-nonce))
          (badge-def (unwrap! (map-get? badge-definitions badge-type) err-badge-not-found)))
        (map-set user-badges {user: user, badge-type: badge-type}
            {
                badge-id: badge-id,
                name: (get name badge-def),
                description: (get description badge-def),
                earned-at: stacks-block-height,
                criteria-met: criteria-value
            }
        )
        (map-set badge-holders badge-id
            {
                holder: user,
                badge-type: badge-type
            }
        )
        (var-set badge-id-nonce (+ badge-id u1))
        (ok badge-id)
    )
)

(define-public (award-special-badge (user principal) (badge-type uint) (criteria-value uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? badge-definitions badge-type)) err-invalid-badge-type)
        (asserts! (is-none (map-get? user-badges {user: user, badge-type: badge-type})) err-badge-already-exists)
        (award-badge user badge-type criteria-value)
    )
)

(define-read-only (get-user-badge (user principal) (badge-type uint))
    (ok (map-get? user-badges {user: user, badge-type: badge-type}))
)

(define-read-only (get-all-user-badges (user principal))
    (ok {
        rookie: (map-get? user-badges {user: user, badge-type: badge-rookie}),
        veteran: (map-get? user-badges {user: user, badge-type: badge-veteran}),
        expert: (map-get? user-badges {user: user, badge-type: badge-expert}),
        master: (map-get? user-badges {user: user, badge-type: badge-master}),
        legend: (map-get? user-badges {user: user, badge-type: badge-legend}),
        consistent: (map-get? user-badges {user: user, badge-type: badge-consistent}),
        pioneer: (map-get? user-badges {user: user, badge-type: badge-pioneer}),
        community-champion: (map-get? user-badges {user: user, badge-type: badge-community-champion}),
        perfect-score: (map-get? user-badges {user: user, badge-type: badge-perfect-score}),
        prolific: (map-get? user-badges {user: user, badge-type: badge-prolific})
    })
)

(define-read-only (get-badge-definition (badge-type uint))
    (ok (map-get? badge-definitions badge-type))
)

(define-read-only (get-badge-holder (badge-id uint))
    (ok (map-get? badge-holders badge-id))
)

(define-read-only (get-badge-count)
    (ok (var-get badge-id-nonce))
)

(define-read-only (has-badge (user principal) (badge-type uint))
    (ok (is-some (map-get? user-badges {user: user, badge-type: badge-type})))
)

(define-public (initialize-reputation-categories)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set reputation-categories category-technical
            {
                name: "Technical Skills",
                description: "Programming, technical expertise, problem solving",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-communication
            {
                name: "Communication",
                description: "Written and verbal communication skills",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-reliability
            {
                name: "Reliability",
                description: "Consistency, dependability, meeting deadlines",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-creativity
            {
                name: "Creativity",
                description: "Innovation, creative problem solving",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-leadership
            {
                name: "Leadership",
                description: "Team leadership, mentoring, guidance",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-collaboration
            {
                name: "Collaboration",
                description: "Teamwork, cooperation, interpersonal skills",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-problem-solving
            {
                name: "Problem Solving",
                description: "Analytical thinking, solution finding",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (map-set reputation-categories category-customer-service
            {
                name: "Customer Service",
                description: "Client relations, service orientation",
                weight: u100,
                active: true,
                created-at: stacks-block-height
            }
        )
        (var-set category-id-nonce u8)
        (ok true)
    )
)

(define-public (update-category-score (user principal) (category-id uint) (new-score uint))
    (let ((category-info (unwrap! (map-get? reputation-categories category-id) err-category-not-found))
          (current-scores (default-to 
            {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
            (map-get? user-category-scores {user: user, category-id: category-id}))))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (< new-score u101) err-invalid-score)
        (asserts! (get active category-info) err-invalid-category)
        (map-set user-category-scores {user: user, category-id: category-id}
            {
                total-score: (+ (get total-score current-scores) new-score),
                reviews-count: (+ (get reviews-count current-scores) u1),
                average-score: (/ (+ (get total-score current-scores) new-score)
                               (+ (get reviews-count current-scores) u1)),
                last-updated: stacks-block-height
            }
        )
        (begin
            (update-weighted-overall-score user)
            (ok true)
        )
    )
)

(define-public (set-user-category-weights (user principal) 
                                         (technical uint)
                                         (communication uint)
                                         (reliability uint)
                                         (creativity uint)
                                         (leadership uint)
                                         (collaboration uint)
                                         (problem-solving uint)
                                         (customer-service uint))
    (let ((total-weight (+ technical (+ communication (+ reliability (+ creativity (+ leadership (+ collaboration (+ problem-solving customer-service)))))))))
        (asserts! (is-eq tx-sender user) err-not-token-owner)
        (asserts! (is-eq total-weight u800) err-invalid-weight)
        (map-set category-weights user
            {
                technical: technical,
                communication: communication,
                reliability: reliability,
                creativity: creativity,
                leadership: leadership,
                collaboration: collaboration,
                problem-solving: problem-solving,
                customer-service: customer-service
            }
        )
        (begin
            (update-weighted-overall-score user)
            (ok true)
        )
    )
)

(define-private (update-weighted-overall-score (user principal))
    (let ((weights (default-to
            {technical: u100, communication: u100, reliability: u100, creativity: u100,
             leadership: u100, collaboration: u100, problem-solving: u100, customer-service: u100}
            (map-get? category-weights user)))
          (tech-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-technical}))))
          (comm-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-communication}))))
          (rel-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-reliability}))))
          (crea-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-creativity}))))
          (lead-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-leadership}))))
          (collab-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-collaboration}))))
          (prob-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-problem-solving}))))
          (cust-score (get average-score (default-to {total-score: u0, reviews-count: u0, average-score: u0, last-updated: u0}
                        (map-get? user-category-scores {user: user, category-id: category-customer-service}))))
          (weighted-sum (+ 
                        (* tech-score (get technical weights))
                        (+ (* comm-score (get communication weights))
                        (+ (* rel-score (get reliability weights))
                        (+ (* crea-score (get creativity weights))
                        (+ (* lead-score (get leadership weights))
                        (+ (* collab-score (get collaboration weights))
                        (+ (* prob-score (get problem-solving weights))
                           (* cust-score (get customer-service weights))))))))))
          (total-weights (+ (get technical weights) (+ (get communication weights) (+ (get reliability weights) (+ (get creativity weights) (+ (get leadership weights) (+ (get collaboration weights) (+ (get problem-solving weights) (get customer-service weights)))))))))
          (overall-score (if (> total-weights u0) (/ weighted-sum total-weights) u0))
          (current-stats (default-to 
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user))))
        (map-set reputation-scores user
            {
                total-score: (get total-score current-stats),
                reviews-count: (get reviews-count current-stats),
                average-score: overall-score
            }
        )
        true
    )
)

(define-public (create-custom-category (name (string-ascii 30)) 
                                      (description (string-ascii 100))
                                      (weight uint))
    (let ((category-id (var-get category-id-nonce)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (and (> weight u0) (<= weight u200)) err-invalid-weight)
        (map-set reputation-categories category-id
            {
                name: name,
                description: description,
                weight: weight,
                active: true,
                created-at: stacks-block-height
            }
        )
        (var-set category-id-nonce (+ category-id u1))
        (ok category-id)
    )
)

(define-public (deactivate-category (category-id uint))
    (let ((category-info (unwrap! (map-get? reputation-categories category-id) err-category-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set reputation-categories category-id
            (merge category-info {active: false})
        )
        (ok true)
    )
)

(define-read-only (get-category-score (user principal) (category-id uint))
    (ok (map-get? user-category-scores {user: user, category-id: category-id}))
)

(define-read-only (get-all-category-scores (user principal))
    (ok {
        technical: (map-get? user-category-scores {user: user, category-id: category-technical}),
        communication: (map-get? user-category-scores {user: user, category-id: category-communication}),
        reliability: (map-get? user-category-scores {user: user, category-id: category-reliability}),
        creativity: (map-get? user-category-scores {user: user, category-id: category-creativity}),
        leadership: (map-get? user-category-scores {user: user, category-id: category-leadership}),
        collaboration: (map-get? user-category-scores {user: user, category-id: category-collaboration}),
        problem-solving: (map-get? user-category-scores {user: user, category-id: category-problem-solving}),
        customer-service: (map-get? user-category-scores {user: user, category-id: category-customer-service})
    })
)

(define-read-only (get-category-info (category-id uint))
    (ok (map-get? reputation-categories category-id))
)

(define-read-only (get-user-weights (user principal))
    (ok (map-get? category-weights user))
)

(define-read-only (get-category-count)
    (ok (var-get category-id-nonce))
)

(define-read-only (get-dimensional-reputation-summary (user principal))
    (let ((overall-stats (default-to 
            {total-score: u0, reviews-count: u0, average-score: u0}
            (map-get? reputation-scores user)))
          (weights (default-to
            {technical: u100, communication: u100, reliability: u100, creativity: u100,
             leadership: u100, collaboration: u100, problem-solving: u100, customer-service: u100}
            (map-get? category-weights user))))
        (ok {
            overall-score: (get average-score overall-stats),
            total-reviews: (get reviews-count overall-stats),
            category-weights: weights,
            categories: {
                technical: (map-get? user-category-scores {user: user, category-id: category-technical}),
                communication: (map-get? user-category-scores {user: user, category-id: category-communication}),
                reliability: (map-get? user-category-scores {user: user, category-id: category-reliability}),
                creativity: (map-get? user-category-scores {user: user, category-id: category-creativity}),
                leadership: (map-get? user-category-scores {user: user, category-id: category-leadership}),
                collaboration: (map-get? user-category-scores {user: user, category-id: category-collaboration}),
                problem-solving: (map-get? user-category-scores {user: user, category-id: category-problem-solving}),
                customer-service: (map-get? user-category-scores {user: user, category-id: category-customer-service})
            }
        })
    )
)






