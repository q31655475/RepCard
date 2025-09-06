;; Reputation History and Audit Trail Contract
;; Provides transparent tracking of reputation score changes over time

;; Error constants
(define-constant err-unauthorized (err u200))
(define-constant err-invalid-score (err u201))
(define-constant err-entry-not-found (err u202))
(define-constant err-invalid-token (err u203))
(define-constant err-no-history (err u204))

;; Data variables
(define-data-var entry-id-nonce uint u0)
(define-data-var contract-deployer principal tx-sender)

;; Trend types
(define-constant trend-improving u1)
(define-constant trend-declining u2)
(define-constant trend-stable u3)
(define-constant trend-new u4)

;; Maps
(define-map reputation-entries
    uint
    {
        user: principal,
        token-id: uint,
        old-score: uint,
        new-score: uint,
        issuer: principal,
        timestamp: uint,
        category-id: (optional uint),
        change-reason: (string-ascii 100)
    }
)

(define-map user-entry-count
    principal
    uint
)

(define-map user-latest-entry
    principal
    uint
)

(define-map token-history-count
    uint
    uint
)

;; Public function to log reputation changes
;; Called by main RepCard contract when scores are updated
(define-public (log-reputation-change (user principal) 
                                     (token-id uint)
                                     (old-score uint) 
                                     (new-score uint)
                                     (category-id (optional uint))
                                     (reason (string-ascii 100)))
    (let ((entry-id (var-get entry-id-nonce))
          (current-count (default-to u0 (map-get? user-entry-count user)))
          (token-count (default-to u0 (map-get? token-history-count token-id))))
        ;; Only allow RepCard contract or deployer to log entries
        (asserts! (or (is-eq tx-sender (var-get contract-deployer))
                      (is-eq contract-caller (var-get contract-deployer))) err-unauthorized)
        (asserts! (and (<= old-score u100) (<= new-score u100)) err-invalid-score)
        
        ;; Store the reputation change entry
        (map-set reputation-entries entry-id
            {
                user: user,
                token-id: token-id,
                old-score: old-score,
                new-score: new-score,
                issuer: tx-sender,
                timestamp: stacks-block-height,
                category-id: category-id,
                change-reason: reason
            }
        )
        
        ;; Update counters
        (map-set user-entry-count user (+ current-count u1))
        (map-set user-latest-entry user entry-id)
        (map-set token-history-count token-id (+ token-count u1))
        (var-set entry-id-nonce (+ entry-id u1))
        
        (ok entry-id)
    )
)

;; Get specific reputation entry
(define-read-only (get-reputation-entry (entry-id uint))
    (ok (map-get? reputation-entries entry-id))
)

;; Get user's reputation history count
(define-read-only (get-user-history-count (user principal))
    (ok (default-to u0 (map-get? user-entry-count user)))
)

;; Get user's latest reputation change
(define-read-only (get-user-latest-change (user principal))
    (match (map-get? user-latest-entry user)
        latest-id (get-reputation-entry latest-id)
        (err err-no-history)
    )
)

;; Calculate reputation trend for a user
(define-read-only (get-reputation-trend (user principal))
    (let ((entry-count (default-to u0 (map-get? user-entry-count user))))
        (if (is-eq entry-count u0)
            (ok {trend: trend-new, velocity: u0, total-changes: u0})
            (if (< entry-count u2)
                (ok {trend: trend-new, velocity: u0, total-changes: entry-count})
                (match (map-get? user-latest-entry user)
                    latest-id 
                    (let ((latest-entry-opt (map-get? reputation-entries latest-id))
                          (prev-entry-id (- latest-id u1))
                          (prev-entry (map-get? reputation-entries prev-entry-id)))
                        (match latest-entry-opt
                            latest-entry
                            (match prev-entry
                                prev-data
                                (let ((latest-score (get new-score latest-entry))
                                      (prev-score (get new-score prev-data))
                                      (score-diff (if (> latest-score prev-score) 
                                                    (- latest-score prev-score)
                                                    (- prev-score latest-score)))
                                      (trend-type (if (> latest-score prev-score) 
                                                    trend-improving
                                                    (if (< latest-score prev-score)
                                                        trend-declining
                                                        trend-stable))))
                                    (ok {
                                        trend: trend-type,
                                        velocity: score-diff,
                                        total-changes: entry-count
                                    })
                                )
                                (ok {trend: trend-new, velocity: u0, total-changes: entry-count})
                            )
                            (ok {trend: trend-new, velocity: u0, total-changes: entry-count})
                        )
                    )
                    (ok {trend: trend-new, velocity: u0, total-changes: entry-count})
                )
            )
        )
    )
)

;; Get recent reputation changes for a user (last 5 entries)
(define-read-only (get-recent-changes (user principal))
    (let ((entry-count (default-to u0 (map-get? user-entry-count user))))
        (if (is-eq entry-count u0)
            (ok none)
            (match (map-get? user-latest-entry user)
                latest-id
                (let ((start-id (if (>= latest-id u4) (- latest-id u4) u0)))
                    (ok (some {
                        entry-1: (map-get? reputation-entries latest-id),
                        entry-2: (if (> latest-id u0) (map-get? reputation-entries (- latest-id u1)) none),
                        entry-3: (if (> latest-id u1) (map-get? reputation-entries (- latest-id u2)) none),
                        entry-4: (if (> latest-id u2) (map-get? reputation-entries (- latest-id u3)) none),
                        entry-5: (if (> latest-id u3) (map-get? reputation-entries (- latest-id u4)) none)
                    }))
                )
                (ok none)
            )
        )
    )
)

;; Get token's complete history
(define-read-only (get-token-history-count (token-id uint))
    (ok (default-to u0 (map-get? token-history-count token-id)))
)

;; Get simple reputation change stats
(define-read-only (get-reputation-change-stats (user principal))
    (let ((entry-count (default-to u0 (map-get? user-entry-count user))))
        (if (is-eq entry-count u0)
            (ok {total-changes: u0, has-changes: false, latest-score: u0, latest-timestamp: u0})
            (match (map-get? user-latest-entry user)
                latest-id
                (match (map-get? reputation-entries latest-id)
                    latest-entry
                    (ok {
                        total-changes: entry-count,
                        has-changes: true,
                        latest-score: (get new-score latest-entry),
                        latest-timestamp: (get timestamp latest-entry)
                    })
                    (ok {total-changes: entry-count, has-changes: true, latest-score: u0, latest-timestamp: u0})
                )
                (ok {total-changes: entry-count, has-changes: true, latest-score: u0, latest-timestamp: u0})
            )
        )
    )
)

;; Administrative function to set contract reference
(define-public (set-main-contract (new-contract principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-deployer)) err-unauthorized)
        (var-set contract-deployer new-contract)
        (ok true)
    )
)

;; Get basic reputation summary
(define-read-only (get-reputation-summary (user principal))
    (let ((entry-count (default-to u0 (map-get? user-entry-count user))))
        (ok {
            total-updates: entry-count,
            has-history: (> entry-count u0)
        })
    )
)

;; Get total system entries count
(define-read-only (get-total-entries)
    (ok (var-get entry-id-nonce))
)
