;; Bitcoin-backed Microloan Platform - Loan Insurance System
;; Independent feature allowing lenders to purchase insurance coverage for loan defaults

;; Constants - Clarity v3 error handling
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u300))
(define-constant ERR-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED (err u302))
(define-constant ERR-INVALID-AMOUNT (err u303))
(define-constant ERR-INSURANCE-EXISTS (err u304))
(define-constant ERR-INSURANCE-NOT-ACTIVE (err u305))
(define-constant ERR-CLAIM-NOT-ALLOWED (err u306))
(define-constant ERR-INSUFFICIENT-POOL (err u307))
(define-constant ERR-INVALID-PARAMETERS (err u308))
(define-constant ERR-PREMIUM-CALCULATION-FAILED (err u309))
(define-constant ERR-COVERAGE-LIMIT-EXCEEDED (err u310))

;; Insurance coverage tiers
(define-constant BASIC-COVERAGE "basic")
(define-constant PREMIUM-COVERAGE "premium")
(define-constant ELITE-COVERAGE "elite")

;; Data Maps
(define-map loan-insurance
    uint
    {
        loan-id: uint,
        insured-party: principal,
        coverage-amount: uint,
        premium-paid: uint,
        coverage-tier: (string-ascii 20),
        start-time: uint,
        end-time: uint,
        is-active: bool,
        is-claimed: bool,
        claim-amount: uint,
    }
)

(define-map insurance-pool
    (string-ascii 20)
    {
        total-deposits: uint,
        total-claims: uint,
        active-policies: uint,
        pool-utilization: uint,
        base-premium-rate: uint,
    }
)

(define-map user-insurance-history
    principal
    {
        total-policies: uint,
        total-premiums-paid: uint,
        total-claims-made: uint,
        successful-claims: uint,
        insurance-score: uint,
        last-policy-date: uint,
    }
)

(define-map premium-contributions
    principal
    {
        total-contributed: uint,
        share-percentage: uint,
        accumulated-rewards: uint,
        last-reward-claim: uint,
    }
)

(define-map insurance-statistics
    uint
    {
        total-policies-issued: uint,
        total-premiums-collected: uint,
        total-claims-paid: uint,
        pool-solvency-ratio: uint,
        last-updated: uint,
    }
)

;; Data Variables
(define-data-var insurance-id-nonce uint u0)
(define-data-var base-premium-rate uint u500) ;; 5% base rate in basis points
(define-data-var max-coverage-amount uint u100000000000) ;; 100,000 STX max coverage
(define-data-var min-coverage-amount uint u1000000) ;; 1 STX min coverage
(define-data-var insurance-pool-reserve uint u0)
(define-data-var claim-processing-fee uint u100000) ;; 0.1 STX processing fee
(define-data-var max-claim-period uint u2592000) ;; 30 days in seconds

;; Private Functions

(define-private (get-next-insurance-id)
    (let ((current-id (var-get insurance-id-nonce)))
        (var-set insurance-id-nonce (+ current-id u1))
        current-id
    )
)

(define-private (calculate-premium
        (coverage-amount uint)
        (tier (string-ascii 20))
        (duration uint)
    )
    (let (
            (base-rate (var-get base-premium-rate))
            (tier-multiplier (if (is-eq tier ELITE-COVERAGE)
                u200
                (if (is-eq tier PREMIUM-COVERAGE)
                    u150
                    u100
                )
            ))
            (duration-factor (/ duration u86400)) ;; Convert to days
            (risk-adjustment (if (<= (/ coverage-amount u1000000) u300)
                (/ coverage-amount u1000000)
                u300
            ))
        )
        ;; Risk based on amount
        (/
            (* coverage-amount base-rate tier-multiplier duration-factor
                risk-adjustment
            )
            u1000000000
        )
    )
)

(define-private (is-valid-coverage-tier (tier (string-ascii 20)))
    (or
        (is-eq tier BASIC-COVERAGE)
        (or (is-eq tier PREMIUM-COVERAGE) (is-eq tier ELITE-COVERAGE))
    )
)

(define-private (get-coverage-multiplier (tier (string-ascii 20)))
    (if (is-eq tier ELITE-COVERAGE)
        u100
        (if (is-eq tier PREMIUM-COVERAGE)
            u85
            u70
        )
    )
)
;; 70%, 85%, 100% coverage

(define-private (update-insurance-statistics
        (premiums uint)
        (claims uint)
    )
    (let (
            (current-stats (default-to {
                total-policies-issued: u0,
                total-premiums-collected: u0,
                total-claims-paid: u0,
                pool-solvency-ratio: u10000,
                last-updated: u0,
            }
                (map-get? insurance-statistics u0)
            ))
            (current-time block-height)
        )
        (map-set insurance-statistics u0 {
            total-policies-issued: (+ (get total-policies-issued current-stats) u1),
            total-premiums-collected: (+ (get total-premiums-collected current-stats) premiums),
            total-claims-paid: (+ (get total-claims-paid current-stats) claims),
            pool-solvency-ratio: (if (> (get total-premiums-collected current-stats) u0)
                (/
                    (*
                        (- (get total-premiums-collected current-stats)
                            (get total-claims-paid current-stats)
                        )
                        u10000
                    )
                    (get total-premiums-collected current-stats)
                )
                u10000
            ),
            last-updated: current-time,
        })
        (ok true)
    )
)

;; Public Functions

;; Purchase insurance for a loan
(define-public (purchase-insurance
        (loan-id uint)
        (coverage-amount uint)
        (coverage-tier (string-ascii 20))
        (duration uint)
    )
    (let (
            (insurance-id (get-next-insurance-id))
            (current-time block-height)
            (end-time (+ current-time duration))
            (premium-amount (calculate-premium coverage-amount coverage-tier duration))
        )
        (asserts! (is-valid-coverage-tier coverage-tier) ERR-INVALID-PARAMETERS)
        (asserts!
            (and
                (>= coverage-amount (var-get min-coverage-amount))
                (<= coverage-amount (var-get max-coverage-amount))
            )
            ERR-INVALID-AMOUNT
        )
        (asserts! (> duration u86400) ERR-INVALID-PARAMETERS)
        ;; Min 1 day
        (asserts! (<= duration u31536000) ERR-INVALID-PARAMETERS)
        ;; Max 1 year
        (asserts! (> premium-amount u0) ERR-PREMIUM-CALCULATION-FAILED)
        (asserts! (is-none (map-get? loan-insurance insurance-id))
            ERR-INSURANCE-EXISTS
        )

        ;; Transfer premium to contract
        (try! (stx-transfer? premium-amount tx-sender (as-contract tx-sender)))

        ;; Update insurance pool reserve
        (var-set insurance-pool-reserve
            (+ (var-get insurance-pool-reserve) premium-amount)
        )

        ;; Create insurance policy
        (map-set loan-insurance insurance-id {
            loan-id: loan-id,
            insured-party: tx-sender,
            coverage-amount: coverage-amount,
            premium-paid: premium-amount,
            coverage-tier: coverage-tier,
            start-time: current-time,
            end-time: end-time,
            is-active: true,
            is-claimed: false,
            claim-amount: u0,
        })

        ;; Update user history
        (let ((user-history (default-to {
                total-policies: u0,
                total-premiums-paid: u0,
                total-claims-made: u0,
                successful-claims: u0,
                insurance-score: u500,
                last-policy-date: u0,
            }
                (map-get? user-insurance-history tx-sender)
            )))
            (map-set user-insurance-history tx-sender {
                total-policies: (+ (get total-policies user-history) u1),
                total-premiums-paid: (+ (get total-premiums-paid user-history) premium-amount),
                total-claims-made: (get total-claims-made user-history),
                successful-claims: (get successful-claims user-history),
                insurance-score: (if (<= (+ (get insurance-score user-history) u10) u850)
                    (+ (get insurance-score user-history) u10)
                    u850
                ),
                last-policy-date: current-time,
            })
        )

        ;; Update statistics
        (unwrap! (update-insurance-statistics premium-amount u0)
            ERR-INVALID-PARAMETERS
        )

        (print {
            event: "insurance-purchased",
            insurance-id: insurance-id,
            loan-id: loan-id,
            insured-party: tx-sender,
            coverage-amount: coverage-amount,
            premium-paid: premium-amount,
            coverage-tier: coverage-tier,
        })
        (ok insurance-id)
    )
)

;; File a claim for loan default
(define-public (file-claim
        (insurance-id uint)
        (default-amount uint)
    )
    (let (
            (insurance-policy (unwrap! (map-get? loan-insurance insurance-id) ERR-NOT-FOUND))
            (current-time block-height)
            (coverage-multiplier (get-coverage-multiplier (get coverage-tier insurance-policy)))
            (max-claim (/ (* (get coverage-amount insurance-policy) coverage-multiplier)
                u100
            ))
            (actual-claim (if (<= max-claim default-amount)
                max-claim
                default-amount
            ))
            (processing-fee (var-get claim-processing-fee))
        )
        (asserts! (is-eq tx-sender (get insured-party insurance-policy))
            ERR-UNAUTHORIZED
        )
        (asserts! (get is-active insurance-policy) ERR-INSURANCE-NOT-ACTIVE)
        (asserts! (not (get is-claimed insurance-policy)) ERR-CLAIM-NOT-ALLOWED)
        (asserts!
            (<= current-time
                (+ (get end-time insurance-policy) (var-get max-claim-period))
            )
            ERR-CLAIM-NOT-ALLOWED
        )
        (asserts! (> default-amount u0) ERR-INVALID-AMOUNT)
        (asserts!
            (>= (var-get insurance-pool-reserve) (+ actual-claim processing-fee))
            ERR-INSUFFICIENT-POOL
        )

        ;; Pay processing fee
        (try! (stx-transfer? processing-fee tx-sender CONTRACT-OWNER))

        ;; Process claim payout
        (try! (as-contract (stx-transfer? actual-claim tx-sender
            (get insured-party insurance-policy)
        )))

        ;; Update pool reserve
        (var-set insurance-pool-reserve
            (- (var-get insurance-pool-reserve) actual-claim)
        )

        ;; Update insurance policy
        (map-set loan-insurance insurance-id
            (merge insurance-policy {
                is-claimed: true,
                claim-amount: actual-claim,
                is-active: false,
            })
        )

        ;; Update user history
        (let ((user-history (unwrap! (map-get? user-insurance-history tx-sender) ERR-NOT-FOUND)))
            (map-set user-insurance-history tx-sender
                (merge user-history {
                    total-claims-made: (+ (get total-claims-made user-history) u1),
                    successful-claims: (+ (get successful-claims user-history) u1),
                })
            )
        )

        ;; Update statistics
        (unwrap! (update-insurance-statistics u0 actual-claim)
            ERR-INVALID-PARAMETERS
        )

        (print {
            event: "claim-processed",
            insurance-id: insurance-id,
            claimant: tx-sender,
            claim-amount: actual-claim,
            default-amount: default-amount,
            coverage-tier: (get coverage-tier insurance-policy),
        })
        (ok actual-claim)
    )
)

;; Cancel active insurance policy (partial refund)
(define-public (cancel-insurance (insurance-id uint))
    (let (
            (insurance-policy (unwrap! (map-get? loan-insurance insurance-id) ERR-NOT-FOUND))
            (current-time block-height)
            (time-remaining (- (get end-time insurance-policy) current-time))
            (total-duration (- (get end-time insurance-policy) (get start-time insurance-policy)))
            (refund-percentage (/ (* time-remaining u70) total-duration)) ;; 70% refund rate
            (refund-amount (/ (* (get premium-paid insurance-policy) refund-percentage) u100))
        )
        (asserts! (is-eq tx-sender (get insured-party insurance-policy))
            ERR-UNAUTHORIZED
        )
        (asserts! (get is-active insurance-policy) ERR-INSURANCE-NOT-ACTIVE)
        (asserts! (not (get is-claimed insurance-policy)) ERR-CLAIM-NOT-ALLOWED)
        (asserts! (> time-remaining u0) ERR-INVALID-PARAMETERS)

        ;; Process refund
        (if (> refund-amount u0)
            (try! (as-contract (stx-transfer? refund-amount tx-sender
                (get insured-party insurance-policy)
            )))
            true
        )

        ;; Update pool reserve
        (var-set insurance-pool-reserve
            (- (var-get insurance-pool-reserve) refund-amount)
        )

        ;; Deactivate policy
        (map-set loan-insurance insurance-id
            (merge insurance-policy { is-active: false })
        )

        (print {
            event: "insurance-cancelled",
            insurance-id: insurance-id,
            insured-party: tx-sender,
            refund-amount: refund-amount,
            refund-percentage: refund-percentage,
        })
        (ok refund-amount)
    )
)

;; Contribute to insurance pool for rewards
(define-public (contribute-to-pool (amount uint))
    (let (
            (current-time block-height)
            (current-contributions (default-to {
                total-contributed: u0,
                share-percentage: u0,
                accumulated-rewards: u0,
                last-reward-claim: u0,
            }
                (map-get? premium-contributions tx-sender)
            ))
        )
        (asserts! (> amount u1000000) ERR-INVALID-AMOUNT)
        ;; Min 1 STX contribution

        ;; Transfer contribution to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        ;; Update pool reserve
        (var-set insurance-pool-reserve
            (+ (var-get insurance-pool-reserve) amount)
        )

        ;; Update contributor record
        (map-set premium-contributions tx-sender {
            total-contributed: (+ (get total-contributed current-contributions) amount),
            share-percentage: (/
                (* (+ (get total-contributed current-contributions) amount)
                    u10000
                )
                (var-get insurance-pool-reserve)
            ),
            accumulated-rewards: (get accumulated-rewards current-contributions),
            last-reward-claim: current-time,
        })

        (print {
            event: "pool-contribution",
            contributor: tx-sender,
            amount: amount,
            total-contributed: (+ (get total-contributed current-contributions) amount),
            pool-reserve: (var-get insurance-pool-reserve),
        })
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-insurance-policy (insurance-id uint))
    (map-get? loan-insurance insurance-id)
)

(define-read-only (get-user-insurance-history (user principal))
    (map-get? user-insurance-history user)
)

(define-read-only (get-insurance-pool-status)
    {
        total-reserve: (var-get insurance-pool-reserve),
        base-premium-rate: (var-get base-premium-rate),
        max-coverage: (var-get max-coverage-amount),
        min-coverage: (var-get min-coverage-amount),
        claim-processing-fee: (var-get claim-processing-fee),
    }
)

(define-read-only (calculate-insurance-premium
        (coverage-amount uint)
        (tier (string-ascii 20))
        (duration uint)
    )
    (if (is-valid-coverage-tier tier)
        (ok (calculate-premium coverage-amount tier duration))
        ERR-INVALID-PARAMETERS
    )
)

(define-read-only (get-insurance-statistics)
    (map-get? insurance-statistics u0)
)

(define-read-only (get-user-contribution-info (user principal))
    (map-get? premium-contributions user)
)

(define-read-only (is-policy-active (insurance-id uint))
    (let ((policy (map-get? loan-insurance insurance-id)))
        (match policy
            insurance-data (and
                (get is-active insurance-data)
                (not (get is-claimed insurance-data))
            )
            false
        )
    )
)

(define-read-only (get-pool-solvency-ratio)
    (let ((stats (map-get? insurance-statistics u0)))
        (match stats
            data (get pool-solvency-ratio data)
            u10000
        )
    )
)
;; Default 100% solvency

;; Admin Functions

(define-public (set-premium-rates (new-base-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (<= new-base-rate u2000) ERR-INVALID-PARAMETERS) ;; Max 20%
        (var-set base-premium-rate new-base-rate)
        (ok true)
    )
)

(define-public (set-coverage-limits
        (min-amount uint)
        (max-amount uint)
    )
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (< min-amount max-amount) ERR-INVALID-PARAMETERS)
        (var-set min-coverage-amount min-amount)
        (var-set max-coverage-amount max-amount)
        (ok true)
    )
)

(define-public (emergency-pool-withdrawal (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (<= amount (var-get insurance-pool-reserve))
            ERR-INSUFFICIENT-POOL
        )
        (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
        (var-set insurance-pool-reserve
            (- (var-get insurance-pool-reserve) amount)
        )
        (ok true)
    )
)
