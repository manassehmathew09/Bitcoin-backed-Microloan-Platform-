;; Bitcoin-backed Microloan Platform - Reputation System
;; Independent feature for tracking user creditworthiness and loan performance history

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-UNAUTHORIZED (err u202))
(define-constant ERR-INVALID-RATING (err u203))
(define-constant ERR-SELF-RATING-NOT-ALLOWED (err u204))
(define-constant ERR-ALREADY-RATED (err u205))
(define-constant ERR-INVALID-PARAMETERS (err u206))

;; Reputation tiers
(define-constant TIER-BRONZE "bronze")
(define-constant TIER-SILVER "silver")
(define-constant TIER-GOLD "gold")
(define-constant TIER-PLATINUM "platinum")
(define-constant TIER-DIAMOND "diamond")

;; Data Maps
(define-map user-reputation
    principal
    {
        credit-score: uint,
        total-loans: uint,
        successful-loans: uint,
        defaulted-loans: uint,
        total-volume: uint,
        avg-repayment-time: uint,
        reputation-tier: (string-ascii 20),
        last-updated: uint,
        is-verified: bool,
    }
)

(define-map loan-ratings
    uint
    {
        borrower: principal,
        lender: principal,
        borrower-rating: uint,
        lender-rating: uint,
        borrower-feedback: (string-utf8 500),
        lender-feedback: (string-utf8 500),
        created-at: uint,
        is-completed: bool,
    }
)

(define-map user-endorsements
    principal
    {
        total-endorsements: uint,
        endorsers: (list 50 principal),
        skill-tags: (list 20 (string-ascii 50)),
        last-endorsement: uint,
    }
)

(define-map reputation-milestones
    principal
    {
        first-loan-milestone: bool,
        perfect-record-milestone: bool,
        volume-milestone-1k: bool,
        volume-milestone-10k: bool,
        volume-milestone-100k: bool,
        long-term-borrower: bool,
        trusted-lender: bool,
    }
)

;; Data Variables
(define-data-var rating-id-nonce uint u0)
(define-data-var min-credit-score uint u300)
(define-data-var max-credit-score uint u850)
(define-data-var reputation-update-fee uint u1000) ;; 0.001 STX

;; Private Functions
(define-private (get-next-rating-id)
    (let ((current-id (var-get rating-id-nonce)))
        (var-set rating-id-nonce (+ current-id u1))
        current-id
    )
)

(define-private (calculate-credit-score (reputation {
    total-loans: uint,
    successful-loans: uint,
    defaulted-loans: uint,
    total-volume: uint,
    avg-repayment-time: uint,
}))
    (let (
            (success-rate (if (> (get total-loans reputation) u0)
                (/ (* (get successful-loans reputation) u100)
                    (get total-loans reputation)
                )
                u0
            ))
            (default-penalty (* (get defaulted-loans reputation) u50))
            (volume-bonus (if (<= (/ (get total-volume reputation) u1000) u100)
                (/ (get total-volume reputation) u1000)
                u100
            ))
            (time-bonus (if (<= (get avg-repayment-time reputation) u30)
                u50
                u0
            ))
            (base-score (+ u500 success-rate volume-bonus time-bonus))
            (clamped-score (- base-score default-penalty))
        )
        (if (< clamped-score (var-get min-credit-score))
            (var-get min-credit-score)
            (if (> clamped-score (var-get max-credit-score))
                (var-get max-credit-score)
                clamped-score
            )
        )
    )
)

(define-private (determine-reputation-tier (credit-score uint))
    (if (>= credit-score u800)
        TIER-DIAMOND
        (if (>= credit-score u750)
            TIER-PLATINUM
            (if (>= credit-score u700)
                TIER-GOLD
                (if (>= credit-score u600)
                    TIER-SILVER
                    TIER-BRONZE
                )
            )
        )
    )
)

(define-private (is-valid-rating (rating uint))
    (and (>= rating u1) (<= rating u5))
)

;; Public Functions

;; Initialize user reputation profile
(define-public (initialize-reputation)
    (let ((current-time block-height))
        (asserts! (is-none (map-get? user-reputation tx-sender)) ERR-UNAUTHORIZED)

        (map-set user-reputation tx-sender {
            credit-score: u500,
            total-loans: u0,
            successful-loans: u0,
            defaulted-loans: u0,
            total-volume: u0,
            avg-repayment-time: u0,
            reputation-tier: TIER-BRONZE,
            last-updated: current-time,
            is-verified: false,
        })

        (map-set reputation-milestones tx-sender {
            first-loan-milestone: false,
            perfect-record-milestone: false,
            volume-milestone-1k: false,
            volume-milestone-10k: false,
            volume-milestone-100k: false,
            long-term-borrower: false,
            trusted-lender: false,
        })

        (print {
            event: "reputation-initialized",
            user: tx-sender,
            initial-score: u500,
        })
        (ok true)
    )
)

;; Update loan statistics (would be called by the core contract)
(define-public (update-loan-stats
        (user principal)
        (loan-amount uint)
        (was-successful bool)
        (repayment-days uint)
    )
    (let (
            (current-reputation (unwrap! (map-get? user-reputation user) ERR-NOT-FOUND))
            (current-time block-height)
            (new-total-loans (+ (get total-loans current-reputation) u1))
            (new-successful-loans (+ (get successful-loans current-reputation)
                (if was-successful
                    u1
                    u0
                )))
            (new-defaulted-loans (+ (get defaulted-loans current-reputation)
                (if was-successful
                    u0
                    u1
                )))
            (new-total-volume (+ (get total-volume current-reputation) loan-amount))
            (new-avg-repayment (/
                (+
                    (* (get avg-repayment-time current-reputation)
                        (get total-loans current-reputation)
                    )
                    repayment-days
                )
                new-total-loans
            ))
            (updated-reputation {
                total-loans: new-total-loans,
                successful-loans: new-successful-loans,
                defaulted-loans: new-defaulted-loans,
                total-volume: new-total-volume,
                avg-repayment-time: new-avg-repayment,
            })
            (new-credit-score (calculate-credit-score updated-reputation))
            (new-tier (determine-reputation-tier new-credit-score))
        )
        ;; Update reputation
        (map-set user-reputation user
            (merge current-reputation {
                credit-score: new-credit-score,
                total-loans: new-total-loans,
                successful-loans: new-successful-loans,
                defaulted-loans: new-defaulted-loans,
                total-volume: new-total-volume,
                avg-repayment-time: new-avg-repayment,
                reputation-tier: new-tier,
                last-updated: current-time,
            })
        )

        ;; Check and update milestones
        (unwrap-panic (check-and-update-milestones user current-reputation new-total-loans
            new-total-volume was-successful
        ))

        (print {
            event: "reputation-updated",
            user: user,
            new-score: new-credit-score,
            new-tier: new-tier,
            loan-successful: was-successful,
        })
        (ok new-credit-score)
    )
)

;; Rate a completed loan interaction
(define-public (rate-loan-interaction
        (loan-id uint)
        (counterparty principal)
        (rating uint)
        (feedback (string-utf8 500))
        (is-borrower bool)
    )
    (let (
            (rating-record (map-get? loan-ratings loan-id))
            (current-time block-height)
        )
        (asserts! (is-valid-rating rating) ERR-INVALID-RATING)
        (asserts! (not (is-eq tx-sender counterparty))
            ERR-SELF-RATING-NOT-ALLOWED
        )

        (match rating-record
            existing-rating
            (begin
                ;; Update existing rating
                (asserts! (not (get is-completed existing-rating))
                    ERR-ALREADY-RATED
                )
                (if is-borrower
                    (map-set loan-ratings loan-id
                        (merge existing-rating {
                            borrower-rating: rating,
                            borrower-feedback: feedback,
                            is-completed: true,
                        })
                    )
                    (map-set loan-ratings loan-id
                        (merge existing-rating {
                            lender-rating: rating,
                            lender-feedback: feedback,
                            is-completed: true,
                        })
                    )
                )
            )
            ;; Create new rating record
            (if is-borrower
                (map-set loan-ratings loan-id {
                    borrower: tx-sender,
                    lender: counterparty,
                    borrower-rating: rating,
                    lender-rating: u0,
                    borrower-feedback: feedback,
                    lender-feedback: u"",
                    created-at: current-time,
                    is-completed: false,
                })
                (map-set loan-ratings loan-id {
                    borrower: counterparty,
                    lender: tx-sender,
                    borrower-rating: u0,
                    lender-rating: rating,
                    borrower-feedback: u"",
                    lender-feedback: feedback,
                    created-at: current-time,
                    is-completed: false,
                })
            )
        )

        (print {
            event: "loan-rated",
            loan-id: loan-id,
            rater: tx-sender,
            counterparty: counterparty,
            rating: rating,
            is-borrower: is-borrower,
        })
        (ok true)
    )
)

(define-private (contains-endorser
        (endorser principal)
        (endorsers (list 50 principal))
    )
    (is-some (fold check-endorser endorsers (some endorser)))
)

(define-private (check-endorser
        (item principal)
        (target (optional principal))
    )
    (match target
        t (if (is-eq item t)
            none
            (some t)
        )
        none
    )
)

(define-public (endorse-user
        (user principal)
        (skill-tag (string-ascii 50))
    )
    (let (
            (current-endorsements (default-to {
                total-endorsements: u0,
                endorsers: (list),
                skill-tags: (list),
                last-endorsement: u0,
            }
                (map-get? user-endorsements user)
            ))
            (current-time block-height)
            (endorser-list (get endorsers current-endorsements))
        )
        (asserts! (not (is-eq tx-sender user)) ERR-SELF-RATING-NOT-ALLOWED)
        (asserts! (not (contains-endorser tx-sender endorser-list))
            ERR-ALREADY-RATED
        )

        (try! (stx-transfer? (var-get reputation-update-fee) tx-sender CONTRACT-OWNER))

        (map-set user-endorsements user {
            total-endorsements: (+ (get total-endorsements current-endorsements) u1),
            endorsers: (unwrap! (as-max-len? (append endorser-list tx-sender) u50)
                ERR-INVALID-PARAMETERS
            ),
            skill-tags: (unwrap!
                (as-max-len?
                    (append (get skill-tags current-endorsements) skill-tag)
                    u20
                )
                ERR-INVALID-PARAMETERS
            ),
            last-endorsement: current-time,
        })

        (print {
            event: "user-endorsed",
            endorsed-user: user,
            endorser: tx-sender,
            skill-tag: skill-tag,
        })
        (ok true)
    )
)

;; Private helper function for milestone checking
(define-private (check-and-update-milestones
        (user principal)
        (old-reputation {
            credit-score: uint,
            total-loans: uint,
            successful-loans: uint,
            defaulted-loans: uint,
            total-volume: uint,
            avg-repayment-time: uint,
            reputation-tier: (string-ascii 20),
            last-updated: uint,
            is-verified: bool,
        })
        (new-total-loans uint)
        (new-total-volume uint)
        (was-successful bool)
    )
    (let ((current-milestones (default-to {
            first-loan-milestone: false,
            perfect-record-milestone: false,
            volume-milestone-1k: false,
            volume-milestone-10k: false,
            volume-milestone-100k: false,
            long-term-borrower: false,
            trusted-lender: false,
        }
            (map-get? reputation-milestones user)
        )))
        (map-set reputation-milestones user {
            first-loan-milestone: (or (get first-loan-milestone current-milestones) (>= new-total-loans u1)),
            perfect-record-milestone: (or
                (get perfect-record-milestone current-milestones)
                (and (>= new-total-loans u10) (is-eq (get defaulted-loans old-reputation) u0))
            ),
            volume-milestone-1k: (or (get volume-milestone-1k current-milestones) (>= new-total-volume u1000000000)), ;; 1k STX in microSTX
            volume-milestone-10k: (or (get volume-milestone-10k current-milestones) (>= new-total-volume u10000000000)), ;; 10k STX
            volume-milestone-100k: (or (get volume-milestone-100k current-milestones) (>= new-total-volume u100000000000)), ;; 100k STX
            long-term-borrower: (or (get long-term-borrower current-milestones) (>= new-total-loans u50)),
            trusted-lender: (or (get trusted-lender current-milestones) (>= new-total-loans u25)),
        })
        (ok true)
    )
)

;; Read-only functions

(define-read-only (get-user-reputation (user principal))
    (map-get? user-reputation user)
)

(define-read-only (get-loan-rating (loan-id uint))
    (map-get? loan-ratings loan-id)
)

(define-read-only (get-user-endorsements (user principal))
    (map-get? user-endorsements user)
)

(define-read-only (get-user-milestones (user principal))
    (map-get? reputation-milestones user)
)

(define-read-only (get-credit-score (user principal))
    (let ((reputation (map-get? user-reputation user)))
        (match reputation
            user-rep (some (get credit-score user-rep))
            none
        )
    )
)

(define-read-only (get-reputation-tier (user principal))
    (let ((reputation (map-get? user-reputation user)))
        (match reputation
            user-rep (some (get reputation-tier user-rep))
            none
        )
    )
)

(define-read-only (is-user-verified (user principal))
    (let ((reputation (map-get? user-reputation user)))
        (match reputation
            user-rep (get is-verified user-rep)
            false
        )
    )
)

(define-read-only (get-reputation-stats)
    {
        min-credit-score: (var-get min-credit-score),
        max-credit-score: (var-get max-credit-score),
        reputation-update-fee: (var-get reputation-update-fee),
    }
)

;; Admin functions

(define-public (verify-user (user principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (let ((current-reputation (unwrap! (map-get? user-reputation user) ERR-NOT-FOUND)))
            (map-set user-reputation user
                (merge current-reputation { is-verified: true })
            )
            (ok true)
        )
    )
)

(define-public (set-reputation-parameters
        (min-score uint)
        (max-score uint)
        (update-fee uint)
    )
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (< min-score max-score) ERR-INVALID-PARAMETERS)
        (var-set min-credit-score min-score)
        (var-set max-credit-score max-score)
        (var-set reputation-update-fee update-fee)
        (ok true)
    )
)

;; Emergency functions
(define-public (reset-user-reputation (user principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (map-delete user-reputation user)
        (map-delete reputation-milestones user)
        (map-delete user-endorsements user)
        (ok true)
    )
)
