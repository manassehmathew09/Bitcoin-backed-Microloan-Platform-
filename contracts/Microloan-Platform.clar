(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-loan-exists (err u101))
(define-constant err-no-loan-found (err u102))
(define-constant err-insufficient-collateral (err u103))
(define-constant err-loan-not-active (err u104))
(define-constant err-already-funded (err u105))
(define-constant err-repayment-failed (err u106))

(define-data-var minimum-collateral-ratio uint u150)
(define-data-var platform-fee uint u1)

(define-map loans
    { loan-id: uint }
    {
        borrower: principal,
        lender: (optional principal),
        amount-stx: uint,
        collateral-btc: uint,
        interest-rate: uint,
        term-length: uint,
        status: (string-ascii 20),
        start-height: uint,
        end-height: uint,
    }
)

(define-map user-loans
    { user: principal }
    { active-loans: (list 10 uint) }
)

(define-data-var next-loan-id uint u1)

(define-read-only (get-loan (loan-id uint))
    (match (map-get? loans { loan-id: loan-id })
        loan (ok loan)
        err-no-loan-found
    )
)

(define-read-only (get-user-loans (user principal))
    (match (map-get? user-loans { user: user })
        loan-data (ok loan-data)
        (ok { active-loans: (list) })
    )
)

(define-public (create-loan
        (amount-stx uint)
        (collateral-btc uint)
        (interest-rate uint)
        (term-length uint)
    )
    (let (
            (loan-id (var-get next-loan-id))
            (user-loan-list (match (map-get? user-loans { user: tx-sender })
                existing-loans
                existing-loans
                { active-loans: (list) }
            ))
        )
        (asserts!
            (>= (* collateral-btc u100)
                (* amount-stx (var-get minimum-collateral-ratio))
            )
            err-insufficient-collateral
        )
        (map-set loans { loan-id: loan-id } {
            borrower: tx-sender,
            lender: none,
            amount-stx: amount-stx,
            collateral-btc: collateral-btc,
            interest-rate: interest-rate,
            term-length: term-length,
            status: "PENDING",
            start-height: u0,
            end-height: u0,
        })
        (map-set user-loans { user: tx-sender } { active-loans: (unwrap!
            (as-max-len? (append (get active-loans user-loan-list) loan-id) u10)
            err-loan-exists
        ) }
        )
        (var-set next-loan-id (+ loan-id u1))
        (ok loan-id)
    )
)

(define-public (fund-loan (loan-id uint))
    (let (
            (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-no-loan-found))
            (current-height burn-block-height)
        )
        (asserts! (is-eq (get status loan) "PENDING") err-loan-not-active)
        (asserts! (is-none (get lender loan)) err-already-funded)
        (try! (stx-transfer? (get amount-stx loan) tx-sender (get borrower loan)))
        (map-set loans { loan-id: loan-id }
            (merge loan {
                lender: (some tx-sender),
                status: "ACTIVE",
                start-height: current-height,
                end-height: (+ current-height (get term-length loan)),
            })
        )
        (ok true)
    )
)

(define-public (repay-loan (loan-id uint))
    (let (
            (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-no-loan-found))
            (repayment-amount (+ (get amount-stx loan)
                (/ (* (get amount-stx loan) (get interest-rate loan)) u100)
            ))
        )
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-active)
        (asserts! (is-eq (get borrower loan) tx-sender) err-not-authorized)
        (try! (stx-transfer? repayment-amount tx-sender
            (unwrap! (get lender loan) err-no-loan-found)
        ))
        (map-set loans { loan-id: loan-id } (merge loan { status: "COMPLETED" }))
        (ok true)
    )
)

(define-public (liquidate-loan (loan-id uint))
    (let ((loan (unwrap! (map-get? loans { loan-id: loan-id }) err-no-loan-found)))
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-active)
        (asserts! (>= burn-block-height (get end-height loan)) err-not-authorized)
        (map-set loans { loan-id: loan-id } (merge loan { status: "LIQUIDATED" }))
        (ok true)
    )
)
