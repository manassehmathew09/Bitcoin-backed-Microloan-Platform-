(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-loan-exists (err u101))
(define-constant err-no-loan-found (err u102))
(define-constant err-insufficient-collateral (err u103))
(define-constant err-loan-not-active (err u104))
(define-constant err-already-funded (err u105))
(define-constant err-repayment-failed (err u106))
(define-constant err-invalid-btc-price (err u107))
(define-constant err-healthy-loan (err u108))
(define-constant err-payment-not-found (err u109))

(define-data-var minimum-collateral-ratio uint u150)
(define-data-var platform-fee uint u1)
(define-data-var btc-price-usd uint u50000)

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
(define-data-var next-payment-id uint u1)

(define-map payment-history
    { payment-id: uint }
    {
        loan-id: uint,
        payer: principal,
        amount: uint,
        payment-type: (string-ascii 20),
        block-height: uint,
        timestamp: uint,
    }
)

(define-map loan-payment-records
    { loan-id: uint }
    { payment-ids: (list 50 uint) }
)

(define-map user-payment-stats
    { user: principal }
    {
        total-payments: uint,
        total-amount-paid: uint,
        on-time-payments: uint,
        late-payments: uint,
    }
)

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
        (try! (record-payment loan-id tx-sender repayment-amount "FULL_REPAYMENT"))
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

(define-public (update-btc-price (new-price uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
        (asserts! (> new-price u0) err-invalid-btc-price)
        (var-set btc-price-usd new-price)
        (ok true)
    )
)

(define-read-only (get-loan-health (loan-id uint))
    (match (map-get? loans { loan-id: loan-id })
        loan (let (
                (collateral-value-usd (* (get collateral-btc loan) (var-get btc-price-usd)))
                (loan-value-usd (* (get amount-stx loan) u100))
                (current-ratio (/ (* collateral-value-usd u100) loan-value-usd))
            )
            (ok {
                health-ratio: current-ratio,
                is-healthy: (>= current-ratio (var-get minimum-collateral-ratio)),
                collateral-value: collateral-value-usd,
                loan-value: loan-value-usd,
            })
        )
        err-no-loan-found
    )
)

(define-read-only (get-at-risk-loans (max-loans uint))
    (let ((risky-loans (filter is-loan-at-risk (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))))
        (ok risky-loans)
    )
)

(define-private (is-loan-at-risk (loan-id uint))
    (match (map-get? loans { loan-id: loan-id })
        loan (let (
                (collateral-value-usd (* (get collateral-btc loan) (var-get btc-price-usd)))
                (loan-value-usd (* (get amount-stx loan) u100))
                (current-ratio (/ (* collateral-value-usd u100) loan-value-usd))
            )
            (and
                (is-eq (get status loan) "ACTIVE")
                (< current-ratio (var-get minimum-collateral-ratio))
            )
        )
        false
    )
)

(define-public (partial-liquidate
        (loan-id uint)
        (liquidation-amount uint)
    )
    (let (
            (loan (unwrap! (map-get? loans { loan-id: loan-id }) err-no-loan-found))
            (collateral-value-usd (* (get collateral-btc loan) (var-get btc-price-usd)))
            (loan-value-usd (* (get amount-stx loan) u100))
            (current-ratio (/ (* collateral-value-usd u100) loan-value-usd))
            (lender (unwrap! (get lender loan) err-no-loan-found))
            (collateral-to-liquidate (/ (* liquidation-amount u100) (var-get btc-price-usd)))
            (remaining-collateral (- (get collateral-btc loan) collateral-to-liquidate))
            (remaining-loan-amount (- (get amount-stx loan) liquidation-amount))
        )
        (asserts! (is-eq (get status loan) "ACTIVE") err-loan-not-active)
        (asserts! (< current-ratio (var-get minimum-collateral-ratio))
            err-healthy-loan
        )
        (asserts! (is-eq tx-sender lender) err-not-authorized)
        (asserts! (< liquidation-amount (get amount-stx loan)) err-not-authorized)
        (try! (stx-transfer? liquidation-amount tx-sender (get borrower loan)))
        (try! (record-payment loan-id tx-sender liquidation-amount
            "PARTIAL_LIQUIDATION"
        ))
        (map-set loans { loan-id: loan-id }
            (merge loan {
                amount-stx: remaining-loan-amount,
                collateral-btc: remaining-collateral,
            })
        )
        (ok true)
    )
)

(define-private (record-payment
        (loan-id uint)
        (payer principal)
        (amount uint)
        (payment-type (string-ascii 20))
    )
    (let (
            (payment-id (var-get next-payment-id))
            (current-records (match (map-get? loan-payment-records { loan-id: loan-id })
                existing
                existing
                { payment-ids: (list) }
            ))
            (current-stats (match (map-get? user-payment-stats { user: payer })
                existing
                existing
                {
                    total-payments: u0,
                    total-amount-paid: u0,
                    on-time-payments: u0,
                    late-payments: u0,
                }
            ))
            (loan-info (unwrap! (map-get? loans { loan-id: loan-id }) (err u999)))
            (is-on-time (< burn-block-height (get end-height loan-info)))
        )
        (map-set payment-history { payment-id: payment-id } {
            loan-id: loan-id,
            payer: payer,
            amount: amount,
            payment-type: payment-type,
            block-height: burn-block-height,
            timestamp: burn-block-height,
        })
        (map-set loan-payment-records { loan-id: loan-id } { payment-ids: (unwrap!
            (as-max-len? (append (get payment-ids current-records) payment-id)
                u50
            )
            (err u999)
        ) }
        )
        (map-set user-payment-stats { user: payer } {
            total-payments: (+ (get total-payments current-stats) u1),
            total-amount-paid: (+ (get total-amount-paid current-stats) amount),
            on-time-payments: (if is-on-time
                (+ (get on-time-payments current-stats) u1)
                (get on-time-payments current-stats)
            ),
            late-payments: (if is-on-time
                (get late-payments current-stats)
                (+ (get late-payments current-stats) u1)
            ),
        })
        (var-set next-payment-id (+ payment-id u1))
        (ok payment-id)
    )
)

(define-read-only (get-payment-history (loan-id uint))
    (match (map-get? loan-payment-records { loan-id: loan-id })
        records (ok (get payment-ids records))
        (ok (list))
    )
)

(define-read-only (get-payment-details (payment-id uint))
    (match (map-get? payment-history { payment-id: payment-id })
        payment (ok payment)
        err-payment-not-found
    )
)

(define-read-only (get-user-payment-stats-info (user principal))
    (match (map-get? user-payment-stats { user: user })
        stats (ok stats)
        (ok {
            total-payments: u0,
            total-amount-paid: u0,
            on-time-payments: u0,
            late-payments: u0,
        })
    )
)

(define-read-only (calculate-payment-score (user principal))
    (match (map-get? user-payment-stats { user: user })
        stats (let (
                (total-payments (get total-payments stats))
                (on-time-payments (get on-time-payments stats))
                (score (if (> total-payments u0)
                    (/ (* on-time-payments u100) total-payments)
                    u0
                ))
            )
            (ok {
                payment-score: score,
                total-payments: total-payments,
                on-time-rate: score,
            })
        )
        (ok {
            payment-score: u0,
            total-payments: u0,
            on-time-rate: u0,
        })
    )
)
