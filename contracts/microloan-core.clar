;; Bitcoin-backed Microloan Platform - Core Contract
;; Handles loan creation, management, and repayment with Bitcoin collateral

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-COLLATERAL (err u102))
(define-constant ERR-LOAN-ALREADY-EXISTS (err u103))
(define-constant ERR-LOAN-NOT-ACTIVE (err u104))
(define-constant ERR-PAYMENT-FAILED (err u105))
(define-constant ERR-LIQUIDATION-NOT-ALLOWED (err u106))
(define-constant ERR-INVALID-AMOUNT (err u107))
(define-constant ERR-UNAUTHORIZED (err u108))

;; Data Maps
(define-map loans uint {
    borrower: principal,
    lender: (optional principal),
    amount: uint,
    collateral-amount: uint,
    interest-rate: uint,
    duration: uint,
    created-at: uint,
    due-date: uint,
    status: (string-ascii 20),
    repaid-amount: uint
})

(define-map user-loan-count principal uint)
(define-map loan-requests uint {
    borrower: principal,
    amount: uint,
    collateral-amount: uint,
    interest-rate: uint,
    duration: uint,
    description: (string-utf8 500),
    created-at: uint,
    status: (string-ascii 20)
})

;; Data Variables
(define-data-var loan-id-nonce uint u0)
(define-data-var request-id-nonce uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var min-collateral-ratio uint u15000) ;; 150% in basis points
(define-data-var liquidation-threshold uint u12000) ;; 120% in basis points

;; Private Functions
(define-private (get-next-loan-id)
    (let ((current-id (var-get loan-id-nonce)))
        (var-set loan-id-nonce (+ current-id u1))
        current-id))

(define-private (get-next-request-id)
    (let ((current-id (var-get request-id-nonce)))
        (var-set request-id-nonce (+ current-id u1))
        current-id))

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000))

(define-private (is-collateral-sufficient (loan-amount uint) (collateral-amount uint))
    (>= (* collateral-amount u10000) (* loan-amount (var-get min-collateral-ratio))))

;; Public Functions

;; Create a loan request
(define-public (create-loan-request 
    (amount uint)
    (collateral-amount uint)
    (interest-rate uint)
    (duration uint)
    (description (string-utf8 500)))
    (let 
        ((request-id (get-next-request-id))
         (current-time block-height))
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> collateral-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> duration u0) ERR-INVALID-AMOUNT)
        (asserts! (is-collateral-sufficient amount collateral-amount) ERR-INSUFFICIENT-COLLATERAL)
        
        (map-set loan-requests request-id {
            borrower: tx-sender,
            amount: amount,
            collateral-amount: collateral-amount,
            interest-rate: interest-rate,
            duration: duration,
            description: description,
            created-at: current-time,
            status: "pending"
        })
        
        (print {
            event: "loan-request-created",
            request-id: request-id,
            borrower: tx-sender,
            amount: amount,
            collateral-amount: collateral-amount
        })
        (ok request-id)))

;; Fund a loan request (lender action)
(define-public (fund-loan-request (request-id uint))
    (let 
        ((request (unwrap! (map-get? loan-requests request-id) ERR-NOT-FOUND))
         (loan-id (get-next-loan-id))
         (current-time block-height)
         (due-date (+ current-time (get duration request)))
         (platform-fee (calculate-platform-fee (get amount request))))
        
        (asserts! (is-eq (get status request) "pending") ERR-LOAN-NOT-ACTIVE)
        (asserts! (not (is-eq tx-sender (get borrower request))) ERR-UNAUTHORIZED)
        
        ;; Transfer loan amount minus platform fee to borrower
        (try! (stx-transfer? (- (get amount request) platform-fee) tx-sender (get borrower request)))
        
        ;; Transfer platform fee to contract owner
        (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))
        
        ;; Create the loan
        (map-set loans loan-id {
            borrower: (get borrower request),
            lender: (some tx-sender),
            amount: (get amount request),
            collateral-amount: (get collateral-amount request),
            interest-rate: (get interest-rate request),
            duration: (get duration request),
            created-at: current-time,
            due-date: due-date,
            status: "active",
            repaid-amount: u0
        })
        
        ;; Update request status
        (map-set loan-requests request-id (merge request {status: "funded"}))
        
        ;; Update user loan count
        (map-set user-loan-count (get borrower request) 
            (+ (default-to u0 (map-get? user-loan-count (get borrower request))) u1))
        
        (print {
            event: "loan-funded",
            loan-id: loan-id,
            request-id: request-id,
            lender: tx-sender,
            borrower: (get borrower request),
            amount: (get amount request)
        })
        (ok loan-id)))

;; Make a loan payment
(define-public (make-payment (loan-id uint) (payment-amount uint))
    (let 
        ((loan (unwrap! (map-get? loans loan-id) ERR-NOT-FOUND))
         (total-owed (+ (get amount loan) (/ (* (get amount loan) (get interest-rate loan)) u10000)))
         (remaining-balance (- total-owed (get repaid-amount loan))))
        
        (asserts! (is-eq (get status loan) "active") ERR-LOAN-NOT-ACTIVE)
        (asserts! (is-eq tx-sender (get borrower loan)) ERR-UNAUTHORIZED)
        (asserts! (> payment-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (<= payment-amount remaining-balance) ERR-INVALID-AMOUNT)
        
        ;; Transfer payment to lender
        (try! (stx-transfer? payment-amount tx-sender 
            (unwrap! (get lender loan) ERR-NOT-FOUND)))
        
        (let ((new-repaid-amount (+ (get repaid-amount loan) payment-amount))
              (new-status (if (>= new-repaid-amount total-owed) "repaid" "active")))
            
            ;; Update loan
            (map-set loans loan-id (merge loan {
                repaid-amount: new-repaid-amount,
                status: new-status
            }))
            
            (print {
                event: "payment-made",
                loan-id: loan-id,
                borrower: tx-sender,
                payment-amount: payment-amount,
                remaining-balance: (- total-owed new-repaid-amount),
                status: new-status
            })
            (ok true))))

;; Read-only functions

(define-read-only (get-loan (loan-id uint))
    (map-get? loans loan-id))

(define-read-only (get-loan-request (request-id uint))
    (map-get? loan-requests request-id))

(define-read-only (get-user-loan-count (user principal))
    (default-to u0 (map-get? user-loan-count user)))

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate))

(define-read-only (get-collateral-requirements)
    {
        min-collateral-ratio: (var-get min-collateral-ratio),
        liquidation-threshold: (var-get liquidation-threshold)
    })

(define-read-only (calculate-total-owed (loan-id uint))
    (let ((loan (unwrap! (map-get? loans loan-id) ERR-NOT-FOUND)))
        (ok (+ (get amount loan) (/ (* (get amount loan) (get interest-rate loan)) u10000)))))

(define-read-only (get-loan-status (loan-id uint))
    (let ((loan (unwrap! (map-get? loans loan-id) ERR-NOT-FOUND)))
        (ok (get status loan))))

;; Admin functions (contract owner only)

(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (<= new-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10%
        (var-set platform-fee-rate new-rate)
        (ok true)))

(define-public (set-collateral-requirements (min-ratio uint) (liquidation-ratio uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (asserts! (> min-ratio liquidation-ratio) ERR-INVALID-AMOUNT)
        (var-set min-collateral-ratio min-ratio)
        (var-set liquidation-threshold liquidation-ratio)
        (ok true)))

;; Emergency functions
(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        ;; Implementation for contract pausing would go here
        (ok true)))

(define-public (cancel-loan-request (request-id uint))
    (let ((request (unwrap! (map-get? loan-requests request-id) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get borrower request)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status request) "pending") ERR-LOAN-NOT-ACTIVE)
        (map-set loan-requests request-id (merge request {status: "cancelled"}))
        (print {
            event: "loan-request-cancelled",
            request-id: request-id,
            borrower: tx-sender
        })
        (ok true)))
