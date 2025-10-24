;; credit-pool-coordinator.clar
;; P2P lending platform with algorithmic credit scoring and collateral management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-invalid-term (err u107))
(define-constant err-overdue (err u108))
(define-constant err-not-overdue (err u109))
(define-constant err-already-funded (err u110))
(define-constant err-insufficient-collateral (err u111))
(define-constant err-loan-active (err u112))

;; Data Variables
(define-data-var loan-nonce uint u0)
(define-data-var repayment-nonce uint u0)
(define-data-var min-collateral-ratio uint u12000) ;; 120% in basis points
(define-data-var platform-fee-rate uint u100) ;; 1% (basis points)
(define-data-var max-loan-term uint u52560) ;; ~1 year in blocks
(define-data-var default-grace-period uint u1440) ;; ~10 days in blocks

;; Data Maps
(define-map LoanRequests
    { loan-id: uint }
    {
        borrower: principal,
        amount: uint,
        interest-rate: uint,
        term-blocks: uint,
        collateral-amount: uint,
        purpose: (string-ascii 200),
        status: (string-ascii 20),
        credit-score: uint,
        created-block: uint,
        funded-block: uint,
        due-block: uint,
        lender: (optional principal),
        metadata: (string-ascii 256)
    }
)

(define-map Repayments
    { repayment-id: uint }
    {
        loan-id: uint,
        borrower: principal,
        amount: uint,
        repayment-block: uint,
        is-final: bool
    }
)

(define-map BorrowerStats
    { borrower: principal }
    {
        total-loans: uint,
        active-loans: uint,
        repaid-loans: uint,
        defaulted-loans: uint,
        total-borrowed: uint,
        total-repaid: uint,
        credit-score: uint
    }
)

(define-map LenderStats
    { lender: principal }
    {
        total-loans-funded: uint,
        active-loans: uint,
        total-lent: uint,
        total-received: uint,
        total-defaults: uint
    }
)

(define-map UserLoans
    { user: principal, role: (string-ascii 10) }
    { loan-ids: (list 100 uint) }
)

(define-map LoanRepayments
    { loan-id: uint }
    {
        total-repaid: uint,
        repayment-ids: (list 50 uint)
    }
)

(define-map CollateralLocks
    { loan-id: uint }
    {
        amount: uint,
        locked: bool,
        released-block: uint
    }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (calculate-total-due (principal-amount uint) (interest-rate uint))
    (let
        (
            (interest (/ (* principal-amount interest-rate) u10000))
        )
        (+ principal-amount interest)
    )
)

(define-private (calculate-credit-score (borrower principal))
    (let
        (
            (stats (default-to
                { total-loans: u0, active-loans: u0, repaid-loans: u0, defaulted-loans: u0, total-borrowed: u0, total-repaid: u0, credit-score: u500 }
                (map-get? BorrowerStats { borrower: borrower })))
            (total-loans (get total-loans stats))
            (repaid-loans (get repaid-loans stats))
            (defaulted-loans (get defaulted-loans stats))
            (base-score u500)
        )
        (if (is-eq total-loans u0)
            base-score
            (let
                (
                    (repayment-rate (if (> total-loans u0)
                                       (/ (* repaid-loans u1000) total-loans)
                                       u0))
                    (default-penalty (* defaulted-loans u100))
                    (calculated-score (if (> repayment-rate default-penalty)
                                         (- repayment-rate default-penalty)
                                         u0))
                )
                (if (> calculated-score u1000)
                    u1000
                    calculated-score)
            )
        )
    )
)

(define-private (add-loan-to-user (user principal) (loan-id uint) (role (string-ascii 10)))
    (let
        (
            (current-loans (default-to { loan-ids: (list ) }
                (map-get? UserLoans { user: user, role: role })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get loan-ids current-loans) loan-id) u100)))
        )
        (map-set UserLoans { user: user, role: role } { loan-ids: updated-list })
    )
)

(define-private (update-borrower-stats-create (borrower principal) (amount uint))
    (let
        (
            (current-stats (default-to
                { total-loans: u0, active-loans: u0, repaid-loans: u0, defaulted-loans: u0, total-borrowed: u0, total-repaid: u0, credit-score: u500 }
                (map-get? BorrowerStats { borrower: borrower })))
        )
        (map-set BorrowerStats
            { borrower: borrower }
            {
                total-loans: (+ (get total-loans current-stats) u1),
                active-loans: (+ (get active-loans current-stats) u1),
                repaid-loans: (get repaid-loans current-stats),
                defaulted-loans: (get defaulted-loans current-stats),
                total-borrowed: (+ (get total-borrowed current-stats) amount),
                total-repaid: (get total-repaid current-stats),
                credit-score: (calculate-credit-score borrower)
            }
        )
    )
)

(define-private (update-lender-stats-fund (lender principal) (amount uint))
    (let
        (
            (current-stats (default-to
                { total-loans-funded: u0, active-loans: u0, total-lent: u0, total-received: u0, total-defaults: u0 }
                (map-get? LenderStats { lender: lender })))
        )
        (map-set LenderStats
            { lender: lender }
            {
                total-loans-funded: (+ (get total-loans-funded current-stats) u1),
                active-loans: (+ (get active-loans current-stats) u1),
                total-lent: (+ (get total-lent current-stats) amount),
                total-received: (get total-received current-stats),
                total-defaults: (get total-defaults current-stats)
            }
        )
    )
)

;; Public Functions

;; Create Loan Request
(define-public (create-loan-request
    (amount uint)
    (interest-rate uint)
    (term-blocks uint)
    (collateral-amount uint)
    (purpose (string-ascii 200))
    (metadata (string-ascii 256)))
    (let
        (
            (loan-id (+ (var-get loan-nonce) u1))
            (credit-score (calculate-credit-score tx-sender))
            (required-collateral (/ (* amount (var-get min-collateral-ratio)) u10000))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (> term-blocks u0) err-invalid-term)
        (asserts! (<= term-blocks (var-get max-loan-term)) err-invalid-term)
        (asserts! (>= collateral-amount required-collateral) err-insufficient-collateral)
        
        (try! (stx-transfer? collateral-amount tx-sender (as-contract tx-sender)))
        
        (map-set LoanRequests
            { loan-id: loan-id }
            {
                borrower: tx-sender,
                amount: amount,
                interest-rate: interest-rate,
                term-blocks: term-blocks,
                collateral-amount: collateral-amount,
                purpose: purpose,
                status: "pending",
                credit-score: credit-score,
                created-block: block-height,
                funded-block: u0,
                due-block: u0,
                lender: none,
                metadata: metadata
            }
        )
        
        (map-set CollateralLocks
            { loan-id: loan-id }
            { amount: collateral-amount, locked: true, released-block: u0 }
        )
        
        (add-loan-to-user tx-sender loan-id "borrower")
        (var-set loan-nonce loan-id)
        (ok loan-id)
    )
)

;; Fund Loan
(define-public (fund-loan (loan-id uint))
    (let
        (
            (loan (unwrap! (map-get? LoanRequests { loan-id: loan-id }) err-not-found))
            (amount (get amount loan))
            (borrower (get borrower loan))
            (platform-fee (calculate-platform-fee amount))
            (net-amount (- amount platform-fee))
            (due-block (+ block-height (get term-blocks loan)))
        )
        (asserts! (is-eq (get status loan) "pending") err-already-funded)
        (asserts! (not (is-eq tx-sender borrower)) err-unauthorized)
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? net-amount tx-sender borrower)))
        
        (map-set LoanRequests
            { loan-id: loan-id }
            (merge loan {
                status: "active",
                funded-block: block-height,
                due-block: due-block,
                lender: (some tx-sender)
            })
        )
        
        (map-set LoanRepayments
            { loan-id: loan-id }
            { total-repaid: u0, repayment-ids: (list ) }
        )
        
        (update-borrower-stats-create borrower amount)
        (update-lender-stats-fund tx-sender amount)
        (add-loan-to-user tx-sender loan-id "lender")
        (ok true)
    )
)

;; Make Repayment
(define-public (make-repayment (loan-id uint) (amount uint))
    (let
        (
            (loan (unwrap! (map-get? LoanRequests { loan-id: loan-id }) err-not-found))
            (repayment-id (+ (var-get repayment-nonce) u1))
            (lender (unwrap! (get lender loan) err-not-found))
            (total-due (calculate-total-due (get amount loan) (get interest-rate loan)))
            (repayment-record (default-to
                { total-repaid: u0, repayment-ids: (list ) }
                (map-get? LoanRepayments { loan-id: loan-id })))
            (new-total-repaid (+ (get total-repaid repayment-record) amount))
            (is-final-payment (>= new-total-repaid total-due))
        )
        (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
        (asserts! (is-eq (get status loan) "active") err-invalid-status)
        (asserts! (> amount u0) err-invalid-amount)
        
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? amount tx-sender lender)))
        
        (map-set Repayments
            { repayment-id: repayment-id }
            {
                loan-id: loan-id,
                borrower: tx-sender,
                amount: amount,
                repayment-block: block-height,
                is-final: is-final-payment
            }
        )
        
        (let
            (
                (updated-repayment-ids (unwrap-panic (as-max-len?
                    (append (get repayment-ids repayment-record) repayment-id) u50)))
            )
            (map-set LoanRepayments
                { loan-id: loan-id }
                { total-repaid: new-total-repaid, repayment-ids: updated-repayment-ids }
            )
        )
        
        (if is-final-payment
            (begin
                (map-set LoanRequests
                    { loan-id: loan-id }
                    (merge loan { status: "repaid" })
                )
                (let
                    (
                        (collateral-lock (unwrap! (map-get? CollateralLocks { loan-id: loan-id }) err-not-found))
                    )
                    (try! (as-contract (stx-transfer? (get amount collateral-lock) tx-sender (get borrower loan))))
                    (map-set CollateralLocks
                        { loan-id: loan-id }
                        (merge collateral-lock { locked: false, released-block: block-height })
                    )
                )
                (let
                    (
                        (borrower-stats (unwrap! (map-get? BorrowerStats { borrower: (get borrower loan) }) err-not-found))
                        (lender-stats (unwrap! (map-get? LenderStats { lender: lender }) err-not-found))
                    )
                    (map-set BorrowerStats
                        { borrower: (get borrower loan) }
                        (merge borrower-stats {
                            active-loans: (- (get active-loans borrower-stats) u1),
                            repaid-loans: (+ (get repaid-loans borrower-stats) u1),
                            total-repaid: (+ (get total-repaid borrower-stats) new-total-repaid),
                            credit-score: (calculate-credit-score (get borrower loan))
                        })
                    )
                    (map-set LenderStats
                        { lender: lender }
                        (merge lender-stats {
                            active-loans: (- (get active-loans lender-stats) u1),
                            total-received: (+ (get total-received lender-stats) new-total-repaid)
                        })
                    )
                )
            )
            true
        )
        
        (var-set repayment-nonce repayment-id)
        (ok repayment-id)
    )
)

;; Process Default
(define-public (process-default (loan-id uint))
    (let
        (
            (loan (unwrap! (map-get? LoanRequests { loan-id: loan-id }) err-not-found))
            (lender (unwrap! (get lender loan) err-not-found))
            (collateral-lock (unwrap! (map-get? CollateralLocks { loan-id: loan-id }) err-not-found))
            (grace-deadline (+ (get due-block loan) (var-get default-grace-period)))
        )
        (asserts! (is-eq (get status loan) "active") err-invalid-status)
        (asserts! (>= block-height grace-deadline) err-not-overdue)
        
        (try! (as-contract (stx-transfer? (get amount collateral-lock) tx-sender lender)))
        
        (map-set LoanRequests
            { loan-id: loan-id }
            (merge loan { status: "defaulted" })
        )
        
        (map-set CollateralLocks
            { loan-id: loan-id }
            (merge collateral-lock { locked: false, released-block: block-height })
        )
        
        (let
            (
                (borrower-stats (unwrap! (map-get? BorrowerStats { borrower: (get borrower loan) }) err-not-found))
                (lender-stats (unwrap! (map-get? LenderStats { lender: lender }) err-not-found))
            )
            (map-set BorrowerStats
                { borrower: (get borrower loan) }
                (merge borrower-stats {
                    active-loans: (- (get active-loans borrower-stats) u1),
                    defaulted-loans: (+ (get defaulted-loans borrower-stats) u1),
                    credit-score: (calculate-credit-score (get borrower loan))
                })
            )
            (map-set LenderStats
                { lender: lender }
                (merge lender-stats {
                    active-loans: (- (get active-loans lender-stats) u1),
                    total-defaults: (+ (get total-defaults lender-stats) u1)
                })
            )
        )
        
        (ok true)
    )
)

;; Cancel Loan Request
(define-public (cancel-loan-request (loan-id uint))
    (let
        (
            (loan (unwrap! (map-get? LoanRequests { loan-id: loan-id }) err-not-found))
            (collateral-lock (unwrap! (map-get? CollateralLocks { loan-id: loan-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get borrower loan)) err-unauthorized)
        (asserts! (is-eq (get status loan) "pending") err-loan-active)
        
        (try! (as-contract (stx-transfer? (get amount collateral-lock) tx-sender (get borrower loan))))
        
        (map-set LoanRequests
            { loan-id: loan-id }
            (merge loan { status: "cancelled" })
        )
        
        (map-set CollateralLocks
            { loan-id: loan-id }
            (merge collateral-lock { locked: false, released-block: block-height })
        )
        
        (ok true)
    )
)

;; Update Min Collateral Ratio
(define-public (set-min-collateral-ratio (new-ratio uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= new-ratio u10000) err-invalid-amount)
        (var-set min-collateral-ratio new-ratio)
        (ok true)
    )
)

;; Update Platform Fee Rate
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u500) err-invalid-amount)
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-loan (loan-id uint))
    (map-get? LoanRequests { loan-id: loan-id })
)

(define-read-only (get-repayment (repayment-id uint))
    (map-get? Repayments { repayment-id: repayment-id })
)

(define-read-only (get-borrower-stats (borrower principal))
    (map-get? BorrowerStats { borrower: borrower })
)

(define-read-only (get-lender-stats (lender principal))
    (map-get? LenderStats { lender: lender })
)

(define-read-only (get-user-loans (user principal) (role (string-ascii 10)))
    (map-get? UserLoans { user: user, role: role })
)

(define-read-only (get-loan-repayments (loan-id uint))
    (map-get? LoanRepayments { loan-id: loan-id })
)

(define-read-only (get-collateral-lock (loan-id uint))
    (map-get? CollateralLocks { loan-id: loan-id })
)

(define-read-only (get-loan-count)
    (var-get loan-nonce)
)

(define-read-only (get-repayment-count)
    (var-get repayment-nonce)
)

(define-read-only (get-credit-score (borrower principal))
    (calculate-credit-score borrower)
)

(define-read-only (get-min-collateral-ratio)
    (var-get min-collateral-ratio)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-max-loan-term)
    (var-get max-loan-term)
)

(define-read-only (get-default-grace-period)
    (var-get default-grace-period)
)


;; title: credit-pool-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

