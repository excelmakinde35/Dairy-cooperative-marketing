;; Dairy Cooperative Manager Contract
;; Manages milk production aggregation, buyer contracts, revenue distribution, quality standards, and logistics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-member (err u101))
(define-constant err-already-member (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-contract-not-found (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-invalid-quality (err u106))
(define-constant err-unauthorized (err u107))
(define-constant err-contract-completed (err u108))

;; Data Variables
(define-data-var cooperative-name (string-ascii 100) "Dairy Farmers Cooperative")
(define-data-var total-members uint u0)
(define-data-var total-production uint u0)
(define-data-var total-revenue uint u0)
(define-data-var contract-counter uint u0)
(define-data-var minimum-quality-score uint u70)

;; Member Data Structure
(define-map members
    principal
    {
        active: bool,
        total-production: uint,
        total-earnings: uint,
        quality-score: uint,
        join-block: uint
    }
)

;; Production Records
(define-map production-records
    { member: principal, batch-id: uint }
    {
        amount: uint,
        quality: uint,
        timestamp: uint,
        processed: bool
    }
)

;; Buyer Contracts
(define-map buyer-contracts
    uint
    {
        buyer: principal,
        amount-required: uint,
        amount-delivered: uint,
        price-per-unit: uint,
        status: (string-ascii 20),
        created-at: uint,
        deadline: uint
    }
)

;; Revenue Distribution Tracking
(define-map pending-claims
    principal
    uint
)

;; Quality Standards Tracking
(define-map quality-violations
    principal
    uint
)

;; Member Management Functions

;; Register new member
(define-public (register-member (member principal))
    (let
        (
            (existing-member (map-get? members member))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none existing-member) err-already-member)
        (map-set members member {
            active: true,
            total-production: u0,
            total-earnings: u0,
            quality-score: u100,
            join-block: stacks-block-height
        })
        (var-set total-members (+ (var-get total-members) u1))
        (ok true)
    )
)

;; Deactivate member
(define-public (deactivate-member (member principal))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-member))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set members member (merge member-data { active: false }))
        (ok true)
    )
)

;; Production Tracking Functions

;; Record milk production
(define-public (record-production (batch-id uint) (amount uint) (quality uint))
    (let
        (
            (member-data (unwrap! (map-get? members tx-sender) err-not-member))
        )
        (asserts! (get active member-data) err-unauthorized)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (and (>= quality u0) (<= quality u100)) err-invalid-quality)
        
        ;; Record production
        (map-set production-records { member: tx-sender, batch-id: batch-id } {
            amount: amount,
            quality: quality,
            timestamp: stacks-block-height,
            processed: false
        })
        
        ;; Update member stats
        (map-set members tx-sender (merge member-data {
            total-production: (+ (get total-production member-data) amount),
            quality-score: (/ (+ (get quality-score member-data) quality) u2)
        }))
        
        ;; Update cooperative totals
        (var-set total-production (+ (var-get total-production) amount))
        
        ;; Track quality violations
        (if (< quality (var-get minimum-quality-score))
            (map-set quality-violations tx-sender 
                (+ (default-to u0 (map-get? quality-violations tx-sender)) u1))
            true
        )
        
        (ok true)
    )
)

;; Buyer Contract Functions

;; Create buyer contract
(define-public (create-buyer-contract (buyer principal) (amount-required uint) (price-per-unit uint) (deadline uint))
    (let
        (
            (new-contract-id (+ (var-get contract-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount-required u0) err-invalid-amount)
        (asserts! (> price-per-unit u0) err-invalid-amount)
        
        (map-set buyer-contracts new-contract-id {
            buyer: buyer,
            amount-required: amount-required,
            amount-delivered: u0,
            price-per-unit: price-per-unit,
            status: "active",
            created-at: stacks-block-height,
            deadline: deadline
        })
        
        (var-set contract-counter new-contract-id)
        (ok new-contract-id)
    )
)

;; Update contract delivery
(define-public (record-delivery (contract-id uint) (amount uint))
    (let
        (
            (contract-data (unwrap! (map-get? buyer-contracts contract-id) err-contract-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status contract-data) "active") err-contract-completed)
        (asserts! (<= (+ (get amount-delivered contract-data) amount) (get amount-required contract-data)) err-invalid-amount)
        
        (let
            (
                (new-delivered (+ (get amount-delivered contract-data) amount))
                (is-complete (is-eq new-delivered (get amount-required contract-data)))
            )
            (map-set buyer-contracts contract-id (merge contract-data {
                amount-delivered: new-delivered,
                status: (if is-complete "completed" "active")
            }))
            
            ;; Calculate revenue
            (let
                (
                    (revenue (* amount (get price-per-unit contract-data)))
                )
                (var-set total-revenue (+ (var-get total-revenue) revenue))
                (ok revenue)
            )
        )
    )
)

;; Revenue Distribution Functions

;; Calculate member share based on production
(define-private (calculate-share (member-production uint) (total-pool uint))
    (if (is-eq (var-get total-production) u0)
        u0
        (/ (* member-production total-pool) (var-get total-production))
    )
)

;; Distribute revenue to member
(define-public (distribute-revenue (member principal) (amount uint))
    (let
        (
            (member-data (unwrap! (map-get? members member) err-not-member))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (get active member-data) err-unauthorized)
        
        (map-set pending-claims member 
            (+ (default-to u0 (map-get? pending-claims member)) amount))
        
        (map-set members member (merge member-data {
            total-earnings: (+ (get total-earnings member-data) amount)
        }))
        
        (ok true)
    )
)

;; Claim pending revenue
(define-public (claim-revenue)
    (let
        (
            (pending-amount (default-to u0 (map-get? pending-claims tx-sender)))
            (member-data (unwrap! (map-get? members tx-sender) err-not-member))
        )
        (asserts! (> pending-amount u0) err-insufficient-balance)
        (asserts! (get active member-data) err-unauthorized)
        
        (map-delete pending-claims tx-sender)
        (ok pending-amount)
    )
)

;; Read-only Functions

;; Get member information
(define-read-only (get-member-info (member principal))
    (map-get? members member)
)

;; Get production record
(define-read-only (get-production-record (member principal) (batch-id uint))
    (map-get? production-records { member: member, batch-id: batch-id })
)

;; Get buyer contract
(define-read-only (get-buyer-contract (contract-id uint))
    (map-get? buyer-contracts contract-id)
)

;; Get pending claims
(define-read-only (get-pending-claims (member principal))
    (default-to u0 (map-get? pending-claims member))
)

;; Get quality violations
(define-read-only (get-quality-violations (member principal))
    (default-to u0 (map-get? quality-violations member))
)

;; Get cooperative statistics
(define-read-only (get-cooperative-stats)
    {
        name: (var-get cooperative-name),
        total-members: (var-get total-members),
        total-production: (var-get total-production),
        total-revenue: (var-get total-revenue),
        active-contracts: (var-get contract-counter),
        minimum-quality: (var-get minimum-quality-score)
    }
)

;; Administrative Functions

;; Update minimum quality score
(define-public (update-minimum-quality (new-minimum uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (and (>= new-minimum u0) (<= new-minimum u100)) err-invalid-quality)
        (var-set minimum-quality-score new-minimum)
        (ok true)
    )
)

;; Update cooperative name
(define-public (update-cooperative-name (new-name (string-ascii 100)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set cooperative-name new-name)
        (ok true)
    )
)

