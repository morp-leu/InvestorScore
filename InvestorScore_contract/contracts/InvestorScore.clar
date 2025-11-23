;; title: InvestorScore
;; version: 1.0.0
;; summary: Investor reputation oracle measuring portfolio performance, deal sourcing quality, and fund management history
;; description: A comprehensive scoring system for investors with compound scoring and benchmarking capabilities

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-score (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-weight (err u105))

;; Score weight constants (basis points, total = 10000)
(define-constant portfolio-weight u4000) ;; 40%
(define-constant deal-sourcing-weight u3500) ;; 35%
(define-constant fund-management-weight u2500) ;; 25%

;; data vars
(define-data-var total-investors uint u0)
(define-data-var benchmark-score uint u0)

;; data maps
;; Investor profile with comprehensive metrics
(define-map investors
    principal
    {
        portfolio-performance: uint,        ;; Score 0-100
        deal-sourcing-quality: uint,        ;; Score 0-100
        fund-management-history: uint,      ;; Score 0-100
        compound-score: uint,               ;; Weighted average 0-10000
        total-deals: uint,
        successful-deals: uint,
        total-aum: uint,                    ;; Assets under management
        registration-height: uint,
        last-updated: uint,
        is-verified: bool
    }
)

;; Deal tracking for sourcing quality
(define-map deals
    uint
    {
        investor: principal,
        deal-value: uint,
        success-rating: uint,               ;; Score 0-100
        block-height: uint
    }
)

;; Fund performance tracking
(define-map fund-records
    { investor: principal, fund-id: uint }
    {
        initial-value: uint,
        current-value: uint,
        performance-score: uint,            ;; Score 0-100
        duration-blocks: uint,
        last-updated: uint
    }
)

;; Benchmarking data
(define-map benchmark-categories
    { category: (string-ascii 50) }
    {
        average-score: uint,
        top-performer: (optional principal),
        total-participants: uint
    }
)

;; Deal counter
(define-data-var deal-nonce uint u0)

;; private functions

;; Calculate compound score based on weighted metrics
(define-private (calculate-compound-score (portfolio uint) (deal-sourcing uint) (fund-mgmt uint))
    (let
        (
            (portfolio-component (/ (* portfolio portfolio-weight) u100))
            (deal-component (/ (* deal-sourcing deal-sourcing-weight) u100))
            (fund-component (/ (* fund-mgmt fund-management-weight) u100))
        )
        (+ portfolio-component (+ deal-component fund-component))
    )
)

;; Validate score is within range 0-100
(define-private (is-valid-score (score uint))
    (and (>= score u0) (<= score u100))
)

;; public functions

;; Register a new investor
(define-public (register-investor)
    (let
        (
            (caller tx-sender)
            (existing (map-get? investors caller))
        )
        (asserts! (is-none existing) err-already-exists)
        (map-set investors caller
            {
                portfolio-performance: u0,
                deal-sourcing-quality: u0,
                fund-management-history: u0,
                compound-score: u0,
                total-deals: u0,
                successful-deals: u0,
                total-aum: u0,
                registration-height: stacks-block-height,
                last-updated: stacks-block-height,
                is-verified: false
            }
        )
        (var-set total-investors (+ (var-get total-investors) u1))
        (ok true)
    )
)

;; Update portfolio performance score
(define-public (update-portfolio-performance (score uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
            (new-compound (calculate-compound-score
                score
                (get deal-sourcing-quality investor-data)
                (get fund-management-history investor-data)
            ))
        )
        (asserts! (is-valid-score score) err-invalid-score)
        (map-set investors caller
            (merge investor-data {
                portfolio-performance: score,
                compound-score: new-compound,
                last-updated: stacks-block-height
            })
        )
        (unwrap-panic (update-benchmarks))
        (ok new-compound)
    )
)

;; Update deal sourcing quality score
(define-public (update-deal-sourcing (score uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
            (new-compound (calculate-compound-score
                (get portfolio-performance investor-data)
                score
                (get fund-management-history investor-data)
            ))
        )
        (asserts! (is-valid-score score) err-invalid-score)
        (map-set investors caller
            (merge investor-data {
                deal-sourcing-quality: score,
                compound-score: new-compound,
                last-updated: stacks-block-height
            })
        )
        (unwrap-panic (update-benchmarks))
        (ok new-compound)
    )
)

;; Update fund management history score
(define-public (update-fund-management (score uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
            (new-compound (calculate-compound-score
                (get portfolio-performance investor-data)
                (get deal-sourcing-quality investor-data)
                score
            ))
        )
        (asserts! (is-valid-score score) err-invalid-score)
        (map-set investors caller
            (merge investor-data {
                fund-management-history: score,
                compound-score: new-compound,
                last-updated: stacks-block-height
            })
        )
        (unwrap-panic (update-benchmarks))
        (ok new-compound)
    )
)

;; Record a new deal
(define-public (record-deal (deal-value uint) (success-rating uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
            (deal-id (var-get deal-nonce))
        )
        (asserts! (is-valid-score success-rating) err-invalid-score)
        (map-set deals deal-id
            {
                investor: caller,
                deal-value: deal-value,
                success-rating: success-rating,
                block-height: stacks-block-height
            }
        )
        (map-set investors caller
            (merge investor-data {
                total-deals: (+ (get total-deals investor-data) u1),
                successful-deals: (if (>= success-rating u70)
                    (+ (get successful-deals investor-data) u1)
                    (get successful-deals investor-data)
                ),
                last-updated: stacks-block-height
            })
        )
        (var-set deal-nonce (+ deal-id u1))
        (ok deal-id)
    )
)

;; Update fund record
(define-public (update-fund-record (fund-id uint) (current-value uint) (performance-score uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
        )
        (asserts! (is-valid-score performance-score) err-invalid-score)
        (let
            (
                (existing-fund (map-get? fund-records { investor: caller, fund-id: fund-id }))
            )
            (match existing-fund
                fund-data
                    (map-set fund-records { investor: caller, fund-id: fund-id }
                        (merge fund-data {
                            current-value: current-value,
                            performance-score: performance-score,
                            last-updated: stacks-block-height
                        })
                    )
                    (map-set fund-records { investor: caller, fund-id: fund-id }
                        {
                            initial-value: current-value,
                            current-value: current-value,
                            performance-score: performance-score,
                            duration-blocks: u0,
                            last-updated: stacks-block-height
                        }
                    )
            )
            (ok true)
        )
    )
)

;; Update AUM (Assets Under Management)
(define-public (update-aum (aum uint))
    (let
        (
            (caller tx-sender)
            (investor-data (unwrap! (map-get? investors caller) err-not-found))
        )
        (map-set investors caller
            (merge investor-data {
                total-aum: aum,
                last-updated: stacks-block-height
            })
        )
        (ok true)
    )
)

;; Verify investor (owner only)
(define-public (verify-investor (investor principal))
    (let
        (
            (investor-data (unwrap! (map-get? investors investor) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set investors investor
            (merge investor-data { is-verified: true })
        )
        (ok true)
    )
)

;; Update benchmark score
(define-public (update-benchmarks)
    (let
        (
            (total (var-get total-investors))
        )
        ;; Simplified benchmark calculation
        ;; In production, this would aggregate all investor scores
        (var-set benchmark-score u5000) ;; Placeholder average
        (ok true)
    )
)

;; read only functions

;; Get investor profile
(define-read-only (get-investor-profile (investor principal))
    (ok (map-get? investors investor))
)

;; Get investor compound score
(define-read-only (get-compound-score (investor principal))
    (ok (get compound-score (default-to
        {
            portfolio-performance: u0,
            deal-sourcing-quality: u0,
            fund-management-history: u0,
            compound-score: u0,
            total-deals: u0,
            successful-deals: u0,
            total-aum: u0,
            registration-height: u0,
            last-updated: u0,
            is-verified: false
        }
        (map-get? investors investor)
    )))
)

;; Get deal information
(define-read-only (get-deal (deal-id uint))
    (ok (map-get? deals deal-id))
)

;; Get fund record
(define-read-only (get-fund-record (investor principal) (fund-id uint))
    (ok (map-get? fund-records { investor: investor, fund-id: fund-id }))
)

;; Get benchmark score
(define-read-only (get-benchmark-score)
    (ok (var-get benchmark-score))
)

;; Get total investors
(define-read-only (get-total-investors)
    (ok (var-get total-investors))
)

;; Check if investor is verified
(define-read-only (is-investor-verified (investor principal))
    (ok (get is-verified (default-to
        {
            portfolio-performance: u0,
            deal-sourcing-quality: u0,
            fund-management-history: u0,
            compound-score: u0,
            total-deals: u0,
            successful-deals: u0,
            total-aum: u0,
            registration-height: u0,
            last-updated: u0,
            is-verified: false
        }
        (map-get? investors investor)
    )))
)

;; Get success rate percentage
(define-read-only (get-success-rate (investor principal))
    (let
        (
            (investor-data (unwrap! (map-get? investors investor) err-not-found))
            (total (get total-deals investor-data))
            (successful (get successful-deals investor-data))
        )
        (if (is-eq total u0)
            (ok u0)
            (ok (/ (* successful u100) total))
        )
    )
)
