;; Recycled Material Trader Contract
;; Facilitates decentralized trading of recycled materials between recycling operators and manufacturers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-price (err u103))
(define-constant err-invalid-quantity (err u104))
(define-constant err-already-verified (err u105))
(define-constant err-insufficient-verifications (err u106))
(define-constant err-already-purchased (err u107))
(define-constant err-not-purchased (err u108))
(define-constant err-already-delivered (err u109))
(define-constant err-payment-failed (err u110))

;; Data Variables
(define-data-var material-id-nonce uint u0)
(define-data-var verification-threshold uint u2)

;; Material status enumeration
(define-constant status-listed u1)
(define-constant status-verified u2)
(define-constant status-purchased u3)
(define-constant status-delivered u4)
(define-constant status-completed u5)

;; Data Maps
(define-map materials
    { material-id: uint }
    {
        seller: principal,
        material-type: (string-ascii 50),
        quantity: uint,
        unit: (string-ascii 20),
        price-per-unit: uint,
        quality-grade: (string-ascii 20),
        location: (string-ascii 100),
        status: uint,
        verification-count: uint,
        buyer: (optional principal),
        listed-at: uint,
        carbon-offset: uint
    }
)

(define-map quality-verifications
    { material-id: uint, verifier: principal }
    {
        verified: bool,
        verification-date: uint,
        quality-score: uint,
        comments: (string-ascii 200)
    }
)

(define-map transactions
    { material-id: uint }
    {
        buyer: principal,
        seller: principal,
        purchase-price: uint,
        purchase-date: uint,
        delivery-confirmed: bool,
        payment-released: bool
    }
)

(define-map seller-reputation
    { seller: principal }
    {
        total-sales: uint,
        successful-deliveries: uint,
        total-carbon-offset: uint,
        rating: uint
    }
)

(define-map buyer-reputation
    { buyer: principal }
    {
        total-purchases: uint,
        successful-transactions: uint
    }
)

;; Private Functions
(define-private (calculate-total-price (price-per-unit uint) (quantity uint))
    (* price-per-unit quantity)
)

;; Read-only Functions
(define-read-only (get-material (material-id uint))
    (map-get? materials { material-id: material-id })
)

(define-read-only (get-verification (material-id uint) (verifier principal))
    (map-get? quality-verifications { material-id: material-id, verifier: verifier })
)

(define-read-only (get-transaction (material-id uint))
    (map-get? transactions { material-id: material-id })
)

(define-read-only (get-seller-reputation (seller principal))
    (default-to
        { total-sales: u0, successful-deliveries: u0, total-carbon-offset: u0, rating: u0 }
        (map-get? seller-reputation { seller: seller })
    )
)

(define-read-only (get-buyer-reputation (buyer principal))
    (default-to
        { total-purchases: u0, successful-transactions: u0 }
        (map-get? buyer-reputation { buyer: buyer })
    )
)

(define-read-only (get-material-id-nonce)
    (var-get material-id-nonce)
)

;; Public Functions

;; List a new recycled material for sale
(define-public (list-material
    (material-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20))
    (price-per-unit uint)
    (quality-grade (string-ascii 20))
    (location (string-ascii 100))
    (carbon-offset uint)
)
    (let
        (
            (new-material-id (+ (var-get material-id-nonce) u1))
        )
        (asserts! (> quantity u0) err-invalid-quantity)
        (asserts! (> price-per-unit u0) err-invalid-price)
        
        (map-set materials
            { material-id: new-material-id }
            {
                seller: tx-sender,
                material-type: material-type,
                quantity: quantity,
                unit: unit,
                price-per-unit: price-per-unit,
                quality-grade: quality-grade,
                location: location,
                status: status-listed,
                verification-count: u0,
                buyer: none,
                listed-at: stacks-block-height,
                carbon-offset: carbon-offset
            }
        )
        
        (var-set material-id-nonce new-material-id)
        (ok new-material-id)
    )
)

;; Submit quality verification for a material
(define-public (verify-quality
    (material-id uint)
    (quality-score uint)
    (comments (string-ascii 200))
)
    (let
        (
            (material (unwrap! (get-material material-id) err-not-found))
            (existing-verification (get-verification material-id tx-sender))
        )
        (asserts! (is-none existing-verification) err-already-verified)
        (asserts! (<= quality-score u100) (err u111))
        
        (map-set quality-verifications
            { material-id: material-id, verifier: tx-sender }
            {
                verified: true,
                verification-date: stacks-block-height,
                quality-score: quality-score,
                comments: comments
            }
        )
        
        (let
            (
                (new-verification-count (+ (get verification-count material) u1))
            )
            (map-set materials
                { material-id: material-id }
                (merge material { 
                    verification-count: new-verification-count,
                    status: (if (>= new-verification-count (var-get verification-threshold)) 
                            status-verified 
                            (get status material))
                })
            )
        )
        
        (ok true)
    )
)

;; Purchase a material (initiates escrow)
(define-public (purchase-material (material-id uint))
    (let
        (
            (material (unwrap! (get-material material-id) err-not-found))
            (total-price (calculate-total-price (get price-per-unit material) (get quantity material)))
        )
        (asserts! (is-eq (get status material) status-verified) err-insufficient-verifications)
        (asserts! (is-none (get buyer material)) err-already-purchased)
        
        ;; Transfer payment to contract (escrow)
        (try! (stx-transfer? total-price tx-sender (as-contract tx-sender)))
        
        (map-set materials
            { material-id: material-id }
            (merge material { 
                buyer: (some tx-sender),
                status: status-purchased
            })
        )
        
        (map-set transactions
            { material-id: material-id }
            {
                buyer: tx-sender,
                seller: (get seller material),
                purchase-price: total-price,
                purchase-date: stacks-block-height,
                delivery-confirmed: false,
                payment-released: false
            }
        )
        
        ;; Update buyer reputation
        (let
            (
                (buyer-rep (get-buyer-reputation tx-sender))
            )
            (map-set buyer-reputation
                { buyer: tx-sender }
                {
                    total-purchases: (+ (get total-purchases buyer-rep) u1),
                    successful-transactions: (get successful-transactions buyer-rep)
                }
            )
        )
        
        (ok true)
    )
)

;; Confirm delivery of material (buyer confirms)
(define-public (confirm-delivery (material-id uint))
    (let
        (
            (material (unwrap! (get-material material-id) err-not-found))
            (transaction (unwrap! (get-transaction material-id) err-not-purchased))
        )
        (asserts! (is-eq (some tx-sender) (get buyer material)) err-unauthorized)
        (asserts! (is-eq (get status material) status-purchased) err-not-purchased)
        (asserts! (not (get delivery-confirmed transaction)) err-already-delivered)
        
        (map-set transactions
            { material-id: material-id }
            (merge transaction { delivery-confirmed: true })
        )
        
        (map-set materials
            { material-id: material-id }
            (merge material { status: status-delivered })
        )
        
        (ok true)
    )
)

;; Release payment to seller after delivery confirmation
(define-public (release-payment (material-id uint))
    (let
        (
            (material (unwrap! (get-material material-id) err-not-found))
            (transaction (unwrap! (get-transaction material-id) err-not-purchased))
        )
        (asserts! (get delivery-confirmed transaction) (err u112))
        (asserts! (not (get payment-released transaction)) (err u113))
        
        ;; Transfer payment from escrow to seller
        (try! (as-contract (stx-transfer? (get purchase-price transaction) tx-sender (get seller material))))
        
        (map-set transactions
            { material-id: material-id }
            (merge transaction { payment-released: true })
        )
        
        (map-set materials
            { material-id: material-id }
            (merge material { status: status-completed })
        )
        
        ;; Update seller reputation
        (let
            (
                (seller-rep (get-seller-reputation (get seller material)))
            )
            (map-set seller-reputation
                { seller: (get seller material) }
                {
                    total-sales: (+ (get total-sales seller-rep) u1),
                    successful-deliveries: (+ (get successful-deliveries seller-rep) u1),
                    total-carbon-offset: (+ (get total-carbon-offset seller-rep) (get carbon-offset material)),
                    rating: u100
                }
            )
        )
        
        ;; Update buyer reputation
        (let
            (
                (buyer-rep (get-buyer-reputation (get buyer transaction)))
            )
            (map-set buyer-reputation
                { buyer: (get buyer transaction) }
                {
                    total-purchases: (get total-purchases buyer-rep),
                    successful-transactions: (+ (get successful-transactions buyer-rep) u1)
                }
            )
        )
        
        (ok true)
    )
)

;; Update verification threshold (owner only)
(define-public (set-verification-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set verification-threshold new-threshold)
        (ok true)
    )
)

;; title: recycled-material-trader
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

