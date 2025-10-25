;; Decentralized Equipment Rental Marketplace
;; A peer-to-peer platform for tokenized equipment rental agreements
;; Enables equipment owners to list assets for rent and users to lease equipment
;; with automated payment processing, availability tracking, and rental history

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-OWNER-ONLY-OPERATION (err u101))
(define-constant ERR-RESOURCE-NOT-FOUND (err u102))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u103))
(define-constant ERR-RENTAL-STILL-ACTIVE (err u104))
(define-constant ERR-RENTAL-PERIOD-ENDED (err u105))
(define-constant ERR-PAYMENT-AMOUNT-INSUFFICIENT (err u106))
(define-constant ERR-INVALID-TIME-DURATION (err u107))
(define-constant ERR-ASSET-NOT-AVAILABLE (err u108))
(define-constant ERR-SELF-RENTAL-PROHIBITED (err u109))
(define-constant ERR-INVALID-RATE-VALUE (err u110))
(define-constant ERR-INVALID-INPUT (err u111))

;; CONFIGURATION CONSTANTS
(define-constant contract-deployer tx-sender)
(define-constant blocks-per-day u144)
(define-constant minimum-rental-blocks u144)

;; STATE VARIABLES
(define-data-var next-rental-agreement-id uint u0)
(define-data-var next-equipment-asset-id uint u0)

;; DATA STORAGE STRUCTURES
;; Equipment Asset Registry
(define-map equipment-asset-registry
    { asset-identifier: uint }
    {
        asset-owner-address: principal,
        asset-title: (string-ascii 100),
        asset-specifications: (string-ascii 500),
        rental-rate-per-day: uint,
        currently-available: bool,
        registration-timestamp: uint
    }
)

;; Rental Agreement Records
(define-map rental-agreement-records
    { agreement-identifier: uint }
    {
        leased-equipment-id: uint,
        equipment-provider: principal,
        equipment-renter: principal,
        rental-commencement-block: uint,
        rental-termination-block: uint,
        agreed-daily-rental-rate: uint,
        total-payment-amount: uint,
        agreement-currently-active: bool,
        agreement-successfully-completed: bool
    }
)

;; Active Equipment Rental Mapping
(define-map active-equipment-rentals
    { asset-identifier: uint }
    { active-agreement-id: uint }
)

;; User Rental Transaction History
(define-map user-rental-transaction-log
    { participant-address: principal, agreement-identifier: uint }
    { transaction-recorded: bool }
)

;; PRIVATE UTILITY FUNCTIONS
(define-private (compute-total-rental-cost (daily-rate uint) (total-blocks uint))
    (let
        (
            (number-of-rental-days (/ total-blocks blocks-per-day))
        )
        (* daily-rate number-of-rental-days)
    )
)

(define-private (validate-rental-duration (duration uint))
    (>= duration minimum-rental-blocks)
)

(define-private (is-equipment-owner (asset-id uint) (caller principal))
    (match (map-get? equipment-asset-registry { asset-identifier: asset-id })
        equipment-data (is-eq (get asset-owner-address equipment-data) caller)
        false
    )
)

(define-private (is-rental-participant (agreement-id uint) (caller principal))
    (match (map-get? rental-agreement-records { agreement-identifier: agreement-id })
        rental-data (or 
            (is-eq (get equipment-provider rental-data) caller)
            (is-eq (get equipment-renter rental-data) caller)
        )
        false
    )
)

(define-private (validate-string-input (input (string-ascii 100)))
    (> (len input) u0)
)

(define-private (validate-long-string-input (input (string-ascii 500)))
    (> (len input) u0)
)

(define-private (validate-asset-id (asset-id uint))
    (and 
        (> asset-id u0)
        (<= asset-id (var-get next-equipment-asset-id))
    )
)

(define-private (validate-agreement-id (agreement-id uint))
    (and 
        (> agreement-id u0)
        (<= agreement-id (var-get next-rental-agreement-id))
    )
)

;; ASSET MANAGEMENT FUNCTIONS
(define-public (register-new-equipment-asset 
    (asset-name (string-ascii 100)) 
    (asset-details (string-ascii 500)) 
    (daily-rental-rate uint))
    (let
        (
            (new-asset-id (+ (var-get next-equipment-asset-id) u1))
        )
        ;; Validation checks
        (asserts! (validate-string-input asset-name) ERR-INVALID-INPUT)
        (asserts! (validate-long-string-input asset-details) ERR-INVALID-INPUT)
        (asserts! (> daily-rental-rate u0) ERR-INVALID-RATE-VALUE)
        
        ;; Register the equipment
        (map-set equipment-asset-registry
            { asset-identifier: new-asset-id }
            {
                asset-owner-address: tx-sender,
                asset-title: asset-name,
                asset-specifications: asset-details,
                rental-rate-per-day: daily-rental-rate,
                currently-available: true,
                registration-timestamp: stacks-block-height
            }
        )
        
        ;; Increment counter
        (var-set next-equipment-asset-id new-asset-id)
        (ok new-asset-id)
    )
)

(define-public (modify-equipment-availability-status (asset-id uint) (new-availability-status bool))
    (let
        (
            (existing-equipment-data (unwrap! 
                (map-get? equipment-asset-registry { asset-identifier: asset-id }) 
                ERR-RESOURCE-NOT-FOUND))
        )
        ;; Validation checks
        (asserts! (validate-asset-id asset-id) ERR-INVALID-INPUT)
        
        ;; Authorization check
        (asserts! (is-eq (get asset-owner-address existing-equipment-data) tx-sender) 
            ERR-UNAUTHORIZED-ACCESS)
        
        ;; Update availability
        (map-set equipment-asset-registry
            { asset-identifier: asset-id }
            (merge existing-equipment-data { currently-available: new-availability-status })
        )
        (ok true)
    )
)

(define-public (update-equipment-rental-rate (asset-id uint) (updated-daily-rate uint))
    (let
        (
            (existing-equipment-data (unwrap! 
                (map-get? equipment-asset-registry { asset-identifier: asset-id }) 
                ERR-RESOURCE-NOT-FOUND))
        )
        ;; Validation checks
        (asserts! (validate-asset-id asset-id) ERR-INVALID-INPUT)
        
        ;; Authorization and validation
        (asserts! (is-eq (get asset-owner-address existing-equipment-data) tx-sender) 
            ERR-UNAUTHORIZED-ACCESS)
        (asserts! (> updated-daily-rate u0) ERR-INVALID-RATE-VALUE)
        
        ;; Update rental rate
        (map-set equipment-asset-registry
            { asset-identifier: asset-id }
            (merge existing-equipment-data { rental-rate-per-day: updated-daily-rate })
        )
        (ok true)
    )
)

;; RENTAL AGREEMENT FUNCTIONS
(define-public (initiate-equipment-rental (asset-id uint) (rental-duration-in-blocks uint))
    (let
        (
            (equipment-details (unwrap! 
                (map-get? equipment-asset-registry { asset-identifier: asset-id }) 
                ERR-RESOURCE-NOT-FOUND))
            (new-agreement-id (+ (var-get next-rental-agreement-id) u1))
            (calculated-rental-cost (compute-total-rental-cost 
                (get rental-rate-per-day equipment-details) 
                rental-duration-in-blocks))
            (rental-end-block (+ stacks-block-height rental-duration-in-blocks))
        )
        ;; Validation checks
        (asserts! (validate-asset-id asset-id) ERR-INVALID-INPUT)
        (asserts! (get currently-available equipment-details) ERR-ASSET-NOT-AVAILABLE)
        (asserts! (validate-rental-duration rental-duration-in-blocks) ERR-INVALID-TIME-DURATION)
        (asserts! (not (is-eq tx-sender (get asset-owner-address equipment-details))) 
            ERR-SELF-RENTAL-PROHIBITED)
        
        ;; Process payment
        (try! (stx-transfer? 
            calculated-rental-cost 
            tx-sender 
            (get asset-owner-address equipment-details)))
        
        ;; Create rental agreement
        (map-set rental-agreement-records
            { agreement-identifier: new-agreement-id }
            {
                leased-equipment-id: asset-id,
                equipment-provider: (get asset-owner-address equipment-details),
                equipment-renter: tx-sender,
                rental-commencement-block: stacks-block-height,
                rental-termination-block: rental-end-block,
                agreed-daily-rental-rate: (get rental-rate-per-day equipment-details),
                total-payment-amount: calculated-rental-cost,
                agreement-currently-active: true,
                agreement-successfully-completed: false
            }
        )
        
        ;; Update equipment availability
        (map-set equipment-asset-registry
            { asset-identifier: asset-id }
            (merge equipment-details { currently-available: false })
        )
        
        ;; Track active rental
        (map-set active-equipment-rentals
            { asset-identifier: asset-id }
            { active-agreement-id: new-agreement-id }
        )
        
        ;; Log transaction history
        (map-set user-rental-transaction-log
            { participant-address: tx-sender, agreement-identifier: new-agreement-id }
            { transaction-recorded: true }
        )
        
        ;; Increment agreement counter
        (var-set next-rental-agreement-id new-agreement-id)
        (ok new-agreement-id)
    )
)

(define-public (finalize-rental-agreement (agreement-id uint))
    (let
        (
            (rental-details (unwrap! 
                (map-get? rental-agreement-records { agreement-identifier: agreement-id }) 
                ERR-RESOURCE-NOT-FOUND))
            (equipment-details (unwrap! 
                (map-get? equipment-asset-registry 
                    { asset-identifier: (get leased-equipment-id rental-details) }) 
                ERR-RESOURCE-NOT-FOUND))
        )
        ;; Validation checks
        (asserts! (validate-agreement-id agreement-id) ERR-INVALID-INPUT)
        
        ;; Authorization check
        (asserts! (is-rental-participant agreement-id tx-sender) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (get agreement-currently-active rental-details) ERR-RENTAL-PERIOD-ENDED)
        (asserts! (>= stacks-block-height (get rental-termination-block rental-details)) 
            ERR-RENTAL-STILL-ACTIVE)
        
        ;; Complete the rental
        (map-set rental-agreement-records
            { agreement-identifier: agreement-id }
            (merge rental-details 
                { 
                    agreement-currently-active: false, 
                    agreement-successfully-completed: true 
                })
        )
        
        ;; Restore equipment availability
        (map-set equipment-asset-registry
            { asset-identifier: (get leased-equipment-id rental-details) }
            (merge equipment-details { currently-available: true })
        )
        
        (ok true)
    )
)

(define-public (terminate-rental-prematurely (agreement-id uint))
    (let
        (
            (rental-details (unwrap! 
                (map-get? rental-agreement-records { agreement-identifier: agreement-id }) 
                ERR-RESOURCE-NOT-FOUND))
            (equipment-details (unwrap! 
                (map-get? equipment-asset-registry 
                    { asset-identifier: (get leased-equipment-id rental-details) }) 
                ERR-RESOURCE-NOT-FOUND))
        )
        ;; Validation checks
        (asserts! (validate-agreement-id agreement-id) ERR-INVALID-INPUT)
        
        ;; Only equipment provider can terminate early
        (asserts! (is-eq tx-sender (get equipment-provider rental-details)) 
            ERR-OWNER-ONLY-OPERATION)
        (asserts! (get agreement-currently-active rental-details) ERR-RENTAL-PERIOD-ENDED)
        
        ;; Mark rental as completed
        (map-set rental-agreement-records
            { agreement-identifier: agreement-id }
            (merge rental-details 
                { 
                    agreement-currently-active: false, 
                    agreement-successfully-completed: true 
                })
        )
        
        ;; Restore equipment availability
        (map-set equipment-asset-registry
            { asset-identifier: (get leased-equipment-id rental-details) }
            (merge equipment-details { currently-available: true })
        )
        
        (ok true)
    )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (fetch-equipment-details (asset-id uint))
    (ok (map-get? equipment-asset-registry { asset-identifier: asset-id }))
)

(define-read-only (fetch-rental-agreement-details (agreement-id uint))
    (ok (map-get? rental-agreement-records { agreement-identifier: agreement-id }))
)

(define-read-only (fetch-active-rental-for-equipment (asset-id uint))
    (ok (map-get? active-equipment-rentals { asset-identifier: asset-id }))
)

(define-read-only (calculate-rental-cost-preview (asset-id uint) (duration-in-blocks uint))
    (let
        (
            (equipment-details (unwrap! 
                (map-get? equipment-asset-registry { asset-identifier: asset-id }) 
                ERR-RESOURCE-NOT-FOUND))
        )
        (ok (compute-total-rental-cost 
            (get rental-rate-per-day equipment-details) 
            duration-in-blocks))
    )
)

(define-read-only (check-if-rental-is-active (agreement-id uint))
    (match (map-get? rental-agreement-records { agreement-identifier: agreement-id })
        rental-data (ok (and 
            (get agreement-currently-active rental-data) 
            (< stacks-block-height (get rental-termination-block rental-data))))
        ERR-RESOURCE-NOT-FOUND
    )
)

(define-read-only (get-total-registered-equipment-count)
    (ok (var-get next-equipment-asset-id))
)

(define-read-only (get-total-rental-agreements-count)
    (ok (var-get next-rental-agreement-id))
)

(define-read-only (verify-user-rental-history (user-address principal) (agreement-id uint))
    (ok (default-to false 
        (get transaction-recorded 
            (map-get? user-rental-transaction-log 
                { participant-address: user-address, agreement-identifier: agreement-id }))))
)

(define-read-only (check-equipment-availability (asset-id uint))
    (match (map-get? equipment-asset-registry { asset-identifier: asset-id })
        equipment-data (ok (get currently-available equipment-data))
        ERR-RESOURCE-NOT-FOUND
    )
)

(define-read-only (get-equipment-owner (asset-id uint))
    (match (map-get? equipment-asset-registry { asset-identifier: asset-id })
        equipment-data (ok (get asset-owner-address equipment-data))
        ERR-RESOURCE-NOT-FOUND
    )
)