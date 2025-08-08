;; ========================================
;; FARMERS MARKET VENDOR COORDINATION SYSTEM
;; ========================================
;;
;; A comprehensive system for managing farmers market operations including:
;; - Vendor registration and booth assignments
;; - Sales tracking and reporting
;; - Customer feedback collection
;; - Market organizer oversight

;; ========================================
;; CONSTANTS & ERROR CODES
;; ========================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMS (err u103))
(define-constant ERR-BOOTH-OCCUPIED (err u104))
(define-constant ERR-INVALID-RATING (err u105))
(define-constant ERR-VENDOR-NOT-ACTIVE (err u106))

;; ========================================
;; DATA STRUCTURES
;; ========================================

;; Vendor information
(define-map vendors
    { vendor-id: uint }
    {
        owner: principal,
        name: (string-ascii 50),
        category: (string-ascii 30),
        contact-info: (string-ascii 100),
        registration-block: uint,
        is-active: bool,
        total-sales: uint,
        customer-rating: uint,  ;; Average rating * 100 (e.g., 450 = 4.5 stars)
        total-ratings: uint
    }
)

;; Booth assignments
(define-map booth-assignments
    { booth-number: uint }
    {
        vendor-id: uint,
        assignment-date: uint,
        weekly-fee: uint,
        is-occupied: bool
    }
)

;; Sales records
(define-map sales-records
    { vendor-id: uint, sale-id: uint }
    {
        amount: uint,
        sale-date: uint,
        item-description: (string-ascii 100)
    }
)

;; Customer feedback
(define-map customer-feedback
    { vendor-id: uint, feedback-id: uint }
    {
        customer: principal,
        rating: uint,  ;; 1-5 stars
        comment: (string-ascii 200),
        feedback-date: uint
    }
)

;; Market configuration
(define-map market-config
    { key: (string-ascii 20) }
    { value: uint }
)

;; ========================================
;; DATA VARS
;; ========================================

(define-data-var next-vendor-id uint u1)
(define-data-var next-sale-id uint u1)
(define-data-var next-feedback-id uint u1)
(define-data-var market-organizer principal CONTRACT-OWNER)
(define-data-var total-booths uint u20)  ;; Default 20 booths

;; ========================================
;; AUTHORIZATION HELPERS
;; ========================================

(define-private (is-market-organizer (caller principal))
    (is-eq caller (var-get market-organizer))
)

(define-private (is-vendor-owner (vendor-id uint) (caller principal))
    (match (map-get? vendors { vendor-id: vendor-id })
        vendor-data (is-eq (get owner vendor-data) caller)
        false
    )
)

;; ========================================
;; VENDOR MANAGEMENT
;; ========================================

;; Register a new vendor
(define-public (register-vendor
    (name (string-ascii 50))
    (category (string-ascii 30))
    (contact-info (string-ascii 100)))
    (let ((vendor-id (var-get next-vendor-id)))
        (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
        (asserts! (> (len category) u0) ERR-INVALID-PARAMS)
        (asserts! (is-none (map-get? vendors { vendor-id: vendor-id })) ERR-ALREADY-EXISTS)

        (map-set vendors
            { vendor-id: vendor-id }
            {
                owner: tx-sender,
                name: name,
                category: category,
                contact-info: contact-info,
                registration-block: stacks-block-height,
                is-active: true,
                total-sales: u0,
                customer-rating: u0,
                total-ratings: u0
            }
        )

        (var-set next-vendor-id (+ vendor-id u1))
        (ok vendor-id)
    )
)

;; Update vendor information (vendor only)
(define-public (update-vendor-info
    (vendor-id uint)
    (name (string-ascii 50))
    (category (string-ascii 30))
    (contact-info (string-ascii 100)))
    (begin
        (asserts! (is-vendor-owner vendor-id tx-sender) ERR-UNAUTHORIZED)
        (asserts! (> (len name) u0) ERR-INVALID-PARAMS)

        (match (map-get? vendors { vendor-id: vendor-id })
            vendor-data
            (begin
                (map-set vendors
                    { vendor-id: vendor-id }
                    (merge vendor-data {
                        name: name,
                        category: category,
                        contact-info: contact-info
                    })
                )
                (ok true)
            )
            ERR-NOT-FOUND
        )
    )
)

;; Deactivate vendor (organizer only)
(define-public (deactivate-vendor (vendor-id uint))
    (begin
        (asserts! (is-market-organizer tx-sender) ERR-UNAUTHORIZED)

        (match (map-get? vendors { vendor-id: vendor-id })
            vendor-data
            (begin
                (map-set vendors
                    { vendor-id: vendor-id }
                    (merge vendor-data { is-active: false })
                )
                (ok true)
            )
            ERR-NOT-FOUND
        )
    )
)

;; ========================================
;; BOOTH MANAGEMENT
;; ========================================

;; Assign booth to vendor (organizer only)
(define-public (assign-booth (vendor-id uint) (booth-number uint) (weekly-fee uint))
    (begin
        (asserts! (is-market-organizer tx-sender) ERR-UNAUTHORIZED)
        (asserts! (<= booth-number (var-get total-booths)) ERR-INVALID-PARAMS)
        (asserts! (> weekly-fee u0) ERR-INVALID-PARAMS)

        ;; Check if vendor exists and is active
        (match (map-get? vendors { vendor-id: vendor-id })
            vendor-data
            (asserts! (get is-active vendor-data) ERR-VENDOR-NOT-ACTIVE)
            (asserts! false ERR-NOT-FOUND)
        )

        ;; Check if booth is available
        (match (map-get? booth-assignments { booth-number: booth-number })
            booth-data
            (asserts! (not (get is-occupied booth-data)) ERR-BOOTH-OCCUPIED)
            true  ;; Booth doesn't exist, so it's available
        )

        (map-set booth-assignments
            { booth-number: booth-number }
            {
                vendor-id: vendor-id,
                assignment-date: stacks-block-height,
                weekly-fee: weekly-fee,
                is-occupied: true
            }
        )
        (ok true)
    )
)

;; Release booth (organizer only)
(define-public (release-booth (booth-number uint))
    (begin
        (asserts! (is-market-organizer tx-sender) ERR-UNAUTHORIZED)

        (match (map-get? booth-assignments { booth-number: booth-number })
            booth-data
            (begin
                (map-set booth-assignments
                    { booth-number: booth-number }
                    (merge booth-data { is-occupied: false })
                )
                (ok true)
            )
            ERR-NOT-FOUND
        )
    )
)

;; ========================================
;; SALES TRACKING
;; ========================================

;; Record a sale (vendor only)
(define-public (record-sale
    (vendor-id uint)
    (amount uint)
    (item-description (string-ascii 100)))
    (let ((sale-id (var-get next-sale-id)))
        (asserts! (is-vendor-owner vendor-id tx-sender) ERR-UNAUTHORIZED)
        (asserts! (> amount u0) ERR-INVALID-PARAMS)
        (asserts! (> (len item-description) u0) ERR-INVALID-PARAMS)

        ;; Check if vendor is active
        (match (map-get? vendors { vendor-id: vendor-id })
            vendor-data
            (begin
                (asserts! (get is-active vendor-data) ERR-VENDOR-NOT-ACTIVE)

                ;; Record the sale
                (map-set sales-records
                    { vendor-id: vendor-id, sale-id: sale-id }
                    {
                        amount: amount,
                        sale-date: stacks-block-height,
                        item-description: item-description
                    }
                )

                ;; Update vendor's total sales
                (map-set vendors
                    { vendor-id: vendor-id }
                    (merge vendor-data {
                        total-sales: (+ (get total-sales vendor-data) amount)
                    })
                )

                (var-set next-sale-id (+ sale-id u1))
                (ok sale-id)
            )
            ERR-NOT-FOUND
        )
    )
)

;; ========================================
;; CUSTOMER FEEDBACK
;; ========================================

;; Submit customer feedback
(define-public (submit-feedback
    (vendor-id uint)
    (rating uint)
    (comment (string-ascii 200)))
    (let ((feedback-id (var-get next-feedback-id)))
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
        (asserts! (> (len comment) u0) ERR-INVALID-PARAMS)

        ;; Check if vendor exists and is active
        (match (map-get? vendors { vendor-id: vendor-id })
            vendor-data
            (begin
                (asserts! (get is-active vendor-data) ERR-VENDOR-NOT-ACTIVE)

                ;; Record feedback
                (map-set customer-feedback
                    { vendor-id: vendor-id, feedback-id: feedback-id }
                    {
                        customer: tx-sender,
                        rating: rating,
                        comment: comment,
                        feedback-date: stacks-block-height
                    }
                )

                ;; Update vendor's average rating
                (let (
                    (current-total-ratings (get total-ratings vendor-data))
                    (current-rating-sum (* (get customer-rating vendor-data) current-total-ratings))
                    (new-total-ratings (+ current-total-ratings u1))
                    (new-rating-sum (+ current-rating-sum (* rating u100)))  ;; Scale rating by 100
                    (new-average-rating (/ new-rating-sum new-total-ratings))
                )
                    (map-set vendors
                        { vendor-id: vendor-id }
                        (merge vendor-data {
                            customer-rating: new-average-rating,
                            total-ratings: new-total-ratings
                        })
                    )
                )

                (var-set next-feedback-id (+ feedback-id u1))
                (ok feedback-id)
            )
            ERR-NOT-FOUND
        )
    )
)

;; ========================================
;; MARKET CONFIGURATION
;; ========================================

;; Set market organizer (current organizer only)
(define-public (set-market-organizer (new-organizer principal))
    (begin
        (asserts! (is-market-organizer tx-sender) ERR-UNAUTHORIZED)
        (var-set market-organizer new-organizer)
        (ok true)
    )
)

;; Set total number of booths (organizer only)
(define-public (set-total-booths (new-total uint))
    (begin
        (asserts! (is-market-organizer tx-sender) ERR-UNAUTHORIZED)
        (asserts! (> new-total u0) ERR-INVALID-PARAMS)
        (var-set total-booths new-total)
        (ok true)
    )
)

;; ========================================
;; READ-ONLY FUNCTIONS
;; ========================================

;; Get vendor information
(define-read-only (get-vendor (vendor-id uint))
    (map-get? vendors { vendor-id: vendor-id })
)

;; Get booth assignment
(define-read-only (get-booth-assignment (booth-number uint))
    (map-get? booth-assignments { booth-number: booth-number })
)

;; Get sale record
(define-read-only (get-sale-record (vendor-id uint) (sale-id uint))
    (map-get? sales-records { vendor-id: vendor-id, sale-id: sale-id })
)

;; Get customer feedback
(define-read-only (get-customer-feedback (vendor-id uint) (feedback-id uint))
    (map-get? customer-feedback { vendor-id: vendor-id, feedback-id: feedback-id })
)

;; Get market organizer
(define-read-only (get-market-organizer)
    (var-get market-organizer)
)

;; Get total booths
(define-read-only (get-total-booths)
    (var-get total-booths)
)

;; Get next vendor ID
(define-read-only (get-next-vendor-id)
    (var-get next-vendor-id)
)

;; Check if booth is available
(define-read-only (is-booth-available (booth-number uint))
    (match (map-get? booth-assignments { booth-number: booth-number })
        booth-data (not (get is-occupied booth-data))
        true  ;; Booth doesn't exist, so it's available
    )
)

;; Get vendor's total sales
(define-read-only (get-vendor-sales (vendor-id uint))
    (match (map-get? vendors { vendor-id: vendor-id })
        vendor-data (some (get total-sales vendor-data))
        none
    )
)

;; Get vendor's average rating (returns rating * 100)
(define-read-only (get-vendor-rating (vendor-id uint))
    (match (map-get? vendors { vendor-id: vendor-id })
        vendor-data (some (get customer-rating vendor-data))
        none
    )
)
