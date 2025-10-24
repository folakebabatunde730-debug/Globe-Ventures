;; Globe Ventures - Travel and Experience Token Contract
;; Tokenized travel experiences with booking, reviews, and rewards

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-experience-inactive (err u104))
(define-constant err-fully-booked (err u105))
(define-constant err-already-reviewed (err u106))
(define-constant err-not-completed (err u107))

;; Data Variables
(define-data-var experience-counter uint u0)
(define-data-var booking-counter uint u0)
(define-data-var total-bookings uint u0)
(define-data-var reward-rate uint u5) ;; 5% cashback in tokens

;; Data Maps
(define-map experiences
    uint
    {
        provider: principal,
        title: (string-ascii 128),
        location: (string-ascii 128),
        category: (string-ascii 64),
        price: uint,
        max-capacity: uint,
        booked-slots: uint,
        created-at: uint,
        is-active: bool,
        average-rating: uint,
        review-count: uint
    }
)

(define-map experience-details
    uint
    {
        description: (string-utf8 512),
        duration: uint,
        included: (string-ascii 256),
        image-uri: (optional (string-ascii 256)),
        meeting-point: (string-ascii 128)
    }
)

(define-map bookings
    uint
    {
        experience-id: uint,
        traveler: principal,
        provider: principal,
        participants: uint,
        total-price: uint,
        booked-at: uint,
        travel-date: uint,
        status: (string-ascii 16),
        tokens-earned: uint
    }
)

(define-map reviews
    {experience-id: uint, reviewer: principal}
    {
        rating: uint,
        review-text: (optional (string-utf8 256)),
        reviewed-at: uint,
        booking-id: uint
    }
)

(define-map traveler-tokens
    principal
    uint
)

(define-map traveler-bookings
    principal
    (list 100 uint)
)

(define-map provider-experiences
    principal
    (list 50 uint)
)

(define-map provider-stats
    principal
    {
        total-experiences: uint,
        total-bookings: uint,
        total-revenue: uint,
        average-rating: uint
    }
)

;; Read-Only Functions
(define-read-only (get-experience (experience-id uint))
    (map-get? experiences experience-id)
)

(define-read-only (get-experience-details (experience-id uint))
    (map-get? experience-details experience-id)
)

(define-read-only (get-booking (booking-id uint))
    (map-get? bookings booking-id)
)

(define-read-only (get-review (experience-id uint) (reviewer principal))
    (map-get? reviews {experience-id: experience-id, reviewer: reviewer})
)

(define-read-only (get-traveler-tokens (traveler principal))
    (default-to u0 (map-get? traveler-tokens traveler))
)

(define-read-only (get-traveler-bookings (traveler principal))
    (default-to (list) (map-get? traveler-bookings traveler))
)

(define-read-only (get-provider-experiences (provider principal))
    (default-to (list) (map-get? provider-experiences provider))
)

(define-read-only (get-provider-stats (provider principal))
    (map-get? provider-stats provider)
)

(define-read-only (calculate-tokens (amount uint))
    (ok (/ (* amount (var-get reward-rate)) u100))
)

(define-read-only (check-availability (experience-id uint) (participants uint))
    (match (get-experience experience-id)
        exp (ok (<= (+ (get booked-slots exp) participants) (get max-capacity exp)))
        (err err-not-found)
    )
)

;; Private Functions
(define-private (add-to-traveler-bookings (traveler principal) (booking-id uint))
    (let ((current-list (default-to (list) (map-get? traveler-bookings traveler))))
        (map-set traveler-bookings traveler 
            (unwrap-panic (as-max-len? (append current-list booking-id) u100))
        )
    )
)

(define-private (add-to-provider-experiences (provider principal) (experience-id uint))
    (let ((current-list (default-to (list) (map-get? provider-experiences provider))))
        (map-set provider-experiences provider 
            (unwrap-panic (as-max-len? (append current-list experience-id) u50))
        )
    )
)

;; Public Functions
(define-public (create-experience
    (title (string-ascii 128))
    (location (string-ascii 128))
    (category (string-ascii 64))
    (price uint)
    (max-capacity uint)
    (description (string-utf8 512))
    (duration uint)
    (included (string-ascii 256))
    (image-uri (optional (string-ascii 256)))
    (meeting-point (string-ascii 128))
)
    (let ((experience-id (+ (var-get experience-counter) u1)))
        (asserts! (> price u0) err-invalid-amount)
        (asserts! (> max-capacity u0) err-invalid-amount)
        (asserts! (> (len title) u0) err-invalid-amount)
        
        (map-set experiences experience-id {
            provider: tx-sender,
            title: title,
            location: location,
            category: category,
            price: price,
            max-capacity: max-capacity,
            booked-slots: u0,
            created-at: stacks-block-height,
            is-active: true,
            average-rating: u0,
            review-count: u0
        })
        
        (map-set experience-details experience-id {
            description: description,
            duration: duration,
            included: included,
            image-uri: image-uri,
            meeting-point: meeting-point
        })
        
        (match (get-provider-stats tx-sender)
            stats (map-set provider-stats tx-sender
                (merge stats {
                    total-experiences: (+ (get total-experiences stats) u1)
                })
            )
            (map-set provider-stats tx-sender {
                total-experiences: u1,
                total-bookings: u0,
                total-revenue: u0,
                average-rating: u0
            })
        )
        
        (add-to-provider-experiences tx-sender experience-id)
        (var-set experience-counter experience-id)
        
        (ok experience-id)
    )
)

(define-public (book-experience 
    (experience-id uint) 
    (participants uint) 
    (travel-date uint)
)
    (let (
        (experience (unwrap! (get-experience experience-id) err-not-found))
        (booking-id (+ (var-get booking-counter) u1))
        (total-price (* (get price experience) participants))
        (tokens-earned (unwrap! (calculate-tokens total-price) err-invalid-amount))
    )
        (asserts! (get is-active experience) err-experience-inactive)
        (asserts! (> participants u0) err-invalid-amount)
        (asserts! (<= (+ (get booked-slots experience) participants) (get max-capacity experience)) err-fully-booked)
        
        (map-set bookings booking-id {
            experience-id: experience-id,
            traveler: tx-sender,
            provider: (get provider experience),
            participants: participants,
            total-price: total-price,
            booked-at: stacks-block-height,
            travel-date: travel-date,
            status: "confirmed",
            tokens-earned: tokens-earned
        })
        
        (map-set experiences experience-id
            (merge experience {
                booked-slots: (+ (get booked-slots experience) participants)
            })
        )
        
        (map-set traveler-tokens tx-sender
            (+ (get-traveler-tokens tx-sender) tokens-earned)
        )
        
        (let ((provider-data (unwrap! (get-provider-stats (get provider experience)) err-not-found)))
            (map-set provider-stats (get provider experience)
                (merge provider-data {
                    total-bookings: (+ (get total-bookings provider-data) u1),
                    total-revenue: (+ (get total-revenue provider-data) total-price)
                })
            )
        )
        
        (add-to-traveler-bookings tx-sender booking-id)
        (var-set booking-counter booking-id)
        (var-set total-bookings (+ (var-get total-bookings) u1))
        
        (ok {
            booking-id: booking-id,
            total-price: total-price,
            tokens-earned: tokens-earned
        })
    )
)

(define-public (complete-booking (booking-id uint))
    (let ((booking (unwrap! (get-booking booking-id) err-not-found)))
        (asserts! (is-eq tx-sender (get provider booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) "confirmed") err-not-completed)
        
        (map-set bookings booking-id
            (merge booking {status: "completed"})
        )
        
        (ok true)
    )
)

(define-public (submit-review 
    (experience-id uint) 
    (booking-id uint)
    (rating uint) 
    (review-text (optional (string-utf8 256)))
)
    (let (
        (experience (unwrap! (get-experience experience-id) err-not-found))
        (booking (unwrap! (get-booking booking-id) err-not-found))
    )
        (asserts! (is-eq tx-sender (get traveler booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) "completed") err-not-completed)
        (asserts! (is-eq (get experience-id booking) experience-id) err-unauthorized)
        (asserts! (is-none (get-review experience-id tx-sender)) err-already-reviewed)
        (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-amount)
        
        (map-set reviews {experience-id: experience-id, reviewer: tx-sender} {
            rating: rating,
            review-text: review-text,
            reviewed-at: stacks-block-height,
            booking-id: booking-id
        })
        
        (let (
            (new-review-count (+ (get review-count experience) u1))
            (new-total-rating (+ (* (get average-rating experience) (get review-count experience)) rating))
            (new-average (/ new-total-rating new-review-count))
        )
            (map-set experiences experience-id
                (merge experience {
                    average-rating: new-average,
                    review-count: new-review-count
                })
            )
            
            (let ((provider-data (unwrap! (get-provider-stats (get provider experience)) err-not-found)))
                (map-set provider-stats (get provider experience)
                    (merge provider-data {
                        average-rating: new-average
                    })
                )
            )
        )
        
        (ok true)
    )
)

(define-public (redeem-tokens (amount uint))
    (let ((balance (get-traveler-tokens tx-sender)))
        (asserts! (>= balance amount) err-invalid-amount)
        
        (map-set traveler-tokens tx-sender (- balance amount))
        
        (ok amount)
    )
)

(define-public (cancel-booking (booking-id uint))
    (let (
        (booking (unwrap! (get-booking booking-id) err-not-found))
        (experience (unwrap! (get-experience (get experience-id booking)) err-not-found))
    )
        (asserts! (is-eq tx-sender (get traveler booking)) err-unauthorized)
        (asserts! (is-eq (get status booking) "confirmed") err-not-completed)
        
        (map-set bookings booking-id
            (merge booking {status: "cancelled"})
        )
        
        (map-set experiences (get experience-id booking)
            (merge experience {
                booked-slots: (- (get booked-slots experience) (get participants booking))
            })
        )
        
        (ok true)
    )
)

(define-public (toggle-experience-status (experience-id uint))
    (let ((experience (unwrap! (get-experience experience-id) err-not-found)))
        (asserts! (is-eq tx-sender (get provider experience)) err-unauthorized)
        
        (map-set experiences experience-id
            (merge experience {is-active: (not (get is-active experience))})
        )
        
        (ok true)
    )
)

(define-public (update-reward-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u20) err-invalid-amount) ;; Max 20%
        (var-set reward-rate new-rate)
        (ok true)
    )
)