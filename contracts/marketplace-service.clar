;; Simple Marketplace Contract
;; A decentralized marketplace for digital goods with listings, payments, and ratings

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-LISTING-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-LISTING-NOT-ACTIVE (err u103))
(define-constant ERR-CANNOT-BUY-OWN-LISTING (err u104))
(define-constant ERR-INVALID-PRICE (err u105))
(define-constant ERR-INVALID-RATING (err u106))
(define-constant ERR-ALREADY-RATED (err u107))
(define-constant ERR-NOT-BUYER (err u108))

;; Data Variables
(define-data-var next-listing-id uint u1)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map listings
  { listing-id: uint }
  {
    seller: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    price: uint,
    is-active: bool,
    created-at: uint,
    digital-asset-url: (string-ascii 200)
  }
)

(define-map purchases
  { listing-id: uint, buyer: principal }
  {
    purchase-price: uint,
    purchased-at: uint,
    is-delivered: bool
  }
)

(define-map seller-ratings
  { seller: principal }
  {
    total-rating: uint,
    rating-count: uint,
    total-sales: uint
  }
)

(define-map purchase-ratings
  { listing-id: uint, buyer: principal }
  {
    rating: uint,
    comment: (string-ascii 200),
    rated-at: uint
  }
)

;; Read-only functions
(define-read-only (get-listing (listing-id uint))
  (map-get? listings { listing-id: listing-id })
)

(define-read-only (get-purchase (listing-id uint) (buyer principal))
  (map-get? purchases { listing-id: listing-id, buyer: buyer })
)

(define-read-only (get-seller-rating (seller principal))
  (default-to
    { total-rating: u0, rating-count: u0, total-sales: u0 }
    (map-get? seller-ratings { seller: seller })
  )
)

(define-read-only (get-seller-average-rating (seller principal))
  (let ((rating-data (get-seller-rating seller)))
    (if (> (get rating-count rating-data) u0)
      (some (/ (get total-rating rating-data) (get rating-count rating-data)))
      none
    )
  )
)

(define-read-only (get-purchase-rating (listing-id uint) (buyer principal))
  (map-get? purchase-ratings { listing-id: listing-id, buyer: buyer })
)

(define-read-only (get-next-listing-id)
  (var-get next-listing-id)
)

(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

(define-read-only (calculate-platform-fee (price uint))
  (/ (* price (var-get platform-fee-percentage)) u10000)
)

(define-read-only (calculate-seller-amount (price uint))
  (- price (calculate-platform-fee price))
)

;; Public functions
(define-public (create-listing
  (title (string-ascii 100))
  (description (string-ascii 500))
  (price uint)
  (digital-asset-url (string-ascii 200))
)
  (let ((listing-id (var-get next-listing-id)))
    (asserts! (> price u0) ERR-INVALID-PRICE)
    (map-set listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        title: title,
        description: description,
        price: price,
        is-active: true,
        created-at: stacks-block-height,
        digital-asset-url: digital-asset-url
      }
    )
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

(define-public (update-listing
  (listing-id uint)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (price uint)
  (digital-asset-url (string-ascii 200))
)
  (let ((listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active listing) ERR-LISTING-NOT-ACTIVE)
    (asserts! (> price u0) ERR-INVALID-PRICE)
    (map-set listings
      { listing-id: listing-id }
      (merge listing {
        title: title,
        description: description,
        price: price,
        digital-asset-url: digital-asset-url
      })
    )
    (ok true)
  )
)

(define-public (deactivate-listing (listing-id uint))
  (let ((listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-AUTHORIZED)
    (map-set listings
      { listing-id: listing-id }
      (merge listing { is-active: false })
    )
    (ok true)
  )
)

(define-public (purchase-listing (listing-id uint))
  (let (
    (listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND))
    (price (get price listing))
    (seller (get seller listing))
    (platform-fee (calculate-platform-fee price))
    (seller-amount (calculate-seller-amount price))
  )
    (asserts! (get is-active listing) ERR-LISTING-NOT-ACTIVE)
    (asserts! (not (is-eq tx-sender seller)) ERR-CANNOT-BUY-OWN-LISTING)

    ;; Transfer payment to seller
    (try! (stx-transfer? seller-amount tx-sender seller))

    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))

    ;; Record purchase
    (map-set purchases
      { listing-id: listing-id, buyer: tx-sender }
      {
        purchase-price: price,
        purchased-at: stacks-block-height,
        is-delivered: false
      }
    )

    ;; Update seller statistics
    (let ((current-rating (get-seller-rating seller)))
      (map-set seller-ratings
        { seller: seller }
        (merge current-rating {
          total-sales: (+ (get total-sales current-rating) u1)
        })
      )
    )

    ;; Deactivate listing after purchase
    (map-set listings
      { listing-id: listing-id }
      (merge listing { is-active: false })
    )

    (ok true)
  )
)

(define-public (mark-delivered (listing-id uint) (buyer principal))
  (let (
    (listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND))
    (purchase (unwrap! (get-purchase listing-id buyer) ERR-LISTING-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get seller listing)) ERR-NOT-AUTHORIZED)
    (map-set purchases
      { listing-id: listing-id, buyer: buyer }
      (merge purchase { is-delivered: true })
    )
    (ok true)
  )
)

(define-public (rate-seller
  (listing-id uint)
  (rating uint)
  (comment (string-ascii 200))
)
  (let (
    (listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND))
    (purchase (unwrap! (get-purchase listing-id tx-sender) ERR-NOT-BUYER))
    (seller (get seller listing))
  )
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-RATING)
    (asserts! (is-none (get-purchase-rating listing-id tx-sender)) ERR-ALREADY-RATED)
    (asserts! (get is-delivered purchase) ERR-NOT-AUTHORIZED)

    ;; Record the rating
    (map-set purchase-ratings
      { listing-id: listing-id, buyer: tx-sender }
      {
        rating: rating,
        comment: comment,
        rated-at: stacks-block-height
      }
    )

    ;; Update seller's overall rating
    (let ((current-rating (get-seller-rating seller)))
      (map-set seller-ratings
        { seller: seller }
        {
          total-rating: (+ (get total-rating current-rating) rating),
          rating-count: (+ (get rating-count current-rating) u1),
          total-sales: (get total-sales current-rating)
        }
      )
    )

    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee (new-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-percentage u1000) ERR-INVALID-PRICE) ;; Max 10%
    (var-set platform-fee-percentage new-fee-percentage)
    (ok true)
  )
)

;; Emergency functions
(define-public (emergency-deactivate-listing (listing-id uint))
  (let ((listing (unwrap! (get-listing listing-id) ERR-LISTING-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set listings
      { listing-id: listing-id }
      (merge listing { is-active: false })
    )
    (ok true)
  )
)
