;; Construction Materials Marketplace - Materials Exchange Manager
;; B2B platform for construction companies to buy, sell, and exchange surplus materials

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-already-sold (err u108))
(define-constant err-insufficient-quantity (err u109))

;; Data Variables
(define-data-var listing-nonce uint u0)
(define-data-var transaction-nonce uint u0)

;; Data Maps

;; Material listings
(define-map listings
  { listing-id: uint }
  {
    seller: principal,
    material-name: (string-utf8 200),
    category: (string-utf8 100),
    quantity: uint,
    unit: (string-ascii 20),
    price-per-unit: uint,
    quality-grade: (string-ascii 10),
    location: (string-utf8 200),
    description: (string-utf8 1000),
    images-hash: (optional (string-ascii 64)),
    available-quantity: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Transactions
(define-map transactions
  { transaction-id: uint }
  {
    listing-id: uint,
    buyer: principal,
    seller: principal,
    quantity: uint,
    total-price: uint,
    status: (string-ascii 20),
    payment-completed: bool,
    quality-verified: bool,
    delivery-status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Quality verifications
(define-map quality-verifications
  { listing-id: uint }
  {
    verified-by: principal,
    verified-at: uint,
    grade: (string-ascii 10),
    notes: (string-utf8 500)
  }
)

;; Company profiles
(define-map companies
  { company: principal }
  {
    name: (string-utf8 200),
    business-type: (string-utf8 100),
    verified: bool,
    rating: uint,
    total-ratings: uint,
    registered-at: uint
  }
)

;; Seller listings mapping
(define-map seller-listings
  { seller: principal, listing-id: uint }
  { exists: bool }
)

;; Read-only functions

(define-read-only (get-listing (listing-id uint))
  (map-get? listings { listing-id: listing-id })
)

(define-read-only (get-transaction (transaction-id uint))
  (map-get? transactions { transaction-id: transaction-id })
)

(define-read-only (get-company (company principal))
  (map-get? companies { company: company })
)

(define-read-only (get-quality-verification (listing-id uint))
  (map-get? quality-verifications { listing-id: listing-id })
)

(define-read-only (calculate-total-price (listing-id uint) (quantity uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
    )
    (ok (* quantity (get price-per-unit listing-data)))
  )
)

;; Public functions

;; Register company
(define-public (register-company
  (name (string-utf8 200))
  (business-type (string-utf8 100))
)
  (ok (map-set companies
    { company: tx-sender }
    {
      name: name,
      business-type: business-type,
      verified: false,
      rating: u0,
      total-ratings: u0,
      registered-at: block-height
    }
  ))
)

;; Create material listing
(define-public (create-listing
  (material-name (string-utf8 200))
  (category (string-utf8 100))
  (quantity uint)
  (unit (string-ascii 20))
  (price-per-unit uint)
  (quality-grade (string-ascii 10))
  (location (string-utf8 200))
  (description (string-utf8 1000))
  (images-hash (optional (string-ascii 64)))
)
  (let
    (
      (company-data (unwrap! (map-get? companies { company: tx-sender }) err-not-found))
      (listing-id (var-get listing-nonce))
    )
    (asserts! (> quantity u0) err-invalid-input)
    (asserts! (> price-per-unit u0) err-invalid-input)
    
    (map-set listings
      { listing-id: listing-id }
      {
        seller: tx-sender,
        material-name: material-name,
        category: category,
        quantity: quantity,
        unit: unit,
        price-per-unit: price-per-unit,
        quality-grade: quality-grade,
        location: location,
        description: description,
        images-hash: images-hash,
        available-quantity: quantity,
        is-active: true,
        created-at: block-height
      }
    )
    
    (map-set seller-listings
      { seller: tx-sender, listing-id: listing-id }
      { exists: true }
    )
    
    (var-set listing-nonce (+ listing-id u1))
    (ok listing-id)
  )
)

;; Purchase materials
(define-public (purchase-materials (listing-id uint) (quantity uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
      (buyer-data (unwrap! (map-get? companies { company: tx-sender }) err-not-found))
      (transaction-id (var-get transaction-nonce))
      (total-price (* quantity (get price-per-unit listing-data)))
    )
    (asserts! (get is-active listing-data) err-already-sold)
    (asserts! (<= quantity (get available-quantity listing-data)) err-insufficient-quantity)
    (asserts! (> quantity u0) err-invalid-input)
    (asserts! (not (is-eq tx-sender (get seller listing-data))) err-invalid-input)
    
    ;; Update listing availability
    (map-set listings
      { listing-id: listing-id }
      (merge listing-data {
        available-quantity: (- (get available-quantity listing-data) quantity),
        is-active: (> (- (get available-quantity listing-data) quantity) u0)
      })
    )
    
    ;; Create transaction
    (map-set transactions
      { transaction-id: transaction-id }
      {
        listing-id: listing-id,
        buyer: tx-sender,
        seller: (get seller listing-data),
        quantity: quantity,
        total-price: total-price,
        status: "pending",
        payment-completed: false,
        quality-verified: false,
        delivery-status: "pending",
        created-at: block-height,
        completed-at: none
      }
    )
    
    (var-set transaction-nonce (+ transaction-id u1))
    (ok transaction-id)
  )
)

;; Confirm payment
(define-public (confirm-payment (transaction-id uint))
  (let
    (
      (transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get buyer transaction-data)) err-unauthorized)
    (asserts! (not (get payment-completed transaction-data)) err-invalid-input)
    
    (ok (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction-data {
        payment-completed: true,
        status: "paid"
      })
    ))
  )
)

;; Verify quality
(define-public (verify-quality
  (listing-id uint)
  (grade (string-ascii 10))
  (notes (string-utf8 500))
)
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
    )
    (ok (map-set quality-verifications
      { listing-id: listing-id }
      {
        verified-by: tx-sender,
        verified-at: block-height,
        grade: grade,
        notes: notes
      }
    ))
  )
)

;; Update delivery status
(define-public (update-delivery-status
  (transaction-id uint)
  (delivery-status (string-ascii 20))
)
  (let
    (
      (transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller transaction-data)) err-unauthorized)
    
    (ok (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction-data { delivery-status: delivery-status })
    ))
  )
)

;; Complete transaction
(define-public (complete-transaction (transaction-id uint))
  (let
    (
      (transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get buyer transaction-data)) err-unauthorized)
    (asserts! (get payment-completed transaction-data) err-invalid-input)
    
    (ok (map-set transactions
      { transaction-id: transaction-id }
      (merge transaction-data {
        status: "completed",
        completed-at: (some block-height)
      })
    ))
  )
)

;; Rate seller
(define-public (rate-seller (transaction-id uint) (rating uint))
  (let
    (
      (transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) err-not-found))
      (seller-data (unwrap! (map-get? companies { company: (get seller transaction-data) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get buyer transaction-data)) err-unauthorized)
    (asserts! (is-eq (get status transaction-data) "completed") err-invalid-input)
    (asserts! (<= rating u5) err-invalid-input)
    
    (ok (map-set companies
      { company: (get seller transaction-data) }
      (merge seller-data {
        rating: (+ (get rating seller-data) rating),
        total-ratings: (+ (get total-ratings seller-data) u1)
      })
    ))
  )
)

;; Update listing
(define-public (update-listing-price (listing-id uint) (new-price uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing-data)) err-unauthorized)
    (asserts! (> new-price u0) err-invalid-input)
    
    (ok (map-set listings
      { listing-id: listing-id }
      (merge listing-data { price-per-unit: new-price })
    ))
  )
)

;; Deactivate listing
(define-public (deactivate-listing (listing-id uint))
  (let
    (
      (listing-data (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing-data)) err-unauthorized)
    
    (ok (map-set listings
      { listing-id: listing-id }
      (merge listing-data { is-active: false })
    ))
  )
)


;; title: materials-exchange-manager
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

