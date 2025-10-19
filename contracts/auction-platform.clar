(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u101))
(define-constant ERR_PROPERTY_NOT_FOUND (err u102))
(define-constant ERR_AUCTION_NOT_ACTIVE (err u103))
(define-constant ERR_INVALID_BID (err u104))
(define-constant ERR_BIDDER_EXISTS (err u105))

(define-data-var next-property-id uint u1)
(define-data-var next-bid-id uint u1)

(define-map auction-properties
  { property-id: uint }
  {
    auctioneer: principal,
    address: (string-ascii 200),
    description: (string-ascii 300),
    starting-bid: uint,
    current-bid: uint,
    auction-end: uint,
    status: (string-ascii 20)
  }
)

(define-map registered-bidders
  { property-id: uint, bidder: principal }
  {
    registration-date: uint,
    deposit-amount: uint,
    verified: bool
  }
)

(define-map bids
  { bid-id: uint }
  {
    property-id: uint,
    bidder: principal,
    bid-amount: uint,
    bid-time: uint
  }
)

(define-map transactions
  { property-id: uint }
  {
    winning-bidder: principal,
    final-price: uint,
    completion-date: uint,
    commission: uint
  }
)

(define-public (list-property (address (string-ascii 200)) (description (string-ascii 300)) (starting-bid uint) (auction-duration uint))
  (let
    (
      (property-id (var-get next-property-id))
      (auction-end (+ burn-block-height auction-duration))
    )
    (map-set auction-properties
      { property-id: property-id }
      {
        auctioneer: tx-sender,
        address: address,
        description: description,
        starting-bid: starting-bid,
        current-bid: starting-bid,
        auction-end: auction-end,
        status: "active"
      }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (register-bidder (property-id uint) (deposit-amount uint))
  (let
    (
      (property-data (unwrap! (map-get? auction-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get status property-data) "active") ERR_AUCTION_NOT_ACTIVE)
    (asserts! (is-none (map-get? registered-bidders { property-id: property-id, bidder: tx-sender })) ERR_BIDDER_EXISTS)
    
    (map-set registered-bidders
      { property-id: property-id, bidder: tx-sender }
      {
        registration-date: burn-block-height,
        deposit-amount: deposit-amount,
        verified: true
      }
    )
    (ok true)
  )
)

(define-public (place-bid (property-id uint) (bid-amount uint))
  (let
    (
      (property-data (unwrap! (map-get? auction-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
      (bidder-data (unwrap! (map-get? registered-bidders { property-id: property-id, bidder: tx-sender }) ERR_UNAUTHORIZED))
      (bid-id (var-get next-bid-id))
    )
    (asserts! (is-eq (get status property-data) "active") ERR_AUCTION_NOT_ACTIVE)
    (asserts! (< burn-block-height (get auction-end property-data)) ERR_AUCTION_NOT_ACTIVE)
    (asserts! (> bid-amount (get current-bid property-data)) ERR_INVALID_BID)
    (asserts! (get verified bidder-data) ERR_UNAUTHORIZED)
    
    (map-set bids
      { bid-id: bid-id }
      {
        property-id: property-id,
        bidder: tx-sender,
        bid-amount: bid-amount,
        bid-time: burn-block-height
      }
    )
    
    (map-set auction-properties
      { property-id: property-id }
      (merge property-data { current-bid: bid-amount })
    )
    
    (var-set next-bid-id (+ bid-id u1))
    (ok bid-id)
  )
)

(define-public (close-auction (property-id uint) (winning-bidder principal) (commission uint))
  (let
    (
      (property-data (unwrap! (map-get? auction-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get auctioneer property-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (>= burn-block-height (get auction-end property-data)) ERR_AUCTION_NOT_ACTIVE)
    
    (map-set auction-properties
      { property-id: property-id }
      (merge property-data { status: "sold" })
    )
    
    (map-set transactions
      { property-id: property-id }
      {
        winning-bidder: winning-bidder,
        final-price: (get current-bid property-data),
        completion-date: burn-block-height,
        commission: commission
      }
    )
    (ok true)
  )
)

(define-public (update-auction-status (property-id uint) (new-status (string-ascii 20)))
  (let
    (
      (property-data (unwrap! (map-get? auction-properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    )
    (asserts! (is-eq (get auctioneer property-data) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set auction-properties
      { property-id: property-id }
      (merge property-data { status: new-status })
    )
    (ok true)
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? auction-properties { property-id: property-id })
)

(define-read-only (get-bidder (property-id uint) (bidder principal))
  (map-get? registered-bidders { property-id: property-id, bidder: bidder })
)

(define-read-only (get-bid (bid-id uint))
  (map-get? bids { bid-id: bid-id })
)

(define-read-only (get-transaction (property-id uint))
  (map-get? transactions { property-id: property-id })
)

(define-read-only (get-next-property-id)
  (var-get next-property-id)
)

