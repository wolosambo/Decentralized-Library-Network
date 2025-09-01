;; Digital Book Exchange Hub Smart Contract
;; Enables libraries to trade, gift, or purchase digital book licenses

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_ALREADY_EXISTS (err u202))
(define-constant ERR_INSUFFICIENT_BALANCE (err u203))
(define-constant ERR_INVALID_PRICE (err u204))
(define-constant ERR_INVALID_OFFER (err u205))
(define-constant ERR_LIBRARY_NOT_REGISTERED (err u206))
(define-constant ERR_LICENSE_EXPIRED (err u207))
(define-constant ERR_MARKETPLACE_CLOSED (err u208))

;; Data variables
(define-data-var total-digital-books uint u0)
(define-data-var total-licenses uint u0)
(define-data-var total-offers uint u0)
(define-data-var marketplace-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var royalty-rate uint u1000) ;; 10% in basis points
(define-data-var marketplace-active bool true)

;; Digital book metadata
(define-map digital-books
  { digital-book-id: uint }
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    isbn: (string-ascii 20),
    publisher: principal,
    file-hash: (string-ascii 64), ;; IPFS hash or similar
    total-licenses: uint,
    price-per-license: uint,
    royalty-enabled: bool,
    created-at: uint,
    is-active: bool
  }
)

;; License ownership tracking
(define-map digital-licenses
  { license-id: uint }
  {
    digital-book-id: uint,
    owner-library: principal,
    purchased-from: principal,
    purchase-price: uint,
    acquired-at: uint,
    expires-at: (optional uint),
    usage-count: uint,
    max-usage: (optional uint),
    is-transferable: bool,
    is-active: bool
  }
)

;; Marketplace offers
(define-map marketplace-offers
  { offer-id: uint }
  {
    license-id: uint,
    seller: principal,
    asking-price: uint,
    offer-type: (string-ascii 10), ;; "sale", "gift", "trade"
    target-library: (optional principal), ;; For private offers
    expires-at: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Revenue tracking for royalties
(define-map publisher-earnings
  { publisher: principal, digital-book-id: uint }
  {
    total-earned: uint,
    last-withdrawal: uint
  }
)

;; Library marketplace reputation
(define-map exchange-reputation
  { library-id: principal }
  {
    successful-sales: uint,
    successful-purchases: uint,
    reputation-score: uint,
    total-revenue: uint,
    last-activity: uint
  }
)

;; Next ID counters
(define-data-var next-digital-book-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var next-offer-id uint u1)

;; Register a new digital book in the exchange
(define-public (create-digital-book 
  (title (string-ascii 100)) 
  (author (string-ascii 50)) 
  (isbn (string-ascii 20))
  (file-hash (string-ascii 64))
  (initial-licenses uint)
  (price-per-license uint)
  (royalty-enabled bool)
  (license-duration (optional uint))
  (max-usage (optional uint))
)
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (digital-book-id (var-get next-digital-book-id))
    (license-id (var-get next-license-id))
  )
    ;; Verify caller is a registered library
    (asserts! (is-some (contract-call? .Libchain get-library caller)) ERR_LIBRARY_NOT_REGISTERED)
    (asserts! (> initial-licenses u0) ERR_INVALID_PRICE)
    (asserts! (> price-per-license u0) ERR_INVALID_PRICE)
    (asserts! (var-get marketplace-active) ERR_MARKETPLACE_CLOSED)
    
    ;; Create digital book entry
    (map-set digital-books
      { digital-book-id: digital-book-id }
      {
        title: title,
        author: author,
        isbn: isbn,
        publisher: caller,
        file-hash: file-hash,
        total-licenses: initial-licenses,
        price-per-license: price-per-license,
        royalty-enabled: royalty-enabled,
        created-at: current-block,
        is-active: true
      }
    )
    
    ;; Create initial license for publisher
    (map-set digital-licenses
      { license-id: license-id }
      {
        digital-book-id: digital-book-id,
        owner-library: caller,
        purchased-from: caller,
        purchase-price: u0,
        acquired-at: current-block,
        expires-at: license-duration,
        usage-count: u0,
        max-usage: max-usage,
        is-transferable: true,
        is-active: true
      }
    )
    
    ;; Update counters
    (var-set next-digital-book-id (+ digital-book-id u1))
    (var-set next-license-id (+ license-id u1))
    (var-set total-digital-books (+ (var-get total-digital-books) u1))
    (var-set total-licenses (+ (var-get total-licenses) u1))
    
    (ok { digital-book-id: digital-book-id, license-id: license-id })
  )
)

;; Create marketplace offer
(define-public (create-offer 
  (license-id uint) 
  (asking-price uint) 
  (offer-type (string-ascii 10))
  (target-library (optional principal))
  (duration-blocks uint)
)
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (offer-id (var-get next-offer-id))
    (license-data (unwrap! (map-get? digital-licenses { license-id: license-id }) ERR_NOT_FOUND))
    (expires-at (+ current-block duration-blocks))
  )
    ;; Verify ownership and transferability
    (asserts! (is-eq (get owner-library license-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-transferable license-data) ERR_INVALID_OFFER)
    (asserts! (get is-active license-data) ERR_INVALID_OFFER)
    (asserts! (var-get marketplace-active) ERR_MARKETPLACE_CLOSED)
    
    ;; Validate offer type and price
    (asserts! (or (is-eq offer-type "sale") (is-eq offer-type "gift") (is-eq offer-type "trade")) ERR_INVALID_OFFER)
    (asserts! (or (is-eq offer-type "gift") (> asking-price u0)) ERR_INVALID_PRICE)
    
    ;; Verify license hasn't expired
    (asserts! 
      (match (get expires-at license-data)
        expiry (> expiry current-block)
        true
      ) 
      ERR_LICENSE_EXPIRED
    )
    
    ;; Create marketplace offer
    (map-set marketplace-offers
      { offer-id: offer-id }
      {
        license-id: license-id,
        seller: caller,
        asking-price: asking-price,
        offer-type: offer-type,
        target-library: target-library,
        expires-at: expires-at,
        is-active: true,
        created-at: current-block
      }
    )
    
    (var-set next-offer-id (+ offer-id u1))
    (var-set total-offers (+ (var-get total-offers) u1))
    (ok offer-id)
  )
)

;; Purchase or accept an offer
(define-public (accept-offer (offer-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (offer-data (unwrap! (map-get? marketplace-offers { offer-id: offer-id }) ERR_NOT_FOUND))
    (license-data (unwrap! (map-get? digital-licenses { license-id: (get license-id offer-data) }) ERR_NOT_FOUND))
    (book-data (unwrap! (map-get? digital-books { digital-book-id: (get digital-book-id license-data) }) ERR_NOT_FOUND))
    (seller (get seller offer-data))
    (asking-price (get asking-price offer-data))
    (marketplace-fee (/ (* asking-price (var-get marketplace-fee-rate)) u10000))
    (royalty-fee (if (get royalty-enabled book-data) 
                   (/ (* asking-price (var-get royalty-rate)) u10000) 
                   u0))
    (seller-amount (- asking-price (+ marketplace-fee royalty-fee)))
  )
    ;; Verify offer is still valid
    (asserts! (get is-active offer-data) ERR_NOT_FOUND)
    (asserts! (> (get expires-at offer-data) current-block) ERR_NOT_FOUND)
    (asserts! (not (is-eq caller seller)) ERR_UNAUTHORIZED)
    (asserts! (var-get marketplace-active) ERR_MARKETPLACE_CLOSED)
    
    ;; Check target library restriction
    (asserts!
      (match (get target-library offer-data)
        target (is-eq target caller)
        true
      )
      ERR_UNAUTHORIZED
    )
    
    ;; Verify buyer is registered library
    (asserts! (is-some (contract-call? .Libchain get-library caller)) ERR_LIBRARY_NOT_REGISTERED)
    
    ;; Handle payment for sales
    (if (is-eq (get offer-type offer-data) "sale")
      (begin
        ;; Transfer payment to seller
        (try! (stx-transfer? seller-amount caller seller))
        ;; Transfer marketplace fee to contract owner
        (try! (stx-transfer? marketplace-fee caller CONTRACT_OWNER))
        ;; Transfer royalty to publisher if enabled
        (if (> royalty-fee u0)
          (begin
            (try! (stx-transfer? royalty-fee caller (get publisher book-data)))
            u1
          )
          u1
        )
      )
      u1
    )
    
    ;; Transfer license ownership
    (map-set digital-licenses
      { license-id: (get license-id offer-data) }
      (merge license-data {
        owner-library: caller,
        purchased-from: seller,
        purchase-price: asking-price,
        acquired-at: current-block
      })
    )
    
    ;; Close the offer
    (map-set marketplace-offers
      { offer-id: offer-id }
      (merge offer-data { is-active: false })
    )
    
    ;; Update seller reputation
    (let (
      (seller-rep (default-to 
        { successful-sales: u0, successful-purchases: u0, reputation-score: u100, total-revenue: u0, last-activity: u0 }
        (map-get? exchange-reputation { library-id: seller })
      ))
    )
      (map-set exchange-reputation
        { library-id: seller }
        (merge seller-rep {
          successful-sales: (+ (get successful-sales seller-rep) u1),
          reputation-score: (+ (get reputation-score seller-rep) u5),
          total-revenue: (+ (get total-revenue seller-rep) seller-amount),
          last-activity: current-block
        })
      )
    )
    
    ;; Update buyer reputation
    (let (
      (buyer-rep (default-to 
        { successful-sales: u0, successful-purchases: u0, reputation-score: u100, total-revenue: u0, last-activity: u0 }
        (map-get? exchange-reputation { library-id: caller })
      ))
    )
      (map-set exchange-reputation
        { library-id: caller }
        (merge buyer-rep {
          successful-purchases: (+ (get successful-purchases buyer-rep) u1),
          reputation-score: (+ (get reputation-score buyer-rep) u3),
          last-activity: current-block
        })
      )
    )
    
    ;; Update publisher earnings if royalty was paid
    (if (> royalty-fee u0)
      (begin
        (let (
          (current-earnings (default-to 
            { total-earned: u0, last-withdrawal: u0 }
            (map-get? publisher-earnings { publisher: (get publisher book-data), digital-book-id: (get digital-book-id license-data) })
          ))
        )
          (map-set publisher-earnings
            { publisher: (get publisher book-data), digital-book-id: (get digital-book-id license-data) }
            (merge current-earnings { total-earned: (+ (get total-earned current-earnings) royalty-fee) })
          )
        )
        u1
      )
      u1
    )
    
    (ok true)
  )
)

;; Cancel an active offer
(define-public (cancel-offer (offer-id uint))
  (let (
    (caller tx-sender)
    (offer-data (unwrap! (map-get? marketplace-offers { offer-id: offer-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq (get seller offer-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-active offer-data) ERR_NOT_FOUND)
    
    (map-set marketplace-offers
      { offer-id: offer-id }
      (merge offer-data { is-active: false })
    )
    (ok true)
  )
)

;; Transfer license between libraries directly (outside marketplace)
(define-public (transfer-license (license-id uint) (to-library principal))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (license-data (unwrap! (map-get? digital-licenses { license-id: license-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq (get owner-library license-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-transferable license-data) ERR_INVALID_OFFER)
    (asserts! (get is-active license-data) ERR_INVALID_OFFER)
    (asserts! (is-some (contract-call? .Libchain get-library to-library)) ERR_LIBRARY_NOT_REGISTERED)
    
    ;; Verify license hasn't expired
    (asserts! 
      (match (get expires-at license-data)
        expiry (> expiry current-block)
        true
      ) 
      ERR_LICENSE_EXPIRED
    )
    
    (map-set digital-licenses
      { license-id: license-id }
      (merge license-data {
        owner-library: to-library,
        purchased-from: caller,
        purchase-price: u0,
        acquired-at: current-block
      })
    )
    (ok true)
  )
)

;; Update marketplace settings (admin only)
(define-public (update-marketplace-fee (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee-rate u1000) ERR_INVALID_PRICE) ;; Max 10%
    (var-set marketplace-fee-rate new-fee-rate)
    (ok true)
  )
)

(define-public (update-royalty-rate (new-royalty-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-royalty-rate u2000) ERR_INVALID_PRICE) ;; Max 20%
    (var-set royalty-rate new-royalty-rate)
    (ok true)
  )
)

(define-public (toggle-marketplace (active bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set marketplace-active active)
    (ok true)
  )
)

;; Purchase license directly from publisher
(define-public (purchase-license (digital-book-id uint) (quantity uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (book-data (unwrap! (map-get? digital-books { digital-book-id: digital-book-id }) ERR_NOT_FOUND))
    (total-cost (* (get price-per-license book-data) quantity))
    (publisher (get publisher book-data))
  )
    (asserts! (get is-active book-data) ERR_NOT_FOUND)
    (asserts! (> quantity u0) ERR_INVALID_PRICE)
    (asserts! (is-some (contract-call? .Libchain get-library caller)) ERR_LIBRARY_NOT_REGISTERED)
    (asserts! (var-get marketplace-active) ERR_MARKETPLACE_CLOSED)
    
    ;; Transfer payment to publisher
    (try! (stx-transfer? total-cost caller publisher))
    
    ;; Create license for buyer
    (begin
      (let (
        (license-id (var-get next-license-id))
      )
        (map-set digital-licenses
          { license-id: license-id }
          {
            digital-book-id: digital-book-id,
            owner-library: caller,
            purchased-from: publisher,
            purchase-price: total-cost,
            acquired-at: current-block,
            expires-at: none,
            usage-count: u0,
            max-usage: none,
            is-transferable: true,
            is-active: true
          }
        )
        
        (var-set next-license-id (+ license-id u1))
        (var-set total-licenses (+ (var-get total-licenses) u1))
        
        ;; Update publisher earnings
        (let (
          (current-earnings (default-to 
            { total-earned: u0, last-withdrawal: u0 }
            (map-get? publisher-earnings { publisher: publisher, digital-book-id: digital-book-id })
          ))
        )
          (map-set publisher-earnings
            { publisher: publisher, digital-book-id: digital-book-id }
            (merge current-earnings { total-earned: (+ (get total-earned current-earnings) total-cost) })
          )
        )
        
        (ok license-id)
      )
    )
  )
)


;; Read-only functions
(define-read-only (get-digital-book (digital-book-id uint))
  (map-get? digital-books { digital-book-id: digital-book-id })
)

(define-read-only (get-digital-license (license-id uint))
  (map-get? digital-licenses { license-id: license-id })
)

(define-read-only (get-marketplace-offer (offer-id uint))
  (map-get? marketplace-offers { offer-id: offer-id })
)

(define-read-only (get-library-reputation (library-id principal))
  (map-get? exchange-reputation { library-id: library-id })
)

(define-read-only (get-publisher-earnings (publisher principal) (digital-book-id uint))
  (map-get? publisher-earnings { publisher: publisher, digital-book-id: digital-book-id })
)

(define-read-only (get-exchange-stats)
  {
    total-digital-books: (var-get total-digital-books),
    total-licenses: (var-get total-licenses),
    total-offers: (var-get total-offers),
    marketplace-fee-rate: (var-get marketplace-fee-rate),
    royalty-rate: (var-get royalty-rate),
    marketplace-active: (var-get marketplace-active)
  }
)

(define-read-only (is-license-valid (license-id uint))
  (let (
    (current-block stacks-block-height)
    (license-data (unwrap! (map-get? digital-licenses { license-id: license-id }) false))
  )
    (and 
      (get is-active license-data)
      (match (get expires-at license-data)
        expiry (> expiry current-block)
        true
      )
      (match (get max-usage license-data)
        max-uses (< (get usage-count license-data) max-uses)
        true
      )
    )
  )
)

;; Calculate total marketplace value
(define-read-only (get-marketplace-volume)
  (let (
    (current-block stacks-block-height)
  )
    ;; This would typically iterate through all active offers
    ;; For simplicity, returning basic stats
    {
      active-offers: (var-get total-offers),
      marketplace-fee-rate: (var-get marketplace-fee-rate),
      royalty-rate: (var-get royalty-rate)
    }
  )
)
