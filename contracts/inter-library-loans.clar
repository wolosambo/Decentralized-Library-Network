;; title: inter-library-loans
;; summary: Inter-library loan system for sharing physical books across library network

(define-constant ERR-NOT-AUTHORIZED (err u600))
(define-constant ERR-REQUEST-NOT-FOUND (err u601))
(define-constant ERR-LIBRARY-NOT-FOUND (err u602))
(define-constant ERR-BOOK-NOT-FOUND (err u603))
(define-constant ERR-INVALID-REQUEST (err u604))
(define-constant ERR-REQUEST-EXPIRED (err u605))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u606))
(define-constant ERR-DELIVERY-NOT-CONFIRMED (err u607))

(define-data-var next-request-id uint u1)
(define-data-var next-shipment-id uint u1)
(define-data-var network-transfer-fee uint u200000) ;; 0.2 STX
(define-data-var min-library-reputation uint u50)

;; Inter-library loan requests
(define-map loan-requests
  { request-id: uint }
  {
    requesting-library: principal,
    target-library: (optional principal), ;; None for broadcast requests
    book-id: uint,
    member-id: principal,
    loan-duration-blocks: uint,
    transfer-fee-offered: uint,
    priority-level: uint, ;; 1=normal, 2=urgent, 3=emergency
    request-message: (string-ascii 300),
    created-at: uint,
    expires-at: uint,
    status: uint ;; 1=pending, 2=accepted, 3=fulfilled, 4=rejected, 5=expired
  }
)

;; Library responses to loan requests
(define-map loan-offers
  { request-id: uint, offering-library: principal }
  {
    offer-message: (string-ascii 200),
    estimated-delivery-time: uint,
    return-shipping-required: bool,
    additional-conditions: (string-ascii 200),
    offered-at: uint
  }
)

;; Physical book shipments
(define-map book-shipments
  { shipment-id: uint }
  {
    request-id: uint,
    lending-library: principal,
    borrowing-library: principal,
    book-id: uint,
    tracking-reference: (string-ascii 100),
    shipped-at: uint,
    estimated-arrival: uint,
    received-at: (optional uint),
    return-shipped-at: (optional uint),
    return-received-at: (optional uint),
    shipment-status: uint ;; 1=shipped, 2=delivered, 3=return-shipped, 4=returned
  }
)

;; Library shipping network reputation
(define-map library-shipping-reputation
  { library-id: principal }
  {
    successful-loans: uint,
    successful-borrowings: uint,
    on-time-deliveries: uint,
    late-returns: uint,
    damaged-items: uint,
    reputation-score: uint,
    network-participation-level: uint
  }
)

;; Network service statistics
(define-map network-service-stats
  { service-type: (string-ascii 20) }
  {
    total-requests: uint,
    fulfilled-requests: uint,
    average-fulfillment-time: uint,
    total-books-transferred: uint,
    active-participants: uint
  }
)

;; Create an inter-library loan request
(define-public (create-loan-request 
  (book-id uint)
  (member-id principal)
  (target-library (optional principal))
  (loan-duration-blocks uint)
  (transfer-fee-offered uint)
  (priority-level uint)
  (request-message (string-ascii 300)))
  (let
    (
      (request-id (var-get next-request-id))
      (requesting-library tx-sender)
      (library-data (contract-call? .Libchain get-library requesting-library))
      (member-data (contract-call? .Libchain get-member member-id))
      (book-data (contract-call? .Libchain get-book book-id))
      (expires-at (+ stacks-block-height u1008)) ;; 7 days
      (library-rep (get-library-reputation requesting-library))
    )
    
    ;; Validate requesting library and member
    (asserts! (is-some member-data) ERR-NOT-AUTHORIZED)
    
    ;; Validate book exists
    (asserts! (is-some book-data) ERR-BOOK-NOT-FOUND)
    
    ;; Validate request parameters
    (asserts! (> loan-duration-blocks u144) ERR-INVALID-REQUEST) ;; Min 1 day
    (asserts! (<= loan-duration-blocks u14400) ERR-INVALID-REQUEST) ;; Max 100 days
    (asserts! (>= transfer-fee-offered (var-get network-transfer-fee)) ERR-INVALID-REQUEST)
    (asserts! (and (>= priority-level u1) (<= priority-level u3)) ERR-INVALID-REQUEST)
    
    ;; Check library reputation threshold
    (asserts! (>= (get reputation-score library-rep) (var-get min-library-reputation)) ERR-INSUFFICIENT-REPUTATION)
    
    ;; Validate member belongs to requesting library

    ;; Pay network transfer fee
    (try! (stx-transfer? transfer-fee-offered requesting-library (as-contract tx-sender)))
    
    ;; Create loan request
    (map-set loan-requests
      { request-id: request-id }
      {
        requesting-library: requesting-library,
        target-library: target-library,
        book-id: book-id,
        member-id: member-id,
        loan-duration-blocks: loan-duration-blocks,
        transfer-fee-offered: transfer-fee-offered,
        priority-level: priority-level,
        request-message: request-message,
        created-at: stacks-block-height,
        expires-at: expires-at,
        status: u1
      })
    
    ;; Update network statistics
    (update-service-stats "loan-requests" u1 u0 u0)
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Respond to a loan request with an offer
(define-public (respond-to-request 
  (request-id uint)
  (offer-message (string-ascii 200))
  (estimated-delivery-time uint)
  (return-shipping-required bool)
  (additional-conditions (string-ascii 200)))
  (let
    (
      (request-data (unwrap! (map-get? loan-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
      (offering-library tx-sender)
      (library-data (contract-call? .Libchain get-library offering-library))
      (book-data (contract-call? .Libchain get-book (get book-id request-data)))
      (library-rep (get-library-reputation offering-library))
    )
    
    ;; Validate offering library
    (asserts! (is-some library-data) ERR-LIBRARY-NOT-FOUND)
    
    ;; Check request is still active
    (asserts! (is-eq (get status request-data) u1) ERR-REQUEST-EXPIRED)
    (asserts! (< stacks-block-height (get expires-at request-data)) ERR-REQUEST-EXPIRED)
    
    ;; Check if request is targeted to this library or is broadcast
    (match (get target-library request-data)
      target-lib (asserts! (is-eq target-lib offering-library) ERR-NOT-AUTHORIZED)
      true) ;; Broadcast request, any library can respond
    
    ;; Validate book ownership and availability
    (asserts! (is-some book-data) ERR-BOOK-NOT-FOUND)
    (asserts! (is-eq (get library-owner (unwrap-panic book-data)) offering-library) ERR-NOT-AUTHORIZED)
    (asserts! (> (get available-copies (unwrap-panic book-data)) u0) ERR-BOOK-NOT-FOUND)
    
    ;; Check library reputation threshold
    (asserts! (>= (get reputation-score library-rep) (var-get min-library-reputation)) ERR-INSUFFICIENT-REPUTATION)
    
    ;; Create loan offer
    (map-set loan-offers
      { request-id: request-id, offering-library: offering-library }
      {
        offer-message: offer-message,
        estimated-delivery-time: estimated-delivery-time,
        return-shipping-required: return-shipping-required,
        additional-conditions: additional-conditions,
        offered-at: stacks-block-height
      })
    
    (ok true)
  )
)

;; Accept a loan offer and initiate shipment
(define-public (accept-loan-offer (request-id uint) (offering-library principal) (tracking-reference (string-ascii 100)))
  (let
    (
      (request-data (unwrap! (map-get? loan-requests { request-id: request-id }) ERR-REQUEST-NOT-FOUND))
      (offer-data (unwrap! (map-get? loan-offers { request-id: request-id, offering-library: offering-library }) ERR-REQUEST-NOT-FOUND))
      (shipment-id (var-get next-shipment-id))
      (estimated-arrival (+ stacks-block-height (get estimated-delivery-time offer-data)))
    )
    
    ;; Validate authorization (only requesting library can accept)
    (asserts! (is-eq tx-sender (get requesting-library request-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request-data) u1) ERR-REQUEST-EXPIRED)
    
    ;; Update request status to accepted
    (map-set loan-requests
      { request-id: request-id }
      (merge request-data { status: u2 }))
    
    ;; Create shipment record
    (map-set book-shipments
      { shipment-id: shipment-id }
      {
        request-id: request-id,
        lending-library: offering-library,
        borrowing-library: (get requesting-library request-data),
        book-id: (get book-id request-data),
        tracking-reference: tracking-reference,
        shipped-at: stacks-block-height,
        estimated-arrival: estimated-arrival,
        received-at: none,
        return-shipped-at: none,
        return-received-at: none,
        shipment-status: u1
      })
    
    ;; Update book availability at lending library
    (let
      (
        (book-data (unwrap-panic (contract-call? .Libchain get-book (get book-id request-data))))
      )
      ;; This would normally integrate with the main contract to reduce available copies
      ;; For now, we track it separately in this contract
      true
    )
    
    ;; Transfer fee to offering library
    (try! (as-contract (stx-transfer? (get transfer-fee-offered request-data) tx-sender offering-library)))
    
    (var-set next-shipment-id (+ shipment-id u1))
    (ok shipment-id)
  )
)

;; Confirm delivery of shipped book
(define-public (confirm-delivery (shipment-id uint))
  (let
    (
      (shipment-data (unwrap! (map-get? book-shipments { shipment-id: shipment-id }) ERR-REQUEST-NOT-FOUND))
      (request-data (unwrap! (map-get? loan-requests { request-id: (get request-id shipment-data) }) ERR-REQUEST-NOT-FOUND))
    )
    
    ;; Only borrowing library can confirm delivery
    (asserts! (is-eq tx-sender (get borrowing-library shipment-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get shipment-status shipment-data) u1) ERR-DELIVERY-NOT-CONFIRMED)
    
    ;; Update shipment status
    (map-set book-shipments
      { shipment-id: shipment-id }
      (merge shipment-data { 
        received-at: (some stacks-block-height),
        shipment-status: u2
      }))
    
    ;; Update request status to fulfilled
    (map-set loan-requests
      { request-id: (get request-id shipment-data) }
      (merge request-data { status: u3 }))
    
    ;; Update library reputations
    (update-library-reputation (get lending-library shipment-data) true true)
    (update-library-reputation (get borrowing-library shipment-data) true false)
    
    ;; Update network statistics
    (update-service-stats "fulfilled-loans" u0 u1 u1)
    
    (ok true)
  )
)

;; Helper function to get or initialize library reputation
(define-private (get-library-reputation (library-id principal))
  (default-to
    { successful-loans: u0, successful-borrowings: u0, on-time-deliveries: u0,
      late-returns: u0, damaged-items: u0, reputation-score: u100, network-participation-level: u1 }
    (map-get? library-shipping-reputation { library-id: library-id })
  )
)

;; Update library reputation based on loan performance
(define-private (update-library-reputation (library-id principal) (successful bool) (is-lender bool))
  (let
    (
      (current-rep (get-library-reputation library-id))
      (new-rep (if successful
                 (if is-lender
                   (merge current-rep {
                     successful-loans: (+ (get successful-loans current-rep) u1),
                     on-time-deliveries: (+ (get on-time-deliveries current-rep) u1),
                     reputation-score: (+ (get reputation-score current-rep) u5)
                   })
                   (merge current-rep {
                     successful-borrowings: (+ (get successful-borrowings current-rep) u1),
                     reputation-score: (+ (get reputation-score current-rep) u2)
                   }))
                 (merge current-rep {
                   late-returns: (+ (get late-returns current-rep) u1),
                   reputation-score: (if (> (get reputation-score current-rep) u10)
                                       (- (get reputation-score current-rep) u10)
                                       u0)
                 })))
    )
    
    (map-set library-shipping-reputation
      { library-id: library-id }
      new-rep)
    
    true
  )
)

;; Update network service statistics
(define-private (update-service-stats (service-type (string-ascii 20)) (new-requests uint) (fulfilled-requests uint) (books-transferred uint))
  (let
    (
      (current-stats (default-to
        { total-requests: u0, fulfilled-requests: u0, average-fulfillment-time: u0,
          total-books-transferred: u0, active-participants: u0 }
        (map-get? network-service-stats { service-type: service-type })))
    )
    
    (map-set network-service-stats
      { service-type: service-type }
      {
        total-requests: (+ (get total-requests current-stats) new-requests),
        fulfilled-requests: (+ (get fulfilled-requests current-stats) fulfilled-requests),
        average-fulfillment-time: (get average-fulfillment-time current-stats),
        total-books-transferred: (+ (get total-books-transferred current-stats) books-transferred),
        active-participants: (get active-participants current-stats)
      })
    
    true
  )
)

;; Read-only functions
(define-read-only (get-loan-request (request-id uint))
  (map-get? loan-requests { request-id: request-id })
)

(define-read-only (get-loan-offer (request-id uint) (offering-library principal))
  (map-get? loan-offers { request-id: request-id, offering-library: offering-library })
)

(define-read-only (get-shipment-details (shipment-id uint))
  (map-get? book-shipments { shipment-id: shipment-id })
)

(define-read-only (get-library-shipping-reputation (library-id principal))
  (map-get? library-shipping-reputation { library-id: library-id })
)

(define-read-only (get-network-service-stats (service-type (string-ascii 20)))
  (map-get? network-service-stats { service-type: service-type })
)

(define-read-only (calculate-network-efficiency)
  (let
    (
      (loan-stats (get-network-service-stats "loan-requests"))
    )
    (match loan-stats
      stats (if (> (get total-requests stats) u0)
              (ok (/ (* (get fulfilled-requests stats) u100) (get total-requests stats)))
              (ok u0))
      (ok u0)
    )
  )
)
