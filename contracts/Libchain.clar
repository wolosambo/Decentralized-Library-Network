(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_BOOK_UNAVAILABLE (err u103))
(define-constant ERR_INVALID_RETURN (err u104))
(define-constant ERR_INSUFFICIENT_BALANCE (err u105))
(define-constant ERR_LIBRARY_NOT_REGISTERED (err u106))

(define-data-var total-books uint u0)
(define-data-var total-libraries uint u0)
(define-data-var total-members uint u0)
(define-data-var network-fee uint u1000000)

(define-map books
  { book-id: uint }
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    isbn: (string-ascii 20),
    library-owner: principal,
    total-copies: uint,
    available-copies: uint,
    created-at: uint
  }
)

(define-map libraries
  { library-id: principal }
  {
    name: (string-ascii 50),
    location: (string-ascii 100),
    books-count: uint,
    members-count: uint,
    is-active: bool,
    joined-at: uint
  }
)

(define-map members
  { member-id: principal }
  {
    name: (string-ascii 50),
    library-id: principal,
    books-borrowed: uint,
    reputation-score: uint,
    is-active: bool,
    joined-at: uint
  }
)

(define-map loans
  { loan-id: uint }
  {
    book-id: uint,
    borrower: principal,
    library-id: principal,
    borrowed-at: uint,
    due-date: uint,
    returned-at: (optional uint),
    is-active: bool
  }
)

(define-map book-reservations
  { reservation-id: uint }
  {
    book-id: uint,
    member-id: principal,
    library-id: principal,
    reserved-at: uint,
    expires-at: uint,
    is-active: bool
  }
)

(define-data-var next-loan-id uint u1)
(define-data-var next-reservation-id uint u1)

(define-public (register-library (name (string-ascii 50)) (location (string-ascii 100)))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
  )
    (asserts! (is-none (map-get? libraries { library-id: caller })) ERR_ALREADY_EXISTS)
    (map-set libraries
      { library-id: caller }
      {
        name: name,
        location: location,
        books-count: u0,
        members-count: u0,
        is-active: true,
        joined-at: current-block
      }
    )
    (var-set total-libraries (+ (var-get total-libraries) u1))
    (ok true)
  )
)

(define-public (register-member (name (string-ascii 50)) (library-id principal))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (library-data (unwrap! (map-get? libraries { library-id: library-id }) ERR_LIBRARY_NOT_REGISTERED))
  )
    (asserts! (is-none (map-get? members { member-id: caller })) ERR_ALREADY_EXISTS)
    (asserts! (get is-active library-data) ERR_LIBRARY_NOT_REGISTERED)
    (map-set members
      { member-id: caller }
      {
        name: name,
        library-id: library-id,
        books-borrowed: u0,
        reputation-score: u100,
        is-active: true,
        joined-at: current-block
      }
    )
    (map-set libraries
      { library-id: library-id }
      (merge library-data { members-count: (+ (get members-count library-data) u1) })
    )
    (var-set total-members (+ (var-get total-members) u1))
    (ok true)
  )
)

(define-public (add-book (title (string-ascii 100)) (author (string-ascii 50)) (isbn (string-ascii 20)) (copies uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (book-id (+ (var-get total-books) u1))
    (library-data (unwrap! (map-get? libraries { library-id: caller }) ERR_LIBRARY_NOT_REGISTERED))
  )
    (asserts! (get is-active library-data) ERR_LIBRARY_NOT_REGISTERED)
    (asserts! (> copies u0) ERR_INVALID_RETURN)
    (map-set books
      { book-id: book-id }
      {
        title: title,
        author: author,
        isbn: isbn,
        library-owner: caller,
        total-copies: copies,
        available-copies: copies,
        created-at: current-block
      }
    )
    (map-set libraries
      { library-id: caller }
      (merge library-data { books-count: (+ (get books-count library-data) u1) })
    )
    (var-set total-books book-id)
    (ok book-id)
  )
)

(define-public (borrow-book (book-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (loan-id (var-get next-loan-id))
    (book-data (unwrap! (map-get? books { book-id: book-id }) ERR_NOT_FOUND))
    (member-data (unwrap! (map-get? members { member-id: caller }) ERR_UNAUTHORIZED))
    (due-date (+ current-block u144))
  )
    (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
    (asserts! (> (get available-copies book-data) u0) ERR_BOOK_UNAVAILABLE)
    (asserts! (< (get books-borrowed member-data) u5) ERR_BOOK_UNAVAILABLE)
    (try! (stx-transfer? (var-get network-fee) caller (get library-owner book-data)))
    (map-set books
      { book-id: book-id }
      (merge book-data { available-copies: (- (get available-copies book-data) u1) })
    )
    (map-set members
      { member-id: caller }
      (merge member-data { books-borrowed: (+ (get books-borrowed member-data) u1) })
    )
    (map-set loans
      { loan-id: loan-id }
      {
        book-id: book-id,
        borrower: caller,
        library-id: (get library-id member-data),
        borrowed-at: current-block,
        due-date: due-date,
        returned-at: none,
        is-active: true
      }
    )
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

(define-public (return-book (loan-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (loan-data (unwrap! (map-get? loans { loan-id: loan-id }) ERR_NOT_FOUND))
    (book-data (unwrap! (map-get? books { book-id: (get book-id loan-data) }) ERR_NOT_FOUND))
    (member-data (unwrap! (map-get? members { member-id: caller }) ERR_UNAUTHORIZED))
  )
    (asserts! (is-eq (get borrower loan-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan-data) ERR_INVALID_RETURN)
    (map-set books
      { book-id: (get book-id loan-data) }
      (merge book-data { available-copies: (+ (get available-copies book-data) u1) })
    )
    (map-set members
      { member-id: caller }
      (merge member-data { 
        books-borrowed: (- (get books-borrowed member-data) u1),
        reputation-score: (if (<= current-block (get due-date loan-data))
          (+ (get reputation-score member-data) u5)
          (if (> (get reputation-score member-data) u10)
            (- (get reputation-score member-data) u10)
            u0
          )
        )
      })
    )
    (map-set loans
      { loan-id: loan-id }
      (merge loan-data { 
        returned-at: (some current-block),
        is-active: false
      })
    )
    (ok true)
  )
)

(define-public (reserve-book (book-id uint))
  (let (
    (caller tx-sender)
    (current-block stacks-block-height)
    (reservation-id (var-get next-reservation-id))
    (book-data (unwrap! (map-get? books { book-id: book-id }) ERR_NOT_FOUND))
    (member-data (unwrap! (map-get? members { member-id: caller }) ERR_UNAUTHORIZED))
    (expires-at (+ current-block u1008))
  )
    (asserts! (get is-active member-data) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get available-copies book-data) u0) ERR_BOOK_UNAVAILABLE)
    (map-set book-reservations
      { reservation-id: reservation-id }
      {
        book-id: book-id,
        member-id: caller,
        library-id: (get library-id member-data),
        reserved-at: current-block,
        expires-at: expires-at,
        is-active: true
      }
    )
    (var-set next-reservation-id (+ reservation-id u1))
    (ok reservation-id)
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let (
    (caller tx-sender)
    (reservation-data (unwrap! (map-get? book-reservations { reservation-id: reservation-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq (get member-id reservation-data) caller) ERR_UNAUTHORIZED)
    (asserts! (get is-active reservation-data) ERR_INVALID_RETURN)
    (map-set book-reservations
      { reservation-id: reservation-id }
      (merge reservation-data { is-active: false })
    )
    (ok true)
  )
)

(define-public (update-network-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set network-fee new-fee)
    (ok true)
  )
)

(define-public (deactivate-library (library-id principal))
  (let (
    (library-data (unwrap! (map-get? libraries { library-id: library-id }) ERR_NOT_FOUND))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender library-id)) ERR_UNAUTHORIZED)
    (map-set libraries
      { library-id: library-id }
      (merge library-data { is-active: false })
    )
    (ok true)
  )
)

(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id })
)

(define-read-only (get-library (library-id principal))
  (map-get? libraries { library-id: library-id })
)

(define-read-only (get-member (member-id principal))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? book-reservations { reservation-id: reservation-id })
)

(define-read-only (get-network-stats)
  {
    total-books: (var-get total-books),
    total-libraries: (var-get total-libraries),
    total-members: (var-get total-members),
    network-fee: (var-get network-fee)
  }
)

(define-read-only (is-book-available (book-id uint))
  (match (map-get? books { book-id: book-id })
    book-data (> (get available-copies book-data) u0)
    false
  )
)

(define-read-only (get-member-active-loans (member-id principal))
  (get books-borrowed (default-to 
    { name: "", library-id: tx-sender, books-borrowed: u0, reputation-score: u0, is-active: false, joined-at: u0 }
    (map-get? members { member-id: member-id })
  ))
)

(define-read-only (calculate-late-fee (loan-id uint))
  (let (
    (current-block stacks-block-height)
    (loan-data (unwrap! (map-get? loans { loan-id: loan-id }) (err u0)))
  )
    (if (and (get is-active loan-data) (> current-block (get due-date loan-data)))
      (ok (* (- current-block (get due-date loan-data)) u10000))
      (ok u0)
    )
  )
)
