;; Library Management System
;; A comprehensive multi-branch library platform with book cataloging, 
;; patron management, fine processing, and inter-library lending coordination.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-book-unavailable (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-overdue (err u106))
(define-constant err-insufficient-funds (err u107))

;; Fine rates (in microSTX per day)
(define-constant daily-fine-rate u1000)
(define-constant max-loan-days u30)

;; Data Variables
(define-data-var next-book-id uint u1)
(define-data-var next-patron-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var total-books uint u0)
(define-data-var total-patrons uint u0)
(define-data-var library-fund uint u0)

;; Data Maps

;; Books catalog
(define-map books
  { book-id: uint }
  {
    isbn: (string-ascii 13),
    title: (string-utf8 100),
    author: (string-utf8 50),
    branch: (string-ascii 20),
    category: (string-ascii 30),
    available-copies: uint,
    total-copies: uint,
    added-by: principal,
    added-at: uint
  }
)

;; Patron management
(define-map patrons
  { patron-id: uint }
  {
    address: principal,
    name: (string-utf8 50),
    email: (string-ascii 50),
    branch: (string-ascii 20),
    membership-date: uint,
    active: bool,
    fine-balance: uint
  }
)

;; Active loans
(define-map loans
  { loan-id: uint }
  {
    patron-id: uint,
    book-id: uint,
    loan-date: uint,
    due-date: uint,
    returned: bool,
    return-date: (optional uint)
  }
)

;; Inter-library lending requests
(define-map lending-requests
  { request-id: uint }
  {
    requesting-branch: (string-ascii 20),
    lending-branch: (string-ascii 20),
    book-id: uint,
    patron-id: uint,
    status: (string-ascii 20),
    request-date: uint,
    approved-by: (optional principal)
  }
)

;; Patron lookup by address
(define-map patron-lookup
  { address: principal }
  { patron-id: uint }
)

;; Book lookup by ISBN
(define-map isbn-lookup
  { isbn: (string-ascii 13) }
  { book-id: uint }
)

;; Public Functions

;; Add a new book to the library catalog
(define-public (add-book (isbn (string-ascii 13)) 
                        (title (string-utf8 100)) 
                        (author (string-utf8 50))
                        (branch (string-ascii 20))
                        (category (string-ascii 30))
                        (copies uint))
  (let
    (
      (book-id (var-get next-book-id))
      (existing-book (map-get? isbn-lookup { isbn: isbn }))
    )
    ;; Check if book with ISBN already exists
    (if (is-some existing-book)
      ;; Book exists, update copies
      (let
        (
          (existing-id (get book-id (unwrap-panic existing-book)))
          (book-data (unwrap! (map-get? books { book-id: existing-id }) err-not-found))
        )
        (map-set books
          { book-id: existing-id }
          (merge book-data 
            { 
              available-copies: (+ (get available-copies book-data) copies),
              total-copies: (+ (get total-copies book-data) copies)
            }
          )
        )
        (ok existing-id)
      )
      ;; New book, create entry
      (begin
        (map-set books
          { book-id: book-id }
          {
            isbn: isbn,
            title: title,
            author: author,
            branch: branch,
            category: category,
            available-copies: copies,
            total-copies: copies,
            added-by: tx-sender,
            added-at: stacks-block-height
          }
        )
        (map-set isbn-lookup { isbn: isbn } { book-id: book-id })
        (var-set next-book-id (+ book-id u1))
        (var-set total-books (+ (var-get total-books) u1))
        (ok book-id)
      )
    )
  )
)

;; Register a new patron
(define-public (register-patron (name (string-utf8 50))
                               (email (string-ascii 50))
                               (branch (string-ascii 20)))
  (let
    (
      (patron-id (var-get next-patron-id))
      (existing-patron (map-get? patron-lookup { address: tx-sender }))
    )
    ;; Check if patron already exists
    (asserts! (is-none existing-patron) err-already-exists)
    
    (map-set patrons
      { patron-id: patron-id }
      {
        address: tx-sender,
        name: name,
        email: email,
        branch: branch,
        membership-date: stacks-block-height,
        active: true,
        fine-balance: u0
      }
    )
    (map-set patron-lookup { address: tx-sender } { patron-id: patron-id })
    (var-set next-patron-id (+ patron-id u1))
    (var-set total-patrons (+ (var-get total-patrons) u1))
    (ok patron-id)
  )
)

;; Loan a book to a patron
(define-public (loan-book (book-id uint) (patron-id uint))
  (let
    (
      (loan-id (var-get next-loan-id))
      (book-data (unwrap! (map-get? books { book-id: book-id }) err-not-found))
      (patron-data (unwrap! (map-get? patrons { patron-id: patron-id }) err-not-found))
      (due-date (+ stacks-block-height max-loan-days))
    )
    ;; Verify patron is active and has no outstanding fines
    (asserts! (get active patron-data) err-unauthorized)
    (asserts! (is-eq (get fine-balance patron-data) u0) err-overdue)
    
    ;; Check if book is available
    (asserts! (> (get available-copies book-data) u0) err-book-unavailable)
    
    ;; Create loan record
    (map-set loans
      { loan-id: loan-id }
      {
        patron-id: patron-id,
        book-id: book-id,
        loan-date: stacks-block-height,
        due-date: due-date,
        returned: false,
        return-date: none
      }
    )
    
    ;; Update book availability
    (map-set books
      { book-id: book-id }
      (merge book-data { available-copies: (- (get available-copies book-data) u1) })
    )
    
    (var-set next-loan-id (+ loan-id u1))
    (ok loan-id)
  )
)

;; Return a book
(define-public (return-book (loan-id uint))
  (let
    (
      (loan-data (unwrap! (map-get? loans { loan-id: loan-id }) err-not-found))
      (book-data (unwrap! (map-get? books { book-id: (get book-id loan-data) }) err-not-found))
      (patron-data (unwrap! (map-get? patrons { patron-id: (get patron-id loan-data) }) err-not-found))
      (days-overdue (if (> stacks-block-height (get due-date loan-data))
                      (- stacks-block-height (get due-date loan-data))
                      u0))
      (fine-amount (* days-overdue daily-fine-rate))
    )
    ;; Check if already returned
    (asserts! (not (get returned loan-data)) err-invalid-input)
    
    ;; Update loan record
    (map-set loans
      { loan-id: loan-id }
      (merge loan-data 
        { 
          returned: true,
          return-date: (some stacks-block-height)
        }
      )
    )
    
    ;; Update book availability
    (map-set books
      { book-id: (get book-id loan-data) }
      (merge book-data { available-copies: (+ (get available-copies book-data) u1) })
    )
    
    ;; Apply fine if overdue
    (if (> fine-amount u0)
      (map-set patrons
        { patron-id: (get patron-id loan-data) }
        (merge patron-data { fine-balance: (+ (get fine-balance patron-data) fine-amount) })
      )
      true
    )
    
    (ok { returned: true, fine: fine-amount })
  )
)

;; Pay fine
(define-public (pay-fine (amount uint))
  (let
    (
      (patron-lookup-data (unwrap! (map-get? patron-lookup { address: tx-sender }) err-not-found))
      (patron-data (unwrap! (map-get? patrons { patron-id: (get patron-id patron-lookup-data) }) err-not-found))
      (current-fine (get fine-balance patron-data))
    )
    ;; Check if payment amount is valid
    (asserts! (<= amount current-fine) err-invalid-input)
    
    ;; Transfer STX to library fund
    (try! (stx-transfer? amount tx-sender contract-owner))
    
    ;; Update patron fine balance
    (map-set patrons
      { patron-id: (get patron-id patron-lookup-data) }
      (merge patron-data { fine-balance: (- current-fine amount) })
    )
    
    ;; Update library fund
    (var-set library-fund (+ (var-get library-fund) amount))
    
    (ok { paid: amount, remaining: (- current-fine amount) })
  )
)

;; Request inter-library lending
(define-public (request-inter-library-loan (requesting-branch (string-ascii 20))
                                          (lending-branch (string-ascii 20))
                                          (book-id uint)
                                          (patron-id uint))
  (let
    (
      (request-id (var-get next-loan-id))
      (patron-data (unwrap! (map-get? patrons { patron-id: patron-id }) err-not-found))
    )
    ;; Verify patron is active
    (asserts! (get active patron-data) err-unauthorized)
    
    (map-set lending-requests
      { request-id: request-id }
      {
        requesting-branch: requesting-branch,
        lending-branch: lending-branch,
        book-id: book-id,
        patron-id: patron-id,
        status: "pending",
        request-date: stacks-block-height,
        approved-by: none
      }
    )
    
    (var-set next-loan-id (+ request-id u1))
    (ok request-id)
  )
)

;; Read-only functions

;; Get book details
(define-read-only (get-book (book-id uint))
  (map-get? books { book-id: book-id })
)

;; Get patron details
(define-read-only (get-patron (patron-id uint))
  (map-get? patrons { patron-id: patron-id })
)

;; Get loan details
(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

;; Get patron by address
(define-read-only (get-patron-by-address (address principal))
  (match (map-get? patron-lookup { address: address })
    patron-lookup-data (map-get? patrons { patron-id: (get patron-id patron-lookup-data) })
    none
  )
)

;; Get book by ISBN
(define-read-only (get-book-by-isbn (isbn (string-ascii 13)))
  (match (map-get? isbn-lookup { isbn: isbn })
    isbn-data (map-get? books { book-id: (get book-id isbn-data) })
    none
  )
)

;; Get library statistics
(define-read-only (get-library-stats)
  {
    total-books: (var-get total-books),
    total-patrons: (var-get total-patrons),
    library-fund: (var-get library-fund)
  }
)

;; Calculate current fine for a loan
(define-read-only (calculate-fine (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan-data
      (if (and (not (get returned loan-data)) (> stacks-block-height (get due-date loan-data)))
        (ok (* (- stacks-block-height (get due-date loan-data)) daily-fine-rate))
        (ok u0)
      )
    err-not-found
  )
)

;; Admin function to deactivate patron (owner only)
(define-public (deactivate-patron (patron-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? patrons { patron-id: patron-id })
      patron-data
        (begin
          (map-set patrons
            { patron-id: patron-id }
            (merge patron-data { active: false })
          )
          (ok true)
        )
      err-not-found
    )
  )
)
