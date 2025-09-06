;; Book Lending Pool - Community-driven book sharing system
;; Allows book owners to contribute their books to shared lending pools

(define-constant err-pool-not-found (err u200))
(define-constant err-book-not-in-pool (err u201))
(define-constant err-book-already-borrowed (err u202))
(define-constant err-not-book-owner (err u203))
(define-constant err-lending-period-expired (err u204))
(define-constant err-not-borrower (err u205))
(define-constant err-pool-already-exists (err u206))
(define-constant err-invalid-duration (err u207))
(define-constant err-contribution-limit-reached (err u208))

(define-data-var pool-id-nonce uint u0)
(define-data-var max-pool-books uint u50)
(define-data-var default-lending-duration uint u1008) ;; ~7 days in blocks

;; Helper functions
(define-private (max-uint (a uint) (b uint))
  (if (>= a b) a b))

(define-private (min-uint (a uint) (b uint))
  (if (<= a b) a b))

;; Lending pools where book owners can contribute books for community sharing
(define-map lending-pools
  uint
  {
    pool-name: (string-ascii 100),
    creator: principal,
    created-at: uint,
    total-books: uint,
    total-borrows: uint,
    pool-fee: uint, ;; Fee per borrow in microSTX
    active: bool
  }
)

;; Books contributed to lending pools
(define-map pool-books
  { pool-id: uint, book-id: uint }
  {
    contributor: principal,
    contributed-at: uint,
    times-borrowed: uint,
    available: bool
  }
)

;; Active borrowing records
(define-map pool-borrows
  { pool-id: uint, book-id: uint, borrower: principal }
  {
    borrowed-at: uint,
    return-by: uint,
    fee-paid: uint,
    returned: bool
  }
)

;; Pool contributions tracking
(define-map contributor-stats
  { pool-id: uint, contributor: principal }
  {
    books-contributed: uint,
    earnings: uint,
    reputation: uint
  }
)

;; Pool member statistics
(define-map pool-borrower-stats
  { pool-id: uint, borrower: principal }
  {
    books-borrowed: uint,
    total-fees-paid: uint,
    overdue-count: uint,
    reliability-score: uint
  }
)

;; Create a new lending pool
(define-public (create-lending-pool 
  (pool-name (string-ascii 100))
  (pool-fee uint))
  (let
    (
      (new-pool-id (+ (var-get pool-id-nonce) u1))
    )
    (asserts! (> pool-fee u0) err-invalid-duration)
    
    (map-set lending-pools new-pool-id
      {
        pool-name: pool-name,
        creator: tx-sender,
        created-at: stacks-block-height,
        total-books: u0,
        total-borrows: u0,
        pool-fee: pool-fee,
        active: true
      }
    )
    
    (var-set pool-id-nonce new-pool-id)
    (ok new-pool-id)
  )
)

;; Contribute a book to a lending pool (requires book ownership via main contract)
(define-public (contribute-book-to-pool (pool-id uint) (book-id uint))
  (let
    (
      (pool-data (unwrap! (map-get? lending-pools pool-id) err-pool-not-found))
      (pool-book-key { pool-id: pool-id, book-id: book-id })
      (current-books (get total-books pool-data))
    )
    ;; Check if pool exists and is active
    (asserts! (get active pool-data) err-pool-not-found)
    ;; Check pool capacity
    (asserts! (< current-books (var-get max-pool-books)) err-contribution-limit-reached)
    ;; Check if book is not already in pool
    (asserts! (is-none (map-get? pool-books pool-book-key)) err-book-already-borrowed)
    
    ;; Add book to pool
    (map-set pool-books pool-book-key
      {
        contributor: tx-sender,
        contributed-at: stacks-block-height,
        times-borrowed: u0,
        available: true
      }
    )
    
    ;; Update pool statistics
    (map-set lending-pools pool-id
      (merge pool-data { total-books: (+ current-books u1) })
    )
    
    ;; Update contributor stats
    (let ((contrib-stats (default-to { books-contributed: u0, earnings: u0, reputation: u0 }
                           (map-get? contributor-stats { pool-id: pool-id, contributor: tx-sender }))))
      (map-set contributor-stats { pool-id: pool-id, contributor: tx-sender }
        (merge contrib-stats { books-contributed: (+ (get books-contributed contrib-stats) u1) })
      )
    )
    
    (ok true)
  )
)

;; Borrow a book from the lending pool
(define-public (borrow-from-pool (pool-id uint) (book-id uint))
  (let
    (
      (pool-data (unwrap! (map-get? lending-pools pool-id) err-pool-not-found))
      (pool-book-key { pool-id: pool-id, book-id: book-id })
      (book-data (unwrap! (map-get? pool-books pool-book-key) err-book-not-in-pool))
      (borrow-key { pool-id: pool-id, book-id: book-id, borrower: tx-sender })
      (pool-fee (get pool-fee pool-data))
      (return-deadline (+ stacks-block-height (var-get default-lending-duration)))
    )
    ;; Check if pool and book are available
    (asserts! (get active pool-data) err-pool-not-found)
    (asserts! (get available book-data) err-book-already-borrowed)
    ;; Check if not already borrowed by this user
    (asserts! (is-none (map-get? pool-borrows borrow-key)) err-book-already-borrowed)
    
    ;; Pay pool fee to contract (will be distributed to contributor)
    (try! (stx-transfer? pool-fee tx-sender (as-contract tx-sender)))
    
    ;; Mark book as unavailable
    (map-set pool-books pool-book-key
      (merge book-data { available: false, times-borrowed: (+ (get times-borrowed book-data) u1) })
    )
    
    ;; Create borrow record
    (map-set pool-borrows borrow-key
      {
        borrowed-at: stacks-block-height,
        return-by: return-deadline,
        fee-paid: pool-fee,
        returned: false
      }
    )
    
    ;; Update pool statistics
    (map-set lending-pools pool-id
      (merge pool-data { total-borrows: (+ (get total-borrows pool-data) u1) })
    )
    
    ;; Update borrower stats
    (let ((borrower-stats (default-to { books-borrowed: u0, total-fees-paid: u0, overdue-count: u0, reliability-score: u100 }
                           (map-get? pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }))))
      (map-set pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }
        (merge borrower-stats { 
          books-borrowed: (+ (get books-borrowed borrower-stats) u1),
          total-fees-paid: (+ (get total-fees-paid borrower-stats) pool-fee)
        })
      )
    )
    
    (ok return-deadline)
  )
)

;; Return a borrowed book to the pool
(define-public (return-to-pool (pool-id uint) (book-id uint))
  (let
    (
      (pool-book-key { pool-id: pool-id, book-id: book-id })
      (book-data (unwrap! (map-get? pool-books pool-book-key) err-book-not-in-pool))
      (borrow-key { pool-id: pool-id, book-id: book-id, borrower: tx-sender })
      (borrow-data (unwrap! (map-get? pool-borrows borrow-key) err-not-borrower))
      (contributor (get contributor book-data))
      (fee-amount (get fee-paid borrow-data))
      (is-overdue (> stacks-block-height (get return-by borrow-data)))
    )
    ;; Check if user is the borrower and book not already returned
    (asserts! (not (get returned borrow-data)) err-not-borrower)
    
    ;; Mark book as available
    (map-set pool-books pool-book-key
      (merge book-data { available: true })
    )
    
    ;; Mark borrow as returned
    (map-set pool-borrows borrow-key
      (merge borrow-data { returned: true })
    )
    
    ;; Pay contributor 70% of the fee, keep 30% for pool maintenance
    (let ((contributor-share (/ (* fee-amount u70) u100)))
      (try! (as-contract (stx-transfer? contributor-share tx-sender contributor)))
      
      ;; Update contributor earnings
      (let ((contrib-stats (unwrap-panic (map-get? contributor-stats { pool-id: pool-id, contributor: contributor }))))
        (map-set contributor-stats { pool-id: pool-id, contributor: contributor }
          (merge contrib-stats { 
            earnings: (+ (get earnings contrib-stats) contributor-share),
            reputation: (if is-overdue 
                          (max-uint (- (get reputation contrib-stats) u5) u0)
                          (min-uint (+ (get reputation contrib-stats) u2) u100))
          })
        )
      )
    )
    
    ;; Update borrower reliability score
    (if is-overdue
      (let ((borrower-stats (unwrap-panic (map-get? pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }))))
        (map-set pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }
          (merge borrower-stats { 
            overdue-count: (+ (get overdue-count borrower-stats) u1),
            reliability-score: (max-uint (- (get reliability-score borrower-stats) u10) u0)
          })
        )
      )
      (let ((borrower-stats (unwrap-panic (map-get? pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }))))
        (map-set pool-borrower-stats { pool-id: pool-id, borrower: tx-sender }
          (merge borrower-stats { 
            reliability-score: (min-uint (+ (get reliability-score borrower-stats) u2) u100)
          })
        )
      )
    )
    
    (ok true)
  )
)

;; Remove book from pool (only by contributor)
(define-public (remove-book-from-pool (pool-id uint) (book-id uint))
  (let
    (
      (pool-book-key { pool-id: pool-id, book-id: book-id })
      (book-data (unwrap! (map-get? pool-books pool-book-key) err-book-not-in-pool))
      (pool-data (unwrap! (map-get? lending-pools pool-id) err-pool-not-found))
    )
    ;; Only contributor can remove their book
    (asserts! (is-eq tx-sender (get contributor book-data)) err-not-book-owner)
    ;; Book must be available (not currently borrowed)
    (asserts! (get available book-data) err-book-already-borrowed)
    
    ;; Remove book from pool
    (map-delete pool-books pool-book-key)
    
    ;; Update pool statistics
    (map-set lending-pools pool-id
      (merge pool-data { total-books: (- (get total-books pool-data) u1) })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-lending-pool (pool-id uint))
  (map-get? lending-pools pool-id)
)

(define-read-only (get-pool-book (pool-id uint) (book-id uint))
  (map-get? pool-books { pool-id: pool-id, book-id: book-id })
)

(define-read-only (get-borrow-record (pool-id uint) (book-id uint) (borrower principal))
  (map-get? pool-borrows { pool-id: pool-id, book-id: book-id, borrower: borrower })
)

(define-read-only (get-contributor-stats (pool-id uint) (contributor principal))
  (map-get? contributor-stats { pool-id: pool-id, contributor: contributor })
)

(define-read-only (get-borrower-stats (pool-id uint) (borrower principal))
  (map-get? pool-borrower-stats { pool-id: pool-id, borrower: borrower })
)

(define-read-only (is-book-available (pool-id uint) (book-id uint))
  (match (map-get? pool-books { pool-id: pool-id, book-id: book-id })
    book-data (get available book-data)
    false
  )
)

(define-read-only (get-total-pools)
  (var-get pool-id-nonce)
)

(define-read-only (get-lending-duration)
  (var-get default-lending-duration)
)
