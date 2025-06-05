(define-non-fungible-token book-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-book-not-found (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-transfer-failed (err u106))

(define-data-var book-id-nonce uint u0)
(define-data-var platform-fee-percentage uint u250)

(define-map books
  uint
  {
    title: (string-ascii 100),
    author: (string-ascii 50),
    publisher: principal,
    price: uint,
    content-hash: (string-ascii 64),
    metadata-uri: (string-ascii 200),
    total-supply: uint,
    minted-count: uint,
    royalty-percentage: uint
  }
)

(define-map book-owners
  { book-id: uint, owner: principal }
  { purchased-at: uint }
)

(define-map publisher-earnings
  principal
  uint
)

(define-map book-reviews
  { book-id: uint, reviewer: principal }
  { rating: uint, review: (string-ascii 500) }
)

(define-public (publish-book 
  (title (string-ascii 100))
  (author (string-ascii 50))
  (price uint)
  (content-hash (string-ascii 64))
  (metadata-uri (string-ascii 200))
  (total-supply uint)
  (royalty-percentage uint))
  (let
    (
      (new-book-id (+ (var-get book-id-nonce) u1))
    )
    (asserts! (> price u0) err-invalid-price)
    (asserts! (<= royalty-percentage u1000) err-invalid-price)
    (asserts! (> total-supply u0) err-invalid-price)
    
    (map-set books new-book-id
      {
        title: title,
        author: author,
        publisher: tx-sender,
        price: price,
        content-hash: content-hash,
        metadata-uri: metadata-uri,
        total-supply: total-supply,
        minted-count: u0,
        royalty-percentage: royalty-percentage
      }
    )
    
    (var-set book-id-nonce new-book-id)
    (ok new-book-id)
  )
)

(define-public (mint-book (book-id uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
      (book-price (get price book-data))
      (publisher (get publisher book-data))
      (minted-count (get minted-count book-data))
      (total-supply (get total-supply book-data))
      (platform-fee (/ (* book-price (var-get platform-fee-percentage)) u10000))
      (royalty-fee (/ (* book-price (get royalty-percentage book-data)) u10000))
      (publisher-amount (- book-price (+ platform-fee royalty-fee)))
    )
    
    (asserts! (< minted-count total-supply) err-insufficient-funds)
    (asserts! (is-none (map-get? book-owners { book-id: book-id, owner: tx-sender })) err-already-exists)
    
    (try! (stx-transfer? book-price tx-sender (as-contract tx-sender)))
    
    (try! (as-contract (stx-transfer? publisher-amount tx-sender publisher)))
    
    (map-set publisher-earnings publisher 
      (+ (default-to u0 (map-get? publisher-earnings publisher)) publisher-amount))
    
    (try! (nft-mint? book-nft (+ (* book-id u1000000) minted-count) tx-sender))
    
    (map-set book-owners 
      { book-id: book-id, owner: tx-sender }
      { purchased-at: stacks-block-height }
    )
    
    (map-set books book-id
      (merge book-data { minted-count: (+ minted-count u1) })
    )
    
    (ok true)
  )
)

(define-public (transfer-book (book-id uint) (recipient principal))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
      (token-id (+ (* book-id u1000000) (get minted-count book-data)))
    )
    
    (asserts! (is-some (map-get? book-owners { book-id: book-id, owner: tx-sender })) err-not-token-owner)
    
    (try! (nft-transfer? book-nft token-id tx-sender recipient))
    
    (map-delete book-owners { book-id: book-id, owner: tx-sender })
    (map-set book-owners 
      { book-id: book-id, owner: recipient }
      { purchased-at: stacks-block-height }
    )
    
    (ok true)
  )
)

(define-public (add-review (book-id uint) (rating uint) (review (string-ascii 500)))
  (begin
    (asserts! (is-some (map-get? books book-id)) err-book-not-found)
    (asserts! (is-some (map-get? book-owners { book-id: book-id, owner: tx-sender })) err-not-token-owner)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-price)
    
    (map-set book-reviews
      { book-id: book-id, reviewer: tx-sender }
      { rating: rating, review: review }
    )
    
    (ok true)
  )
)

(define-public (update-book-price (book-id uint) (new-price uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
    )
    
    (asserts! (is-eq tx-sender (get publisher book-data)) err-not-token-owner)
    (asserts! (> new-price u0) err-invalid-price)
    
    (map-set books book-id
      (merge book-data { price: new-price })
    )
    
    (ok true)
  )
)

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-price)
    
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

(define-public (withdraw-platform-fees)
  (let
    (
      (contract-balance (stx-get-balance (as-contract tx-sender)))
    )
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> contract-balance u0) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? contract-balance tx-sender contract-owner)))
    (ok contract-balance)
  )
)

(define-read-only (get-book-info (book-id uint))
  (map-get? books book-id)
)

(define-read-only (get-book-content (book-id uint))
  (let
    (
      (book-data (map-get? books book-id))
    )
    
    (if (and 
          (is-some book-data)
          (is-some (map-get? book-owners { book-id: book-id, owner: tx-sender })))
      (some (get content-hash (unwrap-panic book-data)))
      none
    )
  )
)

(define-read-only (has-book-access (book-id uint) (user principal))
  (is-some (map-get? book-owners { book-id: book-id, owner: user }))
)

(define-read-only (get-publisher-earnings (publisher principal))
  (default-to u0 (map-get? publisher-earnings publisher))
)

(define-read-only (get-book-review (book-id uint) (reviewer principal))
  (map-get? book-reviews { book-id: book-id, reviewer: reviewer })
)

(define-read-only (get-total-books)
  (var-get book-id-nonce)
)

(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)

(define-read-only (get-book-owner-info (book-id uint) (owner principal))
  (map-get? book-owners { book-id: book-id, owner: owner })
)