(define-non-fungible-token book-nft uint)

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-book-not-found (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-transfer-failed (err u106))
(define-constant err-invalid-duration (err u107))
(define-constant err-subscription-expired (err u108))
(define-constant err-rental-expired (err u109))
(define-constant err-subscription-not-found (err u110))
(define-constant err-rental-not-found (err u111))
(define-constant err-already-subscribed (err u112))
(define-constant err-already-rented (err u113))
(define-constant err-series-not-found (err u114))
(define-constant err-book-already-in-series (err u115))
(define-constant err-series-not-owned (err u116))
(define-constant err-invalid-series-discount (err u117))
(define-constant err-incomplete-series (err u118))
(define-constant err-series-limit-reached (err u119))

(define-data-var book-id-nonce uint u0)
(define-data-var platform-fee-percentage uint u250)
(define-data-var subscription-id-nonce uint u0)
(define-data-var series-id-nonce uint u0)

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

(define-map publisher-subscriptions
  uint
  {
    publisher: principal,
    subscription-type: (string-ascii 20),
    monthly-price: uint,
    access-level: uint,
    max-books: uint,
    active: bool
  }
)

(define-map user-subscriptions
  { subscription-id: uint, user: principal }
  {
    start-block: uint,
    end-block: uint,
    auto-renew: bool,
    books-accessed: uint
  }
)

(define-map book-rentals
  { book-id: uint, renter: principal }
  {
    start-block: uint,
    end-block: uint,
    rental-price: uint,
    publisher: principal
  }
)

(define-map subscription-books
  { subscription-id: uint, book-id: uint }
  { included: bool }
)

(define-map rental-history
  { user: principal, book-id: uint }
  { last-rental-block: uint, total-rentals: uint }
)

(define-map book-series
  uint
  {
    creator: principal,
    series-name: (string-ascii 100),
    description: (string-ascii 300),
    total-books: uint,
    books-added: uint,
    series-discount-percentage: uint,
    bundle-price: uint,
    completion-reward: uint,
    active: bool
  }
)

(define-map series-books
  { series-id: uint, position: uint }
  {
    book-id: uint,
    required-previous: bool
  }
)

(define-map book-to-series
  uint
  { series-id: uint, position: uint }
)

(define-map user-series-progress
  { series-id: uint, user: principal }
  {
    books-owned: uint,
    books-completed: uint,
    last-book-acquired: uint,
    bundle-purchased: bool,
    completion-claimed: bool
  }
)

(define-map series-bundle-purchases
  { series-id: uint, user: principal }
  {
    purchase-block: uint,
    total-paid: uint,
    books-received: uint
  }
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
      (owns-book (is-some (map-get? book-owners { book-id: book-id, owner: tx-sender })))
      (has-rental (is-some (map-get? book-rentals { book-id: book-id, renter: tx-sender })))
      (rental-data (map-get? book-rentals { book-id: book-id, renter: tx-sender }))
      (rental-valid (match rental-data
                      some-rental (>= (get end-block some-rental) stacks-block-height)
                      false))
    )
    
    (if (and 
          (is-some book-data)
          (or owns-book (and has-rental rental-valid)))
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

(define-public (create-publisher-subscription 
  (subscription-type (string-ascii 20))
  (monthly-price uint)
  (access-level uint)
  (max-books uint))
  (let
    (
      (new-subscription-id (+ (var-get subscription-id-nonce) u1))
    )
    (asserts! (> monthly-price u0) err-invalid-price)
    (asserts! (> max-books u0) err-invalid-price)
    (asserts! (<= access-level u3) err-invalid-price)
    
    (map-set publisher-subscriptions new-subscription-id
      {
        publisher: tx-sender,
        subscription-type: subscription-type,
        monthly-price: monthly-price,
        access-level: access-level,
        max-books: max-books,
        active: true
      }
    )
    
    (var-set subscription-id-nonce new-subscription-id)
    (ok new-subscription-id)
  )
)

(define-public (subscribe-to-publisher (subscription-id uint) (duration-blocks uint))
  (let
    (
      (subscription-data (unwrap! (map-get? publisher-subscriptions subscription-id) err-subscription-not-found))
      (subscription-price (get monthly-price subscription-data))
      (publisher (get publisher subscription-data))
      (current-block stacks-block-height)
      (end-block (+ current-block duration-blocks))
      (existing-sub (map-get? user-subscriptions { subscription-id: subscription-id, user: tx-sender }))
      (platform-fee (/ (* subscription-price (var-get platform-fee-percentage)) u10000))
      (publisher-amount (- subscription-price platform-fee))
    )
    
    (asserts! (get active subscription-data) err-subscription-not-found)
    (asserts! (> duration-blocks u0) err-invalid-duration)
    (asserts! (is-none existing-sub) err-already-subscribed)
    
    (try! (stx-transfer? subscription-price tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? publisher-amount tx-sender publisher)))
    
    (map-set publisher-earnings publisher 
      (+ (default-to u0 (map-get? publisher-earnings publisher)) publisher-amount))
    
    (map-set user-subscriptions 
      { subscription-id: subscription-id, user: tx-sender }
      {
        start-block: current-block,
        end-block: end-block,
        auto-renew: false,
        books-accessed: u0
      }
    )
    
    (ok true)
  )
)

(define-public (renew-subscription (subscription-id uint) (duration-blocks uint))
  (let
    (
      (subscription-data (unwrap! (map-get? publisher-subscriptions subscription-id) err-subscription-not-found))
      (user-sub (unwrap! (map-get? user-subscriptions { subscription-id: subscription-id, user: tx-sender }) err-subscription-not-found))
      (subscription-price (get monthly-price subscription-data))
      (publisher (get publisher subscription-data))
      (current-end-block (get end-block user-sub))
      (new-end-block (+ current-end-block duration-blocks))
      (platform-fee (/ (* subscription-price (var-get platform-fee-percentage)) u10000))
      (publisher-amount (- subscription-price platform-fee))
    )
    
    (asserts! (get active subscription-data) err-subscription-not-found)
    (asserts! (> duration-blocks u0) err-invalid-duration)
    
    (try! (stx-transfer? subscription-price tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? publisher-amount tx-sender publisher)))
    
    (map-set publisher-earnings publisher 
      (+ (default-to u0 (map-get? publisher-earnings publisher)) publisher-amount))
    
    (map-set user-subscriptions 
      { subscription-id: subscription-id, user: tx-sender }
      (merge user-sub { end-block: new-end-block })
    )
    
    (ok true)
  )
)

(define-public (cancel-subscription (subscription-id uint))
  (let
    (
      (user-sub (unwrap! (map-get? user-subscriptions { subscription-id: subscription-id, user: tx-sender }) err-subscription-not-found))
    )
    
    (map-delete user-subscriptions { subscription-id: subscription-id, user: tx-sender })
    (ok true)
  )
)

(define-public (rent-book (book-id uint) (rental-duration-blocks uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
      (publisher (get publisher book-data))
      (rental-price (/ (get price book-data) u10))
      (current-block stacks-block-height)
      (end-block (+ current-block rental-duration-blocks))
      (existing-rental (map-get? book-rentals { book-id: book-id, renter: tx-sender }))
      (platform-fee (/ (* rental-price (var-get platform-fee-percentage)) u10000))
      (publisher-amount (- rental-price platform-fee))
    )
    
    (asserts! (> rental-duration-blocks u0) err-invalid-duration)
    (asserts! (is-none existing-rental) err-already-rented)
    
    (try! (stx-transfer? rental-price tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? publisher-amount tx-sender publisher)))
    
    (map-set publisher-earnings publisher 
      (+ (default-to u0 (map-get? publisher-earnings publisher)) publisher-amount))
    
    (map-set book-rentals
      { book-id: book-id, renter: tx-sender }
      {
        start-block: current-block,
        end-block: end-block,
        rental-price: rental-price,
        publisher: publisher
      }
    )
    
    (let
      (
        (history (default-to { last-rental-block: u0, total-rentals: u0 } 
                              (map-get? rental-history { user: tx-sender, book-id: book-id })))
      )
      (map-set rental-history
        { user: tx-sender, book-id: book-id }
        {
          last-rental-block: current-block,
          total-rentals: (+ (get total-rentals history) u1)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (extend-rental (book-id uint) (additional-blocks uint))
  (let
    (
      (rental-data (unwrap! (map-get? book-rentals { book-id: book-id, renter: tx-sender }) err-rental-not-found))
      (current-end-block (get end-block rental-data))
      (new-end-block (+ current-end-block additional-blocks))
      (extension-price (/ (get rental-price rental-data) u2))
      (publisher (get publisher rental-data))
      (platform-fee (/ (* extension-price (var-get platform-fee-percentage)) u10000))
      (publisher-amount (- extension-price platform-fee))
    )
    
    (asserts! (> additional-blocks u0) err-invalid-duration)
    (asserts! (>= current-end-block stacks-block-height) err-rental-expired)
    
    (try! (stx-transfer? extension-price tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? publisher-amount tx-sender publisher)))
    
    (map-set publisher-earnings publisher 
      (+ (default-to u0 (map-get? publisher-earnings publisher)) publisher-amount))
    
    (map-set book-rentals
      { book-id: book-id, renter: tx-sender }
      (merge rental-data { end-block: new-end-block })
    )
    
    (ok true)
  )
)

(define-public (update-subscription-status (subscription-id uint) (active bool))
  (let
    (
      (subscription-data (unwrap! (map-get? publisher-subscriptions subscription-id) err-subscription-not-found))
    )
    
    (asserts! (is-eq tx-sender (get publisher subscription-data)) err-not-token-owner)
    
    (map-set publisher-subscriptions subscription-id
      (merge subscription-data { active: active })
    )
    
    (ok true)
  )
)

(define-read-only (get-subscription-info (subscription-id uint))
  (map-get? publisher-subscriptions subscription-id)
)

(define-read-only (get-user-subscription (subscription-id uint) (user principal))
  (map-get? user-subscriptions { subscription-id: subscription-id, user: user })
)

(define-read-only (is-subscription-active (subscription-id uint) (user principal))
  (let
    (
      (user-sub (map-get? user-subscriptions { subscription-id: subscription-id, user: user }))
    )
    
    (match user-sub
      some-sub (>= (get end-block some-sub) stacks-block-height)
      false
    )
  )
)

(define-read-only (get-rental-info (book-id uint) (renter principal))
  (map-get? book-rentals { book-id: book-id, renter: renter })
)

(define-read-only (is-rental-active (book-id uint) (renter principal))
  (let
    (
      (rental-data (map-get? book-rentals { book-id: book-id, renter: renter }))
    )
    
    (match rental-data
      some-rental (>= (get end-block some-rental) stacks-block-height)
      false
    )
  )
)

(define-read-only (get-rental-history-info (user principal) (book-id uint))
  (map-get? rental-history { user: user, book-id: book-id })
)

(define-read-only (get-total-subscriptions)
  (var-get subscription-id-nonce)
)

(define-read-only (has-rental-access (book-id uint) (user principal))
  (let
    (
      (rental-data (map-get? book-rentals { book-id: book-id, renter: user }))
    )
    
    (match rental-data
      some-rental (>= (get end-block some-rental) stacks-block-height)
      false
    )
  )
)

(define-read-only (get-subscription-books (subscription-id uint) (book-id uint))
  (map-get? subscription-books { subscription-id: subscription-id, book-id: book-id })
)

(define-read-only (calculate-rental-price (book-id uint))
  (let
    (
      (book-data (map-get? books book-id))
    )
    
    (match book-data
      some-book (some (/ (get price some-book) u10))
      none
    )
  )
)

(define-public (create-book-series 
  (series-name (string-ascii 100))
  (description (string-ascii 300))
  (total-books uint)
  (series-discount-percentage uint)
  (completion-reward uint))
  (let
    (
      (new-series-id (+ (var-get series-id-nonce) u1))
    )
    (asserts! (> total-books u1) err-invalid-price)
    (asserts! (<= series-discount-percentage u5000) err-invalid-series-discount)
    (asserts! (<= total-books u50) err-series-limit-reached)
    
    (map-set book-series new-series-id
      {
        creator: tx-sender,
        series-name: series-name,
        description: description,
        total-books: total-books,
        books-added: u0,
        series-discount-percentage: series-discount-percentage,
        bundle-price: u0,
        completion-reward: completion-reward,
        active: true
      }
    )
    
    (var-set series-id-nonce new-series-id)
    (ok new-series-id)
  )
)

(define-public (add-book-to-series 
  (series-id uint)
  (book-id uint)
  (position uint)
  (required-previous bool))
  (let
    (
      (series-data (unwrap! (map-get? book-series series-id) err-series-not-found))
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
      (books-added (get books-added series-data))
      (total-books (get total-books series-data))
      (existing-book-series (map-get? book-to-series book-id))
    )
    
    (asserts! (is-eq tx-sender (get creator series-data)) err-series-not-owned)
    (asserts! (is-eq tx-sender (get publisher book-data)) err-not-token-owner)
    (asserts! (< books-added total-books) err-series-limit-reached)
    (asserts! (is-none existing-book-series) err-book-already-in-series)
    (asserts! (> position u0) err-invalid-price)
    (asserts! (<= position total-books) err-invalid-price)
    
    (map-set series-books 
      { series-id: series-id, position: position }
      {
        book-id: book-id,
        required-previous: required-previous
      }
    )
    
    (map-set book-to-series book-id
      { series-id: series-id, position: position }
    )
    
    (let
      (
        (new-books-added (+ books-added u1))
        (current-bundle-price (get bundle-price series-data))
        (book-price (get price book-data))
        (new-bundle-price (+ current-bundle-price book-price))
        (discount-amount (/ (* new-bundle-price (get series-discount-percentage series-data)) u10000))
        (final-bundle-price (- new-bundle-price discount-amount))
      )
      
      (map-set book-series series-id
        (merge series-data 
          { 
            books-added: new-books-added,
            bundle-price: final-bundle-price
          }
        )
      )
    )
    
    (ok true)
  )
)

(define-public (purchase-series-bundle (series-id uint))
  (let
    (
      (series-data (unwrap! (map-get? book-series series-id) err-series-not-found))
      (bundle-price (get bundle-price series-data))
      (total-books (get total-books series-data))
      (books-added (get books-added series-data))
      (creator (get creator series-data))
      (existing-purchase (map-get? series-bundle-purchases { series-id: series-id, user: tx-sender }))
      (platform-fee (/ (* bundle-price (var-get platform-fee-percentage)) u10000))
      (creator-amount (- bundle-price platform-fee))
    )
    
    (asserts! (get active series-data) err-series-not-found)
    (asserts! (is-eq books-added total-books) err-incomplete-series)
    (asserts! (is-none existing-purchase) err-already-exists)
    (asserts! (> bundle-price u0) err-invalid-price)
    
    (try! (stx-transfer? bundle-price tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? creator-amount tx-sender creator)))
    
    (map-set publisher-earnings creator 
      (+ (default-to u0 (map-get? publisher-earnings creator)) creator-amount))
    
    (map-set series-bundle-purchases
      { series-id: series-id, user: tx-sender }
      {
        purchase-block: stacks-block-height,
        total-paid: bundle-price,
        books-received: u0
      }
    )
    
    (map-set user-series-progress
      { series-id: series-id, user: tx-sender }
      {
        books-owned: u0,
        books-completed: u0,
        last-book-acquired: stacks-block-height,
        bundle-purchased: true,
        completion-claimed: false
      }
    )
    
    (ok true)
  )
)

(define-public (claim-series-book (series-id uint) (position uint))
  (let
    (
      (series-data (unwrap! (map-get? book-series series-id) err-series-not-found))
      (bundle-purchase (unwrap! (map-get? series-bundle-purchases { series-id: series-id, user: tx-sender }) err-not-token-owner))
      (series-book (unwrap! (map-get? series-books { series-id: series-id, position: position }) err-book-not-found))
      (book-id (get book-id series-book))
      (book-data (unwrap! (map-get? books book-id) err-book-not-found))
      (user-progress (default-to 
        { books-owned: u0, books-completed: u0, last-book-acquired: u0, bundle-purchased: false, completion-claimed: false }
        (map-get? user-series-progress { series-id: series-id, user: tx-sender })))
      (existing-ownership (map-get? book-owners { book-id: book-id, owner: tx-sender }))
      (minted-count (get minted-count book-data))
      (total-supply (get total-supply book-data))
    )
    
    (asserts! (< minted-count total-supply) err-insufficient-funds)
    (asserts! (is-none existing-ownership) err-already-exists)
    
    (if (get required-previous series-book)
      (asserts! (>= (get books-owned user-progress) (- position u1)) err-incomplete-series)
      true
    )
    
    (try! (nft-mint? book-nft (+ (* book-id u1000000) minted-count) tx-sender))
    
    (map-set book-owners 
      { book-id: book-id, owner: tx-sender }
      { purchased-at: stacks-block-height }
    )
    
    (map-set books book-id
      (merge book-data { minted-count: (+ minted-count u1) })
    )
    
    (map-set user-series-progress
      { series-id: series-id, user: tx-sender }
      (merge user-progress 
        { 
          books-owned: (+ (get books-owned user-progress) u1),
          last-book-acquired: stacks-block-height
        }
      )
    )
    
    (map-set series-bundle-purchases
      { series-id: series-id, user: tx-sender }
      (merge bundle-purchase 
        { books-received: (+ (get books-received bundle-purchase) u1) }
      )
    )
    
    (ok true)
  )
)

(define-public (claim-completion-reward (series-id uint))
  (let
    (
      (series-data (unwrap! (map-get? book-series series-id) err-series-not-found))
      (user-progress (unwrap! (map-get? user-series-progress { series-id: series-id, user: tx-sender }) err-not-token-owner))
      (completion-reward (get completion-reward series-data))
      (total-books (get total-books series-data))
      (books-owned (get books-owned user-progress))
    )
    
    (asserts! (is-eq books-owned total-books) err-incomplete-series)
    (asserts! (not (get completion-claimed user-progress)) err-already-exists)
    (asserts! (> completion-reward u0) err-invalid-price)
    
    (try! (as-contract (stx-transfer? completion-reward tx-sender tx-sender)))
    
    (map-set user-series-progress
      { series-id: series-id, user: tx-sender }
      (merge user-progress { completion-claimed: true })
    )
    
    (ok completion-reward)
  )
)

(define-public (update-series-status (series-id uint) (active bool))
  (let
    (
      (series-data (unwrap! (map-get? book-series series-id) err-series-not-found))
    )
    
    (asserts! (is-eq tx-sender (get creator series-data)) err-series-not-owned)
    
    (map-set book-series series-id
      (merge series-data { active: active })
    )
    
    (ok true)
  )
)

(define-read-only (get-series-info (series-id uint))
  (map-get? book-series series-id)
)

(define-read-only (get-series-book (series-id uint) (position uint))
  (map-get? series-books { series-id: series-id, position: position })
)

(define-read-only (get-book-series-info (book-id uint))
  (map-get? book-to-series book-id)
)

(define-read-only (get-user-series-progress (series-id uint) (user principal))
  (map-get? user-series-progress { series-id: series-id, user: user })
)

(define-read-only (get-series-bundle-purchase (series-id uint) (user principal))
  (map-get? series-bundle-purchases { series-id: series-id, user: user })
)

(define-read-only (is-series-complete (series-id uint))
  (let
    (
      (series-data (map-get? book-series series-id))
    )
    
    (match series-data
      some-series (is-eq (get books-added some-series) (get total-books some-series))
      false
    )
  )
)

(define-read-only (calculate-series-savings (series-id uint))
  (let
    (
      (series-data (map-get? book-series series-id))
    )
    
    (match series-data
      some-series 
        (let
          (
            (total-individual-price (/ (* (get bundle-price some-series) u10000) 
                                      (- u10000 (get series-discount-percentage some-series))))
            (bundle-price (get bundle-price some-series))
          )
          (some (- total-individual-price bundle-price))
        )
      none
    )
  )
)

(define-read-only (get-total-series)
  (var-get series-id-nonce)
)

(define-read-only (can-claim-next-book (series-id uint) (user principal) (position uint))
  (let
    (
      (series-book (map-get? series-books { series-id: series-id, position: position }))
      (user-progress (map-get? user-series-progress { series-id: series-id, user: user }))
      (bundle-purchase (map-get? series-bundle-purchases { series-id: series-id, user: user }))
    )
    
    (match series-book
      some-book-data 
        (match user-progress
          some-progress-data
            (match bundle-purchase
              some-purchase-data
                (if (get required-previous some-book-data)
                  (>= (get books-owned some-progress-data) (- position u1))
                  true
                )
              false
            )
          false
        )
      false
    )
  )
)

(define-read-only (get-series-completion-status (series-id uint) (user principal))
  (let
    (
      (series-data (map-get? book-series series-id))
      (user-progress (map-get? user-series-progress { series-id: series-id, user: user }))
    )
    
    (match series-data
      some-series-info
        (match user-progress
          some-progress-info
            (some {
              total-books: (get total-books some-series-info),
              books-owned: (get books-owned some-progress-info),
              completion-percentage: (/ (* (get books-owned some-progress-info) u10000) (get total-books some-series-info)),
              completion-claimed: (get completion-claimed some-progress-info)
            })
          none
        )
      none
    )
  )
)


