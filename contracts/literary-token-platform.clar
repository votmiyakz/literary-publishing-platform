;; Literary Token Platform - Decentralized Publishing Smart Contract
;; Authors tokenize books and share profits with token holders

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-BOOK-NOT-FOUND (err u101))
(define-constant ERR-BOOK-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-TOKENS (err u103))
(define-constant ERR-INVALID-PRICE (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-NO-TOKENS-OWNED (err u106))
(define-constant ERR-TRANSFER-FAILED (err u107))
(define-constant ERR-INSUFFICIENT-BALANCE (err u108))
(define-constant ERR-ALREADY-CLAIMED (err u109))
(define-constant ERR-NO-REVENUE-TO-CLAIM (err u110))
(define-constant ERR-INVALID-ROYALTY (err u111))
(define-constant ERR-BOOK-INACTIVE (err u112))
(define-constant ERR-DIVISION-BY-ZERO (err u113))

;; Data Variables
(define-data-var book-counter uint u0)
(define-data-var total-platform-fees uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; Book metadata and configuration
(define-map books
  uint
  {
    author: principal,
    title: (string-ascii 100),
    genre: (string-ascii 50),
    total-supply: uint,
    tokens-sold: uint,
    price-per-token: uint,
    royalty-percentage: uint,
    total-revenue: uint,
    distributed-revenue: uint,
    active: bool,
    publication-height: uint
  }
)

;; Token ownership ledger
(define-map token-balances
  { book-id: uint, holder: principal }
  { balance: uint }
)

;; Revenue tracking per book
(define-map revenue-pools
  uint
  { total-pool: uint, last-distribution-height: uint }
)

;; Individual holder revenue claims
(define-map holder-claims
  { book-id: uint, holder: principal }
  { total-claimed: uint, last-claim-height: uint }
)

;; Author book registry
(define-map author-books
  { author: principal, book-index: uint }
  uint
)

(define-map author-book-counts
  principal
  uint
)

;; Transaction history
(define-map transaction-log
  uint
  {
    book-id: uint,
    from: principal,
    to: principal,
    amount: uint,
    transaction-type: (string-ascii 20),
    block-height: uint
  }
)

(define-data-var transaction-counter uint u0)

;; Read-only functions

(define-read-only (get-book-details (book-id uint))
  (map-get? books book-id)
)

(define-read-only (get-token-balance (book-id uint) (holder principal))
  (default-to 
    { balance: u0 }
    (map-get? token-balances { book-id: book-id, holder: holder })
  )
)

(define-read-only (get-revenue-pool (book-id uint))
  (default-to
    { total-pool: u0, last-distribution-height: u0 }
    (map-get? revenue-pools book-id)
  )
)

(define-read-only (get-holder-claims (book-id uint) (holder principal))
  (default-to
    { total-claimed: u0, last-claim-height: u0 }
    (map-get? holder-claims { book-id: book-id, holder: holder })
  )
)

(define-read-only (get-author-book-count (author principal))
  (default-to u0 (map-get? author-book-counts author))
)

(define-read-only (get-author-book-id (author principal) (book-index uint))
  (map-get? author-books { author: author, book-index: book-index })
)

(define-read-only (get-platform-fees)
  (var-get total-platform-fees)
)

(define-read-only (calculate-claimable-revenue (book-id uint) (holder principal))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (holder-balance (get balance (get-token-balance book-id holder)))
      (revenue-pool (get-revenue-pool book-id))
      (holder-claim (get-holder-claims book-id holder))
      (total-supply (get total-supply book-data))
      (total-pool (get total-pool revenue-pool))
      (already-claimed (get total-claimed holder-claim))
    )
    (if (is-eq total-supply u0)
      (ok u0)
      (ok (- 
        (/ (* total-pool holder-balance) total-supply)
        already-claimed
      ))
    )
  )
)

(define-read-only (get-book-count)
  (var-get book-counter)
)

;; Private functions

(define-private (record-transaction (book-id uint) (from principal) (to principal) (amount uint) (tx-type (string-ascii 20)))
  (let
    (
      (tx-id (var-get transaction-counter))
    )
    (map-set transaction-log tx-id
      {
        book-id: book-id,
        from: from,
        to: to,
        amount: amount,
        transaction-type: tx-type,
        block-height: burn-block-height
      }
    )
    (var-set transaction-counter (+ tx-id u1))
    true
  )
)

(define-private (update-token-balance (book-id uint) (holder principal) (new-balance uint))
  (begin
    (map-set token-balances
      { book-id: book-id, holder: holder }
      { balance: new-balance }
    )
    true
  )
)

;; Public functions

(define-public (publish-book 
    (title (string-ascii 100))
    (genre (string-ascii 50))
    (total-supply uint)
    (price-per-token uint)
    (royalty-percentage uint)
  )
  (let
    (
      (book-id (+ (var-get book-counter) u1))
      (author-count (get-author-book-count tx-sender))
    )
    (asserts! (> total-supply u0) ERR-INVALID-AMOUNT)
    (asserts! (> price-per-token u0) ERR-INVALID-PRICE)
    (asserts! (<= royalty-percentage u10000) ERR-INVALID-ROYALTY)
    
    (map-set books book-id
      {
        author: tx-sender,
        title: title,
        genre: genre,
        total-supply: total-supply,
        tokens-sold: u0,
        price-per-token: price-per-token,
        royalty-percentage: royalty-percentage,
        total-revenue: u0,
        distributed-revenue: u0,
        active: true,
        publication-height: burn-block-height
      }
    )
    
    (map-set revenue-pools book-id
      { total-pool: u0, last-distribution-height: burn-block-height }
    )
    
    (map-set author-books
      { author: tx-sender, book-index: author-count }
      book-id
    )
    
    (map-set author-book-counts tx-sender (+ author-count u1))
    
    (var-set book-counter book-id)
    (ok book-id)
  )
)

(define-public (purchase-tokens (book-id uint) (amount uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (buyer tx-sender)
      (author (get author book-data))
      (price-per-token (get price-per-token book-data))
      (total-supply (get total-supply book-data))
      (tokens-sold (get tokens-sold book-data))
      (active (get active book-data))
      (total-cost (* amount price-per-token))
      (platform-fee (/ (* total-cost (var-get platform-fee-percentage)) u10000))
      (author-payment (- total-cost platform-fee))
      (current-balance (get balance (get-token-balance book-id buyer)))
    )
    (asserts! active ERR-BOOK-INACTIVE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= (+ tokens-sold amount) total-supply) ERR-INSUFFICIENT-TOKENS)
    
    (try! (stx-transfer? total-cost buyer (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? author-payment tx-sender author)))
    
    (var-set total-platform-fees (+ (var-get total-platform-fees) platform-fee))
    
    (map-set books book-id
      (merge book-data {
        tokens-sold: (+ tokens-sold amount),
        total-revenue: (+ (get total-revenue book-data) author-payment)
      })
    )
    
    (update-token-balance book-id buyer (+ current-balance amount))
    (record-transaction book-id author buyer amount "primary-sale")
    
    (ok true)
  )
)

(define-public (transfer-tokens (book-id uint) (amount uint) (recipient principal))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (sender tx-sender)
      (sender-balance (get balance (get-token-balance book-id sender)))
      (recipient-balance (get balance (get-token-balance book-id recipient)))
      (royalty-percentage (get royalty-percentage book-data))
      (author (get author book-data))
      (price-per-token (get price-per-token book-data))
      (transfer-value (* amount price-per-token))
      (royalty-amount (/ (* transfer-value royalty-percentage) u10000))
      (net-amount (- transfer-value royalty-amount))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-TOKENS)
    (asserts! (not (is-eq sender recipient)) ERR-NOT-AUTHORIZED)
    
    (if (> royalty-amount u0)
      (begin
        (try! (stx-transfer? transfer-value sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? royalty-amount tx-sender author)))
        (try! (as-contract (stx-transfer? net-amount tx-sender recipient)))
      )
      true
    )
    
    (update-token-balance book-id sender (- sender-balance amount))
    (update-token-balance book-id recipient (+ recipient-balance amount))
    (record-transaction book-id sender recipient amount "transfer")
    
    (ok true)
  )
)

(define-public (add-revenue-to-pool (book-id uint) (amount uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (author (get author book-data))
      (revenue-pool (get-revenue-pool book-id))
      (current-pool (get total-pool revenue-pool))
    )
    (asserts! (is-eq tx-sender author) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set revenue-pools book-id
      {
        total-pool: (+ current-pool amount),
        last-distribution-height: burn-block-height
      }
    )
    
    (map-set books book-id
      (merge book-data {
        total-revenue: (+ (get total-revenue book-data) amount)
      })
    )
    
    (ok true)
  )
)

(define-public (claim-revenue (book-id uint))
  (let
    (
      (holder tx-sender)
      (claimable (unwrap! (calculate-claimable-revenue book-id holder) ERR-BOOK-NOT-FOUND))
      (holder-claim (get-holder-claims book-id holder))
      (current-claimed (get total-claimed holder-claim))
    )
    (asserts! (> claimable u0) ERR-NO-REVENUE-TO-CLAIM)
    
    (try! (as-contract (stx-transfer? claimable tx-sender holder)))
    
    (map-set holder-claims
      { book-id: book-id, holder: holder }
      {
        total-claimed: (+ current-claimed claimable),
        last-claim-height: burn-block-height
      }
    )
    
    (ok claimable)
  )
)

(define-public (toggle-book-active (book-id uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (author (get author book-data))
      (current-status (get active book-data))
    )
    (asserts! (is-eq tx-sender author) ERR-NOT-AUTHORIZED)
    
    (map-set books book-id
      (merge book-data { active: (not current-status) })
    )
    
    (ok (not current-status))
  )
)

(define-public (update-book-price (book-id uint) (new-price uint))
  (let
    (
      (book-data (unwrap! (map-get? books book-id) ERR-BOOK-NOT-FOUND))
      (author (get author book-data))
    )
    (asserts! (is-eq tx-sender author) ERR-NOT-AUTHORIZED)
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    
    (map-set books book-id
      (merge book-data { price-per-token: new-price })
    )
    
    (ok true)
  )
)

(define-public (withdraw-platform-fees)
  (let
    (
      (total-fees (var-get total-platform-fees))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> total-fees u0) ERR-INSUFFICIENT-BALANCE)
    
    (try! (as-contract (stx-transfer? total-fees tx-sender CONTRACT-OWNER)))
    (var-set total-platform-fees u0)
    
    (ok total-fees)
  )
)

;; title: literary-token-platform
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

