;; Global Trade Invoice Token Smart Contract
;; A SIP-010 compliant fungible token for trade invoice tokenization

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-invoice-exists (err u104))
(define-constant err-invoice-not-found (err u105))
(define-constant err-invoice-paid (err u106))
(define-constant err-unauthorized (err u107))
(define-constant err-invalid-recipient (err u108))
(define-constant err-invalid-due-date (err u109))
(define-constant err-invalid-description (err u110))
(define-constant err-invalid-invoice-id (err u111))
(define-constant err-invalid-uri (err u112))

;; Token configuration
(define-fungible-token trade-invoice-token)

;; Data variables
(define-data-var token-name (string-ascii 32) "Global Trade Invoice Token")
(define-data-var token-symbol (string-ascii 10) "GTIT")
(define-data-var token-decimals uint u6)
(define-data-var token-uri (optional (string-utf8 256)) none)

;; Invoice data structure
(define-map invoices
  { invoice-id: uint }
  {
    issuer: principal,
    buyer: principal,
    amount: uint,
    due-date: uint,
    paid: bool,
    paid-at: (optional uint),
    description: (string-utf8 256)
  }
)

;; Invoice counter
(define-data-var invoice-nonce uint u0)

;; Approved operators for transfers
(define-map approved-operators
  { owner: principal, operator: principal }
  bool
)

;; SIP-010 Standard Functions

(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance trade-invoice-token account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply trade-invoice-token))
)

(define-read-only (get-token-uri)
  (ok (var-get token-uri))
)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (or (is-eq tx-sender sender) (is-eq contract-caller sender)) err-not-token-owner)
    (asserts! (not (is-eq recipient sender)) err-invalid-recipient)
    (asserts! (> amount u0) err-invalid-amount)
    (try! (ft-transfer? trade-invoice-token amount sender recipient))
    (match memo to-print (print to-print) 0x)
    (ok true)
  )
)

;; Invoice Management Functions

(define-public (create-invoice (buyer principal) (amount uint) (due-date uint) (description (string-utf8 256)))
  (let
    (
      (invoice-id (+ (var-get invoice-nonce) u1))
      (current-block stacks-block-height)
    )
    ;; Validate inputs
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (is-eq buyer tx-sender)) err-invalid-recipient)
    (asserts! (> due-date current-block) err-invalid-due-date)
    (asserts! (> (len description) u0) err-invalid-description)
    
    (map-set invoices
      { invoice-id: invoice-id }
      {
        issuer: tx-sender,
        buyer: buyer,
        amount: amount,
        due-date: due-date,
        paid: false,
        paid-at: none,
        description: description
      }
    )
    
    (var-set invoice-nonce invoice-id)
    (print { event: "invoice-created", invoice-id: invoice-id, issuer: tx-sender, buyer: buyer, amount: amount })
    (ok invoice-id)
  )
)

(define-read-only (get-invoice (invoice-id uint))
  (ok (map-get? invoices { invoice-id: invoice-id }))
)

(define-public (pay-invoice (invoice-id uint))
  (let
    (
      (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-invoice-not-found))
      (amount (get amount invoice))
      (issuer (get issuer invoice))
    )
    ;; Validate invoice ID
    (asserts! (> invoice-id u0) err-invalid-invoice-id)
    (asserts! (<= invoice-id (var-get invoice-nonce)) err-invalid-invoice-id)
    
    ;; Validate authorization and state
    (asserts! (is-eq tx-sender (get buyer invoice)) err-unauthorized)
    (asserts! (not (get paid invoice)) err-invoice-paid)
    (asserts! (>= (ft-get-balance trade-invoice-token tx-sender) amount) err-insufficient-balance)
    
    (try! (ft-transfer? trade-invoice-token amount tx-sender issuer))
    
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { 
        paid: true, 
        paid-at: (some stacks-block-height)
      })
    )
    
    (print { event: "invoice-paid", invoice-id: invoice-id, buyer: tx-sender, amount: amount })
    (ok true)
  )
)

;; Token Management Functions

(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (is-eq recipient contract-owner)) err-invalid-recipient)
    (try! (ft-mint? trade-invoice-token amount recipient))
    (print { event: "tokens-minted", recipient: recipient, amount: amount })
    (ok true)
  )
)

(define-public (burn (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= (ft-get-balance trade-invoice-token tx-sender) amount) err-insufficient-balance)
    (try! (ft-burn? trade-invoice-token amount tx-sender))
    (print { event: "tokens-burned", sender: tx-sender, amount: amount })
    (ok true)
  )
)

;; Operator Management

(define-public (set-approved-operator (operator principal) (approved bool))
  (begin
    ;; Validate operator is not the sender
    (asserts! (not (is-eq operator tx-sender)) err-invalid-recipient)
    
    (map-set approved-operators
      { owner: tx-sender, operator: operator }
      approved
    )
    (print { event: "operator-approval-changed", owner: tx-sender, operator: operator, approved: approved })
    (ok true)
  )
)

(define-read-only (is-approved-operator (owner principal) (operator principal))
  (default-to false (map-get? approved-operators { owner: owner, operator: operator }))
)

(define-public (transfer-from (amount uint) (owner principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-approved-operator owner tx-sender) err-unauthorized)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (is-eq recipient owner)) err-invalid-recipient)
    (try! (ft-transfer? trade-invoice-token amount owner recipient))
    (match memo to-print (print to-print) 0x)
    (ok true)
  )
)

;; Administrative Functions

(define-public (set-token-uri (new-uri (string-utf8 256)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len new-uri) u0) err-invalid-uri)
    (var-set token-uri (some new-uri))
    (ok true)
  )
)

;; Utility Read-Only Functions

(define-read-only (get-invoice-count)
  (ok (var-get invoice-nonce))
)

(define-read-only (is-invoice-paid (invoice-id uint))
  (match (map-get? invoices { invoice-id: invoice-id })
    invoice (ok (get paid invoice))
    err-invoice-not-found
  )
)

(define-read-only (get-user-balance (user principal))
  (ok (ft-get-balance trade-invoice-token user))
)