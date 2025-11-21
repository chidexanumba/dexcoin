(define-constant TOKEN_NAME "Dexcoin")
(define-constant TOKEN_SYMBOL "DXC")
(define-constant TOKEN_DECIMALS u6)

;; Maximum supply: 1,000,000,000 DXC with 6 decimals
(define-constant MAX_SUPPLY u1000000000000000)

(define-map balances { owner: principal } { balance: uint })
(define-data-var total-supply uint u0)

;; -----------------------------------------------------------------------------
;; Read-only helpers
;; -----------------------------------------------------------------------------

(define-read-only (get-name)
  TOKEN_NAME)

(define-read-only (get-symbol)
  TOKEN_SYMBOL)

(define-read-only (get-decimals)
  TOKEN_DECIMALS)

(define-read-only (get-total-supply)
  (var-get total-supply))

(define-read-only (get-balance (owner principal))
  (default-to u0 (get balance (map-get? balances { owner: owner }))))

;; -----------------------------------------------------------------------------
;; Internal helpers
;; -----------------------------------------------------------------------------

(define-private (set-balance (owner principal) (amount uint))
  (begin
    ;; If balance is zero, remove entry; otherwise set it
    (if (is-eq amount u0)
        (map-delete balances { owner: owner })
        (map-set balances { owner: owner } { balance: amount }))
    true))

(define-private (credit (owner principal) (amount uint))
  (let ((current (default-to u0 (get balance (map-get? balances { owner: owner })))))
    (begin
      (set-balance owner (+ current amount))
      true)))

(define-private (debit (owner principal) (amount uint))
  (let ((current (default-to u0 (get balance (map-get? balances { owner: owner })))))
    (if (>= current amount)
        (begin
          (set-balance owner (- current amount))
          (ok true))
        (err u100))))

;; -----------------------------------------------------------------------------
;; Public interface
;; -----------------------------------------------------------------------------

;; Transfer tokens from `sender` to `recipient`.
;;
;; Errors:
;; - (err u101): unauthorized (tx-sender != sender)
;; - (err u102): amount must be > 0
;; - (err u100): insufficient balance
(define-public (transfer (amount uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq sender tx-sender) (err u101))
    (asserts! (> amount u0) (err u102))
    (try! (debit sender amount))
    (credit recipient amount)
    (ok true)))

;; Mint new DXC to `recipient`.
;;
;; Errors:
;; - (err u102): amount must be > 0
;; - (err u103): max supply exceeded
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (> amount u0) (err u102))
    (let ((new-total (+ (var-get total-supply) amount)))
      (begin
        (asserts! (<= new-total MAX_SUPPLY) (err u103))
        (var-set total-supply new-total)
        (credit recipient amount)
        (ok true)))))

;; Burn DXC from the caller's balance.
;;
;; Errors:
;; - (err u101): unauthorized (tx-sender != owner)
;; - (err u102): amount must be > 0
;; - (err u100): insufficient balance
(define-public (burn (amount uint) (owner principal))
  (begin
    (asserts! (is-eq owner tx-sender) (err u101))
    (asserts! (> amount u0) (err u102))
    (try! (debit owner amount))
    (var-set total-supply (- (var-get total-supply) amount))
    (ok true)))
