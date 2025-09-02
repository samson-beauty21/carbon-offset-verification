;; Carbon Credits Contract
;; Manages carbon credit issuance, trading, and retirement tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-insufficient-balance (err u203))
(define-constant err-already-retired (err u204))
(define-constant err-invalid-amount (err u205))
(define-constant err-project-not-verified (err u206))

;; Data Variables
(define-data-var credit-id-nonce uint u0)
(define-data-var total-credits-issued uint u0)
(define-data-var total-credits-retired uint u0)

;; Data Maps
(define-map credits
  { credit-id: uint }
  {
    project-id: uint,
    amount: uint,
    vintage-year: uint,
    issued-to: principal,
    issued-at: uint,
    retired: bool,
    retired-at: (optional uint),
    retired-by: (optional principal),
    retirement-reason: (optional (string-ascii 200))
  }
)

(define-map credit-balances
  { holder: principal }
  { balance: uint }
)

(define-map credit-allowances
  { owner: principal, spender: principal }
  { allowance: uint }
)

(define-map retirement-records
  { retirement-id: uint }
  {
    credit-ids: (list 100 uint),
    total-amount: uint,
    retired-by: principal,
    retirement-reason: (string-ascii 200),
    retired-at: uint,
    beneficiary: (optional principal)
  }
)

(define-data-var retirement-id-nonce uint u0)

;; Read-only functions
(define-read-only (get-credit (credit-id uint))
  (map-get? credits { credit-id: credit-id })
)

(define-read-only (get-balance (holder principal))
  (default-to u0 (get balance (map-get? credit-balances { holder: holder })))
)

(define-read-only (get-allowance (owner principal) (spender principal))
  (default-to u0 (get allowance (map-get? credit-allowances { owner: owner, spender: spender })))
)

(define-read-only (get-retirement-record (retirement-id uint))
  (map-get? retirement-records { retirement-id: retirement-id })
)

(define-read-only (get-total-credits-issued)
  (var-get total-credits-issued)
)

(define-read-only (get-total-credits-retired)
  (var-get total-credits-retired)
)

(define-read-only (get-active-credits)
  (- (var-get total-credits-issued) (var-get total-credits-retired))
)

;; Private functions
(define-private (transfer-credits (from principal) (to principal) (amount uint))
  (let
    (
      (from-balance (get-balance from))
      (to-balance (get-balance to))
    )
    (asserts! (>= from-balance amount) err-insufficient-balance)
    (map-set credit-balances { holder: from } { balance: (- from-balance amount) })
    (map-set credit-balances { holder: to } { balance: (+ to-balance amount) })
    (ok true)
  )
)

;; Public functions
(define-public (issue-credits
  (project-id uint)
  (amount uint)
  (vintage-year uint)
  (recipient principal)
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> amount u0) err-invalid-amount)
    (let
      (
        (new-credit-id (+ (var-get credit-id-nonce) u1))
        (recipient-balance (get-balance recipient))
      )
      (map-set credits
        { credit-id: new-credit-id }
        {
          project-id: project-id,
          amount: amount,
          vintage-year: vintage-year,
          issued-to: recipient,
          issued-at: stacks-block-height,
          retired: false,
          retired-at: none,
          retired-by: none,
          retirement-reason: none
        }
      )
      (map-set credit-balances
        { holder: recipient }
        { balance: (+ recipient-balance amount) }
      )
      (var-set credit-id-nonce new-credit-id)
      (var-set total-credits-issued (+ (var-get total-credits-issued) amount))
      (ok new-credit-id)
    )
  )
)

(define-public (transfer (to principal) (amount uint))
  (transfer-credits tx-sender to amount)
)

(define-public (approve (spender principal) (amount uint))
  (begin
    (map-set credit-allowances
      { owner: tx-sender, spender: spender }
      { allowance: amount }
    )
    (ok true)
  )
)

(define-public (transfer-from (from principal) (to principal) (amount uint))
  (let
    (
      (allowance-amount (get-allowance from tx-sender))
    )
    (asserts! (>= allowance-amount amount) err-insufficient-balance)
    (try! (transfer-credits from to amount))
    (map-set credit-allowances
      { owner: from, spender: tx-sender }
      { allowance: (- allowance-amount amount) }
    )
    (ok true)
  )
)

(define-public (retire-credits
  (credit-ids (list 100 uint))
  (retirement-reason (string-ascii 200))
  (beneficiary (optional principal))
)
  (let
    (
      (new-retirement-id (+ (var-get retirement-id-nonce) u1))
      (total-amount (fold calculate-total-amount credit-ids u0))
    )
    (asserts! (> total-amount u0) err-invalid-amount)
    (asserts! (>= (get-balance tx-sender) total-amount) err-insufficient-balance)
    
    ;; Mark credits as retired
    (map retire-credit credit-ids)
    
    ;; Update balances
    (let ((current-balance (get-balance tx-sender)))
      (map-set credit-balances
        { holder: tx-sender }
        { balance: (- current-balance total-amount) }
      )
    )
    
    ;; Record retirement
    (map-set retirement-records
      { retirement-id: new-retirement-id }
      {
        credit-ids: credit-ids,
        total-amount: total-amount,
        retired-by: tx-sender,
        retirement-reason: retirement-reason,
        retired-at: stacks-block-height,
        beneficiary: beneficiary
      }
    )
    
    (var-set retirement-id-nonce new-retirement-id)
    (var-set total-credits-retired (+ (var-get total-credits-retired) total-amount))
    (ok new-retirement-id)
  )
)

;; Helper functions for retirement
(define-private (calculate-total-amount (credit-id uint) (total uint))
  (match (map-get? credits { credit-id: credit-id })
    credit (if (not (get retired credit))
             (+ total (get amount credit))
             total)
    total
  )
)

(define-private (retire-credit (credit-id uint))
  (match (map-get? credits { credit-id: credit-id })
    credit (if (not (get retired credit))
             (map-set credits
               { credit-id: credit-id }
               (merge credit {
                 retired: true,
                 retired-at: (some stacks-block-height),
                 retired-by: (some tx-sender)
               })
             )
             false)
    false
  )
)

(define-public (batch-issue-credits
  (recipients (list 50 { recipient: principal, project-id: uint, amount: uint, vintage-year: uint }))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map process-credit-issuance recipients))
  )
)

(define-private (process-credit-issuance (credit-data { recipient: principal, project-id: uint, amount: uint, vintage-year: uint }))
  (let
    (
      (recipient (get recipient credit-data))
      (project-id (get project-id credit-data))
      (amount (get amount credit-data))
      (vintage-year (get vintage-year credit-data))
    )
    (unwrap-panic (issue-credits project-id amount vintage-year recipient))
  )
)


