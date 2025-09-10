;; energy-credits
;; Smart contract for managing tokenized energy credits from solar panel generation

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_BALANCE (err u402))
(define-constant ERR_INVALID_PANEL (err u403))
(define-constant ERR_PANEL_NOT_ACTIVE (err u405))
(define-constant ERR_ALREADY_EXISTS (err u409))

;; Credit types
(define-constant CREDIT_TYPE_GENERATION u0)
(define-constant CREDIT_TYPE_CONSUMPTION u1)
(define-constant CREDIT_TYPE_TRADING u2)

;; data vars
(define-data-var total-credits-minted uint u0)
(define-data-var credit-exchange-rate uint u1000000) ;; 1 STX per 1000 credits
(define-data-var platform-fee-percentage uint u200) ;; 2% platform fee

;; Solar panel registry
(define-map solar-panels
  uint
  {
    owner: principal,
    capacity: uint, ;; in watts
    location: (string-ascii 100),
    status: uint, ;; 0=pending, 1=active, 2=maintenance, 3=inactive
    total-generation: uint,
    last-generation-block: uint,
    efficiency-rating: uint, ;; out of 100
    installation-date: uint
  }
)

;; Energy credit balances
(define-map credit-balances
  principal
  uint
)

;; Credit generation history
(define-map generation-records
  { panel-id: uint, block-height: uint }
  {
    amount: uint,
    verified: bool,
    verifier: (optional principal),
    generation-data: (string-ascii 200)
  }
)

;; Credit trading history
(define-map trading-records
  uint
  {
    seller: principal,
    buyer: principal,
    amount: uint,
    price-per-credit: uint,
    traded-at: uint,
    status: uint ;; 0=pending, 1=completed, 2=cancelled
  }
)

;; Panel ownership tracking
(define-data-var panel-counter uint u0)
(define-data-var trade-counter uint u0)

;; Credit redemption tracking
(define-map credit-redemptions
  { user: principal, redemption-id: uint }
  {
    amount: uint,
    redeemed-at: uint,
    energy-consumed: uint,
    carbon-offset: uint
  }
)

(define-data-var redemption-counter uint u0)

;; private functions
(define-private (is-panel-owner (panel-id uint) (sender principal))
  (match (map-get? solar-panels panel-id)
    panel (is-eq (get owner panel) sender)
    false
  )
)

(define-private (panel-exists (panel-id uint))
  (is-some (map-get? solar-panels panel-id))
)

(define-private (increment-panel-counter)
  (let ((current-count (var-get panel-counter)))
    (var-set panel-counter (+ current-count u1))
    (+ current-count u1)
  )
)

(define-private (increment-trade-counter)
  (let ((current-count (var-get trade-counter)))
    (var-set trade-counter (+ current-count u1))
    (+ current-count u1)
  )
)

(define-private (calculate-generation-credits (capacity uint) (hours uint) (efficiency uint))
  ;; Calculate credits based on capacity, hours, and efficiency
  ;; Formula: (capacity * hours * efficiency) / 100
  (/ (* (* capacity hours) efficiency) u100)
)

;; public functions

;; Register a solar panel
(define-public (register-panel (capacity uint) (location (string-ascii 100)) (efficiency-rating uint))
  (let ((panel-id (increment-panel-counter)))
    (asserts! (> capacity u0) ERR_INVALID_AMOUNT)
    (asserts! (<= efficiency-rating u100) ERR_INVALID_AMOUNT)
    
    (map-set solar-panels panel-id {
      owner: tx-sender,
      capacity: capacity,
      location: location,
      status: u1, ;; active
      total-generation: u0,
      last-generation-block: block-height,
      efficiency-rating: efficiency-rating,
      installation-date: block-height
    })
    
    (ok panel-id)
  )
)

;; Mint energy credits for generation
(define-public (mint-credits (amount uint) (panel-id uint) (generation-data (string-ascii 200)))
  (let (
    (panel (unwrap! (map-get? solar-panels panel-id) ERR_NOT_FOUND))
    (current-balance (default-to u0 (map-get? credit-balances tx-sender)))
  )
    (asserts! (is-panel-owner panel-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status panel) u1) ERR_PANEL_NOT_ACTIVE)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    ;; Record generation
    (map-set generation-records 
      { panel-id: panel-id, block-height: block-height }
      {
        amount: amount,
        verified: false,
        verifier: none,
        generation-data: generation-data
      }
    )
    
    ;; Update credit balance
    (map-set credit-balances tx-sender (+ current-balance amount))
    
    ;; Update panel total generation
    (map-set solar-panels panel-id 
      (merge panel { 
        total-generation: (+ (get total-generation panel) amount),
        last-generation-block: block-height
      })
    )
    
    ;; Update total credits minted
    (var-set total-credits-minted (+ (var-get total-credits-minted) amount))
    
    (ok true)
  )
)

;; Transfer credits between users
(define-public (transfer-credits (amount uint) (recipient principal))
  (let (
    (sender-balance (default-to u0 (map-get? credit-balances tx-sender)))
    (recipient-balance (default-to u0 (map-get? credit-balances recipient)))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= sender-balance amount) ERR_INSUFFICIENT_BALANCE)
    
    ;; Update balances
    (map-set credit-balances tx-sender (- sender-balance amount))
    (map-set credit-balances recipient (+ recipient-balance amount))
    
    (ok true)
  )
)

;; Create a trade offer
(define-public (create-trade-offer (amount uint) (price-per-credit uint))
  (let (
    (trade-id (increment-trade-counter))
    (sender-balance (default-to u0 (map-get? credit-balances tx-sender)))
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> price-per-credit u0) ERR_INVALID_AMOUNT)
    (asserts! (>= sender-balance amount) ERR_INSUFFICIENT_BALANCE)
    
    ;; Create trading record
    (map-set trading-records trade-id {
      seller: tx-sender,
      buyer: tx-sender, ;; Will be updated when trade is executed
      amount: amount,
      price-per-credit: price-per-credit,
      traded-at: block-height,
      status: u0 ;; pending
    })
    
    (ok trade-id)
  )
)

;; Execute a trade
(define-public (execute-trade (trade-id uint))
  (let (
    (trade (unwrap! (map-get? trading-records trade-id) ERR_NOT_FOUND))
    (seller-balance (default-to u0 (map-get? credit-balances (get seller trade))))
    (buyer-balance (default-to u0 (map-get? credit-balances tx-sender)))
    (total-cost (* (get amount trade) (get price-per-credit trade)))
  )
    (asserts! (is-eq (get status trade) u0) ERR_INVALID_AMOUNT) ;; must be pending
    (asserts! (not (is-eq tx-sender (get seller trade))) ERR_UNAUTHORIZED) ;; can't buy from self
    (asserts! (>= seller-balance (get amount trade)) ERR_INSUFFICIENT_BALANCE)
    
    ;; Transfer STX payment (simplified - in real implementation would use STX transfer)
    ;; Transfer credits
    (map-set credit-balances (get seller trade) (- seller-balance (get amount trade)))
    (map-set credit-balances tx-sender (+ buyer-balance (get amount trade)))
    
    ;; Update trade record
    (map-set trading-records trade-id 
      (merge trade { buyer: tx-sender, status: u1, traded-at: block-height })
    )
    
    (ok true)
  )
)

;; Redeem credits for energy consumption
(define-public (redeem-credits (amount uint) (energy-consumed uint))
  (let (
    (sender-balance (default-to u0 (map-get? credit-balances tx-sender)))
    (redemption-id (var-get redemption-counter))
    (carbon-offset (/ energy-consumed u2)) ;; Simplified calculation
  )
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= sender-balance amount) ERR_INSUFFICIENT_BALANCE)
    
    ;; Update balance
    (map-set credit-balances tx-sender (- sender-balance amount))
    
    ;; Record redemption
    (map-set credit-redemptions 
      { user: tx-sender, redemption-id: redemption-id }
      {
        amount: amount,
        redeemed-at: block-height,
        energy-consumed: energy-consumed,
        carbon-offset: carbon-offset
      }
    )
    
    (var-set redemption-counter (+ redemption-id u1))
    
    (ok { redeemed: amount, carbon-offset: carbon-offset })
  )
)

;; Verify generation record (for trusted verifiers)
(define-public (verify-generation (panel-id uint) (block-height-ref uint))
  (let (
    (record-key { panel-id: panel-id, block-height: block-height-ref })
    (record (unwrap! (map-get? generation-records record-key) ERR_NOT_FOUND))
  )
    ;; In a real implementation, only authorized verifiers could call this
    (asserts! (not (get verified record)) ERR_ALREADY_EXISTS)
    
    (map-set generation-records record-key 
      (merge record { verified: true, verifier: (some tx-sender) })
    )
    
    (ok true)
  )
)

;; Update panel status (owner only)
(define-public (update-panel-status (panel-id uint) (new-status uint))
  (let ((panel (unwrap! (map-get? solar-panels panel-id) ERR_NOT_FOUND)))
    (asserts! (is-panel-owner panel-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= new-status u3) ERR_INVALID_AMOUNT)
    
    (map-set solar-panels panel-id (merge panel { status: new-status }))
    
    (ok true)
  )
)

;; read-only functions

;; Get credit balance
(define-read-only (get-credit-balance (user principal))
  (default-to u0 (map-get? credit-balances user))
)

;; Get panel details
(define-read-only (get-panel (panel-id uint))
  (map-get? solar-panels panel-id)
)

;; Get generation record
(define-read-only (get-generation-record (panel-id uint) (block-height-ref uint))
  (map-get? generation-records { panel-id: panel-id, block-height: block-height-ref })
)

;; Get trade details
(define-read-only (get-trade (trade-id uint))
  (map-get? trading-records trade-id)
)

;; Get total credits in circulation
(define-read-only (get-total-credits)
  (var-get total-credits-minted)
)

;; Get exchange rate
(define-read-only (get-exchange-rate)
  (var-get credit-exchange-rate)
)

;; Get panel count
(define-read-only (get-total-panels)
  (var-get panel-counter)
)

;; Calculate carbon offset for credits
(define-read-only (calculate-carbon-offset (credits uint))
  ;; Simplified: 1 credit = 0.5 kg CO2 offset
  (/ credits u2)
)

;; Get redemption details
(define-read-only (get-redemption (user principal) (redemption-id uint))
  (map-get? credit-redemptions { user: user, redemption-id: redemption-id })
)
