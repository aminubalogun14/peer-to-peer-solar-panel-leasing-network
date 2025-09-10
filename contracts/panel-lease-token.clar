;; panel-lease-token
;; Smart contract for managing solar panel leasing agreements and payments

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_LEASE_ACTIVE (err u409))
(define-constant ERR_LEASE_EXPIRED (err u410))
(define-constant ERR_INSUFFICIENT_FUNDS (err u412))
(define-constant ERR_INVALID_PANEL (err u403))
(define-constant ERR_ALREADY_LEASED (err u411))

;; Lease status constants
(define-constant LEASE_PENDING u0)
(define-constant LEASE_ACTIVE u1)
(define-constant LEASE_COMPLETED u2)
(define-constant LEASE_CANCELLED u3)
(define-constant LEASE_EXPIRED u4)

;; Panel status constants
(define-constant PANEL_AVAILABLE u0)
(define-constant PANEL_LEASED u1)
(define-constant PANEL_MAINTENANCE u2)
(define-constant PANEL_INACTIVE u3)

;; data vars
(define-data-var panel-counter uint u0)
(define-data-var lease-counter uint u0)
(define-data-var platform-fee-percentage uint u300) ;; 3% platform fee

;; Panel registry for leasing
(define-map lease-panels
  uint
  {
    owner: principal,
    capacity: uint,
    location: (string-ascii 100),
    lease-rate: uint, ;; STX per month
    status: uint,
    total-leases: uint,
    total-earnings: uint,
    created-at: uint,
    last-maintenance: uint
  }
)

;; Lease agreements
(define-map lease-agreements
  uint
  {
    panel-id: uint,
    lessee: principal,
    lessor: principal,
    monthly-rate: uint,
    duration-months: uint,
    start-block: uint,
    end-block: uint,
    status: uint,
    payments-made: uint,
    total-paid: uint,
    auto-renewal: bool
  }
)

;; Payment history
(define-map lease-payments
  { lease-id: uint, payment-id: uint }
  {
    amount: uint,
    paid-at: uint,
    month-covered: uint,
    late-fee: uint
  }
)

;; Panel performance metrics
(define-map panel-performance
  { panel-id: uint, month: uint }
  {
    energy-generated: uint,
    uptime-percentage: uint,
    efficiency-rating: uint,
    maintenance-events: uint
  }
)

;; Lease deposits (security deposits)
(define-map lease-deposits
  uint
  {
    lessee: principal,
    amount: uint,
    deposited-at: uint,
    refunded: bool,
    refund-amount: uint
  }
)

;; Payment tracking
(define-data-var payment-counter uint u0)

;; private functions
(define-private (is-panel-owner (panel-id uint) (sender principal))
  (match (map-get? lease-panels panel-id)
    panel (is-eq (get owner panel) sender)
    false
  )
)

(define-private (is-lease-participant (lease-id uint) (sender principal))
  (match (map-get? lease-agreements lease-id)
    lease (or 
      (is-eq (get lessee lease) sender)
      (is-eq (get lessor lease) sender)
    )
    false
  )
)

(define-private (increment-panel-counter)
  (let ((current-count (var-get panel-counter)))
    (var-set panel-counter (+ current-count u1))
    (+ current-count u1)
  )
)

(define-private (increment-lease-counter)
  (let ((current-count (var-get lease-counter)))
    (var-set lease-counter (+ current-count u1))
    (+ current-count u1)
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-percentage)) u10000)
)

(define-private (blocks-per-month)
  ;; Approximate blocks per month (assuming ~10 min per block)
  u4320 ;; 30 days * 24 hours * 6 blocks per hour
)

;; public functions

;; Register panel for leasing
(define-public (register-panel (capacity uint) (location (string-ascii 100)) (lease-rate uint))
  (let ((panel-id (increment-panel-counter)))
    (asserts! (> capacity u0) ERR_INVALID_AMOUNT)
    (asserts! (> lease-rate u0) ERR_INVALID_AMOUNT)
    
    (map-set lease-panels panel-id {
      owner: tx-sender,
      capacity: capacity,
      location: location,
      lease-rate: lease-rate,
      status: PANEL_AVAILABLE,
      total-leases: u0,
      total-earnings: u0,
      created-at: block-height,
      last-maintenance: block-height
    })
    
    (ok panel-id)
  )
)

;; Create lease agreement
(define-public (create-lease (panel-id uint) (duration-months uint) (auto-renewal bool))
  (let (
    (panel (unwrap! (map-get? lease-panels panel-id) ERR_NOT_FOUND))
    (lease-id (increment-lease-counter))
    (monthly-rate (get lease-rate panel))
    (deposit-amount (* monthly-rate u2)) ;; 2 months deposit
    (end-block (+ block-height (* duration-months (blocks-per-month))))
  )
    (asserts! (is-eq (get status panel) PANEL_AVAILABLE) ERR_ALREADY_LEASED)
    (asserts! (> duration-months u0) ERR_INVALID_AMOUNT)
    (asserts! (not (is-panel-owner panel-id tx-sender)) ERR_UNAUTHORIZED) ;; Can't lease own panel
    
    ;; Transfer deposit to contract
    (unwrap! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)) ERR_INSUFFICIENT_FUNDS)
    
    ;; Create lease agreement
    (map-set lease-agreements lease-id {
      panel-id: panel-id,
      lessee: tx-sender,
      lessor: (get owner panel),
      monthly-rate: monthly-rate,
      duration-months: duration-months,
      start-block: block-height,
      end-block: end-block,
      status: LEASE_PENDING,
      payments-made: u0,
      total-paid: u0,
      auto-renewal: auto-renewal
    })
    
    ;; Record deposit
    (map-set lease-deposits lease-id {
      lessee: tx-sender,
      amount: deposit-amount,
      deposited-at: block-height,
      refunded: false,
      refund-amount: u0
    })
    
    ;; Update panel status
    (map-set lease-panels panel-id (merge panel { status: PANEL_LEASED }))
    
    (ok lease-id)
  )
)

;; Activate lease (lessor approval)
(define-public (activate-lease (lease-id uint))
  (let (
    (lease (unwrap! (map-get? lease-agreements lease-id) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get lessor lease)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status lease) LEASE_PENDING) ERR_LEASE_ACTIVE)
    
    ;; Activate lease
    (map-set lease-agreements lease-id (merge lease { status: LEASE_ACTIVE }))
    
    ;; Update panel lease count
    (let ((panel (unwrap! (map-get? lease-panels (get panel-id lease)) ERR_NOT_FOUND)))
      (map-set lease-panels (get panel-id lease) 
        (merge panel { total-leases: (+ (get total-leases panel) u1) })
      )
    )
    
    (ok true)
  )
)

;; Make lease payment
(define-public (pay-lease (lease-id uint) (month-covered uint))
  (let (
    (lease (unwrap! (map-get? lease-agreements lease-id) ERR_NOT_FOUND))
    (payment-id (var-get payment-counter))
    (monthly-rate (get monthly-rate lease))
    (platform-fee (calculate-platform-fee monthly-rate))
    (lessor-payment (- monthly-rate platform-fee))
  )
    (asserts! (is-eq tx-sender (get lessee lease)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status lease) LEASE_ACTIVE) ERR_LEASE_EXPIRED)
    (asserts! (<= block-height (get end-block lease)) ERR_LEASE_EXPIRED)
    
    ;; Transfer payment to lessor
    (unwrap! (stx-transfer? lessor-payment tx-sender (get lessor lease)) ERR_INSUFFICIENT_FUNDS)
    
    ;; Record payment
    (map-set lease-payments 
      { lease-id: lease-id, payment-id: payment-id }
      {
        amount: monthly-rate,
        paid-at: block-height,
        month-covered: month-covered,
        late-fee: u0
      }
    )
    
    ;; Update lease payment tracking
    (map-set lease-agreements lease-id 
      (merge lease { 
        payments-made: (+ (get payments-made lease) u1),
        total-paid: (+ (get total-paid lease) monthly-rate)
      })
    )
    
    ;; Update panel earnings
    (let ((panel (unwrap! (map-get? lease-panels (get panel-id lease)) ERR_NOT_FOUND)))
      (map-set lease-panels (get panel-id lease) 
        (merge panel { total-earnings: (+ (get total-earnings panel) lessor-payment) })
      )
    )
    
    (var-set payment-counter (+ payment-id u1))
    
    (ok { paid: monthly-rate, platform-fee: platform-fee })
  )
)

;; End lease agreement
(define-public (end-lease (lease-id uint))
  (let (
    (lease (unwrap! (map-get? lease-agreements lease-id) ERR_NOT_FOUND))
    (deposit (unwrap! (map-get? lease-deposits lease-id) ERR_NOT_FOUND))
  )
    (asserts! (is-lease-participant lease-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (or 
      (is-eq (get status lease) LEASE_ACTIVE)
      (> block-height (get end-block lease))
    ) ERR_INVALID_AMOUNT)
    
    ;; Update lease status
    (let ((new-status (if (> block-height (get end-block lease)) LEASE_EXPIRED LEASE_COMPLETED)))
      (map-set lease-agreements lease-id (merge lease { status: new-status }))
    )
    
    ;; Return panel to available status
    (let ((panel (unwrap! (map-get? lease-panels (get panel-id lease)) ERR_NOT_FOUND)))
      (map-set lease-panels (get panel-id lease) 
        (merge panel { status: PANEL_AVAILABLE })
      )
    )
    
    ;; Refund deposit (minus any damages)
    (if (not (get refunded deposit))
      (begin
        (unwrap! (as-contract (stx-transfer? (get amount deposit) tx-sender (get lessee lease))) ERR_INSUFFICIENT_FUNDS)
        (map-set lease-deposits lease-id 
          (merge deposit { refunded: true, refund-amount: (get amount deposit) })
        )
      )
      true
    )
    
    (ok true)
  )
)

;; Update panel performance metrics
(define-public (update-performance (panel-id uint) (month uint) (energy-generated uint) (uptime-percentage uint))
  (let ((panel (unwrap! (map-get? lease-panels panel-id) ERR_NOT_FOUND)))
    (asserts! (is-panel-owner panel-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= uptime-percentage u100) ERR_INVALID_AMOUNT)
    
    (map-set panel-performance 
      { panel-id: panel-id, month: month }
      {
        energy-generated: energy-generated,
        uptime-percentage: uptime-percentage,
        efficiency-rating: (/ (* uptime-percentage energy-generated) u1000),
        maintenance-events: u0
      }
    )
    
    (ok true)
  )
)

;; Request lease renewal
(define-public (renew-lease (lease-id uint) (new-duration uint))
  (let (
    (lease (unwrap! (map-get? lease-agreements lease-id) ERR_NOT_FOUND))
    (new-lease-id (increment-lease-counter))
  )
    (asserts! (is-eq tx-sender (get lessee lease)) ERR_UNAUTHORIZED)
    (asserts! (get auto-renewal lease) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status lease) LEASE_ACTIVE) ERR_LEASE_EXPIRED)
    (asserts! (> new-duration u0) ERR_INVALID_AMOUNT)
    
    ;; Create new lease agreement
    (map-set lease-agreements new-lease-id {
      panel-id: (get panel-id lease),
      lessee: (get lessee lease),
      lessor: (get lessor lease),
      monthly-rate: (get monthly-rate lease),
      duration-months: new-duration,
      start-block: (get end-block lease),
      end-block: (+ (get end-block lease) (* new-duration (blocks-per-month))),
      status: LEASE_PENDING,
      payments-made: u0,
      total-paid: u0,
      auto-renewal: (get auto-renewal lease)
    })
    
    ;; End current lease
    (map-set lease-agreements lease-id (merge lease { status: LEASE_COMPLETED }))
    
    (ok new-lease-id)
  )
)

;; Cancel lease (before activation)
(define-public (cancel-lease (lease-id uint))
  (let (
    (lease (unwrap! (map-get? lease-agreements lease-id) ERR_NOT_FOUND))
    (deposit (unwrap! (map-get? lease-deposits lease-id) ERR_NOT_FOUND))
  )
    (asserts! (is-lease-participant lease-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status lease) LEASE_PENDING) ERR_LEASE_ACTIVE)
    
    ;; Cancel lease
    (map-set lease-agreements lease-id (merge lease { status: LEASE_CANCELLED }))
    
    ;; Make panel available again
    (let ((panel (unwrap! (map-get? lease-panels (get panel-id lease)) ERR_NOT_FOUND)))
      (map-set lease-panels (get panel-id lease) 
        (merge panel { status: PANEL_AVAILABLE })
      )
    )
    
    ;; Refund deposit
    (unwrap! (as-contract (stx-transfer? (get amount deposit) tx-sender (get lessee lease))) ERR_INSUFFICIENT_FUNDS)
    (map-set lease-deposits lease-id 
      (merge deposit { refunded: true, refund-amount: (get amount deposit) })
    )
    
    (ok true)
  )
)

;; read-only functions

;; Get panel details
(define-read-only (get-panel (panel-id uint))
  (map-get? lease-panels panel-id)
)

;; Get lease details
(define-read-only (get-lease (lease-id uint))
  (map-get? lease-agreements lease-id)
)

;; Get payment details
(define-read-only (get-payment (lease-id uint) (payment-id uint))
  (map-get? lease-payments { lease-id: lease-id, payment-id: payment-id })
)

;; Get panel performance
(define-read-only (get-performance (panel-id uint) (month uint))
  (map-get? panel-performance { panel-id: panel-id, month: month })
)

;; Get deposit details
(define-read-only (get-deposit (lease-id uint))
  (map-get? lease-deposits lease-id)
)

;; Check if lease is active
(define-read-only (is-lease-active (lease-id uint))
  (match (map-get? lease-agreements lease-id)
    lease (and 
      (is-eq (get status lease) LEASE_ACTIVE)
      (<= block-height (get end-block lease))
    )
    false
  )
)

;; Get total panels
(define-read-only (get-total-panels)
  (var-get panel-counter)
)

;; Get total leases
(define-read-only (get-total-leases)
  (var-get lease-counter)
)

;; Calculate remaining lease time
(define-read-only (get-remaining-lease-blocks (lease-id uint))
  (match (map-get? lease-agreements lease-id)
    lease 
      (if (> (get end-block lease) block-height)
        (ok (- (get end-block lease) block-height))
        (ok u0)
      )
    ERR_NOT_FOUND
  )
)
