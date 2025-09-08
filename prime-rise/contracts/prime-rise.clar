;; PrimeRise - Decentralized Storage Infrastructure with Adaptive Sharding

;; Error Constants
(define-constant ERR_NOT_AUTHORIZED (err u1000))
(define-constant ERR_STORAGE_UNIT_NOT_FOUND (err u1001))
(define-constant ERR_INVALID_PERCENTAGE (err u1002))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u1003))
(define-constant ERR_INVALID_IDENTIFIER (err u1004))
(define-constant ERR_INVALID_TIER_TYPE (err u1005))
(define-constant ERR_PARENT_UNIT_NOT_FOUND (err u1006))

;; Contract variables
(define-data-var contract_owner principal tx-sender)
(define-data-var platform_fee_rate uint u250) ;; 2.5% (250/10000)
(define-data-var next_storage_unit_id uint u1)

;; Storage tier types
(define-constant TIER_HOT u1)
(define-constant TIER_WARM u2)
(define-constant TIER_COLD u3)

;; Storage Unit Structure
(define-map storage_units
  { storage_unit_id: uint }
  {
    provider: principal,
    identifier: (string-ascii 64),
    parent_unit: (optional uint),
    deployment_time: uint,
    tier_type: uint,
    total_revenue: uint
  }
)

;; Storage Pricing
(define-map storage_pricing
  { storage_unit_id: uint }
  { price: uint, sales: uint }
)

;; Revenue splits for linked storage units
(define-map revenue_shares
  { storage_unit_id: uint, recipient: principal }
  { percentage: uint }
)

;; Helper Functions
(define-private (is_valid_tier_type (tier_type uint))
  (and (>= tier_type TIER_HOT) (<= tier_type TIER_COLD))
)

(define-private (is_valid_percentage (percentage uint))
  (and (>= percentage u1) (<= percentage u100))
)

(define-private (calculate_platform_fee (amount uint))
  (/ (* amount (var-get platform_fee_rate)) u10000)
)

;; Admin Functions
(define-public (set_platform_fee (new_fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract_owner)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new_fee u1000) ERR_INVALID_PERCENTAGE) ;; Max 10%
    (var-set platform_fee_rate new_fee)
    (ok true)
  )
)

;; Core Functions
(define-public (deploy_storage_unit 
  (identifier (string-ascii 64))
  (tier_type uint)
)
  (let
    (
      (storage_unit_id (var-get next_storage_unit_id))
    )
    ;; Validations
    (asserts! (> (len identifier) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (<= (len identifier) u64) ERR_INVALID_IDENTIFIER)
    (asserts! (is_valid_tier_type tier_type) ERR_INVALID_TIER_TYPE)
    
    ;; Create storage unit
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      {
        provider: tx-sender,
        identifier: identifier,
        parent_unit: none,
        deployment_time: burn-block-height,
        tier_type: tier_type,
        total_revenue: u0
      }
    )
    
    ;; Set initial revenue share (100% to provider)
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: tx-sender }
      { percentage: u100 }
    )
    
    ;; Update next storage unit ID
    (var-set next_storage_unit_id (+ storage_unit_id u1))
    (ok storage_unit_id)
  )
)

(define-public (deploy_linked_storage_unit
  (parent_id uint)
  (identifier (string-ascii 64))
  (provider_share uint)
)
  (let
    (
      (storage_unit_id (var-get next_storage_unit_id))
      (parent_unit (unwrap! (map-get? storage_units { storage_unit_id: parent_id }) ERR_PARENT_UNIT_NOT_FOUND))
      (parent_share (- u100 provider_share))
    )
    ;; Validations
    (asserts! (> (len identifier) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (<= (len identifier) u64) ERR_INVALID_IDENTIFIER)
    (asserts! (is_valid_percentage provider_share) ERR_INVALID_PERCENTAGE)
    (asserts! (< provider_share u100) ERR_INVALID_PERCENTAGE) ;; Must leave some for parent
    
    ;; Create linked storage unit
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      {
        provider: tx-sender,
        identifier: identifier,
        parent_unit: (some parent_id),
        deployment_time: burn-block-height,
        tier_type: (get tier_type parent_unit),
        total_revenue: u0
      }
    )
    
    ;; Set revenue shares
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: tx-sender }
      { percentage: provider_share }
    )
    
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: (get provider parent_unit) }
      { percentage: parent_share }
    )
    
    ;; Update next storage unit ID
    (var-set next_storage_unit_id (+ storage_unit_id u1))
    (ok storage_unit_id)
  )
)

(define-public (set_storage_price
  (storage_unit_id uint)
  (price uint)
)
  (let
    (
      (storage_unit (unwrap! (map-get? storage_units { storage_unit_id: storage_unit_id }) ERR_STORAGE_UNIT_NOT_FOUND))
    )
    ;; Only provider can set price
    (asserts! (is-eq tx-sender (get provider storage_unit)) ERR_NOT_AUTHORIZED)
    
    ;; Set price
    (map-set storage_pricing
      { storage_unit_id: storage_unit_id }
      { 
        price: price, 
        sales: (default-to u0 (get sales (map-get? storage_pricing { storage_unit_id: storage_unit_id })))
      }
    )
    
    (ok true)
  )
)

(define-public (purchase_storage
  (storage_unit_id uint)
)
  (let
    (
      (storage_unit (unwrap! (map-get? storage_units { storage_unit_id: storage_unit_id }) ERR_STORAGE_UNIT_NOT_FOUND))
      (pricing (unwrap! (map-get? storage_pricing { storage_unit_id: storage_unit_id }) ERR_STORAGE_UNIT_NOT_FOUND))
      (price (get price pricing))
      (fee_amount (calculate_platform_fee price))
      (net_amount (- price fee_amount))
    )
    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? fee_amount tx-sender (var-get contract_owner)))
    
    ;; Distribute remaining amount based on revenue shares
    (let
      (
        (provider_share (default-to { percentage: u100 } 
          (map-get? revenue_shares { storage_unit_id: storage_unit_id, recipient: (get provider storage_unit) })))
        (provider_amount (/ (* net_amount (get percentage provider_share)) u100))
      )
      ;; Transfer to provider
      (try! (stx-transfer? provider_amount tx-sender (get provider storage_unit)))
      
      ;; If there's a parent unit, transfer remaining to parent provider
      (match (get parent_unit storage_unit)
        parent_id
          (let
            (
              (parent_unit_data (unwrap-panic (map-get? storage_units { storage_unit_id: parent_id })))
              (parent_amount (- net_amount provider_amount))
            )
            (if (> parent_amount u0)
              (try! (stx-transfer? parent_amount tx-sender (get provider parent_unit_data)))
              true
            )
          )
        true
      )
    )
    
    ;; Update sales count
    (map-set storage_pricing
      { storage_unit_id: storage_unit_id }
      { 
        price: price,
        sales: (+ (get sales pricing) u1)
      }
    )
    
    ;; Update total revenue
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      (merge storage_unit { total_revenue: (+ (get total_revenue storage_unit) price) })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get_storage_unit (storage_unit_id uint))
  (map-get? storage_units { storage_unit_id: storage_unit_id })
)

(define-read-only (get_storage_price (storage_unit_id uint))
  (map-get? storage_pricing { storage_unit_id: storage_unit_id })
)

(define-read-only (get_revenue_share (storage_unit_id uint) (recipient principal))
  (map-get? revenue_shares { storage_unit_id: storage_unit_id, recipient: recipient })
)

(define-read-only (get_platform_fee)
  (var-get platform_fee_rate)
)

(define-read-only (get_next_storage_unit_id)
  (var-get next_storage_unit_id)
)

(define-read-only (get_contract_owner)
  (var-get contract_owner)
)