;; PrimeRise - Enhanced Decentralized Storage Infrastructure with Adaptive Sharding

;; Error Constants
(define-constant ERR_NOT_AUTHORIZED (err u1000))
(define-constant ERR_STORAGE_UNIT_NOT_FOUND (err u1001))
(define-constant ERR_INVALID_PERCENTAGE (err u1002))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u1003))
(define-constant ERR_INVALID_IDENTIFIER (err u1004))
(define-constant ERR_INVALID_TIER_TYPE (err u1005))
(define-constant ERR_PARENT_UNIT_NOT_FOUND (err u1006))
(define-constant ERR_INVALID_PRICE (err u1007))
(define-constant ERR_CONTRACT_PAUSED (err u1008))
(define-constant ERR_STORAGE_UNIT_INACTIVE (err u1009))
(define-constant ERR_DUPLICATE_IDENTIFIER (err u1010))
(define-constant ERR_REVENUE_SHARE_MISMATCH (err u1011))

;; Contract variables
(define-data-var contract_owner principal tx-sender)
(define-data-var platform_fee_rate uint u250) ;; 2.5% (250/10000)
(define-data-var next_storage_unit_id uint u1)
(define-data-var contract_paused bool false)
(define-data-var min_storage_price uint u1000) ;; Minimum price in microSTX

;; Storage tier types
(define-constant TIER_HOT u1)
(define-constant TIER_WARM u2)
(define-constant TIER_COLD u3)

;; Storage unit status
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_INACTIVE u2)

;; Storage Unit Structure (Enhanced)
(define-map storage_units
  { storage_unit_id: uint }
  {
    provider: principal,
    identifier: (string-ascii 64),
    parent_unit: (optional uint),
    deployment_time: uint,
    tier_type: uint,
    total_revenue: uint,
    status: uint,
    metadata_hash: (optional (string-ascii 64))
  }
)

;; Storage Pricing (Enhanced)
(define-map storage_pricing
  { storage_unit_id: uint }
  { 
    price: uint, 
    sales: uint,
    last_updated: uint
  }
)

;; Revenue splits for linked storage units (Enhanced)
(define-map revenue_shares
  { storage_unit_id: uint, recipient: principal }
  { 
    percentage: uint,
    total_earned: uint
  }
)

;; Track unique identifiers to prevent duplicates
(define-map identifier_registry
  { identifier: (string-ascii 64) }
  { storage_unit_id: uint, active: bool }
)

;; Provider statistics
(define-map provider_stats
  { provider: principal }
  {
    total_units: uint,
    total_revenue: uint,
    reputation_score: uint
  }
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

(define-private (is_contract_active)
  (not (var-get contract_paused))
)

(define-private (update_provider_stats (provider principal) (revenue uint))
  (let
    (
      (current_stats (default-to 
        { total_units: u0, total_revenue: u0, reputation_score: u100 }
        (map-get? provider_stats { provider: provider })
      ))
    )
    (map-set provider_stats
      { provider: provider }
      {
        total_units: (+ (get total_units current_stats) u1),
        total_revenue: (+ (get total_revenue current_stats) revenue),
        reputation_score: (get reputation_score current_stats)
      }
    )
  )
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

(define-public (pause_contract)
  (begin
    (asserts! (is-eq tx-sender (var-get contract_owner)) ERR_NOT_AUTHORIZED)
    (var-set contract_paused true)
    (ok true)
  )
)

(define-public (unpause_contract)
  (begin
    (asserts! (is-eq tx-sender (var-get contract_owner)) ERR_NOT_AUTHORIZED)
    (var-set contract_paused false)
    (ok true)
  )
)

(define-public (set_min_storage_price (new_min uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract_owner)) ERR_NOT_AUTHORIZED)
    (var-set min_storage_price new_min)
    (ok true)
  )
)

(define-public (transfer_ownership (new_owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract_owner)) ERR_NOT_AUTHORIZED)
    (var-set contract_owner new_owner)
    (ok true)
  )
)

;; Core Functions
(define-public (deploy_storage_unit 
  (identifier (string-ascii 64))
  (tier_type uint)
  (metadata_hash (optional (string-ascii 64)))
)
  (let
    (
      (storage_unit_id (var-get next_storage_unit_id))
    )
    ;; Validations
    (asserts! (is_contract_active) ERR_CONTRACT_PAUSED)
    (asserts! (> (len identifier) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (<= (len identifier) u64) ERR_INVALID_IDENTIFIER)
    (asserts! (is_valid_tier_type tier_type) ERR_INVALID_TIER_TYPE)
    (asserts! (is-none (map-get? identifier_registry { identifier: identifier })) ERR_DUPLICATE_IDENTIFIER)
    
    ;; Register identifier
    (map-set identifier_registry
      { identifier: identifier }
      { storage_unit_id: storage_unit_id, active: true }
    )
    
    ;; Create storage unit
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      {
        provider: tx-sender,
        identifier: identifier,
        parent_unit: none,
        deployment_time: burn-block-height,
        tier_type: tier_type,
        total_revenue: u0,
        status: STATUS_ACTIVE,
        metadata_hash: metadata_hash
      }
    )
    
    ;; Set initial revenue share (100% to provider)
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: tx-sender }
      { percentage: u100, total_earned: u0 }
    )
    
    ;; Update provider stats
    (update_provider_stats tx-sender u0)
    
    ;; Update next storage unit ID
    (var-set next_storage_unit_id (+ storage_unit_id u1))
    (ok storage_unit_id)
  )
)

(define-public (deploy_linked_storage_unit
  (parent_id uint)
  (identifier (string-ascii 64))
  (provider_share uint)
  (metadata_hash (optional (string-ascii 64)))
)
  (let
    (
      (storage_unit_id (var-get next_storage_unit_id))
      (parent_unit (unwrap! (map-get? storage_units { storage_unit_id: parent_id }) ERR_PARENT_UNIT_NOT_FOUND))
      (parent_share (- u100 provider_share))
    )
    ;; Validations
    (asserts! (is_contract_active) ERR_CONTRACT_PAUSED)
    (asserts! (> (len identifier) u0) ERR_INVALID_IDENTIFIER)
    (asserts! (<= (len identifier) u64) ERR_INVALID_IDENTIFIER)
    (asserts! (is_valid_percentage provider_share) ERR_INVALID_PERCENTAGE)
    (asserts! (< provider_share u100) ERR_INVALID_PERCENTAGE) ;; Must leave some for parent
    (asserts! (is-eq (get status parent_unit) STATUS_ACTIVE) ERR_STORAGE_UNIT_INACTIVE)
    (asserts! (is-none (map-get? identifier_registry { identifier: identifier })) ERR_DUPLICATE_IDENTIFIER)
    
    ;; Register identifier
    (map-set identifier_registry
      { identifier: identifier }
      { storage_unit_id: storage_unit_id, active: true }
    )
    
    ;; Create linked storage unit
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      {
        provider: tx-sender,
        identifier: identifier,
        parent_unit: (some parent_id),
        deployment_time: burn-block-height,
        tier_type: (get tier_type parent_unit),
        total_revenue: u0,
        status: STATUS_ACTIVE,
        metadata_hash: metadata_hash
      }
    )
    
    ;; Set revenue shares
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: tx-sender }
      { percentage: provider_share, total_earned: u0 }
    )
    
    (map-set revenue_shares
      { storage_unit_id: storage_unit_id, recipient: (get provider parent_unit) }
      { percentage: parent_share, total_earned: u0 }
    )
    
    ;; Update provider stats
    (update_provider_stats tx-sender u0)
    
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
    ;; Validations
    (asserts! (is_contract_active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq tx-sender (get provider storage_unit)) ERR_NOT_AUTHORIZED)
    (asserts! (>= price (var-get min_storage_price)) ERR_INVALID_PRICE)
    (asserts! (is-eq (get status storage_unit) STATUS_ACTIVE) ERR_STORAGE_UNIT_INACTIVE)
    
    ;; Set price
    (map-set storage_pricing
      { storage_unit_id: storage_unit_id }
      { 
        price: price, 
        sales: (default-to u0 (get sales (map-get? storage_pricing { storage_unit_id: storage_unit_id }))),
        last_updated: burn-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (deactivate_storage_unit (storage_unit_id uint))
  (let
    (
      (storage_unit (unwrap! (map-get? storage_units { storage_unit_id: storage_unit_id }) ERR_STORAGE_UNIT_NOT_FOUND))
    )
    ;; Only provider can deactivate
    (asserts! (is-eq tx-sender (get provider storage_unit)) ERR_NOT_AUTHORIZED)
    
    ;; Update status
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      (merge storage_unit { status: STATUS_INACTIVE })
    )
    
    ;; Update identifier registry
    (map-set identifier_registry
      { identifier: (get identifier storage_unit) }
      { storage_unit_id: storage_unit_id, active: false }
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
    ;; Validations
    (asserts! (is_contract_active) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get status storage_unit) STATUS_ACTIVE) ERR_STORAGE_UNIT_INACTIVE)
    (asserts! (> price u0) ERR_INVALID_PRICE)
    
    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? fee_amount tx-sender (var-get contract_owner)))
    
    ;; Distribute remaining amount based on revenue shares
    (let
      (
        (provider_share (default-to { percentage: u100, total_earned: u0 } 
          (map-get? revenue_shares { storage_unit_id: storage_unit_id, recipient: (get provider storage_unit) })))
        (provider_amount (/ (* net_amount (get percentage provider_share)) u100))
      )
      ;; Transfer to provider and update their earnings
      (try! (stx-transfer? provider_amount tx-sender (get provider storage_unit)))
      (map-set revenue_shares
        { storage_unit_id: storage_unit_id, recipient: (get provider storage_unit) }
        { 
          percentage: (get percentage provider_share), 
          total_earned: (+ (get total_earned provider_share) provider_amount)
        }
      )
      
      ;; If there's a parent unit, transfer remaining to parent provider
      (match (get parent_unit storage_unit)
        parent_id
          (let
            (
              (parent_unit_data (unwrap-panic (map-get? storage_units { storage_unit_id: parent_id })))
              (parent_amount (- net_amount provider_amount))
              (parent_share (default-to { percentage: u0, total_earned: u0 }
                (map-get? revenue_shares { storage_unit_id: storage_unit_id, recipient: (get provider parent_unit_data) })))
            )
            (if (> parent_amount u0)
              (begin
                (try! (stx-transfer? parent_amount tx-sender (get provider parent_unit_data)))
                (map-set revenue_shares
                  { storage_unit_id: storage_unit_id, recipient: (get provider parent_unit_data) }
                  { 
                    percentage: (get percentage parent_share), 
                    total_earned: (+ (get total_earned parent_share) parent_amount)
                  }
                )
              )
              true
            )
          )
        true
      )
    )
    
    ;; Update sales count and pricing
    (map-set storage_pricing
      { storage_unit_id: storage_unit_id }
      { 
        price: price,
        sales: (+ (get sales pricing) u1),
        last_updated: (get last_updated pricing)
      }
    )
    
    ;; Update total revenue for storage unit
    (map-set storage_units
      { storage_unit_id: storage_unit_id }
      (merge storage_unit { total_revenue: (+ (get total_revenue storage_unit) price) })
    )
    
    ;; Update provider stats
    (let
      (
        (current_stats (default-to 
          { total_units: u0, total_revenue: u0, reputation_score: u100 }
          (map-get? provider_stats { provider: (get provider storage_unit) })
        ))
      )
      (map-set provider_stats
        { provider: (get provider storage_unit) }
        (merge current_stats { total_revenue: (+ (get total_revenue current_stats) price) })
      )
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

(define-read-only (get_provider_stats (provider principal))
  (map-get? provider_stats { provider: provider })
)

(define-read-only (is_identifier_available (identifier (string-ascii 64)))
  (is-none (map-get? identifier_registry { identifier: identifier }))
)

(define-read-only (get_contract_status)
  {
    paused: (var-get contract_paused),
    min_price: (var-get min_storage_price),
    platform_fee: (var-get platform_fee_rate),
    next_id: (var-get next_storage_unit_id)
  }
)

(define-read-only (get_storage_unit_by_identifier (identifier (string-ascii 64)))
  (match (map-get? identifier_registry { identifier: identifier })
    registry_entry (get_storage_unit (get storage_unit_id registry_entry))
    none
  )
)