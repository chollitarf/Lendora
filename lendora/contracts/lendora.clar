;; DeFi Lending Protocol
;; Allows users to lend and borrow assets with dynamic interest rates
;; based on utilization rates, with liquidation mechanisms to manage risk

;; Define SIP-010 fungible token trait
;; Note: In a real deployment, you would use the actual SIP-010 contract address
;; This example uses a placeholder principal that should be replaced with the actual deployed contract
(define-trait currency-interface
  (
    ;; Transfer from the caller to a new principal
    (transfer (uint principal principal (optional (buff 256))) (response bool uint))
    
    ;; Get the token balance of the specified principal
    (get-balance (principal) (response uint uint))
    
    ;; Get the total supply of the token
    (get-total-supply () (response uint uint))
    
    ;; Get the token name
    (get-name () (response (string-ascii 32) uint))
    
    ;; Get the token symbol
    (get-symbol () (response (string-ascii 32) uint))
    
    ;; Get the token decimals
    (get-decimals () (response uint uint))
    
    ;; Get the URI for token metadata
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  )
)

;; Contract owner
(define-data-var system-administrator principal tx-sender)

;; Constants
(define-constant ERR-NOT-AUTHORIZED u1000)
(define-constant ERR-INVALID-PARAMETER u1001)
(define-constant ERR-CURRENCY-NOT-FOUND u1002)
(define-constant ERR-MARKET-NOT-ACTIVE u1003)
(define-constant ERR-INVALID-CURRENCY-CONTRACT u1004)
(define-constant ERR-AMOUNT-ZERO u1005)
(define-constant ERR-TRANSFER-FAILED u1006)
(define-constant ERR-INSUFFICIENT-BALANCE u1007)
(define-constant ERR-HEALTH-FACTOR-VIOLATION u1008)
(define-constant ERR-NO-DEBT-BALANCE u1009)
(define-constant ERR-NO-DEPOSIT-BALANCE u1010)
(define-constant ERR-POSITION-NOT-LIQUIDATABLE u1011)
(define-constant ERR-CURRENCY-NOT-COLLATERAL u1012)
(define-constant ERR-INSUFFICIENT-COLLATERAL u1013)
(define-constant ERR-REPAY-AMOUNT-EXCEEDS-DEBT u1014)
(define-constant ERR-COLLATERAL-FACTOR-TOO-HIGH u1015)
(define-constant ERR-RESERVE-FACTOR-TOO-HIGH u1016)
(define-constant ERR-INVALID-LIQUIDATION-INCENTIVE u1017)
(define-constant ERR-INVALID-UTILIZATION u1018)

;; Supported asset details
(define-map registered-currencies
  { currency-id: uint }
  {
    label: (string-ascii 32),
    implementation-address: principal,
    active: bool,
    security-ratio: uint,  ;; Out of 10000 (e.g., 7500 = 75%)
    treasury-share: uint,     ;; Out of 10000 (e.g., 1000 = 10%)
    liquidation-premium: uint,  ;; Out of 10000 (e.g., 1100 = 110%)
    floor-rate: uint,          ;; Base interest rate (out of 10000)
    slope-multiplier: uint,         ;; Rate multiplier for utilization (out of 10000)
    jump-multiplier: uint,    ;; Jump multiplier after optimal utilization
    optimal-usage: uint,;; Optimal utilization rate (out of 10000)
    total-supplied: uint,
    total-borrowed: uint,
    last-accrual-timestamp: uint
  }
)

;; Market tokens (represents share of the lending pool)
(define-map share-tokens
  { currency-id: uint }
  {
    label: (string-ascii 45),
    symbol: (string-ascii 33),
    decimal-places: uint,
    metadata-link: (optional (string-utf8 256)),
    total-issued: uint
  }
)

;; User balances of market tokens
(define-map user-holdings
  { currency-id: uint, holder: principal }
  {
    balance: uint,  ;; Market token balance
    serves-as-collateral: bool  ;; Whether this asset is used as collateral
  }
)

;; User borrows
(define-map user-debts
  { currency-id: uint, borrower: principal }
  {
    outstanding-balance: uint,  ;; Amount borrowed plus accrued interest
    accrual-index: uint  ;; Interest index at time of borrow
  }
)

;; Interest rate model data
(define-map interest-tracking
  { currency-id: uint }
  {
    compound-index: uint,  ;; Cumulative interest index (starts at 1e18)
    active-rate: uint,  ;; Current interest rate per block (out of 10000)
    last-update-timestamp: uint  ;; Last block interest was accrued
  }
)

;; Price oracles for assets
(define-map price-sources
  { currency-id: uint }
  {
    oracle-contract: principal,
    normalization-factor: uint,  ;; To normalize decimal places
    stored-price: uint,
    last-update-timestamp: uint
  }
)

;; Protocol configuration
(define-data-var treasury-wallet principal tx-sender)
(define-data-var liquidation-bonus-rate uint u300)  ;; 3%
(define-data-var treasury-fee-rate uint u1000)    ;; 10%
(define-data-var minimum-safety-ratio uint u10000)         ;; 1.0 (scaled by 10000)
(define-data-var liquidation-threshold-ratio uint u8500)      ;; 85%
(define-data-var currency-counter uint u0)

;; Authorization check
(define-private (is-system-administrator)
  (is-eq tx-sender (var-get system-administrator)))

;; Helper function to get the minimum of two uints
(define-private (min-value (x uint) (y uint))
  (if (<= x y) x y))

;; Validate asset ID
(define-private (is-valid-currency-id (currency-id uint))
  (is-some (map-get? registered-currencies { currency-id: currency-id })))

;; Validate uint is within range
(define-private (is-within-range (value uint) (minimum uint) (maximum uint))
  (and (>= value minimum) (<= value maximum)))

;; Validate string length
(define-private (is-valid-string-length (text (string-ascii 32)) (min-length uint) (max-length uint))
  (<= (len text) max-length))

;; Initialize a new lending market for an asset
(define-public (establish-lending-market
                (implementation-address principal)
                (label (string-ascii 32))
                (security-ratio uint)
                (treasury-share uint)
                (liquidation-premium uint)
                (floor-rate uint)
                (slope-multiplier uint)
                (jump-multiplier uint)
                (optimal-usage uint))
  (begin
    ;; Authorize
    (asserts! (is-system-administrator) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate parameters
    (asserts! (is-valid-string-length label u1 u32) (err ERR-INVALID-PARAMETER))
    (asserts! (not (is-eq implementation-address (as-contract tx-sender))) (err ERR-INVALID-PARAMETER))
    (asserts! (< security-ratio u10000) (err ERR-COLLATERAL-FACTOR-TOO-HIGH))
    (asserts! (< treasury-share u5000) (err ERR-RESERVE-FACTOR-TOO-HIGH))
    (asserts! (> liquidation-premium u10000) (err ERR-INVALID-LIQUIDATION-INCENTIVE))
    (asserts! (< optimal-usage u10000) (err ERR-INVALID-UTILIZATION))
    (asserts! (is-within-range floor-rate u0 u10000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range slope-multiplier u0 u100000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range jump-multiplier u0 u1000000) (err ERR-INVALID-PARAMETER))
    
    (let
      ((currency-id (var-get currency-counter))
       (validated-label (if (> (len label) u0) label "Unnamed Asset")))
      
      ;; Create the asset record
      (map-set registered-currencies
        { currency-id: currency-id }
        {
          label: validated-label,
          implementation-address: implementation-address,
          active: true,
          security-ratio: security-ratio,
          treasury-share: treasury-share,
          liquidation-premium: liquidation-premium,
          floor-rate: floor-rate,
          slope-multiplier: slope-multiplier,
          jump-multiplier: jump-multiplier,
          optimal-usage: optimal-usage,
          total-supplied: u0,
          total-borrowed: u0,
          last-accrual-timestamp: block-height
        }
      )
      
      ;; Initialize market tokens
      (map-set share-tokens
        { currency-id: currency-id }
        {
          label: (concat validated-label " Market Token"),
          symbol: (concat "m" validated-label),
          decimal-places: u8,
          metadata-link: none,
          total-issued: u0
        }
      )
      
      ;; Initialize interest rate model
      (map-set interest-tracking
        { currency-id: currency-id }
        {
          compound-index: u1000000000000000000,  ;; 1e18
          active-rate: floor-rate,
          last-update-timestamp: block-height
        }
      )
      
      ;; Increment asset ID counter
      (var-set currency-counter (+ currency-id u1))
      
      (ok currency-id)
    )
  )
)

;; Supply assets to the protocol
(define-public (provide-liquidity (currency-id uint) (currency-contract <currency-interface>) (amount uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((currency-info (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (share-token (unwrap! (map-get? share-tokens { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (holding-record (default-to { balance: u0, serves-as-collateral: false } 
                        (map-get? user-holdings { currency-id: currency-id, holder: tx-sender }))))
      
      ;; Validate
      (asserts! (get active currency-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of currency-contract) (get implementation-address currency-info)) (err ERR-INVALID-CURRENCY-CONTRACT))
      (asserts! (> amount u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (update-interest currency-id))
      
      ;; Calculate market tokens to mint
      (let
        ((exchange-ratio (compute-exchange-ratio currency-id))
         (shares-to-mint (if (is-eq (get total-issued share-token) u0)
                         amount
                         (/ (* amount u1000000000000000000) exchange-ratio))))
        
        ;; Transfer tokens from user to protocol
        ;; Unwrap the result to standardize the error handling
        (unwrap! (contract-call? currency-contract transfer amount tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update market state
        (map-set registered-currencies
          { currency-id: currency-id }
          (merge currency-info { total-supplied: (+ (get total-supplied currency-info) amount) })
        )
        
        ;; Update market token supply
        (map-set share-tokens
          { currency-id: currency-id }
          (merge share-token { total-issued: (+ (get total-issued share-token) shares-to-mint) })
        )
        
        ;; Update user supply balance
        (map-set user-holdings
          { currency-id: currency-id, holder: tx-sender }
          {
            balance: (+ (get balance holding-record) shares-to-mint),
            serves-as-collateral: true
          }
        )
        
        (ok shares-to-mint)
      )
    )
  )
)

;; Withdraw supplied assets
(define-public (withdraw-liquidity (currency-id uint) (currency-contract <currency-interface>) (amount uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((currency-info (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (share-token (unwrap! (map-get? share-tokens { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (holding-record (unwrap! (map-get? user-holdings { currency-id: currency-id, holder: tx-sender })
                               (err ERR-NO-DEPOSIT-BALANCE))))
      
      ;; Validate
      (asserts! (get active currency-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of currency-contract) (get implementation-address currency-info)) (err ERR-INVALID-CURRENCY-CONTRACT))
      (asserts! (> amount u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (update-interest currency-id))
      
      ;; Calculate tokens to withdraw
      (let
        ((exchange-ratio (compute-exchange-ratio currency-id))
         (shares-to-burn (/ (* amount u1000000000000000000) exchange-ratio)))
        
        ;; Validate sufficient balance
        (asserts! (<= shares-to-burn (get balance holding-record)) (err ERR-INSUFFICIENT-BALANCE))
        
        ;; Check that withdrawal maintains health factor
        (asserts! (or (not (get serves-as-collateral holding-record))
                     (>= (get-safety-factor tx-sender) (var-get minimum-safety-ratio)))
                  (err ERR-HEALTH-FACTOR-VIOLATION))
        
        ;; Update market state
        (map-set registered-currencies
          { currency-id: currency-id }
          (merge currency-info { total-supplied: (- (get total-supplied currency-info) amount) })
        )
        
        ;; Update market token supply
        (map-set share-tokens
          { currency-id: currency-id }
          (merge share-token { total-issued: (- (get total-issued share-token) shares-to-burn) })
        )
        
        ;; Update user supply balance
        (map-set user-holdings
          { currency-id: currency-id, holder: tx-sender }
          {
            balance: (- (get balance holding-record) shares-to-burn),
            serves-as-collateral: (get serves-as-collateral holding-record)
          }
        )
        
        ;; Transfer tokens to user
        (as-contract (unwrap! (contract-call? currency-contract transfer amount tx-sender tx-sender none) (err ERR-TRANSFER-FAILED)))
        
        (ok amount)
      )
    )
  )
)

;; Toggle whether an asset is used as collateral
(define-public (toggle-collateral-status (currency-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((holding-record (unwrap! (map-get? user-holdings { currency-id: currency-id, holder: tx-sender })
                               (err ERR-NO-DEPOSIT-BALANCE)))
       (current-collateral-status (get serves-as-collateral holding-record)))
      
      ;; If turning off collateral, check if it would violate health factor
      (if (and current-collateral-status (> (get balance holding-record) u0))
          (asserts! (>= (simulate-safety-factor-without-collateral tx-sender currency-id) 
                         (var-get minimum-safety-ratio))
                    (err ERR-HEALTH-FACTOR-VIOLATION))
          true)
      
      ;; Update collateral status
      (map-set user-holdings
        { currency-id: currency-id, holder: tx-sender }
        (merge holding-record { serves-as-collateral: (not current-collateral-status) })
      )
      
      (ok (not current-collateral-status))
    )
  )
)

;; Borrow assets from the protocol
(define-public (take-loan (currency-id uint) (currency-contract <currency-interface>) (amount uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((currency-info (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (interest-info (unwrap! (map-get? interest-tracking { currency-id: currency-id }) 
                              (err ERR-CURRENCY-NOT-FOUND)))
       (debt-record (default-to { outstanding-balance: u0, accrual-index: (get compound-index interest-info) }
                       (map-get? user-debts { currency-id: currency-id, borrower: tx-sender })))
       (loan-amount amount))
      
      ;; Validate
      (asserts! (get active currency-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of currency-contract) (get implementation-address currency-info)) (err ERR-INVALID-CURRENCY-CONTRACT))
      (asserts! (> amount u0) (err ERR-AMOUNT-ZERO))
      (asserts! (<= amount (get-borrowing-limit tx-sender currency-id)) 
                (err ERR-INSUFFICIENT-COLLATERAL))
      
      ;; Accrue interest
      (try! (update-interest currency-id))
      
      ;; Update borrow balance with accrued interest
      (let
        ((accrued-debt (/ (* (get outstanding-balance debt-record) (get compound-index interest-info)) 
                           (get accrual-index debt-record)))
         (new-debt-balance (+ accrued-debt loan-amount)))
        
        ;; Update user borrow balance
        (map-set user-debts
          { currency-id: currency-id, borrower: tx-sender }
          {
            outstanding-balance: new-debt-balance,
            accrual-index: (get compound-index interest-info)
          }
        )
        
        ;; Update market state
        (map-set registered-currencies
          { currency-id: currency-id }
          (merge currency-info { total-borrowed: (+ (get total-borrowed currency-info) loan-amount) })
        )
        
        ;; Check health factor after borrow
        (asserts! (>= (get-safety-factor tx-sender) (var-get minimum-safety-ratio))
                  (err ERR-HEALTH-FACTOR-VIOLATION))
        
        ;; Transfer tokens to borrower
        (as-contract (unwrap! (contract-call? currency-contract transfer loan-amount tx-sender tx-sender none) (err ERR-TRANSFER-FAILED)))
        
        (ok loan-amount)
      )
    )
  )
)

;; Repay borrowed assets
(define-public (repay-debt (currency-id uint) (currency-contract <currency-interface>) (amount uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((currency-info (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (interest-info (unwrap! (map-get? interest-tracking { currency-id: currency-id }) 
                              (err ERR-CURRENCY-NOT-FOUND)))
       (debt-record (unwrap! (map-get? user-debts { currency-id: currency-id, borrower: tx-sender })
                               (err ERR-NO-DEBT-BALANCE))))
      
      ;; Validate
      (asserts! (get active currency-info) (err ERR-MARKET-NOT-ACTIVE))
      (asserts! (is-eq (contract-of currency-contract) (get implementation-address currency-info)) (err ERR-INVALID-CURRENCY-CONTRACT))
      (asserts! (> amount u0) (err ERR-AMOUNT-ZERO))
      
      ;; Accrue interest
      (try! (update-interest currency-id))
      
      ;; Calculate current borrow balance with accrued interest
      (let
        ((current-debt-amount (/ (* (get outstanding-balance debt-record) (get compound-index interest-info)) 
                                  (get accrual-index debt-record)))
         (repayment-amount (min-value amount current-debt-amount)))
        
        ;; Transfer tokens from user to protocol
        (unwrap! (contract-call? currency-contract transfer repayment-amount tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update user borrow balance
        (map-set user-debts
          { currency-id: currency-id, borrower: tx-sender }
          {
            outstanding-balance: (- current-debt-amount repayment-amount),
            accrual-index: (get compound-index interest-info)
          }
        )
        
        ;; Update market state
        (map-set registered-currencies
          { currency-id: currency-id }
          (merge currency-info { total-borrowed: (- (get total-borrowed currency-info) repayment-amount) })
        )
        
        (ok repayment-amount)
      )
    )
  )
)

;; Liquidate an unhealthy position
(define-public (liquidate-account 
                (debtor principal) 
                (repay-currency-id uint) 
                (repay-contract <currency-interface>)
                (collateral-currency-id uint)
                (repayment-amount uint))
  (begin
    ;; Validate asset IDs
    (asserts! (is-valid-currency-id repay-currency-id) (err ERR-CURRENCY-NOT-FOUND))
    (asserts! (is-valid-currency-id collateral-currency-id) (err ERR-CURRENCY-NOT-FOUND))
    (asserts! (not (is-eq debtor tx-sender)) (err ERR-INVALID-PARAMETER))
    (asserts! (> repayment-amount u0) (err ERR-AMOUNT-ZERO))
    
    (let
      ((debtor-safety (get-safety-factor debtor))
       (repay-currency (unwrap! (map-get? registered-currencies { currency-id: repay-currency-id }) 
                            (err ERR-CURRENCY-NOT-FOUND)))
       (collateral-currency (unwrap! (map-get? registered-currencies { currency-id: collateral-currency-id }) 
                                 (err ERR-CURRENCY-NOT-FOUND)))
       (debt-record (unwrap! (map-get? user-debts { currency-id: repay-currency-id, borrower: debtor })
                               (err ERR-NO-DEBT-BALANCE)))
       (collateral-record (unwrap! (map-get? user-holdings 
                                   { currency-id: collateral-currency-id, holder: debtor })
                                  (err ERR-NO-DEPOSIT-BALANCE))))
      
      ;; Validate
      (asserts! (< debtor-safety (var-get minimum-safety-ratio)) 
                (err ERR-POSITION-NOT-LIQUIDATABLE))
      (asserts! (get serves-as-collateral collateral-record) 
                (err ERR-CURRENCY-NOT-COLLATERAL))
      (asserts! (is-eq (contract-of repay-contract) (get implementation-address repay-currency)) 
                (err ERR-INVALID-CURRENCY-CONTRACT))
      
      ;; Accrue interest for both assets
      (try! (update-interest repay-currency-id))
      (try! (update-interest collateral-currency-id))
      
      ;; Calculate current borrow balance with accrued interest
      (let
        ((interest-info (unwrap-panic (map-get? interest-tracking { currency-id: repay-currency-id })))
         (current-debt-amount (/ (* (get outstanding-balance debt-record) (get compound-index interest-info)) 
                                  (get accrual-index debt-record)))
         (max-repayment (/ (* current-debt-amount u5000) u10000))  ;; 50% of the debt
         (actual-repayment-amount (min-value repayment-amount max-repayment))
         
         ;; Calculate collateral to seize
         (repay-price (get-currency-price repay-currency-id))
         (collateral-price (get-currency-price collateral-currency-id))
         (liquidation-bonus (get liquidation-premium collateral-currency))
         (collateral-amount (/ (* (* actual-repayment-amount repay-price) liquidation-bonus) 
                             (* collateral-price u10000)))
         
         ;; Convert collateral amount to market tokens
         (exchange-ratio (compute-exchange-ratio collateral-currency-id))
         (shares-to-seize (/ (* collateral-amount u1000000000000000000) exchange-ratio)))
        
        ;; Validate sufficient balances
        (asserts! (<= actual-repayment-amount current-debt-amount) 
                  (err ERR-REPAY-AMOUNT-EXCEEDS-DEBT))
        (asserts! (<= shares-to-seize (get balance collateral-record)) 
                  (err ERR-INSUFFICIENT-COLLATERAL))
        
        ;; Transfer repay tokens from liquidator to protocol
        (unwrap! (contract-call? repay-contract transfer actual-repayment-amount tx-sender (as-contract tx-sender) none) (err ERR-TRANSFER-FAILED))
        
        ;; Update borrower's borrow balance
        (map-set user-debts
          { currency-id: repay-currency-id, borrower: debtor }
          {
            outstanding-balance: (- current-debt-amount actual-repayment-amount),
            accrual-index: (get compound-index interest-info)
          }
        )
        
        ;; Update borrower's collateral balance
        (map-set user-holdings
          { currency-id: collateral-currency-id, holder: debtor }
          {
            balance: (- (get balance collateral-record) shares-to-seize),
            serves-as-collateral: (get serves-as-collateral collateral-record)
          }
        )
        
        ;; Update liquidator's collateral balance
        (let
          ((liquidator-record (default-to { balance: u0, serves-as-collateral: true }
                               (map-get? user-holdings 
                                { currency-id: collateral-currency-id, holder: tx-sender }))))
          
          (map-set user-holdings
            { currency-id: collateral-currency-id, holder: tx-sender }
            {
              balance: (+ (get balance liquidator-record) shares-to-seize),
              serves-as-collateral: (get serves-as-collateral liquidator-record)
            }
          )
        )
        
        ;; Update market state
        (map-set registered-currencies
          { currency-id: repay-currency-id }
          (merge repay-currency { total-borrowed: (- (get total-borrowed repay-currency) actual-repayment-amount) })
        )
        
        (ok actual-repayment-amount)
      )
    )
  )
)

;; Accrue interest for an asset
(define-public (update-interest (currency-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (let
      ((currency-info (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
       (interest-info (unwrap! (map-get? interest-tracking { currency-id: currency-id }) 
                              (err ERR-CURRENCY-NOT-FOUND)))
       (blocks-elapsed (- block-height (get last-update-timestamp interest-info)))
       (utilization-rate (compute-utilization-rate currency-id))
       (current-borrow-rate (compute-borrow-rate currency-id utilization-rate))
       (interest-accumulated (* (* blocks-elapsed current-borrow-rate) (get total-borrowed currency-info)))
       (new-total-borrows (+ (get total-borrowed currency-info) interest-accumulated))
       (new-compound-index (/ (* (get compound-index interest-info) 
                             (+ u1000000000000000000 (* blocks-elapsed current-borrow-rate)))
                          u1000000000000000000))
       (reserves-added (/ (* interest-accumulated (get treasury-share currency-info)) u10000)))
      
      ;; Update interest rate data
      (map-set interest-tracking
        { currency-id: currency-id }
        {
          compound-index: new-compound-index,
          active-rate: current-borrow-rate,
          last-update-timestamp: block-height
        }
      )
      
      ;; Update market state
      (map-set registered-currencies
        { currency-id: currency-id }
        (merge currency-info 
          { 
            total-borrowed: new-total-borrows,
            total-supplied: (+ (get total-supplied currency-info) reserves-added),
            last-accrual-timestamp: block-height
          }
        )
      )
      
      (ok current-borrow-rate)
    )
  )
)

;; Calculate the current utilization rate
(define-private (compute-utilization-rate (currency-id uint))
  (let
    ((currency-info (unwrap-panic (map-get? registered-currencies { currency-id: currency-id }))))
    
    (if (is-eq (get total-supplied currency-info) u0)
        u0
        (/ (* (get total-borrowed currency-info) u10000) (get total-supplied currency-info))
    )
  )
)

;; Calculate the current borrow rate based on utilization
(define-private (compute-borrow-rate (currency-id uint) (utilization uint))
  (let
    ((currency-info (unwrap-panic (map-get? registered-currencies { currency-id: currency-id }))))
    
    (if (<= utilization (get optimal-usage currency-info))
        ;; Below optimal: base-rate + utilization * multiplier
        (+ (get floor-rate currency-info) 
          (/ (* utilization (get slope-multiplier currency-info)) u10000))
        ;; Above optimal: base-rate + optimal*multiplier + (utilization-optimal) * jump-multiplier
        (+ (+ (get floor-rate currency-info) 
              (/ (* (get optimal-usage currency-info) (get slope-multiplier currency-info)) u10000))
          (/ (* (- utilization (get optimal-usage currency-info)) (get jump-multiplier currency-info)) u10000))
    )
  )
)

;; Calculate the current exchange rate for market tokens
(define-private (compute-exchange-ratio (currency-id uint))
  (let
    ((currency-info (unwrap-panic (map-get? registered-currencies { currency-id: currency-id })))
     (share-token (unwrap-panic (map-get? share-tokens { currency-id: currency-id }))))
    
    (if (is-eq (get total-issued share-token) u0)
        u1000000000000000000  ;; 1:1 initially
        (/ (* (get total-supplied currency-info) u1000000000000000000) (get total-issued share-token))
    )
  )
)

;; Get current price of an asset from oracle
(define-private (get-currency-price (currency-id uint))
  ;; In a real implementation, this would call the oracle contract
  ;; Simplified for this example
  u1000000  ;; $1.00 with 6 decimals
)

;; Calculate the total collateral value for a user
(define-private (get-total-collateral-value (holder principal))
  ;; In a real implementation, this would iterate over all assets
  ;; Simplified for this example
  u1000000000  ;; $1000 with 6 decimals
)

;; Calculate the total borrow value for a user
(define-private (get-total-debt-value (borrower principal))
  ;; In a real implementation, this would iterate over all assets
  ;; Simplified for this example
  u500000000  ;; $500 with 6 decimals
)

;; Calculate a user's health factor
(define-read-only (get-safety-factor (account principal))
  (let
    ((total-collateral (get-total-collateral-value account))
     (total-debt (get-total-debt-value account)))
    
    (if (is-eq total-debt u0)
        u1000000000000000000  ;; Maximum health if no borrows
        (/ (* total-collateral (var-get liquidation-threshold-ratio)) (* total-debt u10000))
    )
  )
)

;; Simulate health factor if collateral is removed
(define-private (simulate-safety-factor-without-collateral (account principal) (currency-id uint))
  ;; In a real implementation, this would recalculate health without the specified collateral
  ;; Simplified for this example
  u10000  ;; 1.0 with 4 decimal scaling
)

;; Calculate borrowing capacity for a user
(define-private (get-borrowing-limit (account principal) (currency-id uint))
  ;; In a real implementation, this would calculate based on collateral value and factor
  ;; Simplified for this example
  u1000000000  ;; 1000 tokens
)

;; Set the price oracle for an asset
(define-public (set-price-oracle 
                (currency-id uint) 
                (oracle-contract principal)
                (normalization-factor uint))
  (begin
    ;; Authorize
    (asserts! (is-system-administrator) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    (asserts! (> normalization-factor u0) (err ERR-INVALID-PARAMETER))
    
    (map-set price-sources
      { currency-id: currency-id }
      {
        oracle-contract: oracle-contract,
        normalization-factor: normalization-factor,
        stored-price: u0,
        last-update-timestamp: u0
      }
    )
    
    (ok true)
  )
)

;; Update protocol parameters (only governance or admin)
(define-public (set-system-parameters
                (treasury-destination principal)
                (liquidation-bonus uint)
                (treasury-fee uint)
                (minimum-safety uint)
                (liquidation-limit uint))
  (begin
    ;; Authorize
    (asserts! (is-system-administrator) (err ERR-NOT-AUTHORIZED))
    
    ;; Validate parameters
    (asserts! (is-within-range liquidation-bonus u0 u5000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range treasury-fee u0 u5000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range minimum-safety u5000 u20000) (err ERR-INVALID-PARAMETER))
    (asserts! (is-within-range liquidation-limit u5000 u10000) (err ERR-INVALID-PARAMETER))
    
    (var-set treasury-wallet treasury-destination)
    (var-set liquidation-bonus-rate liquidation-bonus)
    (var-set treasury-fee-rate treasury-fee)
    (var-set minimum-safety-ratio minimum-safety)
    (var-set liquidation-threshold-ratio liquidation-limit)
    
    (ok true)
  )
)

;; Read-only functions

;; Get asset details
(define-read-only (get-currency-info (currency-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (ok (unwrap! (map-get? registered-currencies { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
  )
)

;; Get user supply balance
(define-read-only (get-user-holding (currency-id uint) (holder principal))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (ok (default-to { balance: u0, serves-as-collateral: false } 
        (map-get? user-holdings { currency-id: currency-id, holder: holder })))
  )
)

;; Get user borrow balance
(define-read-only (get-user-debt (currency-id uint) (borrower principal))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (ok (default-to { outstanding-balance: u0, accrual-index: u1000000000000000000 } 
        (map-get? user-debts { currency-id: currency-id, borrower: borrower })))
  )
)

;; Get current interest rate
(define-read-only (get-interest-rate (currency-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (ok (unwrap! (map-get? interest-tracking { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
  )
)

;; Get market token details
(define-read-only (get-share-token-info (currency-id uint))
  (begin
    ;; Validate asset ID
    (asserts! (is-valid-currency-id currency-id) (err ERR-CURRENCY-NOT-FOUND))
    
    (ok (unwrap! (map-get? share-tokens { currency-id: currency-id }) (err ERR-CURRENCY-NOT-FOUND)))
  )
)

;; Get account liquidity
(define-read-only (get-account-liquidity (account principal))
  (let
    ((collateral-value (get-total-collateral-value account))
     (debt-value (get-total-debt-value account))
     (borrowing-capacity (/ (* collateral-value (var-get liquidation-threshold-ratio)) u10000)))
    
    (if (> borrowing-capacity debt-value)
        ;; Excess liquidity
        (ok { excess: (- borrowing-capacity debt-value), shortfall: u0 })
        ;; Liquidity shortfall
        (ok { excess: u0, shortfall: (- debt-value borrowing-capacity) })
    )
  )
)