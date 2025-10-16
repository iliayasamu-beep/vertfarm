;; title: farm-operations
;; version: 1.0.0
;; summary: VertFarm Operations Contract - Managing vertical farming investments and operations
;; description: This contract handles farm creation, investments, harvests, and profit distribution for the VertFarm DAO

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_FARM_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_BALANCE (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_FARM_INACTIVE (err u104))
(define-constant ERR_MIN_INVESTMENT_NOT_MET (err u105))
(define-constant ERR_HARVEST_NOT_READY (err u106))
(define-constant ERR_ALREADY_HARVESTED (err u107))
(define-constant ERR_NO_PROFITS (err u108))
(define-constant ERR_INVALID_CROP_TYPE (err u109))

;; Farm types
(define-constant FARM_TYPE_LEAFY_GREENS u1)
(define-constant FARM_TYPE_HERBS u2)
(define-constant FARM_TYPE_MICROGREENS u3)
(define-constant FARM_TYPE_STRAWBERRIES u4)

;; Crop cycle times (in blocks)
(define-constant BLOCKS_PER_DAY u144)
(define-constant LEAFY_GREENS_CYCLE (* BLOCKS_PER_DAY u35)) ;; 35 days
(define-constant HERBS_CYCLE (* BLOCKS_PER_DAY u28))        ;; 28 days
(define-constant MICROGREENS_CYCLE (* BLOCKS_PER_DAY u10))  ;; 10 days
(define-constant STRAWBERRIES_CYCLE (* BLOCKS_PER_DAY u75)) ;; 75 days

;; Minimum investments (in microSTX)
(define-constant MIN_LEAFY_GREENS_INVESTMENT u100000000)  ;; 100 STX
(define-constant MIN_HERBS_INVESTMENT u75000000)         ;; 75 STX
(define-constant MIN_MICROGREENS_INVESTMENT u50000000)   ;; 50 STX
(define-constant MIN_STRAWBERRIES_INVESTMENT u200000000) ;; 200 STX

;; Expected yield multipliers (basis points: 1500 = 15%)
(define-constant LEAFY_GREENS_YIELD u2000)  ;; 20% return
(define-constant HERBS_YIELD u2500)         ;; 25% return
(define-constant MICROGREENS_YIELD u3250)   ;; 32.5% return
(define-constant STRAWBERRIES_YIELD u1600)  ;; 16% return

;; data vars
(define-data-var farm-counter uint u0)
(define-data-var total-investment uint u0)
(define-data-var total-harvests uint u0)
(define-data-var total-profits-distributed uint u0)

;; data maps

;; Farm configurations
(define-map farms
    uint ;; farm-id
    {
        farm-type: uint,
        name: (string-ascii 50),
        location: (string-ascii 100),
        crop-variety: (string-ascii 50),
        total-investment: uint,
        investor-count: uint,
        planting-height: uint,
        harvest-height: uint,
        cycle-duration: uint,
        expected-yield: uint,
        is-active: bool,
        is-planted: bool,
        is-harvested: bool,
        actual-revenue: uint,
        created-height: uint
    }
)

;; Individual investments in farms
(define-map farm-investments
    { investor: principal, farm-id: uint }
    {
        investment-amount: uint,
        ownership-percentage: uint, ;; in basis points (100 = 1%)
        investment-height: uint,
        profits-claimed: uint,
        is-active: bool
    }
)

;; Harvest records
(define-map harvest-records
    { farm-id: uint, harvest-id: uint }
    {
        harvest-height: uint,
        yield-amount: uint, ;; in grams or units
        quality-score: uint, ;; 1-100 quality rating
        market-price: uint, ;; STX per unit
        total-revenue: uint,
        distribution-complete: bool,
        harvester: principal
    }
)

;; Farm performance metrics
(define-map farm-metrics
    uint ;; farm-id
    {
        total-harvests: uint,
        total-yield: uint,
        total-revenue: uint,
        average-quality: uint,
        average-cycle-time: uint,
        efficiency-score: uint, ;; 1-100 rating
        water-usage: uint,
        energy-usage: uint
    }
)

;; Investor portfolios
(define-map investor-portfolios
    principal
    {
        total-invested: uint,
        active-farms: uint,
        total-profits: uint,
        total-claimed: uint,
        investment-count: uint,
        first-investment-height: uint
    }
)

;; Farm resource tracking
(define-map farm-resources
    uint ;; farm-id
    {
        water-consumption: uint, ;; liters per cycle
        energy-consumption: uint, ;; kWh per cycle
        seed-cost: uint,
        nutrient-cost: uint,
        labor-cost: uint,
        total-operating-cost: uint
    }
)

;; public functions

;; Create a new vertical farm
(define-public (create-farm 
    (farm-type uint)
    (name (string-ascii 50))
    (location (string-ascii 100))
    (crop-variety (string-ascii 50))
    )
    (let
        (
            (sender tx-sender)
            (new-farm-id (+ (var-get farm-counter) u1))
            (cycle-duration (get-cycle-duration farm-type))
            (expected-yield (get-expected-yield farm-type))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (and (>= farm-type FARM_TYPE_LEAFY_GREENS) (<= farm-type FARM_TYPE_STRAWBERRIES)) ERR_INVALID_CROP_TYPE)
        
        (map-set farms new-farm-id {
            farm-type: farm-type,
            name: name,
            location: location,
            crop-variety: crop-variety,
            total-investment: u0,
            investor-count: u0,
            planting-height: u0,
            harvest-height: u0,
            cycle-duration: cycle-duration,
            expected-yield: expected-yield,
            is-active: true,
            is-planted: false,
            is-harvested: false,
            actual-revenue: u0,
            created-height: stacks-block-height
        })
        
        ;; Initialize farm metrics
        (map-set farm-metrics new-farm-id {
            total-harvests: u0,
            total-yield: u0,
            total-revenue: u0,
            average-quality: u0,
            average-cycle-time: u0,
            efficiency-score: u100, ;; Start with perfect score
            water-usage: u0,
            energy-usage: u0
        })
        
        ;; Initialize resource tracking
        (map-set farm-resources new-farm-id {
            water-consumption: u0,
            energy-consumption: u0,
            seed-cost: u0,
            nutrient-cost: u0,
            labor-cost: u0,
            total-operating-cost: u0
        })
        
        (var-set farm-counter new-farm-id)
        
        (ok new-farm-id)
    )
)

;; Invest in a farm
(define-public (invest-in-farm (farm-id uint) (amount uint))
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
            (min-investment (get-min-investment (get farm-type farm-data)))
            (current-investment (default-to 
                { investment-amount: u0, ownership-percentage: u0, investment-height: u0, 
                  profits-claimed: u0, is-active: false }
                (map-get? farm-investments { investor: sender, farm-id: farm-id })
            ))
            (portfolio (default-to
                { total-invested: u0, active-farms: u0, total-profits: u0, 
                  total-claimed: u0, investment-count: u0, first-investment-height: stacks-block-height }
                (map-get? investor-portfolios sender)
            ))
        )
        (asserts! (get is-active farm-data) ERR_FARM_INACTIVE)
        (asserts! (>= amount min-investment) ERR_MIN_INVESTMENT_NOT_MET)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        ;; Transfer STX to contract
        (try! (stx-transfer? amount sender (as-contract tx-sender)))
        
        ;; Calculate ownership percentage
        (let
            (
                (new-total-investment (+ (get total-investment farm-data) amount))
                (ownership-percentage (/ (* amount u10000) new-total-investment)) ;; in basis points
            )
            
            ;; Update farm investment
            (map-set farm-investments { investor: sender, farm-id: farm-id }
                {
                    investment-amount: (+ (get investment-amount current-investment) amount),
                    ownership-percentage: ownership-percentage,
                    investment-height: stacks-block-height,
                    profits-claimed: (get profits-claimed current-investment),
                    is-active: true
                }
            )
            
            ;; Update farm totals
            (map-set farms farm-id
                (merge farm-data {
                    total-investment: new-total-investment,
                    investor-count: (if (is-eq (get investment-amount current-investment) u0)
                        (+ (get investor-count farm-data) u1)
                        (get investor-count farm-data)
                    )
                })
            )
            
            ;; Update investor portfolio
            (map-set investor-portfolios sender
                (merge portfolio {
                    total-invested: (+ (get total-invested portfolio) amount),
                    active-farms: (if (is-eq (get investment-amount current-investment) u0)
                        (+ (get active-farms portfolio) u1)
                        (get active-farms portfolio)
                    ),
                    investment-count: (+ (get investment-count portfolio) u1)
                })
            )
            
            ;; Update platform totals
            (var-set total-investment (+ (var-get total-investment) amount))
            
            (ok amount)
        )
    )
)

;; Plant crops in a farm (admin only)
(define-public (plant-crops (farm-id uint))
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-active farm-data) ERR_FARM_INACTIVE)
        (asserts! (not (get is-planted farm-data)) ERR_INVALID_AMOUNT)
        (asserts! (> (get total-investment farm-data) u0) ERR_INSUFFICIENT_BALANCE)
        
        (let
            ((harvest-height (+ stacks-block-height (get cycle-duration farm-data))))
            
            (map-set farms farm-id
                (merge farm-data {
                    is-planted: true,
                    planting-height: stacks-block-height,
                    harvest-height: harvest-height
                })
            )
            
            (ok harvest-height)
        )
    )
)

;; Record harvest (admin only)
(define-public (record-harvest 
    (farm-id uint)
    (yield-amount uint)
    (quality-score uint)
    (market-price uint)
    )
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
            (harvest-id (+ (get total-harvests (unwrap! (map-get? farm-metrics farm-id) ERR_FARM_NOT_FOUND)) u1))
            (total-revenue (* yield-amount market-price))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-planted farm-data) ERR_HARVEST_NOT_READY)
        (asserts! (>= stacks-block-height (get harvest-height farm-data)) ERR_HARVEST_NOT_READY)
        (asserts! (not (get is-harvested farm-data)) ERR_ALREADY_HARVESTED)
        (asserts! (and (<= quality-score u100) (> quality-score u0)) ERR_INVALID_AMOUNT)
        
        ;; Record harvest
        (map-set harvest-records { farm-id: farm-id, harvest-id: harvest-id }
            {
                harvest-height: stacks-block-height,
                yield-amount: yield-amount,
                quality-score: quality-score,
                market-price: market-price,
                total-revenue: total-revenue,
                distribution-complete: false,
                harvester: sender
            }
        )
        
        ;; Update farm status
        (map-set farms farm-id
            (merge farm-data {
                is-harvested: true,
                actual-revenue: total-revenue
            })
        )
        
        ;; Update farm metrics
        (let
            ((metrics (unwrap-panic (map-get? farm-metrics farm-id))))
            (map-set farm-metrics farm-id
                (merge metrics {
                    total-harvests: harvest-id,
                    total-yield: (+ (get total-yield metrics) yield-amount),
                    total-revenue: (+ (get total-revenue metrics) total-revenue),
                    average-quality: (if (> harvest-id u1)
                        (/ (+ (* (get average-quality metrics) (- harvest-id u1)) quality-score) harvest-id)
                        quality-score
                    )
                })
            )
        )
        
        ;; Update platform totals
        (var-set total-harvests (+ (var-get total-harvests) u1))
        
        (ok { harvest-id: harvest-id, revenue: total-revenue })
    )
)

;; Distribute profits to investors (admin only)
(define-public (distribute-profits (farm-id uint) (harvest-id uint))
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
            (harvest-data (unwrap! (map-get? harvest-records { farm-id: farm-id, harvest-id: harvest-id }) ERR_HARVEST_NOT_READY))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-harvested farm-data) ERR_HARVEST_NOT_READY)
        (asserts! (not (get distribution-complete harvest-data)) ERR_ALREADY_HARVESTED)
        (asserts! (> (get total-revenue harvest-data) u0) ERR_NO_PROFITS)
        
        ;; Mark distribution as complete
        (map-set harvest-records { farm-id: farm-id, harvest-id: harvest-id }
            (merge harvest-data { distribution-complete: true })
        )
        
        ;; Update platform totals
        (var-set total-profits-distributed 
            (+ (var-get total-profits-distributed) (get total-revenue harvest-data))
        )
        
        (ok (get total-revenue harvest-data))
    )
)

;; Claim individual profits
(define-public (claim-profits (farm-id uint) (harvest-id uint))
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
            (harvest-data (unwrap! (map-get? harvest-records { farm-id: farm-id, harvest-id: harvest-id }) ERR_HARVEST_NOT_READY))
            (investment-data (unwrap! (map-get? farm-investments { investor: sender, farm-id: farm-id }) ERR_INSUFFICIENT_BALANCE))
            (portfolio (unwrap! (map-get? investor-portfolios sender) ERR_INSUFFICIENT_BALANCE))
        )
        (asserts! (get distribution-complete harvest-data) ERR_NO_PROFITS)
        (asserts! (get is-active investment-data) ERR_INSUFFICIENT_BALANCE)
        
        (let
            (
                (investor-share (/ (* (get total-revenue harvest-data) (get ownership-percentage investment-data)) u10000))
            )
            (asserts! (> investor-share u0) ERR_NO_PROFITS)
            
            ;; Transfer profits to investor
            (try! (as-contract (stx-transfer? investor-share tx-sender sender)))
            
            ;; Update investment record
            (map-set farm-investments { investor: sender, farm-id: farm-id }
                (merge investment-data {
                    profits-claimed: (+ (get profits-claimed investment-data) investor-share)
                })
            )
            
            ;; Update investor portfolio
            (map-set investor-portfolios sender
                (merge portfolio {
                    total-profits: (+ (get total-profits portfolio) investor-share),
                    total-claimed: (+ (get total-claimed portfolio) investor-share)
                })
            )
            
            (ok investor-share)
        )
    )
)

;; Reset farm for new planting cycle (admin only)
(define-public (reset-farm-cycle (farm-id uint))
    (let
        (
            (sender tx-sender)
            (farm-data (unwrap! (map-get? farms farm-id) ERR_FARM_NOT_FOUND))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (get is-harvested farm-data) ERR_HARVEST_NOT_READY)
        
        (map-set farms farm-id
            (merge farm-data {
                is-planted: false,
                is-harvested: false,
                planting-height: u0,
                harvest-height: u0,
                actual-revenue: u0
            })
        )
        
        (ok true)
    )
)

;; read only functions

;; Get farm information
(define-read-only (get-farm-info (farm-id uint))
    (map-get? farms farm-id)
)

;; Get investment information
(define-read-only (get-investment-info (investor principal) (farm-id uint))
    (map-get? farm-investments { investor: investor, farm-id: farm-id })
)

;; Get harvest information
(define-read-only (get-harvest-info (farm-id uint) (harvest-id uint))
    (map-get? harvest-records { farm-id: farm-id, harvest-id: harvest-id })
)

;; Get farm metrics
(define-read-only (get-farm-metrics (farm-id uint))
    (map-get? farm-metrics farm-id)
)

;; Get investor portfolio
(define-read-only (get-investor-portfolio (investor principal))
    (map-get? investor-portfolios investor)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-farms: (var-get farm-counter),
        total-investment: (var-get total-investment),
        total-harvests: (var-get total-harvests),
        total-profits-distributed: (var-get total-profits-distributed)
    }
)

;; Calculate potential returns for a farm
(define-read-only (calculate-potential-returns (farm-id uint) (investment-amount uint))
    (match (map-get? farms farm-id)
        farm-data
        (let
            (
                (current-total (get total-investment farm-data))
                (new-total (+ current-total investment-amount))
                (ownership-pct (/ (* investment-amount u10000) new-total))
                (expected-revenue (/ (* (get total-investment farm-data) (get expected-yield farm-data)) u10000))
            )
            (some {
                ownership-percentage: ownership-pct,
                expected-revenue: expected-revenue,
                potential-profit: (/ (* expected-revenue ownership-pct) u10000),
                cycle-duration: (get cycle-duration farm-data)
            })
        )
        none
    )
)

;; Check if farm is ready for harvest
(define-read-only (is-ready-for-harvest (farm-id uint))
    (match (map-get? farms farm-id)
        farm-data
        (and 
            (get is-planted farm-data)
            (>= stacks-block-height (get harvest-height farm-data))
            (not (get is-harvested farm-data))
        )
        false
    )
)

;; Get farm resource usage
(define-read-only (get-farm-resources (farm-id uint))
    (map-get? farm-resources farm-id)
)

;; private functions

;; Get cycle duration for farm type
(define-private (get-cycle-duration (farm-type uint))
    (if (is-eq farm-type FARM_TYPE_LEAFY_GREENS) LEAFY_GREENS_CYCLE
        (if (is-eq farm-type FARM_TYPE_HERBS) HERBS_CYCLE
            (if (is-eq farm-type FARM_TYPE_MICROGREENS) MICROGREENS_CYCLE
                STRAWBERRIES_CYCLE
            )
        )
    )
)

;; Get expected yield for farm type
(define-private (get-expected-yield (farm-type uint))
    (if (is-eq farm-type FARM_TYPE_LEAFY_GREENS) LEAFY_GREENS_YIELD
        (if (is-eq farm-type FARM_TYPE_HERBS) HERBS_YIELD
            (if (is-eq farm-type FARM_TYPE_MICROGREENS) MICROGREENS_YIELD
                STRAWBERRIES_YIELD
            )
        )
    )
)

;; Get minimum investment for farm type
(define-private (get-min-investment (farm-type uint))
    (if (is-eq farm-type FARM_TYPE_LEAFY_GREENS) MIN_LEAFY_GREENS_INVESTMENT
        (if (is-eq farm-type FARM_TYPE_HERBS) MIN_HERBS_INVESTMENT
            (if (is-eq farm-type FARM_TYPE_MICROGREENS) MIN_MICROGREENS_INVESTMENT
                MIN_STRAWBERRIES_INVESTMENT
            )
        )
    )
)
