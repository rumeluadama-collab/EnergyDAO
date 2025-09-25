;; EnergyDAO Grid Management Contract
;; Manages community mini-grid ownership, energy production, and revenue distribution

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-INVALID-GRID (err u104))
(define-constant ERR-INVALID-SHARE (err u105))
(define-constant ERR-GRID-INACTIVE (err u106))
(define-constant ERR-INSUFFICIENT-SHARES (err u107))
(define-constant ERR-ALREADY-EXISTS (err u108))

;; Grid status constants
(define-constant STATUS-PLANNING u1)
(define-constant STATUS-CONSTRUCTION u2)
(define-constant STATUS-OPERATIONAL u3)
(define-constant STATUS-MAINTENANCE u4)
(define-constant STATUS-DECOMMISSIONED u5)

;; Configuration constants
(define-constant MIN-SHARE-PRICE u1000000) ;; 1 STX = 1,000,000 microSTX
(define-constant MAX-SHARES-PER-GRID u10000)
(define-constant REVENUE-SHARING-BASIS-POINTS u10000) ;; 100% in basis points
(define-constant MAINTENANCE-RESERVE-RATE u500) ;; 5% maintenance reserve

;; Data Variables
(define-data-var next-grid-id uint u1)
(define-data-var total-grids uint u0)
(define-data-var total-energy-produced uint u0) ;; in kWh
(define-data-var total-revenue-distributed uint u0)

;; Data Maps

;; Mini-grid registry with comprehensive details
(define-map mini-grids
  uint
  {
    owner: principal,
    grid-name: (string-ascii 50),
    location: (string-ascii 100),
    capacity-kw: uint,
    technology-type: (string-ascii 30),
    total-shares: uint,
    available-shares: uint,
    share-price: uint,
    status: uint,
    construction-date: uint,
    operational-date: (optional uint),
    total-energy-produced: uint,
    total-revenue: uint,
    maintenance-fund: uint,
    description: (string-ascii 500)
  }
)

;; Community ownership shares tracking
(define-map grid-shares
  { grid-id: uint, owner: principal }
  {
    shares-owned: uint,
    purchase-date: uint,
    total-invested: uint,
    dividends-earned: uint,
    voting-power: uint
  }
)

;; Energy production tracking
(define-map energy-production
  { grid-id: uint, period: uint }
  {
    production-kwh: uint,
    revenue-generated: uint,
    operating-costs: uint,
    net-profit: uint,
    recording-date: uint
  }
)

;; Revenue distribution records
(define-map revenue-distributions
  { grid-id: uint, distribution-id: uint }
  {
    total-amount: uint,
    per-share-amount: uint,
    distribution-date: uint,
    period-start: uint,
    period-end: uint,
    participants: uint
  }
)

;; Individual shareholder earnings
(define-map shareholder-earnings
  { grid-id: uint, owner: principal, distribution-id: uint }
  {
    amount-earned: uint,
    shares-at-distribution: uint,
    claimed: bool,
    claim-date: (optional uint)
  }
)

;; Grid maintenance requests and costs
(define-map maintenance-requests
  { grid-id: uint, request-id: uint }
  {
    requested-by: principal,
    description: (string-ascii 300),
    estimated-cost: uint,
    approved: bool,
    completed: bool,
    actual-cost: (optional uint),
    completion-date: (optional uint)
  }
)

;; Read-only functions

;; Get grid information
(define-read-only (get-grid (grid-id uint))
  (map-get? mini-grids grid-id)
)

;; Get shareholder information
(define-read-only (get-shares (grid-id uint) (owner principal))
  (map-get? grid-shares { grid-id: grid-id, owner: owner })
)

;; Get energy production data
(define-read-only (get-production (grid-id uint) (period uint))
  (map-get? energy-production { grid-id: grid-id, period: period })
)

;; Get revenue distribution information
(define-read-only (get-distribution (grid-id uint) (distribution-id uint))
  (map-get? revenue-distributions { grid-id: grid-id, distribution-id: distribution-id })
)

;; Calculate voting power for shareholder
(define-read-only (get-voting-power (grid-id uint) (owner principal))
  (match (map-get? grid-shares { grid-id: grid-id, owner: owner })
    shares (get shares-owned shares)
    u0
  )
)

;; Get total grid statistics
(define-read-only (get-grid-stats (grid-id uint))
  (match (map-get? mini-grids grid-id)
    grid
    (some
      {
        total-shares: (get total-shares grid),
        available-shares: (get available-shares grid),
        ownership-percentage: (/ (* (get total-shares grid) u10000) MAX-SHARES-PER-GRID),
        total-energy: (get total-energy-produced grid),
        total-revenue: (get total-revenue grid),
        status: (get status grid)
      }
    )
    none
  )
)

;; Calculate potential dividend for shareholder
(define-read-only (calculate-dividend (grid-id uint) (owner principal) (distribution-amount uint))
  (match (get-shares grid-id owner)
    shares
    (match (get-grid grid-id)
      grid
      (if (> (get total-shares grid) u0)
        (/ (* (get shares-owned shares) distribution-amount) (get total-shares grid))
        u0
      )
      u0
    )
    u0
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-grids: (var-get total-grids),
    total-energy-produced: (var-get total-energy-produced),
    total-revenue-distributed: (var-get total-revenue-distributed),
    next-grid-id: (var-get next-grid-id)
  }
)

;; Public functions

;; Register new mini-grid
(define-public (register-grid
  (grid-name (string-ascii 50))
  (location (string-ascii 100))
  (capacity-kw uint)
  (technology-type (string-ascii 30))
  (total-shares uint)
  (share-price uint)
  (description (string-ascii 500))
)
  (let
    (
      (grid-id (var-get next-grid-id))
      (owner tx-sender)
    )
    (if (and
      (> capacity-kw u0)
      (> total-shares u0)
      (<= total-shares MAX-SHARES-PER-GRID)
      (>= share-price MIN-SHARE-PRICE)
    )
      (begin
        ;; Create grid record
        (map-set mini-grids grid-id
          {
            owner: owner,
            grid-name: grid-name,
            location: location,
            capacity-kw: capacity-kw,
            technology-type: technology-type,
            total-shares: total-shares,
            available-shares: total-shares,
            share-price: share-price,
            status: STATUS-PLANNING,
            construction-date: stacks-block-height,
            operational-date: none,
            total-energy-produced: u0,
            total-revenue: u0,
            maintenance-fund: u0,
            description: description
          }
        )
        
        ;; Update counters
        (var-set next-grid-id (+ grid-id u1))
        (var-set total-grids (+ (var-get total-grids) u1))
        
        (ok grid-id)
      )
      ERR-INVALID-GRID
    )
  )
)

;; Purchase shares in a mini-grid
(define-public (purchase-shares (grid-id uint) (num-shares uint))
  (match (map-get? mini-grids grid-id)
    grid
    (if (and
      (>= (get available-shares grid) num-shares)
      (> num-shares u0)
      (or
        (is-eq (get status grid) STATUS-PLANNING)
        (is-eq (get status grid) STATUS-CONSTRUCTION)
      )
    )
      (let
        (
          (total-cost (* num-shares (get share-price grid)))
          (buyer tx-sender)
          (shares-key { grid-id: grid-id, owner: buyer })
        )
        ;; Update grid available shares
        (map-set mini-grids grid-id
          (merge grid
            {
              available-shares: (- (get available-shares grid) num-shares)
            }
          )
        )
        
        ;; Update or create shareholder record
        (let
          (
            (current-shares (default-to
              {
                shares-owned: u0,
                purchase-date: stacks-block-height,
                total-invested: u0,
                dividends-earned: u0,
                voting-power: u0
              }
              (map-get? grid-shares shares-key)
            ))
          )
          (map-set grid-shares shares-key
            (merge current-shares
              {
                shares-owned: (+ (get shares-owned current-shares) num-shares),
                total-invested: (+ (get total-invested current-shares) total-cost),
                voting-power: (+ (get voting-power current-shares) num-shares)
              }
            )
          )
        )
        
        (ok { shares-purchased: num-shares, total-cost: total-cost })
      )
      ERR-INSUFFICIENT-SHARES
    )
    ERR-NOT-FOUND
  )
)

;; Record energy production and revenue
(define-public (record-production
  (grid-id uint)
  (period uint)
  (production-kwh uint)
  (revenue-generated uint)
  (operating-costs uint)
)
  (match (map-get? mini-grids grid-id)
    grid
    (if (and
      (is-eq tx-sender (get owner grid))
      (is-eq (get status grid) STATUS-OPERATIONAL)
      (> production-kwh u0)
    )
      (let
        (
          (net-profit (if (> revenue-generated operating-costs) (- revenue-generated operating-costs) u0))
          (maintenance-contribution (/ (* net-profit MAINTENANCE-RESERVE-RATE) REVENUE-SHARING-BASIS-POINTS))
        )
        ;; Record production data
        (map-set energy-production { grid-id: grid-id, period: period }
          {
            production-kwh: production-kwh,
            revenue-generated: revenue-generated,
            operating-costs: operating-costs,
            net-profit: net-profit,
            recording-date: stacks-block-height
          }
        )
        
        ;; Update grid totals
        (map-set mini-grids grid-id
          (merge grid
            {
              total-energy-produced: (+ (get total-energy-produced grid) production-kwh),
              total-revenue: (+ (get total-revenue grid) revenue-generated),
              maintenance-fund: (+ (get maintenance-fund grid) maintenance-contribution)
            }
          )
        )
        
        ;; Update global statistics
        (var-set total-energy-produced (+ (var-get total-energy-produced) production-kwh))
        
        (ok { net-profit: net-profit, maintenance-contribution: maintenance-contribution })
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

;; Distribute revenue to shareholders
(define-public (distribute-revenue (grid-id uint) (distribution-amount uint) (period-start uint) (period-end uint))
  (match (map-get? mini-grids grid-id)
    grid
    (if (and
      (is-eq tx-sender (get owner grid))
      (> distribution-amount u0)
      (>= (get total-revenue grid) distribution-amount)
    )
      (let
        (
          (per-share-amount (/ distribution-amount (get total-shares grid)))
          (distribution-id (+ (get total-revenue grid) u1)) ;; Simple ID generation
        )
        ;; Record distribution
        (map-set revenue-distributions { grid-id: grid-id, distribution-id: distribution-id }
          {
            total-amount: distribution-amount,
            per-share-amount: per-share-amount,
            distribution-date: stacks-block-height,
            period-start: period-start,
            period-end: period-end,
            participants: (- MAX-SHARES-PER-GRID (get available-shares grid))
          }
        )
        
        ;; Update global statistics
        (var-set total-revenue-distributed (+ (var-get total-revenue-distributed) distribution-amount))
        
        (ok { distribution-id: distribution-id, per-share-amount: per-share-amount })
      )
      ERR-INSUFFICIENT-FUNDS
    )
    ERR-NOT-FOUND
  )
)

;; Claim dividend as shareholder
(define-public (claim-dividend (grid-id uint) (distribution-id uint))
  (let
    (
      (claimer tx-sender)
      (earnings-key { grid-id: grid-id, owner: claimer, distribution-id: distribution-id })
    )
    (match (map-get? grid-shares { grid-id: grid-id, owner: claimer })
      shares
      (match (map-get? revenue-distributions { grid-id: grid-id, distribution-id: distribution-id })
        distribution
        (let
          (
            (dividend-amount (* (get shares-owned shares) (get per-share-amount distribution)))
          )
          ;; Record shareholder earnings
          (map-set shareholder-earnings earnings-key
            {
              amount-earned: dividend-amount,
              shares-at-distribution: (get shares-owned shares),
              claimed: true,
              claim-date: (some stacks-block-height)
            }
          )
          
          ;; Update shareholder dividends earned
          (map-set grid-shares { grid-id: grid-id, owner: claimer }
            (merge shares
              {
                dividends-earned: (+ (get dividends-earned shares) dividend-amount)
              }
            )
          )
          
          (ok dividend-amount)
        )
        ERR-NOT-FOUND
      )
      ERR-UNAUTHORIZED
    )
  )
)

;; Update grid status
(define-public (update-grid-status (grid-id uint) (new-status uint))
  (match (map-get? mini-grids grid-id)
    grid
    (if (is-eq tx-sender (get owner grid))
      (let
        (
          (updated-grid (merge grid { status: new-status }))
        )
        ;; Set operational date if transitioning to operational
        (if (is-eq new-status STATUS-OPERATIONAL)
          (map-set mini-grids grid-id
            (merge updated-grid { operational-date: (some stacks-block-height) })
          )
          (map-set mini-grids grid-id updated-grid)
        )
        
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

