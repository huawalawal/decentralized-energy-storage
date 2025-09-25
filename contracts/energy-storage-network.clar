;; Energy Storage Network Contract
;; Coordinate battery storage, manage energy trading, and provide grid stabilization services

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-BATTERY-OFFLINE (err u106))
(define-constant ERR-INVALID-PRICE (err u107))
(define-constant ERR-TRADE-EXPIRED (err u108))

;; Battery Status
(define-constant STATUS-OFFLINE u0)
(define-constant STATUS-ONLINE u1)
(define-constant STATUS-MAINTENANCE u2)
(define-constant STATUS-CHARGING u3)
(define-constant STATUS-DISCHARGING u4)

;; Energy Trading
(define-constant ENERGY-PRICE-BASE u1000) ;; Base price per kWh in microSTX
(define-constant GRID-SERVICE-RATE u500) ;; Rate for grid services
(define-constant PLATFORM-FEE-PERCENT u5) ;; 5% platform fee

;; Data Variables
(define-data-var next-battery-id uint u1)
(define-data-var next-trade-id uint u1)
(define-data-var total-capacity uint u0)
(define-data-var total-energy-traded uint u0)
(define-data-var network-revenue uint u0)

;; Battery Registry
(define-map batteries
  { battery-id: uint }
  {
    owner: principal,
    location-hash: (string-ascii 64),
    capacity-kwh: uint,
    current-charge: uint,
    max-discharge-rate: uint,
    status: uint,
    registration-time: uint,
    total-energy-traded: uint,
    revenue-earned: uint,
    grid-services-provided: uint
  }
)

;; Energy Trades
(define-map energy-trades
  { trade-id: uint }
  {
    seller-battery: uint,
    buyer: principal,
    energy-amount: uint,
    price-per-kwh: uint,
    total-cost: uint,
    trade-time: uint,
    completed: bool,
    grid-service: bool
  }
)

;; Network Participants
(define-map participants
  { participant: principal }
  {
    total-batteries: uint,
    total-capacity: uint,
    energy-bought: uint,
    energy-sold: uint,
    reputation-score: uint,
    registration-time: uint
  }
)

;; Grid Services
(define-map grid-services
  { service-id: uint }
  {
    battery-id: uint,
    service-type: uint,
    duration-minutes: uint,
    energy-provided: uint,
    compensation: uint,
    service-time: uint
  }
)

;; Energy Market Orders
(define-map market-orders
  { order-id: uint }
  {
    participant: principal,
    order-type: uint, ;; 1=buy, 2=sell
    energy-amount: uint,
    price-per-kwh: uint,
    expiry-time: uint,
    filled: bool
  }
)

;; Read-only functions

;; Get battery details
(define-read-only (get-battery (battery-id uint))
  (map-get? batteries { battery-id: battery-id })
)

;; Get energy trade
(define-read-only (get-trade (trade-id uint))
  (map-get? energy-trades { trade-id: trade-id })
)

;; Get participant info
(define-read-only (get-participant (participant principal))
  (map-get? participants { participant: participant })
)

;; Calculate dynamic energy price
(define-read-only (calculate-energy-price (supply uint) (demand uint))
  (let (
    (supply-demand-ratio (if (> demand u0) (/ (* supply u100) demand) u100))
  )
    (if (< supply-demand-ratio u80)
      (* ENERGY-PRICE-BASE u150) ;; High demand, increase price 50%
      (if (< supply-demand-ratio u120)
        ENERGY-PRICE-BASE ;; Balanced market
        (/ (* ENERGY-PRICE-BASE u75) u100) ;; Excess supply, reduce price 25%
      )
    )
  )
)

;; Get network statistics
(define-read-only (get-network-stats)
  {
    total-batteries: (- (var-get next-battery-id) u1),
    total-capacity: (var-get total-capacity),
    total-energy-traded: (var-get total-energy-traded),
    network-revenue: (var-get network-revenue)
  }
)

;; Get available capacity
(define-read-only (get-available-capacity (battery-id uint))
  (match (map-get? batteries { battery-id: battery-id })
    battery (- (get capacity-kwh battery) (get current-charge battery))
    u0
  )
)

;; Public functions

;; Register battery
(define-public (register-battery
    (location-hash (string-ascii 64))
    (capacity-kwh uint)
    (max-discharge-rate uint)
  )
  (let (
    (battery-id (var-get next-battery-id))
    (current-time block-height)
  )
    ;; Validate inputs
    (asserts! (> capacity-kwh u0) ERR-INVALID-AMOUNT)
    (asserts! (> max-discharge-rate u0) ERR-INVALID-AMOUNT)
    
    ;; Register battery
    (map-set batteries
      { battery-id: battery-id }
      {
        owner: tx-sender,
        location-hash: location-hash,
        capacity-kwh: capacity-kwh,
        current-charge: u0,
        max-discharge-rate: max-discharge-rate,
        status: STATUS-OFFLINE,
        registration-time: current-time,
        total-energy-traded: u0,
        revenue-earned: u0,
        grid-services-provided: u0
      }
    )
    
    ;; Update participant record
    (map-set participants
      { participant: tx-sender }
      (merge
        (default-to
          { total-batteries: u0, total-capacity: u0, energy-bought: u0, 
            energy-sold: u0, reputation-score: u100, registration-time: current-time }
          (map-get? participants { participant: tx-sender })
        )
        {
          total-batteries: (+ (get total-batteries
            (default-to
              { total-batteries: u0, total-capacity: u0, energy-bought: u0, 
                energy-sold: u0, reputation-score: u100, registration-time: current-time }
              (map-get? participants { participant: tx-sender })
            )
          ) u1),
          total-capacity: (+ (get total-capacity
            (default-to
              { total-batteries: u0, total-capacity: u0, energy-bought: u0, 
                energy-sold: u0, reputation-score: u100, registration-time: current-time }
              (map-get? participants { participant: tx-sender })
            )
          ) capacity-kwh)
        }
      )
    )
    
    ;; Update network totals
    (var-set next-battery-id (+ battery-id u1))
    (var-set total-capacity (+ (var-get total-capacity) capacity-kwh))
    
    (ok battery-id)
  )
)

;; Update battery status
(define-public (update-battery-status (battery-id uint) (new-status uint) (current-charge uint))
  (let (
    (battery (unwrap! (map-get? batteries { battery-id: battery-id }) ERR-NOT-FOUND))
  )
    ;; Only battery owner can update
    (asserts! (is-eq tx-sender (get owner battery)) ERR-UNAUTHORIZED)
    (asserts! (<= current-charge (get capacity-kwh battery)) ERR-INVALID-AMOUNT)
    
    ;; Update battery
    (map-set batteries
      { battery-id: battery-id }
      (merge battery { status: new-status, current-charge: current-charge })
    )
    
    (ok true)
  )
)

;; Create energy trade order
(define-public (create-energy-trade
    (seller-battery uint)
    (energy-amount uint)
    (price-per-kwh uint)
  )
  (let (
    (trade-id (var-get next-trade-id))
    (battery (unwrap! (map-get? batteries { battery-id: seller-battery }) ERR-NOT-FOUND))
    (current-time block-height)
    (total-cost (* energy-amount price-per-kwh))
  )
    ;; Validate trade
    (asserts! (is-eq tx-sender (get owner battery)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status battery) STATUS-ONLINE) ERR-BATTERY-OFFLINE)
    (asserts! (>= (get current-charge battery) energy-amount) ERR-INSUFFICIENT-CAPACITY)
    (asserts! (> price-per-kwh u0) ERR-INVALID-PRICE)
    
    ;; Create trade
    (map-set energy-trades
      { trade-id: trade-id }
      {
        seller-battery: seller-battery,
        buyer: tx-sender, ;; Will be updated when buyer found
        energy-amount: energy-amount,
        price-per-kwh: price-per-kwh,
        total-cost: total-cost,
        trade-time: current-time,
        completed: false,
        grid-service: false
      }
    )
    
    ;; Update battery charge
    (map-set batteries
      { battery-id: seller-battery }
      (merge battery { 
        current-charge: (- (get current-charge battery) energy-amount),
        status: STATUS-DISCHARGING
      })
    )
    
    ;; Update counter
    (var-set next-trade-id (+ trade-id u1))
    
    (ok trade-id)
  )
)

;; Execute energy trade
(define-public (execute-trade (trade-id uint))
  (let (
    (trade (unwrap! (map-get? energy-trades { trade-id: trade-id }) ERR-NOT-FOUND))
    (seller-battery (get seller-battery trade))
    (battery (unwrap! (map-get? batteries { battery-id: seller-battery }) ERR-NOT-FOUND))
    (platform-fee (/ (* (get total-cost trade) PLATFORM-FEE-PERCENT) u100))
    (seller-payment (- (get total-cost trade) platform-fee))
  )
    ;; Validate payment
    (asserts! (not (get completed trade)) ERR-TRADE-EXPIRED)
    (asserts! (>= (stx-get-balance tx-sender) (get total-cost trade)) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Transfer payment
    (try! (stx-transfer? seller-payment tx-sender (get owner battery)))
    (try! (stx-transfer? platform-fee tx-sender CONTRACT-OWNER))
    
    ;; Update trade
    (map-set energy-trades
      { trade-id: trade-id }
      (merge trade { buyer: tx-sender, completed: true })
    )
    
    ;; Update battery stats
    (map-set batteries
      { battery-id: seller-battery }
      (merge battery {
        total-energy-traded: (+ (get total-energy-traded battery) (get energy-amount trade)),
        revenue-earned: (+ (get revenue-earned battery) seller-payment)
      })
    )
    
    ;; Update network stats
    (var-set total-energy-traded (+ (var-get total-energy-traded) (get energy-amount trade)))
    (var-set network-revenue (+ (var-get network-revenue) platform-fee))
    
    ;; Update participant stats
    (let (
      (seller-participant (get owner battery))
      (seller-stats (default-to
        { total-batteries: u0, total-capacity: u0, energy-bought: u0, 
          energy-sold: u0, reputation-score: u100, registration-time: block-height }
        (map-get? participants { participant: seller-participant })
      ))
      (buyer-stats (default-to
        { total-batteries: u0, total-capacity: u0, energy-bought: u0, 
          energy-sold: u0, reputation-score: u100, registration-time: block-height }
        (map-get? participants { participant: tx-sender })
      ))
    )
      ;; Update seller stats
      (map-set participants
        { participant: seller-participant }
        (merge seller-stats {
          energy-sold: (+ (get energy-sold seller-stats) (get energy-amount trade))
        })
      )
      
      ;; Update buyer stats
      (map-set participants
        { participant: tx-sender }
        (merge buyer-stats {
          energy-bought: (+ (get energy-bought buyer-stats) (get energy-amount trade))
        })
      )
    )
    
    (ok true)
  )
)

;; Provide grid stabilization service
(define-public (provide-grid-service
    (battery-id uint)
    (service-type uint)
    (duration-minutes uint)
    (energy-provided uint)
  )
  (let (
    (battery (unwrap! (map-get? batteries { battery-id: battery-id }) ERR-NOT-FOUND))
    (compensation (* energy-provided GRID-SERVICE-RATE))
    (current-time block-height)
  )
    ;; Validate service provision
    (asserts! (is-eq tx-sender (get owner battery)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status battery) STATUS-ONLINE) ERR-BATTERY-OFFLINE)
    (asserts! (>= (get current-charge battery) energy-provided) ERR-INSUFFICIENT-CAPACITY)
    
    ;; Pay compensation
    (try! (stx-transfer? compensation CONTRACT-OWNER tx-sender))
    
    ;; Update battery
    (map-set batteries
      { battery-id: battery-id }
      (merge battery {
        current-charge: (- (get current-charge battery) energy-provided),
        grid-services-provided: (+ (get grid-services-provided battery) u1),
        revenue-earned: (+ (get revenue-earned battery) compensation)
      })
    )
    
    (ok compensation)
  )
)

;; Charge battery from grid
(define-public (charge-battery (battery-id uint) (energy-amount uint))
  (let (
    (battery (unwrap! (map-get? batteries { battery-id: battery-id }) ERR-NOT-FOUND))
    (charging-cost (* energy-amount (/ ENERGY-PRICE-BASE u2))) ;; Grid charging cost
  )
    ;; Validate charging
    (asserts! (is-eq tx-sender (get owner battery)) ERR-UNAUTHORIZED)
    (asserts! (<= (+ (get current-charge battery) energy-amount) (get capacity-kwh battery)) ERR-INSUFFICIENT-CAPACITY)
    (asserts! (>= (stx-get-balance tx-sender) charging-cost) ERR-INSUFFICIENT-PAYMENT)
    
    ;; Pay charging cost
    (try! (stx-transfer? charging-cost tx-sender CONTRACT-OWNER))
    
    ;; Update battery
    (map-set batteries
      { battery-id: battery-id }
      (merge battery {
        current-charge: (+ (get current-charge battery) energy-amount),
        status: STATUS-CHARGING
      })
    )
    
    (ok true)
  )
)

;; Admin functions

;; Emergency battery shutdown (admin only)
(define-public (emergency-shutdown (battery-id uint))
  (let (
    (battery (unwrap! (map-get? batteries { battery-id: battery-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set batteries
      { battery-id: battery-id }
      (merge battery { status: STATUS-OFFLINE })
    )
    
    (ok true)
  )
)


;; title: energy-storage-network
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

