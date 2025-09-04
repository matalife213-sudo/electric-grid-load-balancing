;; Electric Grid Load Balancing Smart Contract
;; Demand response system with appliance control, peak reduction incentives, and grid stability monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-invalid-priority (err u106))
(define-constant err-grid-overload (err u107))

;; Grid stability thresholds
(define-constant max-grid-capacity u10000) ;; 10MW in kW
(define-constant peak-threshold u8000) ;; 8MW peak threshold
(define-constant critical-threshold u9500) ;; 9.5MW critical threshold
(define-constant base-incentive-rate u100) ;; Base incentive per kW reduced
(define-constant peak-multiplier u3) ;; 3x multiplier during peak

;; Data structures
(define-map appliances
  { appliance-id: uint }
  {
    owner: principal,
    appliance-type: (string-ascii 64),
    power-rating: uint, ;; kW
    priority-level: uint, ;; 1-5 (1=critical, 5=deferrable)
    is-active: bool,
    last-control-time: uint
  }
)

(define-map grid-participants
  { participant: principal }
  {
    total-appliances: uint,
    incentive-balance: uint,
    total-reductions: uint,
    reliability-score: uint ;; 1-100
  }
)

(define-map demand-events
  { event-id: uint }
  {
    event-type: (string-ascii 32), ;; "peak-reduction", "emergency", "maintenance"
    start-time: uint,
    duration: uint, ;; minutes
    target-reduction: uint, ;; kW
    incentive-rate: uint,
    is-active: bool,
    participants-count: uint
  }
)

(define-map event-participation
  { event-id: uint, participant: principal }
  {
    committed-reduction: uint,
    actual-reduction: uint,
    earned-incentive: uint,
    participation-time: uint
  }
)

;; Data variables
(define-data-var next-appliance-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var current-grid-load uint u0)
(define-data-var total-participants uint u0)
(define-data-var emergency-mode bool false)
(define-data-var total-incentive-pool uint u1000000) ;; 1M tokens initial pool

;; Grid monitoring functions
(define-read-only (get-grid-status)
  {
    current-load: (var-get current-grid-load),
    capacity-utilization: (/ (* (var-get current-grid-load) u100) max-grid-capacity),
    is-peak: (>= (var-get current-grid-load) peak-threshold),
    is-critical: (>= (var-get current-grid-load) critical-threshold),
    emergency-mode: (var-get emergency-mode)
  }
)

(define-read-only (calculate-grid-health)
  (let (
    (load-percentage (/ (* (var-get current-grid-load) u100) max-grid-capacity))
  )
    (if (< load-percentage u50)
      u100 ;; Excellent
      (if (< load-percentage u70)
        u80  ;; Good
        (if (< load-percentage u85)
          u60  ;; Fair
          (if (< load-percentage u95)
            u30  ;; Poor
            u10  ;; Critical
          )
        )
      )
    )
  )
)

;; Appliance management functions
(define-public (register-appliance (appliance-type (string-ascii 64)) (power-rating uint) (priority-level uint))
  (let (
    (appliance-id (var-get next-appliance-id))
    (participant tx-sender)
  )
    (asserts! (<= priority-level u5) err-invalid-priority)
    (asserts! (> power-rating u0) err-invalid-amount)
    
    ;; Create appliance record
    (map-set appliances
      { appliance-id: appliance-id }
      {
        owner: participant,
        appliance-type: appliance-type,
        power-rating: power-rating,
        priority-level: priority-level,
        is-active: true,
        last-control-time: stacks-block-height
      }
    )
    
    ;; Update participant record
    (match (map-get? grid-participants { participant: participant })
      existing-participant
      (map-set grid-participants
        { participant: participant }
        (merge existing-participant { total-appliances: (+ (get total-appliances existing-participant) u1) })
      )
      ;; Create new participant
      (begin
        (map-set grid-participants
          { participant: participant }
          {
            total-appliances: u1,
            incentive-balance: u0,
            total-reductions: u0,
            reliability-score: u100
          }
        )
        (var-set total-participants (+ (var-get total-participants) u1))
      )
    )
    
    (var-set next-appliance-id (+ appliance-id u1))
    (ok appliance-id)
  )
)

(define-read-only (get-appliance (appliance-id uint))
  (map-get? appliances { appliance-id: appliance-id })
)

(define-read-only (get-participant-info (participant principal))
  (map-get? grid-participants { participant: participant })
)

;; Demand response event management
(define-public (create-demand-event (event-type (string-ascii 32)) (duration uint) (target-reduction uint) (incentive-rate uint))
  (let (
    (event-id (var-get next-event-id))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> target-reduction u0) err-invalid-amount)
    (asserts! (> duration u0) err-invalid-amount)
    
    (map-set demand-events
      { event-id: event-id }
      {
        event-type: event-type,
        start-time: stacks-block-height,
        duration: duration,
        target-reduction: target-reduction,
        incentive-rate: incentive-rate,
        is-active: true,
        participants-count: u0
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

(define-public (participate-in-event (event-id uint) (committed-reduction uint))
  (let (
    (participant tx-sender)
    (event-data (unwrap! (map-get? demand-events { event-id: event-id }) err-not-found))
    (participant-data (unwrap! (map-get? grid-participants { participant: participant }) err-not-found))
  )
    (asserts! (get is-active event-data) err-not-found)
    (asserts! (> committed-reduction u0) err-invalid-amount)
    
    ;; Check if participant can provide the committed reduction
    (asserts! (<= committed-reduction (* (get total-appliances participant-data) u5)) err-invalid-amount)
    
    ;; Record participation
    (map-set event-participation
      { event-id: event-id, participant: participant }
      {
        committed-reduction: committed-reduction,
        actual-reduction: u0,
        earned-incentive: u0,
        participation-time: stacks-block-height
      }
    )
    
    ;; Update event participants count
    (map-set demand-events
      { event-id: event-id }
      (merge event-data { participants-count: (+ (get participants-count event-data) u1) })
    )
    
    (ok true)
  )
)

;; Appliance control functions
(define-public (control-appliance (appliance-id uint) (action (string-ascii 32)))
  (let (
    (appliance-data (unwrap! (map-get? appliances { appliance-id: appliance-id }) err-not-found))
  )
    (asserts! (is-eq (get owner appliance-data) tx-sender) err-unauthorized)
    (asserts! (get is-active appliance-data) err-not-found)
    
    ;; Update appliance control time
    (map-set appliances
      { appliance-id: appliance-id }
      (merge appliance-data { last-control-time: stacks-block-height })
    )
    
    ;; Update grid load based on action
    (if (is-eq action "turn-off")
      (begin
        (var-set current-grid-load (- (var-get current-grid-load) (get power-rating appliance-data)))
        (ok true)
      )
      (if (is-eq action "turn-on")
        (begin
          (asserts! (<= (+ (var-get current-grid-load) (get power-rating appliance-data)) max-grid-capacity) err-grid-overload)
          (var-set current-grid-load (+ (var-get current-grid-load) (get power-rating appliance-data)))
          (ok true)
        )
        (ok true) ;; Other actions like "reduce" or "schedule"
      )
    )
  )
)

;; Incentive calculation and distribution
(define-public (calculate-incentive (event-id uint) (participant principal) (actual-reduction uint))
  (let (
    (event-data (unwrap! (map-get? demand-events { event-id: event-id }) err-not-found))
    (participation-data (unwrap! (map-get? event-participation { event-id: event-id, participant: participant }) err-not-found))
    (participant-data (unwrap! (map-get? grid-participants { participant: participant }) err-not-found))
    (base-incentive (* actual-reduction (get incentive-rate event-data)))
    (reliability-bonus (/ (* base-incentive (get reliability-score participant-data)) u100))
    (total-incentive (+ base-incentive reliability-bonus))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= total-incentive (var-get total-incentive-pool)) err-insufficient-balance)
    
    ;; Update participation record
    (map-set event-participation
      { event-id: event-id, participant: participant }
      (merge participation-data { 
        actual-reduction: actual-reduction,
        earned-incentive: total-incentive
      })
    )
    
    ;; Update participant balance and stats
    (map-set grid-participants
      { participant: participant }
      (merge participant-data {
        incentive-balance: (+ (get incentive-balance participant-data) total-incentive),
        total-reductions: (+ (get total-reductions participant-data) actual-reduction)
      })
    )
    
    ;; Deduct from incentive pool
    (var-set total-incentive-pool (- (var-get total-incentive-pool) total-incentive))
    
    (ok total-incentive)
  )
)

;; Emergency grid management
(define-public (trigger-emergency-mode)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set emergency-mode true)
    ;; In emergency mode, automatically create high-priority demand event
    (let (
      (emergency-event-id (var-get next-event-id))
      (emergency-reduction (/ (var-get current-grid-load) u4)) ;; Target 25% reduction
    )
      (map-set demand-events
        { event-id: emergency-event-id }
        {
          event-type: "emergency",
          start-time: stacks-block-height,
          duration: u60, ;; 1 hour emergency
          target-reduction: emergency-reduction,
          incentive-rate: (* base-incentive-rate u5), ;; 5x emergency rate
          is-active: true,
          participants-count: u0
        }
      )
      (var-set next-event-id (+ emergency-event-id u1))
      (ok emergency-event-id)
    )
  )
)

(define-public (clear-emergency-mode)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set emergency-mode false)
    (ok true)
  )
)

;; Utility functions
(define-public (update-grid-load (new-load uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-load max-grid-capacity) err-invalid-amount)
    (var-set current-grid-load new-load)
    
    ;; Auto-trigger emergency if critical threshold reached
    (if (>= new-load critical-threshold)
      (begin
        (var-set emergency-mode true)
        (ok true)
      )
      (ok true)
    )
  )
)

(define-public (withdraw-incentives (amount uint))
  (let (
    (participant tx-sender)
    (participant-data (unwrap! (map-get? grid-participants { participant: participant }) err-not-found))
  )
    (asserts! (>= (get incentive-balance participant-data) amount) err-insufficient-balance)
    
    ;; Update participant balance
    (map-set grid-participants
      { participant: participant }
      (merge participant-data {
        incentive-balance: (- (get incentive-balance participant-data) amount)
      })
    )
    
    (ok amount)
  )
)

(define-read-only (get-event-info (event-id uint))
  (map-get? demand-events { event-id: event-id })
)

(define-read-only (get-participation-info (event-id uint) (participant principal))
  (map-get? event-participation { event-id: event-id, participant: participant })
)

;; Contract statistics
(define-read-only (get-contract-stats)
  {
    total-participants: (var-get total-participants),
    current-grid-load: (var-get current-grid-load),
    grid-health: (calculate-grid-health),
    emergency-mode: (var-get emergency-mode),
    total-incentive-pool: (var-get total-incentive-pool),
    next-appliance-id: (var-get next-appliance-id),
    next-event-id: (var-get next-event-id)
  }
)


;; title: grid-load-balancer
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

