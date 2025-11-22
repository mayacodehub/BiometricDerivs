;; title: BiometricDerivs
;; version: 1.0.0
;; summary: Tokenized biometric authentication derivatives
;; description: Enables on-chain exposure to identity verification and cryptographic security advancement metrics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-params (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-insufficient-balance (err u105))

;; Data Variables
(define-data-var total-derivatives uint u0)
(define-data-var total-verifications uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (basis points)

;; Data Maps

;; Biometric derivative positions
(define-map derivatives
  { derivative-id: uint }
  {
    owner: principal,
    verification-type: (string-ascii 50),
    security-score: uint,
    stake-amount: uint,
    created-at: uint,
    last-updated: uint,
    active: bool
  }
)

;; User verification metrics
(define-map user-metrics
  { user: principal }
  {
    total-verifications: uint,
    success-rate: uint, ;; Basis points (0-10000)
    security-level: uint, ;; 1-100
    total-staked: uint
  }
)

;; Verification events tracking
(define-map verification-events
  { event-id: uint }
  {
    derivative-id: uint,
    verifier: principal,
    success: bool,
    security-advancement: int, ;; Can be positive or negative
    timestamp: uint
  }
)

;; Derivative ownership tracking
(define-map user-derivatives
  { user: principal, derivative-id: uint }
  { owned: bool }
)

;; Security advancement oracle data
(define-map security-metrics
  { metric-type: (string-ascii 50) }
  {
    current-score: uint,
    total-updates: uint,
    last-updated: uint
  }
)

;; Read-Only Functions

;; Get derivative details
(define-read-only (get-derivative (derivative-id uint))
  (map-get? derivatives { derivative-id: derivative-id })
)

;; Get user metrics
(define-read-only (get-user-metrics (user principal))
  (map-get? user-metrics { user: user })
)

;; Get verification event
(define-read-only (get-verification-event (event-id uint))
  (map-get? verification-events { event-id: event-id })
)

;; Get security metric
(define-read-only (get-security-metric (metric-type (string-ascii 50)))
  (map-get? security-metrics { metric-type: metric-type })
)

;; Check if user owns derivative
(define-read-only (is-derivative-owner (user principal) (derivative-id uint))
  (default-to false
    (get owned (map-get? user-derivatives { user: user, derivative-id: derivative-id }))
  )
)

;; Get total derivatives count
(define-read-only (get-total-derivatives)
  (ok (var-get total-derivatives))
)

;; Get total verifications count
(define-read-only (get-total-verifications)
  (ok (var-get total-verifications))
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (ok (var-get platform-fee-percentage))
)

;; Calculate derivative value based on security score and stake
(define-read-only (calculate-derivative-value (derivative-id uint))
  (match (get-derivative derivative-id)
    derivative
    (let
      (
        (base-stake (get stake-amount derivative))
        (score (get security-score derivative))
        (multiplier (/ (* score u100) u50)) ;; Score-based multiplier
      )
      (ok (/ (* base-stake multiplier) u100))
    )
    err-not-found
  )
)

;; Public Functions

;; Create a new biometric derivative position
(define-public (create-derivative (verification-type (string-ascii 50)) (stake-amount uint))
  (let
    (
      (derivative-id (+ (var-get total-derivatives) u1))
      (current-block stacks-block-height)
    )
    (asserts! (> stake-amount u0) err-invalid-params)
    (asserts! (> (len verification-type) u0) err-invalid-params)

    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))

    ;; Create derivative
    (map-set derivatives
      { derivative-id: derivative-id }
      {
        owner: tx-sender,
        verification-type: verification-type,
        security-score: u50, ;; Initial neutral score
        stake-amount: stake-amount,
        created-at: current-block,
        last-updated: current-block,
        active: true
      }
    )

    ;; Track ownership
    (map-set user-derivatives
      { user: tx-sender, derivative-id: derivative-id }
      { owned: true }
    )

    ;; Update user metrics
    (match (get-user-metrics tx-sender)
      existing-metrics
      (map-set user-metrics
        { user: tx-sender }
        (merge existing-metrics { total-staked: (+ (get total-staked existing-metrics) stake-amount) })
      )
      (map-set user-metrics
        { user: tx-sender }
        {
          total-verifications: u0,
          success-rate: u5000, ;; Start at 50%
          security-level: u50,
          total-staked: stake-amount
        }
      )
    )

    ;; Increment counter
    (var-set total-derivatives derivative-id)

    (ok derivative-id)
  )
)

;; Record a verification event
(define-public (record-verification
  (derivative-id uint)
  (success bool)
  (security-advancement int))
  (let
    (
      (derivative (unwrap! (get-derivative derivative-id) err-not-found))
      (event-id (+ (var-get total-verifications) u1))
      (new-score (if (> security-advancement 0)
                    (+ (get security-score derivative) (to-uint security-advancement))
                    (if (> (get security-score derivative) (to-uint (* security-advancement -1)))
                      (- (get security-score derivative) (to-uint (* security-advancement -1)))
                      u1)))
    )
    (asserts! (get active derivative) err-invalid-params)
    (asserts! (is-derivative-owner tx-sender derivative-id) err-unauthorized)

    ;; Ensure score stays within bounds (1-100)
    (let ((bounded-score (if (> new-score u100) u100 new-score)))

      ;; Update derivative
      (map-set derivatives
        { derivative-id: derivative-id }
        (merge derivative {
          security-score: bounded-score,
          last-updated: stacks-block-height
        })
      )

      ;; Record event
      (map-set verification-events
        { event-id: event-id }
        {
          derivative-id: derivative-id,
          verifier: tx-sender,
          success: success,
          security-advancement: security-advancement,
          timestamp: stacks-block-height
        }
      )

      ;; Update user metrics
      (match (get-user-metrics tx-sender)
        metrics
        (let
          (
            (total-verifs (+ (get total-verifications metrics) u1))
            (new-success-rate (if success
                                (/ (* (+ (* (get success-rate metrics) (get total-verifications metrics)) u10000) u1) total-verifs)
                                (/ (* (get success-rate metrics) (get total-verifications metrics)) total-verifs)))
          )
          (map-set user-metrics
            { user: tx-sender }
            (merge metrics {
              total-verifications: total-verifs,
              success-rate: new-success-rate,
              security-level: bounded-score
            })
          )
        )
        true ;; Metrics should exist from derivative creation
      )

      ;; Increment verification counter
      (var-set total-verifications event-id)

      (ok event-id)
    )
  )
)

;; Update security metric (oracle function - only owner)
(define-public (update-security-metric
  (metric-type (string-ascii 50))
  (new-score uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-score u100) err-invalid-params)

    (match (get-security-metric metric-type)
      existing
      (map-set security-metrics
        { metric-type: metric-type }
        {
          current-score: new-score,
          total-updates: (+ (get total-updates existing) u1),
          last-updated: stacks-block-height
        }
      )
      (map-set security-metrics
        { metric-type: metric-type }
        {
          current-score: new-score,
          total-updates: u1,
          last-updated: stacks-block-height
        }
      )
    )

    (ok true)
  )
)

;; Close derivative position and withdraw stake
(define-public (close-derivative (derivative-id uint))
  (let
    (
      (derivative (unwrap! (get-derivative derivative-id) err-not-found))
      (stake (get stake-amount derivative))
      (fee (/ (* stake (var-get platform-fee-percentage)) u10000))
      (withdrawal (- stake fee))
    )
    (asserts! (is-derivative-owner tx-sender derivative-id) err-unauthorized)
    (asserts! (get active derivative) err-invalid-params)

    ;; Mark as inactive
    (map-set derivatives
      { derivative-id: derivative-id }
      (merge derivative { active: false })
    )

    ;; Update user metrics
    (match (get-user-metrics tx-sender)
      metrics
      (map-set user-metrics
        { user: tx-sender }
        (merge metrics { total-staked: (- (get total-staked metrics) stake) })
      )
      true
    )

    ;; Transfer stake back (minus fee)
    (try! (as-contract (stx-transfer? withdrawal tx-sender tx-sender)))

    (ok withdrawal)
  )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-params) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Transfer derivative ownership
(define-public (transfer-derivative (derivative-id uint) (new-owner principal))
  (let
    (
      (derivative (unwrap! (get-derivative derivative-id) err-not-found))
    )
    (asserts! (is-derivative-owner tx-sender derivative-id) err-unauthorized)
    (asserts! (get active derivative) err-invalid-params)
    (asserts! (not (is-eq tx-sender new-owner)) err-invalid-params)

    ;; Update ownership in derivative
    (map-set derivatives
      { derivative-id: derivative-id }
      (merge derivative { owner: new-owner })
    )

    ;; Update ownership tracking
    (map-set user-derivatives
      { user: tx-sender, derivative-id: derivative-id }
      { owned: false }
    )

    (map-set user-derivatives
      { user: new-owner, derivative-id: derivative-id }
      { owned: true }
    )

    (ok true)
  )
)
