(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-insufficient-balance (err u104))

(define-data-var delegation-lock-period uint u2016)
(define-data-var min-delegation-amount uint u100)
(define-data-var max-delegation-per-node uint u100000)
(define-data-var delegation-reward-rate uint u15)

(define-fungible-token connectivity-token u1000000000)

(define-map nodes
  { node-id: principal }
  {
    registered-at: uint,
    last-heartbeat: uint,
    total-uptime: uint,
    average-latency: uint,
    reward-balance: uint,
    is-active: bool
  }
)

(define-map node-stats
  { node-id: principal }
  {
    heartbeat-count: uint,
    cumulative-latency: uint,
    total-downtime: uint
  }
)

(define-data-var total-nodes uint u0)
(define-data-var reward-rate uint u10)
(define-data-var min-uptime-threshold uint u86400)

(define-public (register-node)
  (let ((node-id tx-sender)
        (current-block stacks-block-height))
    (asserts! (is-none (map-get? nodes { node-id: node-id })) err-already-exists)
    (map-set nodes
      { node-id: node-id }
      {
        registered-at: current-block,
        last-heartbeat: current-block,
        total-uptime: u0,
        average-latency: u0,
        reward-balance: u0,
        is-active: true
      }
    )
    (map-set node-stats
      { node-id: node-id }
      {
        heartbeat-count: u0,
        cumulative-latency: u0,
        total-downtime: u0
      }
    )
    (var-set total-nodes (+ (var-get total-nodes) u1))
    (try! (ft-mint? connectivity-token u1000 node-id))
    (ok true)
  )
)

(define-public (submit-heartbeat (latency uint))
  (let ((node-id tx-sender)
        (current-block stacks-block-height))
    (match (map-get? nodes { node-id: node-id })
      node-data
      (let ((time-since-last (- current-block (get last-heartbeat node-data)))
            (stats (default-to
              { heartbeat-count: u0, cumulative-latency: u0, total-downtime: u0 }
              (map-get? node-stats { node-id: node-id }))))
        (asserts! (get is-active node-data) err-not-found)
        (asserts! (< latency u10000) err-invalid-input)
        (map-set nodes
          { node-id: node-id }
          {
            registered-at: (get registered-at node-data),
            last-heartbeat: current-block,
            total-uptime: (+ (get total-uptime node-data) time-since-last),
            average-latency: (/ (+ (get cumulative-latency stats) latency) 
                               (+ (get heartbeat-count stats) u1)),
            reward-balance: (get reward-balance node-data),
            is-active: true
          }
        )
        (map-set node-stats
          { node-id: node-id }
          {
            heartbeat-count: (+ (get heartbeat-count stats) u1),
            cumulative-latency: (+ (get cumulative-latency stats) latency),
            total-downtime: (get total-downtime stats)
          }
        )
        (ok true)
      )
      err-not-found
    )
  )
)

(define-public (calculate-rewards (node-id principal))
  (match (map-get? nodes { node-id: node-id })
    node-data
    (let ((uptime (get total-uptime node-data))
          (latency (get average-latency node-data))
          (base-reward (var-get reward-rate)))
      (if (>= uptime (var-get min-uptime-threshold))
        (let ((uptime-bonus (/ (* uptime base-reward) u100000))
              (latency-penalty (if (> latency u1000) (/ latency u100) u0))
              (final-reward (if (> uptime-bonus latency-penalty) 
                              (- uptime-bonus latency-penalty) 
                              u0)))
          (map-set nodes
            { node-id: node-id }
            (merge node-data { reward-balance: (+ (get reward-balance node-data) final-reward) })
          )
          (ok final-reward)
        )
        (ok u0)
      )
    )
    err-not-found
  )
)

(define-public (claim-rewards)
  (let ((node-id tx-sender))
    (match (map-get? nodes { node-id: node-id })
      node-data
      (let ((reward-amount (get reward-balance node-data)))
        (asserts! (> reward-amount u0) err-insufficient-balance)
        (try! (ft-mint? connectivity-token reward-amount node-id))
        (map-set nodes
          { node-id: node-id }
          (merge node-data { reward-balance: u0 })
        )
        (ok reward-amount)
      )
      err-not-found
    )
  )
)

(define-public (deactivate-node (node-id principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? nodes { node-id: node-id })
      node-data
      (begin
        (map-set nodes
          { node-id: node-id }
          (merge node-data { is-active: false })
        )
        (ok true)
      )
      err-not-found
    )
  )
)

(define-public (update-reward-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set reward-rate new-rate)
    (ok true)
  )
)

(define-public (update-min-uptime (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-uptime-threshold new-threshold)
    (ok true)
  )
)

(define-read-only (get-node-info (node-id principal))
  (map-get? nodes { node-id: node-id })
)

(define-read-only (get-node-stats (node-id principal))
  (map-get? node-stats { node-id: node-id })
)

(define-read-only (get-total-nodes)
  (var-get total-nodes)
)

(define-read-only (get-reward-rate)
  (var-get reward-rate)
)

(define-read-only (get-min-uptime-threshold)
  (var-get min-uptime-threshold)
)

(define-read-only (get-token-balance (node-id principal))
  (ft-get-balance connectivity-token node-id)
)

(define-read-only (get-contract-owner)
  contract-owner
)

(define-map leaderboard
  { node-id: principal }
  {
    performance-score: uint,
    last-updated: uint,
    rank-position: uint
  }
)

(define-data-var leaderboard-size uint u10)

(define-private (calculate-performance-score (node-id principal))
  (match (map-get? nodes { node-id: node-id })
    node-data
    (let ((uptime (get total-uptime node-data))
          (latency (get average-latency node-data))
          (rewards (get reward-balance node-data)))
      (if (and (> uptime u0) (get is-active node-data))
        (let ((uptime-score (* uptime u100))
              (latency-penalty (if (> latency u0) (/ u1000000 latency) u1000))
              (reward-bonus (* rewards u50)))
          (+ uptime-score latency-penalty reward-bonus))
        u0))
    u0))

(define-private (update-leaderboard-position (node-id principal))
  (let ((score (calculate-performance-score node-id)))
    (map-set leaderboard
      { node-id: node-id }
      {
        performance-score: score,
        last-updated: stacks-block-height,
        rank-position: u0
      })
    score))

(define-public (refresh-leaderboard)
  (begin
    (update-leaderboard-position tx-sender)
    (ok true)))

(define-read-only (get-top-performers (limit uint))
  (let ((max-limit (if (> limit (var-get leaderboard-size)) (var-get leaderboard-size) limit)))
    (ok max-limit)))

(define-read-only (get-node-rank (node-id principal))
  (match (map-get? leaderboard { node-id: node-id })
    entry (ok (some (get rank-position entry)))
    (ok none)))

(define-read-only (get-node-performance-score (node-id principal))
  (match (map-get? leaderboard { node-id: node-id })
    entry (ok (get performance-score entry))
    (ok (calculate-performance-score node-id))))

(define-public (update-leaderboard-size (new-size uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= new-size u5) (<= new-size u50)) err-invalid-input)
    (var-set leaderboard-size new-size)
    (ok true)))


(define-map delegations
  { delegator: principal, node-id: principal }
  {
    amount: uint,
    delegated-at: uint,
    unlock-height: uint,
    cumulative-rewards: uint
  }
)

(define-map node-delegation-totals
  { node-id: principal }
  { total-delegated: uint, delegator-count: uint }
)

(define-public (delegate-to-node (node-id principal) (amount uint))
  (let ((delegator tx-sender)
        (current-height stacks-block-height)
        (unlock-height (+ current-height (var-get delegation-lock-period)))
        (existing-total (default-to { total-delegated: u0, delegator-count: u0 }
                          (map-get? node-delegation-totals { node-id: node-id }))))
    (asserts! (>= amount (var-get min-delegation-amount)) err-invalid-input)
    (asserts! (is-some (map-get? nodes { node-id: node-id })) err-not-found)
    (asserts! (<= (+ (get total-delegated existing-total) amount) 
              (var-get max-delegation-per-node)) err-invalid-input)
    (asserts! (>= (ft-get-balance connectivity-token delegator) amount) err-insufficient-balance)
    (try! (ft-transfer? connectivity-token amount delegator (as-contract tx-sender)))
    (map-set delegations
      { delegator: delegator, node-id: node-id }
      {
        amount: amount,
        delegated-at: current-height,
        unlock-height: unlock-height,
        cumulative-rewards: u0
      })
    (map-set node-delegation-totals
      { node-id: node-id }
      {
        total-delegated: (+ (get total-delegated existing-total) amount),
        delegator-count: (+ (get delegator-count existing-total) u1)
      })
    (ok amount)))

(define-public (undelegate-from-node (node-id principal))
  (let ((delegator tx-sender))
    (match (map-get? delegations { delegator: delegator, node-id: node-id })
      delegation-data
      (let ((current-height stacks-block-height)
            (amount (get amount delegation-data))
            (existing-total (unwrap! (map-get? node-delegation-totals { node-id: node-id }) 
                            err-not-found)))
        (asserts! (>= current-height (get unlock-height delegation-data)) err-invalid-input)
        (try! (as-contract (ft-transfer? connectivity-token amount tx-sender delegator)))
        (map-delete delegations { delegator: delegator, node-id: node-id })
        (map-set node-delegation-totals
          { node-id: node-id }
          {
            total-delegated: (- (get total-delegated existing-total) amount),
            delegator-count: (- (get delegator-count existing-total) u1)
          })
        (ok amount))
      err-not-found)))

(define-public (claim-delegation-rewards (node-id principal))
  (let ((delegator tx-sender))
    (match (map-get? delegations { delegator: delegator, node-id: node-id })
      delegation-data
      (match (map-get? nodes { node-id: node-id })
        node-data
        (let ((node-rewards (get reward-balance node-data))
              (delegation-amount (get amount delegation-data))
              (total-delegated (get total-delegated (unwrap! (map-get? node-delegation-totals { node-id: node-id }) err-not-found)))
              (delegator-share (if (> total-delegated u0) 
                               (/ (* node-rewards delegation-amount (var-get delegation-reward-rate)) 
                                  (* total-delegated u100)) u0)))
          (asserts! (> delegator-share u0) err-insufficient-balance)
          (try! (ft-mint? connectivity-token delegator-share delegator))
          (map-set delegations
            { delegator: delegator, node-id: node-id }
            (merge delegation-data { cumulative-rewards: (+ (get cumulative-rewards delegation-data) delegator-share) }))
          (ok delegator-share))
        err-not-found)
      err-not-found)))

(define-read-only (get-delegation-info (delegator principal) (node-id principal))
  (map-get? delegations { delegator: delegator, node-id: node-id }))

(define-read-only (get-node-delegation-total (node-id principal))
  (map-get? node-delegation-totals { node-id: node-id }))


(define-constant err-reputation-threshold (err u105))
(define-constant violation-minor u1)
(define-constant violation-major u5)
(define-constant violation-critical u10)
(define-constant slash-threshold-minor u10)
(define-constant slash-threshold-major u25)
(define-constant slash-threshold-critical u50)

(define-map node-reputation
  { node-id: principal }
  {
    violation-points: uint,
    total-violations: uint,
    last-violation: uint,
    slash-count: uint,
    reputation-score: uint
  }
)

(define-data-var decay-rate uint u5)
(define-data-var slash-rate-minor uint u10)
(define-data-var slash-rate-major uint u25)
(define-data-var slash-rate-critical uint u50)

(define-private (apply-reputation-decay (node-id principal))
  (match (map-get? node-reputation { node-id: node-id })
    rep-data
    (let ((blocks-since-violation (- stacks-block-height (get last-violation rep-data)))
          (decay-amount (/ (* blocks-since-violation (var-get decay-rate)) u1000))
          (current-points (get violation-points rep-data))
          (new-points (if (> current-points decay-amount) (- current-points decay-amount) u0)))
      new-points)
    u0))

(define-public (record-violation (node-id principal) (severity uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? nodes { node-id: node-id })) err-not-found)
    (let ((current-rep (default-to 
            { violation-points: u0, total-violations: u0, last-violation: u0, slash-count: u0, reputation-score: u100 }
            (map-get? node-reputation { node-id: node-id })))
          (decayed-points (apply-reputation-decay node-id))
          (new-points (+ decayed-points severity))
          (new-total (+ (get total-violations current-rep) u1))
          (new-score (if (>= new-total u10) (- u100 (* (/ new-total u10) u5)) u100)))
      (map-set node-reputation
        { node-id: node-id }
        {
          violation-points: new-points,
          total-violations: new-total,
          last-violation: stacks-block-height,
          slash-count: (get slash-count current-rep),
          reputation-score: new-score
        })
      (try! (execute-slash-if-needed node-id new-points))
      (ok new-points))))

(define-private (execute-slash-if-needed (node-id principal) (points uint))
  (match (map-get? nodes { node-id: node-id })
    node-data
    (let ((reward-balance (get reward-balance node-data))
          (slash-percentage (if (>= points slash-threshold-critical) (var-get slash-rate-critical)
                            (if (>= points slash-threshold-major) (var-get slash-rate-major)
                            (if (>= points slash-threshold-minor) (var-get slash-rate-minor) u0))))
          (slash-amount (/ (* reward-balance slash-percentage) u100)))
      (if (> slash-amount u0)
        (let ((new-balance (- reward-balance slash-amount))
              (rep-data (unwrap! (map-get? node-reputation { node-id: node-id }) err-not-found)))
          (map-set nodes { node-id: node-id } (merge node-data { reward-balance: new-balance }))
          (map-set node-reputation { node-id: node-id } 
            (merge rep-data { slash-count: (+ (get slash-count rep-data) u1) }))
          (ok slash-amount))
        (ok u0)))
    (ok u0)))

(define-read-only (get-node-reputation (node-id principal))
  (map-get? node-reputation { node-id: node-id }))