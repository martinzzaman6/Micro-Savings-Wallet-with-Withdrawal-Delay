(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INSUFFICIENT-BALANCE (err u101))
(define-constant ERR-WITHDRAWAL-LOCKED (err u102))
(define-constant ERR-GOAL-NOT-REACHED (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-NOT-FOUND (err u105))
(define-constant ERR-INVALID-AMOUNT (err u106))
(define-constant ERR-INVALID-DELAY (err u107))
(define-constant ERR-EMERGENCY-PENALTY (err u108))

(define-constant MIN-WITHDRAWAL-DELAY u144)
(define-constant MAX-WITHDRAWAL-DELAY u8640)
(define-constant EMERGENCY-PENALTY-RATE u10)
(define-constant MIN-DEPOSIT-AMOUNT u1000000)

(define-constant STREAK-WINDOW u1440)
(define-constant MIN-STREAK-AMOUNT u500000)
(define-constant MAX-STREAK-MULTIPLIER u300)
(define-constant ERR-STREAK-BROKEN (err u112))

(define-data-var contract-balance uint u0)
(define-data-var total-wallets uint u0)
(define-data-var emergency-fund uint u0)

(define-constant MILESTONE-10-PERCENT u10)
(define-constant MILESTONE-25-PERCENT u25)
(define-constant MILESTONE-50-PERCENT u50)
(define-constant MILESTONE-75-PERCENT u75)
(define-constant MILESTONE-100-PERCENT u100)

(define-constant MILESTONE-REWARD-RATE u2)
(define-constant ERR-MILESTONE-CLAIMED (err u109))
(define-constant ERR-MILESTONE-NOT-REACHED (err u110))
(define-constant ERR-INSUFFICIENT-REWARD-POOL (err u111))

(define-constant CHALLENGE-REWARD-RATE u5)
(define-constant ERR-CHALLENGE-NOT-FOUND (err u113))
(define-constant ERR-CHALLENGE-ALREADY-JOINED (err u114))
(define-constant ERR-CHALLENGE-NOT-JOINED (err u115))
(define-constant ERR-CHALLENGE-NOT-COMPLETED (err u116))
(define-constant ERR-CHALLENGE-EXPIRED (err u117))
(define-constant ERR-INSUFFICIENT-CHALLENGE-POOL (err u118))

(define-constant MIN-RECURRING-INTERVAL u144)
(define-constant MAX-RECURRING-DEPOSITS u100)
(define-constant ERR-INVALID-INTERVAL (err u119))
(define-constant ERR-SCHEDULE-EXISTS (err u120))
(define-constant ERR-SCHEDULE-PAUSED (err u121))
(define-constant ERR-SCHEDULE-NOT-FOUND (err u122))

(define-constant ERR-BUDDY-REQUEST-EXISTS (err u123))
(define-constant ERR-BUDDY-ALREADY-PARTNERED (err u124))
(define-constant ERR-BUDDY-REQUEST-NOT-FOUND (err u125))
(define-constant ERR-BUDDY-GOALS-NOT-REACHED (err u126))
(define-constant ERR-BUDDY-REWARD-CLAIMED (err u127))
(define-constant ERR-CANNOT-BUDDY-SELF (err u128))
(define-constant BUDDY-REWARD-RATE u15)

(define-data-var buddy-reward-pool uint u0)

(define-data-var challenge-pool uint u0)
(define-data-var total-challenges uint u0)

(define-data-var milestone-reward-pool uint u0)

(define-map wallets
  { owner: principal }
  {
    balance: uint,
    goal-amount: uint,
    withdrawal-delay: uint,
    last-deposit-block: uint,
    withdrawal-enabled-block: uint,
    total-deposits: uint,
    created-block: uint,
    emergency-withdrawals: uint
  }
)

(define-map withdrawal-requests
  { owner: principal, request-id: uint }
  {
    amount: uint,
    requested-block: uint,
    withdrawal-type: (string-ascii 20),
    processed: bool
  }
)

(define-map user-withdrawal-count
  { owner: principal }
  { count: uint }
)

(define-private (get-wallet-info (owner principal))
  (default-to 
    {
      balance: u0,
      goal-amount: u0,
      withdrawal-delay: u0,
      last-deposit-block: u0,
      withdrawal-enabled-block: u0,
      total-deposits: u0,
      created-block: u0,
      emergency-withdrawals: u0
    }
    (map-get? wallets { owner: owner })
  )
)

(define-private (calculate-penalty (amount uint))
  (/ (* amount EMERGENCY-PENALTY-RATE) u100)
)

(define-private (get-next-withdrawal-id (owner principal))
  (let ((current-count (default-to { count: u0 } (map-get? user-withdrawal-count { owner: owner }))))
    (get count current-count)
  )
)

(define-private (increment-withdrawal-count (owner principal))
  (let ((current-count (get-next-withdrawal-id owner)))
    (map-set user-withdrawal-count 
      { owner: owner } 
      { count: (+ current-count u1) }
    )
  )
)

(define-public (create-wallet (goal-amount uint) (withdrawal-delay uint))
  (let (
    (wallet-exists (is-some (map-get? wallets { owner: tx-sender })))
    (current-block stacks-block-height)
  )
    (asserts! (not wallet-exists) ERR-ALREADY-EXISTS)
    (asserts! (>= withdrawal-delay MIN-WITHDRAWAL-DELAY) ERR-INVALID-DELAY)
    (asserts! (<= withdrawal-delay MAX-WITHDRAWAL-DELAY) ERR-INVALID-DELAY)
    (asserts! (> goal-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set wallets
      { owner: tx-sender }
      {
        balance: u0,
        goal-amount: goal-amount,
        withdrawal-delay: withdrawal-delay,
        last-deposit-block: current-block,
        withdrawal-enabled-block: (+ current-block withdrawal-delay),
        total-deposits: u0,
        created-block: current-block,
        emergency-withdrawals: u0
      }
    )
    
    (var-set total-wallets (+ (var-get total-wallets) u1))
    (ok true)
  )
)

(define-public (deposit (amount uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (current-block stacks-block-height)
    (new-balance (+ (get balance wallet) amount))
    (new-total-deposits (+ (get total-deposits wallet) amount))
  )
    (asserts! (> amount MIN-DEPOSIT-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set wallets
      { owner: tx-sender }
      (merge wallet {
        balance: new-balance,
        last-deposit-block: current-block,
        withdrawal-enabled-block: (+ current-block (get withdrawal-delay wallet)),
        total-deposits: new-total-deposits
      })
    )
    
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (update-challenge-progress tx-sender amount)
    (ok new-balance)
  )
)

(define-public (request-withdrawal (amount uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (current-block stacks-block-height)
    (request-id (get-next-withdrawal-id tx-sender))
  )
    (asserts! (> (get balance wallet) u0) ERR-NOT-FOUND)
    (asserts! (>= (get balance wallet) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-block (get withdrawal-enabled-block wallet)) ERR-WITHDRAWAL-LOCKED)
    
    (map-set withdrawal-requests
      { owner: tx-sender, request-id: request-id }
      {
        amount: amount,
        requested-block: current-block,
        withdrawal-type: "regular",
        processed: false
      }
    )
    
    (increment-withdrawal-count tx-sender)
    (ok request-id)
  )
)

(define-public (execute-withdrawal (request-id uint))
  (let (
    (request (unwrap! (map-get? withdrawal-requests { owner: tx-sender, request-id: request-id }) ERR-NOT-FOUND))
    (wallet (get-wallet-info tx-sender))
    (withdrawal-amount (get amount request))
  )
    (asserts! (not (get processed request)) ERR-UNAUTHORIZED)
    (asserts! (>= (get balance wallet) withdrawal-amount) ERR-INSUFFICIENT-BALANCE)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender tx-sender)))
    
    (map-set wallets
      { owner: tx-sender }
      (merge wallet {
        balance: (- (get balance wallet) withdrawal-amount)
      })
    )
    
    (map-set withdrawal-requests
      { owner: tx-sender, request-id: request-id }
      (merge request { processed: true })
    )
    
    (var-set contract-balance (- (var-get contract-balance) withdrawal-amount))
    (ok withdrawal-amount)
  )
)

(define-public (emergency-withdrawal (amount uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (penalty (calculate-penalty amount))
    (net-amount (- amount penalty))
  )
    (asserts! (> (get balance wallet) u0) ERR-NOT-FOUND)
    (asserts! (>= (get balance wallet) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    
    (try! (as-contract (stx-transfer? net-amount tx-sender tx-sender)))
    
    (map-set wallets
      { owner: tx-sender }
      (merge wallet {
        balance: (- (get balance wallet) amount),
        emergency-withdrawals: (+ (get emergency-withdrawals wallet) u1)
      })
    )
    
    (var-set contract-balance (- (var-get contract-balance) net-amount))
    (var-set emergency-fund (+ (var-get emergency-fund) penalty))
    
    (ok { withdrawn: net-amount, penalty: penalty })
  )
)

(define-public (check-goal-status)
  (let ((wallet (get-wallet-info tx-sender)))
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (ok (>= (get balance wallet) (get goal-amount wallet)))
  )
)

(define-public (update-goal (new-goal uint))
  (let ((wallet (get-wallet-info tx-sender)))
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (asserts! (> new-goal u0) ERR-INVALID-AMOUNT)
    
    (map-set wallets
      { owner: tx-sender }
      (merge wallet { goal-amount: new-goal })
    )
    (ok new-goal)
  )
)

(define-public (extend-withdrawal-delay (additional-blocks uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (current-block stacks-block-height)
    (new-delay (+ (get withdrawal-delay wallet) additional-blocks))
  )
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (asserts! (<= new-delay MAX-WITHDRAWAL-DELAY) ERR-INVALID-DELAY)
    
    (map-set wallets
      { owner: tx-sender }
      (merge wallet {
        withdrawal-delay: new-delay,
        withdrawal-enabled-block: (+ current-block new-delay)
      })
    )
    (ok new-delay)
  )
)

(define-read-only (get-wallet-balance (owner principal))
  (get balance (get-wallet-info owner))
)

(define-read-only (get-wallet-goal (owner principal))
  (get goal-amount (get-wallet-info owner))
)

(define-read-only (get-withdrawal-status (owner principal))
  (let (
    (wallet (get-wallet-info owner))
    (current-block stacks-block-height)
  )
    {
      can-withdraw: (>= current-block (get withdrawal-enabled-block wallet)),
      blocks-remaining: (if (>= current-block (get withdrawal-enabled-block wallet)) 
                         u0 
                         (- (get withdrawal-enabled-block wallet) current-block)),
      goal-reached: (>= (get balance wallet) (get goal-amount wallet))
    }
  )
)

(define-read-only (get-contract-stats)
  {
    total-wallets: (var-get total-wallets),
    total-balance: (var-get contract-balance),
    emergency-fund: (var-get emergency-fund)
  }
)

(define-read-only (get-withdrawal-request (owner principal) (request-id uint))
  (map-get? withdrawal-requests { owner: owner, request-id: request-id })
)

(define-read-only (get-user-stats (owner principal))
  (let ((wallet (get-wallet-info owner)))
    {
      wallet-info: wallet,
      withdrawal-count: (get count (default-to { count: u0 } (map-get? user-withdrawal-count { owner: owner }))),
      goal-progress: (if (> (get goal-amount wallet) u0)
                       (/ (* (get balance wallet) u100) (get goal-amount wallet))
                       u0)
    }
  )
)



(define-map user-milestones
  { owner: principal }
  {
    milestone-10-claimed: bool,
    milestone-25-claimed: bool,
    milestone-50-claimed: bool,
    milestone-75-claimed: bool,
    milestone-100-claimed: bool,
    total-rewards-earned: uint
  }
)

(define-private (get-milestone-info (owner principal))
  (default-to
    {
      milestone-10-claimed: false,
      milestone-25-claimed: false,
      milestone-50-claimed: false,
      milestone-75-claimed: false,
      milestone-100-claimed: false,
      total-rewards-earned: u0
    }
    (map-get? user-milestones { owner: owner })
  )
)

(define-private (calculate-milestone-reward (goal-amount uint))
  (/ (* goal-amount MILESTONE-REWARD-RATE) u100)
)

(define-private (fund-milestone-pool (amount uint))
  (var-set milestone-reward-pool (+ (var-get milestone-reward-pool) amount))
)

(define-public (claim-milestone-reward (milestone-percent uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (milestones (get-milestone-info tx-sender))
    (current-progress (if (> (get goal-amount wallet) u0)
                        (/ (* (get balance wallet) u100) (get goal-amount wallet))
                        u0))
    (reward-amount (calculate-milestone-reward (get goal-amount wallet)))
  )
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (asserts! (>= current-progress milestone-percent) ERR-MILESTONE-NOT-REACHED)
    (asserts! (>= (var-get milestone-reward-pool) reward-amount) ERR-INSUFFICIENT-REWARD-POOL)
    
    (asserts! (if (is-eq milestone-percent MILESTONE-10-PERCENT)
                (not (get milestone-10-claimed milestones))
                (if (is-eq milestone-percent MILESTONE-25-PERCENT)
                  (not (get milestone-25-claimed milestones))
                  (if (is-eq milestone-percent MILESTONE-50-PERCENT)
                    (not (get milestone-50-claimed milestones))
                    (if (is-eq milestone-percent MILESTONE-75-PERCENT)
                      (not (get milestone-75-claimed milestones))
                      (not (get milestone-100-claimed milestones)))))) ERR-MILESTONE-CLAIMED)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
    
    (map-set user-milestones
      { owner: tx-sender }
      (merge milestones
        {
          milestone-10-claimed: (if (is-eq milestone-percent MILESTONE-10-PERCENT) true (get milestone-10-claimed milestones)),
          milestone-25-claimed: (if (is-eq milestone-percent MILESTONE-25-PERCENT) true (get milestone-25-claimed milestones)),
          milestone-50-claimed: (if (is-eq milestone-percent MILESTONE-50-PERCENT) true (get milestone-50-claimed milestones)),
          milestone-75-claimed: (if (is-eq milestone-percent MILESTONE-75-PERCENT) true (get milestone-75-claimed milestones)),
          milestone-100-claimed: (if (is-eq milestone-percent MILESTONE-100-PERCENT) true (get milestone-100-claimed milestones)),
          total-rewards-earned: (+ (get total-rewards-earned milestones) reward-amount)
        }))
    
    (var-set milestone-reward-pool (- (var-get milestone-reward-pool) reward-amount))
    (ok reward-amount)
  )
)

(define-read-only (get-milestone-status (owner principal))
  (let (
    (wallet (get-wallet-info owner))
    (milestones (get-milestone-info owner))
    (current-progress (if (> (get goal-amount wallet) u0)
                        (/ (* (get balance wallet) u100) (get goal-amount wallet))
                        u0))
  )
    {
      current-progress: current-progress,
      milestone-10-available: (and (>= current-progress MILESTONE-10-PERCENT) (not (get milestone-10-claimed milestones))),
      milestone-25-available: (and (>= current-progress MILESTONE-25-PERCENT) (not (get milestone-25-claimed milestones))),
      milestone-50-available: (and (>= current-progress MILESTONE-50-PERCENT) (not (get milestone-50-claimed milestones))),
      milestone-75-available: (and (>= current-progress MILESTONE-75-PERCENT) (not (get milestone-75-claimed milestones))),
      milestone-100-available: (and (>= current-progress MILESTONE-100-PERCENT) (not (get milestone-100-claimed milestones))),
      milestones-claimed: milestones
    }
  )
)

(define-read-only (get-milestone-reward-pool)
  (var-get milestone-reward-pool)
)


(define-map user-streaks
  { owner: principal }
  {
    current-streak: uint,
    longest-streak: uint,
    last-deposit-period: uint,
    streak-start-block: uint,
    total-streak-deposits: uint
  }
)

(define-private (get-streak-info (owner principal))
  (default-to
    {
      current-streak: u0,
      longest-streak: u0,
      last-deposit-period: u0,
      streak-start-block: u0,
      total-streak-deposits: u0
    }
    (map-get? user-streaks { owner: owner })
  )
)

(define-private (get-current-period (current-block uint))
  (/ current-block STREAK-WINDOW)
)

(define-private (calculate-streak-multiplier (streak-count uint))
  (let ((multiplier (+ u100 (* streak-count u10))))
    (if (> multiplier MAX-STREAK-MULTIPLIER) MAX-STREAK-MULTIPLIER multiplier)
  )
)

(define-private (update-streak (owner principal) (deposit-amount uint) (current-block uint))
  (let (
    (streak-info (get-streak-info owner))
    (current-period (get-current-period current-block))
    (last-period (get last-deposit-period streak-info))
    (is-consecutive (is-eq current-period (+ last-period u1)))
    (is-same-period (is-eq current-period last-period))
    (meets-minimum (>= deposit-amount MIN-STREAK-AMOUNT))
  )
    (if meets-minimum
      (if (or is-consecutive is-same-period)
        (let ((new-streak (if is-same-period 
                            (get current-streak streak-info)
                            (+ (get current-streak streak-info) u1))))
          (map-set user-streaks
            { owner: owner }
            {
              current-streak: new-streak,
              longest-streak: (if (> new-streak (get longest-streak streak-info))
                               new-streak
                               (get longest-streak streak-info)),
              last-deposit-period: current-period,
              streak-start-block: (if (is-eq (get current-streak streak-info) u0)
                                   current-block
                                   (get streak-start-block streak-info)),
              total-streak-deposits: (+ (get total-streak-deposits streak-info) deposit-amount)
            }
          )
        )
        (map-set user-streaks
          { owner: owner }
          {
            current-streak: u1,
            longest-streak: (get longest-streak streak-info),
            last-deposit-period: current-period,
            streak-start-block: current-block,
            total-streak-deposits: deposit-amount
          }
        )
      )
      true
    )
  )
)

(define-read-only (get-streak-status (owner principal))
  (let (
    (streak-info (get-streak-info owner))
    (current-period (get-current-period stacks-block-height))
    (last-period (get last-deposit-period streak-info))
    (periods-since-last (- current-period last-period))
  )
    {
      current-streak: (get current-streak streak-info),
      longest-streak: (get longest-streak streak-info),
      streak-multiplier: (calculate-streak-multiplier (get current-streak streak-info)),
      is-active: (<= periods-since-last u1),
      periods-until-break: (if (<= periods-since-last u1) u0 u0),
      total-streak-value: (get total-streak-deposits streak-info)
    }
  )
)


(define-map challenges
  { challenge-id: uint }
  {
    name: (string-ascii 30),
    description: (string-ascii 100),
    duration-blocks: uint,
    min-deposit-amount: uint,
    required-deposits: uint,
    reward-multiplier: uint,
    max-participants: uint,
    current-participants: uint,
    created-block: uint,
    is-active: bool
  }
)

(define-map user-challenges
  { owner: principal, challenge-id: uint }
  {
    joined-block: uint,
    deposits-made: uint,
    total-deposited: uint,
    completed: bool,
    reward-claimed: bool
  }
)

(define-public (create-challenge (name (string-ascii 30)) (description (string-ascii 100)) 
                               (duration-blocks uint) (min-deposit uint) (required-deposits uint) 
                               (reward-multiplier uint) (max-participants uint))
  (let ((challenge-id (var-get total-challenges)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
    (asserts! (> required-deposits u0) ERR-INVALID-AMOUNT)
    
    (map-set challenges
      { challenge-id: challenge-id }
      {
        name: name,
        description: description,
        duration-blocks: duration-blocks,
        min-deposit-amount: min-deposit,
        required-deposits: required-deposits,
        reward-multiplier: reward-multiplier,
        max-participants: max-participants,
        current-participants: u0,
        created-block: stacks-block-height,
        is-active: true
      }
    )
    
    (var-set total-challenges (+ challenge-id u1))
    (ok challenge-id)
  )
)

(define-public (join-challenge (challenge-id uint))
  (let (
    (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) ERR-CHALLENGE-NOT-FOUND))
    (wallet (get-wallet-info tx-sender))
    (existing-participation (map-get? user-challenges { owner: tx-sender, challenge-id: challenge-id }))
  )
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (asserts! (get is-active challenge) ERR-CHALLENGE-EXPIRED)
    (asserts! (is-none existing-participation) ERR-CHALLENGE-ALREADY-JOINED)
    (asserts! (< (get current-participants challenge) (get max-participants challenge)) ERR-CHALLENGE-EXPIRED)
    
    (map-set user-challenges
      { owner: tx-sender, challenge-id: challenge-id }
      {
        joined-block: stacks-block-height,
        deposits-made: u0,
        total-deposited: u0,
        completed: false,
        reward-claimed: false
      }
    )
    
    (map-set challenges
      { challenge-id: challenge-id }
      (merge challenge { current-participants: (+ (get current-participants challenge) u1) })
    )
    
    (ok true)
  )
)

(define-private (update-challenge-progress (owner principal) (deposit-amount uint))
  (let ((current-challenges (list u0 u1 u2 u3 u4)))
    (fold check-and-update-challenge current-challenges { owner: owner, amount: deposit-amount })
  )
)


(define-private (check-and-update-challenge (challenge-id uint) (data { owner: principal, amount: uint }))
  (match (map-get? user-challenges { owner: (get owner data), challenge-id: challenge-id })
    user-challenge
    (match (map-get? challenges { challenge-id: challenge-id })
      challenge
      (if (and (get is-active challenge) (not (get completed user-challenge)))
        (let (
          (new-deposits (+ (get deposits-made user-challenge) u1))
          (new-total (+ (get total-deposited user-challenge) (get amount data)))
          (challenge-completed (>= new-deposits (get required-deposits challenge)))
        )
          (if (>= (get amount data) (get min-deposit-amount challenge))
            (begin
              (map-set user-challenges
                { owner: (get owner data), challenge-id: challenge-id }
                (merge user-challenge {
                  deposits-made: new-deposits,
                  total-deposited: new-total,
                  completed: challenge-completed
                })
              )
              data
            )
            data
          )
        )
        data
      )
      data
    )
    data
  )
)



(define-public (claim-challenge-reward (challenge-id uint))
  (let (
    (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) ERR-CHALLENGE-NOT-FOUND))
    (user-challenge (unwrap! (map-get? user-challenges { owner: tx-sender, challenge-id: challenge-id }) ERR-CHALLENGE-NOT-JOINED))
    (reward-amount (/ (* (get total-deposited user-challenge) (get reward-multiplier challenge)) u100))
  )
    (asserts! (get completed user-challenge) ERR-CHALLENGE-NOT-COMPLETED)
    (asserts! (not (get reward-claimed user-challenge)) ERR-MILESTONE-CLAIMED)
    (asserts! (>= (var-get challenge-pool) reward-amount) ERR-INSUFFICIENT-CHALLENGE-POOL)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
    
    (map-set user-challenges
      { owner: tx-sender, challenge-id: challenge-id }
      (merge user-challenge { reward-claimed: true })
    )
    
    (var-set challenge-pool (- (var-get challenge-pool) reward-amount))
    (ok reward-amount)
  )
)

(define-read-only (get-challenge-info (challenge-id uint))
  (map-get? challenges { challenge-id: challenge-id })
)

(define-read-only (get-user-challenge-progress (owner principal) (challenge-id uint))
  (map-get? user-challenges { owner: owner, challenge-id: challenge-id })
)

(define-read-only (get-active-challenges)
  (let ((challenge-ids (list u0 u1 u2 u3 u4)))
    (filter is-challenge-active (map get-challenge-with-id challenge-ids))
  )
)

(define-private (get-challenge-with-id (challenge-id uint))
  (map-get? challenges { challenge-id: challenge-id })
)

(define-private (is-challenge-active (challenge (optional { name: (string-ascii 30), description: (string-ascii 100), duration-blocks: uint, min-deposit-amount: uint, required-deposits: uint, reward-multiplier: uint, max-participants: uint, current-participants: uint, created-block: uint, is-active: bool })))
  (match challenge some-challenge (get is-active some-challenge) false)
)

(define-public (fund-challenge-pool (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set challenge-pool (+ (var-get challenge-pool) amount))
    (ok true)
  )
)


(define-map recurring-schedules
  { owner: principal }
  {
    deposit-amount: uint,
    interval-blocks: uint,
    next-deposit-block: uint,
    total-recurring-deposits: uint,
    is-active: bool,
    created-block: uint
  }
)

(define-private (get-schedule-info (owner principal))
  (default-to
    {
      deposit-amount: u0,
      interval-blocks: u0,
      next-deposit-block: u0,
      total-recurring-deposits: u0,
      is-active: false,
      created-block: u0
    }
    (map-get? recurring-schedules { owner: owner })
  )
)

(define-public (create-recurring-deposit (deposit-amount uint) (interval-blocks uint))
  (let (
    (wallet (get-wallet-info tx-sender))
    (existing-schedule (get-schedule-info tx-sender))
    (current-block stacks-block-height)
  )
    (asserts! (> (get goal-amount wallet) u0) ERR-NOT-FOUND)
    (asserts! (>= deposit-amount MIN-DEPOSIT-AMOUNT) ERR-INVALID-AMOUNT)
    (asserts! (>= interval-blocks MIN-RECURRING-INTERVAL) ERR-INVALID-INTERVAL)
    (asserts! (is-eq (get deposit-amount existing-schedule) u0) ERR-SCHEDULE-EXISTS)
    
    (map-set recurring-schedules
      { owner: tx-sender }
      {
        deposit-amount: deposit-amount,
        interval-blocks: interval-blocks,
        next-deposit-block: (+ current-block interval-blocks),
        total-recurring-deposits: u0,
        is-active: true,
        created-block: current-block
      }
    )
    (ok true)
  )
)

(define-public (execute-recurring-deposit)
  (let (
    (schedule (get-schedule-info tx-sender))
    (current-block stacks-block-height)
    (wallet (get-wallet-info tx-sender))
  )
    (asserts! (> (get deposit-amount schedule) u0) ERR-SCHEDULE-NOT-FOUND)
    (asserts! (get is-active schedule) ERR-SCHEDULE-PAUSED)
    (asserts! (>= current-block (get next-deposit-block schedule)) ERR-WITHDRAWAL-LOCKED)
    (asserts! (< (get total-recurring-deposits schedule) MAX-RECURRING-DEPOSITS) ERR-INVALID-AMOUNT)
    
    (try! (deposit (get deposit-amount schedule)))
    
    (map-set recurring-schedules
      { owner: tx-sender }
      (merge schedule {
        next-deposit-block: (+ current-block (get interval-blocks schedule)),
        total-recurring-deposits: (+ (get total-recurring-deposits schedule) u1)
      })
    )
    (ok (get deposit-amount schedule))
  )
)

(define-public (pause-recurring-deposit)
  (let ((schedule (get-schedule-info tx-sender)))
    (asserts! (> (get deposit-amount schedule) u0) ERR-SCHEDULE-NOT-FOUND)
    (asserts! (get is-active schedule) ERR-SCHEDULE-PAUSED)
    
    (map-set recurring-schedules
      { owner: tx-sender }
      (merge schedule { is-active: false })
    )
    (ok true)
  )
)

(define-public (resume-recurring-deposit)
  (let (
    (schedule (get-schedule-info tx-sender))
    (current-block stacks-block-height)
  )
    (asserts! (> (get deposit-amount schedule) u0) ERR-SCHEDULE-NOT-FOUND)
    (asserts! (not (get is-active schedule)) ERR-SCHEDULE-EXISTS)
    
    (map-set recurring-schedules
      { owner: tx-sender }
      (merge schedule {
        is-active: true,
        next-deposit-block: (+ current-block (get interval-blocks schedule))
      })
    )
    (ok true)
  )
)

(define-read-only (get-recurring-schedule (owner principal))
  (let (
    (schedule (get-schedule-info owner))
    (current-block stacks-block-height)
  )
    {
      schedule: schedule,
      is-due: (and (get is-active schedule) (>= current-block (get next-deposit-block schedule))),
      blocks-until-next: (if (>= current-block (get next-deposit-block schedule))
                          u0
                          (- (get next-deposit-block schedule) current-block))
    }
  )
)

(define-map buddy-partnerships
  { partner-a: principal, partner-b: principal }
  {
    partnership-block: uint,
    both-goals-reached: bool,
    reward-claimed-a: bool,
    reward-claimed-b: bool,
    partnership-active: bool
  }
)

(define-map buddy-stats
  { user: principal }
  {
    current-buddy: (optional principal),
    total-partnerships: uint,
    successful-partnerships: uint,
    pending-request-from: (optional principal),
    pending-request-to: (optional principal)
  }
)

(define-private (get-buddy-stats (user principal))
  (default-to
    {
      current-buddy: none,
      total-partnerships: u0,
      successful-partnerships: u0,
      pending-request-from: none,
      pending-request-to: none
    }
    (map-get? buddy-stats { user: user })
  )
)

(define-public (send-buddy-request (buddy principal))
  (let (
    (sender-stats (get-buddy-stats tx-sender))
    (buddy-stats-data (get-buddy-stats buddy))
    (sender-wallet (get-wallet-info tx-sender))
  )
    (asserts! (not (is-eq tx-sender buddy)) ERR-CANNOT-BUDDY-SELF)
    (asserts! (> (get goal-amount sender-wallet) u0) ERR-NOT-FOUND)
    (asserts! (is-none (get current-buddy sender-stats)) ERR-BUDDY-ALREADY-PARTNERED)
    (asserts! (is-none (get pending-request-to sender-stats)) ERR-BUDDY-REQUEST-EXISTS)
    
    (map-set buddy-stats { user: tx-sender } (merge sender-stats { pending-request-to: (some buddy) }))
    (map-set buddy-stats { user: buddy } (merge buddy-stats-data { pending-request-from: (some tx-sender) }))
    (ok true)
  )
)

(define-public (accept-buddy-request (requester principal))
  (let (
    (acceptor-stats (get-buddy-stats tx-sender))
    (requester-stats (get-buddy-stats requester))
  )
    (asserts! (is-eq (get pending-request-from acceptor-stats) (some requester)) ERR-BUDDY-REQUEST-NOT-FOUND)
    (asserts! (is-none (get current-buddy acceptor-stats)) ERR-BUDDY-ALREADY-PARTNERED)
    
    (map-set buddy-partnerships
      { partner-a: requester, partner-b: tx-sender }
      {
        partnership-block: stacks-block-height,
        both-goals-reached: false,
        reward-claimed-a: false,
        reward-claimed-b: false,
        partnership-active: true
      }
    )
    
    (map-set buddy-stats { user: tx-sender }
      (merge acceptor-stats {
        current-buddy: (some requester),
        pending-request-from: none,
        total-partnerships: (+ (get total-partnerships acceptor-stats) u1)
      })
    )
    (map-set buddy-stats { user: requester }
      (merge requester-stats {
        current-buddy: (some tx-sender),
        pending-request-to: none,
        total-partnerships: (+ (get total-partnerships requester-stats) u1)
      })
    )
    (ok true)
  )
)

(define-public (end-buddy-partnership)
  (let (
    (user-stats (get-buddy-stats tx-sender))
    (buddy (unwrap! (get current-buddy user-stats) ERR-BUDDY-REQUEST-NOT-FOUND))
    (buddy-stats-data (get-buddy-stats buddy))
  )
    (map-set buddy-stats { user: tx-sender } (merge user-stats { current-buddy: none }))
    (map-set buddy-stats { user: buddy } (merge buddy-stats-data { current-buddy: none }))
    (ok true)
  )
)

(define-public (claim-buddy-reward)
  (let (
    (user-stats (get-buddy-stats tx-sender))
    (buddy (unwrap! (get current-buddy user-stats) ERR-BUDDY-REQUEST-NOT-FOUND))
    (partnership-opt (map-get? buddy-partnerships { partner-a: buddy, partner-b: tx-sender }))
    (partnership-rev (map-get? buddy-partnerships { partner-a: tx-sender, partner-b: buddy }))
    (partnership (unwrap! (if (is-some partnership-opt) partnership-opt partnership-rev) ERR-BUDDY-REQUEST-NOT-FOUND))
    (user-wallet (get-wallet-info tx-sender))
    (buddy-wallet (get-wallet-info buddy))
    (both-reached (and (>= (get balance user-wallet) (get goal-amount user-wallet))
                      (>= (get balance buddy-wallet) (get goal-amount buddy-wallet))))
    (reward (/ (* (get goal-amount user-wallet) BUDDY-REWARD-RATE) u100))
  )
    (asserts! both-reached ERR-BUDDY-GOALS-NOT-REACHED)
    (asserts! (>= (var-get buddy-reward-pool) reward) ERR-INSUFFICIENT-REWARD-POOL)
    
    (try! (as-contract (stx-transfer? reward tx-sender tx-sender)))
    (var-set buddy-reward-pool (- (var-get buddy-reward-pool) reward))
    
    (map-set buddy-stats { user: tx-sender }
      (merge user-stats { successful-partnerships: (+ (get successful-partnerships user-stats) u1) })
    )
    (ok reward)
  )
)

(define-read-only (get-buddy-info (user principal))
  (get-buddy-stats user)
)

(define-read-only (get-buddy-progress (user principal))
  (let (
    (user-stats (get-buddy-stats user))
    (user-wallet (get-wallet-info user))
    (buddy-opt (get current-buddy user-stats))
  )
    (match buddy-opt
      buddy-principal
      (let ((buddy-wallet (get-wallet-info buddy-principal)))
        {
          has-buddy: true,
          user-progress: (if (> (get goal-amount user-wallet) u0)
                           (/ (* (get balance user-wallet) u100) (get goal-amount user-wallet))
                           u0),
          buddy-progress: (if (> (get goal-amount buddy-wallet) u0)
                            (/ (* (get balance buddy-wallet) u100) (get goal-amount buddy-wallet))
                            u0),
          both-ready: (and (>= (get balance user-wallet) (get goal-amount user-wallet))
                          (>= (get balance buddy-wallet) (get goal-amount buddy-wallet)))
        }
      )
      { has-buddy: false, user-progress: u0, buddy-progress: u0, both-ready: false }
    )
  )
)

(define-public (fund-buddy-pool (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set buddy-reward-pool (+ (var-get buddy-reward-pool) amount))
    (ok true)
  )
)