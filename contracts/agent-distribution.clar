;; Insurance Marketing Organization Distribution Platform
;; Agent recruitment, training, and commission management

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))

(define-map agents
  { agent-id: principal }
  {
    agent-name: (string-ascii 100),
    recruitment-date: uint,
    status: (string-ascii 20),
    tier-level: uint,
    total-sales: uint,
    active: bool
  }
)

(define-map training-modules
  { module-id: uint }
  {
    module-name: (string-ascii 100),
    description: (string-ascii 200),
    duration-hours: uint,
    required: bool,
    created-date: uint
  }
)

(define-map agent-training
  { agent-id: principal, module-id: uint }
  {
    completion-date: uint,
    score: uint,
    certified: bool
  }
)

(define-map support-tickets
  { ticket-id: uint }
  {
    agent-id: principal,
    issue-type: (string-ascii 50),
    description: (string-ascii 200),
    created-date: uint,
    status: (string-ascii 20),
    resolved: bool
  }
)

(define-map commission-records
  { commission-id: uint }
  {
    agent-id: principal,
    policy-id: (string-ascii 50),
    sale-amount: uint,
    commission-rate: uint,
    commission-amount: uint,
    payment-date: uint,
    paid: bool
  }
)

(define-data-var module-nonce uint u0)
(define-data-var ticket-nonce uint u0)
(define-data-var commission-nonce uint u0)

(define-public (recruit-agent (agent-id principal) (agent-name (string-ascii 100)) (tier-level uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? agents { agent-id: agent-id })) err-already-exists)
    (ok (map-set agents
      { agent-id: agent-id }
      {
        agent-name: agent-name,
        recruitment-date: stacks-block-height,
        status: "active",
        tier-level: tier-level,
        total-sales: u0,
        active: true
      }
    ))
  )
)

(define-public (update-agent-status (agent-id principal) (new-status (string-ascii 20)))
  (let ((agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set agents
      { agent-id: agent-id }
      (merge agent { status: new-status })
    ))
  )
)

(define-public (create-training-module (module-name (string-ascii 100)) (description (string-ascii 200)) (duration-hours uint) (required bool))
  (let ((module-id (var-get module-nonce)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set module-nonce (+ module-id u1))
    (ok (map-set training-modules
      { module-id: module-id }
      {
        module-name: module-name,
        description: description,
        duration-hours: duration-hours,
        required: required,
        created-date: stacks-block-height
      }
    ))
  )
)

(define-public (complete-training (module-id uint) (score uint))
  (let ((agent (unwrap! (map-get? agents { agent-id: tx-sender }) err-not-found)))
    (asserts! (get active agent) err-unauthorized)
    (asserts! (<= score u100) err-invalid-amount)
    (ok (map-set agent-training
      { agent-id: tx-sender, module-id: module-id }
      {
        completion-date: stacks-block-height,
        score: score,
        certified: (>= score u70)
      }
    ))
  )
)

(define-public (submit-support-ticket (issue-type (string-ascii 50)) (description (string-ascii 200)))
  (let 
    (
      (agent (unwrap! (map-get? agents { agent-id: tx-sender }) err-not-found))
      (ticket-id (var-get ticket-nonce))
    )
    (asserts! (get active agent) err-unauthorized)
    (var-set ticket-nonce (+ ticket-id u1))
    (ok (map-set support-tickets
      { ticket-id: ticket-id }
      {
        agent-id: tx-sender,
        issue-type: issue-type,
        description: description,
        created-date: stacks-block-height,
        status: "open",
        resolved: false
      }
    ))
  )
)

(define-public (resolve-ticket (ticket-id uint))
  (let ((ticket (unwrap! (map-get? support-tickets { ticket-id: ticket-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set support-tickets
      { ticket-id: ticket-id }
      (merge ticket { status: "resolved", resolved: true })
    ))
  )
)

(define-public (record-commission (agent-id principal) (policy-id (string-ascii 50)) (sale-amount uint) (commission-rate uint))
  (let 
    (
      (agent (unwrap! (map-get? agents { agent-id: agent-id }) err-not-found))
      (commission-id (var-get commission-nonce))
      (commission-amount (/ (* sale-amount commission-rate) u100))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= commission-rate u100) err-invalid-amount)
    (var-set commission-nonce (+ commission-id u1))
    (map-set agents
      { agent-id: agent-id }
      (merge agent { total-sales: (+ (get total-sales agent) sale-amount) })
    )
    (ok (map-set commission-records
      { commission-id: commission-id }
      {
        agent-id: agent-id,
        policy-id: policy-id,
        sale-amount: sale-amount,
        commission-rate: commission-rate,
        commission-amount: commission-amount,
        payment-date: stacks-block-height,
        paid: false
      }
    ))
  )
)

(define-public (mark-commission-paid (commission-id uint))
  (let ((commission (unwrap! (map-get? commission-records { commission-id: commission-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set commission-records
      { commission-id: commission-id }
      (merge commission { paid: true })
    ))
  )
)

(define-read-only (get-agent (agent-id principal))
  (map-get? agents { agent-id: agent-id })
)

(define-read-only (get-training-module (module-id uint))
  (map-get? training-modules { module-id: module-id })
)

(define-read-only (get-agent-training (agent-id principal) (module-id uint))
  (map-get? agent-training { agent-id: agent-id, module-id: module-id })
)

(define-read-only (get-support-ticket (ticket-id uint))
  (map-get? support-tickets { ticket-id: ticket-id })
)

(define-read-only (get-commission (commission-id uint))
  (map-get? commission-records { commission-id: commission-id })
)

(define-read-only (get-module-count)
  (ok (var-get module-nonce))
)

(define-read-only (get-commission-count)
  (ok (var-get commission-nonce))
)
