(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-commission (err u103))
(define-constant err-contract-exists (err u104))

(define-map talent-profiles
  { talent-id: uint }
  {
    talent-name: (string-utf8 100),
    talent-address: principal,
    agent: principal,
    category: (string-ascii 30),
    commission-rate: uint,
    active: bool,
    created-at: uint
  }
)

(define-map career-plans
  { plan-id: uint }
  {
    talent-id: uint,
    short-term-goals: (string-utf8 200),
    long-term-goals: (string-utf8 200),
    strategy: (string-utf8 300),
    target-roles: (string-utf8 150),
    timeline: uint,
    plan-manager: principal,
    last-updated: uint
  }
)

(define-map contract-negotiations
  { negotiation-id: uint }
  {
    talent-id: uint,
    project-name: (string-utf8 100),
    client: principal,
    proposed-fee: uint,
    negotiated-fee: uint,
    terms: (string-utf8 300),
    status: (string-ascii 20),
    agent: principal,
    created-at: uint
  }
)

(define-map schedule-coordination
  { schedule-id: uint }
  {
    talent-id: uint,
    event-type: (string-ascii 30),
    event-name: (string-utf8 100),
    start-date: uint,
    end-date: uint,
    location: (string-utf8 100),
    coordinator: principal,
    confirmed: bool
  }
)

(define-map financial-management
  { talent-id: uint }
  {
    total-earnings: uint,
    agent-commission-paid: uint,
    expenses-tracked: uint,
    tax-withholdings: uint,
    last-payment-date: uint,
    financial-manager: principal
  }
)

(define-data-var next-talent-id uint u1)
(define-data-var next-plan-id uint u1)
(define-data-var next-negotiation-id uint u1)
(define-data-var next-schedule-id uint u1)

(define-public (register-talent (talent-name (string-utf8 100)) (talent-address principal) (category (string-ascii 30)) (commission-rate uint))
  (let ((talent-id (var-get next-talent-id)))
    (if (<= commission-rate u50)
      (begin
        (map-set talent-profiles
          { talent-id: talent-id }
          {
            talent-name: talent-name,
            talent-address: talent-address,
            agent: tx-sender,
            category: category,
            commission-rate: commission-rate,
            active: true,
            created-at: stacks-block-height
          }
        )
        (map-set financial-management
          { talent-id: talent-id }
          {
            total-earnings: u0,
            agent-commission-paid: u0,
            expenses-tracked: u0,
            tax-withholdings: u0,
            last-payment-date: u0,
            financial-manager: tx-sender
          }
        )
        (var-set next-talent-id (+ talent-id u1))
        (ok talent-id)
      )
      err-invalid-commission
    )
  )
)

(define-public (create-career-plan (talent-id uint) (short-term-goals (string-utf8 200)) (long-term-goals (string-utf8 200)) (strategy (string-utf8 300)) (target-roles (string-utf8 150)) (timeline uint))
  (let ((plan-id (var-get next-plan-id)))
    (if (is-some (map-get? talent-profiles { talent-id: talent-id }))
      (begin
        (map-set career-plans
          { plan-id: plan-id }
          {
            talent-id: talent-id,
            short-term-goals: short-term-goals,
            long-term-goals: long-term-goals,
            strategy: strategy,
            target-roles: target-roles,
            timeline: timeline,
            plan-manager: tx-sender,
            last-updated: stacks-block-height
          }
        )
        (var-set next-plan-id (+ plan-id u1))
        (ok plan-id)
      )
      err-not-found
    )
  )
)

(define-public (initiate-negotiation (talent-id uint) (project-name (string-utf8 100)) (client principal) (proposed-fee uint) (terms (string-utf8 300)))
  (match (map-get? talent-profiles { talent-id: talent-id })
    profile (if (is-eq tx-sender (get agent profile))
      (let ((negotiation-id (var-get next-negotiation-id)))
        (begin
          (map-set contract-negotiations
            { negotiation-id: negotiation-id }
            {
              talent-id: talent-id,
              project-name: project-name,
              client: client,
              proposed-fee: proposed-fee,
              negotiated-fee: u0,
              terms: terms,
              status: "negotiating",
              agent: tx-sender,
              created-at: stacks-block-height
            }
          )
          (var-set next-negotiation-id (+ negotiation-id u1))
          (ok negotiation-id)
        )
      )
      err-unauthorized
    )
    err-not-found
  )
)

(define-public (finalize-contract (negotiation-id uint) (final-fee uint))
  (match (map-get? contract-negotiations { negotiation-id: negotiation-id })
    negotiation (if (is-eq tx-sender (get agent negotiation))
      (begin
        (map-set contract-negotiations
          { negotiation-id: negotiation-id }
          (merge negotiation {
            negotiated-fee: final-fee,
            status: "finalized"
          })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-not-found
  )
)

(define-public (schedule-event (talent-id uint) (event-type (string-ascii 30)) (event-name (string-utf8 100)) (start-date uint) (end-date uint) (location (string-utf8 100)))
  (let ((schedule-id (var-get next-schedule-id)))
    (if (is-some (map-get? talent-profiles { talent-id: talent-id }))
      (begin
        (map-set schedule-coordination
          { schedule-id: schedule-id }
          {
            talent-id: talent-id,
            event-type: event-type,
            event-name: event-name,
            start-date: start-date,
            end-date: end-date,
            location: location,
            coordinator: tx-sender,
            confirmed: false
          }
        )
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
      )
      err-not-found
    )
  )
)

(define-public (record-payment (talent-id uint) (payment-amount uint) (commission-amount uint) (expenses uint) (tax-withholding uint))
  (match (map-get? financial-management { talent-id: talent-id })
    finances (begin
      (map-set financial-management
        { talent-id: talent-id }
        {
          total-earnings: (+ (get total-earnings finances) payment-amount),
          agent-commission-paid: (+ (get agent-commission-paid finances) commission-amount),
          expenses-tracked: (+ (get expenses-tracked finances) expenses),
          tax-withholdings: (+ (get tax-withholdings finances) tax-withholding),
          last-payment-date: stacks-block-height,
          financial-manager: (get financial-manager finances)
        }
      )
      (ok true)
    )
    err-not-found
  )
)

(define-public (confirm-schedule (schedule-id uint))
  (match (map-get? schedule-coordination { schedule-id: schedule-id })
    schedule (if (is-eq tx-sender (get coordinator schedule))
      (begin
        (map-set schedule-coordination
          { schedule-id: schedule-id }
          (merge schedule { confirmed: true })
        )
        (ok true)
      )
      err-unauthorized
    )
    err-not-found
  )
)

(define-read-only (get-talent-profile (talent-id uint))
  (map-get? talent-profiles { talent-id: talent-id })
)

(define-read-only (get-career-plan (plan-id uint))
  (map-get? career-plans { plan-id: plan-id })
)

(define-read-only (get-negotiation-details (negotiation-id uint))
  (map-get? contract-negotiations { negotiation-id: negotiation-id })
)

(define-read-only (get-schedule-details (schedule-id uint))
  (map-get? schedule-coordination { schedule-id: schedule-id })
)

(define-read-only (get-financial-summary (talent-id uint))
  (map-get? financial-management { talent-id: talent-id })
)


;; title: talent-representation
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

