;; FreePay Escrow Contract
;; Handles freelancer payment escrow with milestone-based releases

;; Constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_PARAMS (err u101))
(define-constant ERR_PROJECT_NOT_FOUND (err u102))
(define-constant ERR_MILESTONE_NOT_FOUND (err u103))
(define-constant ERR_INVALID_STATE (err u104))
(define-constant ERR_INSUFFICIENT_FUNDS (err u105))
(define-constant ERR_DEADLINE_PASSED (err u106))
(define-constant ERR_ALREADY_COMPLETED (err u107))
(define-constant ERR_PAYMENT_FAILED (err u108))
(define-constant ERR_ALREADY_SUBMITTED (err u109))
(define-constant ERR_NOT_READY_FOR_APPROVAL (err u110))

;; Project statuses
(define-constant STATUS_CREATED u0)
(define-constant STATUS_FUNDED u1)
(define-constant STATUS_ACTIVE u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)
(define-constant STATUS_DISPUTED u5)

;; Milestone statuses
(define-constant MILESTONE_PENDING u0)
(define-constant MILESTONE_SUBMITTED u1)
(define-constant MILESTONE_APPROVED u2)
(define-constant MILESTONE_REJECTED u3)
(define-constant MILESTONE_DISPUTED u4)

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-fee-bps uint u250) ;; 2.5% platform fee

;; Project structure
(define-map projects
  { project-id: uint }
  {
    client: principal,
    freelancer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    total-amount: uint,
    milestone-count: uint,
    created-at: uint,
    deadline: uint,
    status: uint,
    funds-deposited: uint,
    funds-released: uint,
    platform-fees-collected: uint
  }
)

;; Milestone structure
(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 256),
    amount: uint,
    deadline: uint,
    status: uint,
    submitted-at: (optional uint),
    deliverable-hash: (optional (string-ascii 64)),
    review-deadline: (optional uint),
    approved-at: (optional uint),
    rejected-reason: (optional (string-ascii 256))
  }
)

;; Payment tracking
(define-map milestone-payments
  { project-id: uint, milestone-id: uint }
  {
    amount-released: uint,
    platform-fee: uint,
    released-at: uint,
    released-to: principal
  }
)

;; User reputation tracking
(define-map user-stats
  { user: principal }
  {
    projects-completed: uint,
    total-earned: uint,
    total-paid: uint,
    disputes-filed: uint,
    disputes-won: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-milestone-payment (project-id uint) (milestone-id uint))
  (map-get? milestone-payments { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-user-stats (user principal))
  (default-to
    {
      projects-completed: u0,
      total-earned: u0,
      total-paid: u0,
      disputes-filed: u0,
      disputes-won: u0
    }
    (map-get? user-stats { user: user })
  )
)

(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-bps)) u10000)
)

(define-read-only (get-review-deadline-blocks)
  ;; 7 days in blocks (assuming ~10 min blocks = 1008 blocks)
  u1008
)

;; Public functions

;; Create a new project
(define-public (create-project
  (freelancer principal)
  (title (string-ascii 128))
  (description (string-ascii 512))
  (total-amount uint)
  (deadline uint)
  (milestone-descriptions (list 10 (string-ascii 256)))
  (milestone-amounts (list 10 uint))
  (milestone-deadlines (list 10 uint))
)
  (let
    (
      (project-id (var-get next-project-id))
      (current-block stacks-block-height)
      (milestone-count (len milestone-descriptions))
    )
    ;; Validate inputs
    (asserts! (> total-amount u0) ERR_INVALID_PARAMS)
    (asserts! (> deadline current-block) ERR_INVALID_PARAMS)
    (asserts! (and (> milestone-count u0) (<= milestone-count u10)) ERR_INVALID_PARAMS)
    (asserts! (is-eq (len milestone-descriptions) (len milestone-amounts)) ERR_INVALID_PARAMS)
    (asserts! (is-eq (len milestone-amounts) (len milestone-deadlines)) ERR_INVALID_PARAMS)
    (asserts! (not (is-eq freelancer tx-sender)) ERR_INVALID_PARAMS)
    
    ;; Verify milestone amounts sum to total
    (asserts! (is-eq (fold + milestone-amounts u0) total-amount) ERR_INVALID_PARAMS)
    
    ;; Create the project
    (map-set projects
      { project-id: project-id }
      {
        client: tx-sender,
        freelancer: freelancer,
        title: title,
        description: description,
        total-amount: total-amount,
        milestone-count: milestone-count,
        created-at: current-block,
        deadline: deadline,
        status: STATUS_CREATED,
        funds-deposited: u0,
        funds-released: u0,
        platform-fees-collected: u0
      }
    )
    
    ;; Create milestones
    (try! (create-milestones project-id milestone-descriptions milestone-amounts milestone-deadlines u0))
    
    ;; Increment project ID
    (var-set next-project-id (+ project-id u1))
    
    (ok project-id)
  )
)

;; Helper function to create milestones
(define-private (create-milestones
  (project-id uint)
  (descriptions (list 10 (string-ascii 256)))
  (amounts (list 10 uint))
  (deadlines (list 10 uint))
  (milestone-index uint)
)
  (match (as-max-len? descriptions u10)
    desc-list
    (match (as-max-len? amounts u10)
      amount-list
      (match (as-max-len? deadlines u10)
        deadline-list
        (begin
          (map create-single-milestone 
               (list { project-id: project-id, milestone-id: u0, desc: (unwrap-panic (element-at desc-list u0)), amt: (unwrap-panic (element-at amount-list u0)), deadline: (unwrap-panic (element-at deadline-list u0)) }
                     { project-id: project-id, milestone-id: u1, desc: (unwrap-panic (element-at desc-list u1)), amt: (unwrap-panic (element-at amount-list u1)), deadline: (unwrap-panic (element-at deadline-list u1)) }
                     { project-id: project-id, milestone-id: u2, desc: (unwrap-panic (element-at desc-list u2)), amt: (unwrap-panic (element-at amount-list u2)), deadline: (unwrap-panic (element-at deadline-list u2)) }
                     { project-id: project-id, milestone-id: u3, desc: (unwrap-panic (element-at desc-list u3)), amt: (unwrap-panic (element-at amount-list u3)), deadline: (unwrap-panic (element-at deadline-list u3)) }
                     { project-id: project-id, milestone-id: u4, desc: (unwrap-panic (element-at desc-list u4)), amt: (unwrap-panic (element-at amount-list u4)), deadline: (unwrap-panic (element-at deadline-list u4)) }))
          (ok true)
        )
        ERR_INVALID_PARAMS
      )
      ERR_INVALID_PARAMS
    )
    ERR_INVALID_PARAMS
  )
)

;; Helper to create individual milestone
(define-private (create-single-milestone (milestone-data { project-id: uint, milestone-id: uint, desc: (string-ascii 256), amt: uint, deadline: uint }))
  (let
    (
      (project-id (get project-id milestone-data))
      (milestone-id (get milestone-id milestone-data))
      (description (get desc milestone-data))
      (amount (get amt milestone-data))
      (deadline (get deadline milestone-data))
    )
    (if (and (> amount u0) (> (len description) u0))
      (map-set milestones
        { project-id: project-id, milestone-id: milestone-id }
        {
          description: description,
          amount: amount,
          deadline: deadline,
          status: MILESTONE_PENDING,
          submitted-at: none,
          deliverable-hash: none,
          review-deadline: none,
          approved-at: none,
          rejected-reason: none
        }
      )
      false
    )
  )
)

;; Client deposits funds to start project
(define-public (fund-project (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project-data
    (begin
      ;; Verify caller is client and project is in correct state
      (asserts! (is-eq tx-sender (get client project-data)) ERR_UNAUTHORIZED)
      (asserts! (is-eq (get status project-data) STATUS_CREATED) ERR_INVALID_STATE)
      
      ;; Transfer funds to contract
      (try! (stx-transfer? (get total-amount project-data) tx-sender (as-contract tx-sender)))
      
      ;; Update project status
      (map-set projects
        { project-id: project-id }
        (merge project-data {
          status: STATUS_FUNDED,
          funds-deposited: (get total-amount project-data)
        })
      )
      
      (ok true)
    )
    ERR_PROJECT_NOT_FOUND
  )
)

;; Freelancer submits work for a milestone
(define-public (submit-milestone 
  (project-id uint) 
  (milestone-id uint) 
  (deliverable-hash (string-ascii 64))
)
  (match (map-get? projects { project-id: project-id })
    project-data
    (match (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
      milestone-data
      (let
        (
          (current-block stacks-block-height)
          (review-deadline (+ current-block (get-review-deadline-blocks)))
        )
        ;; Verify caller is freelancer and states are valid
        (asserts! (is-eq tx-sender (get freelancer project-data)) ERR_UNAUTHORIZED)
        (asserts! (>= (get status project-data) STATUS_FUNDED) ERR_INVALID_STATE)
        (asserts! (is-eq (get status milestone-data) MILESTONE_PENDING) ERR_INVALID_STATE)
        (asserts! (<= current-block (get deadline milestone-data)) ERR_DEADLINE_PASSED)
        
        ;; Update milestone with submission
        (map-set milestones
          { project-id: project-id, milestone-id: milestone-id }
          (merge milestone-data {
            status: MILESTONE_SUBMITTED,
            submitted-at: (some current-block),
            deliverable-hash: (some deliverable-hash),
            review-deadline: (some review-deadline)
          })
        )
        
        ;; Update project status to active if first submission
        (if (is-eq (get status project-data) STATUS_FUNDED)
          (map-set projects
            { project-id: project-id }
            (merge project-data { status: STATUS_ACTIVE })
          )
          true
        )
        
        (ok { milestone-id: milestone-id, review-deadline: review-deadline })
      )
      ERR_MILESTONE_NOT_FOUND
    )
    ERR_PROJECT_NOT_FOUND
  )
)

;; Client approves milestone and releases payment
(define-public (approve-milestone (project-id uint) (milestone-id uint))
  (match (map-get? projects { project-id: project-id })
    project-data
    (match (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
      milestone-data
      (let
        (
          (current-block stacks-block-height)
          (milestone-amount (get amount milestone-data))
          (platform-fee (calculate-platform-fee milestone-amount))
          (freelancer-payment (- milestone-amount platform-fee))
          (freelancer (get freelancer project-data))
        )
        ;; Verify caller is client and states are valid
        (asserts! (is-eq tx-sender (get client project-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status milestone-data) MILESTONE_SUBMITTED) ERR_INVALID_STATE)
        
        ;; Transfer payment to freelancer
        (try! (as-contract (stx-transfer? freelancer-payment tx-sender freelancer)))
        
        ;; Update milestone status
        (map-set milestones
          { project-id: project-id, milestone-id: milestone-id }
          (merge milestone-data {
            status: MILESTONE_APPROVED,
            approved-at: (some current-block)
          })
        )
        
        ;; Record payment
        (map-set milestone-payments
          { project-id: project-id, milestone-id: milestone-id }
          {
            amount-released: freelancer-payment,
            platform-fee: platform-fee,
            released-at: current-block,
            released-to: freelancer
          }
        )
        
        ;; Update project totals
        (map-set projects
          { project-id: project-id }
          (merge project-data {
            funds-released: (+ (get funds-released project-data) freelancer-payment),
            platform-fees-collected: (+ (get platform-fees-collected project-data) platform-fee)
          })
        )
        
        ;; Update freelancer stats
        (let
          (
            (freelancer-stats (get-user-stats freelancer))
          )
          (map-set user-stats
            { user: freelancer }
            (merge freelancer-stats {
              total-earned: (+ (get total-earned freelancer-stats) freelancer-payment)
            })
          )
        )
        
        (ok { amount-released: freelancer-payment, platform-fee: platform-fee })
      )
      ERR_MILESTONE_NOT_FOUND
    )
    ERR_PROJECT_NOT_FOUND
  )
)

;; Client rejects milestone with reason
(define-public (reject-milestone 
  (project-id uint) 
  (milestone-id uint) 
  (reason (string-ascii 256))
)
  (match (map-get? projects { project-id: project-id })
    project-data
    (match (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
      milestone-data
      (begin
        ;; Verify caller is client and states are valid
        (asserts! (is-eq tx-sender (get client project-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status milestone-data) MILESTONE_SUBMITTED) ERR_INVALID_STATE)
        
        ;; Update milestone with rejection
        (map-set milestones
          { project-id: project-id, milestone-id: milestone-id }
          (merge milestone-data {
            status: MILESTONE_REJECTED,
            rejected-reason: (some reason)
          })
        )
        
        (ok true)
      )
      ERR_MILESTONE_NOT_FOUND
    )
    ERR_PROJECT_NOT_FOUND
  )
)

;; Cancel project and refund remaining funds
(define-public (cancel-project (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project-data
    (let
      (
        (remaining-funds (- (get funds-deposited project-data) (get funds-released project-data)))
        (client (get client project-data))
      )
      ;; Only client can cancel, and only before completion
      (asserts! (is-eq tx-sender client) ERR_UNAUTHORIZED)
      (asserts! (< (get status project-data) STATUS_COMPLETED) ERR_INVALID_STATE)
      
      ;; Refund remaining funds to client
      (if (> remaining-funds u0)
        (try! (as-contract (stx-transfer? remaining-funds tx-sender client)))
        true
      )
      
      ;; Update project status
      (map-set projects
        { project-id: project-id }
        (merge project-data { status: STATUS_CANCELLED })
      )
      
      (ok remaining-funds)
    )
    ERR_PROJECT_NOT_FOUND
  )
)

;; title: escrow-contract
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

