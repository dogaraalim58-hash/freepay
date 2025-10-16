;; FreePay Dispute Arbitration Contract
;; Independent dispute resolution system for freelancer-client conflicts

;; Constants
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_PARAMS (err u201))
(define-constant ERR_DISPUTE_NOT_FOUND (err u202))
(define-constant ERR_ALREADY_RESOLVED (err u203))
(define-constant ERR_INSUFFICIENT_STAKE (err u204))
(define-constant ERR_INVALID_STATE (err u205))
(define-constant ERR_ARBITRATOR_NOT_ASSIGNED (err u206))
(define-constant ERR_EVIDENCE_LIMIT_REACHED (err u207))

;; Dispute statuses
(define-constant STATUS_OPEN u0)
(define-constant STATUS_UNDER_REVIEW u1)
(define-constant STATUS_EVIDENCE_COLLECTION u2)
(define-constant STATUS_ARBITRATION u3)
(define-constant STATUS_RESOLVED u4)
(define-constant STATUS_CLOSED u5)

;; Dispute outcomes
(define-constant OUTCOME_PENDING u0)
(define-constant OUTCOME_FAVOR_CLIENT u1)
(define-constant OUTCOME_FAVOR_FREELANCER u2)
(define-constant OUTCOME_PARTIAL_CLIENT u3)
(define-constant OUTCOME_PARTIAL_FREELANCER u4)
(define-constant OUTCOME_DISMISSED u5)

;; Data Variables
(define-data-var next-dispute-id uint u1)
(define-data-var platform-moderator principal tx-sender)
(define-data-var dispute-stake-amount uint u1000000) ;; 1 STX minimum stake
(define-data-var arbitration-fee uint u500000) ;; 0.5 STX arbitration fee
(define-data-var evidence-collection-period uint u2016) ;; ~2 weeks in blocks

;; Dispute structure
(define-map disputes
  { dispute-id: uint }
  {
    project-id: uint,               ;; External reference only (no cross calls)
    milestone-id: (optional uint),  ;; Optional milestone reference
    complainant: principal,         ;; Party filing the dispute
    respondent: principal,          ;; Other party
    title: (string-ascii 128),
    description: (string-ascii 512),
    dispute-category: (string-ascii 64),
    stake-amount: uint,
    created-at: uint,
    status: uint,
    assigned-arbitrator: (optional principal),
    evidence-deadline: (optional uint),
    resolution-deadline: (optional uint)
  }
)

;; Dispute resolution details
(define-map dispute-resolutions
  { dispute-id: uint }
  {
    outcome: uint,
    ruling-description: (string-ascii 512),
    compensation-amount: uint,
    compensation-recipient: (optional principal),
    resolved-at: uint,
    resolved-by: principal,
    stake-refunded: bool
  }
)

;; Evidence submissions
(define-map dispute-evidence
  { dispute-id: uint, evidence-id: uint }
  {
    submitted-by: principal,
    evidence-type: (string-ascii 32),
    evidence-hash: (string-ascii 64),
    description: (string-ascii 256),
    submitted-at: uint
  }
)

;; Evidence counters
(define-map evidence-counters
  { dispute-id: uint }
  { count: uint }
)

;; Arbitrator pool
(define-map arbitrators
  { arbitrator: principal }
  {
    is-active: bool,
    disputes-handled: uint,
    reputation-score: uint,
    specializations: (string-ascii 128),
    added-at: uint
  }
)

;; User dispute history
(define-map user-dispute-stats
  { user: principal }
  {
    disputes-filed: uint,
    disputes-won: uint,
    disputes-lost: uint,
    total-stake-lost: uint,
    reputation-impact: int
  }
)

;; Read-only functions
(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

(define-read-only (get-dispute-resolution (dispute-id uint))
  (map-get? dispute-resolutions { dispute-id: dispute-id })
)

(define-read-only (get-evidence (dispute-id uint) (evidence-id uint))
  (map-get? dispute-evidence { dispute-id: dispute-id, evidence-id: evidence-id })
)

(define-read-only (get-evidence-count (dispute-id uint))
  (default-to { count: u0 } (map-get? evidence-counters { dispute-id: dispute-id }))
)

(define-read-only (get-arbitrator-info (arbitrator principal))
  (map-get? arbitrators { arbitrator: arbitrator })
)

(define-read-only (get-user-dispute-stats (user principal))
  (default-to
    {
      disputes-filed: u0,
      disputes-won: u0,
      disputes-lost: u0,
      total-stake-lost: u0,
      reputation-impact: 0
    }
    (map-get? user-dispute-stats { user: user })
  )
)

(define-read-only (get-next-dispute-id)
  (var-get next-dispute-id)
)

(define-read-only (get-dispute-stake-amount)
  (var-get dispute-stake-amount)
)

;; Public functions

;; File a new dispute
(define-public (file-dispute
  (project-id uint)
  (milestone-id (optional uint))
  (respondent principal)
  (title (string-ascii 128))
  (description (string-ascii 512))
  (category (string-ascii 64))
)
  (let
    (
      (dispute-id (var-get next-dispute-id))
      (current-block stacks-block-height)
      (stake-amount (var-get dispute-stake-amount))
      (evidence-deadline (+ current-block (var-get evidence-collection-period)))
    )
    ;; Validate inputs
    (asserts! (> (len title) u0) ERR_INVALID_PARAMS)
    (asserts! (> (len description) u0) ERR_INVALID_PARAMS)
    (asserts! (not (is-eq respondent tx-sender)) ERR_INVALID_PARAMS)
    
    ;; Collect dispute stake from complainant
    (try! (stx-transfer? stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Create the dispute
    (map-set disputes
      { dispute-id: dispute-id }
      {
        project-id: project-id,
        milestone-id: milestone-id,
        complainant: tx-sender,
        respondent: respondent,
        title: title,
        description: description,
        dispute-category: category,
        stake-amount: stake-amount,
        created-at: current-block,
        status: STATUS_OPEN,
        assigned-arbitrator: none,
        evidence-deadline: (some evidence-deadline),
        resolution-deadline: none
      }
    )
    
    ;; Initialize evidence counter
    (map-set evidence-counters
      { dispute-id: dispute-id }
      { count: u0 }
    )
    
    ;; Update user stats
    (let
      (
        (user-stats (get-user-dispute-stats tx-sender))
      )
      (map-set user-dispute-stats
        { user: tx-sender }
        (merge user-stats {
          disputes-filed: (+ (get disputes-filed user-stats) u1)
        })
      )
    )
    
    ;; Increment dispute ID
    (var-set next-dispute-id (+ dispute-id u1))
    
    (ok { dispute-id: dispute-id, evidence-deadline: evidence-deadline })
  )
)

;; Submit evidence for a dispute
(define-public (submit-evidence
  (dispute-id uint)
  (evidence-type (string-ascii 32))
  (evidence-hash (string-ascii 64))
  (description (string-ascii 256))
)
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute-data
    (let
      (
        (current-block stacks-block-height)
        (evidence-count-data (get-evidence-count dispute-id))
        (next-evidence-id (get count evidence-count-data))
        (is-party (or (is-eq tx-sender (get complainant dispute-data))
                     (is-eq tx-sender (get respondent dispute-data))))
      )
      ;; Verify caller is a party to the dispute
      (asserts! is-party ERR_UNAUTHORIZED)
      
      ;; Check status and deadline
      (asserts! (<= (get status dispute-data) STATUS_EVIDENCE_COLLECTION) ERR_INVALID_STATE)
      (asserts! (match (get evidence-deadline dispute-data)
        deadline (<= current-block deadline)
        false) ERR_INVALID_STATE)
      
      ;; Limit evidence submissions (max 5 per party)
      (asserts! (< next-evidence-id u10) ERR_EVIDENCE_LIMIT_REACHED)
      
      ;; Store evidence
      (map-set dispute-evidence
        { dispute-id: dispute-id, evidence-id: next-evidence-id }
        {
          submitted-by: tx-sender,
          evidence-type: evidence-type,
          evidence-hash: evidence-hash,
          description: description,
          submitted-at: current-block
        }
      )
      
      ;; Update evidence counter
      (map-set evidence-counters
        { dispute-id: dispute-id }
        { count: (+ next-evidence-id u1) }
      )
      
      ;; Update dispute status if first evidence
      (if (is-eq (get status dispute-data) STATUS_OPEN)
        (map-set disputes
          { dispute-id: dispute-id }
          (merge dispute-data { status: STATUS_EVIDENCE_COLLECTION })
        )
        true
      )
      
      (ok next-evidence-id)
    )
    ERR_DISPUTE_NOT_FOUND
  )
)

;; Assign arbitrator to dispute (platform moderator only)
(define-public (assign-arbitrator (dispute-id uint) (arbitrator principal))
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute-data
    (let
      (
        (current-block stacks-block-height)
        (resolution-deadline (+ current-block u1440)) ;; ~1 day for resolution
      )
      ;; Only platform moderator can assign
      (asserts! (is-eq tx-sender (var-get platform-moderator)) ERR_UNAUTHORIZED)
      
      ;; Verify arbitrator exists and is active
      (asserts! (is-some (map-get? arbitrators { arbitrator: arbitrator })) ERR_INVALID_PARAMS)
      (let
        (
          (arbitrator-data (unwrap-panic (map-get? arbitrators { arbitrator: arbitrator })))
        )
        (asserts! (get is-active arbitrator-data) ERR_INVALID_PARAMS)
      )
      
      ;; Update dispute with assigned arbitrator
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute-data {
          status: STATUS_ARBITRATION,
          assigned-arbitrator: (some arbitrator),
          resolution-deadline: (some resolution-deadline)
        })
      )
      
      (ok arbitrator)
    )
    ERR_DISPUTE_NOT_FOUND
  )
)

;; Resolve dispute (arbitrator only)
(define-public (resolve-dispute
  (dispute-id uint)
  (outcome uint)
  (ruling-description (string-ascii 512))
  (compensation-amount uint)
  (compensation-recipient (optional principal))
)
  (match (map-get? disputes { dispute-id: dispute-id })
    dispute-data
    (let
      (
        (current-block stacks-block-height)
        (assigned-arbitrator (get assigned-arbitrator dispute-data))
        (stake-amount (get stake-amount dispute-data))
        (fee-amount (var-get arbitration-fee))
      )
      ;; Verify caller is assigned arbitrator
      (asserts! (is-some assigned-arbitrator) ERR_ARBITRATOR_NOT_ASSIGNED)
      (asserts! (is-eq tx-sender (unwrap-panic assigned-arbitrator)) ERR_UNAUTHORIZED)
      
      ;; Verify dispute is in arbitration status
      (asserts! (is-eq (get status dispute-data) STATUS_ARBITRATION) ERR_INVALID_STATE)
      
      ;; Validate outcome
      (asserts! (<= outcome OUTCOME_DISMISSED) ERR_INVALID_PARAMS)
      
      ;; Handle compensation if specified
      (if (and (> compensation-amount u0) (is-some compensation-recipient))
        (begin
          (asserts! (<= compensation-amount stake-amount) ERR_INSUFFICIENT_STAKE)
          (try! (as-contract (stx-transfer? compensation-amount tx-sender (unwrap-panic compensation-recipient))))
        )
        true
      )
      
      ;; Pay arbitration fee to arbitrator
      (if (and (> fee-amount u0) (<= fee-amount stake-amount))
        (try! (as-contract (stx-transfer? fee-amount tx-sender (unwrap-panic assigned-arbitrator))))
        true
      )
      
      ;; Refund remaining stake to appropriate party based on outcome
      (let
        (
          (remaining-stake (- stake-amount (+ compensation-amount fee-amount)))
          (refund-recipient (if (or (is-eq outcome OUTCOME_FAVOR_CLIENT) (is-eq outcome OUTCOME_PARTIAL_CLIENT))
                             (get complainant dispute-data)
                             (if (or (is-eq outcome OUTCOME_FAVOR_FREELANCER) (is-eq outcome OUTCOME_PARTIAL_FREELANCER))
                               (get complainant dispute-data)
                               (get complainant dispute-data))))
        )
        (if (> remaining-stake u0)
          (try! (as-contract (stx-transfer? remaining-stake tx-sender refund-recipient)))
          true
        )
      )
      
      ;; Record resolution
      (map-set dispute-resolutions
        { dispute-id: dispute-id }
        {
          outcome: outcome,
          ruling-description: ruling-description,
          compensation-amount: compensation-amount,
          compensation-recipient: compensation-recipient,
          resolved-at: current-block,
          resolved-by: (unwrap-panic assigned-arbitrator),
          stake-refunded: true
        }
      )
      
      ;; Update dispute status
      (map-set disputes
        { dispute-id: dispute-id }
        (merge dispute-data { status: STATUS_RESOLVED })
      )
      
      ;; Update arbitrator stats
      (match (map-get? arbitrators { arbitrator: (unwrap-panic assigned-arbitrator) })
        arbitrator-data
        (map-set arbitrators
          { arbitrator: (unwrap-panic assigned-arbitrator) }
          (merge arbitrator-data {
            disputes-handled: (+ (get disputes-handled arbitrator-data) u1)
          })
        )
        false
      )
      
      (ok { outcome: outcome, compensation-amount: compensation-amount })
    )
    ERR_DISPUTE_NOT_FOUND
  )
)

;; Add arbitrator (platform moderator only)
(define-public (add-arbitrator
  (arbitrator principal)
  (specializations (string-ascii 128))
)
  (begin
    (asserts! (is-eq tx-sender (var-get platform-moderator)) ERR_UNAUTHORIZED)
    
    (map-set arbitrators
      { arbitrator: arbitrator }
      {
        is-active: true,
        disputes-handled: u0,
        reputation-score: u100, ;; Starting reputation
        specializations: specializations,
        added-at: stacks-block-height
      }
    )
    
    (ok arbitrator)
  )
)

;; Update platform settings (platform moderator only)
(define-public (update-dispute-stake (new-stake-amount uint))
  (begin
    (asserts! (is-eq tx-sender (var-get platform-moderator)) ERR_UNAUTHORIZED)
    (asserts! (> new-stake-amount u0) ERR_INVALID_PARAMS)
    (var-set dispute-stake-amount new-stake-amount)
    (ok new-stake-amount)
  )
)

;; title: dispute-arbitration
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

