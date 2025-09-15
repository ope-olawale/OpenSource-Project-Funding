;; Open Source Project Funding Smart Contract
;; A decentralized platform for funding open source projects with milestone-based releases

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-INVALID-MILESTONE (err u103))
(define-constant ERR-PROJECT-ALREADY-EXISTS (err u104))
(define-constant ERR-MILESTONE-NOT-COMPLETED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-INVALID-AMOUNT (err u107))
(define-constant ERR-INVALID-INPUT (err u108))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    owner: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    total-funded: uint,
    milestone-count: uint,
    completed-milestones: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map project-funders
  { project-id: uint, funder: principal }
  { amount: uint, funded-at: uint }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    funding-amount: uint,
    is-completed: bool,
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint
  }
)

(define-map milestone-votes
  { project-id: uint, milestone-id: uint, voter: principal }
  { vote: bool, voted-at: uint }
)

(define-map user-contributions
  { user: principal }
  { total-contributed: uint, projects-funded: uint }
)

;; Input validation functions
(define-private (validate-string-input (input (string-ascii 500)))
  (> (len input) u0)
)

(define-private (validate-project-id (project-id uint))
  (and (> project-id u0) (< project-id (var-get next-project-id)))
)

(define-private (validate-amount (amount uint))
  (> amount u0)
)

;; Public Functions

;; Create a new project
(define-public (create-project (title (string-ascii 100)) (description (string-ascii 500)) (funding-goal uint) (milestone-descriptions (list 10 (string-ascii 200))) (milestone-amounts (list 10 uint)))
  (let
    (
      (project-id (var-get next-project-id))
      (milestone-count (len milestone-descriptions))
      (validated-title (if (validate-string-input title) title ""))
      (validated-description (if (validate-string-input description) description ""))
    )
    ;; Added input validation for all parameters
    (asserts! (validate-string-input title) ERR-INVALID-INPUT)
    (asserts! (validate-string-input description) ERR-INVALID-INPUT)
    (asserts! (validate-amount funding-goal) ERR-INVALID-AMOUNT)
    (asserts! (> milestone-count u0) ERR-INVALID-MILESTONE)
    (asserts! (is-eq (len milestone-descriptions) (len milestone-amounts)) ERR-INVALID-MILESTONE)
    
    ;; Create project with validated inputs
    (map-set projects
      { project-id: project-id }
      {
        owner: tx-sender,
        title: validated-title,
        description: validated-description,
        funding-goal: funding-goal,
        total-funded: u0,
        milestone-count: milestone-count,
        completed-milestones: u0,
        is-active: true,
        created-at: block-height
      }
    )
    
    ;; Create milestones using fold instead of recursive function
    (fold create-milestone-fold 
          (zip milestone-descriptions milestone-amounts)
          { project-id: project-id, index: u0 })
    
    ;; Increment project ID
    (var-set next-project-id (+ project-id u1))
    
    (ok project-id)
  )
)

;; Fund a project
(define-public (fund-project (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
      (current-contribution (default-to { amount: u0, funded-at: u0 } (map-get? project-funders { project-id: project-id, funder: tx-sender })))
      (user-stats (default-to { total-contributed: u0, projects-funded: u0 } (map-get? user-contributions { user: tx-sender })))
    )
    ;; Added input validation before using parameters
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    (asserts! (validate-amount amount) ERR-INVALID-AMOUNT)
    (asserts! (get is-active project) ERR-UNAUTHORIZED)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update project funding
    (map-set projects
      { project-id: project-id }
      (merge project { total-funded: (+ (get total-funded project) amount) })
    )
    
    ;; Update funder record
    (map-set project-funders
      { project-id: project-id, funder: tx-sender }
      {
        amount: (+ (get amount current-contribution) amount),
        funded-at: block-height
      }
    )
    
    ;; Update user statistics
    (map-set user-contributions
      { user: tx-sender }
      {
        total-contributed: (+ (get total-contributed user-stats) amount),
        projects-funded: (if (is-eq (get amount current-contribution) u0) 
                           (+ (get projects-funded user-stats) u1)
                           (get projects-funded user-stats))
      }
    )
    
    (ok true)
  )
)

;; Submit milestone completion
(define-public (submit-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-INVALID-MILESTONE))
    )
    ;; Added input validation for milestone parameters
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    (asserts! (>= milestone-id u0) ERR-INVALID-INPUT)
    (asserts! (is-eq tx-sender (get owner project)) ERR-UNAUTHORIZED)
    (asserts! (not (get is-completed milestone)) ERR-MILESTONE-NOT-COMPLETED)
    
    ;; Start voting period (7 days)
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { voting-deadline: (+ block-height u1008) }) ;; ~7 days
    )
    
    (ok true)
  )
)

;; Vote on milestone completion
(define-public (vote-milestone (project-id uint) (milestone-id uint) (vote bool))
  (let
    (
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-INVALID-MILESTONE))
      (funder-record (unwrap! (map-get? project-funders { project-id: project-id, funder: tx-sender }) ERR-UNAUTHORIZED))
      (existing-vote (map-get? milestone-votes { project-id: project-id, milestone-id: milestone-id, voter: tx-sender }))
    )
    ;; Added input validation for voting parameters
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    (asserts! (>= milestone-id u0) ERR-INVALID-INPUT)
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    (asserts! (< block-height (get voting-deadline milestone)) ERR-UNAUTHORIZED)
    (asserts! (> (get amount funder-record) u0) ERR-UNAUTHORIZED)
    
    ;; Record vote
    (map-set milestone-votes
      { project-id: project-id, milestone-id: milestone-id, voter: tx-sender }
      { vote: vote, voted-at: block-height }
    )
    
    ;; Update vote counts (weighted by contribution)
    (let ((vote-weight (get amount funder-record)))
      (map-set milestones
        { project-id: project-id, milestone-id: milestone-id }
        (merge milestone
          {
            votes-for: (if vote (+ (get votes-for milestone) vote-weight) (get votes-for milestone)),
            votes-against: (if vote (get votes-against milestone) (+ (get votes-against milestone) vote-weight))
          }
        )
      )
    )
    
    (ok true)
  )
)

;; Finalize milestone and release funds
(define-public (finalize-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
      (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-INVALID-MILESTONE))
    )
    ;; Added input validation for finalization parameters
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    (asserts! (>= milestone-id u0) ERR-INVALID-INPUT)
    (asserts! (>= block-height (get voting-deadline milestone)) ERR-UNAUTHORIZED)
    (asserts! (> (get votes-for milestone) (get votes-against milestone)) ERR-UNAUTHORIZED)
    (asserts! (not (get is-completed milestone)) ERR-MILESTONE-NOT-COMPLETED)
    
    ;; Mark milestone as completed
    (map-set milestones
      { project-id: project-id, milestone-id: milestone-id }
      (merge milestone { is-completed: true })
    )
    
    ;; Update project completed milestones
    (map-set projects
      { project-id: project-id }
      (merge project { completed-milestones: (+ (get completed-milestones project) u1) })
    )
    
    ;; Calculate and transfer funds
    (let
      (
        (release-amount (get funding-amount milestone))
        (platform-fee (/ (* release-amount (var-get platform-fee-rate)) u10000))
        (project-amount (- release-amount platform-fee))
      )
      ;; Transfer to project owner
      (try! (as-contract (stx-transfer? project-amount tx-sender (get owner project))))
      ;; Transfer platform fee
      (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT-OWNER)))
    )
    
    (ok true)
  )
)

;; Emergency refund (if project fails)
(define-public (request-refund (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
      (funder-record (unwrap! (map-get? project-funders { project-id: project-id, funder: tx-sender }) ERR-UNAUTHORIZED))
    )
    ;; Added input validation for refund requests
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    ;; Only allow refunds if no milestones completed and project inactive
    (asserts! (and (not (get is-active project)) (is-eq (get completed-milestones project) u0)) ERR-UNAUTHORIZED)
    (asserts! (> (get amount funder-record) u0) ERR-INSUFFICIENT-FUNDS)
    
    ;; Calculate refund amount
    (let ((refund-amount (get amount funder-record)))
      ;; Transfer refund
      (try! (as-contract (stx-transfer? refund-amount tx-sender tx-sender)))
      
      ;; Clear funder record
      (map-delete project-funders { project-id: project-id, funder: tx-sender })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-user-contribution (project-id uint) (user principal))
  (map-get? project-funders { project-id: project-id, funder: user })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-contributions { user: user })
)

;; Private functions
(define-private (create-milestone-fold (milestone-data { description: (string-ascii 200), amount: uint }) (acc { project-id: uint, index: uint }))
  (begin
    (map-set milestones
      { project-id: (get project-id acc), milestone-id: (get index acc) }
      {
        description: (get description milestone-data),
        funding-amount: (get amount milestone-data),
        is-completed: false,
        votes-for: u0,
        votes-against: u0,
        voting-deadline: u0
      }
    )
    { project-id: (get project-id acc), index: (+ (get index acc) u1) }
  )
)

(define-private (zip (list1 (list 10 (string-ascii 200))) (list2 (list 10 uint)))
  (map combine-elements list1 list2)
)

(define-private (combine-elements (desc (string-ascii 200)) (amt uint))
  { description: desc, amount: amt }
)

;; Admin functions
(define-public (set-platform-fee (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

(define-public (deactivate-project (project-id uint))
  (let ((project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND)))
    ;; Added input validation for admin functions
    (asserts! (validate-project-id project-id) ERR-INVALID-INPUT)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (map-set projects
      { project-id: project-id }
      (merge project { is-active: false })
    )
    (ok true)
  )
)
