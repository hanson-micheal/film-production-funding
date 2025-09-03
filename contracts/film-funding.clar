;; Film Production Funding Smart Contract
;; A comprehensive platform for film investment, project financing, investor coordination,
;; profit sharing, and production milestone tracking.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-PROJECT-CLOSED (err u104))
(define-constant ERR-PROJECT-NOT-FUNDED (err u105))
(define-constant ERR-MILESTONE-NOT-READY (err u106))
(define-constant ERR-ALREADY-COMPLETED (err u107))
(define-constant ERR-INSUFFICIENT-FUNDS (err u108))
(define-constant ERR-INVALID-PERCENTAGE (err u109))
(define-constant ERR-PROJECT-ALREADY-EXISTS (err u110))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var total-projects uint u0)

;; Project status enumeration
(define-constant STATUS-FUNDING u1)
(define-constant STATUS-PRODUCTION u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Data Maps
(define-map projects
    uint
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        producer: principal,
        funding-goal: uint,
        total-raised: uint,
        status: uint,
        created-at: uint,
        completion-deadline: uint,
        profit-share-percentage: uint,
        total-milestones: uint,
        completed-milestones: uint
    }
)

(define-map investments
    { project-id: uint, investor: principal }
    {
        amount: uint,
        investment-date: uint,
        profit-claimed: uint
    }
)

(define-map project-investors
    uint
    (list 200 principal)
)

(define-map milestones
    { project-id: uint, milestone-id: uint }
    {
        title: (string-ascii 100),
        description: (string-ascii 300),
        funding-release: uint,
        completed: bool,
        completion-date: (optional uint),
        verified-by: (optional principal)
    }
)

(define-map user-total-investments
    principal
    uint
)

(define-map project-profits
    uint
    uint
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
    (map-get? projects project-id)
)

(define-read-only (get-investment (project-id uint) (investor principal))
    (map-get? investments { project-id: project-id, investor: investor })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
    (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-project-investors (project-id uint))
    (default-to (list) (map-get? project-investors project-id))
)

(define-read-only (get-user-total-investments (user principal))
    (default-to u0 (map-get? user-total-investments user))
)

(define-read-only (get-project-profit (project-id uint))
    (default-to u0 (map-get? project-profits project-id))
)

(define-read-only (get-total-projects)
    (var-get total-projects)
)

(define-read-only (get-next-project-id)
    (var-get next-project-id)
)

(define-read-only (calculate-investor-share (project-id uint) (investor principal))
    (let (
        (project (unwrap! (map-get? projects project-id) u0))
        (investment (unwrap! (map-get? investments { project-id: project-id, investor: investor }) u0))
        (total-raised (get total-raised project))
        (investment-amount (get amount investment))
    )
        (if (> total-raised u0)
            (/ (* investment-amount u10000) total-raised)
            u0
        )
    )
)

(define-read-only (calculate-profit-due (project-id uint) (investor principal))
    (let (
        (project (unwrap! (map-get? projects project-id) u0))
        (investment (unwrap! (map-get? investments { project-id: project-id, investor: investor }) u0))
        (total-profit (get-project-profit project-id))
        (investor-share (calculate-investor-share project-id investor))
        (profit-claimed (get profit-claimed investment))
        (due-profit (/ (* total-profit investor-share) u10000))
    )
        (if (>= due-profit profit-claimed)
            (- due-profit profit-claimed)
            u0
        )
    )
)

;; Public functions
(define-public (create-project 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (funding-goal uint)
    (completion-deadline uint)
    (profit-share-percentage uint)
    (total-milestones uint)
)
    (let (
        (project-id (var-get next-project-id))
        (current-block-height stacks-block-height)
    )
        (asserts! (> funding-goal u0) ERR-INVALID-AMOUNT)
        (asserts! (> completion-deadline current-block-height) ERR-INVALID-AMOUNT)
        (asserts! (<= profit-share-percentage u100) ERR-INVALID-PERCENTAGE)
        (asserts! (> total-milestones u0) ERR-INVALID-AMOUNT)
        
        (map-set projects project-id {
            title: title,
            description: description,
            producer: tx-sender,
            funding-goal: funding-goal,
            total-raised: u0,
            status: STATUS-FUNDING,
            created-at: current-block-height,
            completion-deadline: completion-deadline,
            profit-share-percentage: profit-share-percentage,
            total-milestones: total-milestones,
            completed-milestones: u0
        })
        
        (var-set next-project-id (+ project-id u1))
        (var-set total-projects (+ (var-get total-projects) u1))
        
        (ok project-id)
    )
)

(define-public (invest (project-id uint) (amount uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (existing-investment (map-get? investments { project-id: project-id, investor: tx-sender }))
        (current-investment-amount (match existing-investment some-investment (get amount some-investment) u0))
        (new-total-investment (+ current-investment-amount amount))
        (current-total-raised (get total-raised project))
        (new-total-raised (+ current-total-raised amount))
        (current-investors (get-project-investors project-id))
    )
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        (asserts! (is-eq (get status project) STATUS-FUNDING) ERR-PROJECT-CLOSED)
        
        ;; Transfer STX to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        ;; Update investment record
        (map-set investments 
            { project-id: project-id, investor: tx-sender }
            {
                amount: new-total-investment,
                investment-date: stacks-block-height,
                profit-claimed: u0
            }
        )
        
        ;; Add investor to project if not already present
        (if (is-none (index-of? current-investors tx-sender))
            (map-set project-investors project-id (unwrap! (as-max-len? (append current-investors tx-sender) u200) ERR-INVALID-AMOUNT))
            true
        )
        
        ;; Update project total raised
        (map-set projects project-id (merge project { total-raised: new-total-raised }))
        
        ;; Update user total investments
        (map-set user-total-investments tx-sender 
            (+ (get-user-total-investments tx-sender) amount)
        )
        
        ;; Check if funding goal is reached and update status
        (if (>= new-total-raised (get funding-goal project))
            (map-set projects project-id (merge project { 
                total-raised: new-total-raised,
                status: STATUS-PRODUCTION 
            }))
            true
        )
        
        (ok true)
    )
)

(define-public (create-milestone 
    (project-id uint)
    (milestone-id uint)
    (title (string-ascii 100))
    (description (string-ascii 300))
    (funding-release uint)
)
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get producer project)) ERR-UNAUTHORIZED)
        (asserts! (> funding-release u0) ERR-INVALID-AMOUNT)
        (asserts! (is-none (map-get? milestones { project-id: project-id, milestone-id: milestone-id })) ERR-ALREADY-COMPLETED)
        
        (map-set milestones 
            { project-id: project-id, milestone-id: milestone-id }
            {
                title: title,
                description: description,
                funding-release: funding-release,
                completed: false,
                completion-date: none,
                verified-by: none
            }
        )
        
        (ok true)
    )
)

(define-public (complete-milestone (project-id uint) (milestone-id uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (milestone (unwrap! (map-get? milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get producer project)) ERR-UNAUTHORIZED)
        (asserts! (>= (get status project) STATUS-PRODUCTION) ERR-PROJECT-NOT-FUNDED)
        (asserts! (not (get completed milestone)) ERR-ALREADY-COMPLETED)
        
        ;; Mark milestone as completed
        (map-set milestones 
            { project-id: project-id, milestone-id: milestone-id }
            (merge milestone {
                completed: true,
                completion-date: (some stacks-block-height),
                verified-by: (some tx-sender)
            })
        )
        
        ;; Update project completed milestones count
        (let (
            (new-completed-count (+ (get completed-milestones project) u1))
        )
            (map-set projects project-id 
                (merge project { completed-milestones: new-completed-count })
            )
            
            ;; Release milestone funding to producer
            (try! (as-contract (stx-transfer? (get funding-release milestone) tx-sender (get producer project))))
            
            ;; Check if all milestones are completed
            (if (is-eq new-completed-count (get total-milestones project))
                (map-set projects project-id 
                    (merge project { 
                        completed-milestones: new-completed-count,
                        status: STATUS-COMPLETED 
                    })
                )
                true
            )
        )
        
        (ok true)
    )
)

(define-public (add-project-profit (project-id uint) (profit-amount uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (current-profit (get-project-profit project-id))
    )
        (asserts! (is-eq tx-sender (get producer project)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status project) STATUS-COMPLETED) ERR-PROJECT-NOT-FUNDED)
        (asserts! (> profit-amount u0) ERR-INVALID-AMOUNT)
        
        ;; Transfer profit to contract
        (try! (stx-transfer? profit-amount tx-sender (as-contract tx-sender)))
        
        ;; Update project profit
        (map-set project-profits project-id (+ current-profit profit-amount))
        
        (ok true)
    )
)

(define-public (claim-profit (project-id uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (investment (unwrap! (map-get? investments { project-id: project-id, investor: tx-sender }) ERR-NOT-FOUND))
        (profit-due (calculate-profit-due project-id tx-sender))
    )
        (asserts! (is-eq (get status project) STATUS-COMPLETED) ERR-PROJECT-NOT-FUNDED)
        (asserts! (> profit-due u0) ERR-INSUFFICIENT-FUNDS)
        
        ;; Transfer profit to investor
        (try! (as-contract (stx-transfer? profit-due tx-sender tx-sender)))
        
        ;; Update claimed profit amount
        (map-set investments 
            { project-id: project-id, investor: tx-sender }
            (merge investment { 
                profit-claimed: (+ (get profit-claimed investment) profit-due) 
            })
        )
        
        (ok profit-due)
    )
)

(define-public (cancel-project (project-id uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (get producer project)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status project) STATUS-FUNDING) ERR-PROJECT-CLOSED)
        
        ;; Update project status
        (map-set projects project-id (merge project { status: STATUS-CANCELLED }))
        
        (ok true)
    )
)

(define-public (withdraw-from-cancelled-project (project-id uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-NOT-FOUND))
        (investment (unwrap! (map-get? investments { project-id: project-id, investor: tx-sender }) ERR-NOT-FOUND))
        (investment-amount (get amount investment))
    )
        (asserts! (is-eq (get status project) STATUS-CANCELLED) ERR-UNAUTHORIZED)
        (asserts! (> investment-amount u0) ERR-INSUFFICIENT-FUNDS)
        
        ;; Transfer investment back to investor
        (try! (as-contract (stx-transfer? investment-amount tx-sender tx-sender)))
        
        ;; Clear investment record
        (map-delete investments { project-id: project-id, investor: tx-sender })
        
        (ok investment-amount)
    )
)

