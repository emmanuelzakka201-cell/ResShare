;; ResShare Resource Sharing Contract
;; Core contract for managing disaster relief resource pooling and distribution
;; Enables community members to contribute resources and participate in governance

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-ALREADY-EXISTS (err u2))
(define-constant ERR-NOT-FOUND (err u3))
(define-constant ERR-INSUFFICIENT-BALANCE (err u4))
(define-constant ERR-INVALID-AMOUNT (err u5))
(define-constant ERR-RESOURCE-UNAVAILABLE (err u6))
(define-constant ERR-INVALID-RESOURCE-TYPE (err u7))
(define-constant ERR-PROPOSAL-NOT-APPROVED (err u8))
(define-constant ERR-ALREADY-VOTED (err u9))
(define-constant ERR-VOTING-ENDED (err u10))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-CONTRIBUTION u1000000) ;; 1 STX minimum contribution
(define-constant VOTING-PERIOD u144) ;; ~24 hours in blocks
(define-constant REPUTATION-MULTIPLIER u100)

;; Data variables
(define-data-var next-member-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-pooled-stx uint u0)
(define-data-var total-resources uint u0)
(define-data-var emergency-mode bool false)

;; Member data structure
(define-map members
    { member-id: uint }
    {
        address: principal,
        contribution-amount: uint,
        resources-contributed: uint,
        reputation-score: uint,
        join-block: uint,
        active: bool
    }
)

;; Member address lookup
(define-map member-by-address
    { address: principal }
    { member-id: uint }
)

;; Resource registry
(define-map resources
    { resource-id: uint }
    {
        name: (string-ascii 64),
        resource-type: (string-ascii 32),
        quantity: uint,
        location: (string-ascii 128),
        contributor: principal,
        available: bool,
        verified: bool,
        added-block: uint
    }
)

;; Distribution proposals
(define-map proposals
    { proposal-id: uint }
    {
        title: (string-ascii 128),
        description: (string-ascii 512),
        resource-ids: (list 10 uint),
        beneficiary: principal,
        stx-amount: uint,
        proposer: principal,
        votes-for: uint,
        votes-against: uint,
        voting-ends: uint,
        executed: bool,
        emergency: bool
    }
)

;; Voting records
(define-map votes
    { proposal-id: uint, voter: principal }
    { vote: bool, voting-power: uint }
)

;; Resource type validation
(define-private (is-valid-resource-type (resource-type (string-ascii 32)))
    (or 
        (is-eq resource-type "medical")
        (is-eq resource-type "food")
        (is-eq resource-type "shelter")
        (is-eq resource-type "tools")
        (is-eq resource-type "communication")
        (is-eq resource-type "transportation")
        (is-eq resource-type "clothing")
        (is-eq resource-type "water")
    )
)

;; Calculate voting power based on contribution and reputation
(define-private (calculate-voting-power (member-id uint))
    (match (map-get? members { member-id: member-id })
        member-data
        (let (
            (base-power u1)
            (contribution-bonus (/ (get contribution-amount member-data) MIN-CONTRIBUTION))
            (reputation-bonus (/ (get reputation-score member-data) REPUTATION-MULTIPLIER))
        )
        (+ base-power contribution-bonus reputation-bonus))
        u0
    )
)

;; Update member reputation
(define-private (update-reputation (member-id uint) (points uint))
    (match (map-get? members { member-id: member-id })
        member-data
        (map-set members
            { member-id: member-id }
            (merge member-data { reputation-score: (+ (get reputation-score member-data) points) })
        )
        false
    )
)

;; Register as a new member
(define-public (register-member)
    (let (
        (member-id (var-get next-member-id))
        (caller tx-sender)
    )
    (asserts! (is-none (map-get? member-by-address { address: caller })) ERR-ALREADY-EXISTS)
    
    (map-set members
        { member-id: member-id }
        {
            address: caller,
            contribution-amount: u0,
            resources-contributed: u0,
            reputation-score: u100, ;; Starting reputation
            join-block: burn-block-height,
            active: true
        }
    )
    
    (map-set member-by-address { address: caller } { member-id: member-id })
    (var-set next-member-id (+ member-id u1))
    
    (ok member-id)
    )
)

;; Contribute STX to the resource pool
(define-public (contribute-stx (amount uint))
    (let (
        (caller tx-sender)
        (member-lookup (map-get? member-by-address { address: caller }))
    )
    (asserts! (>= amount MIN-CONTRIBUTION) ERR-INVALID-AMOUNT)
    (asserts! (is-some member-lookup) ERR-NOT-FOUND)
    
    (match (stx-transfer? amount caller (as-contract tx-sender))
        success
        (let (
            (member-id (get member-id (unwrap! member-lookup ERR-NOT-FOUND)))
            (member-data (unwrap! (map-get? members { member-id: member-id }) ERR-NOT-FOUND))
        )
        (map-set members
            { member-id: member-id }
            (merge member-data { contribution-amount: (+ (get contribution-amount member-data) amount) })
        )
        
        (var-set total-pooled-stx (+ (var-get total-pooled-stx) amount))
        (update-reputation member-id (/ amount u10000)) ;; Reputation bonus for contributions
        
        (ok amount))
        
        error (err error)
    )
    )
)

;; Add a resource to the pool
(define-public (add-resource 
    (name (string-ascii 64))
    (resource-type (string-ascii 32))
    (quantity uint)
    (location (string-ascii 128))
)
    (let (
        (resource-id (var-get next-resource-id))
        (caller tx-sender)
        (member-lookup (map-get? member-by-address { address: caller }))
    )
    (asserts! (is-some member-lookup) ERR-NOT-FOUND)
    (asserts! (is-valid-resource-type resource-type) ERR-INVALID-RESOURCE-TYPE)
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    
    (map-set resources
        { resource-id: resource-id }
        {
            name: name,
            resource-type: resource-type,
            quantity: quantity,
            location: location,
            contributor: caller,
            available: true,
            verified: false,
            added-block: burn-block-height
        }
    )
    
    ;; Update contributor's resource count
    (let (
        (member-id (get member-id (unwrap! member-lookup ERR-NOT-FOUND)))
        (member-data (unwrap! (map-get? members { member-id: member-id }) ERR-NOT-FOUND))
    )
    (map-set members
        { member-id: member-id }
        (merge member-data { resources-contributed: (+ (get resources-contributed member-data) u1) })
    )
    
    (var-set next-resource-id (+ resource-id u1))
    (var-set total-resources (+ (var-get total-resources) u1))
    (update-reputation member-id u50) ;; Reputation bonus for adding resources
    
    (ok resource-id)
    )
    )
)

;; Create a distribution proposal
(define-public (create-proposal
    (title (string-ascii 128))
    (description (string-ascii 512))
    (resource-ids (list 10 uint))
    (beneficiary principal)
    (stx-amount uint)
    (emergency bool)
)
    (let (
        (proposal-id (var-get next-proposal-id))
        (caller tx-sender)
        (member-lookup (map-get? member-by-address { address: caller }))
        (voting-end-block (if emergency (+ burn-block-height u72) (+ burn-block-height VOTING-PERIOD)))
    )
    (asserts! (is-some member-lookup) ERR-NOT-FOUND)
    
    (map-set proposals
        { proposal-id: proposal-id }
        {
            title: title,
            description: description,
            resource-ids: resource-ids,
            beneficiary: beneficiary,
            stx-amount: stx-amount,
            proposer: caller,
            votes-for: u0,
            votes-against: u0,
            voting-ends: voting-end-block,
            executed: false,
            emergency: emergency
        }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
    )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (support bool))
    (let (
        (caller tx-sender)
        (member-lookup (map-get? member-by-address { address: caller }))
        (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-some member-lookup) ERR-NOT-FOUND)
    (asserts! (< burn-block-height (get voting-ends proposal-data)) ERR-VOTING-ENDED)
    (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: caller })) ERR-ALREADY-VOTED)
    
    (let (
        (member-id (get member-id (unwrap! member-lookup ERR-NOT-FOUND)))
        (voting-power (calculate-voting-power member-id))
        (new-votes-for (if support (+ (get votes-for proposal-data) voting-power) (get votes-for proposal-data)))
        (new-votes-against (if support (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-power)))
    )
    
    (map-set votes
        { proposal-id: proposal-id, voter: caller }
        { vote: support, voting-power: voting-power }
    )
    
    (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data {
            votes-for: new-votes-for,
            votes-against: new-votes-against
        })
    )
    
    (update-reputation member-id u10) ;; Small reputation bonus for voting
    (ok voting-power)
    )
    )
)

;; Execute an approved proposal
(define-public (execute-proposal (proposal-id uint))
    (let (
        (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (caller tx-sender)
    )
    (asserts! (>= burn-block-height (get voting-ends proposal-data)) ERR-VOTING-ENDED)
    (asserts! (not (get executed proposal-data)) ERR-ALREADY-EXISTS)
    (asserts! (> (get votes-for proposal-data) (get votes-against proposal-data)) ERR-PROPOSAL-NOT-APPROVED)
    
    ;; Transfer STX if requested
    (if (> (get stx-amount proposal-data) u0)
        (unwrap! (as-contract (stx-transfer? (get stx-amount proposal-data) tx-sender (get beneficiary proposal-data))) ERR-INSUFFICIENT-BALANCE)
        true
    )
    
    ;; Mark resources as distributed
    (map mark-resource-distributed (get resource-ids proposal-data))
    
    ;; Mark proposal as executed
    (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data { executed: true })
    )
    
    ;; Update proposer reputation
    (match (map-get? member-by-address { address: (get proposer proposal-data) })
        proposer-lookup
        (update-reputation (get member-id proposer-lookup) u100)
        false
    )
    
    (ok proposal-id)
    )
)

;; Helper function to mark resources as distributed
(define-private (mark-resource-distributed (resource-id uint))
    (match (map-get? resources { resource-id: resource-id })
        resource-data
        (map-set resources
            { resource-id: resource-id }
            (merge resource-data { available: false })
        )
        false
    )
)

;; Verify a contributed resource (admin only)
(define-public (verify-resource (resource-id uint))
    (let (
        (resource-data (unwrap! (map-get? resources { resource-id: resource-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    
    (map-set resources
        { resource-id: resource-id }
        (merge resource-data { verified: true })
    )
    
    ;; Bonus reputation for verified resources
    (match (map-get? member-by-address { address: (get contributor resource-data) })
        contributor-lookup
        (update-reputation (get member-id contributor-lookup) u75)
        false
    )
    
    (ok resource-id)
    )
)

;; Read-only functions for data access

;; Get member information
(define-read-only (get-member (member-id uint))
    (map-get? members { member-id: member-id })
)

;; Get member ID by address
(define-read-only (get-member-id (address principal))
    (map-get? member-by-address { address: address })
)

;; Get resource information
(define-read-only (get-resource (resource-id uint))
    (map-get? resources { resource-id: resource-id })
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals { proposal-id: proposal-id })
)

;; Get vote information
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes { proposal-id: proposal-id, voter: voter })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    {
        total-members: (- (var-get next-member-id) u1),
        total-resources: (var-get total-resources),
        total-pooled-stx: (var-get total-pooled-stx),
        total-proposals: (- (var-get next-proposal-id) u1),
        emergency-mode: (var-get emergency-mode)
    }
)
