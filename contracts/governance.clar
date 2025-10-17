;; ResShare Governance Contract
;; Advanced DAO governance features for disaster relief resource management
;; Handles policy changes, emergency procedures, and community oversight

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-ALREADY-EXISTS (err u2))
(define-constant ERR-NOT-FOUND (err u3))
(define-constant ERR-INSUFFICIENT-QUORUM (err u4))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u5))
(define-constant ERR-PROPOSAL-EXPIRED (err u6))
(define-constant ERR-ALREADY-VOTED (err u7))
(define-constant ERR-PROPOSAL-ACTIVE (err u8))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u9))
(define-constant ERR-EMERGENCY-ACTIVE (err u10))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MIN-QUORUM u1000) ;; Minimum voting power needed for valid governance
(define-constant GOVERNANCE-VOTING-PERIOD u288) ;; ~48 hours for governance votes
(define-constant EMERGENCY-VOTING-PERIOD u72) ;; ~12 hours for emergency votes
(define-constant MIN-REPUTATION-PROPOSE u500) ;; Minimum reputation to create proposals
(define-constant REPUTATION-VOTE-WEIGHT u10) ;; Reputation multiplier for voting power
(define-constant SUPER-MAJORITY-THRESHOLD u6667) ;; 66.67% for critical changes

;; Proposal types
(define-constant PROPOSAL-TYPE-POLICY-CHANGE u1)
(define-constant PROPOSAL-TYPE-MEMBER-ACTION u2)
(define-constant PROPOSAL-TYPE-CONTRACT-UPGRADE u3)
(define-constant PROPOSAL-TYPE-EMERGENCY-PROTOCOL u4)
(define-constant PROPOSAL-TYPE-TREASURY-ALLOCATION u5)
(define-constant PROPOSAL-TYPE-REPUTATION-ADJUSTMENT u6)

;; Data variables
(define-data-var next-governance-proposal-id uint u1)
(define-data-var emergency-council-active bool false)
(define-data-var governance-pause bool false)
(define-data-var min-proposal-stake uint u5000000) ;; 5 STX to create proposals
(define-data-var proposal-execution-delay uint u144) ;; 24 hour execution delay

;; Emergency council members (trusted addresses for emergency decisions)
(define-map emergency-council
    { member: principal }
    { 
        active: bool,
        appointed-block: uint,
        emergency-votes: uint
    }
)

;; Governance proposals
(define-map governance-proposals
    { proposal-id: uint }
    {
        title: (string-ascii 128),
        description: (string-ascii 512),
        proposal-type: uint,
        proposer: principal,
        target-contract: (optional principal),
        execution-data: (optional (buff 2048)),
        stx-amount: uint,
        votes-for: uint,
        votes-against: uint,
        abstain-votes: uint,
        total-voting-power: uint,
        voting-ends: uint,
        executed: bool,
        execution-block: (optional uint),
        requires-super-majority: bool,
        emergency: bool
    }
)

;; Governance voting records
(define-map governance-votes
    { proposal-id: uint, voter: principal }
    { 
        vote: uint, ;; 1=for, 2=against, 3=abstain
        voting-power: uint,
        vote-block: uint
    }
)

;; Policy registry for DAO parameters
(define-map dao-policies
    { policy-name: (string-ascii 64) }
    {
        value: uint,
        last-updated: uint,
        updater: principal
    }
)

;; Member sanctions and privileges
(define-map member-sanctions
    { member: principal }
    {
        sanctioned: bool,
        sanction-type: (string-ascii 64),
        sanction-expires: uint,
        sanctioned-by: principal
    }
)

;; Reputation adjustments tracking
(define-map reputation-adjustments
    { adjustment-id: uint }
    {
        target-member: principal,
        adjustment: int,
        reason: (string-ascii 128),
        approved-by: principal,
        applied-block: uint
    }
)

;; Track next adjustment ID
(define-data-var next-adjustment-id uint u1)

;; Validate proposal types
(define-private (is-valid-proposal-type (proposal-type uint))
    (or
        (is-eq proposal-type PROPOSAL-TYPE-POLICY-CHANGE)
        (is-eq proposal-type PROPOSAL-TYPE-MEMBER-ACTION)
        (is-eq proposal-type PROPOSAL-TYPE-CONTRACT-UPGRADE)
        (is-eq proposal-type PROPOSAL-TYPE-EMERGENCY-PROTOCOL)
        (is-eq proposal-type PROPOSAL-TYPE-TREASURY-ALLOCATION)
        (is-eq proposal-type PROPOSAL-TYPE-REPUTATION-ADJUSTMENT)
    )
)

;; Check if proposal requires super majority
(define-private (requires-super-majority (proposal-type uint))
    (or
        (is-eq proposal-type PROPOSAL-TYPE-CONTRACT-UPGRADE)
        (is-eq proposal-type PROPOSAL-TYPE-EMERGENCY-PROTOCOL)
        (is-eq proposal-type PROPOSAL-TYPE-POLICY-CHANGE)
    )
)

;; Calculate governance voting power (includes reputation bonus)
(define-private (calculate-governance-voting-power (member principal))
    (let (
        ;; This would interface with the resource-sharing contract in practice
        ;; For now, we'll use a simplified calculation
        (base-power u1)
        (reputation-bonus u0) ;; Would get from resource contract
        (stake-bonus u0) ;; Based on STX staked for governance
    )
    (+ base-power reputation-bonus stake-bonus))
)

;; Check if member has sufficient reputation to propose
(define-private (can-create-proposal (member principal))
    (let (
        ;; In practice, this would check the resource-sharing contract
        (member-reputation u100) ;; Placeholder
    )
    (>= member-reputation MIN-REPUTATION-PROPOSE))
)

;; Initialize emergency council member
(define-public (add-emergency-council-member (member principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (asserts! (is-none (map-get? emergency-council { member: member })) ERR-ALREADY-EXISTS)
        
        (map-set emergency-council
            { member: member }
            {
                active: true,
                appointed-block: burn-block-height,
                emergency-votes: u0
            }
        )
        
        (ok member)
    )
)

;; Create a governance proposal
(define-public (create-governance-proposal
    (title (string-ascii 128))
    (description (string-ascii 512))
    (proposal-type uint)
    (target-contract (optional principal))
    (execution-data (optional (buff 2048)))
    (stx-amount uint)
    (emergency bool)
)
    (let (
        (proposal-id (var-get next-governance-proposal-id))
        (caller tx-sender)
        (voting-period (if emergency EMERGENCY-VOTING-PERIOD GOVERNANCE-VOTING-PERIOD))
        (super-majority-required (requires-super-majority proposal-type))
    )
    (asserts! (not (var-get governance-pause)) ERR-EMERGENCY-ACTIVE)
    (asserts! (is-valid-proposal-type proposal-type) ERR-INVALID-PROPOSAL-TYPE)
    (asserts! (can-create-proposal caller) ERR-INSUFFICIENT-REPUTATION)
    
    ;; Stake STX to create proposal (prevents spam)
    (if (> (var-get min-proposal-stake) u0)
        (unwrap! (stx-transfer? (var-get min-proposal-stake) caller (as-contract tx-sender)) ERR-UNAUTHORIZED)
        true
    )
    
    (map-set governance-proposals
        { proposal-id: proposal-id }
        {
            title: title,
            description: description,
            proposal-type: proposal-type,
            proposer: caller,
            target-contract: target-contract,
            execution-data: execution-data,
            stx-amount: stx-amount,
            votes-for: u0,
            votes-against: u0,
            abstain-votes: u0,
            total-voting-power: u0,
            voting-ends: (+ burn-block-height voting-period),
            executed: false,
            execution-block: none,
            requires-super-majority: super-majority-required,
            emergency: emergency
        }
    )
    
    (var-set next-governance-proposal-id (+ proposal-id u1))
    (ok proposal-id)
    )
)

;; Vote on governance proposal
(define-public (vote-on-governance-proposal (proposal-id uint) (vote uint))
    (let (
        (caller tx-sender)
        (proposal-data (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (voting-power (calculate-governance-voting-power caller))
        (existing-vote (map-get? governance-votes { proposal-id: proposal-id, voter: caller }))
    )
    (asserts! (< burn-block-height (get voting-ends proposal-data)) ERR-PROPOSAL-EXPIRED)
    (asserts! (or (is-eq vote u1) (is-eq vote u2) (is-eq vote u3)) ERR-INVALID-PROPOSAL-TYPE)
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    
    ;; Record the vote
    (map-set governance-votes
        { proposal-id: proposal-id, voter: caller }
        {
            vote: vote,
            voting-power: voting-power,
            vote-block: burn-block-height
        }
    )
    
    ;; Update proposal vote counts
    (let (
        (new-votes-for (if (is-eq vote u1) (+ (get votes-for proposal-data) voting-power) (get votes-for proposal-data)))
        (new-votes-against (if (is-eq vote u2) (+ (get votes-against proposal-data) voting-power) (get votes-against proposal-data)))
        (new-abstain-votes (if (is-eq vote u3) (+ (get abstain-votes proposal-data) voting-power) (get abstain-votes proposal-data)))
        (new-total-power (+ (get total-voting-power proposal-data) voting-power))
    )
    
    (map-set governance-proposals
        { proposal-id: proposal-id }
        (merge proposal-data {
            votes-for: new-votes-for,
            votes-against: new-votes-against,
            abstain-votes: new-abstain-votes,
            total-voting-power: new-total-power
        })
    )
    
    (ok voting-power)
    )
    )
)

;; Execute approved governance proposal
(define-public (execute-governance-proposal (proposal-id uint))
    (let (
        (proposal-data (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
        (caller tx-sender)
    )
    (asserts! (>= burn-block-height (get voting-ends proposal-data)) ERR-PROPOSAL-ACTIVE)
    (asserts! (not (get executed proposal-data)) ERR-ALREADY-EXISTS)
    (asserts! (>= (get total-voting-power proposal-data) MIN-QUORUM) ERR-INSUFFICIENT-QUORUM)
    
    ;; Check if proposal passed
    (let (
        (votes-for (get votes-for proposal-data))
        (votes-against (get votes-against proposal-data))
        (total-decisive-votes (+ votes-for votes-against))
        (approval-threshold (if (get requires-super-majority proposal-data) 
                                (/ (* total-decisive-votes SUPER-MAJORITY-THRESHOLD) u10000)
                                (+ (/ total-decisive-votes u2) u1)))
    )
    (asserts! (>= votes-for approval-threshold) ERR-INSUFFICIENT-QUORUM)
    
    ;; Execute based on proposal type
    (let (
        (execution-result (execute-proposal-action proposal-id))
    )
    
    ;; Mark as executed
    (map-set governance-proposals
        { proposal-id: proposal-id }
        (merge proposal-data {
            executed: true,
            execution-block: (some burn-block-height)
        })
    )
    
    ;; Return staked STX to proposer
    (if (> (var-get min-proposal-stake) u0)
        (unwrap! (as-contract (stx-transfer? (var-get min-proposal-stake) tx-sender (get proposer proposal-data))) ERR-UNAUTHORIZED)
        true
    )
    
    (ok proposal-id)
    )
    )
    )
)

;; Execute specific proposal actions based on proposal ID
(define-private (execute-proposal-action (proposal-id uint))
    (let (
        (proposal-data (unwrap-panic (map-get? governance-proposals { proposal-id: proposal-id })))
        (proposal-type (get proposal-type proposal-data))
    )
    (if (is-eq proposal-type PROPOSAL-TYPE-TREASURY-ALLOCATION)
        (execute-treasury-allocation proposal-id)
        (if (is-eq proposal-type PROPOSAL-TYPE-MEMBER-ACTION)
            (execute-member-action proposal-id)
            (if (is-eq proposal-type PROPOSAL-TYPE-REPUTATION-ADJUSTMENT)
                (execute-reputation-adjustment proposal-id)
                true ;; Other types handled elsewhere
            )
        )
    )
    )
)

;; Execute treasury allocation
(define-private (execute-treasury-allocation (proposal-id uint))
    (let (
        (proposal-data (unwrap-panic (map-get? governance-proposals { proposal-id: proposal-id })))
        (amount (get stx-amount proposal-data))
        (target-contract (get target-contract proposal-data))
    )
    (if (is-some target-contract)
        ;; Transfer to specified contract
        (match (as-contract (stx-transfer? amount tx-sender (unwrap-panic target-contract)))
            success true
            error false
        )
        ;; Transfer to proposer if no target specified
        (match (as-contract (stx-transfer? amount tx-sender (get proposer proposal-data)))
            success true
            error false
        )
    )
    )
)

;; Execute member action (sanctions, etc.)
(define-private (execute-member-action (proposal-id uint))
    ;; Implementation would depend on specific member actions
    ;; This is a placeholder for member sanction/privilege changes
    true
)

;; Execute reputation adjustment
(define-private (execute-reputation-adjustment (proposal-id uint))
    ;; Record reputation adjustment
    ;; Implementation would interface with resource-sharing contract
    true
)

;; Emergency council vote for critical situations
(define-public (emergency-council-vote (action (string-ascii 128)) (target principal))
    (let (
        (caller tx-sender)
        (council-member (map-get? emergency-council { member: caller }))
    )
    (asserts! (is-some council-member) ERR-UNAUTHORIZED)
    (asserts! (get active (unwrap! council-member ERR-UNAUTHORIZED)) ERR-UNAUTHORIZED)
    
    ;; Implementation for emergency actions
    ;; This could pause contracts, execute emergency distributions, etc.
    
    (ok action)
    )
)

;; Update DAO policy
(define-public (update-dao-policy (policy-name (string-ascii 64)) (value uint))
    (begin
        ;; This would typically be called by executed governance proposals
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED) ;; Placeholder auth
        
        (map-set dao-policies
            { policy-name: policy-name }
            {
                value: value,
                last-updated: burn-block-height,
                updater: tx-sender
            }
        )
        
        (ok value)
    )
)

;; Read-only functions

;; Get governance proposal
(define-read-only (get-governance-proposal (proposal-id uint))
    (map-get? governance-proposals { proposal-id: proposal-id })
)

;; Get governance vote
(define-read-only (get-governance-vote (proposal-id uint) (voter principal))
    (map-get? governance-votes { proposal-id: proposal-id, voter: voter })
)

;; Get emergency council member info
(define-read-only (get-emergency-council-member (member principal))
    (map-get? emergency-council { member: member })
)

;; Get DAO policy
(define-read-only (get-dao-policy (policy-name (string-ascii 64)))
    (map-get? dao-policies { policy-name: policy-name })
)

;; Get member sanctions
(define-read-only (get-member-sanctions (member principal))
    (map-get? member-sanctions { member: member })
)

;; Get governance statistics
(define-read-only (get-governance-stats)
    {
        total-proposals: (- (var-get next-governance-proposal-id) u1),
        emergency-council-active: (var-get emergency-council-active),
        governance-paused: (var-get governance-pause),
        min-proposal-stake: (var-get min-proposal-stake),
        execution-delay: (var-get proposal-execution-delay)
    }
)

;; Check if proposal has quorum and passed
(define-read-only (proposal-passed (proposal-id uint))
    (match (map-get? governance-proposals { proposal-id: proposal-id })
        proposal
        (let (
            (votes-for (get votes-for proposal))
            (votes-against (get votes-against proposal))
            (total-decisive (+ votes-for votes-against))
            (has-quorum (>= (get total-voting-power proposal) MIN-QUORUM))
            (threshold (if (get requires-super-majority proposal)
                          (/ (* total-decisive SUPER-MAJORITY-THRESHOLD) u10000)
                          (+ (/ total-decisive u2) u1)))
        )
        (and has-quorum (>= votes-for threshold)))
        false
    )
)
