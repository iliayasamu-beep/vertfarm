;; title: governance-token
;; version: 1.0.0
;; summary: VertFarm Governance Token Contract - FARM tokens for DAO voting and ownership
;; description: This contract manages FARM governance tokens, DAO proposals, voting, and delegation for the VertFarm ecosystem

;; traits
;;

;; token definitions
(define-fungible-token farm-token)

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INSUFFICIENT_BALANCE (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u203))
(define-constant ERR_PROPOSAL_ENDED (err u204))
(define-constant ERR_PROPOSAL_ACTIVE (err u205))
(define-constant ERR_ALREADY_VOTED (err u206))
(define-constant ERR_INSUFFICIENT_TOKENS (err u207))
(define-constant ERR_INVALID_PROPOSAL_TYPE (err u208))
(define-constant ERR_DELEGATION_FAILED (err u209))
(define-constant ERR_INVALID_RECIPIENT (err u210))

;; Token metadata
(define-constant TOKEN_NAME "VertFarm Token")
(define-constant TOKEN_SYMBOL "FARM")
(define-constant TOKEN_DECIMALS u6)
(define-constant TOKEN_URI "https://vertfarm.dao/token-metadata.json")

;; Governance parameters
(define-constant MIN_PROPOSAL_THRESHOLD u1000000000) ;; 1000 FARM tokens
(define-constant VOTING_PERIOD u1008)               ;; ~7 days in blocks
(define-constant EXECUTION_DELAY u288)              ;; ~2 days in blocks
(define-constant QUORUM_PERCENTAGE u2500)           ;; 25% in basis points

;; Proposal types
(define-constant PROPOSAL_TYPE_FARM_CREATION u1)
(define-constant PROPOSAL_TYPE_CROP_SELECTION u2)
(define-constant PROPOSAL_TYPE_BUDGET_ALLOCATION u3)
(define-constant PROPOSAL_TYPE_PARAMETER_CHANGE u4)
(define-constant PROPOSAL_TYPE_EMERGENCY u5)

;; Maximum token supply
(define-constant MAX_TOKEN_SUPPLY u1000000000000000) ;; 1 billion FARM tokens

;; data vars
(define-data-var proposal-counter uint u0)
(define-data-var total-token-supply uint u0)
(define-data-var total-delegated-power uint u0)
(define-data-var governance-active bool true)

;; data maps

;; DAO proposals
(define-map proposals
    uint ;; proposal-id
    {
        title: (string-ascii 100),
        description: (string-ascii 500),
        proposal-type: uint,
        proposer: principal,
        start-height: uint,
        end-height: uint,
        execution-height: uint,
        votes-for: uint,
        votes-against: uint,
        total-voters: uint,
        executed: bool,
        passed: bool,
        proposal-data: (string-ascii 200) ;; encoded proposal parameters
    }
)

;; Individual votes on proposals
(define-map proposal-votes
    { proposal-id: uint, voter: principal }
    {
        vote: bool, ;; true = for, false = against
        voting-power: uint,
        vote-height: uint,
        delegated-from: (optional principal)
    }
)

;; Vote delegation
(define-map vote-delegations
    principal ;; delegator
    {
        delegate: principal,
        delegation-height: uint,
        tokens-delegated: uint,
        is-active: bool
    }
)

;; Token holder governance stats
(define-map governance-stats
    principal
    {
        proposals-created: uint,
        votes-cast: uint,
        voting-power-delegated: uint,
        voting-power-received: uint,
        last-vote-height: uint,
        governance-score: uint ;; 1-100 participation score
    }
)

;; Token distribution tracking
(define-map token-distributions
    uint ;; distribution-id
    {
        recipient: principal,
        amount: uint,
        distribution-type: uint, ;; 1=investment_reward, 2=governance_reward, 3=initial_distribution
        distribution-height: uint,
        farm-id: (optional uint),
        vesting-schedule: (optional uint) ;; blocks until fully vested
    }
)

;; Vesting schedules
(define-map token-vesting
    { holder: principal, vesting-id: uint }
    {
        total-amount: uint,
        vested-amount: uint,
        vesting-start: uint,
        vesting-duration: uint, ;; blocks
        last-claim: uint
    }
)

;; Token staking for enhanced governance
(define-map token-stakes
    principal
    {
        staked-amount: uint,
        stake-height: uint,
        lock-duration: uint,
        unlock-height: uint,
        voting-multiplier: uint ;; 100 = 1x, 150 = 1.5x
    }
)

;; public functions

;; Transfer tokens (standard SIP-010 function)
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (is-eq tx-sender sender) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (not (is-eq sender recipient)) ERR_INVALID_RECIPIENT)
        
        (try! (ft-transfer? farm-token amount sender recipient))
        
        (print {
            event: "transfer",
            sender: sender,
            recipient: recipient,
            amount: amount,
            memo: memo
        })
        
        (ok true)
    )
)

;; Mint tokens (admin only)
(define-public (mint (amount uint) (recipient principal))
    (let
        (
            (current-supply (var-get total-token-supply))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (<= (+ current-supply amount) MAX_TOKEN_SUPPLY) ERR_INVALID_AMOUNT)
        
        (try! (ft-mint? farm-token amount recipient))
        (var-set total-token-supply (+ current-supply amount))
        
        (print {
            event: "mint",
            recipient: recipient,
            amount: amount,
            new-supply: (+ current-supply amount)
        })
        
        (ok amount)
    )
)

;; Distribute tokens for farm investments
(define-public (distribute-investment-tokens (investor principal) (amount uint) (farm-id uint))
    (let
        (
            (distribution-id (+ u1 (get-distribution-counter)))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        ;; Mint tokens to investor
        (try! (mint amount investor))
        
        ;; Record distribution
        (map-set token-distributions distribution-id {
            recipient: investor,
            amount: amount,
            distribution-type: u1, ;; investment reward
            distribution-height: stacks-block-height,
            farm-id: (some farm-id),
            vesting-schedule: none
        })
        
        (ok distribution-id)
    )
)

;; Create governance proposal
(define-public (create-proposal 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (proposal-type uint)
    (proposal-data (string-ascii 200))
    )
    (let
        (
            (sender tx-sender)
            (sender-balance (ft-get-balance farm-token sender))
            (new-proposal-id (+ (var-get proposal-counter) u1))
            (voting-power (get-effective-voting-power sender))
        )
        (asserts! (var-get governance-active) ERR_UNAUTHORIZED)
        (asserts! (>= voting-power MIN_PROPOSAL_THRESHOLD) ERR_INSUFFICIENT_TOKENS)
        (asserts! (and (>= proposal-type PROPOSAL_TYPE_FARM_CREATION) 
                      (<= proposal-type PROPOSAL_TYPE_EMERGENCY)) ERR_INVALID_PROPOSAL_TYPE)
        
        (let
            (
                (end-height (+ stacks-block-height VOTING_PERIOD))
                (execution-height (+ end-height EXECUTION_DELAY))
            )
            
            (map-set proposals new-proposal-id {
                title: title,
                description: description,
                proposal-type: proposal-type,
                proposer: sender,
                start-height: stacks-block-height,
                end-height: end-height,
                execution-height: execution-height,
                votes-for: u0,
                votes-against: u0,
                total-voters: u0,
                executed: false,
                passed: false,
                proposal-data: proposal-data
            })
            
            ;; Update proposer stats
            (let
                ((stats (default-to 
                    { proposals-created: u0, votes-cast: u0, voting-power-delegated: u0, 
                      voting-power-received: u0, last-vote-height: u0, governance-score: u50 }
                    (map-get? governance-stats sender))))
                (map-set governance-stats sender
                    (merge stats {
                        proposals-created: (+ (get proposals-created stats) u1)
                    })
                )
            )
            
            (var-set proposal-counter new-proposal-id)
            
            (ok new-proposal-id)
        )
    )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
    (let
        (
            (sender tx-sender)
            (proposal-data (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
            (voting-power (get-effective-voting-power sender))
        )
        (asserts! (var-get governance-active) ERR_UNAUTHORIZED)
        (asserts! (< stacks-block-height (get end-height proposal-data)) ERR_PROPOSAL_ENDED)
        (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: sender })) ERR_ALREADY_VOTED)
        (asserts! (> voting-power u0) ERR_INSUFFICIENT_TOKENS)
        
        ;; Record vote
        (map-set proposal-votes { proposal-id: proposal-id, voter: sender }
            {
                vote: vote,
                voting-power: voting-power,
                vote-height: stacks-block-height,
                delegated-from: none
            }
        )
        
        ;; Update proposal vote counts
        (if vote
            (map-set proposals proposal-id
                (merge proposal-data {
                    votes-for: (+ (get votes-for proposal-data) voting-power),
                    total-voters: (+ (get total-voters proposal-data) u1)
                })
            )
            (map-set proposals proposal-id
                (merge proposal-data {
                    votes-against: (+ (get votes-against proposal-data) voting-power),
                    total-voters: (+ (get total-voters proposal-data) u1)
                })
            )
        )
        
        ;; Update voter stats
        (let
            ((stats (default-to 
                { proposals-created: u0, votes-cast: u0, voting-power-delegated: u0, 
                  voting-power-received: u0, last-vote-height: u0, governance-score: u50 }
                (map-get? governance-stats sender))))
            (map-set governance-stats sender
                (merge stats {
                    votes-cast: (+ (get votes-cast stats) u1),
                    last-vote-height: stacks-block-height,
                    governance-score: (if (<= (+ (get governance-score stats) u5) u100)
                        (+ (get governance-score stats) u5)
                        u100
                    )
                })
            )
        )
        
        (ok voting-power)
    )
)

;; Delegate voting power
(define-public (delegate-voting-power (delegate principal) (amount uint))
    (let
        (
            (sender tx-sender)
            (sender-balance (ft-get-balance farm-token sender))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (<= amount sender-balance) ERR_INSUFFICIENT_BALANCE)
        (asserts! (not (is-eq sender delegate)) ERR_INVALID_RECIPIENT)
        
        ;; Update delegation
        (map-set vote-delegations sender {
            delegate: delegate,
            delegation-height: stacks-block-height,
            tokens-delegated: amount,
            is-active: true
        })
        
        ;; Update stats for both parties
        (let
            (
                (delegator-stats (default-to 
                    { proposals-created: u0, votes-cast: u0, voting-power-delegated: u0, 
                      voting-power-received: u0, last-vote-height: u0, governance-score: u50 }
                    (map-get? governance-stats sender)))
                (delegate-stats (default-to 
                    { proposals-created: u0, votes-cast: u0, voting-power-delegated: u0, 
                      voting-power-received: u0, last-vote-height: u0, governance-score: u50 }
                    (map-get? governance-stats delegate)))
            )
            (map-set governance-stats sender
                (merge delegator-stats {
                    voting-power-delegated: (+ (get voting-power-delegated delegator-stats) amount)
                })
            )
            (map-set governance-stats delegate
                (merge delegate-stats {
                    voting-power-received: (+ (get voting-power-received delegate-stats) amount)
                })
            )
        )
        
        (var-set total-delegated-power (+ (var-get total-delegated-power) amount))
        
        (ok amount)
    )
)

;; Revoke delegation
(define-public (revoke-delegation)
    (let
        (
            (sender tx-sender)
            (delegation (unwrap! (map-get? vote-delegations sender) ERR_DELEGATION_FAILED))
        )
        (asserts! (get is-active delegation) ERR_DELEGATION_FAILED)
        
        ;; Deactivate delegation
        (map-set vote-delegations sender
            (merge delegation { is-active: false })
        )
        
        ;; Update total delegated power
        (var-set total-delegated-power 
            (- (var-get total-delegated-power) (get tokens-delegated delegation))
        )
        
        (ok (get tokens-delegated delegation))
    )
)

;; Stake tokens for governance boost
(define-public (stake-tokens (amount uint) (lock-duration uint))
    (let
        (
            (sender tx-sender)
            (sender-balance (ft-get-balance farm-token sender))
            (multiplier (calculate-voting-multiplier lock-duration))
        )
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (asserts! (<= amount sender-balance) ERR_INSUFFICIENT_BALANCE)
        (asserts! (is-none (map-get? token-stakes sender)) ERR_DELEGATION_FAILED)
        
        ;; Transfer tokens to contract for staking
        (try! (ft-transfer? farm-token amount sender (as-contract tx-sender)))
        
        ;; Record stake
        (map-set token-stakes sender {
            staked-amount: amount,
            stake-height: stacks-block-height,
            lock-duration: lock-duration,
            unlock-height: (+ stacks-block-height lock-duration),
            voting-multiplier: multiplier
        })
        
        (ok amount)
    )
)

;; Unstake tokens after lock period
(define-public (unstake-tokens)
    (let
        (
            (sender tx-sender)
            (stake-data (unwrap! (map-get? token-stakes sender) ERR_DELEGATION_FAILED))
        )
        (asserts! (>= stacks-block-height (get unlock-height stake-data)) ERR_PROPOSAL_ACTIVE)
        
        ;; Return staked tokens
        (try! (as-contract (ft-transfer? farm-token (get staked-amount stake-data) tx-sender sender)))
        
        ;; Remove stake record
        (map-delete token-stakes sender)
        
        (ok (get staked-amount stake-data))
    )
)

;; Execute passed proposal (admin only)
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (sender tx-sender)
            (proposal-data (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
            (total-supply (ft-get-supply farm-token))
            (total-votes (+ (get votes-for proposal-data) (get votes-against proposal-data)))
            (required-quorum (/ (* total-supply QUORUM_PERCENTAGE) u10000))
        )
        (asserts! (is-eq sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (>= stacks-block-height (get execution-height proposal-data)) ERR_PROPOSAL_ACTIVE)
        (asserts! (not (get executed proposal-data)) ERR_PROPOSAL_ENDED)
        (asserts! (>= total-votes required-quorum) ERR_INSUFFICIENT_TOKENS)
        (asserts! (> (get votes-for proposal-data) (get votes-against proposal-data)) ERR_PROPOSAL_ENDED)
        
        ;; Mark as executed and passed
        (map-set proposals proposal-id
            (merge proposal-data {
                executed: true,
                passed: true
            })
        )
        
        (ok proposal-id)
    )
)

;; read only functions

;; Standard SIP-010 functions
(define-read-only (get-name)
    (ok TOKEN_NAME)
)

(define-read-only (get-symbol)
    (ok TOKEN_SYMBOL)
)

(define-read-only (get-decimals)
    (ok TOKEN_DECIMALS)
)

(define-read-only (get-balance (account principal))
    (ok (ft-get-balance farm-token account))
)

(define-read-only (get-total-supply)
    (ok (ft-get-supply farm-token))
)

(define-read-only (get-token-uri)
    (ok (some TOKEN_URI))
)

;; Governance functions
(define-read-only (get-proposal-info (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-vote-info (proposal-id uint) (voter principal))
    (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-delegation-info (delegator principal))
    (map-get? vote-delegations delegator)
)

(define-read-only (get-governance-stats (holder principal))
    (map-get? governance-stats holder)
)

(define-read-only (get-stake-info (holder principal))
    (map-get? token-stakes holder)
)

;; Calculate effective voting power including delegations and stakes
(define-read-only (get-effective-voting-power (holder principal))
    (let
        (
            (base-balance (ft-get-balance farm-token holder))
            (delegation-received (default-to u0 
                (get voting-power-received 
                    (map-get? governance-stats holder))))
            (stake-data (map-get? token-stakes holder))
            (stake-multiplier (default-to u100 
                (get voting-multiplier stake-data)))
        )
        (+ base-balance delegation-received (/ (* base-balance (- stake-multiplier u100)) u100))
    )
)

;; Check if proposal can be executed
(define-read-only (can-execute-proposal (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
        (let
            (
                (total-supply (ft-get-supply farm-token))
                (total-votes (+ (get votes-for proposal-data) (get votes-against proposal-data)))
                (required-quorum (/ (* total-supply QUORUM_PERCENTAGE) u10000))
            )
            (and
                (>= stacks-block-height (get execution-height proposal-data))
                (not (get executed proposal-data))
                (>= total-votes required-quorum)
                (> (get votes-for proposal-data) (get votes-against proposal-data))
            )
        )
        false
    )
)

;; Get governance statistics
(define-read-only (get-dao-stats)
    {
        total-proposals: (var-get proposal-counter),
        total-supply: (ft-get-supply farm-token),
        total-delegated: (var-get total-delegated-power),
        governance-active: (var-get governance-active),
        min-proposal-threshold: MIN_PROPOSAL_THRESHOLD,
        voting-period: VOTING_PERIOD,
        quorum-percentage: QUORUM_PERCENTAGE
    }
)

;; private functions

;; Calculate voting multiplier based on lock duration
(define-private (calculate-voting-multiplier (lock-duration uint))
    (let
        ((blocks-per-month (* u144 u30))) ;; Approximate blocks per month
        (if (>= lock-duration (* blocks-per-month u12)) ;; 12+ months
            u200 ;; 2x multiplier
            (if (>= lock-duration (* blocks-per-month u6)) ;; 6+ months
                u150 ;; 1.5x multiplier
                u125 ;; 1.25x multiplier for shorter periods
            )
        )
    )
)

;; Get distribution counter (simplified)
(define-private (get-distribution-counter)
    ;; In a full implementation, this would track actual distribution IDs
    u0
)
