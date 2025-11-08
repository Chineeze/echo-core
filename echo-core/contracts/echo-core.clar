;; Echo Core - DAO Governance Platform
;; A decentralized governance system with temporal stake weighting and reputation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-expired (err u103))
(define-constant err-proposal-executed (err u104))
(define-constant err-insufficient-reputation (err u105))
(define-constant err-invalid-quorum (err u106))

;; Proposal status constants
(define-constant status-active u1)
(define-constant status-passed u2)
(define-constant status-rejected u3)
(define-constant status-executed u4)

;; Data Variables
(define-data-var proposal-count uint u0)
(define-data-var min-reputation-to-propose uint u100)
(define-data-var quorum-threshold uint u20) ;; 20% quorum
(define-data-var execution-delay uint u144) ;; ~24 hours in blocks

;; Data Maps

;; User reputation scores
(define-map user-reputation
    principal
    {
        score: uint,
        participation-count: uint,
        last-activity: uint,
        cross-community-score: uint
    }
)

;; Token stakes with temporal weighting
(define-map user-stakes
    principal
    {
        amount: uint,
        stake-block: uint,
        lock-period: uint
    }
)

;; Proposals
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        description: (string-ascii 1024),
        start-block: uint,
        end-block: uint,
        yes-votes: uint,
        no-votes: uint,
        total-voting-power: uint,
        status: uint,
        executed-at: (optional uint)
    }
)

;; Votes tracking
(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote: bool,
        voting-power: uint,
        voted-at: uint
    }
)

;; Delegation mapping
(define-map delegations
    principal
    {
        delegate: principal,
        voting-power: uint,
        can-veto: bool
    }
)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-user-reputation (user principal))
    (default-to 
        {score: u0, participation-count: u0, last-activity: u0, cross-community-score: u0}
        (map-get? user-reputation user)
    )
)

(define-read-only (get-user-stake (user principal))
    (default-to
        {amount: u0, stake-block: u0, lock-period: u0}
        (map-get? user-stakes user)
    )
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (calculate-voting-power (user principal))
    (let
        (
            (stake-info (get-user-stake user))
            (rep-info (get-user-reputation user))
            (stake-amount (get amount stake-info))
            (stake-duration (- stacks-block-height (get stake-block stake-info)))
            (rep-score (get score rep-info))
            (participation (get participation-count rep-info))
            
            ;; Temporal weighting: longer stakes get bonus
            (temporal-bonus (if (> stake-duration u1000)
                (/ (* stake-amount u20) u100) ;; 20% bonus for long stakes
                u0
            ))
            
            ;; Reputation bonus
            (rep-bonus (/ (* stake-amount rep-score) u10000))
            
            ;; Participation bonus
            (participation-bonus (if (> participation u10)
                (/ (* stake-amount u10) u100) ;; 10% bonus for active participants
                u0
            ))
        )
        (+ stake-amount temporal-bonus rep-bonus participation-bonus)
    )
)

(define-read-only (get-proposal-status (proposal-id uint))
    (match (get-proposal proposal-id)
        proposal (ok (get status proposal))
        err-not-found
    )
)

;; Public functions

;; Initialize or update user reputation
(define-public (update-reputation (user principal) (score-delta int))
    (let
        (
            (current-rep (get-user-reputation user))
            (current-score (get score current-rep))
            (new-score (if (> score-delta 0)
                (+ current-score (to-uint score-delta))
                (if (> current-score (to-uint (* score-delta -1)))
                    (- current-score (to-uint (* score-delta -1)))
                    u0
                )
            ))
        )
        (ok (map-set user-reputation user
            {
                score: new-score,
                participation-count: (+ (get participation-count current-rep) u1),
                last-activity: stacks-block-height,
                cross-community-score: (get cross-community-score current-rep)
            }
        ))
    )
)

;; Stake tokens
(define-public (stake-tokens (amount uint) (lock-period uint))
    (let
        (
            (current-stake (get-user-stake tx-sender))
        )
        (ok (map-set user-stakes tx-sender
            {
                amount: (+ (get amount current-stake) amount),
                stake-block: stacks-block-height,
                lock-period: lock-period
            }
        ))
    )
)

;; Create proposal
(define-public (create-proposal (title (string-ascii 256)) (description (string-ascii 1024)) (voting-period uint))
    (let
        (
            (proposer-rep (get score (get-user-reputation tx-sender)))
            (proposal-id (+ (var-get proposal-count) u1))
        )
        (asserts! (>= proposer-rep (var-get min-reputation-to-propose)) err-insufficient-reputation)
        
        (map-set proposals proposal-id
            {
                proposer: tx-sender,
                title: title,
                description: description,
                start-block: stacks-block-height,
                end-block: (+ stacks-block-height voting-period),
                yes-votes: u0,
                no-votes: u0,
                total-voting-power: u0,
                status: status-active,
                executed-at: none
            }
        )
        
        (var-set proposal-count proposal-id)
        (unwrap-panic (update-reputation tx-sender 10))
        (ok proposal-id)
    )
)

;; Cast vote
(define-public (vote (proposal-id uint) (support bool))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) err-not-found))
            (voter-power (calculate-voting-power tx-sender))
            (current-yes (get yes-votes proposal))
            (current-no (get no-votes proposal))
            (current-total (get total-voting-power proposal))
        )
        ;; Check proposal is active
        (asserts! (is-eq (get status proposal) status-active) err-proposal-executed)
        (asserts! (<= stacks-block-height (get end-block proposal)) err-proposal-expired)
        
        ;; Check hasn't voted
        (asserts! (is-none (get-vote proposal-id tx-sender)) err-already-voted)
        
        ;; Record vote
        (map-set votes {proposal-id: proposal-id, voter: tx-sender}
            {
                vote: support,
                voting-power: voter-power,
                voted-at: stacks-block-height
            }
        )
        
        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                yes-votes: (if support (+ current-yes voter-power) current-yes),
                no-votes: (if support current-no (+ current-no voter-power)),
                total-voting-power: (+ current-total voter-power)
            })
        )
        
        ;; Update voter reputation
        (unwrap-panic (update-reputation tx-sender 5))
        (ok true)
    )
)

;; Finalize proposal
(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) err-not-found))
            (yes-votes (get yes-votes proposal))
            (no-votes (get no-votes proposal))
            (total-votes (get total-voting-power proposal))
            (total-staked (get-total-staked))
            (quorum-met (>= (* total-votes u100) (* total-staked (var-get quorum-threshold))))
            (passed (and quorum-met (> yes-votes no-votes)))
        )
        ;; Check voting period ended
        (asserts! (> stacks-block-height (get end-block proposal)) err-proposal-expired)
        (asserts! (is-eq (get status proposal) status-active) err-proposal-executed)
        
        (map-set proposals proposal-id
            (merge proposal {
                status: (if passed status-passed status-rejected)
            })
        )
        
        (ok passed)
    )
)

;; Execute proposal
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (get-proposal proposal-id) err-not-found))
        )
        (asserts! (is-eq (get status proposal) status-passed) err-proposal-executed)
        (asserts! (>= (- stacks-block-height (get end-block proposal)) (var-get execution-delay)) err-proposal-expired)
        
        (map-set proposals proposal-id
            (merge proposal {
                status: status-executed,
                executed-at: (some stacks-block-height)
            })
        )
        
        (ok true)
    )
)

;; Delegate voting power
(define-public (delegate-voting-power (delegate principal) (can-veto bool))
    (let
        (
            (voter-power (calculate-voting-power tx-sender))
        )
        (ok (map-set delegations tx-sender
            {
                delegate: delegate,
                voting-power: voter-power,
                can-veto: can-veto
            }
        ))
    )
)

;; Helper function to get total staked
(define-private (get-total-staked)
    u1000000 ;; Placeholder - would need to track total in production
)

;; Admin functions
(define-public (set-min-reputation (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set min-reputation-to-propose new-min))
    )
)

(define-public (set-quorum-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-threshold u100) err-invalid-quorum)
        (ok (var-set quorum-threshold new-threshold))
    )
)