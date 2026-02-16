;; Ionic Governance - Simplified DAO Contract
;; A reputation-weighted governance system with proposal management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-closed (err u104))
(define-constant err-insufficient-reputation (err u105))

;; Data Variables
(define-data-var proposal-count uint u0)
(define-data-var min-reputation-to-propose uint u100)
(define-data-var voting-period uint u1440) ;; ~10 days in blocks

;; Data Maps
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        description: (string-ascii 1024),
        votes-for: uint,
        votes-against: uint,
        start-block: uint,
        end-block: uint,
        executed: bool,
        status: (string-ascii 20)
    }
)

(define-map user-reputation principal uint)

(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote-weight: uint,
        support: bool,
        block-height: uint
    }
)

(define-map delegations
    principal
    {
        delegate: principal,
        active: bool
    }
)

;; Read-only functions

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-reputation (user principal))
    (default-to u0 (map-get? user-reputation user))
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

(define-read-only (get-delegation (user principal))
    (map-get? delegations user)
)

(define-read-only (get-proposal-count)
    (var-get proposal-count)
)

(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal (and
            (< block-height (get end-block proposal))
            (not (get executed proposal))
        )
        false
    )
)

;; Public functions

(define-public (initialize-reputation (user principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set user-reputation user amount))
    )
)

(define-public (create-proposal (title (string-ascii 256)) (description (string-ascii 1024)))
    (let
        (
            (proposer-reputation (get-reputation tx-sender))
            (proposal-id (+ (var-get proposal-count) u1))
            (end-block (+ block-height (var-get voting-period)))
        )
        (asserts! (>= proposer-reputation (var-get min-reputation-to-propose)) err-insufficient-reputation)
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            votes-for: u0,
            votes-against: u0,
            start-block: block-height,
            end-block: end-block,
            executed: false,
            status: "active"
        })
        (var-set proposal-count proposal-id)
        (ok proposal-id)
    )
)

(define-public (vote (proposal-id uint) (support bool))
    (let
        (
            (voter-reputation (get-reputation tx-sender))
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (existing-vote (map-get? votes {proposal-id: proposal-id, voter: tx-sender}))
        )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (is-proposal-active proposal-id) err-proposal-closed)
        (asserts! (> voter-reputation u0) err-insufficient-reputation)
        
        ;; Record vote
        (map-set votes 
            {proposal-id: proposal-id, voter: tx-sender}
            {
                vote-weight: voter-reputation,
                support: support,
                block-height: block-height
            }
        )
        
        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                votes-for: (if support 
                    (+ (get votes-for proposal) voter-reputation)
                    (get votes-for proposal)
                ),
                votes-against: (if support
                    (get votes-against proposal)
                    (+ (get votes-against proposal) voter-reputation)
                )
            })
        )
        (ok true)
    )
)

(define-public (delegate-vote (delegate principal))
    (begin
        (asserts! (not (is-eq tx-sender delegate)) err-unauthorized)
        (ok (map-set delegations tx-sender {
            delegate: delegate,
            active: true
        }))
    )
)

(define-public (revoke-delegation)
    (ok (map-delete delegations tx-sender))
)

(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts! (>= block-height (get end-block proposal)) err-proposal-closed)
        (asserts! (not (get executed proposal)) err-unauthorized)
        (asserts! (> (get votes-for proposal) (get votes-against proposal)) err-unauthorized)
        
        (map-set proposals proposal-id
            (merge proposal {
                executed: true,
                status: "executed"
            })
        )
        
        ;; Update proposer reputation on successful proposal
        (map-set user-reputation 
            (get proposer proposal)
            (+ (get-reputation (get proposer proposal)) u50)
        )
        
        (ok true)
    )
)

(define-public (update-reputation (user principal) (delta int))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (let
            (
                (current-rep (get-reputation user))
                (new-rep (if (> delta 0)
                    (+ current-rep (to-uint delta))
                    (if (> current-rep (to-uint (* delta -1)))
                        (- current-rep (to-uint (* delta -1)))
                        u0
                    )
                ))
            )
            (ok (map-set user-reputation user new-rep))
        )
    )
)

;; Administrative functions

(define-public (set-voting-period (new-period uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set voting-period new-period))
    )
)

(define-public (set-min-reputation (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set min-reputation-to-propose new-min))
    )
)