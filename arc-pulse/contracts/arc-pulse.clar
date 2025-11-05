;; ArcPulse DAO Governance Platform
;; A next-generation DAO governance platform with AI-assisted skill matching and dynamic committees

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-proposal-not-active (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-insufficient-stake (err u106))
(define-constant err-invalid-committee (err u107))
(define-constant err-committee-full (err u108))

;; Token constants
(define-constant token-name "ArcPulse Governance Token")
(define-constant token-symbol "APGT")
(define-constant token-decimals u6)
(define-constant total-supply u1000000000000) ;; 1 million tokens with 6 decimals

;; Governance parameters
(define-constant min-proposal-stake u1000000) ;; Minimum stake to create proposal
(define-constant base-quorum-percentage u20) ;; Base 20% quorum
(define-constant max-committee-size u15)
(define-constant proposal-voting-period u1440) ;; ~10 days in blocks

;; Data Variables
(define-data-var proposal-nonce uint u0)
(define-data-var reputation-nft-nonce uint u0)
(define-data-var committee-nonce uint u0)

;; Token balances
(define-map token-balances principal uint)
(define-map token-delegations principal principal)

;; Reputation NFT tracking
(define-map reputation-nfts uint {
    owner: principal,
    reputation-score: uint,
    expertise-areas: (string-ascii 100),
    last-updated: uint
})

;; Proposal structure
(define-map proposals uint {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 20),
    committee-id: uint,
    votes-for: uint,
    votes-against: uint,
    start-block: uint,
    end-block: uint,
    executed: bool,
    quorum-required: uint
})

;; Voter tracking
(define-map proposal-voters {proposal-id: uint, voter: principal} {
    vote-weight: uint,
    vote-for: bool
})

;; Committee structure
(define-map committees uint {
    name: (string-ascii 50),
    committee-type: (string-ascii 20),
    member-count: uint,
    min-reputation: uint,
    active: bool
})

;; Committee membership
(define-map committee-members {committee-id: uint, member: principal} {
    reputation-score: uint,
    joined-at: uint,
    contributions: uint
})

;; User profiles
(define-map user-profiles principal {
    total-proposals: uint,
    successful-proposals: uint,
    total-votes: uint,
    reputation-nft-id: uint,
    delegated-to: (optional principal)
})

;; Token Functions

(define-read-only (get-balance (account principal))
    (default-to u0 (map-get? token-balances account))
)

(define-read-only (get-total-supply)
    total-supply
)

(define-read-only (get-token-info)
    {
        name: token-name,
        symbol: token-symbol,
        decimals: token-decimals,
        total-supply: total-supply
    }
)

(define-public (transfer (amount uint) (sender principal) (recipient principal))
    (let ((sender-balance (get-balance sender)))
        (asserts! (is-eq tx-sender sender) err-unauthorized)
        (asserts! (>= sender-balance amount) err-insufficient-balance)
        (map-set token-balances sender (- sender-balance amount))
        (map-set token-balances recipient (+ (get-balance recipient) amount))
        (ok true)
    )
)


;; Delegation Functions

(define-public (delegate-votes (to principal))
    (let ((profile (get-user-profile tx-sender)))
        (map-set user-profiles tx-sender 
            (merge profile {delegated-to: (some to)}))
        (map-set token-delegations tx-sender to)
        (ok true)
    )
)

(define-public (undelegate-votes)
    (let ((profile (get-user-profile tx-sender)))
        (map-set user-profiles tx-sender 
            (merge profile {delegated-to: none}))
        (map-delete token-delegations tx-sender)
        (ok true)
    )
)

(define-read-only (get-delegate (account principal))
    (map-get? token-delegations account)
)

;; Reputation NFT Functions

(define-public (mint-reputation-nft (expertise (string-ascii 100)))
    (let ((nft-id (+ (var-get reputation-nft-nonce) u1)))
        (var-set reputation-nft-nonce nft-id)
        (map-set reputation-nfts nft-id {
            owner: tx-sender,
            reputation-score: u100,
            expertise-areas: expertise,
            last-updated: block-height
        })
        (let ((profile (get-user-profile tx-sender)))
            (map-set user-profiles tx-sender 
                (merge profile {reputation-nft-id: nft-id}))
        )
        (ok nft-id)
    )
)

(define-public (update-reputation (nft-id uint) (new-score uint))
    (let ((nft (unwrap! (map-get? reputation-nfts nft-id) err-not-found)))
        (asserts! (is-eq (get owner nft) tx-sender) err-unauthorized)
        (map-set reputation-nfts nft-id 
            (merge nft {
                reputation-score: new-score,
                last-updated: block-height
            })
        )
        (ok true)
    )
)

(define-read-only (get-reputation-nft (nft-id uint))
    (map-get? reputation-nfts nft-id)
)

;; Committee Functions

(define-public (create-committee (name (string-ascii 50)) (committee-type (string-ascii 20)) (min-reputation uint))
    (let ((committee-id (+ (var-get committee-nonce) u1)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set committee-nonce committee-id)
        (map-set committees committee-id {
            name: name,
            committee-type: committee-type,
            member-count: u0,
            min-reputation: min-reputation,
            active: true
        })
        (ok committee-id)
    )
)

(define-public (join-committee (committee-id uint))
    (let (
        (committee (unwrap! (map-get? committees committee-id) err-not-found))
        (profile (get-user-profile tx-sender))
        (nft (unwrap! (map-get? reputation-nfts (get reputation-nft-id profile)) err-not-found))
    )
        (asserts! (get active committee) err-invalid-committee)
        (asserts! (< (get member-count committee) max-committee-size) err-committee-full)
        (asserts! (>= (get reputation-score nft) (get min-reputation committee)) err-unauthorized)
        
        (map-set committee-members {committee-id: committee-id, member: tx-sender} {
            reputation-score: (get reputation-score nft),
            joined-at: block-height,
            contributions: u0
        })
        
        (map-set committees committee-id 
            (merge committee {member-count: (+ (get member-count committee) u1)}))
        (ok true)
    )
)

(define-read-only (get-committee (committee-id uint))
    (map-get? committees committee-id)
)

(define-read-only (is-committee-member (committee-id uint) (member principal))
    (is-some (map-get? committee-members {committee-id: committee-id, member: member}))
)

;; Proposal Functions

(define-public (create-proposal 
    (title (string-ascii 100)) 
    (description (string-ascii 500))
    (proposal-type (string-ascii 20))
    (committee-id uint)
)
    (let (
        (proposal-id (+ (var-get proposal-nonce) u1))
        (proposer-balance (get-balance tx-sender))
        (profile (get-user-profile tx-sender))
    )
        (asserts! (>= proposer-balance min-proposal-stake) err-insufficient-stake)
        
        (var-set proposal-nonce proposal-id)
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            committee-id: committee-id,
            votes-for: u0,
            votes-against: u0,
            start-block: block-height,
            end-block: (+ block-height proposal-voting-period),
            executed: false,
            quorum-required: (calculate-quorum proposal-type)
        })
        
        (map-set user-profiles tx-sender 
            (merge profile {total-proposals: (+ (get total-proposals profile) u1)}))
        
        (ok proposal-id)
    )
)

(define-public (vote (proposal-id uint) (vote-for bool))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        (voter-balance (get-balance tx-sender))
        (vote-weight (calculate-vote-weight tx-sender))
        (profile (get-user-profile tx-sender))
    )
        (asserts! (< block-height (get end-block proposal)) err-proposal-not-active)
        (asserts! (is-none (map-get? proposal-voters {proposal-id: proposal-id, voter: tx-sender})) err-already-voted)
        
        (map-set proposal-voters {proposal-id: proposal-id, voter: tx-sender} {
            vote-weight: vote-weight,
            vote-for: vote-for
        })
        
        (if vote-for
            (map-set proposals proposal-id 
                (merge proposal {votes-for: (+ (get votes-for proposal) vote-weight)}))
            (map-set proposals proposal-id 
                (merge proposal {votes-against: (+ (get votes-against proposal) vote-weight)}))
        )
        
        (map-set user-profiles tx-sender 
            (merge profile {total-votes: (+ (get total-votes profile) u1)}))
        
        (ok true)
    )
)

(define-public (execute-proposal (proposal-id uint))
    (let ((proposal (unwrap! (map-get? proposals proposal-id) err-not-found)))
        (asserts! (>= block-height (get end-block proposal)) err-proposal-not-active)
        (asserts! (not (get executed proposal)) err-proposal-not-active)
        
        (let (
            (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
            (quorum-met (>= total-votes (get quorum-required proposal)))
            (passed (> (get votes-for proposal) (get votes-against proposal)))
        )
            (if (and quorum-met passed)
                (begin
                    (map-set proposals proposal-id (merge proposal {executed: true}))
                    (let ((proposer-profile (get-user-profile (get proposer proposal))))
                        (map-set user-profiles (get proposer proposal)
                            (merge proposer-profile {
                                successful-proposals: (+ (get successful-proposals proposer-profile) u1)
                            }))
                    )
                    (ok true)
                )
                (begin
                    (map-set proposals proposal-id (merge proposal {executed: false}))
                    (ok false)
                )
            )
        )
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
    (is-some (map-get? proposal-voters {proposal-id: proposal-id, voter: voter}))
)

;; Helper Functions

(define-private (calculate-quorum (proposal-type (string-ascii 20)))
    ;; Different quorum requirements based on proposal type
    (if (is-eq proposal-type "constitutional")
        (* total-supply u50)  ;; 50% for constitutional changes
        (if (is-eq proposal-type "strategic")
            (* total-supply u30) ;; 30% for strategic decisions
            (* total-supply base-quorum-percentage) ;; 20% for operational
        )
    )
)

(define-private (calculate-vote-weight (voter principal))
    (let (
        (base-balance (get-balance voter))
        (profile (get-user-profile voter))
        (nft-id (get reputation-nft-id profile))
        (nft (map-get? reputation-nfts nft-id))
    )
        (if (is-some nft)
            (let ((reputation (get reputation-score (unwrap-panic nft))))
                ;; Weight = balance * (1 + reputation/1000)
                (+ base-balance (/ (* base-balance reputation) u1000))
            )
            base-balance
        )
    )
)

(define-private (get-user-profile (user principal))
    (default-to 
        {
            total-proposals: u0,
            successful-proposals: u0,
            total-votes: u0,
            reputation-nft-id: u0,
            delegated-to: none
        }
        (map-get? user-profiles user)
    )
)

(define-read-only (get-user-stats (user principal))
    (get-user-profile user)
)

;; Initialize contract
(begin
    (map-set token-balances contract-owner total-supply)
)
