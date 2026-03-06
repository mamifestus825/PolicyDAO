;; PolicyDAO - Blockchain Policy Feedback Platform
;; A decentralized platform for tokenized citizen participation in policy feedback and governance

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-TOKENS (err u103))
(define-constant ERR-UNAUTHORIZED (err u104))
(define-constant ERR-INVALID-PROPOSAL (err u105))
(define-constant ERR-VOTING-CLOSED (err u106))
(define-constant ERR-ALREADY-VOTED (err u107))
(define-constant ERR-INVALID-PHASE (err u108))
(define-constant ERR-PAUSED (err u109))

;; Token constants
(define-constant TOKEN-NAME "PolicyDAO Token")
(define-constant TOKEN-SYMBOL "POLICY")
(define-constant TOKEN-DECIMALS u6)
(define-constant TOKEN-URI u"https://policydao.org/token-metadata")
(define-constant INITIAL-SUPPLY u1000000000000) ;; 1M tokens with 6 decimals

;; Proposal constants
(define-constant PROPOSAL-DURATION u1440) ;; blocks (~10 days)
(define-constant MIN-PROPOSAL-TOKENS u1000000) ;; 1 token minimum to create proposal
(define-constant PARTICIPATION-REWARD u100000) ;; 0.1 token reward
(define-constant FEEDBACK-REWARD u50000) ;; 0.05 token reward
(define-constant VOTE-REWARD u25000) ;; 0.025 token reward

;; Participant roles
(define-constant ROLE-CITIZEN u1)
(define-constant ROLE-GOVERNMENT u2)
(define-constant ROLE-MODERATOR u3)
(define-constant ROLE-ADMIN u4)

;; Proposal status
(define-constant STATUS-DRAFT u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-VOTING u3)
(define-constant STATUS-PASSED u4)
(define-constant STATUS-REJECTED u5)
(define-constant STATUS-EXECUTED u6)

;; Data Variables
(define-data-var contract-paused bool false)
(define-data-var proposal-counter uint u0)
(define-data-var total-supply uint INITIAL-SUPPLY)
(define-data-var token-uri (optional (string-utf8 256)) (some TOKEN-URI))

;; Data Maps

;; Token balances and metadata
(define-map token-balances principal uint)
(define-map token-allowances {spender: principal, owner: principal} uint)

;; Participant management
(define-map participants principal {
    role: uint,
    reputation-score: uint,
    total-tokens-earned: uint,
    proposals-created: uint,
    votes-cast: uint,
    feedback-given: uint,
    joined-at: uint
})

;; Policy proposals
(define-map proposals uint {
    id: uint,
    title: (string-utf8 256),
    description: (string-utf8 1024),
    creator: principal,
    created-at: uint,
    voting-start: uint,
    voting-end: uint,
    status: uint,
    category: (string-utf8 64),
    total-votes: uint,
    votes-for: uint,
    votes-against: uint,
    is-official: bool
})

;; Proposal votes
(define-map proposal-votes {proposal-id: uint, voter: principal} {
    vote: bool, ;; true = for, false = against
    tokens-used: uint,
    timestamp: uint
})

;; Feedback system
(define-map proposal-feedback {proposal-id: uint, participant: principal} {
    feedback: (string-utf8 512),
    rating: uint, ;; 1-5 scale
    timestamp: uint,
    helpful-votes: uint
})

;; Reputation tracking
(define-map reputation-history principal (list 50 {action: (string-utf8 32), points: uint, timestamp: uint}))

;; Administrative controls
(define-map moderators principal bool)
(define-map admins principal bool)

;; Private Functions

;; Token management helpers
(define-private (get-balance-uint (account principal))
    (default-to u0 (map-get? token-balances account))
)

(define-private (set-balance (account principal) (amount uint))
    (map-set token-balances account amount)
)

;; Mint tokens to account
(define-private (mint-tokens (recipient principal) (amount uint))
    (let ((current-balance (get-balance-uint recipient)))
        (begin
            (set-balance recipient (+ current-balance amount))
            (var-set total-supply (+ (var-get total-supply) amount))
            (ok amount)
        )
    )
)

;; Burn tokens from account
(define-private (burn-tokens (account principal) (amount uint))
    (let ((current-balance (get-balance-uint account)))
        (if (>= current-balance amount)
            (begin
                (set-balance account (- current-balance amount))
                (var-set total-supply (- (var-get total-supply) amount))
                (ok amount)
            )
            ERR-INSUFFICIENT-TOKENS
        )
    )
)

;; Check if contract is paused
(define-private (is-paused)
    (var-get contract-paused)
)

;; Validate participant role
(define-private (has-role (participant principal) (required-role uint))
    (match (map-get? participants participant)
        participant-data (>= (get role participant-data) required-role)
        false
    )
)

;; Award participation tokens
(define-private (award-tokens (participant principal) (amount uint) (action (string-utf8 32)))
    (begin
        (unwrap-panic (mint-tokens participant amount))
        (match (map-get? participants participant)
            participant-data
                (map-set participants participant
                    (merge participant-data {
                        total-tokens-earned: (+ (get total-tokens-earned participant-data) amount),
                        reputation-score: (+ (get reputation-score participant-data) (/ amount u10000))
                    })
                )
            false ;; participant not found, skip update
        )
        (ok amount)
    )
)

;; Validate proposal data
(define-private (is-valid-proposal (title (string-utf8 256)) (description (string-utf8 1024)))
    (and 
        (> (len title) u0)
        (> (len description) u10)
        (<= (len title) u256)
        (<= (len description) u1024)
    )
)

;; Calculate voting power based on tokens and reputation
(define-private (calculate-voting-power (participant principal) (tokens-to-use uint))
    (match (map-get? participants participant)
        participant-data
            (let ((reputation-multiplier (+ u100 (/ (get reputation-score participant-data) u10))))
                (/ (* tokens-to-use reputation-multiplier) u100)
            )
        u0
    )
)

;; Public Functions

;; Token Standard Functions (SIP-010)

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (is-eq tx-sender sender) ERR-UNAUTHORIZED)
        (let ((sender-balance (get-balance-uint sender)))
            (if (>= sender-balance amount)
                (begin
                    (set-balance sender (- sender-balance amount))
                    (set-balance recipient (+ (get-balance-uint recipient) amount))
                    (print {action: "transfer", sender: sender, recipient: recipient, amount: amount, memo: memo})
                    (ok true)
                )
                ERR-INSUFFICIENT-TOKENS
            )
        )
    )
)

(define-read-only (get-name)
    (ok TOKEN-NAME)
)

(define-read-only (get-symbol)
    (ok TOKEN-SYMBOL)
)

(define-read-only (get-decimals)
    (ok TOKEN-DECIMALS)
)

(define-read-only (get-balance (account principal))
    (ok (get-balance-uint account))
)

(define-read-only (get-total-supply)
    (ok (var-get total-supply))
)

(define-read-only (get-token-uri)
    (ok (var-get token-uri))
)

;; Participant Management Functions

(define-public (register-participant (role uint))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (is-none (map-get? participants tx-sender)) ERR-ALREADY-EXISTS)
        (asserts! (and (>= role ROLE-CITIZEN) (<= role ROLE-GOVERNMENT)) ERR-UNAUTHORIZED)
        
        (map-set participants tx-sender {
            role: role,
            reputation-score: u0,
            total-tokens-earned: u0,
            proposals-created: u0,
            votes-cast: u0,
            feedback-given: u0,
            joined-at: stacks-block-height
        })
        
        ;; Award initial tokens for registration
        (unwrap-panic (mint-tokens tx-sender (* PARTICIPATION-REWARD u10)))
        (ok true)
    )
)

(define-read-only (get-participant (participant principal))
    (map-get? participants participant)
)

;; Proposal Management Functions

(define-public (create-proposal (title (string-utf8 256)) (description (string-utf8 1024)) (category (string-utf8 64)) (is-official bool))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (is-valid-proposal title description) ERR-INVALID-PROPOSAL)
        (asserts! (>= (get-balance-uint tx-sender) MIN-PROPOSAL-TOKENS) ERR-INSUFFICIENT-TOKENS)
        (asserts! (is-some (map-get? participants tx-sender)) ERR-UNAUTHORIZED)
        
        ;; Check if official proposal requires government role
        (if is-official
            (asserts! (has-role tx-sender ROLE-GOVERNMENT) ERR-UNAUTHORIZED)
            true
        )
        
        (let ((proposal-id (+ (var-get proposal-counter) u1))
              (current-height stacks-block-height))
            
            (map-set proposals proposal-id {
                id: proposal-id,
                title: title,
                description: description,
                creator: tx-sender,
                created-at: current-height,
                voting-start: (+ current-height u720), ;; ~5 days for discussion
                voting-end: (+ current-height PROPOSAL-DURATION),
                status: STATUS-ACTIVE,
                category: category,
                total-votes: u0,
                votes-for: u0,
                votes-against: u0,
                is-official: is-official
            })
            
            (var-set proposal-counter proposal-id)
            
            ;; Update participant stats
            (match (map-get? participants tx-sender)
                participant-data
                    (map-set participants tx-sender
                        (merge participant-data {
                            proposals-created: (+ (get proposals-created participant-data) u1)
                        })
                    )
                false
            )
            
            ;; Award tokens for creating proposal
            (unwrap-panic (award-tokens tx-sender PARTICIPATION-REWARD u"proposal-created"))
            
            (print {action: "proposal-created", proposal-id: proposal-id, creator: tx-sender})
            (ok proposal-id)
        )
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Voting Functions

(define-public (cast-vote (proposal-id uint) (vote bool) (tokens-to-use uint))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (is-some (map-get? participants tx-sender)) ERR-UNAUTHORIZED)
        (asserts! (>= (get-balance-uint tx-sender) tokens-to-use) ERR-INSUFFICIENT-TOKENS)
        (asserts! (> tokens-to-use u0) ERR-INSUFFICIENT-TOKENS)
        
        ;; Check if already voted
        (asserts! (is-none (map-get? proposal-votes {proposal-id: proposal-id, voter: tx-sender})) ERR-ALREADY-VOTED)
        
        (match (map-get? proposals proposal-id)
            proposal-data
                (begin
                    ;; Check if voting is open
                    (asserts! (>= stacks-block-height (get voting-start proposal-data)) ERR-VOTING-CLOSED)
                    (asserts! (< stacks-block-height (get voting-end proposal-data)) ERR-VOTING-CLOSED)
                    (asserts! (is-eq (get status proposal-data) STATUS-ACTIVE) ERR-INVALID-PHASE)
                    
                    (let ((voting-power (calculate-voting-power tx-sender tokens-to-use))
                          (updated-total (+ (get total-votes proposal-data) voting-power))
                          (updated-for (if vote (+ (get votes-for proposal-data) voting-power) (get votes-for proposal-data)))
                          (updated-against (if vote (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-power))))
                        
                        ;; Record the vote
                        (map-set proposal-votes {proposal-id: proposal-id, voter: tx-sender} {
                            vote: vote,
                            tokens-used: tokens-to-use,
                            timestamp: stacks-block-height
                        })
                        
                        ;; Update proposal vote counts
                        (map-set proposals proposal-id
                            (merge proposal-data {
                                total-votes: updated-total,
                                votes-for: updated-for,
                                votes-against: updated-against
                            })
                        )
                        
                        ;; Update participant stats
                        (match (map-get? participants tx-sender)
                            participant-data
                                (map-set participants tx-sender
                                    (merge participant-data {
                                        votes-cast: (+ (get votes-cast participant-data) u1)
                                    })
                                )
                            false
                        )
                        
                        ;; Award tokens for voting
                        (unwrap-panic (award-tokens tx-sender VOTE-REWARD u"vote-cast"))
                        
                        (print {action: "vote-cast", proposal-id: proposal-id, voter: tx-sender, vote: vote, power: voting-power})
                        (ok voting-power)
                    )
                )
            ERR-NOT-FOUND
        )
    )
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})
)

;; Feedback Functions

(define-public (submit-feedback (proposal-id uint) (feedback (string-utf8 512)) (rating uint))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (is-some (map-get? participants tx-sender)) ERR-UNAUTHORIZED)
        (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-PROPOSAL)
        (asserts! (> (len feedback) u10) ERR-INVALID-PROPOSAL)
        (asserts! (is-some (map-get? proposals proposal-id)) ERR-NOT-FOUND)
        
        ;; Check if feedback already exists
        (asserts! (is-none (map-get? proposal-feedback {proposal-id: proposal-id, participant: tx-sender})) ERR-ALREADY-EXISTS)
        
        (map-set proposal-feedback {proposal-id: proposal-id, participant: tx-sender} {
            feedback: feedback,
            rating: rating,
            timestamp: stacks-block-height,
            helpful-votes: u0
        })
        
        ;; Update participant stats
        (match (map-get? participants tx-sender)
            participant-data
                (map-set participants tx-sender
                    (merge participant-data {
                        feedback-given: (+ (get feedback-given participant-data) u1)
                    })
                )
            false
        )
        
        ;; Award tokens for feedback
        (unwrap-panic (award-tokens tx-sender FEEDBACK-REWARD u"feedback-submitted"))
        
        (print {action: "feedback-submitted", proposal-id: proposal-id, participant: tx-sender, rating: rating})
        (ok true)
    )
)

(define-read-only (get-feedback (proposal-id uint) (participant principal))
    (map-get? proposal-feedback {proposal-id: proposal-id, participant: participant})
)

;; Administrative Functions

(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (var-set contract-paused true)
        (print {action: "contract-paused", admin: tx-sender})
        (ok true)
    )
)

(define-public (unpause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (var-set contract-paused false)
        (print {action: "contract-unpaused", admin: tx-sender})
        (ok true)
    )
)

(define-public (finalize-proposal (proposal-id uint))
    (begin
        (asserts! (not (is-paused)) ERR-PAUSED)
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (has-role tx-sender ROLE-MODERATOR)) ERR-UNAUTHORIZED)
        
        (match (map-get? proposals proposal-id)
            proposal-data
                (begin
                    ;; Check if voting period is over
                    (asserts! (>= stacks-block-height (get voting-end proposal-data)) ERR-VOTING-CLOSED)
                    (asserts! (is-eq (get status proposal-data) STATUS-ACTIVE) ERR-INVALID-PHASE)
                    
                    (let ((total-votes (get total-votes proposal-data))
                          (votes-for (get votes-for proposal-data))
                          (votes-against (get votes-against proposal-data))
                          (new-status (if (> votes-for votes-against) STATUS-PASSED STATUS-REJECTED)))
                        
                        (map-set proposals proposal-id
                            (merge proposal-data {
                                status: new-status
                            })
                        )
                        
                        (print {action: "proposal-finalized", proposal-id: proposal-id, status: new-status})
                        (ok new-status)
                    )
                )
            ERR-NOT-FOUND
        )
    )
)

;; Read-only helper functions

(define-read-only (get-proposal-count)
    (var-get proposal-counter)
)

(define-read-only (is-contract-paused)
    (var-get contract-paused)
)

(define-read-only (get-contract-info)
    {
        name: TOKEN-NAME,
        symbol: TOKEN-SYMBOL,
        decimals: TOKEN-DECIMALS,
        total-supply: (var-get total-supply),
        proposal-count: (var-get proposal-counter),
        paused: (var-get contract-paused),
        owner: CONTRACT-OWNER
    }
)

;; Initialize contract
(begin
    ;; Mint initial supply to contract owner
    (unwrap-panic (mint-tokens CONTRACT-OWNER INITIAL-SUPPLY))
    
    ;; Register contract owner as admin
    (map-set participants CONTRACT-OWNER {
        role: ROLE-ADMIN,
        reputation-score: u1000,
        total-tokens-earned: u0,
        proposals-created: u0,
        votes-cast: u0,
        feedback-given: u0,
        joined-at: stacks-block-height
    })
    
    (print {action: "contract-initialized", owner: CONTRACT-OWNER})
)

