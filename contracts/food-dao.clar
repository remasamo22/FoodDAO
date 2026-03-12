;; title: FoodDAO - Tokenized Co-Op Restaurant Platform
;; version: 1.0.0
;; summary: A decentralized platform enabling tokenized co-operative restaurants
;; description: Customer-investor model where diners can purchase tokens for ownership stakes,
;;              receive revenue shares, and participate in restaurant governance decisions

;; Token definition - FOOD tokens representing ownership stakes
(define-fungible-token food-token)

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u103))
(define-constant ERR_VOTING_ENDED (err u104))
(define-constant ERR_ALREADY_VOTED (err u105))
(define-constant ERR_INVALID_PROPOSAL (err u106))
(define-constant ERR_INSUFFICIENT_TOKENS (err u107))
(define-constant ERR_INVESTMENT_TOO_LOW (err u108))
(define-constant ERR_DISTRIBUTION_FAILED (err u109))

(define-constant MIN_INVESTMENT u1000000) ;; 1 STX minimum investment
(define-constant TOKENS_PER_STX u100) ;; 100 FOOD tokens per 1 STX
(define-constant VOTING_PERIOD u144) ;; ~24 hours in blocks
(define-constant MIN_PROPOSAL_TOKENS u500) ;; Minimum tokens to create proposal

;; Data variables
(define-data-var total-supply uint u0)
(define-data-var restaurant-name (string-ascii 100) "")
(define-data-var restaurant-description (string-ascii 500) "")
(define-data-var total-revenue uint u0)
(define-data-var total-expenses uint u0)
(define-data-var last-distribution-block uint u0)
(define-data-var proposal-counter uint u0)
(define-data-var emergency-pause bool false)

;; Data maps
(define-map token-balances principal uint)
(define-map investment-history principal {total-invested: uint, first-investment-block: uint, last-investment-block: uint})
(define-map customer-profiles principal {status: (string-ascii 20), tier: uint, rewards-earned: uint})
(define-map proposals uint {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 20),
    target-amount: uint,
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    expires-at: uint,
    executed: bool,
    required-tokens: uint
})
(define-map proposal-votes {proposal-id: uint, voter: principal} {vote: bool, tokens-voted: uint})
(define-map revenue-distributions uint {block-height: uint, total-amount: uint, per-token-amount: uint})
(define-map distribution-claims {distribution-id: uint, holder: principal} bool)
(define-map governance-permissions principal {can-create-proposals: bool, can-execute: bool, admin-level: uint})

;; Public functions

;; Initialize restaurant with basic information
(define-public (initialize-restaurant (name (string-ascii 100)) (description (string-ascii 500)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set restaurant-name name)
        (var-set restaurant-description description)
        ;; Grant admin permissions to contract owner
        (map-set governance-permissions tx-sender {can-create-proposals: true, can-execute: true, admin-level: u3})
        (ok true)
    )
)

;; Customer investment function - purchase FOOD tokens
(define-public (invest (stx-amount uint))
    (let (
        (token-amount (* stx-amount TOKENS_PER_STX))
        (current-balance (default-to u0 (map-get? token-balances tx-sender)))
        (current-investment (default-to {total-invested: u0, first-investment-block: u0, last-investment-block: u0} 
                           (map-get? investment-history tx-sender)))
        (current-supply (var-get total-supply))
    )
        (asserts! (>= stx-amount MIN_INVESTMENT) ERR_INVESTMENT_TOO_LOW)
        (asserts! (not (var-get emergency-pause)) ERR_UNAUTHORIZED)
        
        ;; Transfer STX from investor to contract
        (try! (stx-transfer? stx-amount tx-sender (as-contract tx-sender)))
        
        ;; Mint FOOD tokens
        (try! (ft-mint? food-token token-amount tx-sender))
        
        ;; Update balances and records
        (map-set token-balances tx-sender (+ current-balance token-amount))
        (var-set total-supply (+ current-supply token-amount))
        
        ;; Update investment history
        (map-set investment-history tx-sender {
            total-invested: (+ (get total-invested current-investment) stx-amount),
            first-investment-block: (if (is-eq (get first-investment-block current-investment) u0) 
                                  stacks-block-height 
                                  (get first-investment-block current-investment)),
            last-investment-block: stacks-block-height
        })
        
        ;; Update customer profile and determine tier
        (let ((new-total (+ (get total-invested current-investment) stx-amount)))
            (map-set customer-profiles tx-sender {
                status: "active",
                tier: (if (>= new-total u10000000) u3 (if (>= new-total u5000000) u2 u1)),
                rewards-earned: u0
            })
        )
        
        ;; Grant proposal creation rights to significant investors
        (if (>= token-amount MIN_PROPOSAL_TOKENS)
            (map-set governance-permissions tx-sender 
                   {can-create-proposals: true, can-execute: false, admin-level: u1})
            true
        )
        
        (ok {tokens-received: token-amount, new-balance: (+ current-balance token-amount)})
    )
)

;; Create governance proposal
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) 
                              (proposal-type (string-ascii 20)) (target-amount uint))
    (let (
        (caller-balance (default-to u0 (map-get? token-balances tx-sender)))
        (proposal-id (+ (var-get proposal-counter) u1))
        (permissions (default-to {can-create-proposals: false, can-execute: false, admin-level: u0} 
                                (map-get? governance-permissions tx-sender)))
    )
        (asserts! (get can-create-proposals permissions) ERR_UNAUTHORIZED)
        (asserts! (>= caller-balance MIN_PROPOSAL_TOKENS) ERR_INSUFFICIENT_TOKENS)
        (asserts! (not (var-get emergency-pause)) ERR_UNAUTHORIZED)
        
        ;; Create proposal
        (map-set proposals proposal-id {
            creator: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            target-amount: target-amount,
            votes-for: u0,
            votes-against: u0,
            created-at: stacks-block-height,
            expires-at: (+ stacks-block-height VOTING_PERIOD),
            executed: false,
            required-tokens: (/ (var-get total-supply) u2) ;; Simple majority
        })
        
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

;; Vote on proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (caller-balance (default-to u0 (map-get? token-balances tx-sender)))
        (vote-key {proposal-id: proposal-id, voter: tx-sender})
        (existing-vote (map-get? proposal-votes vote-key))
    )
        (asserts! (> caller-balance u0) ERR_INSUFFICIENT_TOKENS)
        (asserts! (<= stacks-block-height (get expires-at proposal)) ERR_VOTING_ENDED)
        (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
        
        ;; Record vote
        (map-set proposal-votes vote-key {vote: vote-for, tokens-voted: caller-balance})
        
        ;; Update proposal vote counts
        (if vote-for
            (map-set proposals proposal-id 
                   (merge proposal {votes-for: (+ (get votes-for proposal) caller-balance)}))
            (map-set proposals proposal-id 
                   (merge proposal {votes-against: (+ (get votes-against proposal) caller-balance)}))
        )
        
        (ok true)
    )
)

;; Execute passed proposal (admin only)
(define-public (execute-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (permissions (default-to {can-create-proposals: false, can-execute: false, admin-level: u0} 
                                (map-get? governance-permissions tx-sender)))
    )
        (asserts! (or (get can-execute permissions) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
        (asserts! (> stacks-block-height (get expires-at proposal)) ERR_VOTING_ENDED)
        (asserts! (not (get executed proposal)) ERR_INVALID_PROPOSAL)
        (asserts! (>= (get votes-for proposal) (get required-tokens proposal)) ERR_INVALID_PROPOSAL)
        
        ;; Mark proposal as executed
        (map-set proposals proposal-id (merge proposal {executed: true}))
        
        ;; Execute based on proposal type
        (if (is-eq (get proposal-type proposal) "menu-change")
            (ok "Menu change approved")
            (if (is-eq (get proposal-type proposal) "budget-allocation")
                (ok "Budget allocation approved")
                (ok "Proposal executed")
            )
        )
    )
)

;; Record restaurant revenue (admin only)
(define-public (record-revenue (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set total-revenue (+ (var-get total-revenue) amount))
        (ok true)
    )
)

;; Record restaurant expenses (admin only)
(define-public (record-expenses (amount uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set total-expenses (+ (var-get total-expenses) amount))
        (ok true)
    )
)

;; Distribute profits to token holders
(define-public (distribute-profits (distribution-amount uint))
    (let (
        (current-supply (var-get total-supply))
        (per-token-amount (/ distribution-amount current-supply))
        (distribution-id (+ (var-get last-distribution-block) u1))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (> current-supply u0) ERR_INVALID_AMOUNT)
        (asserts! (> distribution-amount u0) ERR_INVALID_AMOUNT)
        
        ;; Record distribution
        (map-set revenue-distributions distribution-id {
            block-height: stacks-block-height,
            total-amount: distribution-amount,
            per-token-amount: per-token-amount
        })
        
        (var-set last-distribution-block distribution-id)
        (ok {distribution-id: distribution-id, per-token-amount: per-token-amount})
    )
)

;; Claim profit distribution
(define-public (claim-distribution (distribution-id uint))
    (let (
        (distribution (unwrap! (map-get? revenue-distributions distribution-id) ERR_PROPOSAL_NOT_FOUND))
        (caller-balance (default-to u0 (map-get? token-balances tx-sender)))
        (claim-key {distribution-id: distribution-id, holder: tx-sender})
        (already-claimed (default-to false (map-get? distribution-claims claim-key)))
        (claim-amount (* caller-balance (get per-token-amount distribution)))
    )
        (asserts! (> caller-balance u0) ERR_INSUFFICIENT_TOKENS)
        (asserts! (not already-claimed) ERR_UNAUTHORIZED)
        
        ;; Transfer STX to claimant
        (try! (as-contract (stx-transfer? claim-amount tx-sender tx-sender)))
        
        ;; Mark as claimed
        (map-set distribution-claims claim-key true)
        
        (ok claim-amount)
    )
)

;; Transfer tokens between users
(define-public (transfer-tokens (amount uint) (recipient principal))
    (let (
        (caller-balance (default-to u0 (map-get? token-balances tx-sender)))
        (recipient-balance (default-to u0 (map-get? token-balances recipient)))
    )
        (asserts! (>= caller-balance amount) ERR_INSUFFICIENT_BALANCE)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        ;; Transfer tokens
        (try! (ft-transfer? food-token amount tx-sender recipient))
        
        ;; Update balances
        (map-set token-balances tx-sender (- caller-balance amount))
        (map-set token-balances recipient (+ recipient-balance amount))
        
        (ok true)
    )
)

;; Emergency pause (admin only)
(define-public (toggle-emergency-pause)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set emergency-pause (not (var-get emergency-pause)))
        (ok (var-get emergency-pause))
    )
)

;; Read only functions

;; Get token balance for a principal
(define-read-only (get-balance (holder principal))
    (default-to u0 (map-get? token-balances holder))
)

;; Get total token supply
(define-read-only (get-total-supply)
    (var-get total-supply)
)

;; Get restaurant information
(define-read-only (get-restaurant-info)
    {
        name: (var-get restaurant-name),
        description: (var-get restaurant-description),
        total-revenue: (var-get total-revenue),
        total-expenses: (var-get total-expenses),
        net-profit: (- (var-get total-revenue) (var-get total-expenses)),
        total-supply: (var-get total-supply),
        emergency-paused: (var-get emergency-pause)
    }
)

;; Get investment history for a customer
(define-read-only (get-investment-history (customer principal))
    (map-get? investment-history customer)
)

;; Get customer profile
(define-read-only (get-customer-profile (customer principal))
    (map-get? customer-profiles customer)
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get governance permissions
(define-read-only (get-permissions (user principal))
    (map-get? governance-permissions user)
)

;; Get vote details
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes {proposal-id: proposal-id, voter: voter})
)

;; Get distribution details
(define-read-only (get-distribution (distribution-id uint))
    (map-get? revenue-distributions distribution-id)
)

;; Check if distribution has been claimed
(define-read-only (has-claimed-distribution (distribution-id uint) (holder principal))
    (default-to false (map-get? distribution-claims {distribution-id: distribution-id, holder: holder}))
)

;; Get current proposal counter
(define-read-only (get-proposal-counter)
    (var-get proposal-counter)
)

;; Calculate potential earnings for a token holder
(define-read-only (calculate-earnings (holder principal) (profit-amount uint))
    (let (
        (holder-balance (get-balance holder))
        (current-total-supply (var-get total-supply))
    )
        (if (> current-total-supply u0)
            (/ (* holder-balance profit-amount) current-total-supply)
            u0
        )
    )
)

;; Private functions

;; Internal function to update customer tier based on investment
(define-private (update-customer-tier (customer principal) (new-investment uint))
    (let (
        (current-profile (default-to {status: "new", tier: u0, rewards-earned: u0} 
                                    (map-get? customer-profiles customer)))
        (current-investment (default-to {total-invested: u0, first-investment-block: u0, last-investment-block: u0}
                                      (map-get? investment-history customer)))
        (total-invested (+ (get total-invested current-investment) new-investment))
    )
        (map-set customer-profiles customer {
            status: "active",
            tier: (if (>= total-invested u50000000) u5 
                    (if (>= total-invested u25000000) u4
                      (if (>= total-invested u10000000) u3
                        (if (>= total-invested u5000000) u2 u1)))),
            rewards-earned: (get rewards-earned current-profile)
        })
    )
)

