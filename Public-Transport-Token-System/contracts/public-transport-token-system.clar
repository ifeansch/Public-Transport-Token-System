;; Public Transport Token System - City-wide transportation payments with usage-based governance
;; A comprehensive smart contract for managing public transportation payments and governance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_OWNER_ONLY (err u100))
(define-constant ERR_NOT_TOKEN_OWNER (err u101))
(define-constant ERR_INSUFFICIENT_BALANCE (err u102))
(define-constant ERR_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_INSUFFICIENT_GOVERNANCE_TOKENS (err u105))
(define-constant ERR_INVALID_AMOUNT (err u106))
(define-constant ERR_ROUTE_NOT_ACTIVE (err u107))
(define-constant ERR_PROPOSAL_NOT_ACTIVE (err u108))
(define-constant ERR_ALREADY_VOTED (err u109))
(define-constant ERR_UNAUTHORIZED_OPERATOR (err u110))

;; Token name and symbol
(define-fungible-token transit-token)
(define-data-var token-name (string-ascii 32) "Public Transit Token")
(define-data-var token-symbol (string-ascii 10) "PTT")
(define-data-var token-decimals uint u6)

;; Contract state variables
(define-data-var total-supply uint u0)
(define-data-var governance-threshold uint u1000) ;; Minimum tokens needed for governance participation
(define-data-var base-fare uint u50) ;; Base fare in tokens (0.000050 PTT)

;; Data maps
(define-map balances principal uint)
(define-map allowances {owner: principal, spender: principal} uint)
(define-map user-stats principal {total-rides: uint, total-spent: uint, governance-power: uint})
(define-map transport-operators principal {name: (string-ascii 64), active: bool, total-revenue: uint})
(define-map routes uint {operator: principal, name: (string-ascii 64), fare: uint, active: bool, total-rides: uint})
(define-map governance-proposals uint {
    proposer: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    proposal-type: (string-ascii 32),
    target-value: uint,
    votes-for: uint,
    votes-against: uint,
    end-block: uint,
    executed: bool,
    active: bool
})
(define-map user-votes {proposal-id: uint, user: principal} {voted: bool, vote-power: uint})

;; Data variables for tracking
(define-data-var next-route-id uint u1)
(define-data-var next-proposal-id uint u1)

;; SIP-010 Token Standard Functions
(define-public (transfer (amount uint) (from principal) (to principal) (memo (optional (buff 34))))
    (begin
        (asserts! (or (is-eq from tx-sender) (is-eq from contract-caller)) ERR_NOT_TOKEN_OWNER)
        (ft-transfer? transit-token amount from to)
    )
)

(define-read-only (get-name)
    (ok (var-get token-name))
)

(define-read-only (get-symbol)
    (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
    (ok (var-get token-decimals))
)

(define-read-only (get-balance (user principal))
    (ok (ft-get-balance transit-token user))
)

(define-read-only (get-total-supply)
    (ok (ft-get-supply transit-token))
)

(define-public (set-token-uri (value (optional (string-utf8 256))))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (var-set token-uri value)
        (ok true)
    )
)

(define-data-var token-uri (optional (string-utf8 256)) none)
(define-read-only (get-token-uri)
    (ok (var-get token-uri))
)

;; Administrative functions
(define-public (mint (amount uint) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (ft-mint? transit-token amount recipient)
    )
)

(define-public (register-transport-operator (operator principal) (name (string-ascii 64)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (asserts! (is-none (map-get? transport-operators operator)) ERR_ALREADY_EXISTS)
        (map-set transport-operators operator {
            name: name,
            active: true,
            total-revenue: u0
        })
        (ok true)
    )
)

(define-public (create-route (operator principal) (route-name (string-ascii 64)) (fare uint))
    (let ((route-id (var-get next-route-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (asserts! (is-some (map-get? transport-operators operator)) ERR_NOT_FOUND)
        (asserts! (> fare u0) ERR_INVALID_AMOUNT)
        (map-set routes route-id {
            operator: operator,
            name: route-name,
            fare: fare,
            active: true,
            total-rides: u0
        })
        (var-set next-route-id (+ route-id u1))
        (ok route-id)
    )
)

;; Core transport functions
(define-public (purchase-ride (route-id uint))
    (let (
        (route-info (unwrap! (map-get? routes route-id) ERR_NOT_FOUND))
        (fare (get fare route-info))
        (operator (get operator route-info))
        (user-balance (ft-get-balance transit-token tx-sender))
        (current-stats (default-to {total-rides: u0, total-spent: u0, governance-power: u0} 
                                   (map-get? user-stats tx-sender)))
        (operator-info (unwrap! (map-get? transport-operators operator) ERR_NOT_FOUND))
    )
        (asserts! (get active route-info) ERR_ROUTE_NOT_ACTIVE)
        (asserts! (get active operator-info) ERR_UNAUTHORIZED_OPERATOR)
        (asserts! (>= user-balance fare) ERR_INSUFFICIENT_BALANCE)
        
        ;; Transfer tokens to operator
        (try! (ft-transfer? transit-token fare tx-sender operator))
        
        ;; Update user statistics
        (map-set user-stats tx-sender {
            total-rides: (+ (get total-rides current-stats) u1),
            total-spent: (+ (get total-spent current-stats) fare),
            governance-power: (calculate-governance-power 
                              (+ (get total-rides current-stats) u1) 
                              (+ (get total-spent current-stats) fare))
        })
        
        ;; Update route statistics
        (map-set routes route-id (merge route-info {
            total-rides: (+ (get total-rides route-info) u1)
        }))
        
        ;; Update operator revenue
        (map-set transport-operators operator (merge operator-info {
            total-revenue: (+ (get total-revenue operator-info) fare)
        }))
        
        (ok true)
    )
)

(define-public (top-up-balance (amount uint))
    (begin
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        (ft-mint? transit-token amount tx-sender)
    )
)

;; Governance functions
(define-private (calculate-governance-power (rides uint) (spent uint))
    (+ (* rides u10) (/ spent u100))
)

(define-public (create-proposal 
    (title (string-ascii 128))
    (description (string-ascii 512))
    (proposal-type (string-ascii 32))
    (target-value uint)
    (duration uint))
    (let (
        (proposal-id (var-get next-proposal-id))
        (user-stats-info (default-to {total-rides: u0, total-spent: u0, governance-power: u0} 
                                     (map-get? user-stats tx-sender)))
        (governance-power (get governance-power user-stats-info))
    )
        (asserts! (>= governance-power (var-get governance-threshold)) ERR_INSUFFICIENT_GOVERNANCE_TOKENS)
        (map-set governance-proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            target-value: target-value,
            votes-for: u0,
            votes-against: u0,
            end-block: (+ block-height duration),
            executed: false,
            active: true
        })
        (var-set next-proposal-id (+ proposal-id u1))
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (support bool))
    (let (
        (proposal (unwrap! (map-get? governance-proposals proposal-id) ERR_NOT_FOUND))
        (user-stats-info (default-to {total-rides: u0, total-spent: u0, governance-power: u0} 
                                     (map-get? user-stats tx-sender)))
        (vote-power (get governance-power user-stats-info))
        (existing-vote (map-get? user-votes {proposal-id: proposal-id, user: tx-sender}))
    )
        (asserts! (get active proposal) ERR_PROPOSAL_NOT_ACTIVE)
        (asserts! (< block-height (get end-block proposal)) ERR_PROPOSAL_NOT_ACTIVE)
        (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
        (asserts! (> vote-power u0) ERR_INSUFFICIENT_GOVERNANCE_TOKENS)
        
        ;; Record the vote
        (map-set user-votes {proposal-id: proposal-id, user: tx-sender} {
            voted: true,
            vote-power: vote-power
        })
        
        ;; Update proposal vote counts
        (if support
            (map-set governance-proposals proposal-id (merge proposal {
                votes-for: (+ (get votes-for proposal) vote-power)
            }))
            (map-set governance-proposals proposal-id (merge proposal {
                votes-against: (+ (get votes-against proposal) vote-power)
            }))
        )
        (ok true)
    )
)

(define-public (execute-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? governance-proposals proposal-id) ERR_NOT_FOUND))
        (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_OWNER_ONLY)
        (asserts! (not (get executed proposal)) ERR_PROPOSAL_NOT_ACTIVE)
        (asserts! (>= block-height (get end-block proposal)) ERR_PROPOSAL_NOT_ACTIVE)
        (asserts! (> (get votes-for proposal) (get votes-against proposal)) ERR_PROPOSAL_NOT_ACTIVE)
        
        ;; Execute based on proposal type
        (if (is-eq (get proposal-type proposal) "fare-change")
            (var-set base-fare (get target-value proposal))
            true
        )
        
        ;; Mark as executed
        (map-set governance-proposals proposal-id (merge proposal {executed: true}))
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-user-stats (user principal))
    (map-get? user-stats user)
)

(define-read-only (get-route-info (route-id uint))
    (map-get? routes route-id)
)

(define-read-only (get-operator-info (operator principal))
    (map-get? transport-operators operator)
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? governance-proposals proposal-id)
)

(define-read-only (get-governance-threshold)
    (var-get governance-threshold)
)

(define-read-only (get-base-fare)
    (var-get base-fare)
)

(define-read-only (get-user-governance-power (user principal))
    (let ((stats (map-get? user-stats user)))
        (match stats
            user-data (get governance-power user-data)
            u0
        )
    )
)