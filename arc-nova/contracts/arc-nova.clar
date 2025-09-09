;; ArcNova Decentralized Governance Protocol

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DOMAIN (err u101))
(define-constant ERR_INVALID_SCORE (err u102))
(define-constant ERR_INSUFFICIENT_STAKE (err u103))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u104))
(define-constant ERR_VALIDATOR_NOT_REGISTERED (err u105))
(define-constant ERR_EXPIRED (err u106))
(define-constant ERR_INSUFFICIENT_VALIDATORS (err u107))

;; Domain constants
(define-constant DOMAIN_TECHNICAL u1)
(define-constant DOMAIN_RESEARCH u2)
(define-constant DOMAIN_ECONOMIC u3)
(define-constant DOMAIN_COMMUNITY u4)

;; Config constants
(define-constant MAX_SCORE u10000)
(define-constant MIN_STAKE u1000)
(define-constant DECAY_PERIOD u2016)
(define-constant MAX_PROPOSAL_LIFETIME u52560)

;; Data Variables
(define-data-var total-proposals uint u0)
(define-data-var decay-rate uint u100)
(define-data-var protocol-paused bool false)
(define-data-var min-validators uint u3)

;; Data Maps
(define-map member-influence
    {member: principal, domain: uint}
    {
        score: uint,
        last-updated: uint,
        proposals: uint
    }
)

(define-map proposals
    uint
    {
        proposer: principal,
        target: principal,
        domain: uint,
        delta: uint,
        stake: uint,
        timestamp: uint,
        expiry: uint,
        verified: bool,
        validator-count: uint
    }
)

(define-map validators
    principal
    {
        stake: uint,
        accuracy: uint,
        active: bool
    }
)

(define-map validator-votes
    {validator: principal, proposal-id: uint}
    {
        vote: bool,
        confidence: uint
    }
)

;; Private Functions
(define-private (calculate-decay (score uint) (last-updated uint))
    (let (
        (blocks-passed (- block-height last-updated))
        (decay-cycles (/ blocks-passed DECAY_PERIOD))
    )
    (if (> decay-cycles u0)
        (let (
            (decay-amount (/ (* score (var-get decay-rate) decay-cycles) u10000))
        )
        (if (> decay-amount score) u0 (- score decay-amount)))
        score
    ))
)

(define-private (valid-domain (domain uint))
    (or (is-eq domain DOMAIN_TECHNICAL)
        (or (is-eq domain DOMAIN_RESEARCH)
            (or (is-eq domain DOMAIN_ECONOMIC)
                (is-eq domain DOMAIN_COMMUNITY))))
)

(define-private (calculate-consensus (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) u0))
    )
    (if (>= (get validator-count proposal) (var-get min-validators)) u1 u0)
    )
)

;; Public Functions
(define-public (register-validator (stake-amount uint))
    (begin
        (asserts! (not (var-get protocol-paused)) ERR_UNAUTHORIZED)
        (asserts! (>= stake-amount MIN_STAKE) ERR_INSUFFICIENT_STAKE)
        (map-set validators tx-sender {
            stake: stake-amount,
            accuracy: u5000,
            active: true
        })
        (ok true)
    )
)

(define-public (submit-proposal 
    (target principal) 
    (domain uint) 
    (delta uint) 
    (stake-amount uint)
    (expiry-blocks uint))
    (let (
        (proposal-id (+ (var-get total-proposals) u1))
    )
    (begin
        (asserts! (not (var-get protocol-paused)) ERR_UNAUTHORIZED)
        (asserts! (valid-domain domain) ERR_INVALID_DOMAIN)
        (asserts! (>= stake-amount MIN_STAKE) ERR_INSUFFICIENT_STAKE)
        (asserts! (<= delta u1000) ERR_INVALID_SCORE)
        (asserts! (<= expiry-blocks MAX_PROPOSAL_LIFETIME) ERR_EXPIRED)
        
        (map-set proposals proposal-id {
            proposer: tx-sender,
            target: target,
            domain: domain,
            delta: delta,
            stake: stake-amount,
            timestamp: block-height,
            expiry: (+ block-height expiry-blocks),
            verified: false,
            validator-count: u0
        })
        
        (var-set total-proposals proposal-id)
        (ok proposal-id)
    ))
)

(define-public (validate-proposal (proposal-id uint) (vote bool) (confidence uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (validator (unwrap! (map-get? validators tx-sender) ERR_VALIDATOR_NOT_REGISTERED))
    )
    (begin
        (asserts! (not (var-get protocol-paused)) ERR_UNAUTHORIZED)
        (asserts! (get active validator) ERR_VALIDATOR_NOT_REGISTERED)
        (asserts! (<= confidence u100) ERR_INVALID_SCORE)
        (asserts! (< block-height (get expiry proposal)) ERR_EXPIRED)
        
        (map-set validator-votes {validator: tx-sender, proposal-id: proposal-id} {
            vote: vote,
            confidence: confidence
        })
        
        (map-set proposals proposal-id
            (merge proposal {
                validator-count: (+ (get validator-count proposal) u1)
            })
        )
        (ok true)
    ))
)

(define-public (finalize-proposal (proposal-id uint))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR_PROPOSAL_NOT_FOUND))
        (consensus (calculate-consensus proposal-id))
    )
    (begin
        (asserts! (not (var-get protocol-paused)) ERR_UNAUTHORIZED)
        (asserts! (>= (get validator-count proposal) (var-get min-validators)) ERR_INSUFFICIENT_VALIDATORS)
        (asserts! (< block-height (get expiry proposal)) ERR_EXPIRED)
        
        (if (is-eq consensus u1)
            (begin
                (map-set proposals proposal-id (merge proposal {verified: true}))
                (try! (update-influence (get target proposal) (get domain proposal) (get delta proposal)))
                (ok true)
            )
            (begin
                (map-set proposals proposal-id (merge proposal {verified: false}))
                (ok false)
            )
        )
    ))
)

(define-public (update-influence (member principal) (domain uint) (delta uint))
    (let (
        (current (default-to 
            {score: u0, last-updated: block-height, proposals: u0}
            (map-get? member-influence {member: member, domain: domain})
        ))
        (decayed-score (calculate-decay (get score current) (get last-updated current)))
        (new-score (let ((calc (+ decayed-score delta)))
                      (if (> calc MAX_SCORE) MAX_SCORE calc)))
    )
    (begin
        (asserts! (valid-domain domain) ERR_INVALID_DOMAIN)
        (map-set member-influence {member: member, domain: domain} {
            score: new-score,
            last-updated: block-height,
            proposals: (+ (get proposals current) u1)
        })
        (ok true)
    ))
)

(define-public (pause-protocol)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set protocol-paused true)
        (ok true)
    )
)

(define-public (unpause-protocol)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set protocol-paused false)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-influence (member principal) (domain uint))
    (match (map-get? member-influence {member: member, domain: domain})
        data 
        (some {
            score: (calculate-decay (get score data) (get last-updated data)),
            last-updated: (get last-updated data),
            proposals: (get proposals data)
        })
        none
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-validator (validator principal))
    (map-get? validators validator)
)

(define-read-only (get-stats)
    {
        total-proposals: (var-get total-proposals),
        decay-rate: (var-get decay-rate),
        paused: (var-get protocol-paused),
        min-validators: (var-get min-validators)
    }
)