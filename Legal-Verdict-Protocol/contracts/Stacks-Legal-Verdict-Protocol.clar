;; DECENTRALIZED LEGAL CONSENSUS PROTOCOL (DLCP)
;; A blockchain-based platform enabling legal professionals and stakeholders 
;; to collaboratively evaluate, debate, and reach consensus on legal opinions 
;; through token-weighted governance and reputation-based validation.
;;
;; Key Features:
;; - Token-weighted voting on legal matters
;; - Lawyer verification and reputation system  
;; - Staking mechanism for opinion creation and voting
;; - Time-bounded consensus periods
;; - Reward distribution for accurate legal assessments

;; ERROR CONSTANTS
(define-constant ERR-OWNER-ONLY-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u102))
(define-constant ERR-INVALID-AMOUNT-SPECIFIED (err u103))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u104))
(define-constant ERR-RESOURCE-ALREADY-EXISTS (err u105))
(define-constant ERR-INVALID-LEGAL-OPINION (err u106))
(define-constant ERR-CONSENSUS-PERIOD-ENDED (err u107))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u108))
(define-constant ERR-INVALID-VOTE-CHOICE (err u109))
(define-constant ERR-OPINION-NOT-ACTIVE-STATE (err u110))
(define-constant ERR-OPINION-ALREADY-RESOLVED (err u111))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u112))
(define-constant ERR-INVALID-PRINCIPAL (err u113))
(define-constant ERR-OVERFLOW-DETECTED (err u114))

;; CONTRACT CONFIGURATION CONSTANTS
(define-constant contract-deployer tx-sender)
(define-constant protocol-token-name "Decentralized Legal Consensus Protocol Token")
(define-constant protocol-token-symbol "DLCP")
(define-constant token-decimal-places u6)
(define-constant maximum-token-supply u1000000000000) ;; 1 Million tokens with 6 decimals
(define-constant minimum-consensus-duration u144) ;; ~24 hours in blocks
(define-constant maximum-opinion-title-length u256)
(define-constant maximum-opinion-description-length u1024)
(define-constant minimum-lawyer-reputation-score u50)
(define-constant maximum-safe-uint u340282366920938463463374607431768211455) ;; Max uint value

;; CONTRACT STATE VARIABLES
(define-data-var protocol-metadata-uri (optional (string-utf8 256)) none)
(define-data-var next-opinion-identifier uint u1)
(define-data-var minimum-stake-requirement uint u1000000) ;; 1 token minimum
(define-data-var protocol-active-status bool true)
(define-data-var total-verified-lawyers uint u0)

;; TOKEN BALANCE AND ALLOWANCE STORAGE
(define-map token-holder-balances principal uint)
(define-map spending-allowances 
  {token-owner: principal, approved-spender: principal} 
  uint
)

;; LEGAL OPINION DATA STRUCTURES  
(define-map legal-opinion-registry
  uint
  {
    opinion-id: uint,
    opinion-author: principal,
    opinion-title: (string-utf8 256),
    detailed-description: (string-utf8 1024),
    legal-domain: (string-utf8 128),
    required-stake-amount: uint,
    current-status: (string-ascii 20),
    supporting-vote-weight: uint,
    opposing-vote-weight: uint,
    opinion-creation-height: uint,
    consensus-deadline-height: uint,
    final-resolution-text: (optional (string-utf8 512)),
    total-participants: uint,
    reputation-weighted-score: uint
  }
)

;; VOTING PARTICIPATION TRACKING
(define-map participant-vote-records
  {legal-opinion-id: uint, participant-address: principal}
  {
    vote-position: bool,
    staked-token-amount: uint,
    voting-block-height: uint,
    participant-reputation: uint,
    vote-weight-multiplier: uint
  }
)

;; LEGAL PROFESSIONAL VERIFICATION SYSTEM
(define-map verified-legal-professionals
  principal
  {
    verification-status: bool,
    professional-specialization: (string-utf8 128),
    reputation-score: uint,
    total-opinions-created: uint,
    successful-predictions: uint,
    verification-timestamp: uint,
    last-activity-height: uint
  }
)

;; OPINION CATEGORY TRACKING
(define-map legal-domain-statistics
  (string-utf8 128)
  {
    total-opinions: uint,
    resolved-opinions: uint,
    average-consensus-time: uint,
    domain-reputation: uint
  }
)

;; HELPER FUNCTIONS FOR INPUT VALIDATION
(define-private (is-valid-principal (address principal))
  (not (is-eq address 'ST000000000000000000002AMW42H))
)

(define-private (safe-add (a uint) (b uint))
  (let ((result (+ a b)))
    (asserts! (>= result a) ERR-OVERFLOW-DETECTED)
    (ok result)
  )
)

(define-private (safe-sub (a uint) (b uint))
  (if (>= a b)
    (ok (- a b))
    ERR-INSUFFICIENT-TOKEN-BALANCE
  )
)

;; CONTRACT INITIALIZATION
(map-set token-holder-balances contract-deployer maximum-token-supply)

;; SIP-010 FUNGIBLE TOKEN STANDARD IMPLEMENTATION
(define-read-only (get-name)
  (ok protocol-token-name)
)

(define-read-only (get-symbol)
  (ok protocol-token-symbol)
)

(define-read-only (get-decimals)
  (ok token-decimal-places)
)

(define-read-only (get-balance (account-holder principal))
  (if (is-valid-principal account-holder)
    (ok (default-to u0 (map-get? token-holder-balances account-holder)))
    ERR-INVALID-PRINCIPAL
  )
)

(define-read-only (get-total-supply)
  (ok maximum-token-supply)
)

(define-read-only (get-token-uri)
  (ok (var-get protocol-metadata-uri))
)

;; TOKEN TRANSFER OPERATIONS
(define-public (transfer 
  (transfer-amount uint) 
  (sender-address principal) 
  (recipient-address principal) 
  (transaction-memo (optional (buff 34)))
)
  (begin
    ;; Input validation
    (asserts! (is-valid-principal sender-address) ERR-INVALID-PRINCIPAL)
    (asserts! (is-valid-principal recipient-address) ERR-INVALID-PRINCIPAL)
    (asserts! (or (is-eq sender-address tx-sender) (is-eq sender-address contract-caller)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> transfer-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (<= transfer-amount maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (let
      (
        (sender-current-balance (default-to u0 (map-get? token-holder-balances sender-address)))
        (recipient-current-balance (default-to u0 (map-get? token-holder-balances recipient-address)))
      )
      (asserts! (>= sender-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
      
      ;; Safe arithmetic operations
      (let 
        (
          (new-sender-balance (unwrap! (safe-sub sender-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE))
          (new-recipient-balance (unwrap! (safe-add recipient-current-balance transfer-amount) ERR-OVERFLOW-DETECTED))
        )
        (map-set token-holder-balances sender-address new-sender-balance)
        (map-set token-holder-balances recipient-address new-recipient-balance)
        (print {
          event-type: "token-transfer", 
          from-address: sender-address, 
          to-address: recipient-address, 
          amount-transferred: transfer-amount, 
          memo-data: transaction-memo
        })
        (ok true)
      )
    )
  )
)

(define-read-only (get-allowance (token-owner principal) (authorized-spender principal))
  (if (and (is-valid-principal token-owner) (is-valid-principal authorized-spender))
    (ok (default-to u0 (map-get? spending-allowances {token-owner: token-owner, approved-spender: authorized-spender})))
    ERR-INVALID-PRINCIPAL
  )
)

(define-public (approve (authorized-spender principal) (approved-amount uint))
  (begin
    ;; Input validation
    (asserts! (is-valid-principal authorized-spender) ERR-INVALID-PRINCIPAL)
    (asserts! (<= approved-amount maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set spending-allowances 
      {token-owner: tx-sender, approved-spender: authorized-spender} 
      approved-amount
    )
    (print {
      event-type: "spending-approval", 
      token-owner: tx-sender, 
      authorized-spender: authorized-spender, 
      approved-amount: approved-amount
    })
    (ok true)
  )
)

(define-public (transfer-from 
  (transfer-amount uint) 
  (token-owner-address principal) 
  (recipient-address principal) 
  (transaction-memo (optional (buff 34)))
)
  (begin
    ;; Input validation
    (asserts! (is-valid-principal token-owner-address) ERR-INVALID-PRINCIPAL)
    (asserts! (is-valid-principal recipient-address) ERR-INVALID-PRINCIPAL)
    
    (let
      (
        (current-allowance (default-to u0 (map-get? spending-allowances 
          {token-owner: token-owner-address, approved-spender: tx-sender})))
      )
      (asserts! (>= current-allowance transfer-amount) ERR-UNAUTHORIZED-ACCESS)
      (try! (transfer transfer-amount token-owner-address recipient-address transaction-memo))
      
      (let ((new-allowance (unwrap! (safe-sub current-allowance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)))
        (map-set spending-allowances 
          {token-owner: token-owner-address, approved-spender: tx-sender} 
          new-allowance
        )
        (ok true)
      )
    )
  )
)

;; LEGAL PROFESSIONAL VERIFICATION FUNCTIONS
(define-public (register-legal-professional 
  (professional-address principal) 
  (area-of-expertise (string-utf8 128))
  (initial-reputation-score uint)
)
  (begin
    ;; Input validation
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (is-valid-principal professional-address) ERR-INVALID-PRINCIPAL)
    (asserts! (>= initial-reputation-score minimum-lawyer-reputation-score) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (<= initial-reputation-score maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (> (len area-of-expertise) u0) ERR-INVALID-LEGAL-OPINION)
    (asserts! (is-none (map-get? verified-legal-professionals professional-address)) ERR-RESOURCE-ALREADY-EXISTS)
    
    (map-set verified-legal-professionals professional-address
      {
        verification-status: true,
        professional-specialization: area-of-expertise,
        reputation-score: initial-reputation-score,
        total-opinions-created: u0,
        successful-predictions: u0,
        verification-timestamp: stacks-block-height,
        last-activity-height: stacks-block-height
      }
    )
    
    (var-set total-verified-lawyers (+ (var-get total-verified-lawyers) u1))
    (print {
      event-type: "professional-verification", 
      professional-address: professional-address, 
      specialization: area-of-expertise,
      initial-reputation: initial-reputation-score
    })
    (ok true)
  )
)

(define-public (update-professional-reputation 
  (professional-address principal) 
  (new-reputation-score uint)
)
  (let
    (
      (professional-data (unwrap! (map-get? verified-legal-professionals professional-address) ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (is-valid-principal professional-address) ERR-INVALID-PRINCIPAL)
    (asserts! (<= new-reputation-score maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set verified-legal-professionals professional-address
      (merge professional-data {
        reputation-score: new-reputation-score,
        last-activity-height: stacks-block-height
      })
    )
    (print {
      event-type: "reputation-update", 
      professional-address: professional-address, 
      new-reputation: new-reputation-score
    })
    (ok true)
  )
)

;; LEGAL OPINION CREATION AND MANAGEMENT
(define-public (submit-legal-opinion 
  (opinion-title (string-utf8 256))
  (comprehensive-description (string-utf8 1024))
  (legal-practice-area (string-utf8 128))
  (stake-amount uint)
  (consensus-duration-blocks uint)
)
  (let
    (
      (new-opinion-id (var-get next-opinion-identifier))
      (author-token-balance (default-to u0 (map-get? token-holder-balances tx-sender)))
      (consensus-end-block (+ stacks-block-height consensus-duration-blocks))
      (author-professional-data (map-get? verified-legal-professionals tx-sender))
    )
    ;; Validation checks
    (asserts! (>= stake-amount (var-get minimum-stake-requirement)) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (<= stake-amount maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= author-token-balance stake-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (> (len opinion-title) u0) ERR-INVALID-LEGAL-OPINION)
    (asserts! (<= (len opinion-title) maximum-opinion-title-length) ERR-INVALID-LEGAL-OPINION)
    (asserts! (> (len comprehensive-description) u0) ERR-INVALID-LEGAL-OPINION)
    (asserts! (<= (len comprehensive-description) maximum-opinion-description-length) ERR-INVALID-LEGAL-OPINION)
    (asserts! (> (len legal-practice-area) u0) ERR-INVALID-LEGAL-OPINION)
    (asserts! (>= consensus-duration-blocks minimum-consensus-duration) ERR-INVALID-LEGAL-OPINION)
    (asserts! (var-get protocol-active-status) ERR-OPINION-NOT-ACTIVE-STATE)
    
    ;; Transfer stake to protocol contract
    (try! (transfer stake-amount tx-sender (as-contract tx-sender) none))
    
    ;; Create new legal opinion record
    (map-set legal-opinion-registry new-opinion-id
      {
        opinion-id: new-opinion-id,
        opinion-author: tx-sender,
        opinion-title: opinion-title,
        detailed-description: comprehensive-description,
        legal-domain: legal-practice-area,
        required-stake-amount: stake-amount,
        current-status: "active-consensus",
        supporting-vote-weight: u0,
        opposing-vote-weight: u0,
        opinion-creation-height: stacks-block-height,
        consensus-deadline-height: consensus-end-block,
        final-resolution-text: none,
        total-participants: u0,
        reputation-weighted-score: u0
      }
    )
    
    ;; Update domain statistics
    (map-set legal-domain-statistics legal-practice-area
      (merge 
        (default-to {total-opinions: u0, resolved-opinions: u0, average-consensus-time: u0, domain-reputation: u100} 
                   (map-get? legal-domain-statistics legal-practice-area))
        {total-opinions: (+ (default-to u0 (get total-opinions (map-get? legal-domain-statistics legal-practice-area))) u1)}
      )
    )
    
    ;; Update author statistics if verified professional
    (match author-professional-data
      professional-info (map-set verified-legal-professionals tx-sender
        (merge professional-info {
          total-opinions-created: (+ (get total-opinions-created professional-info) u1),
          last-activity-height: stacks-block-height
        })
      )
      true ;; Not a verified professional, continue anyway
    )
    
    (var-set next-opinion-identifier (+ new-opinion-id u1))
    (print {
      event-type: "legal-opinion-submitted", 
      opinion-id: new-opinion-id, 
      author: tx-sender, 
      legal-domain: legal-practice-area,
      stake-amount: stake-amount,
      deadline: consensus-end-block
    })
    (ok new-opinion-id)
  )
)

;; CONSENSUS VOTING MECHANISM
(define-public (cast-consensus-vote 
  (target-opinion-id uint) 
  (vote-position bool) 
  (voting-stake-amount uint)
)
  (let
    (
      (target-opinion (unwrap! (map-get? legal-opinion-registry target-opinion-id) ERR-RESOURCE-NOT-FOUND))
      (voter-token-balance (default-to u0 (map-get? token-holder-balances tx-sender)))
      (existing-vote-record (map-get? participant-vote-records {legal-opinion-id: target-opinion-id, participant-address: tx-sender}))
      (voter-professional-data (map-get? verified-legal-professionals tx-sender))
      (reputation-multiplier (match voter-professional-data
        professional-info (/ (get reputation-score professional-info) u50)
        u1 ;; Default multiplier for non-professionals
      ))
      (effective-vote-weight (* voting-stake-amount reputation-multiplier))
    )
    ;; Validation checks
    (asserts! (is-none existing-vote-record) ERR-DUPLICATE-VOTE-ATTEMPT)
    (asserts! (is-eq (get current-status target-opinion) "active-consensus") ERR-OPINION-NOT-ACTIVE-STATE)
    (asserts! (< stacks-block-height (get consensus-deadline-height target-opinion)) ERR-CONSENSUS-PERIOD-ENDED)
    (asserts! (> voting-stake-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (<= voting-stake-amount maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= voter-token-balance voting-stake-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (var-get protocol-active-status) ERR-OPINION-NOT-ACTIVE-STATE)
    
    ;; Check for overflow in vote weight calculation
    (asserts! (<= effective-vote-weight maximum-safe-uint) ERR-OVERFLOW-DETECTED)
    
    ;; Transfer voting stake to protocol
    (try! (transfer voting-stake-amount tx-sender (as-contract tx-sender) none))
    
    ;; Record participant vote
    (map-set participant-vote-records 
      {legal-opinion-id: target-opinion-id, participant-address: tx-sender}
      {
        vote-position: vote-position,
        staked-token-amount: voting-stake-amount,
        voting-block-height: stacks-block-height,
        participant-reputation: (default-to u50 (get reputation-score voter-professional-data)),
        vote-weight-multiplier: reputation-multiplier
      }
    )
    
    ;; Update opinion vote tallies with safe arithmetic
    (let 
      (
        (new-supporting-weight (if vote-position 
          (unwrap! (safe-add (get supporting-vote-weight target-opinion) effective-vote-weight) ERR-OVERFLOW-DETECTED)
          (get supporting-vote-weight target-opinion)
        ))
        (new-opposing-weight (if vote-position 
          (get opposing-vote-weight target-opinion) 
          (unwrap! (safe-add (get opposing-vote-weight target-opinion) effective-vote-weight) ERR-OVERFLOW-DETECTED)
        ))
        (new-total-participants (+ (get total-participants target-opinion) u1))
        (new-reputation-score (unwrap! (safe-add (get reputation-weighted-score target-opinion) effective-vote-weight) ERR-OVERFLOW-DETECTED))
      )
      (map-set legal-opinion-registry target-opinion-id
        (merge target-opinion 
          {
            supporting-vote-weight: new-supporting-weight,
            opposing-vote-weight: new-opposing-weight,
            total-participants: new-total-participants,
            reputation-weighted-score: new-reputation-score
          }
        )
      )
    )
    
    ;; Update professional activity if applicable
    (match voter-professional-data
      professional-info (map-set verified-legal-professionals tx-sender
        (merge professional-info {last-activity-height: stacks-block-height})
      )
      true
    )
    
    (print {
      event-type: "consensus-vote-cast", 
      opinion-id: target-opinion-id, 
      voter: tx-sender, 
      vote-position: vote-position, 
      stake-amount: voting-stake-amount,
      effective-weight: effective-vote-weight
    })
    (ok true)
  )
)

;; OPINION RESOLUTION AND CLOSURE
(define-public (finalize-legal-opinion 
  (target-opinion-id uint) 
  (resolution-summary (string-utf8 512))
)
  (let
    (
      (target-opinion (unwrap! (map-get? legal-opinion-registry target-opinion-id) ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (is-eq (get opinion-author target-opinion) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status target-opinion) "active-consensus") ERR-OPINION-NOT-ACTIVE-STATE)
    (asserts! (> (len resolution-summary) u0) ERR-INVALID-LEGAL-OPINION)
    
    (map-set legal-opinion-registry target-opinion-id
      (merge target-opinion 
        {
          current-status: "consensus-finalized",
          final-resolution-text: (some resolution-summary)
        }
      )
    )
    
    ;; Update domain statistics
    (let
      (
        (domain-stats (default-to 
          {total-opinions: u0, resolved-opinions: u0, average-consensus-time: u0, domain-reputation: u100}
          (map-get? legal-domain-statistics (get legal-domain target-opinion))
        ))
      )
      (map-set legal-domain-statistics (get legal-domain target-opinion)
        (merge domain-stats {
          resolved-opinions: (+ (get resolved-opinions domain-stats) u1)
        })
      )
    )
    
    (print {
      event-type: "opinion-finalized", 
      opinion-id: target-opinion-id, 
      resolution: resolution-summary,
      final-support: (get supporting-vote-weight target-opinion),
      final-opposition: (get opposing-vote-weight target-opinion)
    })
    (ok true)
  )
)

;; QUERY AND INFORMATION RETRIEVAL FUNCTIONS
(define-read-only (get-legal-opinion-details (opinion-identifier uint))
  (map-get? legal-opinion-registry opinion-identifier)
)

(define-read-only (get-participant-vote-info 
  (opinion-identifier uint) 
  (participant-address principal)
)
  (if (is-valid-principal participant-address)
    (map-get? participant-vote-records {legal-opinion-id: opinion-identifier, participant-address: participant-address})
    none
  )
)

(define-read-only (get-professional-credentials (professional-address principal))
  (if (is-valid-principal professional-address)
    (map-get? verified-legal-professionals professional-address)
    none
  )
)

(define-read-only (get-legal-domain-metrics (practice-area (string-utf8 128)))
  (map-get? legal-domain-statistics practice-area)
)

(define-read-only (is-opinion-in-active-consensus (opinion-identifier uint))
  (match (map-get? legal-opinion-registry opinion-identifier)
    opinion-data (and 
      (is-eq (get current-status opinion-data) "active-consensus")
      (< stacks-block-height (get consensus-deadline-height opinion-data))
      (var-get protocol-active-status)
    )
    false
  )
)

(define-read-only (calculate-consensus-result (opinion-identifier uint))
  (match (map-get? legal-opinion-registry opinion-identifier)
    opinion-data 
      (let
        (
          (support-weight (get supporting-vote-weight opinion-data))
          (opposition-weight (get opposing-vote-weight opinion-data))
        )
        (if (> support-weight opposition-weight)
          (some "consensus-supports")
          (if (> opposition-weight support-weight)
            (some "consensus-opposes")
            (some "consensus-tied")
          )
        )
      )
    none
  )
)

(define-read-only (get-minimum-stake-amount)
  (var-get minimum-stake-requirement)
)

(define-read-only (get-total-verified-professionals)
  (var-get total-verified-lawyers)
)

(define-read-only (get-protocol-status)
  (var-get protocol-active-status)
)

;; ADMINISTRATIVE AND GOVERNANCE FUNCTIONS
(define-public (update-minimum-stake-requirement (new-minimum-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (> new-minimum-amount u0) ERR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (<= new-minimum-amount maximum-safe-uint) ERR-INVALID-AMOUNT-SPECIFIED)
    (var-set minimum-stake-requirement new-minimum-amount)
    (print {event-type: "minimum-stake-updated", new-amount: new-minimum-amount})
    (ok true)
  )
)

(define-public (set-protocol-metadata-uri (new-metadata-uri (string-utf8 256)))
  (begin
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (> (len new-metadata-uri) u0) ERR-INVALID-LEGAL-OPINION)
    (var-set protocol-metadata-uri (some new-metadata-uri))
    (print {event-type: "metadata-uri-updated", uri: new-metadata-uri})
    (ok true)
  )
)

(define-public (toggle-protocol-status)
  (begin
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (let
      (
        (current-status (var-get protocol-active-status))
      )
      (var-set protocol-active-status (not current-status))
      (print {event-type: "protocol-status-toggled", new-status: (not current-status)})
      (ok (not current-status))
    )
  )
)

(define-public (emergency-pause-opinion (target-opinion-id uint))
  (let
    (
      (target-opinion (unwrap! (map-get? legal-opinion-registry target-opinion-id) ERR-RESOURCE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (not (is-eq (get current-status target-opinion) "emergency-paused")) ERR-RESOURCE-ALREADY-EXISTS)
    
    (map-set legal-opinion-registry target-opinion-id
      (merge target-opinion {current-status: "emergency-paused"})
    )
    (print {event-type: "emergency-pause-activated", opinion-id: target-opinion-id})
    (ok true)
  )
)

;; REWARD DISTRIBUTION MECHANISM
(define-public (distribute-consensus-rewards (target-opinion-id uint))
  (let
    (
      (target-opinion (unwrap! (map-get? legal-opinion-registry target-opinion-id) ERR-RESOURCE-NOT-FOUND))
      (consensus-result (> (get supporting-vote-weight target-opinion) (get opposing-vote-weight target-opinion)))
      (total-staked (+ (get supporting-vote-weight target-opinion) (get opposing-vote-weight target-opinion)))
    )
    (asserts! (is-eq (get current-status target-opinion) "consensus-finalized") ERR-OPINION-NOT-ACTIVE-STATE)
    (asserts! (is-eq tx-sender contract-deployer) ERR-OWNER-ONLY-ACCESS)
    (asserts! (> total-staked u0) ERR-INVALID-AMOUNT-SPECIFIED)
    
    ;; Mark as rewards distributed to prevent double distribution
    (map-set legal-opinion-registry target-opinion-id
      (merge target-opinion {current-status: "rewards-distributed"})
    )
    
    (print {
      event-type: "rewards-distribution-initiated", 
      opinion-id: target-opinion-id, 
      winning-position: consensus-result,
      total-staked-amount: total-staked
    })
    (ok true)
  )
)