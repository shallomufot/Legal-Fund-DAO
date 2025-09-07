;; LegalFund DAO - Decentralized Litigation Financing Platform
;; A decentralized autonomous organization that enables collective funding of legal cases
;; through democratic governance, risk-sharing, and profit distribution mechanisms

;; CORE CONSTANTS AND ERROR DEFINITIONS
(define-constant contract-administrator tx-sender)

;; Error Constants - Authentication & Authorization
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-MEMBER-ONLY-ACTION (err u101))
(define-constant ERR-ADMIN-PRIVILEGES-REQUIRED (err u102))

;; Error Constants - Financial Operations  
(define-constant ERR-INSUFFICIENT-FUNDS (err u200))
(define-constant ERR-INVALID-PAYMENT-AMOUNT (err u201))
(define-constant ERR-TREASURY-BALANCE-LOW (err u202))
(define-constant ERR-MEMBERSHIP-FEE-UNPAID (err u203))

;; Error Constants - Data Integrity
(define-constant ERR-LEGAL-CASE-NOT-EXISTS (err u300))
(define-constant ERR-FUNDING-PROPOSAL-NOT-FOUND (err u301))
(define-constant ERR-MEMBER-ALREADY-EXISTS (err u302))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u303))
(define-constant ERR-INVALID-INPUT-DATA (err u304))

;; Error Constants - Business Logic
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u400))
(define-constant ERR-PROPOSAL-EXECUTION-FAILED (err u401))
(define-constant ERR-LEGAL-CASE-ALREADY-FUNDED (err u402))
(define-constant ERR-INSUFFICIENT-QUORUM (err u403))

;; Business Logic Constants
(define-constant minimum-membership-contribution u1000000) ;; 1 STX in microSTX
(define-constant default-voting-period-blocks u144) ;; ~24 hours at 10min blocks
(define-constant minimum-quorum-threshold u51) ;; 51% participation required
(define-constant maximum-funding-percentage u80) ;; Max 80% of treasury per proposal

;; STATE VARIABLES
(define-data-var current-proposal-counter uint u1)
(define-data-var current-legal-case-counter uint u1)
(define-data-var dao-treasury-balance uint u0)
(define-data-var membership-entry-fee uint u1000000)
(define-data-var required-quorum-percentage uint u51)
(define-data-var maximum-proposal-amount-percentage uint u80)

;; DATA STRUCTURES
;; Member Profile Structure
(define-map dao-member-registry principal 
    {
        financial-contribution: uint,
        governance-voting-power: uint,
        membership-start-block: uint,
        total-votes-cast: uint,
        successful-proposals-count: uint
    })

;; Legal Case Information Structure
(define-map legal-case-database uint
    {
        case-title: (string-ascii 100),
        case-description: (string-ascii 500),
        representing-law-firm: (string-ascii 100),
        estimated-litigation-cost: uint,
        projected-settlement-return: uint,
        current-case-status: (string-ascii 20),
        total-funded-amount: uint,
        case-originator: principal,
        case-creation-block: uint,
        risk-assessment-score: uint
    })

;; Funding Proposal Structure
(define-map funding-proposal-registry uint
    {
        proposal-creator: principal,
        proposal-title: (string-ascii 100),
        proposal-description: (string-ascii 500),
        requested-funding-amount: uint,
        associated-legal-case-id: (optional uint),
        affirmative-vote-count: uint,
        negative-vote-count: uint,
        voting-deadline-block: uint,
        proposal-executed-status: bool,
        proposal-category: (string-ascii 20),
        minimum-participation-threshold: uint
    })

;; Individual Vote Records
(define-map member-voting-records {proposal-id: uint, voting-member: principal} 
    {
        vote-decision: bool,
        member-voting-power: uint,
        vote-timestamp-block: uint
    })

;; Case Funding Contributions
(define-map case-funding-contributions {legal-case-id: uint, contributing-member: principal} 
    {
        contribution-amount: uint,
        contribution-timestamp: uint
    })

;; INPUT VALIDATION HELPER FUNCTIONS
(define-private (validate-string-input (input (string-ascii 500)))
    (let ((input-length (len input)))
        (and (> input-length u0) (<= input-length u500))))

(define-private (validate-case-title (title (string-ascii 100)))
    (let ((title-length (len title)))
        (and (> title-length u0) (<= title-length u100))))

(define-private (validate-firm-name (firm (string-ascii 100)))
    (let ((firm-length (len firm)))
        (and (> firm-length u0) (<= firm-length u100))))

(define-private (validate-case-status (status (string-ascii 20)))
    (let ((status-length (len status)))
        (and (> status-length u0) (<= status-length u20))))

(define-private (validate-proposal-category (category (string-ascii 20)))
    (let ((category-length (len category)))
        (and (> category-length u0) (<= category-length u20))))

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-member-profile (member-address principal))
    (map-get? dao-member-registry member-address))

(define-read-only (get-funding-proposal-details (proposal-identifier uint))
    (map-get? funding-proposal-registry proposal-identifier))

(define-read-only (get-legal-case-information (case-identifier uint))
    (map-get? legal-case-database case-identifier))

(define-read-only (get-current-treasury-balance)
    (var-get dao-treasury-balance))

(define-read-only (get-membership-fee-amount)
    (var-get membership-entry-fee))

(define-read-only (verify-member-status (account-address principal))
    (is-some (map-get? dao-member-registry account-address)))

(define-read-only (get-member-vote-record (proposal-identifier uint) (member-address principal))
    (map-get? member-voting-records {proposal-id: proposal-identifier, voting-member: member-address}))

(define-read-only (calculate-member-voting-power (financial-stake uint))
    (/ financial-stake u1000000)) ;; 1 voting power per 1 STX staked

(define-read-only (get-proposal-vote-summary (proposal-identifier uint))
    (match (map-get? funding-proposal-registry proposal-identifier)
        proposal-data (some {
            total-affirmative-votes: (get affirmative-vote-count proposal-data),
            total-negative-votes: (get negative-vote-count proposal-data),
            voting-participation-rate: (+ (get affirmative-vote-count proposal-data) 
                                         (get negative-vote-count proposal-data)),
            proposal-passing-status: (> (get affirmative-vote-count proposal-data) 
                                       (get negative-vote-count proposal-data))
        })
        none))

(define-read-only (check-proposal-quorum-status (proposal-identifier uint))
    (match (map-get? funding-proposal-registry proposal-identifier)
        proposal-data 
            (let ((total-participation (+ (get affirmative-vote-count proposal-data) 
                                         (get negative-vote-count proposal-data)))
                  (required-threshold (get minimum-participation-threshold proposal-data)))
                (>= total-participation required-threshold))
        false))

;; MEMBER MANAGEMENT FUNCTIONS
(define-public (join-litigation-funding-dao)
    (let ((new-member-address tx-sender)
          (entry-fee-amount (var-get membership-entry-fee)))
        
        (asserts! (is-none (map-get? dao-member-registry new-member-address)) ERR-MEMBER-ALREADY-EXISTS)
        (asserts! (>= (stx-get-balance new-member-address) entry-fee-amount) ERR-INSUFFICIENT-FUNDS)
        
        (try! (stx-transfer? entry-fee-amount new-member-address (as-contract tx-sender)))
        
        (map-set dao-member-registry new-member-address
            {
                financial-contribution: entry-fee-amount,
                governance-voting-power: (calculate-member-voting-power entry-fee-amount),
                membership-start-block: stacks-block-height,
                total-votes-cast: u0,
                successful-proposals-count: u0
            })
        
        (var-set dao-treasury-balance (+ (var-get dao-treasury-balance) entry-fee-amount))
        (ok true)))

(define-public (increase-financial-stake (additional-contribution uint))
    (let ((member-address tx-sender)
          (existing-member-data (unwrap! (map-get? dao-member-registry member-address) ERR-MEMBER-ONLY-ACTION)))
        
        (asserts! (> additional-contribution u0) ERR-INVALID-PAYMENT-AMOUNT)
        (asserts! (>= (stx-get-balance member-address) additional-contribution) ERR-INSUFFICIENT-FUNDS)
        
        (try! (stx-transfer? additional-contribution member-address (as-contract tx-sender)))
        
        (let ((updated-financial-contribution (+ (get financial-contribution existing-member-data) additional-contribution)))
            (map-set dao-member-registry member-address
                (merge existing-member-data
                    {
                        financial-contribution: updated-financial-contribution,
                        governance-voting-power: (calculate-member-voting-power updated-financial-contribution)
                    }))
            
            (var-set dao-treasury-balance (+ (var-get dao-treasury-balance) additional-contribution))
            (ok true))))

;; LEGAL CASE MANAGEMENT FUNCTIONS
(define-public (submit-new-legal-case (case-title (string-ascii 100)) 
                                     (case-description (string-ascii 500))
                                     (representing-law-firm (string-ascii 100))
                                     (estimated-litigation-cost uint)
                                     (projected-settlement-return uint)
                                     (risk-assessment-score uint))
    (let ((case-submitter tx-sender)
          (new-case-identifier (var-get current-legal-case-counter))
          (validated-title case-title)
          (validated-description case-description)
          (validated-firm representing-law-firm)
          (validated-cost estimated-litigation-cost)
          (validated-return projected-settlement-return)
          (validated-score risk-assessment-score))
        
        (asserts! (is-some (map-get? dao-member-registry case-submitter)) ERR-MEMBER-ONLY-ACTION)
        (asserts! (validate-case-title validated-title) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-string-input validated-description) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-firm-name validated-firm) ERR-INVALID-INPUT-DATA)
        (asserts! (> validated-cost u0) ERR-INVALID-PAYMENT-AMOUNT)
        (asserts! (>= validated-return u0) ERR-INVALID-PAYMENT-AMOUNT)
        (asserts! (<= validated-score u100) ERR-INVALID-PAYMENT-AMOUNT)
        
        (map-set legal-case-database new-case-identifier
            {
                case-title: validated-title,
                case-description: validated-description,
                representing-law-firm: validated-firm,
                estimated-litigation-cost: validated-cost,
                projected-settlement-return: validated-return,
                current-case-status: "awaiting-funding",
                total-funded-amount: u0,
                case-originator: case-submitter,
                case-creation-block: stacks-block-height,
                risk-assessment-score: validated-score
            })
        
        (var-set current-legal-case-counter (+ new-case-identifier u1))
        (ok new-case-identifier)))

(define-public (update-legal-case-status (case-identifier uint) (new-status (string-ascii 20)))
    (let ((case-information (unwrap! (map-get? legal-case-database case-identifier) ERR-LEGAL-CASE-NOT-EXISTS))
          (validated-case-id case-identifier)
          (validated-status new-status))
        
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (> validated-case-id u0) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-case-status validated-status) ERR-INVALID-INPUT-DATA)
        
        (map-set legal-case-database validated-case-id
            (merge case-information {current-case-status: validated-status}))
        
        (ok true)))

;; PROPOSAL CREATION AND MANAGEMENT
(define-public (create-funding-proposal-for-case (associated-case-id uint)
                                                 (proposal-title (string-ascii 100))
                                                 (proposal-description (string-ascii 500))
                                                 (requested-funding-amount uint)
                                                 (voting-duration-blocks uint))
    (let ((proposal-creator tx-sender)
          (new-proposal-identifier (var-get current-proposal-counter))
          (case-details (unwrap! (map-get? legal-case-database associated-case-id) ERR-LEGAL-CASE-NOT-EXISTS))
          (maximum-allowed-funding (/ (* (var-get dao-treasury-balance) (var-get maximum-proposal-amount-percentage)) u100))
          (required-participation (/ (* (var-get dao-treasury-balance) (var-get required-quorum-percentage)) u100000000))
          (validated-title proposal-title)
          (validated-description proposal-description)
          (validated-amount requested-funding-amount)
          (validated-duration voting-duration-blocks))
        
        (asserts! (is-some (map-get? dao-member-registry proposal-creator)) ERR-MEMBER-ONLY-ACTION)
        (asserts! (validate-case-title validated-title) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-string-input validated-description) ERR-INVALID-INPUT-DATA)
        (asserts! (> validated-amount u0) ERR-INVALID-PAYMENT-AMOUNT)
        (asserts! (<= validated-amount maximum-allowed-funding) ERR-TREASURY-BALANCE-LOW)
        (asserts! (> validated-duration u0) ERR-INVALID-INPUT-DATA)
        (asserts! (is-eq (get current-case-status case-details) "awaiting-funding") ERR-LEGAL-CASE-ALREADY-FUNDED)
        
        (map-set funding-proposal-registry new-proposal-identifier
            {
                proposal-creator: proposal-creator,
                proposal-title: validated-title,
                proposal-description: validated-description,
                requested-funding-amount: validated-amount,
                associated-legal-case-id: (some associated-case-id),
                affirmative-vote-count: u0,
                negative-vote-count: u0,
                voting-deadline-block: (+ stacks-block-height validated-duration),
                proposal-executed-status: false,
                proposal-category: "case-funding",
                minimum-participation-threshold: required-participation
            })
        
        (var-set current-proposal-counter (+ new-proposal-identifier u1))
        (ok new-proposal-identifier)))

(define-public (create-governance-proposal (proposal-title (string-ascii 100))
                                          (proposal-description (string-ascii 500))
                                          (proposal-category (string-ascii 20))
                                          (voting-duration-blocks uint))
    (let ((proposal-creator tx-sender)
          (new-proposal-identifier (var-get current-proposal-counter))
          (required-participation (/ (* (var-get dao-treasury-balance) (var-get required-quorum-percentage)) u100000000))
          (validated-title proposal-title)
          (validated-description proposal-description)
          (validated-category proposal-category)
          (validated-duration voting-duration-blocks))
        
        (asserts! (is-some (map-get? dao-member-registry proposal-creator)) ERR-MEMBER-ONLY-ACTION)
        (asserts! (validate-case-title validated-title) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-string-input validated-description) ERR-INVALID-INPUT-DATA)
        (asserts! (validate-proposal-category validated-category) ERR-INVALID-INPUT-DATA)
        (asserts! (> validated-duration u0) ERR-INVALID-INPUT-DATA)
        
        (map-set funding-proposal-registry new-proposal-identifier
            {
                proposal-creator: proposal-creator,
                proposal-title: validated-title,
                proposal-description: validated-description,
                requested-funding-amount: u0,
                associated-legal-case-id: none,
                affirmative-vote-count: u0,
                negative-vote-count: u0,
                voting-deadline-block: (+ stacks-block-height validated-duration),
                proposal-executed-status: false,
                proposal-category: validated-category,
                minimum-participation-threshold: required-participation
            })
        
        (var-set current-proposal-counter (+ new-proposal-identifier u1))
        (ok new-proposal-identifier)))

;; VOTING MECHANISM FUNCTIONS
(define-public (cast-member-vote (proposal-identifier uint) (affirmative-vote bool))
    (let ((voting-member tx-sender)
          (proposal-details (unwrap! (map-get? funding-proposal-registry proposal-identifier) ERR-FUNDING-PROPOSAL-NOT-FOUND))
          (member-profile (unwrap! (map-get? dao-member-registry voting-member) ERR-MEMBER-ONLY-ACTION))
          (member-voting-power (get governance-voting-power member-profile)))
        
        (asserts! (< stacks-block-height (get voting-deadline-block proposal-details)) ERR-VOTING-PERIOD-EXPIRED)
        (asserts! (is-none (map-get? member-voting-records {proposal-id: proposal-identifier, voting-member: voting-member})) ERR-DUPLICATE-VOTE-ATTEMPT)
        
        ;; Record individual vote
        (map-set member-voting-records {proposal-id: proposal-identifier, voting-member: voting-member}
            {
                vote-decision: affirmative-vote,
                member-voting-power: member-voting-power,
                vote-timestamp-block: stacks-block-height
            })
        
        ;; Update proposal vote tallies
        (if affirmative-vote
            (map-set funding-proposal-registry proposal-identifier
                (merge proposal-details 
                    {affirmative-vote-count: (+ (get affirmative-vote-count proposal-details) member-voting-power)}))
            (map-set funding-proposal-registry proposal-identifier
                (merge proposal-details 
                    {negative-vote-count: (+ (get negative-vote-count proposal-details) member-voting-power)})))
        
        ;; Update member voting statistics
        (map-set dao-member-registry voting-member
            (merge member-profile {total-votes-cast: (+ (get total-votes-cast member-profile) u1)}))
        
        (ok true)))

;; PROPOSAL EXECUTION FUNCTIONS
(define-public (execute-approved-funding-proposal (proposal-identifier uint))
    (let ((proposal-details (unwrap! (map-get? funding-proposal-registry proposal-identifier) ERR-FUNDING-PROPOSAL-NOT-FOUND))
          (associated-case-id (unwrap! (get associated-legal-case-id proposal-details) ERR-LEGAL-CASE-NOT-EXISTS))
          (case-details (unwrap! (map-get? legal-case-database associated-case-id) ERR-LEGAL-CASE-NOT-EXISTS)))
        
        (asserts! (>= stacks-block-height (get voting-deadline-block proposal-details)) ERR-VOTING-PERIOD-EXPIRED)
        (asserts! (not (get proposal-executed-status proposal-details)) ERR-PROPOSAL-EXECUTION-FAILED)
        (asserts! (> (get affirmative-vote-count proposal-details) (get negative-vote-count proposal-details)) ERR-PROPOSAL-EXECUTION-FAILED)
        (asserts! (check-proposal-quorum-status proposal-identifier) ERR-INSUFFICIENT-QUORUM)
        
        ;; Update case funding status
        (map-set legal-case-database associated-case-id
            (merge case-details
                {
                    current-case-status: "actively-funded",
                    total-funded-amount: (get requested-funding-amount proposal-details)
                }))
        
        ;; Mark proposal as executed
        (map-set funding-proposal-registry proposal-identifier
            (merge proposal-details {proposal-executed-status: true}))
        
        ;; Update DAO treasury
        (var-set dao-treasury-balance (- (var-get dao-treasury-balance) (get requested-funding-amount proposal-details)))
        
        ;; Update proposal creator's success count
        (match (map-get? dao-member-registry (get proposal-creator proposal-details))
            creator-profile (map-set dao-member-registry (get proposal-creator proposal-details)
                                   (merge creator-profile 
                                          {successful-proposals-count: (+ (get successful-proposals-count creator-profile) u1)}))
            true) ;; Handle case where creator profile doesn't exist
        
        (ok true)))

;; FINANCIAL DISTRIBUTION FUNCTIONS
(define-public (distribute-case-settlement-returns (case-identifier uint) (settlement-return-amount uint))
    (let ((case-details (unwrap! (map-get? legal-case-database case-identifier) ERR-LEGAL-CASE-NOT-EXISTS))
          (validated-case-id case-identifier)
          (validated-amount settlement-return-amount))
        
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (> validated-case-id u0) ERR-INVALID-INPUT-DATA)
        (asserts! (or (is-eq (get current-case-status case-details) "case-won") 
                     (is-eq (get current-case-status case-details) "settlement-reached")) ERR-LEGAL-CASE-NOT-EXISTS)
        (asserts! (> validated-amount u0) ERR-INVALID-PAYMENT-AMOUNT)
        
        ;; Add settlement returns to DAO treasury
        (var-set dao-treasury-balance (+ (var-get dao-treasury-balance) validated-amount))
        
        ;; Update case status to reflect distribution
        (map-set legal-case-database validated-case-id
            (merge case-details {current-case-status: "returns-distributed"}))
        
        (ok true)))

;; ADMINISTRATIVE FUNCTIONS
(define-public (emergency-treasury-withdrawal (withdrawal-amount uint))
    (let ((validated-amount withdrawal-amount))
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (> validated-amount u0) ERR-INVALID-PAYMENT-AMOUNT)
        (asserts! (<= validated-amount (var-get dao-treasury-balance)) ERR-TREASURY-BALANCE-LOW)
        
        (try! (as-contract (stx-transfer? validated-amount tx-sender contract-administrator)))
        (var-set dao-treasury-balance (- (var-get dao-treasury-balance) validated-amount))
        
        (ok true)))

(define-public (adjust-membership-entry-fee (new-fee-amount uint))
    (let ((validated-fee new-fee-amount))
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (> validated-fee u0) ERR-INVALID-PAYMENT-AMOUNT)
        (var-set membership-entry-fee validated-fee)
        (ok true)))

(define-public (modify-quorum-requirements (new-quorum-percentage uint))
    (let ((validated-percentage new-quorum-percentage))
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (and (> validated-percentage u0) (<= validated-percentage u100)) ERR-INVALID-PAYMENT-AMOUNT)
        (var-set required-quorum-percentage validated-percentage)
        (ok true)))

(define-public (update-maximum-funding-percentage (new-percentage uint))
    (let ((validated-percentage new-percentage))
        (asserts! (is-eq tx-sender contract-administrator) ERR-ADMIN-PRIVILEGES-REQUIRED)
        (asserts! (and (> validated-percentage u0) (<= validated-percentage u100)) ERR-INVALID-PAYMENT-AMOUNT)
        (var-set maximum-proposal-amount-percentage validated-percentage)
        (ok true)))