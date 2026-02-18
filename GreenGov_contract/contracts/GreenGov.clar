;; title: GreenGov
;; version: 1.0.0
;; summary: Green program governance with tokenized sustainability incentives and oracle-verified impact validation
;; description: A DAO-style governance contract that issues green tokens as sustainability rewards,
;;              allows token-weighted voting on environmental proposals, and relies on trusted oracles
;;              to validate real-world impact data before disbursing incentives.

;; ==================== TOKEN DEFINITIONS ====================

;; GREEN token - earned by participants who demonstrate verified sustainability impact
(define-fungible-token green-token)

;; ==================== CONSTANTS ====================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED          (err u100))
(define-constant ERR-ALREADY-INITIALIZED     (err u101))
(define-constant ERR-NOT-INITIALIZED         (err u102))
(define-constant ERR-INVALID-AMOUNT          (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE    (err u104))
(define-constant ERR-PROPOSAL-NOT-FOUND      (err u105))
(define-constant ERR-PROPOSAL-EXPIRED        (err u106))
(define-constant ERR-PROPOSAL-NOT-ACTIVE     (err u107))
(define-constant ERR-ALREADY-VOTED           (err u108))
(define-constant ERR-VOTING-NOT-ENDED        (err u109))
(define-constant ERR-PROPOSAL-NOT-PASSED     (err u110))
(define-constant ERR-ALREADY-EXECUTED        (err u111))
(define-constant ERR-ORACLE-NOT-FOUND        (err u112))
(define-constant ERR-ORACLE-EXISTS           (err u113))
(define-constant ERR-REPORT-NOT-FOUND        (err u114))
(define-constant ERR-REPORT-ALREADY-VERIFIED (err u115))
(define-constant ERR-REPORT-NOT-VERIFIED     (err u116))
(define-constant ERR-ALREADY-CLAIMED         (err u117))
(define-constant ERR-ZERO-VOTING-POWER       (err u118))
(define-constant ERR-INVALID-METRIC          (err u119))
(define-constant ERR-INVALID-PARAM           (err u120))

;; Proposal status codes
(define-constant STATUS-ACTIVE   u1)
(define-constant STATUS-PASSED   u2)
(define-constant STATUS-REJECTED u3)
(define-constant STATUS-EXECUTED u4)

;; Impact report verification status
(define-constant REPORT-PENDING  u1)
(define-constant REPORT-VERIFIED u2)
(define-constant REPORT-REJECTED u3)

;; Voting duration (~7 days at 10-min blocks on Stacks)
(define-constant DEFAULT-VOTING-DURATION u1008)

;; Minimum quorum - 20 % of circulating supply must participate
(define-constant MIN-QUORUM-PERCENT u20)

;; Minimum approval - simple majority
(define-constant MIN-APPROVAL-PERCENT u51)

;; Maximum reward per verified report (caps runaway minting)
(define-constant MAX-REWARD-PER-REPORT u1000000)

;; ==================== DATA VARIABLES ====================

(define-data-var contract-initialized bool false)
(define-data-var contract-owner       principal tx-sender)

;; Counters
(define-data-var proposal-counter uint u0)
(define-data-var report-counter   uint u0)

;; Total green tokens in circulation (tracked separately for quorum math)
(define-data-var total-green-supply uint u0)

;; Number of registered oracles
(define-data-var oracle-count uint u0)

;; ==================== DATA MAPS ====================

;; Participant registry - tracks token balance used as governance weight
(define-map participants
    principal
    {
        green-balance:    uint,
        total-earned:     uint,
        reports-filed:    uint,
        registered-block: uint,
        is-active:        bool
    }
)

;; Trusted oracle registry
(define-map oracles
    principal
    {
        name:        (string-ascii 64),
        is-active:   bool,
        added-at:    uint,
        total-verifications: uint
    }
)

;; Governance proposals (funding allocations, protocol parameter changes, etc.)
(define-map proposals
    uint
    {
        proposer:      principal,
        title:         (string-ascii 100),
        description:   (string-ascii 500),
        category:      (string-ascii 50),
        funding-ask:   uint,                ;; GREEN tokens requested (0 = non-funding proposal)
        created-at:    uint,
        end-block:     uint,
        votes-for:     uint,
        votes-against: uint,
        total-votes:   uint,
        status:        uint,
        executed:      bool
    }
)

;; Per-proposal, per-voter record
(define-map proposal-votes
    { proposal-id: uint, voter: principal }
    {
        vote-amount: uint,
        vote-for:    bool,
        voted-at:    uint
    }
)

;; Impact reports submitted by participants, awaiting oracle validation
(define-map impact-reports
    uint
    {
        submitter:       principal,
        title:           (string-ascii 100),
        description:     (string-ascii 500),
        metric-type:     (string-ascii 50),   ;; e.g. "carbon-offset", "renewable-kwh", "recycled-kg"
        metric-value:    uint,                 ;; raw value (e.g. kg CO2, kWh, kg waste)
        reward-requested:uint,                 ;; GREEN tokens requested for this impact
        submitted-at:    uint,
        status:          uint,
        verified-by:     (optional principal),
        verified-at:     (optional uint),
        rejection-note:  (string-ascii 200),
        reward-claimed:  bool
    }
)

;; ==================== PRIVATE FUNCTIONS ====================

(define-private (is-owner)
    (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-oracle (account principal))
    (default-to false (get is-active (map-get? oracles account)))
)

(define-private (get-voting-power (voter principal))
    (default-to u0 (get green-balance (map-get? participants voter)))
)

(define-private (calculate-percentage (part uint) (total uint))
    (if (is-eq total u0)
        u0
        (/ (* part u100) total)
    )
)

(define-private (check-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
        (let (
            (total-votes (get total-votes proposal))
            (votes-for   (get votes-for   proposal))
            (quorum-met  (>= (calculate-percentage total-votes (var-get total-green-supply)) MIN-QUORUM-PERCENT))
            (approval-met (>= (calculate-percentage votes-for total-votes) MIN-APPROVAL-PERCENT))
        )
            (and quorum-met approval-met)
        )
        false
    )
)

;; Internal mint helper - updates both the FT ledger and the participant map
(define-private (mint-green (recipient principal) (amount uint))
    (begin
        (try! (ft-mint? green-token amount recipient))
        (var-set total-green-supply (+ (var-get total-green-supply) amount))
        (let (
            (current (default-to
                { green-balance: u0, total-earned: u0, reports-filed: u0,
                  registered-block: stacks-block-height, is-active: true }
                (map-get? participants recipient)
            ))
        )
            (map-set participants recipient (merge current {
                green-balance: (+ (get green-balance current) amount),
                total-earned:  (+ (get total-earned  current) amount),
                is-active: true
            }))
        )
        (ok true)
    )
)

;; ==================== PUBLIC FUNCTIONS ====================

;; ---------------------------------------------------------------------------
;; Initialization
;; ---------------------------------------------------------------------------

;; Bootstrap the contract: mint an initial supply to the deployer and register
;; the first trusted oracle.
(define-public (initialize
    (initial-supply uint)
    (first-oracle    principal)
    (oracle-name     (string-ascii 64))
)
    (begin
        (asserts! (not (var-get contract-initialized)) ERR-ALREADY-INITIALIZED)
        (asserts! (is-owner)                           ERR-NOT-AUTHORIZED)
        (asserts! (> initial-supply u0)                ERR-INVALID-AMOUNT)

        ;; Mint bootstrap supply to contract owner
        (try! (mint-green tx-sender initial-supply))

        ;; Register the first oracle
        (map-set oracles first-oracle {
            name:                oracle-name,
            is-active:           true,
            added-at:            stacks-block-height,
            total-verifications: u0
        })
        (var-set oracle-count u1)

        (var-set contract-initialized true)
        (ok true)
    )
)

;; ---------------------------------------------------------------------------
;; Oracle management (owner only)
;; ---------------------------------------------------------------------------

(define-public (add-oracle (oracle principal) (oracle-name (string-ascii 64)))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-owner)                     ERR-NOT-AUTHORIZED)
        (asserts! (not (is-oracle oracle))        ERR-ORACLE-EXISTS)

        (map-set oracles oracle {
            name:                oracle-name,
            is-active:           true,
            added-at:            stacks-block-height,
            total-verifications: u0
        })
        (var-set oracle-count (+ (var-get oracle-count) u1))
        (ok true)
    )
)

(define-public (remove-oracle (oracle principal))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-owner)                     ERR-NOT-AUTHORIZED)
        (asserts! (is-oracle oracle)              ERR-ORACLE-NOT-FOUND)

        (map-set oracles oracle (merge
            (unwrap! (map-get? oracles oracle) ERR-ORACLE-NOT-FOUND)
            { is-active: false }
        ))
        (var-set oracle-count (- (var-get oracle-count) u1))
        (ok true)
    )
)

;; ---------------------------------------------------------------------------
;; Participant self-registration
;; ---------------------------------------------------------------------------

(define-public (register-participant)
    (begin
        (asserts! (var-get contract-initialized)        ERR-NOT-INITIALIZED)
        (asserts! (is-none (map-get? participants tx-sender)) ERR-ORACLE-EXISTS) ;; re-use "already exists" semantics

        (map-set participants tx-sender {
            green-balance:    u0,
            total-earned:     u0,
            reports-filed:    u0,
            registered-block: stacks-block-height,
            is-active:        true
        })
        (ok true)
    )
)

;; ---------------------------------------------------------------------------
;; GREEN token transfers
;; ---------------------------------------------------------------------------

(define-public (transfer-green (amount uint) (recipient principal))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (> amount u0)                  ERR-INVALID-AMOUNT)

        (let (
            (sender-balance (get-voting-power tx-sender))
        )
            (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-BALANCE)

            (try! (ft-transfer? green-token amount tx-sender recipient))

            ;; Update sender
            (map-set participants tx-sender (merge
                (unwrap! (map-get? participants tx-sender) ERR-NOT-AUTHORIZED)
                { green-balance: (- sender-balance amount) }
            ))

            ;; Update / create recipient record
            (let (
                (recipient-rec (default-to
                    { green-balance: u0, total-earned: u0, reports-filed: u0,
                      registered-block: stacks-block-height, is-active: true }
                    (map-get? participants recipient)
                ))
            )
                (map-set participants recipient (merge recipient-rec {
                    green-balance: (+ (get green-balance recipient-rec) amount),
                    is-active: true
                }))
            )
            (ok true)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Impact report submission
;; ---------------------------------------------------------------------------

(define-public (submit-impact-report
    (title            (string-ascii 100))
    (description      (string-ascii 500))
    (metric-type      (string-ascii 50))
    (metric-value     uint)
    (reward-requested uint)
)
    (begin
        (asserts! (var-get contract-initialized)        ERR-NOT-INITIALIZED)
        (asserts! (> metric-value u0)                   ERR-INVALID-METRIC)
        (asserts! (> reward-requested u0)               ERR-INVALID-AMOUNT)
        (asserts! (<= reward-requested MAX-REWARD-PER-REPORT) ERR-INVALID-AMOUNT)

        (let (
            (new-id (+ (var-get report-counter) u1))
            (submitter-rec (default-to
                { green-balance: u0, total-earned: u0, reports-filed: u0,
                  registered-block: stacks-block-height, is-active: true }
                (map-get? participants tx-sender)
            ))
        )
            (map-set impact-reports new-id {
                submitter:        tx-sender,
                title:            title,
                description:      description,
                metric-type:      metric-type,
                metric-value:     metric-value,
                reward-requested: reward-requested,
                submitted-at:     stacks-block-height,
                status:           REPORT-PENDING,
                verified-by:      none,
                verified-at:      none,
                rejection-note:   "",
                reward-claimed:   false
            })

            ;; Increment report counter on participant
            (map-set participants tx-sender (merge submitter-rec {
                reports-filed: (+ (get reports-filed submitter-rec) u1),
                is-active: true
            }))

            (var-set report-counter new-id)
            (ok new-id)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Oracle: verify or reject an impact report
;; ---------------------------------------------------------------------------

(define-public (verify-impact-report (report-id uint))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-oracle tx-sender)          ERR-NOT-AUTHORIZED)

        (let (
            (report (unwrap! (map-get? impact-reports report-id) ERR-REPORT-NOT-FOUND))
        )
            (asserts! (is-eq (get status report) REPORT-PENDING) ERR-REPORT-ALREADY-VERIFIED)

            (map-set impact-reports report-id (merge report {
                status:      REPORT-VERIFIED,
                verified-by: (some tx-sender),
                verified-at: (some stacks-block-height)
            }))

            ;; Increment oracle verification counter
            (map-set oracles tx-sender (merge
                (unwrap! (map-get? oracles tx-sender) ERR-ORACLE-NOT-FOUND)
                { total-verifications: (+ u1
                    (get total-verifications
                        (unwrap! (map-get? oracles tx-sender) ERR-ORACLE-NOT-FOUND))) }
            ))

            (ok true)
        )
    )
)

(define-public (reject-impact-report (report-id uint) (note (string-ascii 200)))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-oracle tx-sender)          ERR-NOT-AUTHORIZED)

        (let (
            (report (unwrap! (map-get? impact-reports report-id) ERR-REPORT-NOT-FOUND))
        )
            (asserts! (is-eq (get status report) REPORT-PENDING) ERR-REPORT-ALREADY-VERIFIED)

            (map-set impact-reports report-id (merge report {
                status:         REPORT-REJECTED,
                verified-by:    (some tx-sender),
                verified-at:    (some stacks-block-height),
                rejection-note: note
            }))

            (ok true)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Claim incentive reward after oracle verification
;; ---------------------------------------------------------------------------

(define-public (claim-impact-reward (report-id uint))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)

        (let (
            (report (unwrap! (map-get? impact-reports report-id) ERR-REPORT-NOT-FOUND))
        )
            (asserts! (is-eq (get submitter report) tx-sender) ERR-NOT-AUTHORIZED)
            (asserts! (is-eq (get status report) REPORT-VERIFIED) ERR-REPORT-NOT-VERIFIED)
            (asserts! (not (get reward-claimed report))          ERR-ALREADY-CLAIMED)

            ;; Mark reward as claimed before minting (checks-effects-interactions)
            (map-set impact-reports report-id (merge report { reward-claimed: true }))

            ;; Mint GREEN tokens to the submitter
            (try! (mint-green tx-sender (get reward-requested report)))

            (ok (get reward-requested report))
        )
    )
)

;; ---------------------------------------------------------------------------
;; Governance proposals
;; ---------------------------------------------------------------------------

(define-public (create-proposal
    (title       (string-ascii 100))
    (description (string-ascii 500))
    (category    (string-ascii 50))
    (funding-ask uint)
)
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)

        (let (
            (proposer-power (get-voting-power tx-sender))
            (new-id         (+ (var-get proposal-counter) u1))
        )
            ;; Must hold GREEN tokens to propose
            (asserts! (> proposer-power u0) ERR-ZERO-VOTING-POWER)

            (map-set proposals new-id {
                proposer:      tx-sender,
                title:         title,
                description:   description,
                category:      category,
                funding-ask:   funding-ask,
                created-at:    stacks-block-height,
                end-block:     (+ stacks-block-height DEFAULT-VOTING-DURATION),
                votes-for:     u0,
                votes-against: u0,
                total-votes:   u0,
                status:        STATUS-ACTIVE,
                executed:      false
            })

            (var-set proposal-counter new-id)
            (ok new-id)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Vote on a proposal (token-weighted)
;; ---------------------------------------------------------------------------

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)

        (let (
            (proposal      (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
            (voter-power   (get-voting-power tx-sender))
            (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
        )
            (asserts! (is-eq (get status proposal) STATUS-ACTIVE) ERR-PROPOSAL-NOT-ACTIVE)
            (asserts! (<= stacks-block-height (get end-block proposal)) ERR-PROPOSAL-EXPIRED)
            (asserts! (> voter-power u0)     ERR-ZERO-VOTING-POWER)
            (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)

            (map-set proposal-votes { proposal-id: proposal-id, voter: tx-sender } {
                vote-amount: voter-power,
                vote-for:    vote-for,
                voted-at:    stacks-block-height
            })

            (map-set proposals proposal-id (merge proposal {
                votes-for:     (if vote-for
                                   (+ (get votes-for proposal) voter-power)
                                   (get votes-for proposal)),
                votes-against: (if vote-for
                                   (get votes-against proposal)
                                   (+ (get votes-against proposal) voter-power)),
                total-votes:   (+ (get total-votes proposal) voter-power)
            }))

            (ok true)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Finalize a proposal once the voting window has closed
;; ---------------------------------------------------------------------------

(define-public (finalize-proposal (proposal-id uint))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)

        (let (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        )
            (asserts! (> stacks-block-height (get end-block proposal)) ERR-VOTING-NOT-ENDED)
            (asserts! (is-eq (get status proposal) STATUS-ACTIVE)      ERR-PROPOSAL-NOT-ACTIVE)

            (let (
                (passed     (check-proposal-passed proposal-id))
                (new-status (if passed STATUS-PASSED STATUS-REJECTED))
            )
                (map-set proposals proposal-id (merge proposal { status: new-status }))
                (ok new-status)
            )
        )
    )
)

;; ---------------------------------------------------------------------------
;; Execute a passed proposal (owner triggers on-chain action)
;; ---------------------------------------------------------------------------

(define-public (execute-proposal (proposal-id uint))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-owner)                     ERR-NOT-AUTHORIZED)

        (let (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
        )
            (asserts! (is-eq (get status proposal) STATUS-PASSED) ERR-PROPOSAL-NOT-PASSED)
            (asserts! (not (get executed proposal))               ERR-ALREADY-EXECUTED)

            ;; If the proposal carries a funding ask, mint the tokens to the proposer
            (if (> (get funding-ask proposal) u0)
                (try! (mint-green (get proposer proposal) (get funding-ask proposal)))
                true
            )

            (map-set proposals proposal-id (merge proposal {
                status:   STATUS-EXECUTED,
                executed: true
            }))

            (ok true)
        )
    )
)

;; ---------------------------------------------------------------------------
;; Administrative: owner can mint GREEN directly (e.g. grant programs)
;; ---------------------------------------------------------------------------

(define-public (admin-mint (recipient principal) (amount uint))
    (begin
        (asserts! (var-get contract-initialized) ERR-NOT-INITIALIZED)
        (asserts! (is-owner)                     ERR-NOT-AUTHORIZED)
        (asserts! (> amount u0)                  ERR-INVALID-AMOUNT)
        (try! (mint-green recipient amount))
        (ok true)
    )
)

;; Transfer contract ownership
(define-public (transfer-ownership (new-owner principal))
    (begin
        (asserts! (is-owner) ERR-NOT-AUTHORIZED)
        (var-set contract-owner new-owner)
        (ok true)
    )
)

;; ==================== READ-ONLY FUNCTIONS ====================

(define-read-only (get-contract-info)
    {
        initialized:      (var-get contract-initialized),
        owner:            (var-get contract-owner),
        total-supply:     (var-get total-green-supply),
        proposal-count:   (var-get proposal-counter),
        report-count:     (var-get report-counter),
        oracle-count:     (var-get oracle-count)
    }
)

(define-read-only (get-participant (account principal))
    (map-get? participants account)
)

(define-read-only (get-green-balance (account principal))
    (ok (ft-get-balance green-token account))
)

(define-read-only (get-total-supply)
    (ok (ft-get-supply green-token))
)

(define-read-only (get-oracle (oracle principal))
    (map-get? oracles oracle)
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

(define-read-only (get-proposal-vote (proposal-id uint) (voter principal))
    (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-impact-report (report-id uint))
    (map-get? impact-reports report-id)
)

(define-read-only (would-proposal-pass (proposal-id uint))
    (check-proposal-passed proposal-id)
)

(define-read-only (get-current-block)
    stacks-block-height
)
