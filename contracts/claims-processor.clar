;; Property Insurance Claims Processing Smart Contract

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-CLAIM-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-CONTRACTOR-NOT-FOUND (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-claim-id uint u1)
(define-data-var next-contractor-id uint u1)

;; Claim status constants
(define-constant STATUS-FILED "filed")
(define-constant STATUS-INVESTIGATING "investigating")
(define-constant STATUS-APPROVED "approved")
(define-constant STATUS-REJECTED "rejected")
(define-constant STATUS-IN-RESTORATION "in-restoration")
(define-constant STATUS-COMPLETED "completed")

;; Data structures
(define-map claims
    { claim-id: uint }
    {
        claimant: principal,
        property-address: (string-ascii 200),
        damage-type: (string-ascii 100),
        damage-date: uint,
        filed-date: uint,
        status: (string-ascii 20),
        estimated-loss: uint,
        approved-amount: (optional uint),
        adjuster: (optional principal),
        completion-date: (optional uint)
    }
)

(define-map damage-assessments
    { claim-id: uint }
    {
        inspection-date: uint,
        inspector: principal,
        damage-description: (string-ascii 500),
        repair-scope: (string-ascii 500),
        assessment-amount: uint,
        photo-hash: (string-ascii 100),
        is-approved: bool
    }
)

(define-map contractors
    { contractor-id: uint }
    {
        contractor-address: principal,
        business-name: (string-ascii 100),
        license-number: (string-ascii 50),
        specializations: (string-ascii 200),
        is-verified: bool,
        registration-date: uint
    }
)

(define-map restoration-projects
    { claim-id: uint }
    {
        contractor-id: uint,
        project-scope: (string-ascii 500),
        start-date: uint,
        estimated-completion: uint,
        actual-completion: (optional uint),
        total-cost: uint,
        progress-percentage: uint,
        is-completed: bool
    }
)

(define-map settlements
    { claim-id: uint }
    {
        settlement-amount: uint,
        settlement-date: uint,
        payment-method: (string-ascii 50),
        deductible-applied: uint,
        final-payout: uint,
        is-paid: bool
    }
)

;; Public functions

;; File new claim
(define-public (file-claim (property-address (string-ascii 200)) (damage-type (string-ascii 100))
                          (damage-date uint) (estimated-loss uint))
    (let ((claim-id (var-get next-claim-id)))
        (begin
            (map-set claims
                { claim-id: claim-id }
                {
                    claimant: tx-sender,
                    property-address: property-address,
                    damage-type: damage-type,
                    damage-date: damage-date,
                    filed-date: stacks-block-height,
                    status: STATUS-FILED,
                    estimated-loss: estimated-loss,
                    approved-amount: none,
                    adjuster: none,
                    completion-date: none
                }
            )
            (var-set next-claim-id (+ claim-id u1))
            (ok claim-id)
        )
    )
)

;; Assign adjuster to claim
(define-public (assign-adjuster (claim-id uint) (adjuster principal))
    (let ((claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set claims
                { claim-id: claim-id }
                (merge claim-data {
                    adjuster: (some adjuster),
                    status: STATUS-INVESTIGATING
                })
            )
            (ok true)
        )
    )
)

;; Complete damage assessment
(define-public (complete-assessment (claim-id uint) (damage-description (string-ascii 500))
                                   (repair-scope (string-ascii 500)) (assessment-amount uint)
                                   (photo-hash (string-ascii 100)))
    (let ((claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND)))
        (begin
            (asserts! (or (is-eq (some tx-sender) (get adjuster claim-data))
                         (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
            (asserts! (> assessment-amount u0) ERR-INVALID-AMOUNT)
            (map-set damage-assessments
                { claim-id: claim-id }
                {
                    inspection-date: stacks-block-height,
                    inspector: tx-sender,
                    damage-description: damage-description,
                    repair-scope: repair-scope,
                    assessment-amount: assessment-amount,
                    photo-hash: photo-hash,
                    is-approved: false
                }
            )
            (ok true)
        )
    )
)

;; Register contractor
(define-public (register-contractor (business-name (string-ascii 100)) (license-number (string-ascii 50))
                                   (specializations (string-ascii 200)))
    (let ((contractor-id (var-get next-contractor-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set contractors
                { contractor-id: contractor-id }
                {
                    contractor-address: tx-sender,
                    business-name: business-name,
                    license-number: license-number,
                    specializations: specializations,
                    is-verified: true,
                    registration-date: stacks-block-height
                }
            )
            (var-set next-contractor-id (+ contractor-id u1))
            (ok contractor-id)
        )
    )
)

;; Approve claim
(define-public (approve-claim (claim-id uint) (approved-amount uint))
    (let ((claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (asserts! (> approved-amount u0) ERR-INVALID-AMOUNT)
            (map-set claims
                { claim-id: claim-id }
                (merge claim-data {
                    status: STATUS-APPROVED,
                    approved-amount: (some approved-amount)
                })
            )
            (ok true)
        )
    )
)

;; Start restoration project
(define-public (start-restoration (claim-id uint) (contractor-id uint) (project-scope (string-ascii 500))
                                 (estimated-completion uint) (total-cost uint))
    (let ((claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
          (contractor-data (unwrap! (map-get? contractors { contractor-id: contractor-id }) ERR-CONTRACTOR-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (asserts! (is-eq (get status claim-data) STATUS-APPROVED) ERR-INVALID-STATUS)
            (map-set restoration-projects
                { claim-id: claim-id }
                {
                    contractor-id: contractor-id,
                    project-scope: project-scope,
                    start-date: stacks-block-height,
                    estimated-completion: estimated-completion,
                    actual-completion: none,
                    total-cost: total-cost,
                    progress-percentage: u0,
                    is-completed: false
                }
            )
            (map-set claims
                { claim-id: claim-id }
                (merge claim-data { status: STATUS-IN-RESTORATION })
            )
            (ok true)
        )
    )
)

;; Update project progress
(define-public (update-progress (claim-id uint) (progress-percentage uint))
    (let ((project-data (unwrap! (map-get? restoration-projects { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
          (contractor-data (unwrap! (map-get? contractors { contractor-id: (get contractor-id project-data) }) ERR-CONTRACTOR-NOT-FOUND)))
        (begin
            (asserts! (or (is-eq tx-sender (get contractor-address contractor-data))
                         (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
            (asserts! (<= progress-percentage u100) ERR-INVALID-AMOUNT)
            (map-set restoration-projects
                { claim-id: claim-id }
                (merge project-data { progress-percentage: progress-percentage })
            )
            (ok true)
        )
    )
)

;; Process settlement
(define-public (process-settlement (claim-id uint) (settlement-amount uint) (payment-method (string-ascii 50))
                                  (deductible-applied uint))
    (let ((claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
          (final-payout (- settlement-amount deductible-applied)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (asserts! (> settlement-amount u0) ERR-INVALID-AMOUNT)
            (map-set settlements
                { claim-id: claim-id }
                {
                    settlement-amount: settlement-amount,
                    settlement-date: stacks-block-height,
                    payment-method: payment-method,
                    deductible-applied: deductible-applied,
                    final-payout: final-payout,
                    is-paid: true
                }
            )
            (map-set claims
                { claim-id: claim-id }
                (merge claim-data {
                    status: STATUS-COMPLETED,
                    completion-date: (some stacks-block-height)
                })
            )
            (ok true)
        )
    )
)

;; Read-only functions

;; Get claim details
(define-read-only (get-claim (claim-id uint))
    (map-get? claims { claim-id: claim-id })
)

;; Get damage assessment
(define-read-only (get-assessment (claim-id uint))
    (map-get? damage-assessments { claim-id: claim-id })
)

;; Get contractor details
(define-read-only (get-contractor (contractor-id uint))
    (map-get? contractors { contractor-id: contractor-id })
)

;; Get restoration project
(define-read-only (get-restoration-project (claim-id uint))
    (map-get? restoration-projects { claim-id: claim-id })
)

;; Get settlement details
(define-read-only (get-settlement (claim-id uint))
    (map-get? settlements { claim-id: claim-id })
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)


;; title: claims-processor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

