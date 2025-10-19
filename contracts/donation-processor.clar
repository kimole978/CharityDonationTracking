;; donation-processor
;; Processes and records charitable donations with full transparency
;; Enables donors to track how their contributions are used and verify impact

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-project-not-found (err u104))
(define-constant err-project-completed (err u105))
(define-constant err-invalid-milestone (err u106))
(define-constant err-donation-not-found (err u107))
(define-constant min-donation-amount u1000000)
(define-constant platform-fee-bps u250) ;; 2.5% platform fee

;; data maps and vars
(define-map charity-projects 
    uint 
    {
        name: (string-ascii 64),
        description: (string-ascii 256),
        target-amount: uint,
        raised-amount: uint,
        creator: principal,
        created-at: uint,
        completed: bool,
        verified: bool
    }
)

(define-map donations 
    uint 
    {
        donor: principal,
        project-id: uint,
        amount: uint,
        donated-at: uint,
        allocated: bool,
        impact-reported: bool
    }
)

(define-map project-milestones 
    { project-id: uint, milestone-id: uint }
    {
        description: (string-ascii 128),
        target-amount: uint,
        achieved-amount: uint,
        completed: bool,
        evidence-hash: (optional (buff 32)),
        completed-at: (optional uint)
    }
)

(define-map fund-allocations 
    { project-id: uint, allocation-id: uint }
    {
        amount: uint,
        purpose: (string-ascii 128),
        recipient: (optional principal),
        allocated-at: uint,
        spent: bool,
        evidence-hash: (optional (buff 32))
    }
)

(define-map impact-reports 
    { project-id: uint, report-id: uint }
    {
        beneficiaries-count: uint,
        impact-description: (string-ascii 256),
        evidence-hash: (buff 32),
        reported-at: uint,
        verified: bool
    }
)

(define-map authorized-verifiers 
    principal 
    { active: bool, added-at: uint, verified-projects: uint }
)

(define-data-var next-project-id uint u1)
(define-data-var next-donation-id uint u1)
(define-data-var next-allocation-id uint u1)
(define-data-var next-report-id uint u1)
(define-data-var total-donations-amount uint u0)
(define-data-var total-projects-count uint u0)
(define-data-var platform-treasury uint u0)

;; Initialize contract owner as first verifier
(map-set authorized-verifiers contract-owner {
    active: true,
    added-at: stacks-block-height,
    verified-projects: u0
})

;; private functions
(define-private (is-authorized-verifier (user principal))
    (match (map-get? authorized-verifiers user)
        verifier-data (get active verifier-data)
        false
    )
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount platform-fee-bps) u10000)
)

(define-private (increment-project-id)
    (let ((current-id (var-get next-project-id)))
        (var-set next-project-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-donation-id)
    (let ((current-id (var-get next-donation-id)))
        (var-set next-donation-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-allocation-id)
    (let ((current-id (var-get next-allocation-id)))
        (var-set next-allocation-id (+ current-id u1))
        current-id
    )
)

(define-private (increment-report-id)
    (let ((current-id (var-get next-report-id)))
        (var-set next-report-id (+ current-id u1))
        current-id
    )
)

;; public functions
(define-public (add-authorized-verifier (new-verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set authorized-verifiers new-verifier {
            active: true,
            added-at: stacks-block-height,
            verified-projects: u0
        })
        (ok true)
    )
)

(define-public (create-charity-project (name (string-ascii 64)) (description (string-ascii 256)) (target-amount uint))
    (let ((project-id (increment-project-id)))
        (asserts! (> target-amount u0) err-invalid-amount)
        (map-set charity-projects project-id {
            name: name,
            description: description,
            target-amount: target-amount,
            raised-amount: u0,
            creator: tx-sender,
            created-at: stacks-block-height,
            completed: false,
            verified: false
        })
        (var-set total-projects-count (+ (var-get total-projects-count) u1))
        (ok project-id)
    )
)

(define-public (make-donation (project-id uint) (amount uint))
    (let ((donation-id (increment-donation-id))
          (platform-fee (calculate-platform-fee amount))
          (net-donation (- amount platform-fee)))
        (asserts! (>= amount min-donation-amount) err-invalid-amount)
        (match (map-get? charity-projects project-id)
            project-data (begin
                (asserts! (not (get completed project-data)) err-project-completed)
                (map-set donations donation-id {
                    donor: tx-sender,
                    project-id: project-id,
                    amount: net-donation,
                    donated-at: stacks-block-height,
                    allocated: false,
                    impact-reported: false
                })
                (map-set charity-projects project-id 
                    (merge project-data { 
                        raised-amount: (+ (get raised-amount project-data) net-donation)
                    })
                )
                (var-set total-donations-amount (+ (var-get total-donations-amount) net-donation))
                (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))
                (ok { donation-id: donation-id, net-amount: net-donation, fee: platform-fee })
            )
            err-project-not-found
        )
    )
)

(define-public (create-project-milestone (project-id uint) (milestone-id uint) (description (string-ascii 128)) (target-amount uint))
    (begin
        (match (map-get? charity-projects project-id)
            project-data (begin
                (asserts! (is-eq tx-sender (get creator project-data)) err-not-authorized)
                (map-set project-milestones { project-id: project-id, milestone-id: milestone-id } {
                    description: description,
                    target-amount: target-amount,
                    achieved-amount: u0,
                    completed: false,
                    evidence-hash: none,
                    completed-at: none
                })
                (ok true)
            )
            err-project-not-found
        )
    )
)

(define-public (allocate-funds (project-id uint) (amount uint) (purpose (string-ascii 128)) (recipient (optional principal)))
    (let ((allocation-id (increment-allocation-id)))
        (match (map-get? charity-projects project-id)
            project-data (begin
                (asserts! (is-eq tx-sender (get creator project-data)) err-not-authorized)
                (asserts! (<= amount (get raised-amount project-data)) err-insufficient-funds)
                (map-set fund-allocations { project-id: project-id, allocation-id: allocation-id } {
                    amount: amount,
                    purpose: purpose,
                    recipient: recipient,
                    allocated-at: stacks-block-height,
                    spent: false,
                    evidence-hash: none
                })
                (ok allocation-id)
            )
            err-project-not-found
        )
    )
)

(define-public (report-impact (project-id uint) (beneficiaries-count uint) (impact-description (string-ascii 256)) (evidence-hash (buff 32)))
    (let ((report-id (increment-report-id)))
        (match (map-get? charity-projects project-id)
            project-data (begin
                (asserts! (is-eq tx-sender (get creator project-data)) err-not-authorized)
                (map-set impact-reports { project-id: project-id, report-id: report-id } {
                    beneficiaries-count: beneficiaries-count,
                    impact-description: impact-description,
                    evidence-hash: evidence-hash,
                    reported-at: stacks-block-height,
                    verified: false
                })
                (ok report-id)
            )
            err-project-not-found
        )
    )
)

(define-public (verify-project (project-id uint))
    (begin
        (asserts! (is-authorized-verifier tx-sender) err-not-authorized)
        (match (map-get? charity-projects project-id)
            project-data (begin
                (map-set charity-projects project-id 
                    (merge project-data { verified: true })
                )
                (let ((verifier-data (unwrap-panic (map-get? authorized-verifiers tx-sender))))
                    (map-set authorized-verifiers tx-sender 
                        (merge verifier-data { 
                            verified-projects: (+ (get verified-projects verifier-data) u1)
                        })
                    )
                )
                (ok true)
            )
            err-project-not-found
        )
    )
)

(define-public (complete-milestone (project-id uint) (milestone-id uint) (evidence-hash (buff 32)))
    (begin
        (match (map-get? charity-projects project-id)
            project-data (begin
                (asserts! (is-eq tx-sender (get creator project-data)) err-not-authorized)
                (match (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
                    milestone-data (begin
                        (map-set project-milestones { project-id: project-id, milestone-id: milestone-id }
                            (merge milestone-data {
                                completed: true,
                                evidence-hash: (some evidence-hash),
                                completed-at: (some stacks-block-height)
                            })
                        )
                        (ok true)
                    )
                    err-invalid-milestone
                )
            )
            err-project-not-found
        )
    )
)

;; read-only functions
(define-read-only (get-project-info (project-id uint))
    (map-get? charity-projects project-id)
)

(define-read-only (get-donation-info (donation-id uint))
    (map-get? donations donation-id)
)

(define-read-only (get-milestone-info (project-id uint) (milestone-id uint))
    (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-allocation-info (project-id uint) (allocation-id uint))
    (map-get? fund-allocations { project-id: project-id, allocation-id: allocation-id })
)

(define-read-only (get-impact-report (project-id uint) (report-id uint))
    (map-get? impact-reports { project-id: project-id, report-id: report-id })
)

(define-read-only (get-verifier-info (verifier principal))
    (map-get? authorized-verifiers verifier)
)

(define-read-only (get-platform-stats)
    {
        total-projects: (var-get total-projects-count),
        total-donations: (var-get total-donations-amount),
        platform-treasury: (var-get platform-treasury),
        next-project-id: (var-get next-project-id),
        platform-fee-bps: platform-fee-bps
    }
)
