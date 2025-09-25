(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_POLICY_EXISTS (err u103))

(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-engagement-id uint u1)
(define-data-var next-analytics-id uint u1)

(define-map policies
    { policy-id: uint }
    {
        policyholder: principal,
        policy-type: (string-ascii 50),
        coverage-amount: uint,
        premium-amount: uint,
        start-date: uint,
        end-date: uint,
        status: (string-ascii 20),
        underwriter: principal
    }
)

(define-map claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        claim-amount: uint,
        incident-date: uint,
        description: (string-ascii 500),
        status: (string-ascii 20),
        adjuster: (optional principal),
        settlement-amount: (optional uint),
        processed-at: (optional uint)
    }
)

(define-map customer-engagements
    { engagement-id: uint }
    {
        customer: principal,
        interaction-type: (string-ascii 50),
        satisfaction-score: uint,
        feedback: (string-ascii 300),
        engagement-date: uint,
        resolved: bool
    }
)

(define-map analytics-data
    { analytics-id: uint }
    {
        data-type: (string-ascii 50),
        metrics: (string-ascii 500),
        calculation-period: uint,
        generated-at: uint,
        insights: (string-ascii 300)
    }
)

(define-map policy-claims
    { policy-id: uint }
    { claim-ids: (list 10 uint) }
)

(define-map customer-policies
    { customer: principal }
    { policy-ids: (list 15 uint) }
)

(define-public (create-policy (policyholder principal) (policy-type (string-ascii 50)) (coverage uint) (premium uint) (duration uint))
    (let
        (
            (policy-id (var-get next-policy-id))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set policies
            { policy-id: policy-id }
            {
                policyholder: policyholder,
                policy-type: policy-type,
                coverage-amount: coverage,
                premium-amount: premium,
                start-date: stacks-block-height,
                end-date: (+ stacks-block-height duration),
                status: "active",
                underwriter: tx-sender
            }
        )
        (map-set customer-policies
            { customer: policyholder }
            {
                policy-ids: (unwrap-panic (as-max-len?
                    (append (default-to (list) (get policy-ids (map-get? customer-policies { customer: policyholder }))) policy-id)
                    u15))
            }
        )
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

(define-public (submit-claim (policy-id uint) (claimant principal) (amount uint) (incident-date uint) (description (string-ascii 500)))
    (let
        (
            (claim-id (var-get next-claim-id))
            (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: claimant,
                claim-amount: amount,
                incident-date: incident-date,
                description: description,
                status: "submitted",
                adjuster: none,
                settlement-amount: none,
                processed-at: none
            }
        )
        (map-set policy-claims
            { policy-id: policy-id }
            {
                claim-ids: (unwrap-panic (as-max-len?
                    (append (default-to (list) (get claim-ids (map-get? policy-claims { policy-id: policy-id }))) claim-id)
                    u10))
            }
        )
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
    )
)

(define-public (process-claim (claim-id uint) (adjuster principal) (settlement uint))
    (let
        (
            (claim (unwrap! (map-get? claims { claim-id: claim-id }) ERR_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set claims
            { claim-id: claim-id }
            (merge claim {
                status: "approved",
                adjuster: (some adjuster),
                settlement-amount: (some settlement),
                processed-at: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

(define-public (record-customer-engagement (customer principal) (interaction-type (string-ascii 50)) (satisfaction uint) (feedback (string-ascii 300)))
    (let
        (
            (engagement-id (var-get next-engagement-id))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= satisfaction u10) ERR_INVALID_STATUS)
        (map-set customer-engagements
            { engagement-id: engagement-id }
            {
                customer: customer,
                interaction-type: interaction-type,
                satisfaction-score: satisfaction,
                feedback: feedback,
                engagement-date: stacks-block-height,
                resolved: false
            }
        )
        (var-set next-engagement-id (+ engagement-id u1))
        (ok engagement-id)
    )
)

(define-public (generate-analytics (data-type (string-ascii 50)) (metrics (string-ascii 500)) (period uint) (insights (string-ascii 300)))
    (let
        (
            (analytics-id (var-get next-analytics-id))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set analytics-data
            { analytics-id: analytics-id }
            {
                data-type: data-type,
                metrics: metrics,
                calculation-period: period,
                generated-at: stacks-block-height,
                insights: insights
            }
        )
        (var-set next-analytics-id (+ analytics-id u1))
        (ok analytics-id)
    )
)

(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
    (let
        (
            (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set policies
            { policy-id: policy-id }
            (merge policy { status: new-status })
        )
        (ok true)
    )
)

(define-read-only (get-policy (policy-id uint))
    (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
    (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-customer-engagement (engagement-id uint))
    (map-get? customer-engagements { engagement-id: engagement-id })
)

(define-read-only (get-analytics (analytics-id uint))
    (map-get? analytics-data { analytics-id: analytics-id })
)

(define-read-only (get-customer-policies (customer principal))
    (default-to (list) (get policy-ids (map-get? customer-policies { customer: customer })))
)

(define-read-only (get-policy-claims (policy-id uint))
    (default-to (list) (get claim-ids (map-get? policy-claims { policy-id: policy-id })))
)
