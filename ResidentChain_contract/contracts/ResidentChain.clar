;; title: ResidentChain
;; version: 1.0.0
;; summary: Tenant consensus protocol for building management decisions
;; description: A decentralized voting system for tenants to participate in building management decisions

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-proposal-not-found (err u104))
(define-constant err-proposal-expired (err u105))
(define-constant err-proposal-not-expired (err u106))
(define-constant err-invalid-quorum (err u107))
(define-constant err-insufficient-votes (err u108))

;; data vars
(define-data-var proposal-counter uint u0)
(define-data-var min-quorum-percentage uint u51) ;; 51% quorum by default

;; data maps
;; Map to track registered tenants
(define-map tenants principal bool)

;; Map to store tenant unit information
(define-map tenant-info principal {
    unit-number: (string-ascii 10),
    registered-at: uint
})

;; Map to store proposals
(define-map proposals uint {
    proposer: principal,
    title: (string-utf8 100),
    description: (string-utf8 500),
    created-at: uint,
    expires-at: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool,
    cancelled: bool
})

;; Map to track votes per proposal per tenant
(define-map votes {proposal-id: uint, voter: principal} {vote: bool, voted-at: uint})

;; public functions

;; Register a tenant (only owner can register tenants)
(define-public (register-tenant (tenant principal) (unit-number (string-ascii 10)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-none (map-get? tenants tenant)) err-already-registered)
        (map-set tenants tenant true)
        (map-set tenant-info tenant {
            unit-number: unit-number,
            registered-at: stacks-block-height
        })
        (ok true)
    )
)

;; Remove a tenant (only owner can remove tenants)
(define-public (remove-tenant (tenant principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? tenants tenant)) err-not-registered)
        (map-delete tenants tenant)
        (map-delete tenant-info tenant)
        (ok true)
    )
)

;; Create a new proposal (only registered tenants can propose)
(define-public (create-proposal
    (title (string-utf8 100))
    (description (string-utf8 500))
    (duration uint))
    (let
        (
            (proposal-id (+ (var-get proposal-counter) u1))
            (expires-at (+ stacks-block-height duration))
        )
        (asserts! (is-registered tx-sender) err-not-registered)
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            created-at: stacks-block-height,
            expires-at: expires-at,
            yes-votes: u0,
            no-votes: u0,
            executed: false,
            cancelled: false
        })
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

;; Vote on a proposal (only registered tenants can vote)
(define-public (vote-on-proposal (proposal-id uint) (vote-yes bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
            (has-voted (is-some (map-get? votes {proposal-id: proposal-id, voter: tx-sender})))
        )
        (asserts! (is-registered tx-sender) err-not-registered)
        (asserts! (not has-voted) err-already-voted)
        (asserts! (<= stacks-block-height (get expires-at proposal)) err-proposal-expired)
        (asserts! (not (get cancelled proposal)) err-proposal-expired)

        ;; Record the vote
        (map-set votes
            {proposal-id: proposal-id, voter: tx-sender}
            {vote: vote-yes, voted-at: stacks-block-height}
        )

        ;; Update vote counts
        (if vote-yes
            (map-set proposals proposal-id
                (merge proposal {yes-votes: (+ (get yes-votes proposal) u1)}))
            (map-set proposals proposal-id
                (merge proposal {no-votes: (+ (get no-votes proposal) u1)}))
        )
        (ok true)
    )
)

;; Execute a proposal (mark as executed if passed)
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
            (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
            (total-tenants (get-total-tenants))
            (quorum-met (>= (* total-votes u100) (* total-tenants (var-get min-quorum-percentage))))
            (proposal-passed (> (get yes-votes proposal) (get no-votes proposal)))
        )
        (asserts! (is-registered tx-sender) err-not-registered)
        (asserts! (> stacks-block-height (get expires-at proposal)) err-proposal-not-expired)
        (asserts! (not (get executed proposal)) err-proposal-expired)
        (asserts! (not (get cancelled proposal)) err-proposal-expired)
        (asserts! quorum-met err-insufficient-votes)
        (asserts! proposal-passed err-insufficient-votes)

        (map-set proposals proposal-id (merge proposal {executed: true}))
        (ok true)
    )
)

;; Cancel a proposal (only proposer or owner can cancel)
(define-public (cancel-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-proposal-not-found))
        )
        (asserts! (or
            (is-eq tx-sender (get proposer proposal))
            (is-eq tx-sender contract-owner)
        ) err-owner-only)
        (asserts! (not (get executed proposal)) err-proposal-expired)
        (asserts! (not (get cancelled proposal)) err-proposal-expired)

        (map-set proposals proposal-id (merge proposal {cancelled: true}))
        (ok true)
    )
)

;; Update minimum quorum percentage (only owner)
(define-public (set-min-quorum (new-quorum uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (and (> new-quorum u0) (<= new-quorum u100)) err-invalid-quorum)
        (var-set min-quorum-percentage new-quorum)
        (ok true)
    )
)

;; read only functions

;; Check if a principal is a registered tenant
(define-read-only (is-registered (tenant principal))
    (default-to false (map-get? tenants tenant))
)

;; Get tenant information
(define-read-only (get-tenant-info (tenant principal))
    (map-get? tenant-info tenant)
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Get vote information for a specific tenant on a specific proposal
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (map-get? votes {proposal-id: proposal-id, voter: voter})
)

;; Get current proposal counter
(define-read-only (get-proposal-counter)
    (var-get proposal-counter)
)

;; Get minimum quorum percentage
(define-read-only (get-min-quorum)
    (var-get min-quorum-percentage)
)

;; Check if proposal has met quorum
(define-read-only (has-met-quorum (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (let
                (
                    (total-votes (+ (get yes-votes proposal) (get no-votes proposal)))
                    (total-tenants (get-total-tenants))
                )
                (>= (* total-votes u100) (* total-tenants (var-get min-quorum-percentage)))
            )
        false
    )
)

;; Check if proposal has passed
(define-read-only (has-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (and
                (> (get yes-votes proposal) (get no-votes proposal))
                (has-met-quorum proposal-id)
            )
        false
    )
)

;; Get proposal results
(define-read-only (get-proposal-results (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
            (ok {
                yes-votes: (get yes-votes proposal),
                no-votes: (get no-votes proposal),
                total-votes: (+ (get yes-votes proposal) (get no-votes proposal)),
                passed: (has-proposal-passed proposal-id),
                quorum-met: (has-met-quorum proposal-id),
                executed: (get executed proposal),
                cancelled: (get cancelled proposal)
            })
        err-proposal-not-found
    )
)

;; private functions

;; Helper function to count total registered tenants
;; Note: This is a simplified implementation. In production, you might want to maintain a counter.
(define-private (get-total-tenants)
    ;; This is a placeholder that returns a minimum of 1 to avoid division by zero
    ;; In a real implementation, you would maintain a counter of registered tenants
    u1
)
