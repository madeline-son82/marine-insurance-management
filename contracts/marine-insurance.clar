;; title: marine-insurance
;; Smart contract for managing marine insurance policies, cargo tracking, and claims processing

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-CARGO-NOT-FOUND (err u102))
(define-constant ERR-CLAIM-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))
(define-constant ERR-ALREADY-EXISTS (err u106))

;; Data vars
(define-data-var next-policy-id uint u1)
(define-data-var next-cargo-id uint u1)
(define-data-var next-claim-id uint u1)

;; Data maps

;; Policy structure
(define-map policies
    { policy-id: uint }
    {
        insured: principal,
        vessel-name: (string-ascii 100),
        cargo-value: uint,
        premium: uint,
        start-date: uint,
        end-date: uint,
        coverage-type: (string-ascii 50),
        active: bool
    }
)

;; Cargo tracking structure
(define-map cargo-records
    { cargo-id: uint }
    {
        policy-id: uint,
        description: (string-ascii 200),
        origin: (string-ascii 100),
        destination: (string-ascii 100),
        estimated-arrival: uint,
        status: (string-ascii 50),
        condition: (string-ascii 50),
        location: (string-ascii 100)
    }
)

;; Claims structure
(define-map claims
    { claim-id: uint }
    {
        policy-id: uint,
        cargo-id: uint,
        claimant: principal,
        incident-date: uint,
        damage-type: (string-ascii 100),
        estimated-loss: uint,
        status: (string-ascii 20),
        assessment-notes: (string-ascii 500)
    }
)

;; Public functions

;; Create a new marine insurance policy
(define-public (create-policy 
    (insured principal)
    (vessel-name (string-ascii 100))
    (cargo-value uint)
    (premium uint)
    (start-date uint)
    (end-date uint)
    (coverage-type (string-ascii 50))
)
    (let ((policy-id (var-get next-policy-id)))
        (if (>= (stx-get-balance tx-sender) premium)
            (begin
                (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
                (map-set policies 
                    { policy-id: policy-id }
                    {
                        insured: insured,
                        vessel-name: vessel-name,
                        cargo-value: cargo-value,
                        premium: premium,
                        start-date: start-date,
                        end-date: end-date,
                        coverage-type: coverage-type,
                        active: true
                    }
                )
                (var-set next-policy-id (+ policy-id u1))
                (ok policy-id)
            )
            ERR-INSUFFICIENT-PAYMENT
        )
    )
)

;; Register cargo for tracking
(define-public (register-cargo
    (policy-id uint)
    (description (string-ascii 200))
    (origin (string-ascii 100))
    (destination (string-ascii 100))
    (estimated-arrival uint)
)
    (let ((cargo-id (var-get next-cargo-id)))
        (if (and (is-some (map-get? policies { policy-id: policy-id }))
                 (or (is-contract-owner) (is-policy-holder policy-id)))
            (begin
                (map-set cargo-records
                    { cargo-id: cargo-id }
                    {
                        policy-id: policy-id,
                        description: description,
                        origin: origin,
                        destination: destination,
                        estimated-arrival: estimated-arrival,
                        status: "in-transit",
                        condition: "good",
                        location: origin
                    }
                )
                (var-set next-cargo-id (+ cargo-id u1))
                (ok cargo-id)
            )
            (if (is-none (map-get? policies { policy-id: policy-id }))
                ERR-POLICY-NOT-FOUND
                ERR-NOT-AUTHORIZED
            )
        )
    )
)

;; Update cargo status and location
(define-public (update-cargo-status
    (cargo-id uint)
    (new-status (string-ascii 50))
    (new-condition (string-ascii 50))
    (new-location (string-ascii 100))
)
    (match (map-get? cargo-records { cargo-id: cargo-id })
        cargo
        (if (or (is-contract-owner) (is-policy-holder (get policy-id cargo)))
            (begin
                (map-set cargo-records
                    { cargo-id: cargo-id }
                    (merge cargo {
                        status: new-status,
                        condition: new-condition,
                        location: new-location
                    })
                )
                (ok true)
            )
            ERR-NOT-AUTHORIZED
        )
        ERR-CARGO-NOT-FOUND
    )
)

;; File an insurance claim
(define-public (file-claim
    (policy-id uint)
    (cargo-id uint)
    (incident-date uint)
    (damage-type (string-ascii 100))
    (estimated-loss uint)
)
    (let ((claim-id (var-get next-claim-id)))
        (if (and (is-some (map-get? policies { policy-id: policy-id }))
                 (is-some (map-get? cargo-records { cargo-id: cargo-id }))
                 (is-policy-holder policy-id))
            (begin
                (map-set claims
                    { claim-id: claim-id }
                    {
                        policy-id: policy-id,
                        cargo-id: cargo-id,
                        claimant: tx-sender,
                        incident-date: incident-date,
                        damage-type: damage-type,
                        estimated-loss: estimated-loss,
                        status: "pending",
                        assessment-notes: ""
                    }
                )
                (var-set next-claim-id (+ claim-id u1))
                (ok claim-id)
            )
            ERR-NOT-AUTHORIZED
        )
    )
)

;; Process claim (approve/deny)
(define-public (process-claim
    (claim-id uint)
    (decision (string-ascii 20))
    (assessment-notes (string-ascii 500))
    (payout-amount uint)
)
    (if (is-contract-owner)
        (match (map-get? claims { claim-id: claim-id })
            claim
            (let ((claimant (get claimant claim)))
                (map-set claims
                    { claim-id: claim-id }
                    (merge claim {
                        status: decision,
                        assessment-notes: assessment-notes
                    })
                )
                (if (and (is-eq decision "approved") (> payout-amount u0))
                    (begin
                        (try! (as-contract (stx-transfer? payout-amount tx-sender claimant)))
                        (ok true)
                    )
                    (ok true)
                )
            )
            ERR-CLAIM-NOT-FOUND
        )
        ERR-NOT-AUTHORIZED
    )
)

;; Read only functions

;; Get policy details
(define-read-only (get-policy (policy-id uint))
    (map-get? policies { policy-id: policy-id })
)

;; Get cargo details
(define-read-only (get-cargo (cargo-id uint))
    (map-get? cargo-records { cargo-id: cargo-id })
)

;; Get claim details
(define-read-only (get-claim (claim-id uint))
    (map-get? claims { claim-id: claim-id })
)

;; Get contract balance
(define-read-only (get-contract-balance)
    (stx-get-balance (as-contract tx-sender))
)

;; Private functions

(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-policy-holder (policy-id uint))
    (match (map-get? policies { policy-id: policy-id })
        policy (is-eq tx-sender (get insured policy))
        false
    )
)
