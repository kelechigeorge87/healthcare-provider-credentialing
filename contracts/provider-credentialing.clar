;; Healthcare Provider Credentialing Smart Contract
;; Verify medical credentials, track certifications, and manage provider networks

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-AUTHORIZED (err u103))
(define-constant ERR-EXPIRED-CREDENTIAL (err u104))
(define-constant ERR-INVALID-STATUS (err u105))

;; Provider Status Constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-VERIFIED u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-SUSPENDED u3)
(define-constant STATUS-REVOKED u4)

;; Provider Type Constants
(define-constant PROVIDER-DOCTOR u1)
(define-constant PROVIDER-NURSE u2)
(define-constant PROVIDER-SPECIALIST u3)
(define-constant PROVIDER-THERAPIST u4)

;; Data Variables
(define-data-var provider-counter uint u0)
(define-data-var network-counter uint u0)

;; Data Maps
(define-map providers
    { provider-id: uint }
    {
        provider-principal: principal,
        provider-type: uint,
        full-name: (string-ascii 128),
        license-number: (string-ascii 32),
        license-expiry: uint,
        specializations: (list 5 (string-ascii 64)),
        education: (string-ascii 256),
        board-certifications: (list 3 (string-ascii 128)),
        status: uint,
        registration-date: uint,
        last-verification: uint,
        performance-score: uint
    }
)

(define-map provider-networks
    { network-id: uint }
    {
        network-name: (string-ascii 128),
        network-admin: principal,
        network-type: (string-ascii 64),
        member-count: uint,
        active: bool,
        creation-date: uint
    }
)

(define-map network-memberships
    { provider-id: uint, network-id: uint }
    {
        joined-date: uint,
        member-status: uint,
        access-level: uint
    }
)

(define-map credential-verifications
    { provider-id: uint, verifier: principal }
    {
        verification-date: uint,
        verification-type: (string-ascii 64),
        verified: bool,
        notes: (string-ascii 256)
    }
)

(define-map authorized-verifiers principal bool)
(define-map network-admins principal bool)

;; Authorization functions
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (ok (map-set authorized-verifiers verifier true))
    )
)

(define-public (add-network-admin (admin principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (ok (map-set network-admins admin true))
    )
)

;; Helper functions
(define-private (increment-provider-counter)
    (let ((current (var-get provider-counter)))
        (var-set provider-counter (+ current u1))
        (+ current u1)
    )
)

(define-private (increment-network-counter)
    (let ((current (var-get network-counter)))
        (var-set network-counter (+ current u1))
        (+ current u1)
    )
)

;; Provider Registration
(define-public (register-provider
    (provider-type uint)
    (full-name (string-ascii 128))
    (license-number (string-ascii 32))
    (license-expiry uint)
    (education (string-ascii 256))
    (specializations (list 5 (string-ascii 64)))
    (board-certifications (list 3 (string-ascii 128))))
    (let ((provider-id (increment-provider-counter)))
        (asserts! (<= provider-type PROVIDER-THERAPIST) ERR-NOT-FOUND)
        (asserts! (> license-expiry stacks-block-height) ERR-EXPIRED-CREDENTIAL)
        
        (map-set providers
            { provider-id: provider-id }
            {
                provider-principal: tx-sender,
                provider-type: provider-type,
                full-name: full-name,
                license-number: license-number,
                license-expiry: license-expiry,
                specializations: specializations,
                education: education,
                board-certifications: board-certifications,
                status: STATUS-PENDING,
                registration-date: stacks-block-height,
                last-verification: u0,
                performance-score: u100
            }
        )
        (ok provider-id)
    )
)

;; Credential Verification
(define-public (verify-provider-credentials
    (provider-id uint)
    (verification-type (string-ascii 64))
    (verified bool)
    (notes (string-ascii 256)))
    (let ((provider (unwrap! (map-get? providers { provider-id: provider-id }) ERR-NOT-FOUND)))
        (asserts! (default-to false (map-get? authorized-verifiers tx-sender)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status provider) STATUS-PENDING) ERR-INVALID-STATUS)
        
        (map-set credential-verifications
            { provider-id: provider-id, verifier: tx-sender }
            {
                verification-date: stacks-block-height,
                verification-type: verification-type,
                verified: verified,
                notes: notes
            }
        )
        
        (if verified
            (map-set providers
                { provider-id: provider-id }
                (merge provider {
                    status: STATUS-VERIFIED,
                    last-verification: stacks-block-height
                })
            )
            (map-set providers
                { provider-id: provider-id }
                (merge provider { status: STATUS-SUSPENDED })
            )
        )
        (ok verified)
    )
)

;; Network Management
(define-public (create-provider-network
    (network-name (string-ascii 128))
    (network-type (string-ascii 64)))
    (let ((network-id (increment-network-counter)))
        (asserts! (default-to false (map-get? network-admins tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set provider-networks
            { network-id: network-id }
            {
                network-name: network-name,
                network-admin: tx-sender,
                network-type: network-type,
                member-count: u0,
                active: true,
                creation-date: stacks-block-height
            }
        )
        (ok network-id)
    )
)

;; Add Provider to Network
(define-public (add-provider-to-network (provider-id uint) (network-id uint) (access-level uint))
    (let ((provider (unwrap! (map-get? providers { provider-id: provider-id }) ERR-NOT-FOUND))
          (network (unwrap! (map-get? provider-networks { network-id: network-id }) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get network-admin network)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status provider) STATUS-VERIFIED) ERR-INVALID-STATUS)
        
        (map-set network-memberships
            { provider-id: provider-id, network-id: network-id }
            {
                joined-date: stacks-block-height,
                member-status: STATUS-ACTIVE,
                access-level: access-level
            }
        )
        
        (map-set provider-networks
            { network-id: network-id }
            (merge network { member-count: (+ (get member-count network) u1) })
        )
        
        (map-set providers
            { provider-id: provider-id }
            (merge provider { status: STATUS-ACTIVE })
        )
        (ok true)
    )
)

;; Update Performance Score
(define-public (update-performance-score (provider-id uint) (new-score uint))
    (let ((provider (unwrap! (map-get? providers { provider-id: provider-id }) ERR-NOT-FOUND)))
        (asserts! (default-to false (map-get? authorized-verifiers tx-sender)) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-score u100) ERR-INVALID-STATUS)
        
        (map-set providers
            { provider-id: provider-id }
            (merge provider { performance-score: new-score })
        )
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-provider (provider-id uint))
    (map-get? providers { provider-id: provider-id })
)

(define-read-only (get-provider-network (network-id uint))
    (map-get? provider-networks { network-id: network-id })
)

(define-read-only (get-network-membership (provider-id uint) (network-id uint))
    (map-get? network-memberships { provider-id: provider-id, network-id: network-id })
)

(define-read-only (get-credential-verification (provider-id uint) (verifier principal))
    (map-get? credential-verifications { provider-id: provider-id, verifier: verifier })
)

(define-read-only (is-provider-active (provider-id uint))
    (match (map-get? providers { provider-id: provider-id })
        provider (and
            (is-eq (get status provider) STATUS-ACTIVE)
            (> (get license-expiry provider) stacks-block-height)
        )
        false
    )
)

(define-read-only (get-provider-count)
    (var-get provider-counter)
)

(define-read-only (get-network-count)
    (var-get network-counter)
)

;; title: provider-credentialing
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

