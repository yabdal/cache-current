;; CacheCurrent - Temporal State Synchronization Protocol
;; A simplified implementation for Stacks blockchain

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-stake (err u101))
(define-constant err-validator-exists (err u102))
(define-constant err-validator-not-found (err u103))
(define-constant err-invalid-snapshot (err u104))
(define-constant err-unauthorized (err u105))

;; Minimum stake required to become a validator (1000 STX)
(define-constant min-validator-stake u1000000000)

;; Data Variables
(define-data-var snapshot-counter uint u0)
(define-data-var total-staked uint u0)

;; Data Maps
(define-map validators
    principal
    {
        stake: uint,
        accuracy-score: uint,
        total-snapshots: uint,
        is-active: bool
    }
)

(define-map temporal-snapshots
    uint
    {
        validator: principal,
        block-height: uint,
        state-hash: (buff 32),
        source-chain: (string-ascii 20),
        timestamp: uint,
        verified: bool
    }
)

(define-map cross-chain-state
    (string-ascii 50) ;; state-key
    {
        value: (buff 256),
        last-updated: uint,
        snapshot-id: uint
    }
)

;; Read-only functions
(define-read-only (get-validator (validator principal))
    (map-get? validators validator)
)

(define-read-only (get-snapshot (snapshot-id uint))
    (map-get? temporal-snapshots snapshot-id)
)

(define-read-only (get-state (state-key (string-ascii 50)))
    (map-get? cross-chain-state state-key)
)

(define-read-only (get-total-staked)
    (ok (var-get total-staked))
)

(define-read-only (get-snapshot-count)
    (ok (var-get snapshot-counter))
)

(define-read-only (is-validator-active (validator principal))
    (match (map-get? validators validator)
        validator-data (ok (get is-active validator-data))
        (ok false)
    )
)

;; Public functions

;; Register as a validator by staking tokens
(define-public (register-validator (stake-amount uint))
    (let
        (
            (validator tx-sender)
            (existing-validator (map-get? validators validator))
        )
        (asserts! (is-none existing-validator) err-validator-exists)
        (asserts! (>= stake-amount min-validator-stake) err-insufficient-stake)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? stake-amount validator (as-contract tx-sender)))
        
        ;; Register validator
        (map-set validators validator {
            stake: stake-amount,
            accuracy-score: u100,
            total-snapshots: u0,
            is-active: true
        })
        
        ;; Update total staked
        (var-set total-staked (+ (var-get total-staked) stake-amount))
        
        (ok true)
    )
)

;; Submit a temporal snapshot of cross-chain state
(define-public (submit-snapshot 
    (state-hash (buff 32))
    (source-chain (string-ascii 20))
)
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-validator-not-found))
            (snapshot-id (+ (var-get snapshot-counter) u1))
        )
        (asserts! (get is-active validator-data) err-unauthorized)
        
        ;; Create snapshot
        (map-set temporal-snapshots snapshot-id {
            validator: validator,
            block-height: block-height,
            state-hash: state-hash,
            source-chain: source-chain,
            timestamp: block-height,
            verified: false
        })
        
        ;; Update validator stats
        (map-set validators validator
            (merge validator-data {
                total-snapshots: (+ (get total-snapshots validator-data) u1)
            })
        )
        
        ;; Increment counter
        (var-set snapshot-counter snapshot-id)
        
        (ok snapshot-id)
    )
)

;; Update cross-chain state from a verified snapshot
(define-public (update-state
    (state-key (string-ascii 50))
    (value (buff 256))
    (snapshot-id uint)
)
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-validator-not-found))
            (snapshot (unwrap! (map-get? temporal-snapshots snapshot-id) err-invalid-snapshot))
        )
        (asserts! (get is-active validator-data) err-unauthorized)
        (asserts! (is-eq (get validator snapshot) validator) err-unauthorized)
        
        ;; Update state
        (map-set cross-chain-state state-key {
            value: value,
            last-updated: block-height,
            snapshot-id: snapshot-id
        })
        
        (ok true)
    )
)

;; Verify a snapshot (simplified - in production would use ZK proofs)
(define-public (verify-snapshot (snapshot-id uint))
    (let
        (
            (snapshot (unwrap! (map-get? temporal-snapshots snapshot-id) err-invalid-snapshot))
            (validator (get validator snapshot))
            (validator-data (unwrap! (map-get? validators validator) err-validator-not-found))
        )
        ;; Only contract owner can verify (simplified governance)
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        ;; Mark snapshot as verified
        (map-set temporal-snapshots snapshot-id
            (merge snapshot { verified: true })
        )
        
        ;; Increase validator accuracy score
        (map-set validators validator
            (merge validator-data {
                accuracy-score: (+ (get accuracy-score validator-data) u10)
            })
        )
        
        (ok true)
    )
)

;; Increase validator stake
(define-public (increase-stake (additional-stake uint))
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-validator-not-found))
        )
        ;; Transfer additional stake
        (try! (stx-transfer? additional-stake validator (as-contract tx-sender)))
        
        ;; Update stake
        (map-set validators validator
            (merge validator-data {
                stake: (+ (get stake validator-data) additional-stake)
            })
        )
        
        ;; Update total staked
        (var-set total-staked (+ (var-get total-staked) additional-stake))
        
        (ok true)
    )
)

;; Deactivate validator (keeps stake locked)
(define-public (deactivate-validator)
    (let
        (
            (validator tx-sender)
            (validator-data (unwrap! (map-get? validators validator) err-validator-not-found))
        )
        (map-set validators validator
            (merge validator-data { is-active: false })
        )
        
        (ok true)
    )
)

;; Initialize contract
(begin
    (var-set snapshot-counter u0)
    (var-set total-staked u0)
)