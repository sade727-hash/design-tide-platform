;; DesignTide - Collaborative Writing Platform
;; A smart contract for managing collaborative content creation and revenue distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-percentage (err u104))
(define-constant err-insufficient-funds (err u105))

;; Data Variables
(define-data-var project-nonce uint u0)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Data Maps
;; Projects (Story Seeds)
(define-map projects
    { project-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        content-hash: (string-ascii 64), ;; IPFS hash
        total-contributions: uint,
        total-revenue: uint,
        is-active: bool,
        created-at: uint
    }
)

;; Contributions
(define-map contributions
    { project-id: uint, contributor: principal }
    {
        word-count: uint,
        structural-changes: uint,
        character-development: uint,
        peer-review-score: uint,
        contribution-weight: uint,
        total-earned: uint
    }
)

;; Revenue Distribution
(define-map pending-distributions
    { project-id: uint }
    { amount: uint }
)

;; Read-only functions

;; Get project details
(define-read-only (get-project (project-id uint))
    (map-get? projects { project-id: project-id })
)

;; Get contributor details
(define-read-only (get-contribution (project-id uint) (contributor principal))
    (map-get? contributions { project-id: project-id, contributor: contributor })
)

;; Calculate contribution percentage
(define-read-only (calculate-contribution-percentage (project-id uint) (contributor principal))
    (let
        (
            (project (unwrap! (get-project project-id) (err err-not-found)))
            (contribution (unwrap! (get-contribution project-id contributor) (err err-not-found)))
            (total-weight (get total-contributions project))
            (contributor-weight (get contribution-weight contribution))
        )
        (if (is-eq total-weight u0)
            (ok u0)
            (ok (/ (* contributor-weight u10000) total-weight)) ;; Returns basis points (100 = 1%)
        )
    )
)

;; Get pending distribution for project
(define-read-only (get-pending-distribution (project-id uint))
    (default-to { amount: u0 } (map-get? pending-distributions { project-id: project-id }))
)

;; Public functions

;; Create a new project (Story Seed)
(define-public (create-project (title (string-ascii 100)) (content-hash (string-ascii 64)))
    (let
        (
            (new-project-id (+ (var-get project-nonce) u1))
        )
        (map-set projects
            { project-id: new-project-id }
            {
                creator: tx-sender,
                title: title,
                content-hash: content-hash,
                total-contributions: u0,
                total-revenue: u0,
                is-active: true,
                created-at: block-height
            }
        )
        (var-set project-nonce new-project-id)
        (ok new-project-id)
    )
)

;; Add or update contribution
(define-public (record-contribution 
    (project-id uint)
    (word-count uint)
    (structural-changes uint)
    (character-development uint)
    (peer-review-score uint))
    (let
        (
            (project (unwrap! (get-project project-id) err-not-found))
            (existing-contribution (default-to 
                { word-count: u0, structural-changes: u0, character-development: u0, 
                  peer-review-score: u0, contribution-weight: u0, total-earned: u0 }
                (get-contribution project-id tx-sender)))
            (new-word-count (+ (get word-count existing-contribution) word-count))
            (new-structural (+ (get structural-changes existing-contribution) structural-changes))
            (new-character (+ (get character-development existing-contribution) character-development))
            (new-peer-score (+ (get peer-review-score existing-contribution) peer-review-score))
            ;; Calculate weight: word-count * 1 + structural * 2 + character * 3 + peer-review * 5
            (new-weight (+ 
                new-word-count
                (* new-structural u2)
                (* new-character u3)
                (* new-peer-score u5)
            ))
            (old-total-weight (get total-contributions project))
            (old-contributor-weight (get contribution-weight existing-contribution))
            (new-total-weight (+ (- old-total-weight old-contributor-weight) new-weight))
        )
        (asserts! (get is-active project) err-unauthorized)
        (map-set contributions
            { project-id: project-id, contributor: tx-sender }
            {
                word-count: new-word-count,
                structural-changes: new-structural,
                character-development: new-character,
                peer-review-score: new-peer-score,
                contribution-weight: new-weight,
                total-earned: (get total-earned existing-contribution)
            }
        )
        (map-set projects
            { project-id: project-id }
            (merge project { total-contributions: new-total-weight })
        )
        (ok new-weight)
    )
)

;; Add revenue to project
(define-public (add-revenue (project-id uint) (amount uint))
    (let
        (
            (project (unwrap! (get-project project-id) err-not-found))
            (platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
            (distributable-amount (- amount platform-fee))
            (current-pending (get amount (get-pending-distribution project-id)))
        )
        (asserts! (> amount u0) err-insufficient-funds)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (map-set pending-distributions
            { project-id: project-id }
            { amount: (+ current-pending distributable-amount) }
        )
        (map-set projects
            { project-id: project-id }
            (merge project { total-revenue: (+ (get total-revenue project) amount) })
        )
        (ok distributable-amount)
    )
)

;; Claim earnings for a contributor
(define-public (claim-earnings (project-id uint))
    (let
        (
            (project (unwrap! (get-project project-id) err-not-found))
            (contribution (unwrap! (get-contribution project-id tx-sender) err-not-found))
            (pending (get-pending-distribution project-id))
            (total-weight (get total-contributions project))
            (contributor-weight (get contribution-weight contribution))
            (contributor-share (if (is-eq total-weight u0)
                u0
                (/ (* (get amount pending) contributor-weight) total-weight)
            ))
        )
        (asserts! (> contributor-share u0) err-insufficient-funds)
        (try! (as-contract (stx-transfer? contributor-share tx-sender tx-sender)))
        (map-set contributions
            { project-id: project-id, contributor: tx-sender }
            (merge contribution { total-earned: (+ (get total-earned contribution) contributor-share) })
        )
        (map-set pending-distributions
            { project-id: project-id }
            { amount: (- (get amount pending) contributor-share) }
        )
        (ok contributor-share)
    )
)

;; Update content hash (for version updates)
(define-public (update-content-hash (project-id uint) (new-hash (string-ascii 64)))
    (let
        (
            (project (unwrap! (get-project project-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
        (map-set projects
            { project-id: project-id }
            (merge project { content-hash: new-hash })
        )
        (ok true)
    )
)

;; Toggle project active status
(define-public (toggle-project-status (project-id uint))
    (let
        (
            (project (unwrap! (get-project project-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
        (map-set projects
            { project-id: project-id }
            (merge project { is-active: (not (get is-active project)) })
        )
        (ok true)
    )
)

;; Admin function to update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u20) err-invalid-percentage) ;; Max 20% fee
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)