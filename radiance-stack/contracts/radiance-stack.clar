;; Radiance Stack - Decentralized Performance Rights Ecosystem

;; This contract implements:
;;   - Performance DNA registration (creative work + provenance)
;;   - Rights ownership and transfer
;;   - Contextual royalty rate management
;;   - Revenue distribution via split tables
;;   - Creator Collectives (DAO-style pooling)

;; =============================================================================
;; CONSTANTS
;; =============================================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED       (err u100))
(define-constant ERR-NOT-FOUND            (err u101))
(define-constant ERR-ALREADY-EXISTS       (err u102))
(define-constant ERR-INVALID-PARAMS       (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS   (err u104))
(define-constant ERR-COLLECTIVE-FULL      (err u105))
(define-constant ERR-NOT-MEMBER           (err u106))
(define-constant ERR-ZERO-SHARES          (err u107))
(define-constant ERR-SHARES-OVERFLOW      (err u108))

;; Maximum collaborators per work
(define-constant MAX-COLLABORATORS u10)

;; Maximum members in a collective
(define-constant MAX-COLLECTIVE-MEMBERS u50)

;; Basis points denominator (100.00% = 10000)
(define-constant BASIS-POINTS u10000)

;; =============================================================================
;; DATA MAPS AND VARS
;; =============================================================================

;; Global counters
(define-data-var next-work-id uint u1)
(define-data-var next-collective-id uint u1)

;; ------------------------------------------------------------------
;; Genesis Layer: original work registration
;; ------------------------------------------------------------------
;; work-id -> work metadata
(define-map works
  { work-id: uint }
  {
    creator:          principal,
    title:            (string-ascii 256),
    content-hash:     (buff 32),       ;; SHA-256 of the creative artifact
    genesis-block:    uint,            ;; block height at registration
    genesis-timestamp: uint,           ;; burn-block-time at registration
    is-derivative:    bool,
    parent-work-id:   (optional uint), ;; set if derivative
    active:           bool
  }
)

;; ------------------------------------------------------------------
;; Resonance Layer: usage context and royalty rates
;; ------------------------------------------------------------------
;; (work-id, context) -> royalty rate in basis points
;; Contexts: "personal" | "commercial" | "broadcast" | "live"
(define-map royalty-rates
  { work-id: uint, context: (string-ascii 32) }
  { rate-bps: uint }   ;; e.g. 500 = 5.00%
)

;; ------------------------------------------------------------------
;; Distribution Layer: revenue split table
;; ------------------------------------------------------------------
;; work-id -> list of (recipient, share-bps)
;; shares must sum to BASIS-POINTS (10000)
(define-map revenue-splits
  { work-id: uint }
  {
    recipients: (list 10 principal),
    shares:     (list 10 uint)        ;; parallel list, same index = same collaborator
  }
)

;; Accumulated unclaimed balance per principal (in micro-STX)
(define-map balances
  { owner: principal }
  { amount: uint }
)

;; ------------------------------------------------------------------
;; Creator Collectives
;; ------------------------------------------------------------------
(define-map collectives
  { collective-id: uint }
  {
    name:        (string-ascii 128),
    founder:     principal,
    treasury:    uint,               ;; micro-STX held by collective
    member-count: uint,
    active:      bool
  }
)

(define-map collective-members
  { collective-id: uint, member: principal }
  { joined-block: uint }
)

;; =============================================================================
;; PRIVATE HELPERS
;; =============================================================================

(define-private (get-balance (who principal))
  (default-to u0
    (get amount (map-get? balances { owner: who })))
)

(define-private (add-to-balance (who principal) (amount uint))
  (map-set balances
    { owner: who }
    { amount: (+ (get-balance who) amount) })
)

;; Sum a list of uints (up to 10 elements)
(define-private (sum-list (lst (list 10 uint)))
  (fold + lst u0)
)

;; Zip parallel lists into a list of {recipient, share} tuples
(define-private (zip-splits
    (recipients (list 10 principal))
    (shares     (list 10 uint))
  )
  (let
    (
      (r0  (unwrap-panic (element-at recipients u0)))
      (r1  (element-at recipients u1))
      (r2  (element-at recipients u2))
      (r3  (element-at recipients u3))
      (r4  (element-at recipients u4))
      (r5  (element-at recipients u5))
      (r6  (element-at recipients u6))
      (r7  (element-at recipients u7))
      (r8  (element-at recipients u8))
      (r9  (element-at recipients u9))
      (s0  (unwrap-panic (element-at shares u0)))
      (s1  (element-at shares u1))
      (s2  (element-at shares u2))
      (s3  (element-at shares u3))
      (s4  (element-at shares u4))
      (s5  (element-at shares u5))
      (s6  (element-at shares u6))
      (s7  (element-at shares u7))
      (s8  (element-at shares u8))
      (s9  (element-at shares u9))
      ;; Build a list of only the entries that exist (index < len)
      (n   (len recipients))
    )
    (filter
      entry-active?
      (list
        { recipient: r0,                                        share: s0,                                        active: true }
        { recipient: (default-to r0 r1), share: (default-to u0 s1), active: (>= n u2) }
        { recipient: (default-to r0 r2), share: (default-to u0 s2), active: (>= n u3) }
        { recipient: (default-to r0 r3), share: (default-to u0 s3), active: (>= n u4) }
        { recipient: (default-to r0 r4), share: (default-to u0 s4), active: (>= n u5) }
        { recipient: (default-to r0 r5), share: (default-to u0 s5), active: (>= n u6) }
        { recipient: (default-to r0 r6), share: (default-to u0 s6), active: (>= n u7) }
        { recipient: (default-to r0 r7), share: (default-to u0 s7), active: (>= n u8) }
        { recipient: (default-to r0 r8), share: (default-to u0 s8), active: (>= n u9) }
        { recipient: (default-to r0 r9), share: (default-to u0 s9), active: (>= n u10) }
      )
    )
  )
)

(define-private (entry-active?
    (entry { recipient: principal, share: uint, active: bool })
  )
  (get active entry)
)

(define-private (credit-entry
    (entry     { recipient: principal, share: uint, active: bool })
    (pay-amount uint)
  )
  (begin
    (add-to-balance
      (get recipient entry)
      (/ (* pay-amount (get share entry)) BASIS-POINTS)
    )
    pay-amount
  )
)

;; =============================================================================
;; GENESIS LAYER: Work Registration
;; =============================================================================

;; Register an original creative work
(define-public (register-work
    (title         (string-ascii 256))
    (content-hash  (buff 32))
  )
  (let
    (
      (work-id (var-get next-work-id))
    )
    (map-set works
      { work-id: work-id }
      {
        creator:           tx-sender,
        title:             title,
        content-hash:      content-hash,
        genesis-block:     block-height,
        genesis-timestamp: burn-block-height,
        is-derivative:     false,
        parent-work-id:    none,
        active:            true
      }
    )
    (var-set next-work-id (+ work-id u1))
    (ok work-id)
  )
)

;; Register a derivative work that references a parent
(define-public (register-derivative
    (title         (string-ascii 256))
    (content-hash  (buff 32))
    (parent-id     uint)
  )
  (begin
    (asserts! (is-some (map-get? works { work-id: parent-id })) ERR-NOT-FOUND)
    (let
      (
        (work-id (var-get next-work-id))
      )
      (map-set works
        { work-id: work-id }
        {
          creator:           tx-sender,
          title:             title,
          content-hash:      content-hash,
          genesis-block:     block-height,
          genesis-timestamp: burn-block-height,
          is-derivative:     true,
          parent-work-id:    (some parent-id),
          active:            true
        }
      )
      (var-set next-work-id (+ work-id u1))
      (ok work-id)
    )
  )
)

;; Deactivate a work (only the original creator may do this)
(define-public (deactivate-work (work-id uint))
  (let
    (
      (work (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (map-set works
      { work-id: work-id }
      (merge work { active: false })
    )
    (ok true)
  )
)

;; =============================================================================
;; RESONANCE LAYER: Contextual Royalty Rates
;; =============================================================================

;; Set a royalty rate for a given usage context (creator only)
(define-public (set-royalty-rate
    (work-id  uint)
    (context  (string-ascii 32))
    (rate-bps uint)
  )
  (let
    (
      (work (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (asserts! (<= rate-bps BASIS-POINTS) ERR-INVALID-PARAMS)
    (map-set royalty-rates
      { work-id: work-id, context: context }
      { rate-bps: rate-bps }
    )
    (ok true)
  )
)

;; Read-only: get the royalty rate for a context (defaults to 0)
(define-read-only (get-royalty-rate (work-id uint) (context (string-ascii 32)))
  (default-to u0
    (get rate-bps
      (map-get? royalty-rates { work-id: work-id, context: context })))
)

;; =============================================================================
;; DISTRIBUTION LAYER: Revenue Splits and Payments
;; =============================================================================

;; Set the revenue split table for a work (creator only)
;; recipients and shares must be parallel lists of equal length
;; and shares must sum to exactly 10000 basis points
(define-public (set-revenue-split
    (work-id    uint)
    (recipients (list 10 principal))
    (shares     (list 10 uint))
  )
  (let
    (
      (work  (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND))
      (total (sum-list shares))
    )
    (asserts! (is-eq tx-sender (get creator work)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (len recipients) (len shares))  ERR-INVALID-PARAMS)
    (asserts! (> (len shares) u0)                    ERR-ZERO-SHARES)
    (asserts! (is-eq total BASIS-POINTS)             ERR-SHARES-OVERFLOW)
    (map-set revenue-splits
      { work-id: work-id }
      { recipients: recipients, shares: shares }
    )
    (ok true)
  )
)

;; Pay a royalty for a work usage.
;; The caller sends STX; the contract fans it out to each recipient
;; according to the split table. Any remainder stays in the contract
;; owner's balance (dust rounding).
(define-public (pay-royalty (work-id uint) (amount uint))
  (let
    (
      (work  (unwrap! (map-get? works { work-id: work-id }) ERR-NOT-FOUND))
      (split (unwrap! (map-get? revenue-splits { work-id: work-id }) ERR-NOT-FOUND))
    )
    (asserts! (get active work) ERR-NOT-FOUND)
    (asserts! (> amount u0)     ERR-INVALID-PARAMS)
    ;; Transfer STX from caller to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    ;; Credit each recipient proportionally via fold
    (fold credit-entry
      (zip-splits (get recipients split) (get shares split))
      amount
    )
    (ok true)
  )
)

;; Withdraw accrued balance
(define-public (withdraw)
  (let
    (
      (amount (get-balance tx-sender))
      (caller tx-sender)
    )
    (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
    (map-set balances { owner: caller } { amount: u0 })
    (try! (as-contract (stx-transfer? amount tx-sender caller)))
    (ok true)
  )
)

;; Read-only: check pending balance
(define-read-only (get-pending-balance (who principal))
  (get-balance who)
)

;; =============================================================================
;; CREATOR COLLECTIVES
;; =============================================================================

;; Found a new collective
(define-public (create-collective (name (string-ascii 128)))
  (let
    (
      (cid (var-get next-collective-id))
    )
    (map-set collectives
      { collective-id: cid }
      {
        name:         name,
        founder:      tx-sender,
        treasury:     u0,
        member-count: u1,
        active:       true
      }
    )
    (map-set collective-members
      { collective-id: cid, member: tx-sender }
      { joined-block: block-height }
    )
    (var-set next-collective-id (+ cid u1))
    (ok cid)
  )
)

;; Join an existing collective
(define-public (join-collective (collective-id uint))
  (let
    (
      (col (unwrap! (map-get? collectives { collective-id: collective-id }) ERR-NOT-FOUND))
    )
    (asserts! (get active col) ERR-NOT-FOUND)
    (asserts! (< (get member-count col) MAX-COLLECTIVE-MEMBERS) ERR-COLLECTIVE-FULL)
    (asserts!
      (is-none (map-get? collective-members { collective-id: collective-id, member: tx-sender }))
      ERR-ALREADY-EXISTS
    )
    (map-set collective-members
      { collective-id: collective-id, member: tx-sender }
      { joined-block: block-height }
    )
    (map-set collectives
      { collective-id: collective-id }
      (merge col { member-count: (+ (get member-count col) u1) })
    )
    (ok true)
  )
)

;; Contribute STX to a collective treasury
(define-public (fund-collective (collective-id uint) (amount uint))
  (let
    (
      (col (unwrap! (map-get? collectives { collective-id: collective-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-some (map-get? collective-members { collective-id: collective-id, member: tx-sender }))
      ERR-NOT-MEMBER)
    (asserts! (> amount u0) ERR-INVALID-PARAMS)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set collectives
      { collective-id: collective-id }
      (merge col { treasury: (+ (get treasury col) amount) })
    )
    (ok true)
  )
)

;; Founder withdraws from collective treasury
(define-public (withdraw-collective (collective-id uint) (amount uint))
  (let
    (
      (col (unwrap! (map-get? collectives { collective-id: collective-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get founder col)) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (get treasury col))       ERR-INSUFFICIENT-FUNDS)
    (let ((caller tx-sender))
      (map-set collectives
        { collective-id: collective-id }
        (merge col { treasury: (- (get treasury col) amount) })
      )
      (try! (as-contract (stx-transfer? amount tx-sender caller)))
      (ok true)
    )
  )
)

;; =============================================================================
;; READ-ONLY GETTERS
;; =============================================================================

(define-read-only (get-work (work-id uint))
  (map-get? works { work-id: work-id })
)

(define-read-only (get-revenue-split (work-id uint))
  (map-get? revenue-splits { work-id: work-id })
)

(define-read-only (get-collective (collective-id uint))
  (map-get? collectives { collective-id: collective-id })
)

(define-read-only (is-collective-member (collective-id uint) (who principal))
  (is-some (map-get? collective-members { collective-id: collective-id, member: who }))
)

(define-read-only (get-next-work-id)
  (var-get next-work-id)
)

(define-read-only (get-next-collective-id)
  (var-get next-collective-id)
)
