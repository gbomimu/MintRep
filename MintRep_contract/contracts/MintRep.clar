;; title: MintRep
;; version: 1.0.0
;; summary: NFT creator authenticity tracking with royalty compliance and metadata quality verification oracles
;; description: A Clarity smart contract on the Stacks blockchain that allows verified NFT creators
;;              to mint tokens with on-chain royalty enforcement and trusted oracle-submitted
;;              metadata quality scores that feed into a creator reputation system.

;; ============================================================
;; Token Definition  (SIP-009 non-fungible token)
;; ============================================================
(define-non-fungible-token mintrep-nft uint)

;; ============================================================
;; Constants
;; ============================================================
(define-constant CONTRACT-OWNER tx-sender)

;; Royalty ceiling: 2 500 basis-points = 25 %
(define-constant MAX-ROYALTY-BPS u2500)

;; Quality score range accepted from oracles
(define-constant MAX-QUALITY-SCORE u100)

;; Minimum URI length enforced at mint time
(define-constant MIN-URI-LENGTH u10)

;; ---- Error codes ----
(define-constant ERR-NOT-OWNER            (err u100))
(define-constant ERR-NOT-AUTHORIZED       (err u101))
(define-constant ERR-ALREADY-REGISTERED   (err u102))
(define-constant ERR-NOT-REGISTERED       (err u103))
(define-constant ERR-NOT-VERIFIED-CREATOR (err u104))
(define-constant ERR-INVALID-ROYALTY      (err u105))
(define-constant ERR-INVALID-TOKEN        (err u106))
(define-constant ERR-NOT-TOKEN-OWNER      (err u107))
(define-constant ERR-INVALID-METADATA     (err u108))
(define-constant ERR-INVALID-QUALITY      (err u109))
(define-constant ERR-NOT-ORACLE           (err u110))
(define-constant ERR-ALREADY-ORACLE       (err u111))
(define-constant ERR-ZERO-ROYALTY-AMOUNT  (err u112))
(define-constant ERR-SELF-TRANSFER        (err u113))

;; ============================================================
;; Data Variables
;; ============================================================

;; Monotonically increasing token counter
(define-data-var last-token-id uint u0)

;; ============================================================
;; Data Maps
;; ============================================================

;; Creator registry: principal -> profile
(define-map creators principal
  {
    verified:         bool,
    reputation-score: uint,   ;; 0-1 000  (weighted average of oracle scores * 10)
    total-mints:      uint,
    registered-at:    uint    ;; Stacks block height
  }
)

;; Per-token metadata record
(define-map token-metadata uint
  {
    uri:              (string-ascii 256),
    creator:          principal,
    royalty-bps:      uint,   ;; basis-points  (100 = 1 %)
    quality-score:    uint,   ;; 0-100, written by an approved oracle
    quality-verified: bool,
    minted-at:        uint    ;; Stacks block height
  }
)

;; Approved metadata-quality oracles
(define-map oracles principal
  {
    active:             bool,
    verifications-done: uint
  }
)

;; Cumulative royalties earned per creator (micro-STX)
(define-map creator-royalties-earned principal uint)

;; ============================================================
;; Private Helper Functions
;; ============================================================

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (creator-exists (user principal))
  (is-some (map-get? creators user))
)

(define-private (creator-is-verified (user principal))
  (match (map-get? creators user)
    data (get verified data)
    false
  )
)

(define-private (oracle-is-active (user principal))
  (match (map-get? oracles user)
    data (get active data)
    false
  )
)

;; Atomically bump and return the next token-id
(define-private (next-token-id)
  (let ((new-id (+ (var-get last-token-id) u1)))
    (var-set last-token-id new-id)
    new-id
  )
)

;; Accumulate royalty earnings for a creator
(define-private (record-royalty (creator principal) (amount uint))
  (let ((prev (default-to u0 (map-get? creator-royalties-earned creator))))
    (map-set creator-royalties-earned creator (+ prev amount))
  )
)

;; Blend an oracle score into a creator's reputation.
;; Formula: new_rep = ((current_rep * 3) + (score * 10)) / 4  ->  capped at 1 000
(define-private (blend-reputation (creator principal) (score uint))
  (match (map-get? creators creator)
    data
      (let
        (
          (raw (/ (+ (* (get reputation-score data) u3) (* score u10)) u4))
          (capped (if (> raw u1000) u1000 raw))
        )
        (map-set creators creator (merge data { reputation-score: capped }))
      )
    false
  )
)

;; ============================================================
;; Public Functions
;; ============================================================

;; ------------------------------------------------------------------
;; Creator self-registers (starts unverified)
;; ------------------------------------------------------------------
(define-public (register-creator)
  (let ((caller tx-sender))
    (asserts! (not (creator-exists caller)) ERR-ALREADY-REGISTERED)
    (map-set creators caller
      {
        verified:         false,
        reputation-score: u0,
        total-mints:      u0,
        registered-at:    stacks-block-height
      }
    )
    (ok true)
  )
)

;; ------------------------------------------------------------------
;; Contract owner grants creator verification
;; ------------------------------------------------------------------
(define-public (verify-creator (creator principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-OWNER)
    (asserts! (creator-exists creator) ERR-NOT-REGISTERED)
    (match (map-get? creators creator)
      data
        (begin
          (map-set creators creator (merge data { verified: true }))
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; ------------------------------------------------------------------
;; Contract owner revokes creator verification
;; ------------------------------------------------------------------
(define-public (revoke-creator (creator principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-OWNER)
    (asserts! (creator-exists creator) ERR-NOT-REGISTERED)
    (match (map-get? creators creator)
      data
        (begin
          (map-set creators creator (merge data { verified: false }))
          (ok true)
        )
      ERR-NOT-REGISTERED
    )
  )
)

;; ------------------------------------------------------------------
;; Verified creator mints a new NFT
;; uri         - metadata URI (min 10 chars, e.g. "ipfs://...")
;; royalty-bps - royalty in basis-points, max 2 500 (25 %)
;; Returns the newly minted token-id
;; ------------------------------------------------------------------
(define-public (mint-nft (uri (string-ascii 256)) (royalty-bps uint))
  (let
    (
      (caller   tx-sender)
      (token-id (next-token-id))
    )
    (asserts! (creator-is-verified caller) ERR-NOT-VERIFIED-CREATOR)
    (asserts! (<= royalty-bps MAX-ROYALTY-BPS) ERR-INVALID-ROYALTY)
    (asserts! (>= (len uri) MIN-URI-LENGTH) ERR-INVALID-METADATA)
    (try! (nft-mint? mintrep-nft token-id caller))
    (map-set token-metadata token-id
      {
        uri:              uri,
        creator:          caller,
        royalty-bps:      royalty-bps,
        quality-score:    u0,
        quality-verified: false,
        minted-at:        stacks-block-height
      }
    )
    (match (map-get? creators caller)
      data
        (map-set creators caller
          (merge data { total-mints: (+ (get total-mints data) u1) })
        )
      false
    )
    (ok token-id)
  )
)

;; ------------------------------------------------------------------
;; SIP-009-compatible transfer
;; ------------------------------------------------------------------
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (not (is-eq sender recipient)) ERR-SELF-TRANSFER)
    (asserts! (is-eq tx-sender sender) ERR-NOT-TOKEN-OWNER)
    (asserts! (is-some (map-get? token-metadata token-id)) ERR-INVALID-TOKEN)
    (try! (nft-transfer? mintrep-nft token-id sender recipient))
    (ok true)
  )
)

;; ------------------------------------------------------------------
;; Contract owner adds (or re-activates) a metadata-quality oracle
;; ------------------------------------------------------------------
(define-public (add-oracle (oracle principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-OWNER)
    (asserts! (not (oracle-is-active oracle)) ERR-ALREADY-ORACLE)
    (map-set oracles oracle
      {
        active: true,
        verifications-done:
          (match (map-get? oracles oracle)
            data (get verifications-done data)
            u0
          )
      }
    )
    (ok true)
  )
)

;; ------------------------------------------------------------------
;; Contract owner deactivates an oracle
;; ------------------------------------------------------------------
(define-public (remove-oracle (oracle principal))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-OWNER)
    (asserts! (oracle-is-active oracle) ERR-NOT-ORACLE)
    (match (map-get? oracles oracle)
      data
        (begin
          (map-set oracles oracle (merge data { active: false }))
          (ok true)
        )
      ERR-NOT-ORACLE
    )
  )
)

;; ------------------------------------------------------------------
;; Active oracle submits a metadata quality score (0-100) for a token.
;; This also updates the creator's on-chain reputation score.
;; ------------------------------------------------------------------
(define-public (submit-quality-score (token-id uint) (score uint))
  (let ((caller tx-sender))
    (asserts! (oracle-is-active caller) ERR-NOT-ORACLE)
    (asserts! (<= score MAX-QUALITY-SCORE) ERR-INVALID-QUALITY)
    (match (map-get? token-metadata token-id)
      metadata
        (let ((creator (get creator metadata)))
          (map-set token-metadata token-id
            (merge metadata { quality-score: score, quality-verified: true })
          )
          (match (map-get? oracles caller)
            oracle-data
              (map-set oracles caller
                (merge oracle-data
                  { verifications-done: (+ (get verifications-done oracle-data) u1) }
                )
              )
            false
          )
          (blend-reputation creator score)
          (ok true)
        )
      ERR-INVALID-TOKEN
    )
  )
)

;; ------------------------------------------------------------------
;; Pay royalty to the original creator upon a marketplace sale.
;; Caller provides the gross sale-amount in micro-STX; the contract
;; calculates the royalty slice and forwards it to the creator.
;; Returns the actual royalty amount transferred.
;; ------------------------------------------------------------------
(define-public (pay-royalty (token-id uint) (sale-amount uint))
  (let ((caller tx-sender))
    (match (map-get? token-metadata token-id)
      metadata
        (let
          (
            (creator        (get creator metadata))
            (royalty-bps    (get royalty-bps metadata))
            (royalty-amount (/ (* sale-amount royalty-bps) u10000))
          )
          (asserts! (> royalty-amount u0) ERR-ZERO-ROYALTY-AMOUNT)
          (try! (stx-transfer? royalty-amount caller creator))
          (record-royalty creator royalty-amount)
          (ok royalty-amount)
        )
      ERR-INVALID-TOKEN
    )
  )
)

;; ------------------------------------------------------------------
;; Original creator updates the token's metadata URI.
;; Quality score and verified flag are reset to require re-evaluation.
;; ------------------------------------------------------------------
(define-public (update-token-uri (token-id uint) (new-uri (string-ascii 256)))
  (let ((caller tx-sender))
    (asserts! (>= (len new-uri) MIN-URI-LENGTH) ERR-INVALID-METADATA)
    (match (map-get? token-metadata token-id)
      metadata
        (begin
          (asserts! (is-eq caller (get creator metadata)) ERR-NOT-AUTHORIZED)
          (map-set token-metadata token-id
            (merge metadata
              {
                uri:              new-uri,
                quality-score:    u0,
                quality-verified: false
              }
            )
          )
          (ok true)
        )
      ERR-INVALID-TOKEN
    )
  )
)

;; ============================================================
;; Read-Only Functions
;; ============================================================

;; SIP-009: last minted token-id
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

;; SIP-009: metadata URI for a token
(define-read-only (get-token-uri (token-id uint))
  (match (map-get? token-metadata token-id)
    metadata (ok (some (get uri metadata)))
    (ok none)
  )
)

;; SIP-009: current owner of a token
(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? mintrep-nft token-id))
)

;; Full creator profile
(define-read-only (get-creator-info (creator principal))
  (map-get? creators creator)
)

;; Full metadata record for a token
(define-read-only (get-token-metadata (token-id uint))
  (map-get? token-metadata token-id)
)

;; Royalty details for a token
(define-read-only (get-royalty-info (token-id uint))
  (match (map-get? token-metadata token-id)
    metadata
      (ok {
        creator:         (get creator metadata),
        royalty-bps:     (get royalty-bps metadata),
        royalty-percent: (/ (get royalty-bps metadata) u100)
      })
    ERR-INVALID-TOKEN
  )
)

;; Oracle-assigned quality data for a token
(define-read-only (get-quality-info (token-id uint))
  (match (map-get? token-metadata token-id)
    metadata
      (ok {
        quality-score:    (get quality-score metadata),
        quality-verified: (get quality-verified metadata)
      })
    ERR-INVALID-TOKEN
  )
)

;; Whether a principal is a verified creator
(define-read-only (is-verified-creator (creator principal))
  (creator-is-verified creator)
)

;; Whether a principal is an active oracle
(define-read-only (is-oracle (user principal))
  (oracle-is-active user)
)

;; Full oracle profile
(define-read-only (get-oracle-info (oracle principal))
  (map-get? oracles oracle)
)

;; Total royalties ever earned by a creator (micro-STX)
(define-read-only (get-creator-royalties-earned (creator principal))
  (default-to u0 (map-get? creator-royalties-earned creator))
)
