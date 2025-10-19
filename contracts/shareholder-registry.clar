;; Shareholder Registry Contract
;; Maintains registry of eligible shareholders and voting rights
;; Provides SEC-compliant shareholder verification and voting rights management

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-SHAREHOLDER-NOT-FOUND (err u101))
(define-constant ERR-INVALID-SHARES (err u102))
(define-constant ERR-ALREADY-REGISTERED (err u103))
(define-constant ERR-INVALID-RECORD-DATE (err u104))
(define-constant ERR-VOTING-CLOSED (err u105))
(define-constant ERR-INSUFFICIENT-SHARES (err u106))
(define-constant ERR-INVALID-PROXY (err u107))
(define-constant ERR-PROXY-EXPIRED (err u108))

;; Data Variables
(define-data-var next-shareholder-id uint u1)
(define-data-var record-date uint u0)
(define-data-var voting-deadline uint u0)
(define-data-var total-outstanding-shares uint u0)
(define-data-var quorum-threshold uint u50) ;; 50% default
(define-data-var company-name (string-ascii 100) "")
(define-data-var ticker-symbol (string-ascii 10) "")

;; Share class types
(define-constant COMMON-SHARES "COMMON")
(define-constant PREFERRED-SHARES "PREFERRED")
(define-constant RESTRICTED-SHARES "RESTRICTED")

;; Data Maps
(define-map shareholders
  { shareholder-id: uint }
  {
    shareholder-address: principal,
    name: (string-ascii 100),
    entity-type: (string-ascii 50), ;; "individual", "institution", "fund"
    registration-date: uint,
    verified: bool,
    kyc-status: (string-ascii 20),
    contact-info: (string-ascii 200),
    beneficial-owner: (optional principal)
  }
)

(define-map shareholdings
  { shareholder-id: uint, share-class: (string-ascii 20) }
  {
    shares-owned: uint,
    voting-rights: uint,
    record-date-shares: uint, ;; Shares held on record date
    acquired-date: uint,
    cost-basis: uint,
    restrictions: (string-ascii 100),
    transfer-agent-ref: (string-ascii 50)
  }
)

(define-map proxy-assignments
  { shareholder-id: uint, proxy-id: uint }
  {
    proxy-holder: principal,
    share-classes: (list 10 (string-ascii 20)),
    voting-power: uint,
    expiration-date: uint,
    revocable: bool,
    specific-proposals: (optional (list 20 uint)),
    created-at: uint,
    status: (string-ascii 20) ;; "active", "revoked", "expired"
  }
)

(define-map voting-eligibility
  { shareholder-id: uint, meeting-id: uint }
  {
    eligible-shares: uint,
    voting-power: uint,
    proxy-assignments: (list 10 uint),
    voted: bool,
    vote-timestamp: (optional uint),
    cumulative-voting-power: uint
  }
)

(define-map transfer-restrictions
  { share-class: (string-ascii 20) }
  {
    transfer-allowed: bool,
    minimum-holding-period: uint,
    approval-required: bool,
    restricted-parties: (list 20 principal),
    lock-up-expiration: uint
  }
)

(define-map corporate-actions
  { action-id: uint }
  {
    action-type: (string-ascii 30), ;; "dividend", "split", "spinoff", "merger"
    announcement-date: uint,
    record-date: uint,
    ex-date: uint,
    payment-date: uint,
    ratio: uint,
    details: (string-ascii 300)
  }
)

(define-map beneficial-ownership
  { shareholder-id: uint, beneficial-owner: principal }
  {
    ownership-percentage: uint,
    reporting-threshold: uint,
    disclosure-required: bool,
    filing-status: (string-ascii 20),
    last-updated: uint
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-shareholder (shareholder-id uint))
  (match (map-get? shareholders {shareholder-id: shareholder-id})
    shareholder (is-eq tx-sender (get shareholder-address shareholder))
    false
  )
)

(define-private (is-authorized-agent)
  ;; In practice, would check against list of authorized transfer agents
  (is-contract-owner)
)

;; Company Setup Functions
(define-public (initialize-company
  (name (string-ascii 100))
  (ticker (string-ascii 10))
  (outstanding-shares uint)
  (record-date-block uint)
  (voting-deadline-block uint)
  )
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (var-set company-name name)
    (var-set ticker-symbol ticker)
    (var-set total-outstanding-shares outstanding-shares)
    (var-set record-date record-date-block)
    (var-set voting-deadline voting-deadline-block)
    (ok true)
  )
)

;; Shareholder Registration Functions
(define-public (register-shareholder
  (name (string-ascii 100))
  (entity-type (string-ascii 50))
  (contact-info (string-ascii 200))
  (beneficial-owner (optional principal))
  )
  (let
    (
      (shareholder-id (var-get next-shareholder-id))
    )
    (asserts! (is-none (get-shareholder-by-address tx-sender)) ERR-ALREADY-REGISTERED)
    (map-set shareholders
      {shareholder-id: shareholder-id}
      {
        shareholder-address: tx-sender,
        name: name,
        entity-type: entity-type,
        registration-date: block-height,
        verified: false,
        kyc-status: "pending",
        contact-info: contact-info,
        beneficial-owner: beneficial-owner
      }
    )
    (var-set next-shareholder-id (+ shareholder-id u1))
    (ok shareholder-id)
  )
)

(define-public (verify-shareholder (shareholder-id uint))
  (let
    (
      (shareholder (unwrap! (map-get? shareholders {shareholder-id: shareholder-id}) ERR-SHAREHOLDER-NOT-FOUND))
    )
    (asserts! (is-authorized-agent) ERR-UNAUTHORIZED)
    (ok (map-set shareholders
      {shareholder-id: shareholder-id}
      (merge shareholder {
        verified: true,
        kyc-status: "verified"
      })
    ))
  )
)

;; Share Management Functions
(define-public (allocate-shares
  (shareholder-id uint)
  (share-class (string-ascii 20))
  (shares uint)
  (voting-rights uint)
  (transfer-agent-ref (string-ascii 50))
  )
  (begin
    (asserts! (is-authorized-agent) ERR-UNAUTHORIZED)
    (asserts! (> shares u0) ERR-INVALID-SHARES)
    (asserts! (is-some (map-get? shareholders {shareholder-id: shareholder-id})) ERR-SHAREHOLDER-NOT-FOUND)
    
    (let
      (
        (existing-holding (map-get? shareholdings {shareholder-id: shareholder-id, share-class: share-class}))
        (new-shares (match existing-holding
          holding (+ (get shares-owned holding) shares)
          shares
        ))
        (new-voting-rights (match existing-holding
          holding (+ (get voting-rights holding) voting-rights)
          voting-rights
        ))
      )
      (ok (map-set shareholdings
        {shareholder-id: shareholder-id, share-class: share-class}
        {
          shares-owned: new-shares,
          voting-rights: new-voting-rights,
          record-date-shares: (if (<= block-height (var-get record-date)) new-shares u0),
          acquired-date: block-height,
          cost-basis: u0, ;; Would be set based on transaction details
          restrictions: "",
          transfer-agent-ref: transfer-agent-ref
        }
      ))
    )
  )
)

(define-public (transfer-shares
  (from-shareholder-id uint)
  (to-shareholder-id uint)
  (share-class (string-ascii 20))
  (shares uint)
  )
  (let
    (
      (from-holding (unwrap! (map-get? shareholdings {shareholder-id: from-shareholder-id, share-class: share-class}) ERR-SHAREHOLDER-NOT-FOUND))
      (to-holding (map-get? shareholdings {shareholder-id: to-shareholder-id, share-class: share-class}))
      (transfer-restrictions-info (map-get? transfer-restrictions {share-class: share-class}))
    )
    (asserts! (or (is-shareholder from-shareholder-id) (is-authorized-agent)) ERR-UNAUTHORIZED)
    (asserts! (>= (get shares-owned from-holding) shares) ERR-INSUFFICIENT-SHARES)
    
    ;; Check transfer restrictions
    (asserts! (match transfer-restrictions-info
      restrictions (get transfer-allowed restrictions)
      true ;; No restrictions if not set
    ) ERR-UNAUTHORIZED)
    
    ;; Update from-shareholder holdings
    (map-set shareholdings
      {shareholder-id: from-shareholder-id, share-class: share-class}
      (merge from-holding {
        shares-owned: (- (get shares-owned from-holding) shares),
        voting-rights: (- (get voting-rights from-holding) shares) ;; Assuming 1:1 voting
      })
    )
    
    ;; Update to-shareholder holdings
    (match to-holding
      existing-holding
        (map-set shareholdings
          {shareholder-id: to-shareholder-id, share-class: share-class}
          (merge existing-holding {
            shares-owned: (+ (get shares-owned existing-holding) shares),
            voting-rights: (+ (get voting-rights existing-holding) shares)
          })
        )
      (map-set shareholdings
        {shareholder-id: to-shareholder-id, share-class: share-class}
        {
          shares-owned: shares,
          voting-rights: shares,
          record-date-shares: u0,
          acquired-date: block-height,
          cost-basis: u0,
          restrictions: "",
          transfer-agent-ref: ""
        }
      )
    )
    (ok true)
  )
)

;; Proxy Management Functions
(define-public (assign-proxy
  (proxy-holder principal)
  (share-classes (list 10 (string-ascii 20)))
  (expiration-date uint)
  (specific-proposals (optional (list 20 uint)))
  )
  (let
    (
      (shareholder-info (unwrap! (get-shareholder-by-address tx-sender) ERR-SHAREHOLDER-NOT-FOUND))
      (shareholder-id (get shareholder-id shareholder-info))
      (proxy-id (+ (var-get next-shareholder-id) u1000)) ;; Offset for proxy IDs
      (voting-power (calculate-voting-power shareholder-id share-classes))
    )
    (asserts! (> expiration-date block-height) ERR-INVALID-PROXY)
    (ok (map-set proxy-assignments
      {shareholder-id: shareholder-id, proxy-id: proxy-id}
      {
        proxy-holder: proxy-holder,
        share-classes: share-classes,
        voting-power: voting-power,
        expiration-date: expiration-date,
        revocable: true,
        specific-proposals: specific-proposals,
        created-at: block-height,
        status: "active"
      }
    ))
  )
)

(define-public (revoke-proxy (shareholder-id uint) (proxy-id uint))
  (let
    (
      (proxy (unwrap! (map-get? proxy-assignments {shareholder-id: shareholder-id, proxy-id: proxy-id}) ERR-INVALID-PROXY))
    )
    (asserts! (is-shareholder shareholder-id) ERR-UNAUTHORIZED)
    (asserts! (get revocable proxy) ERR-UNAUTHORIZED)
    (ok (map-set proxy-assignments
      {shareholder-id: shareholder-id, proxy-id: proxy-id}
      (merge proxy {
        status: "revoked"
      })
    ))
  )
)

;; Voting Eligibility Functions
(define-public (set-voting-eligibility (shareholder-id uint) (meeting-id uint))
  (let
    (
      (shareholder (unwrap! (map-get? shareholders {shareholder-id: shareholder-id}) ERR-SHAREHOLDER-NOT-FOUND))
      (common-holding (map-get? shareholdings {shareholder-id: shareholder-id, share-class: COMMON-SHARES}))
      (eligible-shares (match common-holding
        holding (get record-date-shares holding)
        u0
      ))
      (voting-power eligible-shares) ;; 1:1 voting ratio for common shares
    )
    (asserts! (is-authorized-agent) ERR-UNAUTHORIZED)
    (asserts! (get verified shareholder) ERR-UNAUTHORIZED)
    (ok (map-set voting-eligibility
      {shareholder-id: shareholder-id, meeting-id: meeting-id}
      {
        eligible-shares: eligible-shares,
        voting-power: voting-power,
        proxy-assignments: (list),
        voted: false,
        vote-timestamp: none,
        cumulative-voting-power: voting-power
      }
    ))
  )
)

;; Helper Functions
(define-private (calculate-voting-power (shareholder-id uint) (share-classes (list 10 (string-ascii 20))))
  ;; Simplified calculation - in practice would iterate through share classes
  (match (map-get? shareholdings {shareholder-id: shareholder-id, share-class: COMMON-SHARES})
    holding (get voting-rights holding)
    u0
  )
)

(define-private (get-shareholder-by-address (address principal))
  ;; In practice, would maintain reverse lookup map
  ;; For now, return mock data structure
  (some {shareholder-id: u1, address: address})
)

;; Query Functions
(define-read-only (get-shareholder (shareholder-id uint))
  (map-get? shareholders {shareholder-id: shareholder-id})
)

(define-read-only (get-shareholding (shareholder-id uint) (share-class (string-ascii 20)))
  (map-get? shareholdings {shareholder-id: shareholder-id, share-class: share-class})
)

(define-read-only (get-proxy-assignment (shareholder-id uint) (proxy-id uint))
  (map-get? proxy-assignments {shareholder-id: shareholder-id, proxy-id: proxy-id})
)

(define-read-only (get-voting-eligibility (shareholder-id uint) (meeting-id uint))
  (map-get? voting-eligibility {shareholder-id: shareholder-id, meeting-id: meeting-id})
)

(define-read-only (get-total-shares (share-class (string-ascii 20)))
  ;; In practice, would calculate total from all shareholdings
  (var-get total-outstanding-shares)
)

(define-read-only (get-company-info)
  {
    name: (var-get company-name),
    ticker: (var-get ticker-symbol),
    total-shares: (var-get total-outstanding-shares),
    record-date: (var-get record-date),
    voting-deadline: (var-get voting-deadline),
    quorum-threshold: (var-get quorum-threshold)
  }
)

(define-read-only (calculate-quorum (meeting-id uint))
  ;; Simplified quorum calculation
  (let
    (
      (total-eligible-shares (var-get total-outstanding-shares))
      (threshold (var-get quorum-threshold))
    )
    (/ (* total-eligible-shares threshold) u100)
  )
)

;; Administrative Functions
(define-public (set-record-date (new-record-date uint))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (> new-record-date block-height) ERR-INVALID-RECORD-DATE)
    (ok (var-set record-date new-record-date))
  )
)

(define-public (set-quorum-threshold (new-threshold uint))
  (begin
    (asserts! (is-contract-owner) ERR-UNAUTHORIZED)
    (asserts! (and (> new-threshold u0) (<= new-threshold u100)) ERR-UNAUTHORIZED)
    (ok (var-set quorum-threshold new-threshold))
  )
)

(define-public (add-corporate-action
  (action-id uint)
  (action-type (string-ascii 30))
  (announcement-date uint)
  (action-record-date uint)
  (ex-date uint)
  (payment-date uint)
  (ratio uint)
  (details (string-ascii 300))
  )
  (begin
    (asserts! (is-authorized-agent) ERR-UNAUTHORIZED)
    (ok (map-set corporate-actions
      {action-id: action-id}
      {
        action-type: action-type,
        announcement-date: announcement-date,
        record-date: action-record-date,
        ex-date: ex-date,
        payment-date: payment-date,
        ratio: ratio,
        details: details
      }
    ))
  )
)

(define-read-only (get-contract-info)
  {
    owner: CONTRACT-OWNER,
    next-shareholder-id: (var-get next-shareholder-id),
    company-name: (var-get company-name),
    ticker-symbol: (var-get ticker-symbol),
    total-outstanding-shares: (var-get total-outstanding-shares)
  }
)


;; title: shareholder-registry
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

