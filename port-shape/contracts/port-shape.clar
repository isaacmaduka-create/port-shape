;; Decentralized Recall Orchestration Platform
;; A smart contract for managing product recalls with stakeholder validation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-recall-not-found (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-invalid-severity (err u104))
(define-constant err-insufficient-votes (err u105))

;; Stakeholder roles with validation weights
(define-constant role-manufacturer u50)
(define-constant role-distributor u20)
(define-constant role-retailer u15)
(define-constant role-regulator u100)
(define-constant role-consumer-rep u10)

;; Severity levels for graduated response
(define-constant severity-critical u3)
(define-constant severity-high u2)
(define-constant severity-medium u1)

;; Data variables
(define-data-var recall-nonce uint u0)

;; Data maps
(define-map stakeholders 
  principal 
  {
    role: uint,
    active: bool,
    verified: bool
  }
)

(define-map recalls
  uint
  {
    product-id: (string-ascii 64),
    batch-id: (string-ascii 64),
    severity: uint,
    initiator: principal,
    description: (string-utf8 500),
    evidence-hash: (buff 32),
    status: (string-ascii 20),
    approval-weight: uint,
    required-weight: uint,
    created-at: uint,
    executed-at: (optional uint)
  }
)

(define-map recall-votes
  {recall-id: uint, voter: principal}
  {
    approved: bool,
    weight: uint,
    timestamp: uint
  }
)

(define-map whistleblower-reports
  uint
  {
    evidence-hash: (buff 32),
    reporter-hash: (buff 32),
    bounty: uint,
    verified: bool,
    recall-id: (optional uint)
  }
)

(define-map financial-escrow
  uint
  {
    recall-id: uint,
    amount: uint,
    released: bool,
    beneficiary: (optional principal)
  }
)

;; Private functions
(define-private (get-required-weight (severity uint))
  (if (is-eq severity severity-critical)
    u100
    (if (is-eq severity severity-high)
      u150
      u200
    )
  )
)

;; Public functions

;; Register stakeholder
(define-public (register-stakeholder (stakeholder principal) (role uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set stakeholders stakeholder {
      role: role,
      active: true,
      verified: true
    }))
  )
)

;; Initiate recall
(define-public (initiate-recall 
  (product-id (string-ascii 64))
  (batch-id (string-ascii 64))
  (severity uint)
  (description (string-utf8 500))
  (evidence-hash (buff 32))
)
  (let
    (
      (stakeholder-data (unwrap! (map-get? stakeholders tx-sender) err-not-authorized))
      (recall-id (+ (var-get recall-nonce) u1))
      (required-weight (get-required-weight severity))
    )
    (asserts! (get active stakeholder-data) err-not-authorized)
    (asserts! (<= severity severity-critical) err-invalid-severity)
    
    (map-set recalls recall-id {
      product-id: product-id,
      batch-id: batch-id,
      severity: severity,
      initiator: tx-sender,
      description: description,
      evidence-hash: evidence-hash,
      status: "pending",
      approval-weight: u0,
      required-weight: required-weight,
      created-at: block-height,
      executed-at: none
    })
    
    (var-set recall-nonce recall-id)
    (ok recall-id)
  )
)

;; Vote on recall
(define-public (vote-recall (recall-id uint) (approve bool))
  (let
    (
      (stakeholder-data (unwrap! (map-get? stakeholders tx-sender) err-not-authorized))
      (recall-data (unwrap! (map-get? recalls recall-id) err-recall-not-found))
      (vote-key {recall-id: recall-id, voter: tx-sender})
      (voter-weight (get role stakeholder-data))
    )
    (asserts! (get active stakeholder-data) err-not-authorized)
    (asserts! (is-none (map-get? recall-votes vote-key)) err-already-voted)
    
    (map-set recall-votes vote-key {
      approved: approve,
      weight: voter-weight,
      timestamp: block-height
    })
    
    (if approve
      (map-set recalls recall-id 
        (merge recall-data {
          approval-weight: (+ (get approval-weight recall-data) voter-weight)
        })
      )
      true
    )
    
    (ok true)
  )
)

;; Execute recall if threshold met
(define-public (execute-recall (recall-id uint))
  (let
    (
      (recall-data (unwrap! (map-get? recalls recall-id) err-recall-not-found))
    )
    (asserts! (>= (get approval-weight recall-data) (get required-weight recall-data)) err-insufficient-votes)
    
    (map-set recalls recall-id
      (merge recall-data {
        status: "executed",
        executed-at: (some block-height)
      })
    )
    
    (ok true)
  )
)

;; Submit whistleblower report
(define-public (submit-whistleblower-report 
  (evidence-hash (buff 32))
  (reporter-hash (buff 32))
)
  (let
    (
      (report-id (+ (var-get recall-nonce) u1))
    )
    (map-set whistleblower-reports report-id {
      evidence-hash: evidence-hash,
      reporter-hash: reporter-hash,
      bounty: u0,
      verified: false,
      recall-id: none
    })
    
    (ok report-id)
  )
)

;; Deposit escrow for recall
(define-public (deposit-escrow (recall-id uint) (amount uint))
  (let
    (
      (recall-data (unwrap! (map-get? recalls recall-id) err-recall-not-found))
      (escrow-id recall-id)
    )
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set financial-escrow escrow-id {
      recall-id: recall-id,
      amount: amount,
      released: false,
      beneficiary: none
    })
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-recall (recall-id uint))
  (map-get? recalls recall-id)
)

(define-read-only (get-stakeholder (stakeholder principal))
  (map-get? stakeholders stakeholder)
)

(define-read-only (get-vote (recall-id uint) (voter principal))
  (map-get? recall-votes {recall-id: recall-id, voter: voter})
)

(define-read-only (get-recall-status (recall-id uint))
  (match (map-get? recalls recall-id)
    recall (ok (get status recall))
    err-recall-not-found
  )
)