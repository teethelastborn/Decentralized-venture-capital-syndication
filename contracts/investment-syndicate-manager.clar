;; Investment Syndicate Manager Contract
;; Manages VC syndication with transparent allocation, term sheets, secondary sales, and returns

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-params (err u106))
(define-constant err-allocation-exceeded (err u107))
(define-constant err-not-approved (err u108))

;; Status constants
(define-constant syndicate-status-forming u1)
(define-constant syndicate-status-active u2)
(define-constant syndicate-status-closed u3)
(define-constant syndicate-status-distributed u4)

(define-constant deal-status-proposed u1)
(define-constant deal-status-committed u2)
(define-constant deal-status-executed u3)
(define-constant deal-status-exited u4)

;; Data Variables
(define-data-var syndicate-nonce uint u0)
(define-data-var deal-nonce uint u0)
(define-data-var allocation-nonce uint u0)
(define-data-var secondary-nonce uint u0)
(define-data-var distribution-nonce uint u0)

;; Data Maps

;; Syndicates
(define-map syndicates
  uint
  {
    lead: principal,
    name: (string-ascii 100),
    target-amount: uint,
    committed-amount: uint,
    min-investment: uint,
    max-investment: uint,
    status: uint,
    created-at: uint,
    closed-at: (optional uint)
  }
)

;; Syndicate Members
(define-map syndicate-members
  { syndicate-id: uint, investor: principal }
  {
    committed-amount: uint,
    allocation-received: uint,
    joined-at: uint,
    is-active: bool
  }
)

;; Investment Deals
(define-map deals
  uint
  {
    syndicate-id: uint,
    company-name: (string-ascii 100),
    deal-amount: uint,
    valuation: uint,
    terms-hash: (buff 32),
    status: uint,
    proposed-at: uint,
    executed-at: (optional uint)
  }
)

;; Deal Allocations
(define-map allocations
  { deal-id: uint, investor: principal }
  {
    amount: uint,
    shares: uint,
    allocated-at: uint
  }
)

;; Term Sheet Approvals
(define-map term-approvals
  { deal-id: uint, investor: principal }
  bool
)

;; Secondary Sales
(define-map secondary-sales
  uint
  {
    deal-id: uint,
    seller: principal,
    buyer: principal,
    shares: uint,
    price: uint,
    status: uint,
    created-at: uint,
    executed-at: (optional uint)
  }
)

;; Return Distributions
(define-map distributions
  uint
  {
    deal-id: uint,
    total-amount: uint,
    distributed-amount: uint,
    per-share-amount: uint,
    distributed-at: uint
  }
)

;; Investor Distribution Claims
(define-map distribution-claims
  { distribution-id: uint, investor: principal }
  {
    amount: uint,
    claimed: bool,
    claimed-at: (optional uint)
  }
)

;; Read-only functions

(define-read-only (get-syndicate (syndicate-id uint))
  (map-get? syndicates syndicate-id)
)

(define-read-only (get-syndicate-member (syndicate-id uint) (investor principal))
  (map-get? syndicate-members { syndicate-id: syndicate-id, investor: investor })
)

(define-read-only (get-deal (deal-id uint))
  (map-get? deals deal-id)
)

(define-read-only (get-allocation (deal-id uint) (investor principal))
  (map-get? allocations { deal-id: deal-id, investor: investor })
)

(define-read-only (get-term-approval (deal-id uint) (investor principal))
  (default-to false (map-get? term-approvals { deal-id: deal-id, investor: investor }))
)

(define-read-only (get-secondary-sale (sale-id uint))
  (map-get? secondary-sales sale-id)
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions distribution-id)
)

(define-read-only (get-distribution-claim (distribution-id uint) (investor principal))
  (map-get? distribution-claims { distribution-id: distribution-id, investor: investor })
)

;; Public functions

;; Create a new syndicate
(define-public (create-syndicate
  (name (string-ascii 100))
  (target-amount uint)
  (min-investment uint)
  (max-investment uint))
  (let
    (
      (syndicate-id (+ (var-get syndicate-nonce) u1))
    )
    (asserts! (> target-amount u0) err-invalid-params)
    (asserts! (>= max-investment min-investment) err-invalid-params)
    (map-set syndicates syndicate-id {
      lead: tx-sender,
      name: name,
      target-amount: target-amount,
      committed-amount: u0,
      min-investment: min-investment,
      max-investment: max-investment,
      status: syndicate-status-forming,
      created-at: block-height,
      closed-at: none
    })
    (var-set syndicate-nonce syndicate-id)
    (ok syndicate-id)
  )
)

;; Join syndicate as investor
(define-public (join-syndicate (syndicate-id uint) (commitment uint))
  (let
    (
      (syndicate (unwrap! (map-get? syndicates syndicate-id) err-not-found))
      (existing-member (map-get? syndicate-members { syndicate-id: syndicate-id, investor: tx-sender }))
    )
    (asserts! (is-eq (get status syndicate) syndicate-status-forming) err-invalid-status)
    (asserts! (is-none existing-member) err-already-exists)
    (asserts! (>= commitment (get min-investment syndicate)) err-invalid-params)
    (asserts! (<= commitment (get max-investment syndicate)) err-invalid-params)
    
    ;; Add member
    (map-set syndicate-members
      { syndicate-id: syndicate-id, investor: tx-sender }
      {
        committed-amount: commitment,
        allocation-received: u0,
        joined-at: block-height,
        is-active: true
      }
    )
    
    ;; Update syndicate
    (map-set syndicates syndicate-id (merge syndicate {
      committed-amount: (+ (get committed-amount syndicate) commitment)
    }))
    
    (ok true)
  )
)

;; Close syndicate (lead only)
(define-public (close-syndicate (syndicate-id uint))
  (let
    (
      (syndicate (unwrap! (map-get? syndicates syndicate-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (asserts! (is-eq (get status syndicate) syndicate-status-forming) err-invalid-status)
    (ok (map-set syndicates syndicate-id (merge syndicate {
      status: syndicate-status-active,
      closed-at: (some block-height)
    })))
  )
)

;; Propose investment deal
(define-public (propose-deal
  (syndicate-id uint)
  (company-name (string-ascii 100))
  (deal-amount uint)
  (valuation uint)
  (terms-hash (buff 32)))
  (let
    (
      (syndicate (unwrap! (map-get? syndicates syndicate-id) err-not-found))
      (deal-id (+ (var-get deal-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (asserts! (is-eq (get status syndicate) syndicate-status-active) err-invalid-status)
    (asserts! (> deal-amount u0) err-invalid-params)
    (asserts! (<= deal-amount (get committed-amount syndicate)) err-allocation-exceeded)
    
    (map-set deals deal-id {
      syndicate-id: syndicate-id,
      company-name: company-name,
      deal-amount: deal-amount,
      valuation: valuation,
      terms-hash: terms-hash,
      status: deal-status-proposed,
      proposed-at: block-height,
      executed-at: none
    })
    
    (var-set deal-nonce deal-id)
    (ok deal-id)
  )
)

;; Approve term sheet
(define-public (approve-terms (deal-id uint))
  (let
    (
      (deal (unwrap! (map-get? deals deal-id) err-not-found))
      (member (unwrap! (map-get? syndicate-members 
        { syndicate-id: (get syndicate-id deal), investor: tx-sender }) err-unauthorized))
    )
    (asserts! (get is-active member) err-unauthorized)
    (asserts! (is-eq (get status deal) deal-status-proposed) err-invalid-status)
    (ok (map-set term-approvals { deal-id: deal-id, investor: tx-sender } true))
  )
)

;; Allocate investment to members
(define-public (allocate-investment
  (deal-id uint)
  (investor principal)
  (amount uint)
  (shares uint))
  (let
    (
      (deal (unwrap! (map-get? deals deal-id) err-not-found))
      (syndicate (unwrap! (map-get? syndicates (get syndicate-id deal)) err-not-found))
      (member (unwrap! (map-get? syndicate-members 
        { syndicate-id: (get syndicate-id deal), investor: investor }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (asserts! (get-term-approval deal-id investor) err-not-approved)
    (asserts! (<= amount (get committed-amount member)) err-allocation-exceeded)
    
    (map-set allocations
      { deal-id: deal-id, investor: investor }
      {
        amount: amount,
        shares: shares,
        allocated-at: block-height
      }
    )
    
    ;; Update member allocation
    (map-set syndicate-members
      { syndicate-id: (get syndicate-id deal), investor: investor }
      (merge member {
        allocation-received: (+ (get allocation-received member) amount)
      })
    )
    
    (ok true)
  )
)

;; Execute deal
(define-public (execute-deal (deal-id uint))
  (let
    (
      (deal (unwrap! (map-get? deals deal-id) err-not-found))
      (syndicate (unwrap! (map-get? syndicates (get syndicate-id deal)) err-not-found))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (asserts! (is-eq (get status deal) deal-status-proposed) err-invalid-status)
    (ok (map-set deals deal-id (merge deal {
      status: deal-status-executed,
      executed-at: (some block-height)
    })))
  )
)

;; Create secondary sale listing
(define-public (create-secondary-sale
  (deal-id uint)
  (shares uint)
  (price uint))
  (let
    (
      (deal (unwrap! (map-get? deals deal-id) err-not-found))
      (allocation (unwrap! (map-get? allocations { deal-id: deal-id, investor: tx-sender }) err-not-found))
      (sale-id (+ (var-get secondary-nonce) u1))
    )
    (asserts! (is-eq (get status deal) deal-status-executed) err-invalid-status)
    (asserts! (<= shares (get shares allocation)) err-invalid-params)
    (asserts! (> price u0) err-invalid-params)
    
    (map-set secondary-sales sale-id {
      deal-id: deal-id,
      seller: tx-sender,
      buyer: tx-sender,
      shares: shares,
      price: price,
      status: u1,
      created-at: block-height,
      executed-at: none
    })
    
    (var-set secondary-nonce sale-id)
    (ok sale-id)
  )
)

;; Execute secondary sale
(define-public (execute-secondary-sale (sale-id uint) (buyer principal))
  (let
    (
      (sale (unwrap! (map-get? secondary-sales sale-id) err-not-found))
      (deal (unwrap! (map-get? deals (get deal-id sale)) err-not-found))
      (seller-allocation (unwrap! (map-get? allocations 
        { deal-id: (get deal-id sale), investor: (get seller sale) }) err-not-found))
      (buyer-allocation (map-get? allocations { deal-id: (get deal-id sale), investor: buyer }))
    )
    (asserts! (is-eq tx-sender buyer) err-unauthorized)
    (asserts! (is-eq (get status sale) u1) err-invalid-status)
    
    ;; Update seller allocation
    (map-set allocations
      { deal-id: (get deal-id sale), investor: (get seller sale) }
      (merge seller-allocation {
        shares: (- (get shares seller-allocation) (get shares sale))
      })
    )
    
    ;; Update or create buyer allocation
    (match buyer-allocation
      existing-alloc
        (map-set allocations
          { deal-id: (get deal-id sale), investor: buyer }
          (merge existing-alloc {
            shares: (+ (get shares existing-alloc) (get shares sale))
          })
        )
      (map-set allocations
        { deal-id: (get deal-id sale), investor: buyer }
        {
          amount: u0,
          shares: (get shares sale),
          allocated-at: block-height
        }
      )
    )
    
    ;; Update sale
    (map-set secondary-sales sale-id (merge sale {
      buyer: buyer,
      status: u2,
      executed-at: (some block-height)
    }))
    
    (ok true)
  )
)

;; Distribute returns
(define-public (distribute-returns
  (deal-id uint)
  (total-amount uint)
  (per-share-amount uint))
  (let
    (
      (deal (unwrap! (map-get? deals deal-id) err-not-found))
      (syndicate (unwrap! (map-get? syndicates (get syndicate-id deal)) err-not-found))
      (distribution-id (+ (var-get distribution-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (asserts! (is-eq (get status deal) deal-status-executed) err-invalid-status)
    
    (map-set distributions distribution-id {
      deal-id: deal-id,
      total-amount: total-amount,
      distributed-amount: u0,
      per-share-amount: per-share-amount,
      distributed-at: block-height
    })
    
    (var-set distribution-nonce distribution-id)
    (ok distribution-id)
  )
)

;; Claim distribution
(define-public (claim-distribution (distribution-id uint))
  (let
    (
      (distribution (unwrap! (map-get? distributions distribution-id) err-not-found))
      (allocation (unwrap! (map-get? allocations 
        { deal-id: (get deal-id distribution), investor: tx-sender }) err-not-found))
      (claim-amount (* (get shares allocation) (get per-share-amount distribution)))
      (existing-claim (map-get? distribution-claims 
        { distribution-id: distribution-id, investor: tx-sender }))
    )
    (asserts! (is-none existing-claim) err-already-exists)
    
    (map-set distribution-claims
      { distribution-id: distribution-id, investor: tx-sender }
      {
        amount: claim-amount,
        claimed: true,
        claimed-at: (some block-height)
      }
    )
    
    (map-set distributions distribution-id (merge distribution {
      distributed-amount: (+ (get distributed-amount distribution) claim-amount)
    }))
    
    (ok claim-amount)
  )
)

;; Update syndicate status
(define-public (update-syndicate-status (syndicate-id uint) (new-status uint))
  (let
    (
      (syndicate (unwrap! (map-get? syndicates syndicate-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get lead syndicate)) err-unauthorized)
    (ok (map-set syndicates syndicate-id (merge syndicate { status: new-status })))
  )
)


;; title: investment-syndicate-manager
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

