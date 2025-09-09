;; Community Supported Agriculture Platform
;; A smart contract for managing CSA subscriptions, member management, and harvest distribution

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u1000))
(define-constant ERR-INVALID-PARAMS (err u1001))
(define-constant ERR-ALREADY-EXISTS (err u1002))
(define-constant ERR-NOT-FOUND (err u1003))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1004))
(define-constant ERR-SEASON-ENDED (err u1005))
(define-constant ERR-ALREADY-PAID (err u1006))
(define-constant ERR-NOT-MEMBER (err u1007))

;; Data Variables
(define-data-var next-member-id uint u1)
(define-data-var current-season-id uint u1)
(define-data-var farm-owner principal CONTRACT-OWNER)

;; Data Maps
(define-map members
  { member-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    subscription-type: (string-ascii 20),
    seasonal-payment: uint,
    payment-status: bool,
    join-block: uint,
    active: bool
  }
)

(define-map seasons
  { season-id: uint }
  {
    name: (string-ascii 30),
    start-block: uint,
    end-block: uint,
    subscription-price: uint,
    max-members: uint,
    current-members: uint,
    active: bool
  }
)

(define-map harvests
  { season-id: uint, harvest-week: uint }
  {
    description: (string-ascii 100),
    available-shares: uint,
    distributed: bool,
    harvest-block: uint
  }
)

(define-map member-harvests
  { member-id: uint, season-id: uint, harvest-week: uint }
  { claimed: bool, claim-block: (optional uint) }
)

(define-map member-by-address
  { address: principal }
  { member-id: uint }
)

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender (var-get farm-owner))
)

(define-private (get-member-by-address (address principal))
  (map-get? member-by-address { address: address })
)

;; Read-only Functions
(define-read-only (get-member-info (member-id uint))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-season-info (season-id uint))
  (map-get? seasons { season-id: season-id })
)

(define-read-only (get-harvest-info (season-id uint) (harvest-week uint))
  (map-get? harvests { season-id: season-id, harvest-week: harvest-week })
)

(define-read-only (get-member-harvest-status (member-id uint) (season-id uint) (harvest-week uint))
  (map-get? member-harvests { member-id: member-id, season-id: season-id, harvest-week: harvest-week })
)

(define-read-only (get-current-season)
  (var-get current-season-id)
)

(define-read-only (get-farm-owner)
  (var-get farm-owner)
)

;; Public Functions

;; Initialize a new growing season
(define-public (create-season (name (string-ascii 30)) (duration-blocks uint) (price uint) (max-members uint))
  (begin
    (let ((season-id (var-get current-season-id))
          (start-block stacks-block-height)
          (end-block (+ stacks-block-height duration-blocks)))
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAMS)
    (asserts! (> price u0) ERR-INVALID-PARAMS)
    (asserts! (> max-members u0) ERR-INVALID-PARAMS)
    
    (map-set seasons
      { season-id: season-id }
      {
        name: name,
        start-block: start-block,
        end-block: end-block,
        subscription-price: price,
        max-members: max-members,
        current-members: u0,
        active: true
      }
    )
    
      (var-set current-season-id (+ season-id u1))
      (ok season-id)
    )
  )
)

;; Register as a CSA member
(define-public (join-csa (name (string-ascii 50)) (subscription-type (string-ascii 20)))
  (begin
    (let ((member-id (var-get next-member-id))
          (season-id (- (var-get current-season-id) u1))
          (existing-member (get-member-by-address tx-sender)))
    
    (asserts! (is-none existing-member) ERR-ALREADY-EXISTS)
    
    (match (get-season-info season-id)
      season-data
      (begin
        (asserts! (get active season-data) ERR-SEASON-ENDED)
        (asserts! (< (get current-members season-data) (get max-members season-data)) ERR-INVALID-PARAMS)
        (asserts! (<= stacks-block-height (get end-block season-data)) ERR-SEASON-ENDED)
        
        ;; Register member
        (map-set members
          { member-id: member-id }
          {
            address: tx-sender,
            name: name,
            subscription-type: subscription-type,
            seasonal-payment: (get subscription-price season-data),
            payment-status: false,
            join-block: stacks-block-height,
            active: true
          }
        )
        
        ;; Create address-to-member mapping
        (map-set member-by-address
          { address: tx-sender }
          { member-id: member-id }
        )
        
        ;; Update season member count
        (map-set seasons
          { season-id: season-id }
          (merge season-data { current-members: (+ (get current-members season-data) u1) })
        )
        
        (var-set next-member-id (+ member-id u1))
        (ok member-id)
      )
      ERR-NOT-FOUND
      )
    )
  )
)

;; Process seasonal payment
(define-public (pay-subscription)
  (match (get-member-by-address tx-sender)
    member-data
    (let ((member-id (get member-id member-data)))
      (match (get-member-info member-id)
        member-info
        (begin
          (asserts! (not (get payment-status member-info)) ERR-ALREADY-PAID)
          (asserts! (get active member-info) ERR-NOT-MEMBER)
          
          ;; Update payment status
          (map-set members
            { member-id: member-id }
            (merge member-info { payment-status: true })
          )
          
          (ok true)
        )
        ERR-NOT-FOUND
      )
    )
    ERR-NOT-MEMBER
  )
)

;; Plan a harvest distribution
(define-public (plan-harvest (season-id uint) (harvest-week uint) (description (string-ascii 100)) (shares uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> shares u0) ERR-INVALID-PARAMS)
    
    (match (get-season-info season-id)
      season-data
      (begin
        (asserts! (get active season-data) ERR-SEASON-ENDED)
        
        (map-set harvests
          { season-id: season-id, harvest-week: harvest-week }
          {
            description: description,
            available-shares: shares,
            distributed: false,
          harvest-block: stacks-block-height
          }
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; Claim weekly harvest share
(define-public (claim-harvest (season-id uint) (harvest-week uint))
  (begin
    (match (get-member-by-address tx-sender)
    member-data
    (let ((member-id (get member-id member-data)))
      (match (get-member-info member-id)
        member-info
        (begin
          (asserts! (get active member-info) ERR-NOT-MEMBER)
          (asserts! (get payment-status member-info) ERR-INSUFFICIENT-BALANCE)
          
          (match (get-harvest-info season-id harvest-week)
            harvest-data
            (begin
              (asserts! (not (get distributed harvest-data)) ERR-NOT-FOUND)
              
              ;; Check if already claimed
              (match (get-member-harvest-status member-id season-id harvest-week)
                existing-claim
                (asserts! (not (get claimed existing-claim)) ERR-ALREADY-EXISTS)
                true ;; No existing claim, proceed
              )
              
              ;; Record the harvest claim
              (map-set member-harvests
                { member-id: member-id, season-id: season-id, harvest-week: harvest-week }
                { claimed: true, claim-block: (some stacks-block-height) }
              )
              
              (ok true)
            )
            ERR-NOT-FOUND
          )
        )
        ERR-NOT-FOUND
      )
    )
    ERR-NOT-MEMBER
    )
  )
)

;; Mark harvest as distributed (admin only)
(define-public (mark-harvest-distributed (season-id uint) (harvest-week uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (match (get-harvest-info season-id harvest-week)
      harvest-data
      (begin
        (map-set harvests
          { season-id: season-id, harvest-week: harvest-week }
          (merge harvest-data { distributed: true })
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)

;; End current season (admin only)
(define-public (end-season (season-id uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    
    (match (get-season-info season-id)
      season-data
      (begin
        (map-set seasons
          { season-id: season-id }
          (merge season-data { active: false })
        )
        
        (ok true)
      )
      ERR-NOT-FOUND
    )
  )
)
