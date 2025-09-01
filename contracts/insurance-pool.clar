;; Insurance Pool Contract
;; Enables peer-to-peer insurance pools with shared risk management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-pool-not-found (err u102))
(define-constant err-already-member (err u103))
(define-constant err-not-member (err u104))
(define-constant err-minimum-contribution (err u105))

;; Data Variables
(define-data-var next-pool-id uint u1)
(define-data-var minimum-contribution uint u1000000) ;; 1 STX minimum

;; Data Maps
(define-map insurance-pools 
  uint 
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    creator: principal,
    total-balance: uint,
    member-count: uint,
    premium-amount: uint,
    coverage-limit: uint,
    active: bool
  })

(define-map pool-members 
  {pool-id: uint, member: principal}
  {
    contribution: uint,
    joined-at: uint,
    active: bool
  })

(define-map member-pools 
  principal 
  (list 20 uint))

;; Read-only functions
(define-read-only (get-pool (pool-id uint))
  (map-get? insurance-pools pool-id))

(define-read-only (get-member-info (pool-id uint) (member principal))
  (map-get? pool-members {pool-id: pool-id, member: member}))

(define-read-only (get-member-pools (member principal))
  (default-to (list) (map-get? member-pools member)))

(define-read-only (get-next-pool-id)
  (var-get next-pool-id))

(define-read-only (get-minimum-contribution)
  (var-get minimum-contribution))

;; Private functions
(define-private (is-pool-member (pool-id uint) (member principal))
  (match (map-get? pool-members {pool-id: pool-id, member: member})
    member-info (get active member-info)
    false))

(define-private (add-pool-to-member (member principal) (pool-id uint))
  (let ((current-pools (get-member-pools member)))
    (map-set member-pools member (unwrap-panic (as-max-len? (append current-pools pool-id) u20)))))

;; Public functions
(define-public (create-pool 
    (name (string-ascii 50))
    (description (string-ascii 200))
    (premium-amount uint)
    (coverage-limit uint))
  (let ((pool-id (var-get next-pool-id)))
    (asserts! (>= premium-amount (var-get minimum-contribution)) err-minimum-contribution)
    (map-set insurance-pools pool-id 
      {
        name: name,
        description: description,
        creator: tx-sender,
        total-balance: u0,
        member-count: u0,
        premium-amount: premium-amount,
        coverage-limit: coverage-limit,
        active: true
      })
    (var-set next-pool-id (+ pool-id u1))
    (print {event: "pool-created", pool-id: pool-id, creator: tx-sender})
    (ok pool-id)))

(define-public (join-pool (pool-id uint))
  (let ((pool-info (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found))
        (premium (get premium-amount pool-info)))
    (asserts! (get active pool-info) err-pool-not-found)
    (asserts! (not (is-pool-member pool-id tx-sender)) err-already-member)
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    (map-set pool-members {pool-id: pool-id, member: tx-sender}
      {
        contribution: premium,
        joined-at: stacks-block-height,
        active: true
      })
    (map-set insurance-pools pool-id
      (merge pool-info {
        total-balance: (+ (get total-balance pool-info) premium),
        member-count: (+ (get member-count pool-info) u1)
      }))
    (add-pool-to-member tx-sender pool-id)
    (print {event: "member-joined", pool-id: pool-id, member: tx-sender, contribution: premium})
    (ok true)))

(define-public (contribute-to-pool (pool-id uint) (amount uint))
  (let ((pool-info (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found))
        (member-info (unwrap! (map-get? pool-members {pool-id: pool-id, member: tx-sender}) err-not-member)))
    (asserts! (get active pool-info) err-pool-not-found)
    (asserts! (get active member-info) err-not-member)
    (asserts! (>= amount (var-get minimum-contribution)) err-minimum-contribution)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set pool-members {pool-id: pool-id, member: tx-sender}
      (merge member-info {
        contribution: (+ (get contribution member-info) amount)
      }))
    (map-set insurance-pools pool-id
      (merge pool-info {
        total-balance: (+ (get total-balance pool-info) amount)
      }))
    (print {event: "contribution-made", pool-id: pool-id, member: tx-sender, amount: amount})
    (ok true)))

(define-public (leave-pool (pool-id uint))
  (let ((pool-info (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found))
        (member-info (unwrap! (map-get? pool-members {pool-id: pool-id, member: tx-sender}) err-not-member)))
    (asserts! (get active member-info) err-not-member)
    (map-set pool-members {pool-id: pool-id, member: tx-sender}
      (merge member-info {active: false}))
    (map-set insurance-pools pool-id
      (merge pool-info {
        member-count: (- (get member-count pool-info) u1)
      }))
    (print {event: "member-left", pool-id: pool-id, member: tx-sender})
    (ok true)))

;; Admin functions
(define-public (set-minimum-contribution (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set minimum-contribution amount)
    (ok true)))

(define-public (deactivate-pool (pool-id uint))
  (let ((pool-info (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found)))
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get creator pool-info))) err-unauthorized)
    (map-set insurance-pools pool-id
      (merge pool-info {active: false}))
    (print {event: "pool-deactivated", pool-id: pool-id})
    (ok true)))

