
;; Claim Manager Contract
;; Handles claim submission, voting, and payout processes for insurance pools

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u200))
(define-constant err-claim-not-found (err u201))
(define-constant err-pool-not-found (err u202))
(define-constant err-not-member (err u203))
(define-constant err-already-voted (err u204))
(define-constant err-claim-not-active (err u205))
(define-constant err-voting-period-ended (err u206))
(define-constant err-insufficient-funds (err u207))

;; Claim status constants
(define-constant claim-pending u0)
(define-constant claim-approved u1)
(define-constant claim-rejected u2)
(define-constant claim-paid u3)

;; Data Variables
(define-data-var next-claim-id uint u1)
(define-data-var voting-period-blocks uint u1440) ;; ~1 day in blocks
(define-data-var approval-threshold uint u60) ;; 60% approval needed

;; Data Maps
(define-map insurance-claims
  uint
  {
    pool-id: uint,
    claimant: principal,
    amount: uint,
    description: (string-ascii 500),
    submitted-at: uint,
    status: uint,
    votes-for: uint,
    votes-against: uint,
    total-voters: uint
  })

(define-map claim-votes
  {claim-id: uint, voter: principal}
  {
    vote: bool, ;; true = approve, false = reject
    voted-at: uint
  })

(define-map pool-claims
  uint
  (list 50 uint))

;; Read-only functions
(define-read-only (get-claim (claim-id uint))
  (map-get? insurance-claims claim-id))

(define-read-only (get-claim-vote (claim-id uint) (voter principal))
  (map-get? claim-votes {claim-id: claim-id, voter: voter}))

(define-read-only (get-pool-claims (pool-id uint))
  (default-to (list) (map-get? pool-claims pool-id)))

(define-read-only (get-next-claim-id)
  (var-get next-claim-id))

(define-read-only (get-voting-period)
  (var-get voting-period-blocks))

(define-read-only (get-approval-threshold)
  (var-get approval-threshold))

(define-read-only (is-voting-period-active (claim-id uint))
  (match (map-get? insurance-claims claim-id)
    claim-info 
      (let ((submitted-at (get submitted-at claim-info))
            (voting-period (var-get voting-period-blocks)))
        (<= stacks-block-height (+ submitted-at voting-period)))
    false))

;; Private functions
(define-private (has-voted (claim-id uint) (voter principal))
  (is-some (map-get? claim-votes {claim-id: claim-id, voter: voter})))

(define-private (add-claim-to-pool (pool-id uint) (claim-id uint))
  (let ((current-claims (get-pool-claims pool-id)))
    (map-set pool-claims pool-id (unwrap-panic (as-max-len? (append current-claims claim-id) u50)))))

(define-private (calculate-approval-percentage (votes-for uint) (total-votes uint))
  (if (is-eq total-votes u0)
    u0
    (/ (* votes-for u100) total-votes)))

;; Public functions
(define-public (submit-claim 
    (pool-id uint)
    (amount uint)
    (description (string-ascii 500)))
  (let ((claim-id (var-get next-claim-id)))
    ;; Note: In a full implementation, we would verify pool membership
    ;; For this demo, we assume the caller is a valid member
    (map-set insurance-claims claim-id
      {
        pool-id: pool-id,
        claimant: tx-sender,
        amount: amount,
        description: description,
        submitted-at: stacks-block-height,
        status: claim-pending,
        votes-for: u0,
        votes-against: u0,
        total-voters: u0
      })
    (var-set next-claim-id (+ claim-id u1))
    (add-claim-to-pool pool-id claim-id)
    (print {event: "claim-submitted", claim-id: claim-id, pool-id: pool-id, claimant: tx-sender, amount: amount})
    (ok claim-id)))

(define-public (vote-on-claim (claim-id uint) (approve bool))
  (let ((claim-info (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found)))
    (asserts! (is-eq (get status claim-info) claim-pending) err-claim-not-active)
    (asserts! (is-voting-period-active claim-id) err-voting-period-ended)
    (asserts! (not (has-voted claim-id tx-sender)) err-already-voted)
    ;; Note: In a full implementation, we would verify pool membership
    (map-set claim-votes {claim-id: claim-id, voter: tx-sender}
      {
        vote: approve,
        voted-at: stacks-block-height
      })
    (let ((new-votes-for (if approve (+ (get votes-for claim-info) u1) (get votes-for claim-info)))
          (new-votes-against (if approve (get votes-against claim-info) (+ (get votes-against claim-info) u1)))
          (new-total-voters (+ (get total-voters claim-info) u1)))
      (map-set insurance-claims claim-id
        (merge claim-info {
          votes-for: new-votes-for,
          votes-against: new-votes-against,
          total-voters: new-total-voters
        }))
      (print {event: "vote-cast", claim-id: claim-id, voter: tx-sender, approve: approve})
      (ok true))))

(define-public (finalize-claim (claim-id uint))
  (let ((claim-info (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found)))
    (asserts! (is-eq (get status claim-info) claim-pending) err-claim-not-active)
    (asserts! (not (is-voting-period-active claim-id)) err-voting-period-ended)
    (let ((votes-for (get votes-for claim-info))
          (total-votes (get total-voters claim-info))
          (approval-percentage (calculate-approval-percentage votes-for total-votes))
          (threshold (var-get approval-threshold)))
      (if (>= approval-percentage threshold)
        (begin
          (map-set insurance-claims claim-id
            (merge claim-info {status: claim-approved}))
          (print {event: "claim-approved", claim-id: claim-id, approval-percentage: approval-percentage})
          (ok claim-approved))
        (begin
          (map-set insurance-claims claim-id
            (merge claim-info {status: claim-rejected}))
          (print {event: "claim-rejected", claim-id: claim-id, approval-percentage: approval-percentage})
          (ok claim-rejected))))))

(define-public (process-payout (claim-id uint))
  (let ((claim-info (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found)))
    (asserts! (is-eq (get status claim-info) claim-approved) err-claim-not-active)
    (asserts! (is-eq tx-sender (get claimant claim-info)) err-unauthorized)
    ;; Note: In a full implementation, we would check pool balance and transfer funds
    ;; For this demo, we just update the status
    (map-set insurance-claims claim-id
      (merge claim-info {status: claim-paid}))
    (print {event: "claim-paid", claim-id: claim-id, claimant: (get claimant claim-info), amount: (get amount claim-info)})
    (ok true)))

;; Admin functions
(define-public (set-voting-period (blocks uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (var-set voting-period-blocks blocks)
    (ok true)))

(define-public (set-approval-threshold (threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (<= threshold u100) err-unauthorized) ;; Max 100%
    (var-set approval-threshold threshold)
    (ok true)))

