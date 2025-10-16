;; Production Quality Guarantor
;; Guarantee production quality and delivery timelines, manage quality certifications,
;; track manufacturing performance, handle quality disputes, and ensure customer satisfaction

(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-MATCH-NOT-FOUND (err u201))
(define-constant ERR-CLAIM-NOT-FOUND (err u202))
(define-constant ERR-INVALID-PARAM (err u203))

(define-data-var owner principal tx-sender)

;; Counters
(define-data-var qc-record-counter uint u0)
(define-data-var claim-counter uint u0)

;; Quality control record per delivered lot
(define-map quality-records
  { id: uint }
  {
    match-id: uint,
    inspector: principal,
    checks: (list 20 (string-ascii 80)),
    results: (list 20 uint),
    pass-threshold: uint,
    passed: bool,
    measured-at: uint,
    notes: (string-ascii 400)
  }
)

;; Warranty/quality claim
(define-map quality-claims
  { id: uint }
  {
    match-id: uint,
    claimant: principal,
    description: (string-ascii 400),
    evidence-links: (list 5 (string-ascii 200)),
    opened-at: uint,
    status: (string-ascii 20), ;; open|accepted|rejected|settled
    resolution-notes: (string-ascii 400)
  }
)

;; Payout tracking (abstract numeric token)
(define-map claim-payouts
  { claim-id: uint }
  {
    amount: uint,
    decided-by: principal,
    decided-at: uint,
    paid: bool
  }
)

;; Submit quality record
(define-public (submit-quality-record
  (match-id uint)
  (checks (list 20 (string-ascii 80)))
  (results (list 20 uint))
  (pass-threshold uint)
  (notes (string-ascii 400))
)
  (begin
    (asserts! (> (len checks) u0) ERR-INVALID-PARAM)
    (asserts! (> (len results) u0) ERR-INVALID-PARAM)
    (let ((id (+ (var-get qc-record-counter) u1))
          (avg (/ (fold + results u0) (len results))))
      (map-set quality-records { id: id }
        {
          match-id: match-id,
          inspector: tx-sender,
          checks: checks,
          results: results,
          pass-threshold: pass-threshold,
          passed: (>= avg pass-threshold),
          measured-at: stacks-block-height,
          notes: notes
        }
      )
      (var-set qc-record-counter id)
      (ok id)
    )
  )
)

;; Open a quality claim
(define-public (open-claim
  (match-id uint)
  (description (string-ascii 400))
  (evidence-links (list 5 (string-ascii 200)))
)
  (begin
    (asserts! (> (len description) u0) ERR-INVALID-PARAM)
    (let ((id (+ (var-get claim-counter) u1)))
      (map-set quality-claims { id: id }
        {
          match-id: match-id,
          claimant: tx-sender,
          description: description,
          evidence-links: evidence-links,
          opened-at: stacks-block-height,
          status: "open",
          resolution-notes: ""
        }
      )
      (var-set claim-counter id)
      (ok id)
    )
  )
)

;; Resolve a claim (owner arbitrates)
(define-public (resolve-claim
  (claim-id uint)
  (accepted bool)
  (payout-amount uint)
  (resolution-notes (string-ascii 400))
)
  (begin
    (asserts! (is-eq tx-sender (var-get owner)) ERR-NOT-AUTHORIZED)
    (let ((c (unwrap! (map-get? quality-claims { id: claim-id }) ERR-CLAIM-NOT-FOUND)))
      (map-set quality-claims { id: claim-id }
        (merge c { status: (if accepted "accepted" "rejected"), resolution-notes: resolution-notes })
      )
      (map-set claim-payouts { claim-id: claim-id }
        { amount: (if accepted payout-amount u0), decided-by: tx-sender, decided-at: stacks-block-height, paid: false }
      )
      (ok accepted)
    )
  )
)

;; Mark payout as paid
(define-public (mark-payout-paid (claim-id uint))
  (if (is-eq tx-sender (var-get owner))
    (match (map-get? claim-payouts { claim-id: claim-id }) payout
      (begin (map-set claim-payouts { claim-id: claim-id } (merge payout { paid: true })) (ok true))
      (err ERR-CLAIM-NOT-FOUND)
    )
    (err ERR-NOT-AUTHORIZED)
  )
)

;; Read-only
(define-read-only (get-quality-record (id uint)) (map-get? quality-records { id: id }))
(define-read-only (get-claim (id uint)) (map-get? quality-claims { id: id }))
(define-read-only (get-payout (claim-id uint)) (map-get? claim-payouts { claim-id: claim-id }))
(define-read-only (qc-counters) { records: (var-get qc-record-counter), claims: (var-get claim-counter) })
