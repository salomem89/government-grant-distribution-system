;; title: government_grant_distribution_system
;; version: 1.0.0
;; summary: Smart contract for Government Grant Distribution System

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-INSUFFICIENT-FUNDS u402)
(define-constant ERR-ALREADY-CLAIMED u403)

(define-data-var total-grants-distributed uint u0)
(define-data-var grant-counter uint u0)

(define-map grants
  { grant-id: uint }
  {
    title: (string-ascii 100),
    amount: uint,
    recipient: principal,
    status: (string-ascii 20),
    created-at: uint,
    claimed-at: (optional uint)
  }
)

(define-map grant-applicants
  { applicant: principal }
  {
    total-claimed: uint,
    last-claim-block: uint
  }
)

(define-map grant-approvals
  { grant-id: uint, approver: principal }
  { approved: bool, approved-at: uint }
)

(define-public (create-grant (title (string-ascii 100)) (amount uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (if (> amount u0)
      (let (
        (grant-id (+ (var-get grant-counter) u1))
      )
        (var-set grant-counter grant-id)
        (map-set grants
          { grant-id: grant-id }
          {
            title: title,
            amount: amount,
            recipient: tx-sender,
            status: "pending",
            created-at: burn-block-height,
            claimed-at: none
          }
        )
        (ok grant-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (approve-grant (grant-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (match (map-get? grants { grant-id: grant-id })
      grant (begin
        (map-set grant-approvals
          { grant-id: grant-id, approver: tx-sender }
          { approved: true, approved-at: burn-block-height }
        )
        (map-set grants
          { grant-id: grant-id }
          (merge grant { status: "approved" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (claim-grant (grant-id uint))
  (match (map-get? grants { grant-id: grant-id })
    grant (if (is-eq (get status grant) "approved")
      (if (is-none (get claimed-at grant))
        (let (
          (amount (get amount grant))
          (applicant tx-sender)
        )
          (map-set grants
            { grant-id: grant-id }
            (merge grant { 
              claimed-at: (some burn-block-height),
              status: "claimed"
            })
          )
          (map-set grant-applicants
            { applicant: applicant }
            {
              total-claimed: (+ (default-to u0 (get total-claimed (map-get? grant-applicants { applicant: applicant }))) amount),
              last-claim-block: burn-block-height
            }
          )
          (var-set total-grants-distributed (+ (var-get total-grants-distributed) amount))
          (ok amount)
        )
        (err ERR-ALREADY-CLAIMED)
      )
      (err ERR-INVALID-AMOUNT)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (reject-grant (grant-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (match (map-get? grants { grant-id: grant-id })
      grant (begin
        (map-set grants
          { grant-id: grant-id }
          (merge grant { status: "rejected" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-grant-info (grant-id uint))
  (map-get? grants { grant-id: grant-id })
)

(define-read-only (get-applicant-stats (applicant principal))
  (map-get? grant-applicants { applicant: applicant })
)

(define-read-only (get-total-distributed)
  (var-get total-grants-distributed)
)
