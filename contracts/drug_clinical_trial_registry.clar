;; title: drug_clinical_trial_registry
;; version: 1.0.0
;; summary: Smart contract for Drug Clinical Trial Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var trial-counter uint u0)

(define-map trials
  { trial-id: uint }
  {
    drug-name: (string-ascii 100),
    status: (string-ascii 20),
    phase: (string-ascii 10),
    enrollment-count: uint,
    start-block: uint,
    principal-investigator: principal,
    created-at: uint
  }
)

(define-map trial-participants
  { trial-id: uint, participant: principal }
  {
    enrollment-date: uint,
    status: (string-ascii 20)
  }
)

(define-map trial-results
  { trial-id: uint }
  {
    completion-date: uint,
    efficacy-rate: uint,
    adverse-events: uint,
    approved: bool
  }
)

(define-read-only (get-trial (trial-id uint))
  (map-get? trials { trial-id: trial-id })
)

(define-read-only (get-participant-status (trial-id uint) (participant principal))
  (map-get? trial-participants { trial-id: trial-id, participant: participant })
)

(define-read-only (get-trial-results (trial-id uint))
  (map-get? trial-results { trial-id: trial-id })
)

(define-public (register-trial (drug-name (string-ascii 100)) (phase (string-ascii 10)))
  (let
    (
      (new-trial-id (+ (var-get trial-counter) u1))
    )
    (if (is-eq phase "Phase 1")
      (begin
        (map-set trials
          { trial-id: new-trial-id }
          {
            drug-name: drug-name,
            status: "active",
            phase: phase,
            enrollment-count: u0,
            start-block: burn-block-height,
            principal-investigator: tx-sender,
            created-at: burn-block-height
          }
        )
        (var-set trial-counter new-trial-id)
        (ok new-trial-id)
      )
      (err ERR-INVALID-STATUS)
    )
  )
)

(define-public (enroll-participant (trial-id uint))
  (let
    (
      (trial (map-get? trials { trial-id: trial-id }))
    )
    (match trial
      trial-data
      (let
        (
          (new-count (+ (get enrollment-count trial-data) u1))
        )
        (map-set trial-participants
          { trial-id: trial-id, participant: tx-sender }
          {
            enrollment-date: burn-block-height,
            status: "enrolled"
          }
        )
        (map-set trials
          { trial-id: trial-id }
          (merge trial-data { enrollment-count: new-count })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-trial-status (trial-id uint) (new-status (string-ascii 20)))
  (let
    (
      (trial (map-get? trials { trial-id: trial-id }))
    )
    (if (is-eq tx-sender CONTRACT-OWNER)
      (match trial
        trial-data
        (begin
          (map-set trials
            { trial-id: trial-id }
            (merge trial-data { status: new-status })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (submit-trial-results (trial-id uint) (efficacy-rate uint) (adverse-events uint))
  (let
    (
      (trial (map-get? trials { trial-id: trial-id }))
    )
    (match trial
      trial-data
      (if (is-eq tx-sender (get principal-investigator trial-data))
        (begin
          (map-set trial-results
            { trial-id: trial-id }
            {
              completion-date: burn-block-height,
              efficacy-rate: efficacy-rate,
              adverse-events: adverse-events,
              approved: false
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (approve-trial-results (trial-id uint))
  (let
    (
      (results (map-get? trial-results { trial-id: trial-id }))
    )
    (if (is-eq tx-sender CONTRACT-OWNER)
      (match results
        results-data
        (begin
          (map-set trial-results
            { trial-id: trial-id }
            (merge results-data { approved: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)
