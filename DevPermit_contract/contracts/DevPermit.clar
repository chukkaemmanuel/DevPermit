;; title: DevPermit
;; version: 1.0.0
;; summary: Transparent development voting platform for land-use authorization and construction permit approvals
;; description: This contract enables multi-stage approval workflows for development permits with oracle-verified compliance

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-invalid-stage (err u104))
(define-constant err-already-exists (err u105))
(define-constant err-permit-finalized (err u106))
(define-constant err-voting-closed (err u107))
(define-constant err-not-oracle (err u108))
(define-constant err-invalid-status (err u109))

;; Permit stages
(define-constant stage-initial u0)
(define-constant stage-environmental-review u1)
(define-constant stage-zoning-review u2)
(define-constant stage-public-comment u3)
(define-constant stage-final-approval u4)
(define-constant stage-approved u5)
(define-constant stage-rejected u6)

;; Vote types
(define-constant vote-approve u1)
(define-constant vote-reject u2)

;; data vars
(define-data-var permit-nonce uint u0)
(define-data-var oracle-address (optional principal) none)

;; data maps

;; Permit details
(define-map permits
  uint
  {
    applicant: principal,
    property-address: (string-ascii 256),
    permit-type: (string-ascii 64),
    current-stage: uint,
    status: (string-ascii 32),
    created-at: uint,
    updated-at: uint,
    finalized: bool,
    compliance-verified: bool
  }
)

;; Stage-specific voting data
(define-map stage-votes
  { permit-id: uint, stage: uint }
  {
    approve-count: uint,
    reject-count: uint,
    voting-deadline: uint,
    required-approvals: uint,
    stage-passed: bool
  }
)

;; Individual voter records
(define-map voter-records
  { permit-id: uint, stage: uint, voter: principal }
  {
    vote: uint,
    voted-at: uint
  }
)

;; Authorized voters/reviewers per stage
(define-map authorized-reviewers
  { stage: uint, reviewer: principal }
  bool
)

;; Compliance data from oracle
(define-map compliance-reports
  uint
  {
    permit-id: uint,
    report-hash: (buff 32),
    verified-at: uint,
    compliant: bool,
    oracle: principal
  }
)

;; Oracle authorization
(define-map oracles
  principal
  bool
)

;; public functions

;; Initialize oracle
(define-public (set-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set oracles oracle true)
    (var-set oracle-address (some oracle))
    (ok true)
  )
)

;; Add authorized reviewer for a specific stage
(define-public (add-reviewer (stage uint) (reviewer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-reviewers { stage: stage, reviewer: reviewer } true))
  )
)

;; Remove reviewer authorization
(define-public (remove-reviewer (stage uint) (reviewer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-delete authorized-reviewers { stage: stage, reviewer: reviewer }))
  )
)

;; Submit a new development permit application
(define-public (submit-permit (property-address (string-ascii 256)) (permit-type (string-ascii 64)))
  (let
    (
      (permit-id (+ (var-get permit-nonce) u1))
      (current-height stacks-block-height)
    )
    (map-set permits permit-id
      {
        applicant: tx-sender,
        property-address: property-address,
        permit-type: permit-type,
        current-stage: stage-initial,
        status: "pending",
        created-at: current-height,
        updated-at: current-height,
        finalized: false,
        compliance-verified: false
      }
    )
    ;; Initialize voting for first stage (environmental review)
    (map-set stage-votes
      { permit-id: permit-id, stage: stage-environmental-review }
      {
        approve-count: u0,
        reject-count: u0,
        voting-deadline: (+ current-height u1440), ;; ~10 days (144 blocks/day)
        required-approvals: u3,
        stage-passed: false
      }
    )
    (var-set permit-nonce permit-id)
    (ok permit-id)
  )
)

;; Cast vote on a permit at specific stage
(define-public (cast-vote (permit-id uint) (stage uint) (vote uint))
  (let
    (
      (permit (unwrap! (map-get? permits permit-id) err-not-found))
      (stage-vote-data (unwrap! (map-get? stage-votes { permit-id: permit-id, stage: stage }) err-invalid-stage))
      (voter-key { permit-id: permit-id, stage: stage, voter: tx-sender })
    )
    ;; Validations
    (asserts! (is-authorized-reviewer stage tx-sender) err-unauthorized)
    (asserts! (is-none (map-get? voter-records voter-key)) err-already-voted)
    (asserts! (not (get finalized permit)) err-permit-finalized)
    (asserts! (<= stacks-block-height (get voting-deadline stage-vote-data)) err-voting-closed)
    (asserts! (is-eq (get current-stage permit) stage) err-invalid-stage)
    (asserts! (or (is-eq vote vote-approve) (is-eq vote vote-reject)) err-invalid-status)

    ;; Record vote
    (map-set voter-records voter-key
      {
        vote: vote,
        voted-at: stacks-block-height
      }
    )

    ;; Update vote counts
    (map-set stage-votes
      { permit-id: permit-id, stage: stage }
      (merge stage-vote-data
        {
          approve-count: (if (is-eq vote vote-approve)
            (+ (get approve-count stage-vote-data) u1)
            (get approve-count stage-vote-data)),
          reject-count: (if (is-eq vote vote-reject)
            (+ (get reject-count stage-vote-data) u1)
            (get reject-count stage-vote-data))
        }
      )
    )

    (ok true)
  )
)

;; Progress permit to next stage after voting concludes
(define-public (advance-stage (permit-id uint))
  (let
    (
      (permit (unwrap! (map-get? permits permit-id) err-not-found))
      (current-stage (get current-stage permit))
      (stage-vote-data (unwrap! (map-get? stage-votes { permit-id: permit-id, stage: current-stage }) err-invalid-stage))
    )
    ;; Only permit applicant or contract owner can advance
    (asserts! (or (is-eq tx-sender (get applicant permit)) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (not (get finalized permit)) err-permit-finalized)

    ;; Check if stage passed
    (if (>= (get approve-count stage-vote-data) (get required-approvals stage-vote-data))
      ;; Stage passed
      (begin
        ;; Mark current stage as passed
        (map-set stage-votes
          { permit-id: permit-id, stage: current-stage }
          (merge stage-vote-data { stage-passed: true })
        )

        ;; Determine next stage
        (let ((next-stage (+ current-stage u1)))
          (if (is-eq next-stage stage-final-approval)
            ;; Final approval - check compliance before approving
            (if (get compliance-verified permit)
              (begin
                (map-set permits permit-id
                  (merge permit {
                    current-stage: stage-approved,
                    status: "approved",
                    updated-at: stacks-block-height,
                    finalized: true
                  })
                )
                (ok "permit-approved")
              )
              (ok "awaiting-compliance-verification")
            )
            ;; Move to next stage and initialize voting
            (begin
              (map-set permits permit-id
                (merge permit {
                  current-stage: next-stage,
                  updated-at: stacks-block-height
                })
              )
              (map-set stage-votes
                { permit-id: permit-id, stage: next-stage }
                {
                  approve-count: u0,
                  reject-count: u0,
                  voting-deadline: (+ stacks-block-height u1440),
                  required-approvals: u3,
                  stage-passed: false
                }
              )
              (ok "stage-advanced")
            )
          )
        )
      )
      ;; Stage failed
      (begin
        (map-set permits permit-id
          (merge permit {
            current-stage: stage-rejected,
            status: "rejected",
            updated-at: stacks-block-height,
            finalized: true
          })
        )
        (ok "permit-rejected")
      )
    )
  )
)

;; Oracle submits compliance verification
(define-public (submit-compliance-report
  (permit-id uint)
  (report-hash (buff 32))
  (compliant bool))
  (let
    (
      (permit (unwrap! (map-get? permits permit-id) err-not-found))
    )
    ;; Verify oracle authorization
    (asserts! (default-to false (map-get? oracles tx-sender)) err-not-oracle)
    (asserts! (not (get finalized permit)) err-permit-finalized)

    ;; Record compliance report
    (map-set compliance-reports permit-id
      {
        permit-id: permit-id,
        report-hash: report-hash,
        verified-at: stacks-block-height,
        compliant: compliant,
        oracle: tx-sender
      }
    )

    ;; Update permit compliance status
    (map-set permits permit-id
      (merge permit {
        compliance-verified: compliant,
        updated-at: stacks-block-height
      })
    )

    (ok true)
  )
)

;; Emergency reject permit (owner only)
(define-public (emergency-reject (permit-id uint) (reason (string-ascii 256)))
  (let
    (
      (permit (unwrap! (map-get? permits permit-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set permits permit-id
      (merge permit {
        current-stage: stage-rejected,
        status: "rejected-emergency",
        updated-at: stacks-block-height,
        finalized: true
      })
    )
    (ok true)
  )
)

;; read only functions

;; Get permit details
(define-read-only (get-permit (permit-id uint))
  (map-get? permits permit-id)
)

;; Get stage voting data
(define-read-only (get-stage-votes (permit-id uint) (stage uint))
  (map-get? stage-votes { permit-id: permit-id, stage: stage })
)

;; Get voter record
(define-read-only (get-voter-record (permit-id uint) (stage uint) (voter principal))
  (map-get? voter-records { permit-id: permit-id, stage: stage, voter: voter })
)

;; Check if reviewer is authorized for stage
(define-read-only (is-authorized-reviewer (stage uint) (reviewer principal))
  (default-to false (map-get? authorized-reviewers { stage: stage, reviewer: reviewer }))
)

;; Get compliance report
(define-read-only (get-compliance-report (permit-id uint))
  (map-get? compliance-reports permit-id)
)

;; Check if address is authorized oracle
(define-read-only (is-oracle (address principal))
  (default-to false (map-get? oracles address))
)

;; Get current permit nonce
(define-read-only (get-permit-nonce)
  (ok (var-get permit-nonce))
)

;; Get stage name (helper for readability)
(define-read-only (get-stage-name (stage uint))
  (if (is-eq stage stage-initial)
    (ok "initial")
    (if (is-eq stage stage-environmental-review)
      (ok "environmental-review")
      (if (is-eq stage stage-zoning-review)
        (ok "zoning-review")
        (if (is-eq stage stage-public-comment)
          (ok "public-comment")
          (if (is-eq stage stage-final-approval)
            (ok "final-approval")
            (if (is-eq stage stage-approved)
              (ok "approved")
              (if (is-eq stage stage-rejected)
                (ok "rejected")
                err-invalid-stage
              )
            )
          )
        )
      )
    )
  )
)

;; private functions
;; (none needed for this implementation)
