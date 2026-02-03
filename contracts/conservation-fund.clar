;; Biodiversity Preservation Fund Smart Contract
;; Supports wildlife conservation with transparent, measurable outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-project-not-active (err u106))
(define-constant err-milestone-not-pending (err u107))
(define-constant err-already-voted (err u108))
(define-constant err-invalid-status (err u109))
(define-constant err-paused (err u110))

;; Token ratio: 1 STX = 100 tokens
(define-constant token-ratio u100)

;; Minimum contribution in microSTX
(define-constant min-contribution u1000000)

;; Data Variables
(define-data-var contract-paused bool false)
(define-data-var total-contributions uint u0)
(define-data-var total-tokens-issued uint u0)
(define-data-var total-projects uint u0)
(define-data-var total-milestones uint u0)
(define-data-var total-funds-released uint u0)

;; Data Maps

;; Contributor tracking
(define-map contributors
  principal
  {
    total-contributed: uint,
    token-balance: uint,
    projects-supported: uint,
    last-contribution-block: uint
  }
)

;; Conservation projects
(define-map projects
  uint
  {
    organization: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    target-amount: uint,
    raised-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: uint,
    total-milestones: uint,
    completed-milestones: uint
  }
)

;; Project milestones
(define-map milestones
  {project-id: uint, milestone-id: uint}
  {
    description: (string-ascii 300),
    verification-data: (string-ascii 200),
    amount-allocated: uint,
    status: (string-ascii 20),
    submitted-at: uint,
    verified-at: uint,
    verifier: (optional principal)
  }
)

;; Verified organizations
(define-map verified-organizations
  principal
  {
    name: (string-ascii 100),
    verified: bool,
    projects-count: uint,
    total-funds-received: uint,
    registration-block: uint
  }
)

;; Verifiers authorized to approve milestones
(define-map authorized-verifiers
  principal
  {
    active: bool,
    verifications-count: uint,
    added-at: uint
  }
)

;; Voting records for governance
(define-map votes
  {voter: principal, project-id: uint}
  {
    vote-weight: uint,
    voted-at: uint
  }
)

;; Project votes tally
(define-map project-votes
  uint
  {
    total-votes: uint,
    unique-voters: uint
  }
)

;; Read-only functions

(define-read-only (get-contract-info)
  {
    total-contributions: (var-get total-contributions),
    total-tokens-issued: (var-get total-tokens-issued),
    total-projects: (var-get total-projects),
    total-milestones: (var-get total-milestones),
    total-funds-released: (var-get total-funds-released),
    paused: (var-get contract-paused)
  }
)

(define-read-only (get-contributor-info (contributor principal))
  (map-get? contributors contributor)
)

(define-read-only (get-project-info (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-milestone-info (project-id uint) (milestone-id uint))
  (map-get? milestones {project-id: project-id, milestone-id: milestone-id})
)

(define-read-only (get-organization-info (org principal))
  (map-get? verified-organizations org)
)

(define-read-only (is-verifier (verifier principal))
  (match (map-get? authorized-verifiers verifier)
    verifier-info (get active verifier-info)
    false
  )
)

(define-read-only (get-project-votes (project-id uint))
  (map-get? project-votes project-id)
)

(define-read-only (has-voted (voter principal) (project-id uint))
  (is-some (map-get? votes {voter: voter, project-id: project-id}))
)

(define-read-only (calculate-tokens (stx-amount uint))
  (* stx-amount token-ratio)
)

;; Public functions

;; Contribute to conservation fund
(define-public (contribute (project-id uint) (amount uint))
  (let
    (
      (contributor tx-sender)
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (tokens-to-issue (calculate-tokens amount))
      (current-contributor (default-to
        {total-contributed: u0, token-balance: u0, projects-supported: u0, last-contribution-block: u0}
        (map-get? contributors contributor)
      ))
    )
    (asserts! (not (var-get contract-paused)) err-paused)
    (asserts! (>= amount min-contribution) err-invalid-amount)
    (asserts! (is-eq (get status project) "active") err-project-not-active)
    
    ;; Transfer STX from contributor
    (try! (stx-transfer? amount contributor (as-contract tx-sender)))
    
    ;; Update contributor data
    (map-set contributors contributor
      {
        total-contributed: (+ (get total-contributed current-contributor) amount),
        token-balance: (+ (get token-balance current-contributor) tokens-to-issue),
        projects-supported: (+ (get projects-supported current-contributor) u1),
        last-contribution-block: stacks-block-height
      }
    )
    
    ;; Update project data
    (map-set projects project-id
      (merge project {raised-amount: (+ (get raised-amount project) amount)})
    )
    
    ;; Update global stats
    (var-set total-contributions (+ (var-get total-contributions) amount))
    (var-set total-tokens-issued (+ (var-get total-tokens-issued) tokens-to-issue))
    
    (ok tokens-to-issue)
  )
)

;; Register as verified organization
(define-public (register-organization (org-name (string-ascii 100)))
  (let
    (
      (org tx-sender)
    )
    (asserts! (is-none (map-get? verified-organizations org)) err-already-exists)
    
    (map-set verified-organizations org
      {
        name: org-name,
        verified: false,
        projects-count: u0,
        total-funds-received: u0,
        registration-block: stacks-block-height
      }
    )
    (ok true)
  )
)

;; Create conservation project
(define-public (create-project (name (string-ascii 100)) (description (string-ascii 500)) (target-amount uint))
  (let
    (
      (org tx-sender)
      (org-info (unwrap! (map-get? verified-organizations org) err-unauthorized))
      (project-id (+ (var-get total-projects) u1))
    )
    (asserts! (get verified org-info) err-unauthorized)
    (asserts! (> target-amount u0) err-invalid-amount)
    
    (map-set projects project-id
      {
        organization: org,
        name: name,
        description: description,
        target-amount: target-amount,
        raised-amount: u0,
        status: "active",
        created-at: stacks-block-height,
        completed-at: u0,
        total-milestones: u0,
        completed-milestones: u0
      }
    )
    
    (map-set verified-organizations org
      (merge org-info {projects-count: (+ (get projects-count org-info) u1)})
    )
    
    (var-set total-projects project-id)
    (ok project-id)
  )
)

;; Add milestone to project
(define-public (add-milestone (project-id uint) (description (string-ascii 300)) (amount-allocated uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (milestone-id (+ (get total-milestones project) u1))
    )
    (asserts! (is-eq (get organization project) tx-sender) err-unauthorized)
    (asserts! (> amount-allocated u0) err-invalid-amount)
    
    (map-set milestones
      {project-id: project-id, milestone-id: milestone-id}
      {
        description: description,
        verification-data: "",
        amount-allocated: amount-allocated,
        status: "pending",
        submitted-at: u0,
        verified-at: u0,
        verifier: none
      }
    )
    
    (map-set projects project-id
      (merge project {total-milestones: milestone-id})
    )
    
    (var-set total-milestones (+ (var-get total-milestones) u1))
    (ok milestone-id)
  )
)

;; Submit milestone for verification
(define-public (submit-milestone (project-id uint) (milestone-id uint) (verification-data (string-ascii 200)))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (milestone (unwrap! (map-get? milestones {project-id: project-id, milestone-id: milestone-id}) err-not-found))
    )
    (asserts! (is-eq (get organization project) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status milestone) "pending") err-milestone-not-pending)
    
    (map-set milestones
      {project-id: project-id, milestone-id: milestone-id}
      (merge milestone
        {
          verification-data: verification-data,
          status: "submitted",
          submitted-at: stacks-block-height
        }
      )
    )
    (ok true)
  )
)

;; Verify milestone and release funds
(define-public (verify-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (verifier tx-sender)
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (milestone (unwrap! (map-get? milestones {project-id: project-id, milestone-id: milestone-id}) err-not-found))
      (org-info (unwrap! (map-get? verified-organizations (get organization project)) err-not-found))
    )
    (asserts! (is-verifier verifier) err-unauthorized)
    (asserts! (is-eq (get status milestone) "submitted") err-invalid-status)
    
    ;; Release funds to organization
    (try! (as-contract (stx-transfer? (get amount-allocated milestone) tx-sender (get organization project))))
    
    ;; Update milestone status
    (map-set milestones
      {project-id: project-id, milestone-id: milestone-id}
      (merge milestone
        {
          status: "verified",
          verified-at: stacks-block-height,
          verifier: (some verifier)
        }
      )
    )
    
    ;; Update project
    (map-set projects project-id
      (merge project {completed-milestones: (+ (get completed-milestones project) u1)})
    )
    
    ;; Update organization stats
    (map-set verified-organizations (get organization project)
      (merge org-info {total-funds-received: (+ (get total-funds-received org-info) (get amount-allocated milestone))})
    )
    
    ;; Update global stats
    (var-set total-funds-released (+ (var-get total-funds-released) (get amount-allocated milestone)))
    
    (ok true)
  )
)

;; Vote for project
(define-public (vote-for-project (project-id uint))
  (let
    (
      (voter tx-sender)
      (contributor-info (unwrap! (map-get? contributors voter) err-unauthorized))
      (vote-weight (get token-balance contributor-info))
      (current-votes (default-to {total-votes: u0, unique-voters: u0} (map-get? project-votes project-id)))
    )
    (asserts! (> vote-weight u0) err-unauthorized)
    (asserts! (not (has-voted voter project-id)) err-already-voted)
    
    (map-set votes
      {voter: voter, project-id: project-id}
      {
        vote-weight: vote-weight,
        voted-at: stacks-block-height
      }
    )
    
    (map-set project-votes project-id
      {
        total-votes: (+ (get total-votes current-votes) vote-weight),
        unique-voters: (+ (get unique-voters current-votes) u1)
      }
    )
    
    (ok true)
  )
)

;; Admin functions

(define-public (verify-organization (org principal))
  (let
    (
      (org-info (unwrap! (map-get? verified-organizations org) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set verified-organizations org
      (merge org-info {verified: true})
    )
    (ok true)
  )
)

(define-public (add-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set authorized-verifiers verifier
      {
        active: true,
        verifications-count: u0,
        added-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-verifier (verifier principal))
  (let
    (
      (verifier-info (unwrap! (map-get? authorized-verifiers verifier) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set authorized-verifiers verifier
      (merge verifier-info {active: false})
    )
    (ok true)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok true)
  )
)

(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set projects project-id
      (merge project {status: new-status})
    )
    (ok true)
  )
)

;; title: conservation-fund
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

