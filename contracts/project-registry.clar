;; Project Registry Contract
;; Manages carbon offset project registration, verification, and impact tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-exists (err u104))

;; Data Variables
(define-data-var project-id-nonce uint u0)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    developer: principal,
    location: (string-ascii 100),
    project-type: (string-ascii 50),
    estimated-co2-reduction: uint,
    verification-standard: (string-ascii 50),
    status: (string-ascii 20),
    created-at: uint,
    verified-at: (optional uint),
    verifier: (optional principal)
  }
)

(define-map project-impacts
  { project-id: uint }
  {
    measured-co2-reduction: uint,
    measurement-period-start: uint,
    measurement-period-end: uint,
    measurement-method: (string-ascii 100),
    verified: bool,
    last-updated: uint
  }
)

(define-map verifiers
  { verifier: principal }
  {
    name: (string-ascii 100),
    accreditation: (string-ascii 100),
    active: bool,
    registered-at: uint
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-project-impact (project-id uint))
  (map-get? project-impacts { project-id: project-id })
)

(define-read-only (get-verifier (verifier principal))
  (map-get? verifiers { verifier: verifier })
)

(define-read-only (get-current-project-id)
  (var-get project-id-nonce)
)

(define-read-only (is-verified-project (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (is-eq (get status project) "verified")
    false
  )
)

;; Public functions
(define-public (register-project
  (name (string-ascii 100))
  (location (string-ascii 100))
  (project-type (string-ascii 50))
  (estimated-co2-reduction uint)
  (verification-standard (string-ascii 50))
)
  (let
    (
      (new-project-id (+ (var-get project-id-nonce) u1))
    )
    (map-set projects
      { project-id: new-project-id }
      {
        name: name,
        developer: tx-sender,
        location: location,
        project-type: project-type,
        estimated-co2-reduction: estimated-co2-reduction,
        verification-standard: verification-standard,
        status: "pending",
        created-at: stacks-block-height,
        verified-at: none,
        verifier: none
      }
    )
    (var-set project-id-nonce new-project-id)
    (ok new-project-id)
  )
)

(define-public (register-verifier
  (verifier principal)
  (name (string-ascii 100))
  (accreditation (string-ascii 100))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? verifiers { verifier: verifier })) err-already-exists)
    (map-set verifiers
      { verifier: verifier }
      {
        name: name,
        accreditation: accreditation,
        active: true,
        registered-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (verify-project (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
      (verifier-info (unwrap! (map-get? verifiers { verifier: tx-sender }) err-unauthorized))
    )
    (asserts! (get active verifier-info) err-unauthorized)
    (asserts! (is-eq (get status project) "pending") err-invalid-status)
    (map-set projects
      { project-id: project-id }
      (merge project {
        status: "verified",
        verified-at: (some stacks-block-height),
        verifier: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (record-impact
  (project-id uint)
  (measured-co2-reduction uint)
  (measurement-period-start uint)
  (measurement-period-end uint)
  (measurement-method (string-ascii 100))
)
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq (get developer project) tx-sender) err-unauthorized)
    (map-set project-impacts
      { project-id: project-id }
      {
        measured-co2-reduction: measured-co2-reduction,
        measurement-period-start: measurement-period-start,
        measurement-period-end: measurement-period-end,
        measurement-method: measurement-method,
        verified: false,
        last-updated: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (verify-impact (project-id uint))
  (let
    (
      (impact (unwrap! (map-get? project-impacts { project-id: project-id }) err-not-found))
      (verifier-info (unwrap! (map-get? verifiers { verifier: tx-sender }) err-unauthorized))
    )
    (asserts! (get active verifier-info) err-unauthorized)
    (map-set project-impacts
      { project-id: project-id }
      (merge impact {
        verified: true,
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

(define-public (deactivate-verifier (verifier principal))
  (let
    (
      (verifier-info (unwrap! (map-get? verifiers { verifier: verifier }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set verifiers
      { verifier: verifier }
      (merge verifier-info { active: false })
    )
    (ok true)
  )
)


