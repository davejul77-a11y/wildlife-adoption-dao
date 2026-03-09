;; Wildlife Adoption DAO
;; A decentralized platform for wildlife conservation through NFT-based animal adoptions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-proposal-closed (err u106))
(define-constant err-insufficient-funds (err u107))
(define-constant err-not-owner (err u108))
(define-constant err-invalid-parameters (err u109))
(define-constant err-adoption-exists (err u110))

;; Data Variables
(define-data-var animal-id-nonce uint u0)
(define-data-var adoption-id-nonce uint u0)
(define-data-var proposal-id-nonce uint u0)
(define-data-var total-treasury uint u0)
(define-data-var min-proposal-threshold uint u1000000)

;; Data Maps

;; Animal registry with detailed species information
(define-map animals
  { animal-id: uint }
  {
    species-name: (string-ascii 100),
    scientific-name: (string-ascii 100),
    conservation-status: (string-ascii 50),
    population-estimate: uint,
    habitat: (string-ascii 200),
    registrar: principal,
    active: bool,
    total-adoptions: uint,
    funds-raised: uint
  }
)

;; Adoption certificates as NFTs
(define-map adoption-certificates
  { adoption-id: uint }
  {
    animal-id: uint,
    adopter: principal,
    adoption-date: uint,
    contribution-amount: uint,
    certificate-uri: (string-ascii 256),
    active: bool
  }
)

;; Track adoptions by owner
(define-map adopter-certificates
  { adopter: principal, adoption-id: uint }
  { owned: bool }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 200),
    description: (string-ascii 500),
    animal-id: uint,
    funding-amount: uint,
    votes-for: uint,
    votes-against: uint,
    start-block: uint,
    end-block: uint,
    executed: bool,
    passed: bool
  }
)

;; Track votes per proposal per voter
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

;; Authorized registrars who can add animals
(define-map authorized-registrars
  { registrar: principal }
  { authorized: bool }
)

;; Conservation organization registry
(define-map conservation-orgs
  { organization: principal }
  {
    org-name: (string-ascii 100),
    verified: bool,
    total-received: uint
  }
)

;; Species-specific donation tracking
(define-map species-donations
  { animal-id: uint, donor: principal }
  { total-donated: uint }
)

;; Read-only functions

(define-read-only (get-animal (animal-id uint))
  (map-get? animals { animal-id: animal-id })
)

(define-read-only (get-adoption-certificate (adoption-id uint))
  (map-get? adoption-certificates { adoption-id: adoption-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-treasury-balance)
  (ok (var-get total-treasury))
)

(define-read-only (check-adoption-ownership (adopter principal) (adoption-id uint))
  (default-to false 
    (get owned (map-get? adopter-certificates { adopter: adopter, adoption-id: adoption-id }))
  )
)

(define-read-only (is-authorized-registrar (registrar principal))
  (default-to false
    (get authorized (map-get? authorized-registrars { registrar: registrar }))
  )
)

(define-read-only (get-conservation-org (organization principal))
  (map-get? conservation-orgs { organization: organization })
)

(define-read-only (get-animal-donations (animal-id uint) (donor principal))
  (default-to u0
    (get total-donated (map-get? species-donations { animal-id: animal-id, donor: donor }))
  )
)

(define-read-only (get-total-adoptions (animal-id uint))
  (ok (default-to u0
    (get total-adoptions (map-get? animals { animal-id: animal-id }))
  ))
)

(define-read-only (get-animal-funds-raised (animal-id uint))
  (ok (default-to u0
    (get funds-raised (map-get? animals { animal-id: animal-id }))
  ))
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (get-current-animal-id)
  (ok (var-get animal-id-nonce))
)

(define-read-only (get-current-adoption-id)
  (ok (var-get adoption-id-nonce))
)

(define-read-only (get-current-proposal-id)
  (ok (var-get proposal-id-nonce))
)

;; Public functions

;; Administrative functions

(define-public (authorize-registrar (registrar principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-registrars
      { registrar: registrar }
      { authorized: true }
    ))
  )
)

(define-public (revoke-registrar (registrar principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-registrars
      { registrar: registrar }
      { authorized: false }
    ))
  )
)

(define-public (register-conservation-org (org-name (string-ascii 100)))
  (begin
    (asserts! (is-none (map-get? conservation-orgs { organization: tx-sender })) err-already-exists)
    (ok (map-set conservation-orgs
      { organization: tx-sender }
      {
        org-name: org-name,
        verified: false,
        total-received: u0
      }
    ))
  )
)

(define-public (verify-conservation-org (organization principal))
  (let
    (
      (org-data (unwrap! (map-get? conservation-orgs { organization: organization }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set conservation-orgs
      { organization: organization }
      (merge org-data { verified: true })
    ))
  )
)

;; Animal management functions

(define-public (register-animal 
  (species-name (string-ascii 100))
  (scientific-name (string-ascii 100))
  (conservation-status (string-ascii 50))
  (population-estimate uint)
  (habitat (string-ascii 200))
)
  (let
    (
      (new-animal-id (+ (var-get animal-id-nonce) u1))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-authorized-registrar tx-sender)) err-unauthorized)
    (asserts! (> (len species-name) u0) err-invalid-parameters)
    (asserts! (> population-estimate u0) err-invalid-parameters)
    
    (map-set animals
      { animal-id: new-animal-id }
      {
        species-name: species-name,
        scientific-name: scientific-name,
        conservation-status: conservation-status,
        population-estimate: population-estimate,
        habitat: habitat,
        registrar: tx-sender,
        active: true,
        total-adoptions: u0,
        funds-raised: u0
      }
    )
    (var-set animal-id-nonce new-animal-id)
    (ok new-animal-id)
  )
)

(define-public (update-animal-status
  (animal-id uint)
  (conservation-status (string-ascii 50))
  (population-estimate uint)
)
  (let
    (
      (animal-data (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get registrar animal-data))) err-unauthorized)
    (asserts! (> population-estimate u0) err-invalid-parameters)
    
    (ok (map-set animals
      { animal-id: animal-id }
      (merge animal-data {
        conservation-status: conservation-status,
        population-estimate: population-estimate
      })
    ))
  )
)

(define-public (deactivate-animal (animal-id uint))
  (let
    (
      (animal-data (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get registrar animal-data))) err-unauthorized)
    
    (ok (map-set animals
      { animal-id: animal-id }
      (merge animal-data { active: false })
    ))
  )
)

;; Adoption functions

(define-public (adopt-animal
  (animal-id uint)
  (contribution-amount uint)
  (certificate-uri (string-ascii 256))
)
  (let
    (
      (new-adoption-id (+ (var-get adoption-id-nonce) u1))
      (animal-data (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
      (current-donations (get-animal-donations animal-id tx-sender))
    )
    (asserts! (get active animal-data) err-not-found)
    (asserts! (> contribution-amount u0) err-invalid-amount)
    
    ;; Create adoption certificate
    (map-set adoption-certificates
      { adoption-id: new-adoption-id }
      {
        animal-id: animal-id,
        adopter: tx-sender,
        adoption-date: stacks-block-height,
        contribution-amount: contribution-amount,
        certificate-uri: certificate-uri,
        active: true
      }
    )
    
    ;; Track ownership
    (map-set adopter-certificates
      { adopter: tx-sender, adoption-id: new-adoption-id }
      { owned: true }
    )
    
    ;; Update animal statistics
    (map-set animals
      { animal-id: animal-id }
      (merge animal-data {
        total-adoptions: (+ (get total-adoptions animal-data) u1),
        funds-raised: (+ (get funds-raised animal-data) contribution-amount)
      })
    )
    
    ;; Track donor contributions
    (map-set species-donations
      { animal-id: animal-id, donor: tx-sender }
      { total-donated: (+ current-donations contribution-amount) }
    )
    
    ;; Update treasury
    (var-set total-treasury (+ (var-get total-treasury) contribution-amount))
    (var-set adoption-id-nonce new-adoption-id)
    
    (ok new-adoption-id)
  )
)

(define-public (transfer-adoption
  (adoption-id uint)
  (recipient principal)
)
  (let
    (
      (adoption-data (unwrap! (map-get? adoption-certificates { adoption-id: adoption-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get adopter adoption-data)) err-not-owner)
    (asserts! (get active adoption-data) err-not-found)
    (asserts! (not (is-eq tx-sender recipient)) err-invalid-parameters)
    
    ;; Remove from current owner
    (map-set adopter-certificates
      { adopter: tx-sender, adoption-id: adoption-id }
      { owned: false }
    )
    
    ;; Add to new owner
    (map-set adopter-certificates
      { adopter: recipient, adoption-id: adoption-id }
      { owned: true }
    )
    
    ;; Update certificate
    (ok (map-set adoption-certificates
      { adoption-id: adoption-id }
      (merge adoption-data { adopter: recipient })
    ))
  )
)

(define-public (burn-adoption-certificate (adoption-id uint))
  (let
    (
      (adoption-data (unwrap! (map-get? adoption-certificates { adoption-id: adoption-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get adopter adoption-data)) err-not-owner)
    (asserts! (get active adoption-data) err-not-found)
    
    ;; Remove ownership
    (map-set adopter-certificates
      { adopter: tx-sender, adoption-id: adoption-id }
      { owned: false }
    )
    
    ;; Deactivate certificate
    (ok (map-set adoption-certificates
      { adoption-id: adoption-id }
      (merge adoption-data { active: false })
    ))
  )
)

;; Donation functions

(define-public (donate-to-species (animal-id uint) (amount uint))
  (let
    (
      (animal-data (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
      (current-donations (get-animal-donations animal-id tx-sender))
    )
    (asserts! (get active animal-data) err-not-found)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Update animal funds
    (map-set animals
      { animal-id: animal-id }
      (merge animal-data {
        funds-raised: (+ (get funds-raised animal-data) amount)
      })
    )
    
    ;; Track donor contributions
    (map-set species-donations
      { animal-id: animal-id, donor: tx-sender }
      { total-donated: (+ current-donations amount) }
    )
    
    ;; Update treasury
    (var-set total-treasury (+ (var-get total-treasury) amount))
    (ok true)
  )
)

;; Governance functions

(define-public (create-proposal
  (title (string-ascii 200))
  (description (string-ascii 500))
  (animal-id uint)
  (funding-amount uint)
  (voting-period uint)
)
  (let
    (
      (new-proposal-id (+ (var-get proposal-id-nonce) u1))
      (animal-data (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
    )
    (asserts! (> (len title) u0) err-invalid-parameters)
    (asserts! (> funding-amount u0) err-invalid-amount)
    (asserts! (>= (var-get total-treasury) funding-amount) err-insufficient-funds)
    (asserts! (> voting-period u0) err-invalid-parameters)
    
    (map-set proposals
      { proposal-id: new-proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        animal-id: animal-id,
        funding-amount: funding-amount,
        votes-for: u0,
        votes-against: u0,
        start-block: stacks-block-height,
        end-block: (+ stacks-block-height voting-period),
        executed: false,
        passed: false
      }
    )
    
    (var-set proposal-id-nonce new-proposal-id)
    (ok new-proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool) (vote-weight uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
    )
    (asserts! (not (has-voted proposal-id tx-sender)) err-already-voted)
    (asserts! (<= stacks-block-height (get end-block proposal-data)) err-proposal-closed)
    (asserts! (not (get executed proposal-data)) err-proposal-closed)
    (asserts! (> vote-weight u0) err-invalid-parameters)
    
    ;; Record vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { vote: vote-for, weight: vote-weight }
    )
    
    ;; Update proposal vote counts
    (ok (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data {
        votes-for: (if vote-for 
          (+ (get votes-for proposal-data) vote-weight)
          (get votes-for proposal-data)
        ),
        votes-against: (if vote-for
          (get votes-against proposal-data)
          (+ (get votes-against proposal-data) vote-weight)
        )
      })
    ))
  )
)

(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-not-found))
      (animal-data (unwrap! (map-get? animals { animal-id: (get animal-id proposal-data) }) err-not-found))
    )
    (asserts! (> stacks-block-height (get end-block proposal-data)) err-proposal-closed)
    (asserts! (not (get executed proposal-data)) err-proposal-closed)
    (asserts! (>= (var-get total-treasury) (get funding-amount proposal-data)) err-insufficient-funds)
    
    (let
      (
        (total-votes (+ (get votes-for proposal-data) (get votes-against proposal-data)))
        (passed (> (get votes-for proposal-data) (get votes-against proposal-data)))
      )
      
      ;; Mark as executed
      (map-set proposals
        { proposal-id: proposal-id }
        (merge proposal-data {
          executed: true,
          passed: passed
        })
      )
      
      ;; If passed, allocate funds
      (if passed
        (begin
          (var-set total-treasury (- (var-get total-treasury) (get funding-amount proposal-data)))
          (ok true)
        )
        (ok false)
      )
    )
  )
)

(define-public (withdraw-conservation-funds (amount uint) (recipient principal))
  (let
    (
      (org-data (unwrap! (map-get? conservation-orgs { organization: recipient }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get verified org-data) err-unauthorized)
    (asserts! (>= (var-get total-treasury) amount) err-insufficient-funds)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Update organization records
    (map-set conservation-orgs
      { organization: recipient }
      (merge org-data {
        total-received: (+ (get total-received org-data) amount)
      })
    )
    
    ;; Deduct from treasury
    (var-set total-treasury (- (var-get total-treasury) amount))
    (ok true)
  )
)

;; Initialize contract with owner as first authorized registrar
(map-set authorized-registrars
  { registrar: contract-owner }
  { authorized: true }
)

;; title: wildlife-adoption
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

