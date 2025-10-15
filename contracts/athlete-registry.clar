;; title: athlete-registry
;; version: 1.0.0
;; summary: DopeSafe Athlete Registration and Profile Management System
;; description: Manages athlete registration, profiles, status tracking, and competitive eligibility for anti-doping transparency

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1000))
(define-constant ERR_ATHLETE_NOT_FOUND (err u1001))
(define-constant ERR_ATHLETE_ALREADY_EXISTS (err u1002))
(define-constant ERR_INVALID_STATUS (err u1003))
(define-constant ERR_ATHLETE_SUSPENDED (err u1004))
(define-constant ERR_INVALID_CATEGORY (err u1005))
(define-constant ERR_INVALID_SPORT (err u1006))

(define-constant STATUS_ACTIVE "ACTIVE")
(define-constant STATUS_SUSPENDED "SUSPENDED")
(define-constant STATUS_RETIRED "RETIRED")
(define-constant STATUS_UNDER_INVESTIGATION "UNDER_INVESTIGATION")
(define-constant STATUS_CLEARED "CLEARED")

(define-constant CATEGORY_PROFESSIONAL "PROFESSIONAL")
(define-constant CATEGORY_AMATEUR "AMATEUR")
(define-constant CATEGORY_YOUTH "YOUTH")
(define-constant CATEGORY_MASTERS "MASTERS")

;; data vars
(define-data-var next-athlete-id uint u1000)
(define-data-var total-athletes uint u0)
(define-data-var total-suspended uint u0)
(define-data-var contract-paused bool false)

;; data maps
(define-map athletes
  { athlete-id: uint }
  {
    name: (string-ascii 100),
    sport: (string-ascii 50),
    category: (string-ascii 20),
    status: (string-ascii 30),
    registration-date: uint,
    last-updated: uint,
    country: (string-ascii 3),
    date-of-birth: uint,
    license-number: (string-ascii 20),
    contact-hash: (buff 32),
    suspension-reason: (optional (string-ascii 200)),
    suspension-start: (optional uint),
    suspension-end: (optional uint)
  }
)

(define-map athlete-principals
  { principal: principal }
  { athlete-id: uint }
)

(define-map authorized-officials
  { official: principal }
  { authorized: bool, role: (string-ascii 50) }
)

(define-map sport-categories
  { sport: (string-ascii 50) }
  { valid: bool, governing-body: (string-ascii 100) }
)

;; Initialize some common sports
(map-insert sport-categories { sport: "TRACK_AND_FIELD" } { valid: true, governing-body: "World Athletics" })
(map-insert sport-categories { sport: "SWIMMING" } { valid: true, governing-body: "World Aquatics" })
(map-insert sport-categories { sport: "CYCLING" } { valid: true, governing-body: "UCI" })
(map-insert sport-categories { sport: "WEIGHTLIFTING" } { valid: true, governing-body: "IWF" })
(map-insert sport-categories { sport: "FOOTBALL" } { valid: true, governing-body: "FIFA" })
(map-insert sport-categories { sport: "BASKETBALL" } { valid: true, governing-body: "FIBA" })
(map-insert sport-categories { sport: "TENNIS" } { valid: true, governing-body: "ITF" })
(map-insert sport-categories { sport: "BOXING" } { valid: true, governing-body: "IBA" })

;; public functions

;; Register a new athlete in the system
(define-public (register-athlete 
    (name (string-ascii 100))
    (sport (string-ascii 50))
    (category (string-ascii 20))
    (country (string-ascii 3))
    (date-of-birth uint)
    (license-number (string-ascii 20))
    (contact-hash (buff 32))
  )
  (let 
    (
      (athlete-id (var-get next-athlete-id))
      (current-block stacks-block-height)
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR_NOT_AUTHORIZED)
    ;; Check if athlete already registered
    (asserts! (is-none (map-get? athlete-principals { principal: tx-sender })) ERR_ATHLETE_ALREADY_EXISTS)
    ;; Validate sport category
    (asserts! (is-valid-sport sport) ERR_INVALID_SPORT)
    ;; Validate athlete category
    (asserts! (is-valid-category category) ERR_INVALID_CATEGORY)
    
    ;; Insert athlete record
    (map-insert athletes
      { athlete-id: athlete-id }
      {
        name: name,
        sport: sport,
        category: category,
        status: STATUS_ACTIVE,
        registration-date: current-block,
        last-updated: current-block,
        country: country,
        date-of-birth: date-of-birth,
        license-number: license-number,
        contact-hash: contact-hash,
        suspension-reason: none,
        suspension-start: none,
        suspension-end: none
      }
    )
    
    ;; Map principal to athlete ID
    (map-insert athlete-principals
      { principal: tx-sender }
      { athlete-id: athlete-id }
    )
    
    ;; Update counters
    (var-set next-athlete-id (+ athlete-id u1))
    (var-set total-athletes (+ (var-get total-athletes) u1))
    
    (ok athlete-id)
  )
)

;; Update athlete status (only authorized officials)
(define-public (update-athlete-status
    (athlete-id uint)
    (new-status (string-ascii 30))
    (reason (optional (string-ascii 200)))
  )
  (let 
    (
      (athlete-data (unwrap! (map-get? athletes { athlete-id: athlete-id }) ERR_ATHLETE_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check if caller is authorized
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-official tx-sender)) ERR_NOT_AUTHORIZED)
    ;; Validate new status
    (asserts! (is-valid-status new-status) ERR_INVALID_STATUS)
    
    ;; Update athlete status
    (map-set athletes
      { athlete-id: athlete-id }
      (merge athlete-data {
        status: new-status,
        last-updated: current-block,
        suspension-reason: reason
      })
    )
    
    ;; Update suspension counter
    (if (is-eq new-status STATUS_SUSPENDED)
      (var-set total-suspended (+ (var-get total-suspended) u1))
      (if (and (is-eq (get status athlete-data) STATUS_SUSPENDED) (not (is-eq new-status STATUS_SUSPENDED)))
        (var-set total-suspended (- (var-get total-suspended) u1))
        true
      )
    )
    
    (ok true)
  )
)

;; Suspend athlete with specific duration
(define-public (suspend-athlete
    (athlete-id uint)
    (reason (string-ascii 200))
    (suspension-duration uint)
  )
  (let 
    (
      (athlete-data (unwrap! (map-get? athletes { athlete-id: athlete-id }) ERR_ATHLETE_NOT_FOUND))
      (current-block stacks-block-height)
      (suspension-end (+ current-block suspension-duration))
    )
    ;; Check if caller is authorized
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-official tx-sender)) ERR_NOT_AUTHORIZED)
    
    ;; Update athlete with suspension details
    (map-set athletes
      { athlete-id: athlete-id }
      (merge athlete-data {
        status: STATUS_SUSPENDED,
        last-updated: current-block,
        suspension-reason: (some reason),
        suspension-start: (some current-block),
        suspension-end: (some suspension-end)
      })
    )
    
    ;; Update suspension counter if not already suspended
    (if (not (is-eq (get status athlete-data) STATUS_SUSPENDED))
      (var-set total-suspended (+ (var-get total-suspended) u1))
      true
    )
    
    (ok suspension-end)
  )
)

;; Reinstate athlete (remove suspension)
(define-public (reinstate-athlete (athlete-id uint))
  (let 
    (
      (athlete-data (unwrap! (map-get? athletes { athlete-id: athlete-id }) ERR_ATHLETE_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check if caller is authorized
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-official tx-sender)) ERR_NOT_AUTHORIZED)
    ;; Check if athlete is suspended
    (asserts! (is-eq (get status athlete-data) STATUS_SUSPENDED) ERR_INVALID_STATUS)
    
    ;; Clear suspension and activate athlete
    (map-set athletes
      { athlete-id: athlete-id }
      (merge athlete-data {
        status: STATUS_CLEARED,
        last-updated: current-block,
        suspension-reason: none,
        suspension-start: none,
        suspension-end: none
      })
    )
    
    ;; Update suspension counter
    (var-set total-suspended (- (var-get total-suspended) u1))
    
    (ok true)
  )
)

;; Authorize official to manage athlete records
(define-public (authorize-official (official principal) (role (string-ascii 50)))
  (begin
    ;; Only contract owner can authorize officials
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set authorized-officials
      { official: official }
      { authorized: true, role: role }
    )
    
    (ok true)
  )
)

;; Remove official authorization
(define-public (revoke-official-authorization (official principal))
  (begin
    ;; Only contract owner can revoke authorization
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-delete authorized-officials { official: official })
    
    (ok true)
  )
)

;; Add new sport category
(define-public (add-sport-category (sport (string-ascii 50)) (governing-body (string-ascii 100)))
  (begin
    ;; Only contract owner can add sports
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set sport-categories
      { sport: sport }
      { valid: true, governing-body: governing-body }
    )
    
    (ok true)
  )
)

;; Pause/unpause contract
(define-public (set-contract-paused (paused bool))
  (begin
    ;; Only contract owner can pause
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (var-set contract-paused paused)
    
    (ok paused)
  )
)

;; read only functions

;; Get athlete information by ID
(define-read-only (get-athlete-info (athlete-id uint))
  (map-get? athletes { athlete-id: athlete-id })
)

;; Get athlete ID by principal
(define-read-only (get-athlete-id-by-principal (athlete-principal principal))
  (map-get? athlete-principals { principal: athlete-principal })
)

;; Check if athlete is registered
(define-read-only (is-athlete-registered (athlete-principal principal))
  (is-some (map-get? athlete-principals { principal: athlete-principal }))
)

;; Check if athlete is active (not suspended)
(define-read-only (is-athlete-active (athlete-id uint))
  (match (map-get? athletes { athlete-id: athlete-id })
    athlete-data (is-eq (get status athlete-data) STATUS_ACTIVE)
    false
  )
)

;; Check if athlete is suspended
(define-read-only (is-athlete-suspended (athlete-id uint))
  (match (map-get? athletes { athlete-id: athlete-id })
    athlete-data (is-eq (get status athlete-data) STATUS_SUSPENDED)
    false
  )
)

;; Get athlete status
(define-read-only (get-athlete-status (athlete-id uint))
  (match (map-get? athletes { athlete-id: athlete-id })
    athlete-data (some (get status athlete-data))
    none
  )
)

;; Check if suspension is expired
(define-read-only (is-suspension-expired (athlete-id uint))
  (match (map-get? athletes { athlete-id: athlete-id })
    athlete-data
      (match (get suspension-end athlete-data)
        suspension-end (>= stacks-block-height suspension-end)
        false
      )
    false
  )
)

;; Get total athlete count
(define-read-only (get-total-athletes)
  (var-get total-athletes)
)

;; Get total suspended athletes
(define-read-only (get-total-suspended)
  (var-get total-suspended)
)

;; Check if principal is authorized official
(define-read-only (is-authorized-official (official principal))
  (match (map-get? authorized-officials { official: official })
    official-data (get authorized official-data)
    false
  )
)

;; Get official role
(define-read-only (get-official-role (official principal))
  (match (map-get? authorized-officials { official: official })
    official-data (some (get role official-data))
    none
  )
)

;; Check if sport is valid
(define-read-only (is-valid-sport (sport (string-ascii 50)))
  (match (map-get? sport-categories { sport: sport })
    sport-data (get valid sport-data)
    false
  )
)

;; Get sport governing body
(define-read-only (get-sport-governing-body (sport (string-ascii 50)))
  (match (map-get? sport-categories { sport: sport })
    sport-data (some (get governing-body sport-data))
    none
  )
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Get next athlete ID
(define-read-only (get-next-athlete-id)
  (var-get next-athlete-id)
)

;; private functions

;; Validate athlete status
(define-private (is-valid-status (status (string-ascii 30)))
  (or
    (is-eq status STATUS_ACTIVE)
    (is-eq status STATUS_SUSPENDED)
    (is-eq status STATUS_RETIRED)
    (is-eq status STATUS_UNDER_INVESTIGATION)
    (is-eq status STATUS_CLEARED)
  )
)

;; Validate athlete category
(define-private (is-valid-category (category (string-ascii 20)))
  (or
    (is-eq category CATEGORY_PROFESSIONAL)
    (is-eq category CATEGORY_AMATEUR)
    (is-eq category CATEGORY_YOUTH)
    (is-eq category CATEGORY_MASTERS)
  )
)
