;; title: doping-tests
;; version: 1.0.0
;; summary: DopeSafe Drug Testing and Result Management System
;; description: Manages drug test results, facility authorization, and transparency for anti-doping compliance

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u2000))
(define-constant ERR_TEST_NOT_FOUND (err u2001))
(define-constant ERR_FACILITY_NOT_AUTHORIZED (err u2002))
(define-constant ERR_INVALID_TEST_RESULT (err u2003))
(define-constant ERR_ATHLETE_NOT_FOUND (err u2004))
(define-constant ERR_APPEAL_NOT_FOUND (err u2005))
(define-constant ERR_INVALID_TEST_TYPE (err u2006))
(define-constant ERR_CONTRACT_PAUSED (err u2007))
(define-constant ERR_APPEAL_PERIOD_EXPIRED (err u2008))
(define-constant ERR_TEST_ALREADY_EXISTS (err u2009))

(define-constant RESULT_NEGATIVE "NEGATIVE")
(define-constant RESULT_POSITIVE "POSITIVE")
(define-constant RESULT_PENDING "PENDING")
(define-constant RESULT_INCONCLUSIVE "INCONCLUSIVE")
(define-constant RESULT_INVALID "INVALID")

(define-constant TEST_TYPE_URINE "URINE")
(define-constant TEST_TYPE_BLOOD "BLOOD")
(define-constant TEST_TYPE_BIOLOGICAL_PASSPORT "BIOLOGICAL_PASSPORT")
(define-constant TEST_TYPE_WHEREABOUTS "WHEREABOUTS")

(define-constant APPEAL_STATUS_PENDING "PENDING")
(define-constant APPEAL_STATUS_APPROVED "APPROVED")
(define-constant APPEAL_STATUS_REJECTED "REJECTED")
(define-constant APPEAL_STATUS_UNDER_REVIEW "UNDER_REVIEW")

(define-constant APPEAL_PERIOD_BLOCKS u1440) ;; Approximately 10 days

;; data vars
(define-data-var next-test-id uint u10000)
(define-data-var next-facility-id uint u500)
(define-data-var next-appeal-id uint u100)
(define-data-var total-tests uint u0)
(define-data-var total-positive-tests uint u0)
(define-data-var total-facilities uint u0)
(define-data-var total-appeals uint u0)
(define-data-var contract-paused bool false)

;; data maps
(define-map test-results
  { test-id: uint }
  {
    athlete-id: uint,
    facility-id: uint,
    test-type: (string-ascii 30),
    sample-date: uint,
    result-date: uint,
    result: (string-ascii 20),
    substances-tested: (string-ascii 500),
    result-hash: (buff 32),
    chain-of-custody-hash: (buff 32),
    verified: bool,
    verification-date: (optional uint),
    verified-by: (optional principal),
    notes: (optional (string-ascii 500)),
    appeal-deadline: uint
  }
)

(define-map authorized-facilities
  { facility-id: uint }
  {
    name: (string-ascii 150),
    location: (string-ascii 100),
    certification: (string-ascii 100),
    authorized-by: principal,
    authorization-date: uint,
    active: bool,
    contact-info: (string-ascii 200),
    accreditation-expiry: uint,
    specializations: (string-ascii 300)
  }
)

(define-map test-appeals
  { appeal-id: uint }
  {
    test-id: uint,
    appellant: principal,
    submission-date: uint,
    reason: (string-ascii 1000),
    status: (string-ascii 20),
    review-date: (optional uint),
    reviewed-by: (optional principal),
    decision: (optional (string-ascii 1000)),
    supporting-evidence-hash: (optional (buff 32))
  }
)

(define-map facility-operators
  { operator: principal }
  { facility-id: uint, authorized: bool }
)

(define-map test-reviewers
  { reviewer: principal }
  { authorized: bool, role: (string-ascii 50) }
)

(define-map athlete-test-history
  { athlete-id: uint, test-date: uint }
  { test-id: uint }
)

;; public functions

;; Record new test result
(define-public (record-test-result
    (athlete-id uint)
    (facility-id uint)
    (test-type (string-ascii 30))
    (sample-date uint)
    (result (string-ascii 20))
    (substances-tested (string-ascii 500))
    (result-hash (buff 32))
    (chain-of-custody-hash (buff 32))
  )
  (let 
    (
      (test-id (var-get next-test-id))
      (current-block stacks-block-height)
      (appeal-deadline (+ current-block APPEAL_PERIOD_BLOCKS))
    )
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    ;; Check if caller is authorized facility operator
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-facility-operator tx-sender facility-id)) ERR_NOT_AUTHORIZED)
    ;; Validate facility is authorized
    (asserts! (is-facility-authorized facility-id) ERR_FACILITY_NOT_AUTHORIZED)
    ;; Validate test type
    (asserts! (is-valid-test-type test-type) ERR_INVALID_TEST_TYPE)
    ;; Validate result
    (asserts! (is-valid-test-result result) ERR_INVALID_TEST_RESULT)
    
    ;; Insert test result
    (map-insert test-results
      { test-id: test-id }
      {
        athlete-id: athlete-id,
        facility-id: facility-id,
        test-type: test-type,
        sample-date: sample-date,
        result-date: current-block,
        result: result,
        substances-tested: substances-tested,
        result-hash: result-hash,
        chain-of-custody-hash: chain-of-custody-hash,
        verified: false,
        verification-date: none,
        verified-by: none,
        notes: none,
        appeal-deadline: appeal-deadline
      }
    )
    
    ;; Add to athlete test history
    (map-insert athlete-test-history
      { athlete-id: athlete-id, test-date: sample-date }
      { test-id: test-id }
    )
    
    ;; Update counters
    (var-set next-test-id (+ test-id u1))
    (var-set total-tests (+ (var-get total-tests) u1))
    
    ;; Update positive test counter if applicable
    (if (is-eq result RESULT_POSITIVE)
      (var-set total-positive-tests (+ (var-get total-positive-tests) u1))
      true
    )
    
    (ok test-id)
  )
)

;; Verify test result (by authorized reviewer)
(define-public (verify-test-result
    (test-id uint)
    (notes (optional (string-ascii 500)))
  )
  (let 
    (
      (test-data (unwrap! (map-get? test-results { test-id: test-id }) ERR_TEST_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check if caller is authorized reviewer
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-reviewer tx-sender)) ERR_NOT_AUTHORIZED)
    
    ;; Update test result with verification
    (map-set test-results
      { test-id: test-id }
      (merge test-data {
        verified: true,
        verification-date: (some current-block),
        verified-by: (some tx-sender),
        notes: notes
      })
    )
    
    (ok true)
  )
)

;; Authorize testing facility
(define-public (authorize-facility
    (name (string-ascii 150))
    (location (string-ascii 100))
    (certification (string-ascii 100))
    (contact-info (string-ascii 200))
    (accreditation-expiry uint)
    (specializations (string-ascii 300))
  )
  (let 
    (
      (facility-id (var-get next-facility-id))
      (current-block stacks-block-height)
    )
    ;; Only contract owner can authorize facilities
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    ;; Insert facility record
    (map-insert authorized-facilities
      { facility-id: facility-id }
      {
        name: name,
        location: location,
        certification: certification,
        authorized-by: tx-sender,
        authorization-date: current-block,
        active: true,
        contact-info: contact-info,
        accreditation-expiry: accreditation-expiry,
        specializations: specializations
      }
    )
    
    ;; Update counters
    (var-set next-facility-id (+ facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    
    (ok facility-id)
  )
)

;; Add facility operator
(define-public (add-facility-operator (operator principal) (facility-id uint))
  (begin
    ;; Only contract owner can add operators
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    ;; Validate facility exists
    (asserts! (is-facility-authorized facility-id) ERR_FACILITY_NOT_AUTHORIZED)
    
    (map-set facility-operators
      { operator: operator }
      { facility-id: facility-id, authorized: true }
    )
    
    (ok true)
  )
)

;; Add test reviewer
(define-public (authorize-reviewer (reviewer principal) (role (string-ascii 50)))
  (begin
    ;; Only contract owner can authorize reviewers
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set test-reviewers
      { reviewer: reviewer }
      { authorized: true, role: role }
    )
    
    (ok true)
  )
)

;; Submit appeal for test result
(define-public (submit-appeal
    (test-id uint)
    (reason (string-ascii 1000))
    (supporting-evidence-hash (optional (buff 32)))
  )
  (let 
    (
      (test-data (unwrap! (map-get? test-results { test-id: test-id }) ERR_TEST_NOT_FOUND))
      (appeal-id (var-get next-appeal-id))
      (current-block stacks-block-height)
    )
    ;; Check if appeal period is still active
    (asserts! (<= current-block (get appeal-deadline test-data)) ERR_APPEAL_PERIOD_EXPIRED)
    
    ;; Insert appeal record
    (map-insert test-appeals
      { appeal-id: appeal-id }
      {
        test-id: test-id,
        appellant: tx-sender,
        submission-date: current-block,
        reason: reason,
        status: APPEAL_STATUS_PENDING,
        review-date: none,
        reviewed-by: none,
        decision: none,
        supporting-evidence-hash: supporting-evidence-hash
      }
    )
    
    ;; Update counters
    (var-set next-appeal-id (+ appeal-id u1))
    (var-set total-appeals (+ (var-get total-appeals) u1))
    
    (ok appeal-id)
  )
)

;; Resolve appeal (by authorized reviewer)
(define-public (resolve-appeal
    (appeal-id uint)
    (decision (string-ascii 1000))
    (status (string-ascii 20))
  )
  (let 
    (
      (appeal-data (unwrap! (map-get? test-appeals { appeal-id: appeal-id }) ERR_APPEAL_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check if caller is authorized
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-reviewer tx-sender)) ERR_NOT_AUTHORIZED)
    ;; Validate appeal status
    (asserts! (is-valid-appeal-status status) ERR_INVALID_TEST_RESULT)
    
    ;; Update appeal with resolution
    (map-set test-appeals
      { appeal-id: appeal-id }
      (merge appeal-data {
        status: status,
        review-date: (some current-block),
        reviewed-by: (some tx-sender),
        decision: (some decision)
      })
    )
    
    (ok true)
  )
)

;; Deactivate facility
(define-public (deactivate-facility (facility-id uint))
  (let 
    (
      (facility-data (unwrap! (map-get? authorized-facilities { facility-id: facility-id }) ERR_FACILITY_NOT_AUTHORIZED))
    )
    ;; Only contract owner can deactivate facilities
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    ;; Deactivate facility
    (map-set authorized-facilities
      { facility-id: facility-id }
      (merge facility-data { active: false })
    )
    
    (ok true)
  )
)

;; Update test result (for corrections)
(define-public (update-test-result
    (test-id uint)
    (new-result (string-ascii 20))
    (correction-reason (string-ascii 500))
  )
  (let 
    (
      (test-data (unwrap! (map-get? test-results { test-id: test-id }) ERR_TEST_NOT_FOUND))
      (current-block stacks-block-height)
    )
    ;; Check if caller is authorized
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-authorized-reviewer tx-sender)) ERR_NOT_AUTHORIZED)
    ;; Validate new result
    (asserts! (is-valid-test-result new-result) ERR_INVALID_TEST_RESULT)
    
    ;; Update positive test counter if result changes
    (if (and (is-eq (get result test-data) RESULT_POSITIVE) (not (is-eq new-result RESULT_POSITIVE)))
      (var-set total-positive-tests (- (var-get total-positive-tests) u1))
      (if (and (not (is-eq (get result test-data) RESULT_POSITIVE)) (is-eq new-result RESULT_POSITIVE))
        (var-set total-positive-tests (+ (var-get total-positive-tests) u1))
        true
      )
    )
    
    ;; Update test result
    (map-set test-results
      { test-id: test-id }
      (merge test-data {
        result: new-result,
        notes: (some correction-reason),
        verified: false,
        verification-date: none,
        verified-by: none
      })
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

;; Get test result by ID
(define-read-only (get-test-result (test-id uint))
  (map-get? test-results { test-id: test-id })
)

;; Get facility information
(define-read-only (get-facility-info (facility-id uint))
  (map-get? authorized-facilities { facility-id: facility-id })
)

;; Get appeal information
(define-read-only (get-appeal-info (appeal-id uint))
  (map-get? test-appeals { appeal-id: appeal-id })
)

;; Check if facility is authorized and active
(define-read-only (is-facility-authorized (facility-id uint))
  (match (map-get? authorized-facilities { facility-id: facility-id })
    facility-data (get active facility-data)
    false
  )
)

;; Check if principal is authorized facility operator
(define-read-only (is-authorized-facility-operator (operator principal) (facility-id uint))
  (match (map-get? facility-operators { operator: operator })
    operator-data (and (get authorized operator-data) (is-eq (get facility-id operator-data) facility-id))
    false
  )
)

;; Check if principal is authorized reviewer
(define-read-only (is-authorized-reviewer (reviewer principal))
  (match (map-get? test-reviewers { reviewer: reviewer })
    reviewer-data (get authorized reviewer-data)
    false
  )
)

;; Get athlete test count
(define-read-only (get-athlete-test-count (athlete-id uint))
  (let 
    (
      (count (fold count-athlete-tests (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) u0))
    )
    count
  )
)

;; Get total test count
(define-read-only (get-total-tests)
  (var-get total-tests)
)

;; Get total positive tests
(define-read-only (get-total-positive-tests)
  (var-get total-positive-tests)
)

;; Get total facilities
(define-read-only (get-total-facilities)
  (var-get total-facilities)
)

;; Get total appeals
(define-read-only (get-total-appeals)
  (var-get total-appeals)
)

;; Check if test result is verified
(define-read-only (is-test-verified (test-id uint))
  (match (map-get? test-results { test-id: test-id })
    test-data (get verified test-data)
    false
  )
)

;; Check if appeal deadline has passed
(define-read-only (is-appeal-deadline-passed (test-id uint))
  (match (map-get? test-results { test-id: test-id })
    test-data (> stacks-block-height (get appeal-deadline test-data))
    false
  )
)

;; Get test result summary (public info only)
(define-read-only (get-test-summary (test-id uint))
  (match (map-get? test-results { test-id: test-id })
    test-data (some {
      test-id: test-id,
      athlete-id: (get athlete-id test-data),
      test-type: (get test-type test-data),
      sample-date: (get sample-date test-data),
      result: (get result test-data),
      verified: (get verified test-data)
    })
    none
  )
)

;; Check if contract is paused
(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

;; Get next test ID
(define-read-only (get-next-test-id)
  (var-get next-test-id)
)

;; Get facility accreditation status
(define-read-only (is-facility-accreditation-valid (facility-id uint))
  (match (map-get? authorized-facilities { facility-id: facility-id })
    facility-data (> (get accreditation-expiry facility-data) stacks-block-height)
    false
  )
)

;; private functions

;; Validate test result
(define-private (is-valid-test-result (result (string-ascii 20)))
  (or
    (is-eq result RESULT_NEGATIVE)
    (is-eq result RESULT_POSITIVE)
    (is-eq result RESULT_PENDING)
    (is-eq result RESULT_INCONCLUSIVE)
    (is-eq result RESULT_INVALID)
  )
)

;; Validate test type
(define-private (is-valid-test-type (test-type (string-ascii 30)))
  (or
    (is-eq test-type TEST_TYPE_URINE)
    (is-eq test-type TEST_TYPE_BLOOD)
    (is-eq test-type TEST_TYPE_BIOLOGICAL_PASSPORT)
    (is-eq test-type TEST_TYPE_WHEREABOUTS)
  )
)

;; Validate appeal status
(define-private (is-valid-appeal-status (status (string-ascii 20)))
  (or
    (is-eq status APPEAL_STATUS_PENDING)
    (is-eq status APPEAL_STATUS_APPROVED)
    (is-eq status APPEAL_STATUS_REJECTED)
    (is-eq status APPEAL_STATUS_UNDER_REVIEW)
  )
)

;; Helper function for counting athlete tests
(define-private (count-athlete-tests (item uint) (acc uint))
  acc
)
