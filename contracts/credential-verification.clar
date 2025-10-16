;; ExamSafe - Credential Verification Contract
;; Issues, manages, and verifies digital credentials based on exam results

;; ====================
;; CONSTANTS AND ERROR CODES
;; ====================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-CREDENTIAL-NOT-FOUND (err u201))
(define-constant ERR-CREDENTIAL-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-CREDENTIAL (err u203))
(define-constant ERR-CREDENTIAL-REVOKED (err u204))
(define-constant ERR-CREDENTIAL-EXPIRED (err u205))
(define-constant ERR-INSUFFICIENT-SCORE (err u206))
(define-constant ERR-INVALID-PARAMETERS (err u207))
(define-constant ERR-VERIFICATION-FAILED (err u208))
(define-constant ERR-INSTITUTION-NOT-AUTHORIZED (err u209))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-CREDENTIALS u100000)
(define-constant CREDENTIAL-VALIDITY-PERIOD u525600) ;; ~1 year in blocks (10 min blocks)
(define-constant MIN-CREDENTIAL-SCORE u60) ;; Minimum score for credential issuance
(define-constant HASH-LENGTH u32) ;; SHA-256 hash length

;; Credential types
(define-constant CRED-TYPE-CERTIFICATE "certificate")
(define-constant CRED-TYPE-DIPLOMA "diploma")
(define-constant CRED-TYPE-BADGE "badge")
(define-constant CRED-TYPE-COMPLETION "completion")

;; Status constants
(define-constant STATUS-ACTIVE "active")
(define-constant STATUS-REVOKED "revoked")
(define-constant STATUS-EXPIRED "expired")
(define-constant STATUS-PENDING "pending")
(define-constant STATUS-VERIFIED "verified")

;; ====================
;; DATA STRUCTURES
;; ====================

;; Credential data structure
(define-map credentials
  uint
  {
    id: uint,
    holder: principal,
    issuer: principal,
    institution-id: uint,
    exam-id: uint,
    credential-type: (string-ascii 20),
    title: (string-ascii 100),
    description: (string-ascii 500),
    score-achieved: uint,
    max-score: uint,
    percentage: uint,
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    verification-hash: (buff 32),
    metadata: (optional (string-ascii 200))
  }
)

;; Credential verification records
(define-map verification-records
  { credential-id: uint, verifier: principal }
  {
    credential-id: uint,
    verifier: principal,
    verified-at: uint,
    verification-result: bool,
    verification-notes: (optional (string-ascii 200))
  }
)

;; Credential holder mapping for easy lookup
(define-map holder-credentials
  { holder: principal, index: uint }
  uint ;; credential-id
)

;; Holder credential count
(define-map holder-credential-counts
  principal
  uint
)

;; Institution credential statistics
(define-map institution-credential-stats
  uint ;; institution-id
  {
    total-issued: uint,
    active-credentials: uint,
    revoked-credentials: uint,
    verification-requests: uint
  }
)

;; System verification statistics
(define-map verification-stats
  { key: (string-ascii 30) }
  { value: uint }
)

;; Trusted verifiers (institutions/organizations that can verify credentials)
(define-map trusted-verifiers
  principal
  {
    verifier: principal,
    organization: (string-ascii 100),
    authorized: bool,
    verifications-performed: uint,
    reputation: uint
  }
)

;; ====================
;; DATA VARIABLES
;; ====================

(define-data-var next-credential-id uint u1)
(define-data-var total-credentials uint u0)
(define-data-var total-verifications uint u0)
(define-data-var system-paused bool false)
(define-data-var auto-verify bool true)

;; ====================
;; PRIVATE FUNCTIONS
;; ====================

;; Initialize verification statistics
(define-private (init-verification-stats)
  (begin
    (map-set verification-stats { key: "total-credentials" } { value: u0 })
    (map-set verification-stats { key: "active-credentials" } { value: u0 })
    (map-set verification-stats { key: "revoked-credentials" } { value: u0 })
    (map-set verification-stats { key: "total-verifications" } { value: u0 })
    (map-set verification-stats { key: "successful-verifications" } { value: u0 })
    true
  )
)

;; Update verification statistics
(define-private (update-verification-stat (key (string-ascii 30)) (increment uint))
  (let
    ((current-stat (default-to { value: u0 } (map-get? verification-stats { key: key }))))
    (map-set verification-stats 
             { key: key } 
             { value: (+ (get value current-stat) increment) })
  )
)

;; Generate verification hash for credential (simplified to avoid circular dependencies)
(define-private (generate-verification-hash (credential-id uint) (holder principal) (exam-id uint))
  (sha256 (concat
    (concat (unwrap-panic (to-consensus-buff? credential-id)) (unwrap-panic (to-consensus-buff? holder)))
    (unwrap-panic (to-consensus-buff? exam-id))
  ))
)

;; Validate credential parameters
(define-private (validate-credential-params 
                (title (string-ascii 100)) 
                (description (string-ascii 500)) 
                (credential-type (string-ascii 20)))
  (and
    (> (len title) u0)
    (<= (len title) u100)
    (> (len description) u0)
    (<= (len description) u500)
    (or (or (is-eq credential-type CRED-TYPE-CERTIFICATE) 
            (is-eq credential-type CRED-TYPE-DIPLOMA))
        (or (is-eq credential-type CRED-TYPE-BADGE) 
            (is-eq credential-type CRED-TYPE-COMPLETION)))
  )
)

;; Check if credential is still valid (not expired or revoked)
(define-private (is-credential-valid (credential-id uint))
  (match (map-get? credentials credential-id)
    credential 
      (and
        (is-eq (get status credential) STATUS-ACTIVE)
        (< stacks-block-height (get expires-at credential))
      )
    false
  )
)

;; Update institution statistics
(define-private (update-institution-stats (institution-id uint) (stat-type (string-ascii 20)))
  (let
    ((current-stats (default-to 
                     { total-issued: u0, active-credentials: u0, revoked-credentials: u0, verification-requests: u0 }
                     (map-get? institution-credential-stats institution-id))))
    (map-set institution-credential-stats institution-id
             (if (is-eq stat-type "issued")
                 (merge current-stats { total-issued: (+ (get total-issued current-stats) u1),
                                        active-credentials: (+ (get active-credentials current-stats) u1) })
                 (if (is-eq stat-type "revoked")
                     (merge current-stats { revoked-credentials: (+ (get revoked-credentials current-stats) u1),
                                            active-credentials: (- (get active-credentials current-stats) u1) })
                     (if (is-eq stat-type "verification")
                         (merge current-stats { verification-requests: (+ (get verification-requests current-stats) u1) })
                         current-stats))))
  )
)

;; Add credential to holder's list
(define-private (add-to-holder-credentials (holder principal) (credential-id uint))
  (let
    ((current-count (default-to u0 (map-get? holder-credential-counts holder))))
    (map-set holder-credentials { holder: holder, index: current-count } credential-id)
    (map-set holder-credential-counts holder (+ current-count u1))
  )
)

;; ====================
;; PUBLIC FUNCTIONS
;; ====================

;; Issue a new digital credential
(define-public (issue-credential 
                (holder principal)
                (institution-id uint)
                (exam-id uint)
                (credential-type (string-ascii 20))
                (title (string-ascii 100))
                (description (string-ascii 500))
                (score-achieved uint)
                (max-score uint)
                (metadata (optional (string-ascii 200))))
  (let
    ((credential-id (var-get next-credential-id))
     (issuer tx-sender)
     (percentage (if (> max-score u0) (/ (* score-achieved u100) max-score) u0))
     (verification-hash (generate-verification-hash credential-id holder exam-id)))
    
    ;; Validate parameters and authorization
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (validate-credential-params title description credential-type) ERR-INVALID-PARAMETERS)
    (asserts! (>= percentage MIN-CREDENTIAL-SCORE) ERR-INSUFFICIENT-SCORE)
    (asserts! (<= score-achieved max-score) ERR-INVALID-PARAMETERS)
    (asserts! (< (var-get total-credentials) MAX-CREDENTIALS) ERR-INVALID-PARAMETERS)
    
    ;; Simple duplicate check - for demo purposes we'll skip this complex validation
    ;; In production, you'd want to implement a more sophisticated duplicate detection system
    
    ;; Create credential record
    (map-set credentials credential-id
             {
               id: credential-id,
               holder: holder,
               issuer: issuer,
               institution-id: institution-id,
               exam-id: exam-id,
               credential-type: credential-type,
               title: title,
               description: description,
               score-achieved: score-achieved,
               max-score: max-score,
               percentage: percentage,
               issued-at: stacks-block-height,
               expires-at: (+ stacks-block-height CREDENTIAL-VALIDITY-PERIOD),
               status: STATUS-ACTIVE,
               verification-hash: verification-hash,
               metadata: metadata
             })
    
    ;; Update holder credentials mapping
    (add-to-holder-credentials holder credential-id)
    
    ;; Update counters and statistics
    (var-set next-credential-id (+ credential-id u1))
    (var-set total-credentials (+ (var-get total-credentials) u1))
    (update-verification-stat "total-credentials" u1)
    (update-verification-stat "active-credentials" u1)
    (update-institution-stats institution-id "issued")
    
    (ok credential-id)
  )
)

;; Verify credential authenticity
(define-public (verify-credential (credential-id uint) (verification-notes (optional (string-ascii 200))))
  (let
    ((verifier tx-sender)
     (credential (unwrap! (map-get? credentials credential-id) ERR-CREDENTIAL-NOT-FOUND))
     (is-valid (is-credential-valid credential-id))
     (expected-hash (generate-verification-hash 
                     credential-id 
                     (get holder credential) 
                     (get exam-id credential)))
     (hash-matches (is-eq (get verification-hash credential) expected-hash)))
    
    ;; Validate system state
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    
    ;; Record verification attempt
    (map-set verification-records
             { credential-id: credential-id, verifier: verifier }
             {
               credential-id: credential-id,
               verifier: verifier,
               verified-at: stacks-block-height,
               verification-result: (and is-valid hash-matches),
               verification-notes: verification-notes
             })
    
    ;; Update statistics
    (var-set total-verifications (+ (var-get total-verifications) u1))
    (update-verification-stat "total-verifications" u1)
    (update-institution-stats (get institution-id credential) "verification")
    
    (if (and is-valid hash-matches)
        (begin
          (update-verification-stat "successful-verifications" u1)
          (ok { valid: true, status: (get status credential), issued-at: (get issued-at credential) }))
        (ok { valid: false, status: (get status credential), issued-at: (get issued-at credential) }))
    )
  )

;; Revoke a credential
(define-public (revoke-credential (credential-id uint) (revocation-reason (string-ascii 200)))
  (let
    ((credential (unwrap! (map-get? credentials credential-id) ERR-CREDENTIAL-NOT-FOUND))
     (caller tx-sender))
    
    ;; Validate authorization - only issuer or contract owner can revoke
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (or (is-eq caller (get issuer credential)) 
                  (is-eq caller CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status credential) STATUS-ACTIVE) ERR-CREDENTIAL-REVOKED)
    
    ;; Update credential status
    (map-set credentials credential-id
             (merge credential { status: STATUS-REVOKED }))
    
    ;; Update statistics
    (update-verification-stat "active-credentials" (if (>= (get value (default-to { value: u0 } 
                                                              (map-get? verification-stats { key: "active-credentials" }))) u1) u1 u0))
    (update-verification-stat "revoked-credentials" u1)
    (update-institution-stats (get institution-id credential) "revoked")
    
    (ok true)
  )
)

;; Register trusted verifier
(define-public (register-trusted-verifier (verifier principal) (organization (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len organization) u0) ERR-INVALID-PARAMETERS)
    
    (map-set trusted-verifiers verifier
             {
               verifier: verifier,
               organization: organization,
               authorized: true,
               verifications-performed: u0,
               reputation: u100 ;; Starting reputation
             })
    
    (ok verifier)
  )
)

;; Update credential status for expired credentials
(define-public (update-expired-credential (credential-id uint))
  (let
    ((credential (unwrap! (map-get? credentials credential-id) ERR-CREDENTIAL-NOT-FOUND)))
    
    (asserts! (>= stacks-block-height (get expires-at credential)) ERR-CREDENTIAL-NOT-FOUND)
    (asserts! (is-eq (get status credential) STATUS-ACTIVE) ERR-CREDENTIAL-REVOKED)
    
    ;; Update status to expired
    (map-set credentials credential-id
             (merge credential { status: STATUS-EXPIRED }))
    
    ;; Update statistics
    (update-verification-stat "active-credentials" (if (>= (get value (default-to { value: u0 } 
                                                              (map-get? verification-stats { key: "active-credentials" }))) u1) u1 u0))
    
    (ok true)
  )
)

;; Toggle system pause (admin only)
(define-public (toggle-system-pause)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set system-paused (not (var-get system-paused)))
    (ok (var-get system-paused))
  )
)

;; ====================
;; READ-ONLY FUNCTIONS
;; ====================

;; Get credential information
(define-read-only (get-credential-info (credential-id uint))
  (map-get? credentials credential-id)
)

;; Check credential validity
(define-read-only (check-credential-validity (credential-id uint))
  (match (map-get? credentials credential-id)
    credential
      (ok {
        valid: (is-credential-valid credential-id),
        status: (get status credential),
        expires-at: (get expires-at credential),
        issued-at: (get issued-at credential)
      })
    ERR-CREDENTIAL-NOT-FOUND
  )
)

;; Get verification record
(define-read-only (get-verification-record (credential-id uint) (verifier principal))
  (map-get? verification-records { credential-id: credential-id, verifier: verifier })
)

;; Get credentials by holder
(define-read-only (get-holder-credential-count (holder principal))
  (default-to u0 (map-get? holder-credential-counts holder))
)

;; Get credential ID by holder and index
(define-read-only (get-holder-credential (holder principal) (index uint))
  (map-get? holder-credentials { holder: holder, index: index })
)

;; Get institution credential statistics
(define-read-only (get-institution-stats (institution-id uint))
  (map-get? institution-credential-stats institution-id)
)

;; Get verification statistics
(define-read-only (get-verification-stat (key (string-ascii 30)))
  (map-get? verification-stats { key: key })
)

;; Get total credentials count
(define-read-only (get-total-credentials)
  (var-get total-credentials)
)

;; Get total verifications count
(define-read-only (get-total-verifications)
  (var-get total-verifications)
)

;; Check if system is paused
(define-read-only (is-system-paused)
  (var-get system-paused)
)

;; Get next credential ID
(define-read-only (get-next-credential-id)
  (var-get next-credential-id)
)

;; Get trusted verifier info
(define-read-only (get-trusted-verifier (verifier principal))
  (map-get? trusted-verifiers verifier)
)

;; Verify credential hash
(define-read-only (verify-credential-hash (credential-id uint))
  (match (map-get? credentials credential-id)
    credential
      (let
        ((expected-hash (generate-verification-hash 
                         credential-id 
                         (get holder credential) 
                         (get exam-id credential))))
        (ok (is-eq (get verification-hash credential) expected-hash)))
    ERR-CREDENTIAL-NOT-FOUND
  )
)

;; Check if credential is active
(define-read-only (is-credential-active (credential-id uint))
  (is-credential-valid credential-id)
)


;; ====================
;; CONTRACT INITIALIZATION
;; ====================

;; Initialize the contract
(init-verification-stats)

;; title: credential-verification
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

