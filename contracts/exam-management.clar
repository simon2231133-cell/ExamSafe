;; ExamSafe - Exam Management Contract
;; Manages exam creation, administration, and result recording

;; ====================
;; CONSTANTS AND ERROR CODES
;; ====================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-EXAM (err u101))
(define-constant ERR-EXAM-NOT-FOUND (err u102))
(define-constant ERR-INSTITUTION-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-RESULT (err u105))
(define-constant ERR-RESULT-ALREADY-EXISTS (err u106))
(define-constant ERR-INSUFFICIENT-SCORE (err u107))
(define-constant ERR-EXPIRED (err u108))
(define-constant ERR-INVALID-PARAMETERS (err u109))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-INSTITUTIONS u1000)
(define-constant MAX-EXAMS-PER-INSTITUTION u10000)
(define-constant MIN-PASSING-SCORE u60) ;; 60% minimum passing score
(define-constant EXAM-RESULT-EXPIRY u4320) ;; ~30 days in blocks (10 min blocks)
(define-constant MAX-SCORE u100)
(define-constant MIN-SCORE u0)

;; Status constants
(define-constant STATUS-ACTIVE "active")
(define-constant STATUS-INACTIVE "inactive")
(define-constant STATUS-PENDING "pending")
(define-constant STATUS-VALIDATED "validated")
(define-constant STATUS-FAILED "failed")

;; ====================
;; DATA STRUCTURES
;; ====================

;; Institution data structure
(define-map institutions
  uint
  {
    id: uint,
    name: (string-ascii 100),
    admin: principal,
    authorized: bool,
    reputation: uint,
    total-exams: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

;; Exam data structure
(define-map exams
  uint
  {
    id: uint,
    institution-id: uint,
    title: (string-ascii 100),
    description: (string-ascii 500),
    max-score: uint,
    passing-score: uint,
    duration-minutes: uint,
    created-at: uint,
    created-by: principal,
    status: (string-ascii 20),
    total-candidates: uint
  }
)

;; Exam result data structure
(define-map exam-results
  { exam-id: uint, candidate: principal }
  {
    exam-id: uint,
    candidate: principal,
    score: uint,
    max-possible: uint,
    percentage: uint,
    status: (string-ascii 20),
    graded-at: uint,
    graded-by: principal,
    validator: (optional principal),
    validation-notes: (optional (string-ascii 200))
  }
)

;; Institution authorization mapping
(define-map institution-admins
  principal
  uint ;; institution-id
)

;; System statistics
(define-map system-stats
  { key: (string-ascii 30) }
  { value: uint }
)

;; ====================
;; DATA VARIABLES
;; ====================

(define-data-var next-institution-id uint u1)
(define-data-var next-exam-id uint u1)
(define-data-var total-institutions uint u0)
(define-data-var total-exams uint u0)
(define-data-var total-results uint u0)
(define-data-var system-paused bool false)

;; ====================
;; PRIVATE FUNCTIONS
;; ====================

;; Initialize system statistics
(define-private (init-system-stats)
  (begin
    (map-set system-stats { key: "total-institutions" } { value: u0 })
    (map-set system-stats { key: "total-exams" } { value: u0 })
    (map-set system-stats { key: "total-results" } { value: u0 })
    (map-set system-stats { key: "successful-results" } { value: u0 })
    true
  )
)

;; Update system statistics
(define-private (update-system-stat (key (string-ascii 30)) (increment uint))
  (let
    ((current-stat (default-to { value: u0 } (map-get? system-stats { key: key }))))
    (map-set system-stats 
             { key: key } 
             { value: (+ (get value current-stat) increment) })
  )
)

;; Validate institution parameters
(define-private (validate-institution-params (name (string-ascii 100)))
  (and
    (> (len name) u0)
    (<= (len name) u100)
  )
)

;; Validate exam parameters
(define-private (validate-exam-params (title (string-ascii 100)) (description (string-ascii 500)) (max-score uint) (passing-score uint))
  (and
    (> (len title) u0)
    (<= (len title) u100)
    (> (len description) u0)
    (<= (len description) u500)
    (> max-score u0)
    (<= max-score MAX-SCORE)
    (>= passing-score MIN-PASSING-SCORE)
    (<= passing-score max-score)
  )
)

;; Calculate percentage score
(define-private (calculate-percentage (score uint) (max-score uint))
  (if (> max-score u0)
      (/ (* score u100) max-score)
      u0
  )
)

;; Check if institution is authorized
(define-private (is-institution-authorized (institution-id uint))
  (match (map-get? institutions institution-id)
    institution (get authorized institution)
    false
  )
)

;; Check if caller is institution admin
(define-private (is-institution-admin (caller principal) (institution-id uint))
  (match (map-get? institutions institution-id)
    institution (is-eq caller (get admin institution))
    false
  )
)

;; ====================
;; PUBLIC FUNCTIONS
;; ====================

;; Register a new educational institution
(define-public (register-institution (name (string-ascii 100)))
  (let
    ((institution-id (var-get next-institution-id))
     (caller tx-sender))
    
    ;; Validate parameters
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (validate-institution-params name) ERR-INVALID-PARAMETERS)
    (asserts! (< (var-get total-institutions) MAX-INSTITUTIONS) ERR-INVALID-PARAMETERS)
    (asserts! (is-none (map-get? institution-admins caller)) ERR-ALREADY-EXISTS)
    
    ;; Create institution record
    (map-set institutions institution-id
             {
               id: institution-id,
               name: name,
               admin: caller,
               authorized: true, ;; Auto-authorize for demo purposes
               reputation: u100, ;; Starting reputation
               total-exams: u0,
               created-at: stacks-block-height,
               status: STATUS-ACTIVE
             })
    
    ;; Map admin to institution
    (map-set institution-admins caller institution-id)
    
    ;; Update counters
    (var-set next-institution-id (+ institution-id u1))
    (var-set total-institutions (+ (var-get total-institutions) u1))
    (update-system-stat "total-institutions" u1)
    
    (ok institution-id)
  )
)

;; Create a new exam
(define-public (create-exam 
                (title (string-ascii 100))
                (description (string-ascii 500))
                (max-score uint)
                (passing-score uint)
                (duration-minutes uint))
  (let
    ((exam-id (var-get next-exam-id))
     (caller tx-sender)
     (institution-id (unwrap! (map-get? institution-admins caller) ERR-NOT-AUTHORIZED)))
    
    ;; Validate parameters and authorization
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (validate-exam-params title description max-score passing-score) ERR-INVALID-PARAMETERS)
    (asserts! (is-institution-authorized institution-id) ERR-NOT-AUTHORIZED)
    (asserts! (> duration-minutes u0) ERR-INVALID-PARAMETERS)
    
    ;; Create exam record
    (map-set exams exam-id
             {
               id: exam-id,
               institution-id: institution-id,
               title: title,
               description: description,
               max-score: max-score,
               passing-score: passing-score,
               duration-minutes: duration-minutes,
               created-at: stacks-block-height,
               created-by: caller,
               status: STATUS-ACTIVE,
               total-candidates: u0
             })
    
    ;; Update institution exam count
    (let
      ((institution (unwrap! (map-get? institutions institution-id) ERR-INSTITUTION-NOT-FOUND)))
      (map-set institutions institution-id
               (merge institution { total-exams: (+ (get total-exams institution) u1) }))
    )
    
    ;; Update counters
    (var-set next-exam-id (+ exam-id u1))
    (var-set total-exams (+ (var-get total-exams) u1))
    (update-system-stat "total-exams" u1)
    
    (ok exam-id)
  )
)

;; Submit exam result
(define-public (submit-result (exam-id uint) (candidate principal) (score uint))
  (let
    ((caller tx-sender)
     (exam (unwrap! (map-get? exams exam-id) ERR-EXAM-NOT-FOUND))
     (institution-id (get institution-id exam))
     (max-score (get max-score exam))
     (percentage (calculate-percentage score max-score))
     (result-status (if (>= percentage (get passing-score exam)) STATUS-PENDING STATUS-FAILED)))
    
    ;; Validate authorization and parameters
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (is-institution-admin caller institution-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status exam) STATUS-ACTIVE) ERR-INVALID-EXAM)
    (asserts! (<= score max-score) ERR-INVALID-RESULT)
    (asserts! (is-none (map-get? exam-results { exam-id: exam-id, candidate: candidate })) ERR-RESULT-ALREADY-EXISTS)
    
    ;; Create result record
    (map-set exam-results
             { exam-id: exam-id, candidate: candidate }
             {
               exam-id: exam-id,
               candidate: candidate,
               score: score,
               max-possible: max-score,
               percentage: percentage,
               status: result-status,
               graded-at: stacks-block-height,
               graded-by: caller,
               validator: none,
               validation-notes: none
             })
    
    ;; Update exam candidate count
    (map-set exams exam-id
             (merge exam { total-candidates: (+ (get total-candidates exam) u1) }))
    
    ;; Update counters and statistics
    (var-set total-results (+ (var-get total-results) u1))
    (update-system-stat "total-results" u1)
    
    (if (is-eq result-status STATUS-PENDING)
        (update-system-stat "successful-results" u1)
        true)
    
    (ok result-status)
  )
)

;; Validate exam result (second-level validation)
(define-public (validate-result (exam-id uint) (candidate principal) (validation-notes (string-ascii 200)))
  (let
    ((caller tx-sender)
     (result (unwrap! (map-get? exam-results { exam-id: exam-id, candidate: candidate }) ERR-INVALID-RESULT))
     (exam (unwrap! (map-get? exams exam-id) ERR-EXAM-NOT-FOUND))
     (institution-id (get institution-id exam)))
    
    ;; Validate authorization
    (asserts! (not (var-get system-paused)) ERR-NOT-AUTHORIZED)
    (asserts! (is-institution-admin caller institution-id) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status result) STATUS-PENDING) ERR-INVALID-RESULT)
    
    ;; Update result with validation
    (map-set exam-results
             { exam-id: exam-id, candidate: candidate }
             (merge result
                    {
                      status: STATUS-VALIDATED,
                      validator: (some caller),
                      validation-notes: (some validation-notes)
                    }))
    
    (ok true)
  )
)

;; Update institution authorization (admin only)
(define-public (update-institution-auth (institution-id uint) (authorized bool))
  (let
    ((institution (unwrap! (map-get? institutions institution-id) ERR-INSTITUTION-NOT-FOUND)))
    
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set institutions institution-id
             (merge institution { authorized: authorized }))
    
    (ok authorized)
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

;; Get institution information
(define-read-only (get-institution-info (institution-id uint))
  (map-get? institutions institution-id)
)

;; Get exam information
(define-read-only (get-exam-info (exam-id uint))
  (map-get? exams exam-id)
)

;; Get exam result
(define-read-only (get-result (exam-id uint) (candidate principal))
  (map-get? exam-results { exam-id: exam-id, candidate: candidate })
)

;; Check if caller is institution admin
(define-read-only (check-institution-admin (caller principal))
  (map-get? institution-admins caller)
)

;; Get system statistics
(define-read-only (get-system-stat (key (string-ascii 30)))
  (map-get? system-stats { key: key })
)

;; Get total institutions count
(define-read-only (get-total-institutions)
  (var-get total-institutions)
)

;; Get total exams count
(define-read-only (get-total-exams)
  (var-get total-exams)
)

;; Get total results count
(define-read-only (get-total-results)
  (var-get total-results)
)

;; Check if system is paused
(define-read-only (is-system-paused)
  (var-get system-paused)
)

;; Get next institution ID
(define-read-only (get-next-institution-id)
  (var-get next-institution-id)
)

;; Get next exam ID
(define-read-only (get-next-exam-id)
  (var-get next-exam-id)
)

;; Check if result is passing
(define-read-only (is-passing-result (exam-id uint) (candidate principal))
  (match (map-get? exam-results { exam-id: exam-id, candidate: candidate })
    result (or (is-eq (get status result) STATUS-PENDING) 
               (is-eq (get status result) STATUS-VALIDATED))
    false
  )
)

;; Get institution by admin
(define-read-only (get-institution-by-admin (admin principal))
  (match (map-get? institution-admins admin)
    institution-id (map-get? institutions institution-id)
    none
  )
)

;; ====================
;; CONTRACT INITIALIZATION
;; ====================

;; Initialize the contract
(init-system-stats)

;; title: exam-management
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

