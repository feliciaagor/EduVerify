;; EduVerify - Academic Credential Verification System
;; Version: 1.0.0
;; Issue and verify academic credentials with institutional validation

(define-map credentials uint {
  institution: principal,
  degree-title: (string-utf8 64),
  student-details: (string-utf8 256),
  graduation-date: uint,
  campus-location: (string-utf8 64),
  credential-verified: bool
})

(define-map institution-records principal (list 100 uint))
(define-map accredited-institutions principal bool)
(define-data-var credential-id-sequence uint u0)

;; Error codes
(define-constant err-not-institution (err u600))
(define-constant err-not-validator (err u601))
(define-constant err-credential-not-found (err u602))
(define-constant err-authorization-failed (err u603))
(define-constant err-record-limit-exceeded (err u604))
(define-constant err-invalid-institution-address (err u605))
(define-constant err-invalid-degree-title (err u606))
(define-constant err-invalid-student-info (err u607))
(define-constant err-invalid-graduation-date (err u608))
(define-constant err-invalid-campus-name (err u609))
(define-constant err-invalid-credential-id (err u610))

;; Education authority for accreditation control
(define-constant education-authority tx-sender)

;; Register accredited institution
(define-public (register-accredited-institution (institution principal))
  (begin
    ;; Check if sender is education authority
    (asserts! (is-eq tx-sender education-authority) err-authorization-failed)
    
    ;; Validate institution principal
    (asserts! (not (is-eq institution 'SP000000000000000000002Q6VF78)) err-invalid-institution-address)
    
    ;; Add institution to registry
    (ok (map-set accredited-institutions institution true))
  ))

;; Issue academic credential
(define-public (issue-academic-credential
  (degree-title (string-utf8 64))
  (student-details (string-utf8 256))
  (graduation-date uint)
  (campus-location (string-utf8 64)))
  (let
    ((credential-id (var-get credential-id-sequence))
     (institution tx-sender)
     (current-records (default-to (list) (map-get? institution-records institution))))
    
    ;; Validate inputs
    (asserts! (> (len degree-title) u0) err-invalid-degree-title)
    (asserts! (> (len student-details) u0) err-invalid-student-info)
    (asserts! (> graduation-date u0) err-invalid-graduation-date)
    (asserts! (> (len campus-location) u0) err-invalid-campus-name)
    
    ;; Check record limit
    (asserts! (< (len current-records) u100) err-record-limit-exceeded)
    
    ;; Store credential information
    (map-set credentials credential-id {
      institution: institution,
      degree-title: degree-title,
      student-details: student-details,
      graduation-date: graduation-date,
      campus-location: campus-location,
      credential-verified: false
    })
    
    ;; Update institution records
    (let
      ((updated-records (unwrap-panic (as-max-len? (concat (list credential-id) current-records) u100))))
      (map-set institution-records institution updated-records)
    )
    
    ;; Increment credential ID sequence
    (var-set credential-id-sequence (+ credential-id u1))
    
    (ok credential-id)))

;; Verify credential authenticity
(define-public (verify-credential-authenticity (credential-id uint))
  (begin
    ;; Validate credential ID
    (asserts! (< credential-id (var-get credential-id-sequence)) err-invalid-credential-id)
    
    (let
      ((credential (unwrap! (map-get? credentials credential-id) err-credential-not-found)))
      
      ;; Check if sender is accredited institution
      (asserts! (default-to false (map-get? accredited-institutions tx-sender)) err-not-validator)
      
      ;; Update credential verification status
      (ok (map-set credentials credential-id (merge credential {credential-verified: true})))
    )
  ))

;; Get credential details
(define-read-only (get-credential (credential-id uint))
  (map-get? credentials credential-id))

;; Get institution records
(define-read-only (get-institution-records (institution principal))
  (default-to (list) (map-get? institution-records institution)))

;; Check accredited institution status
(define-read-only (is-accredited-institution (address principal))
  (default-to false (map-get? accredited-institutions address)))

;; Get total credentials
(define-read-only (get-total-credentials)
  (var-get credential-id-sequence))

;; Get platform stats
(define-read-only (get-platform-stats)
  {
    authority: education-authority,
    total-credentials: (var-get credential-id-sequence)
  })