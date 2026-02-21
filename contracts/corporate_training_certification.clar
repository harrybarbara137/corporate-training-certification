;; title: corporate_training_certification
;; version: 1.0.0
;; summary: Smart contract for Corporate Training Certification

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATUS u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-cert-id uint u0)

(define-map certifications
  { cert-id: uint }
  { employee-address: principal, course-name: (string-ascii 100), completion-date: uint, expiry-date: uint, status: (string-ascii 20) }
)

(define-map course-registry
  { course-id: uint }
  { course-name: (string-ascii 100), provider: principal, required-hours: uint, active: bool }
)

(define-map employee-courses
  { employee: principal, course-id: uint }
  { completed: bool, completion-block: uint }
)

(define-public (register-course (course-name (string-ascii 100)) (required-hours uint))
  (let ((course-id (var-get next-cert-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set course-registry
          { course-id: course-id }
          { course-name: course-name, provider: tx-sender, required-hours: required-hours, active: true }
        )
        (var-set next-cert-id (+ course-id u1))
        (ok course-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (issue-certification (employee principal) (course-id uint) (completion-date uint) (validity-days uint))
  (let (
    (course (map-get? course-registry { course-id: course-id }))
    (cert-id (var-get next-cert-id))
    (expiry (+ completion-date (* validity-days u86400)))
  )
    (if (is-eq tx-sender (var-get contract-owner))
      (if (is-some course)
        (begin
          (map-set certifications
            { cert-id: cert-id }
            { employee-address: employee, course-name: (get course-name (unwrap! course (err ERR-NOT-FOUND))), completion-date: completion-date, expiry-date: expiry, status: "active" }
          )
          (var-set next-cert-id (+ cert-id u1))
          (ok cert-id)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (revoke-certification (cert-id uint))
  (let ((cert (map-get? certifications { cert-id: cert-id })))
    (if (is-eq tx-sender (var-get contract-owner))
      (if (is-some cert)
        (begin
          (map-set certifications
            { cert-id: cert-id }
            { employee-address: (get employee-address (unwrap! cert (err ERR-NOT-FOUND))), course-name: (get course-name (unwrap! cert (err ERR-NOT-FOUND))), completion-date: (get completion-date (unwrap! cert (err ERR-NOT-FOUND))), expiry-date: (get expiry-date (unwrap! cert (err ERR-NOT-FOUND))), status: "revoked" }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-read-only (get-certification (cert-id uint))
  (map-get? certifications { cert-id: cert-id })
)

(define-read-only (get-course-info (course-id uint))
  (map-get? course-registry { course-id: course-id })
)

(define-read-only (is-certification-valid (cert-id uint) (current-block uint))
  (let ((cert (map-get? certifications { cert-id: cert-id })))
    (if (is-some cert)
      (ok (and (is-eq (get status (unwrap! cert (err ERR-NOT-FOUND))) "active") (< current-block (get expiry-date (unwrap! cert (err ERR-NOT-FOUND))))))
      (err ERR-NOT-FOUND)
    )
  )
)
