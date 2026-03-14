;; title: barber_college_registry
;; version: 1.0.0
;; summary: Smart contract for Barber College Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map colleges
  { college-id: uint }
  { name: (string-ascii 100), owner: principal, created-at: uint, student-count: uint }
)

(define-map instructors
  { instructor-id: uint }
  { name: (string-ascii 100), college-id: uint, license-number: (string-ascii 50), active: bool }
)

(define-map students
  { student-id: uint }
  { name: (string-ascii 100), college-id: uint, enrollment-date: uint, completed: bool }
)

(define-data-var next-college-id uint u1)
(define-data-var next-instructor-id uint u1)
(define-data-var next-student-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-college (name (string-ascii 100)))
  (let ((college-id (var-get next-college-id)))
    (if (> (len name) u0)
      (begin
        (map-set colleges
          { college-id: college-id }
          { name: name, owner: tx-sender, created-at: burn-block-height, student-count: u0 }
        )
        (var-set next-college-id (+ college-id u1))
        (ok college-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-instructor (instructor-id uint) (college-id uint) (name (string-ascii 100)) (license (string-ascii 50)))
  (let ((college (map-get? colleges { college-id: college-id })))
    (if (is-some college)
      (begin
        (map-set instructors
          { instructor-id: instructor-id }
          { name: name, college-id: college-id, license-number: license, active: true }
        )
        (ok instructor-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (enroll-student (college-id uint) (name (string-ascii 100)))
  (let ((college (map-get? colleges { college-id: college-id })) (student-id (var-get next-student-id)))
    (if (is-some college)
      (begin
        (map-set students
          { student-id: student-id }
          { name: name, college-id: college-id, enrollment-date: burn-block-height, completed: false }
        )
        (var-set next-student-id (+ student-id u1))
        (ok student-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-student (student-id uint))
  (let ((student (map-get? students { student-id: student-id })))
    (if (is-some student)
      (begin
        (map-set students
          { student-id: student-id }
          (merge (unwrap-panic student) { completed: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-instructor (instructor-id uint))
  (let ((instructor (map-get? instructors { instructor-id: instructor-id })))
    (if (is-some instructor)
      (begin
        (map-set instructors
          { instructor-id: instructor-id }
          (merge (unwrap-panic instructor) { active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-college (college-id uint))
  (map-get? colleges { college-id: college-id })
)

(define-read-only (get-instructor (instructor-id uint))
  (map-get? instructors { instructor-id: instructor-id })
)

(define-read-only (get-student (student-id uint))
  (map-get? students { student-id: student-id })
)
