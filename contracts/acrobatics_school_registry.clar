;; title: acrobatics_school_registry
;; version: 1.0.0
;; summary: Smart contract for Acrobatics School Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LEVEL u422)

(define-data-var school-counter uint u0)
(define-data-var instructor-counter uint u0)

(define-map schools
  { school-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 150),
    established-at: uint,
    active: bool,
    total-students: uint
  }
)

(define-map instructors
  { instructor-id: uint }
  {
    name: (string-ascii 100),
    school-id: uint,
    certification-level: uint,
    hire-date: uint,
    active: bool
  }
)

(define-map school-roster
  { school-id: uint, student-index: uint }
  {
    student-name: (string-ascii 100),
    level: uint,
    enrolled-date: uint
  }
)

(define-read-only (get-school (school-id uint))
  (map-get? schools { school-id: school-id })
)

(define-read-only (get-instructor (instructor-id uint))
  (map-get? instructors { instructor-id: instructor-id })
)

(define-read-only (get-school-count)
  (ok (var-get school-counter))
)

(define-public (register-school (name (string-ascii 100)) (location (string-ascii 150)))
  (let
    (
      (school-id (var-get school-counter))
    )
    (if (> (len name) u0)
      (begin
        (map-set schools
          { school-id: school-id }
          {
            name: name,
            owner: tx-sender,
            location: location,
            established-at: burn-block-height,
            active: true,
            total-students: u0
          }
        )
        (var-set school-counter (+ school-id u1))
        (ok school-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (hire-instructor (school-id uint) (name (string-ascii 100)) (cert-level uint))
  (let
    (
      (school (map-get? schools { school-id: school-id }))
      (instructor-id (var-get instructor-counter))
    )
    (match school
      school-data
      (if (is-eq (get owner school-data) tx-sender)
        (if (and (> cert-level u0) (<= cert-level u5))
          (begin
            (map-set instructors
              { instructor-id: instructor-id }
              {
                name: name,
                school-id: school-id,
                certification-level: cert-level,
                hire-date: burn-block-height,
                active: true
              }
            )
            (var-set instructor-counter (+ instructor-id u1))
            (ok instructor-id)
          )
          (err ERR-INVALID-LEVEL)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (enroll-student (school-id uint) (student-name (string-ascii 100)) (level uint))
  (let
    (
      (school (map-get? schools { school-id: school-id }))
    )
    (match school
      school-data
      (if (is-eq (get owner school-data) tx-sender)
        (if (and (> level u0) (<= level u10))
          (let
            (
              (current-count (get total-students school-data))
            )
            (map-set school-roster
              { school-id: school-id, student-index: current-count }
              {
                student-name: student-name,
                level: level,
                enrolled-date: burn-block-height
              }
            )
            (map-set schools
              { school-id: school-id }
              (merge school-data { total-students: (+ current-count u1) })
            )
            (ok (+ current-count u1))
          )
          (err ERR-INVALID-LEVEL)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-school (school-id uint))
  (let
    (
      (school (map-get? schools { school-id: school-id }))
    )
    (match school
      school-data
      (if (is-eq (get owner school-data) tx-sender)
        (begin
          (map-set schools
            { school-id: school-id }
            (merge school-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
