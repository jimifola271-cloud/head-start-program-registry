;; title: head_start_program_registry
;; version: 1.0.0
;; summary: Smart contract for Head Start Program Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-programs uint u0)

(define-map programs
  { program-id: uint }
  {
    name: (string-ascii 100),
    director: principal,
    location: (string-ascii 150),
    capacity: uint,
    enrollment: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map program-staff
  { program-id: uint, staff-address: principal }
  {
    role: (string-ascii 30),
    hired-at: uint
  }
)

(define-map children-enrolled
  { program-id: uint, child-id: uint }
  {
    name: (string-ascii 80),
    age: uint,
    enrollment-date: uint,
    status: (string-ascii 20)
  }
)

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-program-staff (program-id uint) (staff-address principal))
  (map-get? program-staff { program-id: program-id, staff-address: staff-address })
)

(define-read-only (get-total-programs)
  (ok (var-get total-programs))
)

(define-public (register-program
  (name (string-ascii 100))
  (location (string-ascii 150))
  (capacity uint)
)
  (let ((program-id (var-get total-programs)))
    (if (> capacity u0)
      (begin
        (map-set programs
          { program-id: program-id }
          {
            name: name,
            director: tx-sender,
            location: location,
            capacity: capacity,
            enrollment: u0,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (var-set total-programs (+ program-id u1))
        (ok program-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-staff
  (program-id uint)
  (staff-address principal)
  (role (string-ascii 30))
)
  (let ((program (map-get? programs { program-id: program-id })))
    (match program
      program-data
      (if (is-eq tx-sender (get director program-data))
        (begin
          (map-set program-staff
            { program-id: program-id, staff-address: staff-address }
            {
              role: role,
              hired-at: burn-block-height
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (enroll-child
  (program-id uint)
  (child-id uint)
  (name (string-ascii 80))
  (age uint)
)
  (let ((program (map-get? programs { program-id: program-id })))
    (match program
      program-data
      (if (< (get enrollment program-data) (get capacity program-data))
        (begin
          (map-set children-enrolled
            { program-id: program-id, child-id: child-id }
            {
              name: name,
              age: age,
              enrollment-date: burn-block-height,
              status: "active"
            }
          )
          (map-set programs
            { program-id: program-id }
            (merge program-data { enrollment: (+ (get enrollment program-data) u1) })
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-program-status
  (program-id uint)
  (new-status (string-ascii 20))
)
  (let ((program (map-get? programs { program-id: program-id })))
    (if (is-some program)
      (if (is-eq tx-sender (var-get contract-owner))
        (begin
          (map-set programs
            { program-id: program-id }
            (merge (unwrap! program (err ERR-NOT-FOUND)) { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
