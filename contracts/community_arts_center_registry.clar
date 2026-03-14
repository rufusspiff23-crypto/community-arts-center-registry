;; title: community_arts_center_registry
;; version: 1.0.0
;; summary: Smart contract for Community Arts Center Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-center-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map centers { id: uint } { 
  name: (string-ascii 100),
  address: (string-ascii 150),
  owner: principal,
  programs: uint,
  created-at: uint,
  active: bool
})

(define-map center-programs { center-id: uint, program-id: uint } {
  title: (string-ascii 80),
  description: (string-ascii 500),
  capacity: uint,
  registered: uint
})

(define-map center-memberships { center-id: uint, member: principal } {
  joined-at: uint,
  role: (string-ascii 20)
})

(define-read-only (get-center (center-id uint))
  (map-get? centers { id: center-id })
)

(define-read-only (get-program (center-id uint) (program-id uint))
  (map-get? center-programs { center-id: center-id, program-id: program-id })
)

(define-read-only (is-member (center-id uint) (member principal))
  (is-some (map-get? center-memberships { center-id: center-id, member: member }))
)

(define-public (register-center (name (string-ascii 100)) (address (string-ascii 150)))
  (let ((center-id (var-get next-center-id)))
    (if (is-eq (len name) u0)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set centers { id: center-id } {
          name: name,
          address: address,
          owner: tx-sender,
          programs: u0,
          created-at: burn-block-height,
          active: true
        })
        (var-set next-center-id (+ center-id u1))
        (ok center-id)
      )
    )
  )
)

(define-public (add-program (center-id uint) (program-id uint) (title (string-ascii 80)) (capacity uint))
  (let ((center (map-get? centers { id: center-id })))
    (match center
      center-data
        (if (is-eq (get owner center-data) tx-sender)
          (begin
            (map-set center-programs { center-id: center-id, program-id: program-id } {
              title: title,
              description: "",
              capacity: capacity,
              registered: u0
            })
            (map-set centers { id: center-id } 
              (merge center-data { programs: (+ (get programs center-data) u1) })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (join-center (center-id uint) (role (string-ascii 20)))
  (let ((center (map-get? centers { id: center-id })))
    (match center
      center-data
        (if (get active center-data)
          (begin
            (map-set center-memberships { center-id: center-id, member: tx-sender } {
              joined-at: burn-block-height,
              role: role
            })
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-center (center-id uint))
  (let ((center (map-get? centers { id: center-id })))
    (match center
      center-data
        (if (is-eq (get owner center-data) tx-sender)
          (begin
            (map-set centers { id: center-id }
              (merge center-data { active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-program-participant (center-id uint) (program-id uint))
  (let ((program (map-get? center-programs { center-id: center-id, program-id: program-id })))
    (match program
      program-data
        (if (< (get registered program-data) (get capacity program-data))
          (begin
            (map-set center-programs { center-id: center-id, program-id: program-id }
              (merge program-data { registered: (+ (get registered program-data) u1) })
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
