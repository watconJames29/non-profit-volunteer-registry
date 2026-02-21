;; title: non_profit_volunteer_registry
;; version: 1.0.0
;; summary: Smart contract for Non-Profit Volunteer Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map volunteers
  { volunteer-id: principal }
  { name: (string-ascii 100), organization: (string-ascii 100), hours: uint, created-at: uint, active: bool }
)

(define-map organizations
  { org-id: principal }
  { name: (string-ascii 100), admin: principal, created-at: uint, volunteer-count: uint }
)

(define-map volunteer-tasks
  { task-id: uint }
  { volunteer: principal, organization: principal, description: (string-ascii 200), hours: uint, completed: bool, created-at: uint }
)

(define-data-var task-counter uint u0)

(define-public (register-volunteer (name (string-ascii 100)) (org (string-ascii 100)))
  (let ((volunteer tx-sender))
    (if (is-some (map-get? volunteers { volunteer-id: volunteer }))
      (err ERR-ALREADY-EXISTS)
      (ok (map-set volunteers
        { volunteer-id: volunteer }
        { name: name, organization: org, hours: u0, created-at: burn-block-height, active: true }
      ))
    )
  )
)

(define-public (register-organization (name (string-ascii 100)))
  (let ((org-admin tx-sender))
    (if (is-some (map-get? organizations { org-id: org-admin }))
      (err ERR-ALREADY-EXISTS)
      (ok (map-set organizations
        { org-id: org-admin }
        { name: name, admin: org-admin, created-at: burn-block-height, volunteer-count: u0 }
      ))
    )
  )
)

(define-public (log-volunteer-hours (volunteer principal) (hours uint))
  (let ((org tx-sender))
    (if (is-none (map-get? organizations { org-id: org }))
      (err ERR-UNAUTHORIZED)
      (match (map-get? volunteers { volunteer-id: volunteer })
        volunteer-data
        (ok (map-set volunteers
          { volunteer-id: volunteer }
          (merge volunteer-data { hours: (+ (get hours volunteer-data) hours) })
        ))
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (create-task (volunteer principal) (description (string-ascii 200)) (hours uint))
  (let ((org tx-sender) (task-id (var-get task-counter)))
    (if (is-none (map-get? organizations { org-id: org }))
      (err ERR-UNAUTHORIZED)
      (begin
        (var-set task-counter (+ task-id u1))
        (ok (map-set volunteer-tasks
          { task-id: task-id }
          { volunteer: volunteer, organization: org, description: description, hours: hours, completed: false, created-at: burn-block-height }
        ))
      )
    )
  )
)

(define-public (mark-task-completed (task-id uint))
  (let ((org tx-sender))
    (if (is-none (map-get? organizations { org-id: org }))
      (err ERR-UNAUTHORIZED)
      (match (map-get? volunteer-tasks { task-id: task-id })
        task-data
        (ok (map-set volunteer-tasks
          { task-id: task-id }
          (merge task-data { completed: true })
        ))
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-read-only (get-volunteer-info (volunteer principal))
  (map-get? volunteers { volunteer-id: volunteer })
)

(define-read-only (get-organization-info (org principal))
  (map-get? organizations { org-id: org })
)

(define-read-only (get-task-info (task-id uint))
  (map-get? volunteer-tasks { task-id: task-id })
)
