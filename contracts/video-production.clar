
(define-constant err-unauthorized (err u1))
(define-constant err-project-not-found (err u2))
(define-constant err-invalid-status (err u3))

(define-data-var project-counter uint u0)
(define-data-var production-counter uint u0)
(define-data-var asset-counter uint u0)

(define-map studios
  { studio-id: uint }
  {
    name: (string-ascii 128),
    owner: principal,
    total-projects: uint,
    active-projects: uint,
    registered-at: uint
  }
)

(define-map video-projects
  { project-id: uint }
  {
    studio-id: uint,
    title: (string-ascii 256),
    status: (string-ascii 32),
    duration-minutes: uint,
    target-audience: (string-ascii 64),
    created-at: uint,
    completion-percentage: uint
  }
)

(define-map production-phases
  { project-id: uint, phase-id: uint }
  {
    phase-name: (string-ascii 64),
    is-complete: bool,
    completed-at: uint,
    reviewed: bool
  }
)

(define-map asset-library
  { asset-id: uint }
  {
    project-id: uint,
    asset-type: (string-ascii 32),
    filename: (string-ascii 256),
    size-mb: uint,
    uploaded-at: uint,
    is-archived: bool
  }
)

(define-map editing-tasks
  { task-id: uint }
  {
    project-id: uint,
    task-type: (string-ascii 64),
    assigned-to: principal,
    status: (string-ascii 32),
    priority: uint,
    created-at: uint
  }
)

(define-public (register-studio (name (string-ascii 128)))
  (let
    (
      (new-id (+ (var-get project-counter) u1))
      (caller tx-sender)
    )
    (map-set studios
      { studio-id: new-id }
      {
        name: name,
        owner: caller,
        total-projects: u0,
        active-projects: u0,
        registered-at: u0
      }
    )
    (var-set project-counter new-id)
    (ok new-id)
  )
)

(define-public (create-project (studio-id uint) (title (string-ascii 256)) (duration uint) (audience (string-ascii 64)))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
      (new-project-id (+ (var-get production-counter) u1))
    )
    (match studio
      studio-data
        (if (is-eq (get owner studio-data) tx-sender)
          (begin
            (map-set video-projects
              { project-id: new-project-id }
              {
                studio-id: studio-id,
                title: title,
                status: "planning",
                duration-minutes: duration,
                target-audience: audience,
                created-at: u0,
                completion-percentage: u0
              }
            )
            (var-set production-counter new-project-id)
            (ok new-project-id)
          )
          err-unauthorized
        )
      err-project-not-found
    )
  )
)

(define-public (update-project-status (project-id uint) (new-status (string-ascii 32)))
  (let ((project (map-get? video-projects { project-id: project-id })))
    (match project
      project-data
        (begin
          (map-set video-projects
            { project-id: project-id }
            (merge project-data { status: new-status })
          )
          (ok true)
        )
      err-project-not-found
    )
  )
)

(define-public (complete-production-phase (project-id uint) (phase-id uint) (phase-name (string-ascii 64)))
  (let ((project (map-get? video-projects { project-id: project-id })))
    (match project
      project-data
        (begin
          (map-set production-phases
            { project-id: project-id, phase-id: phase-id }
            {
              phase-name: phase-name,
              is-complete: true,
              completed-at: u0,
              reviewed: false
            }
          )
          (ok true)
        )
      err-project-not-found
    )
  )
)

(define-public (upload-asset (project-id uint) (asset-type (string-ascii 32)) (filename (string-ascii 256)) (size-mb uint))
  (let
    (
      (project (map-get? video-projects { project-id: project-id }))
      (new-asset-id (+ (var-get asset-counter) u1))
    )
    (match project
      project-data
        (begin
          (map-set asset-library
            { asset-id: new-asset-id }
            {
              project-id: project-id,
              asset-type: asset-type,
              filename: filename,
              size-mb: size-mb,
              uploaded-at: u0,
              is-archived: false
            }
          )
          (var-set asset-counter new-asset-id)
          (ok new-asset-id)
        )
      err-project-not-found
    )
  )
)

(define-public (assign-editing-task (project-id uint) (task-type (string-ascii 64)) (assigned-to principal) (priority uint))
  (let
    (
      (project (map-get? video-projects { project-id: project-id }))
      (new-task-id (+ (var-get asset-counter) u1))
    )
    (match project
      project-data
        (begin
          (map-set editing-tasks
            { task-id: new-task-id }
            {
              project-id: project-id,
              task-type: task-type,
              assigned-to: assigned-to,
              status: "pending",
              priority: priority,
              created-at: u0
            }
          )
          (ok true)
        )
      err-project-not-found
    )
  )
)

(define-public (update-task-status (task-id uint) (new-status (string-ascii 32)))
  (let ((task (map-get? editing-tasks { task-id: task-id })))
    (match task
      task-data
        (begin
          (map-set editing-tasks
            { task-id: task-id }
            (merge task-data { status: new-status })
          )
          (ok true)
        )
      err-invalid-status
    )
  )
)

(define-public (update-completion-percentage (project-id uint) (percentage uint))
  (let ((project (map-get? video-projects { project-id: project-id })))
    (match project
      project-data
        (begin
          (map-set video-projects
            { project-id: project-id }
            (merge project-data { completion-percentage: percentage })
          )
          (ok true)
        )
      err-project-not-found
    )
  )
)

(define-read-only (get-studio-info (studio-id uint))
  (map-get? studios { studio-id: studio-id })
)

(define-read-only (get-project-info (project-id uint))
  (map-get? video-projects { project-id: project-id })
)

(define-read-only (get-production-phase (project-id uint) (phase-id uint))
  (map-get? production-phases { project-id: project-id, phase-id: phase-id })
)

(define-read-only (get-asset-info (asset-id uint))
  (map-get? asset-library { asset-id: asset-id })
)

(define-read-only (get-editing-task (task-id uint))
  (map-get? editing-tasks { task-id: task-id })
)

(define-read-only (get-total-projects)
  (var-get production-counter)
)

(define-read-only (get-total-assets)
  (var-get asset-counter)
)

