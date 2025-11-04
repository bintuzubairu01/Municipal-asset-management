;; Asset Manager Contract
;; Track municipal assets, schedule maintenance, monitor depreciation, plan capital improvements, and optimize resource allocation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-params (err u103))

;; Asset types
(define-constant type-building u1)
(define-constant type-vehicle u2)
(define-constant type-equipment u3)
(define-constant type-infrastructure u4)

;; Asset status
(define-constant status-active u1)
(define-constant status-maintenance u2)
(define-constant status-retired u3)

;; Data Variables
(define-data-var total-assets uint u0)
(define-data-var total-maintenance-tasks uint u0)
(define-data-var total-capital-projects uint u0)
(define-data-var total-asset-value uint u0)

;; Data Maps

;; Asset records
(define-map assets
  { asset-id: uint }
  {
    asset-type: uint,
    name: (string-ascii 100),
    status: uint,
    acquisition-date: uint,
    acquisition-cost: uint,
    current-value: uint,
    location: (string-ascii 100),
    department: (string-ascii 50),
    manager: principal
  }
)

;; Depreciation schedules
(define-map depreciation
  { asset-id: uint }
  {
    useful-life: uint,
    depreciation-rate: uint,
    accumulated-depreciation: uint,
    last-calculated: uint
  }
)

;; Maintenance schedules
(define-map maintenance-tasks
  { task-id: uint }
  {
    asset-id: uint,
    scheduled-date: uint,
    completed-date: uint,
    cost: uint,
    technician: principal,
    completed: bool,
    notes: (string-ascii 200)
  }
)

;; Capital improvement projects
(define-map capital-projects
  { project-id: uint }
  {
    asset-id: uint,
    project-name: (string-ascii 100),
    budget: uint,
    spent: uint,
    start-date: uint,
    target-completion: uint,
    status: uint,
    manager: principal
  }
)

;; Asset maintenance history
(define-map maintenance-history
  { asset-id: uint, record-id: uint }
  {
    performed-at: uint,
    cost: uint,
    technician: principal,
    work-performed: (string-ascii 150)
  }
)

;; Authorized personnel
(define-map authorized-managers
  { manager: principal }
  { authorized: bool, department: (string-ascii 50) }
)

;; Read-only functions

(define-read-only (get-asset-info (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-depreciation-info (asset-id uint))
  (map-get? depreciation { asset-id: asset-id })
)

(define-read-only (get-maintenance-task (task-id uint))
  (map-get? maintenance-tasks { task-id: task-id })
)

(define-read-only (get-capital-project (project-id uint))
  (map-get? capital-projects { project-id: project-id })
)

(define-read-only (is-authorized (manager principal))
  (default-to false (get authorized (map-get? authorized-managers { manager: manager })))
)

(define-read-only (get-system-stats)
  {
    total-assets: (var-get total-assets),
    total-maintenance-tasks: (var-get total-maintenance-tasks),
    total-capital-projects: (var-get total-capital-projects),
    total-asset-value: (var-get total-asset-value)
  }
)

(define-read-only (calculate-current-value (asset-id uint))
  (match (map-get? assets { asset-id: asset-id })
    asset (match (map-get? depreciation { asset-id: asset-id })
      dep (- (get acquisition-cost asset) (get accumulated-depreciation dep))
      (get acquisition-cost asset)
    )
    u0
  )
)

;; Public functions

;; Authorize manager
(define-public (authorize-manager (manager principal) (department (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-managers
      { manager: manager }
      { authorized: true, department: department }
    )
    (ok true)
  )
)

;; Register new asset
(define-public (register-asset (asset-type uint) (name (string-ascii 100)) (acquisition-cost uint) (location (string-ascii 100)) (department (string-ascii 50)))
  (let
    (
      (asset-id (+ (var-get total-assets) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> acquisition-cost u0) err-invalid-params)
    
    (map-set assets
      { asset-id: asset-id }
      {
        asset-type: asset-type,
        name: name,
        status: status-active,
        acquisition-date: block-height,
        acquisition-cost: acquisition-cost,
        current-value: acquisition-cost,
        location: location,
        department: department,
        manager: tx-sender
      }
    )
    
    (var-set total-assets asset-id)
    (var-set total-asset-value (+ (var-get total-asset-value) acquisition-cost))
    (ok asset-id)
  )
)

;; Setup depreciation schedule
(define-public (setup-depreciation (asset-id uint) (useful-life uint) (depreciation-rate uint))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> useful-life u0) err-invalid-params)
    
    (map-set depreciation
      { asset-id: asset-id }
      {
        useful-life: useful-life,
        depreciation-rate: depreciation-rate,
        accumulated-depreciation: u0,
        last-calculated: block-height
      }
    )
    (ok true)
  )
)

;; Calculate depreciation
(define-public (calculate-depreciation (asset-id uint))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
      (dep (unwrap! (map-get? depreciation { asset-id: asset-id }) err-not-found))
      (periods-elapsed (- block-height (get last-calculated dep)))
      (new-depreciation (/ (* (get acquisition-cost asset) (get depreciation-rate dep) periods-elapsed) u10000))
      (total-depreciation (+ (get accumulated-depreciation dep) new-depreciation))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set depreciation
      { asset-id: asset-id }
      (merge dep {
        accumulated-depreciation: total-depreciation,
        last-calculated: block-height
      })
    )
    
    (let
      (
        (new-value (if (> (get acquisition-cost asset) total-depreciation)
          (- (get acquisition-cost asset) total-depreciation)
          u0
        ))
      )
      (map-set assets
        { asset-id: asset-id }
        (merge asset { current-value: new-value })
      )
      (ok new-value)
    )
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance (asset-id uint) (scheduled-date uint) (estimated-cost uint) (notes (string-ascii 200)))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
      (task-id (+ (var-get total-maintenance-tasks) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set maintenance-tasks
      { task-id: task-id }
      {
        asset-id: asset-id,
        scheduled-date: scheduled-date,
        completed-date: u0,
        cost: estimated-cost,
        technician: tx-sender,
        completed: false,
        notes: notes
      }
    )
    
    (var-set total-maintenance-tasks task-id)
    (ok task-id)
  )
)

;; Complete maintenance
(define-public (complete-maintenance (task-id uint) (actual-cost uint) (work-performed (string-ascii 150)))
  (let
    (
      (task (unwrap! (map-get? maintenance-tasks { task-id: task-id }) err-not-found))
      (asset (unwrap! (map-get? assets { asset-id: (get asset-id task) }) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set maintenance-tasks
      { task-id: task-id }
      (merge task {
        completed-date: block-height,
        cost: actual-cost,
        completed: true
      })
    )
    
    (ok true)
  )
)

;; Create capital improvement project
(define-public (create-capital-project (asset-id uint) (project-name (string-ascii 100)) (budget uint) (target-completion uint))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
      (project-id (+ (var-get total-capital-projects) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (> budget u0) err-invalid-params)
    
    (map-set capital-projects
      { project-id: project-id }
      {
        asset-id: asset-id,
        project-name: project-name,
        budget: budget,
        spent: u0,
        start-date: block-height,
        target-completion: target-completion,
        status: status-active,
        manager: tx-sender
      }
    )
    
    (var-set total-capital-projects project-id)
    (ok project-id)
  )
)

;; Update project spending
(define-public (update-project-spending (project-id uint) (amount uint))
  (let
    (
      (project (unwrap! (map-get? capital-projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (<= (+ (get spent project) amount) (get budget project)) err-invalid-params)
    
    (map-set capital-projects
      { project-id: project-id }
      (merge project { spent: (+ (get spent project) amount) })
    )
    (ok true)
  )
)

;; Update asset status
(define-public (update-asset-status (asset-id uint) (new-status uint))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (map-set assets
      { asset-id: asset-id }
      (merge asset { status: new-status })
    )
    (ok true)
  )
)

;; Transfer asset
(define-public (transfer-asset (asset-id uint) (new-manager principal) (new-location (string-ascii 100)))
  (let
    (
      (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (is-authorized new-manager) err-unauthorized)
    
    (map-set assets
      { asset-id: asset-id }
      (merge asset {
        manager: new-manager,
        location: new-location
      })
    )
    (ok true)
  )
)
