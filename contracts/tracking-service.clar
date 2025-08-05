;; Time Tracking Contract
;; A comprehensive work hour logging system for freelancers and employees
;; Features: time entry, project categorization, payment integration

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-TIME-ENTRY (err u101))
(define-constant ERR-PROJECT-NOT-FOUND (err u102))
(define-constant ERR-TIME-ENTRY-NOT-FOUND (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-ALREADY-PAID (err u105))
(define-constant ERR-INVALID-RATE (err u106))
(define-constant ERR-TIME-CONFLICT (err u107))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    hourly-rate: uint, ;; in microSTX
    client: principal,
    is-active: bool,
    created-at: uint
  }
)

(define-map time-entries
  { entry-id: uint }
  {
    worker: principal,
    project-id: uint,
    start-time: uint, ;; block height
    end-time: uint,   ;; block height
    hours: uint,      ;; in hundredths of hours (e.g., 150 = 1.5 hours)
    description: (string-ascii 200),
    is-paid: bool,
    created-at: uint
  }
)

(define-map worker-projects
  { worker: principal, project-id: uint }
  { is-authorized: bool }
)

(define-map project-totals
  { project-id: uint }
  {
    total-hours: uint,
    total-unpaid-hours: uint,
    total-earned: uint,
    total-unpaid-amount: uint
  }
)

;; Data variables
(define-data-var next-project-id uint u1)
(define-data-var next-entry-id uint u1)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-time-entry (entry-id uint))
  (map-get? time-entries { entry-id: entry-id })
)

(define-read-only (get-project-totals (project-id uint))
  (map-get? project-totals { project-id: project-id })
)

(define-read-only (is-worker-authorized (worker principal) (project-id uint))
  (default-to false
    (get is-authorized
      (map-get? worker-projects { worker: worker, project-id: project-id })
    )
  )
)

(define-read-only (calculate-entry-amount (entry-id uint))
  (match (get-time-entry entry-id)
    entry-data
      (match (get-project (get project-id entry-data))
        project-data
          (ok (* (get hours entry-data) (get hourly-rate project-data)))
        ERR-PROJECT-NOT-FOUND
      )
    ERR-TIME-ENTRY-NOT-FOUND
  )
)

(define-read-only (get-worker-unpaid-entries (worker principal) (project-id uint))
  (ok (filter is-unpaid-entry-for-worker
    (map get-entry-with-id
      (map - (list (var-get next-entry-id)) (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10))
    )
  ))
)

;; Helper functions for filtering
(define-private (is-unpaid-entry-for-worker (entry-data (optional { entry-id: uint, worker: principal, project-id: uint, is-paid: bool })))
  (match entry-data
    data (and (not (get is-paid data))
              (is-eq (get worker data) tx-sender))
    false
  )
)

(define-private (get-entry-with-id (entry-id uint))
  (match (get-time-entry entry-id)
    entry-data (some {
      entry-id: entry-id,
      worker: (get worker entry-data),
      project-id: (get project-id entry-data),
      is-paid: (get is-paid entry-data)
    })
    none
  )
)

;; Public functions

;; Create a new project
(define-public (create-project
  (name (string-ascii 50))
  (description (string-ascii 200))
  (hourly-rate uint)
  (client principal)
)
  (let
    (
      (project-id (var-get next-project-id))
      (current-block stacks-block-height)
    )
    (asserts! (> hourly-rate u0) ERR-INVALID-RATE)

    (map-set projects
      { project-id: project-id }
      {
        name: name,
        description: description,
        hourly-rate: hourly-rate,
        client: client,
        is-active: true,
        created-at: current-block
      }
    )

    ;; Initialize project totals
    (map-set project-totals
      { project-id: project-id }
      {
        total-hours: u0,
        total-unpaid-hours: u0,
        total-earned: u0,
        total-unpaid-amount: u0
      }
    )

    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Authorize a worker for a project
(define-public (authorize-worker (worker principal) (project-id uint))
  (let
    (
      (project-data (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                  (is-eq tx-sender (get client project-data)))
              ERR-NOT-AUTHORIZED)

    (map-set worker-projects
      { worker: worker, project-id: project-id }
      { is-authorized: true }
    )
    (ok true)
  )
)

;; Log time entry
(define-public (log-time-entry
  (project-id uint)
  (start-time uint)
  (end-time uint)
  (hours uint)
  (description (string-ascii 200))
)
  (let
    (
      (entry-id (var-get next-entry-id))
      (current-block stacks-block-height)
      (project-data (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
      (current-totals (default-to
        { total-hours: u0, total-unpaid-hours: u0, total-earned: u0, total-unpaid-amount: u0 }
        (get-project-totals project-id)
      ))
      (entry-amount (* hours (get hourly-rate project-data)))
    )

    ;; Validate authorization and input
    (asserts! (is-worker-authorized tx-sender project-id) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active project-data) ERR-PROJECT-NOT-FOUND)
    (asserts! (> hours u0) ERR-INVALID-TIME-ENTRY)
    (asserts! (>= end-time start-time) ERR-INVALID-TIME-ENTRY)

    ;; Create time entry
    (map-set time-entries
      { entry-id: entry-id }
      {
        worker: tx-sender,
        project-id: project-id,
        start-time: start-time,
        end-time: end-time,
        hours: hours,
        description: description,
        is-paid: false,
        created-at: current-block
      }
    )

    ;; Update project totals
    (map-set project-totals
      { project-id: project-id }
      {
        total-hours: (+ (get total-hours current-totals) hours),
        total-unpaid-hours: (+ (get total-unpaid-hours current-totals) hours),
        total-earned: (+ (get total-earned current-totals) entry-amount),
        total-unpaid-amount: (+ (get total-unpaid-amount current-totals) entry-amount)
      }
    )

    (var-set next-entry-id (+ entry-id u1))
    (ok entry-id)
  )
)

;; Update time entry (only by the worker who created it, and only if unpaid)
(define-public (update-time-entry
  (entry-id uint)
  (hours uint)
  (description (string-ascii 200))
)
  (let
    (
      (entry-data (unwrap! (get-time-entry entry-id) ERR-TIME-ENTRY-NOT-FOUND))
      (project-data (unwrap! (get-project (get project-id entry-data)) ERR-PROJECT-NOT-FOUND))
      (current-totals (unwrap! (get-project-totals (get project-id entry-data)) ERR-PROJECT-NOT-FOUND))
      (old-amount (* (get hours entry-data) (get hourly-rate project-data)))
      (new-amount (* hours (get hourly-rate project-data)))
      (hours-diff (if (>= hours (get hours entry-data))
                     (- hours (get hours entry-data))
                     (- (get hours entry-data) hours)))
    )

    ;; Validate authorization and state
    (asserts! (is-eq tx-sender (get worker entry-data)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-paid entry-data)) ERR-ALREADY-PAID)
    (asserts! (> hours u0) ERR-INVALID-TIME-ENTRY)

    ;; Update time entry
    (map-set time-entries
      { entry-id: entry-id }
      (merge entry-data {
        hours: hours,
        description: description
      })
    )

    ;; Update project totals
    (map-set project-totals
      { project-id: (get project-id entry-data) }
      {
        total-hours: (if (>= hours (get hours entry-data))
                        (+ (get total-hours current-totals) hours-diff)
                        (- (get total-hours current-totals) hours-diff)),
        total-unpaid-hours: (if (>= hours (get hours entry-data))
                               (+ (get total-unpaid-hours current-totals) hours-diff)
                               (- (get total-unpaid-hours current-totals) hours-diff)),
        total-earned: (if (>= new-amount old-amount)
                         (+ (get total-earned current-totals) (- new-amount old-amount))
                         (- (get total-earned current-totals) (- old-amount new-amount))),
        total-unpaid-amount: (if (>= new-amount old-amount)
                                (+ (get total-unpaid-amount current-totals) (- new-amount old-amount))
                                (- (get total-unpaid-amount current-totals) (- old-amount new-amount)))
      }
    )

    (ok true)
  )
)

;; Pay for time entry
(define-public (pay-time-entry (entry-id uint))
  (let
    (
      (entry-data (unwrap! (get-time-entry entry-id) ERR-TIME-ENTRY-NOT-FOUND))
      (project-data (unwrap! (get-project (get project-id entry-data)) ERR-PROJECT-NOT-FOUND))
      (amount (* (get hours entry-data) (get hourly-rate project-data)))
      (current-totals (unwrap! (get-project-totals (get project-id entry-data)) ERR-PROJECT-NOT-FOUND))
    )

    ;; Validate authorization and state
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                  (is-eq tx-sender (get client project-data)))
              ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-paid entry-data)) ERR-ALREADY-PAID)

    ;; Transfer payment
    (try! (stx-transfer? amount tx-sender (get worker entry-data)))

    ;; Mark as paid
    (map-set time-entries
      { entry-id: entry-id }
      (merge entry-data { is-paid: true })
    )

    ;; Update project totals
    (map-set project-totals
      { project-id: (get project-id entry-data) }
      (merge current-totals {
        total-unpaid-hours: (- (get total-unpaid-hours current-totals) (get hours entry-data)),
        total-unpaid-amount: (- (get total-unpaid-amount current-totals) amount)
      })
    )

    (ok amount)
  )
)

;; Batch pay all unpaid entries for a project
(define-public (pay-all-project-entries (project-id uint))
  (let
    (
      (project-data (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
      (totals (unwrap! (get-project-totals project-id) ERR-PROJECT-NOT-FOUND))
      (total-amount (get total-unpaid-amount totals))
    )

    ;; Validate authorization
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                  (is-eq tx-sender (get client project-data)))
              ERR-NOT-AUTHORIZED)
    (asserts! (> total-amount u0) ERR-INSUFFICIENT-FUNDS)

    ;; Reset unpaid totals
    (map-set project-totals
      { project-id: project-id }
      (merge totals {
        total-unpaid-hours: u0,
        total-unpaid-amount: u0
      })
    )

    (ok total-amount)
  )
)

;; Deactivate project
(define-public (deactivate-project (project-id uint))
  (let
    (
      (project-data (unwrap! (get-project project-id) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER)
                  (is-eq tx-sender (get client project-data)))
              ERR-NOT-AUTHORIZED)

    (map-set projects
      { project-id: project-id }
      (merge project-data { is-active: false })
    )
    (ok true)
  )
)
