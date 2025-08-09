;; ================================================================================================
;; WEDDING GUEST COORDINATOR - COMPREHENSIVE RSVP & SEATING MANAGEMENT SYSTEM
;; ================================================================================================
;; A production-ready smart contract system for managing wedding RSVPs, dietary restrictions,
;; plus-ones, and seating arrangements with role-based access control.
;; ================================================================================================

;; ================================================================================================
;; CONTRACT 1: GUEST MANAGEMENT CORE
;; ================================================================================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-GUEST-NOT-FOUND (err u1002))
(define-constant ERR-GUEST-ALREADY-EXISTS (err u1003))
(define-constant ERR-INVALID-RSVP-STATUS (err u1004))
(define-constant ERR-PLUS-ONE-LIMIT-EXCEEDED (err u1005))
(define-constant ERR-EVENT-NOT-FOUND (err u1006))
(define-constant ERR-RSVP-DEADLINE-PASSED (err u1007))
(define-constant ERR-SEATING-CAPACITY-EXCEEDED (err u1008))

;; Contract owner (event planner)
(define-constant CONTRACT-OWNER tx-sender)

;; RSVP status constants
(define-constant RSVP-PENDING u0)
(define-constant RSVP-ACCEPTED u1)
(define-constant RSVP-DECLINED u2)

;; Event configuration
(define-data-var event-name (string-ascii 100) "")
(define-data-var event-date uint u0)
(define-data-var rsvp-deadline uint u0)
(define-data-var max-guests uint u200)
(define-data-var plus-one-limit uint u1)

;; Guest information structure
(define-map guests
  { guest-id: uint }
  {
    name: (string-ascii 50),
    email: (string-ascii 100),
    phone: (string-ascii 20),
    rsvp-status: uint,
    dietary-restrictions: (string-ascii 200),
    plus-one-count: uint,
    plus-one-names: (list 3 (string-ascii 50)),
    table-assignment: (optional uint),
    seat-number: (optional uint),
    created-at: uint,
    updated-at: uint
  }
)

;; Guest lookup by email
(define-map guest-email-lookup
  { email: (string-ascii 100) }
  { guest-id: uint }
)

;; Counter for guest IDs
(define-data-var next-guest-id uint u1)

;; Statistics tracking
(define-data-var total-guests uint u0)
(define-data-var accepted-rsvps uint u0)
(define-data-var declined-rsvps uint u0)
(define-data-var pending-rsvps uint u0)
(define-data-var total-plus-ones uint u0)

;; Authorized coordinators (can modify guest data)
(define-map authorized-coordinators principal bool)

;; ================================================================================================
;; AUTHORIZATION FUNCTIONS
;; ================================================================================================

(define-private (is-authorized (caller principal))
  (or
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-coordinators caller))
  )
)

(define-public (add-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-coordinators coordinator true))
  )
)

(define-public (remove-coordinator (coordinator principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-delete authorized-coordinators coordinator))
  )
)

;; ================================================================================================
;; EVENT CONFIGURATION FUNCTIONS
;; ================================================================================================

(define-public (setup-event
  (name (string-ascii 100))
  (date uint)
  (deadline uint)
  (max-capacity uint)
  (plus-one-max uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (var-set event-name name)
    (var-set event-date date)
    (var-set rsvp-deadline deadline)
    (var-set max-guests max-capacity)
    (var-set plus-one-limit plus-one-max)
    (ok true)
  )
)

;; ================================================================================================
;; GUEST MANAGEMENT FUNCTIONS
;; ================================================================================================

(define-public (add-guest
  (name (string-ascii 50))
  (email (string-ascii 100))
  (phone (string-ascii 20))
)
  (let
    (
      (guest-id (var-get next-guest-id))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (is-none (map-get? guest-email-lookup { email: email })) ERR-GUEST-ALREADY-EXISTS)
      (asserts! (< (var-get total-guests) (var-get max-guests)) ERR-SEATING-CAPACITY-EXCEEDED)

      ;; Create guest record
      (map-set guests
        { guest-id: guest-id }
        {
          name: name,
          email: email,
          phone: phone,
          rsvp-status: RSVP-PENDING,
          dietary-restrictions: "",
          plus-one-count: u0,
          plus-one-names: (list),
          table-assignment: none,
          seat-number: none,
          created-at: current-block,
          updated-at: current-block
        }
      )

      ;; Create email lookup
      (map-set guest-email-lookup { email: email } { guest-id: guest-id })

      ;; Update counters
      (var-set next-guest-id (+ guest-id u1))
      (var-set total-guests (+ (var-get total-guests) u1))
      (var-set pending-rsvps (+ (var-get pending-rsvps) u1))

      (ok guest-id)
    )
  )
)

(define-public (update-rsvp
  (guest-id uint)
  (status uint)
  (dietary-notes (string-ascii 200))
  (plus-ones (list 3 (string-ascii 50)))
)
  (let
    (
      (guest-data (unwrap! (map-get? guests { guest-id: guest-id }) ERR-GUEST-NOT-FOUND))
      (current-block stacks-block-height)
      (old-status (get rsvp-status guest-data))
      (old-plus-ones (get plus-one-count guest-data))
      (plus-one-count (len plus-ones))
    )
    (begin
      (asserts! (< current-block (var-get rsvp-deadline)) ERR-RSVP-DEADLINE-PASSED)
      (asserts! (<= status u2) ERR-INVALID-RSVP-STATUS)
      (asserts! (<= plus-one-count (var-get plus-one-limit)) ERR-PLUS-ONE-LIMIT-EXCEEDED)

      ;; Update guest record
      (map-set guests
        { guest-id: guest-id }
        (merge guest-data {
          rsvp-status: status,
          dietary-restrictions: dietary-notes,
          plus-one-count: plus-one-count,
          plus-one-names: plus-ones,
          updated-at: current-block
        })
      )

      ;; Update statistics
      (update-rsvp-stats old-status status)
      (update-plus-one-stats old-plus-ones plus-one-count)

      (ok true)
    )
  )
)

(define-private (update-rsvp-stats (old-status uint) (new-status uint))
  (begin
    ;; Decrement old status count
    (if (is-eq old-status RSVP-PENDING)
      (var-set pending-rsvps (- (var-get pending-rsvps) u1))
      (if (is-eq old-status RSVP-ACCEPTED)
        (var-set accepted-rsvps (- (var-get accepted-rsvps) u1))
        (var-set declined-rsvps (- (var-get declined-rsvps) u1))
      )
    )

    ;; Increment new status count
    (if (is-eq new-status RSVP-PENDING)
      (var-set pending-rsvps (+ (var-get pending-rsvps) u1))
      (if (is-eq new-status RSVP-ACCEPTED)
        (var-set accepted-rsvps (+ (var-get accepted-rsvps) u1))
        (var-set declined-rsvps (+ (var-get declined-rsvps) u1))
      )
    )
  )
)

(define-private (update-plus-one-stats (old-count uint) (new-count uint))
  (begin
    (var-set total-plus-ones (- (var-get total-plus-ones) old-count))
    (var-set total-plus-ones (+ (var-get total-plus-ones) new-count))
  )
)

;; ================================================================================================
;; SEATING MANAGEMENT FUNCTIONS
;; ================================================================================================

(define-public (assign-seating
  (guest-id uint)
  (table uint)
  (seat uint)
)
  (let
    (
      (guest-data (unwrap! (map-get? guests { guest-id: guest-id }) ERR-GUEST-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (is-eq (get rsvp-status guest-data) RSVP-ACCEPTED) ERR-INVALID-RSVP-STATUS)

      (map-set guests
        { guest-id: guest-id }
        (merge guest-data {
          table-assignment: (some table),
          seat-number: (some seat),
          updated-at: current-block
        })
      )

      (ok true)
    )
  )
)

(define-public (remove-seating (guest-id uint))
  (let
    (
      (guest-data (unwrap! (map-get? guests { guest-id: guest-id }) ERR-GUEST-NOT-FOUND))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)

      (map-set guests
        { guest-id: guest-id }
        (merge guest-data {
          table-assignment: none,
          seat-number: none,
          updated-at: current-block
        })
      )

      (ok true)
    )
  )
)

;; ================================================================================================
;; READ-ONLY FUNCTIONS
;; ================================================================================================

(define-read-only (get-guest-by-id (guest-id uint))
  (map-get? guests { guest-id: guest-id })
)

(define-read-only (get-guest-by-email (email (string-ascii 100)))
  (match (map-get? guest-email-lookup { email: email })
    lookup-data (map-get? guests { guest-id: (get guest-id lookup-data) })
    none
  )
)

(define-read-only (get-event-info)
  {
    name: (var-get event-name),
    date: (var-get event-date),
    rsvp-deadline: (var-get rsvp-deadline),
    max-guests: (var-get max-guests),
    plus-one-limit: (var-get plus-one-limit)
  }
)

(define-read-only (get-rsvp-statistics)
  {
    total-guests: (var-get total-guests),
    accepted: (var-get accepted-rsvps),
    declined: (var-get declined-rsvps),
    pending: (var-get pending-rsvps),
    total-plus-ones: (var-get total-plus-ones),
    total-attending: (+ (var-get accepted-rsvps) (var-get total-plus-ones)),
    attendance-rate: (if (> (var-get total-guests) u0)
      (/ (* (var-get accepted-rsvps) u100) (var-get total-guests))
      u0
    )
  }
)

(define-read-only (check-guest-status (guest-id uint) (status uint))
  (match (map-get? guests { guest-id: guest-id })
    guest-data (is-eq (get rsvp-status guest-data) status)
    false
  )
)

(define-read-only (is-guest-seated (guest-id uint))
  (match (map-get? guests { guest-id: guest-id })
    guest-data (is-some (get table-assignment guest-data))
    false
  )
)

(define-read-only (get-guest-dietary-info (guest-id uint))
  (match (map-get? guests { guest-id: guest-id })
    guest-data
      (if (and
            (is-eq (get rsvp-status guest-data) RSVP-ACCEPTED)
            (> (len (get dietary-restrictions guest-data)) u0)
          )
        (some (get dietary-restrictions guest-data))
        none
      )
    none
  )
)

;; ================================================================================================
;; CONTRACT 2: SEATING CHART MANAGER
;; ================================================================================================

;; Table configuration
(define-map table-config
  { table-number: uint }
  {
    capacity: uint,
    table-name: (string-ascii 30),
    special-notes: (string-ascii 100),
    occupied-seats: uint
  }
)

;; Seat assignments tracking
(define-map seat-assignments
  { table: uint, seat: uint }
  { guest-id: uint, guest-name: (string-ascii 50), is-plus-one: bool }
)

;; Table statistics
(define-data-var total-tables uint u0)
(define-data-var total-table-capacity uint u0)
(define-data-var total-assigned-seats uint u0)

;; ================================================================================================
;; TABLE MANAGEMENT FUNCTIONS
;; ================================================================================================

(define-public (create-table
  (table-number uint)
  (capacity uint)
  (table-name (string-ascii 30))
  (notes (string-ascii 100))
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? table-config { table-number: table-number })) ERR-GUEST-ALREADY-EXISTS)

    (map-set table-config
      { table-number: table-number }
      {
        capacity: capacity,
        table-name: table-name,
        special-notes: notes,
        occupied-seats: u0
      }
    )

    (var-set total-tables (+ (var-get total-tables) u1))
    (var-set total-table-capacity (+ (var-get total-table-capacity) capacity))

    (ok true)
  )
)

(define-public (assign-seat-detailed
  (guest-id uint)
  (table uint)
  (seat uint)
  (guest-name (string-ascii 50))
  (is-plus-one bool)
)
  (let
    (
      (table-data (unwrap! (map-get? table-config { table-number: table }) ERR-EVENT-NOT-FOUND))
      (current-occupied (get occupied-seats table-data))
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (< current-occupied (get capacity table-data)) ERR-SEATING-CAPACITY-EXCEEDED)
      (asserts! (is-none (map-get? seat-assignments { table: table, seat: seat })) ERR-GUEST-ALREADY-EXISTS)

      ;; Create seat assignment
      (map-set seat-assignments
        { table: table, seat: seat }
        { guest-id: guest-id, guest-name: guest-name, is-plus-one: is-plus-one }
      )

      ;; Update table occupancy
      (map-set table-config
        { table-number: table }
        (merge table-data { occupied-seats: (+ current-occupied u1) })
      )

      ;; Update global seat counter
      (var-set total-assigned-seats (+ (var-get total-assigned-seats) u1))

      ;; Update guest record if not plus-one
      (if (not is-plus-one)
        (assign-seating guest-id table seat)
        (ok true)
      )
    )
  )
)

(define-public (remove-seat-assignment (table uint) (seat uint))
  (let
    (
      (seat-data (unwrap! (map-get? seat-assignments { table: table, seat: seat }) ERR-GUEST-NOT-FOUND))
      (table-data (unwrap! (map-get? table-config { table-number: table }) ERR-EVENT-NOT-FOUND))
      (current-occupied (get occupied-seats table-data))
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)

      ;; Remove seat assignment
      (map-delete seat-assignments { table: table, seat: seat })

      ;; Update table occupancy
      (map-set table-config
        { table-number: table }
        (merge table-data { occupied-seats: (- current-occupied u1) })
      )

      ;; Update global seat counter
      (var-set total-assigned-seats (- (var-get total-assigned-seats) u1))

      ;; Remove seating from guest record if not plus-one
      (if (not (get is-plus-one seat-data))
        (remove-seating (get guest-id seat-data))
        (ok true)
      )
    )
  )
)

;; ================================================================================================
;; SEATING CHART READ-ONLY FUNCTIONS
;; ================================================================================================

(define-read-only (get-table-info (table-number uint))
  (map-get? table-config { table-number: table-number })
)

(define-read-only (get-seat-assignment (table uint) (seat uint))
  (map-get? seat-assignments { table: table, seat: seat })
)

(define-read-only (get-seating-summary)
  {
    total-tables: (var-get total-tables),
    total-capacity: (var-get total-table-capacity),
    total-assigned: (var-get total-assigned-seats),
    available-seats: (- (var-get total-table-capacity) (var-get total-assigned-seats)),
    utilization-rate: (if (> (var-get total-table-capacity) u0)
      (/ (* (var-get total-assigned-seats) u100) (var-get total-table-capacity))
      u0
    )
  }
)

(define-read-only (check-table-availability (table-number uint))
  (match (map-get? table-config { table-number: table-number })
    table-data
      {
        table-number: table-number,
        available-seats: (- (get capacity table-data) (get occupied-seats table-data)),
        is-full: (>= (get occupied-seats table-data) (get capacity table-data))
      }
    { table-number: table-number, available-seats: u0, is-full: true }
  )
)

(define-read-only (validate-capacity-requirements)
  (let
    (
      (total-attending (+ (var-get accepted-rsvps) (var-get total-plus-ones)))
      (available-capacity (var-get total-table-capacity))
    )
    {
      total-attending: total-attending,
      available-capacity: available-capacity,
      capacity-sufficient: (<= total-attending available-capacity),
      remaining-capacity: (if (> available-capacity total-attending)
        (- available-capacity total-attending)
        u0
      )
    }
  )
)

;; ================================================================================================
;; BATCH OPERATIONS
;; ================================================================================================

(define-public (batch-assign-seats (assignments (list 20 { guest-id: uint, table: uint, seat: uint, name: (string-ascii 50), is-plus-one: bool })))
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (ok (map process-seat-assignment assignments))
  )
)

(define-private (process-seat-assignment (assignment { guest-id: uint, table: uint, seat: uint, name: (string-ascii 50), is-plus-one: bool }))
  (assign-seat-detailed
    (get guest-id assignment)
    (get table assignment)
    (get seat assignment)
    (get name assignment)
    (get is-plus-one assignment)
  )
)

;; ================================================================================================
;; UTILITY FUNCTIONS
;; ================================================================================================

(define-read-only (get-comprehensive-report)
  {
    event-info: (get-event-info),
    rsvp-stats: (get-rsvp-statistics),
    seating-summary: (get-seating-summary),
    capacity-validation: (validate-capacity-requirements)
  }
)

(define-read-only (search-guest-by-partial-name (partial-name (string-ascii 50)))
  ;; Note: This is a simplified search - in practice you'd need to iterate through guests
  ;; For now, returns none - could be enhanced with external indexing
  none
)

;; ================================================================================================
;; EMERGENCY FUNCTIONS
;; ================================================================================================

(define-public (emergency-reset-all)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set total-guests u0)
    (var-set accepted-rsvps u0)
    (var-set declined-rsvps u0)
    (var-set pending-rsvps u0)
    (var-set total-plus-ones u0)
    (var-set next-guest-id u1)
    (var-set total-tables u0)
    (var-set total-table-capacity u0)
    (var-set total-assigned-seats u0)
    (ok true)
  )
)

(define-public (emergency-reset-seating-only)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set total-tables u0)
    (var-set total-table-capacity u0)
    (var-set total-assigned-seats u0)
    (ok true)
  )
)

;; ================================================================================================
;; END OF CONTRACTS
;; ================================================================================================
