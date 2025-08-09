;; =============================================================================
;; SIMPLE DATE NIGHT BABYSITTER CONTRACT
;; =============================================================================
;; A trusted childcare booking system for parents' evenings out
;; Features: sitter availability, background verification, activity reporting

;; =============================================================================
;; CONSTANTS & ERRORS
;; =============================================================================

;; Contract owner
(define-constant contract-owner tx-sender)

;; Error codes
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-booking-conflict (err u104))
(define-constant err-insufficient-payment (err u105))
(define-constant err-invalid-time (err u106))
(define-constant err-already-verified (err u107))
(define-constant err-not-verified (err u108))

;; Verification statuses
(define-constant verification-pending u0)
(define-constant verification-approved u1)
(define-constant verification-rejected u2)

;; Booking statuses
(define-constant booking-pending u0)
(define-constant booking-confirmed u1)
(define-constant booking-completed u2)
(define-constant booking-cancelled u3)

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; Sitter profile information
(define-map sitters
  { sitter: principal }
  {
    name: (string-ascii 50),
    hourly-rate: uint,
    verification-status: uint,
    verified-at: (optional uint),
    rating: uint,
    total-bookings: uint,
    created-at: uint
  }
)

;; Sitter availability slots
(define-map availability
  { sitter: principal, date: uint, start-hour: uint }
  {
    end-hour: uint,
    is-available: bool,
    created-at: uint
  }
)

;; Booking information
(define-map bookings
  { booking-id: uint }
  {
    parent: principal,
    sitter: principal,
    date: uint,
    start-hour: uint,
    end-hour: uint,
    total-cost: uint,
    status: uint,
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Activity reports for completed bookings
(define-map activity-reports
  { booking-id: uint }
  {
    activities: (string-ascii 500),
    notes: (string-ascii 300),
    emergency-contacts-used: bool,
    reported-at: uint
  }
)

;; Background check records
(define-map background-checks
  { sitter: principal }
  {
    check-type: (string-ascii 30),
    verified-by: principal,
    verification-date: uint,
    expires-at: uint,
    notes: (string-ascii 200)
  }
)

;; =============================================================================
;; DATA VARS
;; =============================================================================

(define-data-var next-booking-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; =============================================================================
;; SITTER MANAGEMENT
;; =============================================================================

;; Register as a sitter
(define-public (register-sitter (name (string-ascii 50)) (hourly-rate uint))
  (let ((sitter tx-sender))
    (asserts! (is-none (map-get? sitters { sitter: sitter })) err-already-exists)
    (asserts! (> hourly-rate u0) err-invalid-time)
    (ok (map-set sitters
      { sitter: sitter }
      {
        name: name,
        hourly-rate: hourly-rate,
        verification-status: verification-pending,
        verified-at: none,
        rating: u0,
        total-bookings: u0,
        created-at: stacks-block-height
      }
    ))
  )
)

;; Update sitter profile
(define-public (update-sitter-profile (name (string-ascii 50)) (hourly-rate uint))
  (let ((sitter tx-sender))
    (match (map-get? sitters { sitter: sitter })
      sitter-data (ok (map-set sitters
        { sitter: sitter }
        (merge sitter-data { name: name, hourly-rate: hourly-rate })
      ))
      err-not-found
    )
  )
)

;; Verify sitter (admin only)
(define-public (verify-sitter (sitter principal) (approved bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (match (map-get? sitters { sitter: sitter })
      sitter-data
      (let ((new-status (if approved verification-approved verification-rejected)))
        (ok (map-set sitters
          { sitter: sitter }
          (merge sitter-data {
            verification-status: new-status,
            verified-at: (some stacks-block-height)
          })
        ))
      )
      err-not-found
    )
  )
)

;; =============================================================================
;; AVAILABILITY MANAGEMENT
;; =============================================================================

;; Set availability for a specific date and time
(define-public (set-availability (date uint) (start-hour uint) (end-hour uint))
  (let ((sitter tx-sender))
    (asserts! (> end-hour start-hour) err-invalid-time)
    (asserts! (< start-hour u24) err-invalid-time)
    (asserts! (<= end-hour u24) err-invalid-time)
    (asserts! (is-some (map-get? sitters { sitter: sitter })) err-not-found)
    (ok (map-set availability
      { sitter: sitter, date: date, start-hour: start-hour }
      {
        end-hour: end-hour,
        is-available: true,
        created-at: stacks-block-height
      }
    ))
  )
)

;; Remove availability
(define-public (remove-availability (date uint) (start-hour uint))
  (let ((sitter tx-sender))
    (ok (map-delete availability { sitter: sitter, date: date, start-hour: start-hour }))
  )
)

;; =============================================================================
;; BOOKING SYSTEM
;; =============================================================================

;; Create a booking
(define-public (create-booking (sitter principal) (date uint) (start-hour uint) (end-hour uint))
  (let (
    (booking-id (var-get next-booking-id))
    (parent tx-sender)
  )
    ;; Validate sitter is verified
    (match (map-get? sitters { sitter: sitter })
      sitter-data (asserts! (is-eq (get verification-status sitter-data) verification-approved) err-not-verified)
      (asserts! false err-not-found)
    )

    ;; Check availability
    (match (map-get? availability { sitter: sitter, date: date, start-hour: start-hour })
      avail-data (asserts!
        (and
          (get is-available avail-data)
          (>= (get end-hour avail-data) end-hour)
        )
        err-booking-conflict
      )
      (asserts! false err-not-found)
    )

    ;; Calculate total cost
    (let (
      (hours (- end-hour start-hour))
      (hourly-rate (get hourly-rate (unwrap-panic (map-get? sitters { sitter: sitter }))))
      (base-cost (* hours hourly-rate))
      (platform-fee (/ (* base-cost (var-get platform-fee-percentage)) u100))
      (total-cost (+ base-cost platform-fee))
    )
      ;; Create booking
      (map-set bookings
        { booking-id: booking-id }
        {
          parent: parent,
          sitter: sitter,
          date: date,
          start-hour: start-hour,
          end-hour: end-hour,
          total-cost: total-cost,
          status: booking-pending,
          created-at: stacks-block-height,
          completed-at: none
        }
      )

      ;; Update availability
      (map-set availability
        { sitter: sitter, date: date, start-hour: start-hour }
        (merge (unwrap-panic (map-get? availability { sitter: sitter, date: date, start-hour: start-hour }))
               { is-available: false })
      )

      ;; Increment booking ID
      (var-set next-booking-id (+ booking-id u1))
      (ok booking-id)
    )
  )
)

;; Confirm booking (sitter accepts)
(define-public (confirm-booking (booking-id uint))
  (match (map-get? bookings { booking-id: booking-id })
    booking-data
    (begin
      (asserts! (is-eq tx-sender (get sitter booking-data)) err-unauthorized)
      (asserts! (is-eq (get status booking-data) booking-pending) err-invalid-status)
      (ok (map-set bookings
        { booking-id: booking-id }
        (merge booking-data { status: booking-confirmed })
      ))
    )
    err-not-found
  )
)

;; Cancel booking
(define-public (cancel-booking (booking-id uint))
  (match (map-get? bookings { booking-id: booking-id })
    booking-data
    (let (
      (is-parent (is-eq tx-sender (get parent booking-data)))
      (is-sitter (is-eq tx-sender (get sitter booking-data)))
    )
      (asserts! (or is-parent is-sitter) err-unauthorized)
      (asserts! (not (is-eq (get status booking-data) booking-completed)) err-invalid-status)

      ;; Restore availability if cancelled
      (map-set availability
        {
          sitter: (get sitter booking-data),
          date: (get date booking-data),
          start-hour: (get start-hour booking-data)
        }
        {
          end-hour: (get end-hour booking-data),
          is-available: true,
          created-at: stacks-block-height
        }
      )

      (ok (map-set bookings
        { booking-id: booking-id }
        (merge booking-data { status: booking-cancelled })
      ))
    )
    err-not-found
  )
)

;; Complete booking (sitter marks as done)
(define-public (complete-booking (booking-id uint))
  (match (map-get? bookings { booking-id: booking-id })
    booking-data
    (begin
      (asserts! (is-eq tx-sender (get sitter booking-data)) err-unauthorized)
      (asserts! (is-eq (get status booking-data) booking-confirmed) err-invalid-status)

      ;; Update sitter stats
      (let ((sitter (get sitter booking-data)))
        (match (map-get? sitters { sitter: sitter })
          sitter-data (map-set sitters
            { sitter: sitter }
            (merge sitter-data { total-bookings: (+ (get total-bookings sitter-data) u1) })
          )
          false ;; This shouldn't happen
        )
      )

      (ok (map-set bookings
        { booking-id: booking-id }
        (merge booking-data {
          status: booking-completed,
          completed-at: (some stacks-block-height)
        })
      ))
    )
    err-not-found
  )
)

;; =============================================================================
;; ACTIVITY REPORTING
;; =============================================================================

;; Submit activity report (sitter only)
(define-public (submit-activity-report
  (booking-id uint)
  (activities (string-ascii 500))
  (notes (string-ascii 300))
  (emergency-contacts-used bool)
)
  (match (map-get? bookings { booking-id: booking-id })
    booking-data
    (begin
      (asserts! (is-eq tx-sender (get sitter booking-data)) err-unauthorized)
      (asserts! (is-eq (get status booking-data) booking-completed) err-invalid-status)
      (ok (map-set activity-reports
        { booking-id: booking-id }
        {
          activities: activities,
          notes: notes,
          emergency-contacts-used: emergency-contacts-used,
          reported-at: stacks-block-height
        }
      ))
    )
    err-not-found
  )
)

;; =============================================================================
;; BACKGROUND VERIFICATION
;; =============================================================================

;; Add background check record (admin only)
(define-public (add-background-check
  (sitter principal)
  (check-type (string-ascii 30))
  (expires-at uint)
  (notes (string-ascii 200))
)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (ok (map-set background-checks
      { sitter: sitter }
      {
        check-type: check-type,
        verified-by: tx-sender,
        verification-date: stacks-block-height,
        expires-at: expires-at,
        notes: notes
      }
    ))
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get sitter profile
(define-read-only (get-sitter (sitter principal))
  (map-get? sitters { sitter: sitter })
)

;; Get sitter availability
(define-read-only (get-availability (sitter principal) (date uint) (start-hour uint))
  (map-get? availability { sitter: sitter, date: date, start-hour: start-hour })
)

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

;; Get activity report
(define-read-only (get-activity-report (booking-id uint))
  (map-get? activity-reports { booking-id: booking-id })
)

;; Get background check
(define-read-only (get-background-check (sitter principal))
  (map-get? background-checks { sitter: sitter })
)

;; Check if sitter is available for a time slot
(define-read-only (is-sitter-available (sitter principal) (date uint) (start-hour uint) (end-hour uint))
  (match (map-get? availability { sitter: sitter, date: date, start-hour: start-hour })
    avail-data (and
      (get is-available avail-data)
      (>= (get end-hour avail-data) end-hour)
    )
    false
  )
)

;; Get platform fee percentage
(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

;; Get next booking ID
(define-read-only (get-next-booking-id)
  (var-get next-booking-id)
)

;; =============================================================================
;; ADMIN FUNCTIONS
;; =============================================================================

;; Update platform fee (admin only)
(define-public (set-platform-fee-percentage (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (asserts! (<= new-fee u20) err-invalid-time) ;; Max 20% fee
    (ok (var-set platform-fee-percentage new-fee))
  )
)
