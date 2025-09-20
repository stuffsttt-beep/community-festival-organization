;; Community Festival Organization Platform
;; Coordinates vendors, permits, volunteers, and attendee engagement for festivals

;; Define constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-capacity-full (err u105))
(define-constant err-festival-not-active (err u106))

;; Define data variables
(define-data-var next-festival-id uint u1)
(define-data-var next-vendor-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-permit-id uint u1)

;; Define data structures
(define-map festivals
  { festival-id: uint }
  {
    organizer: principal,
    name: (string-ascii 100),
    location: (string-ascii 200),
    start-date: uint,
    end-date: uint,
    capacity: uint,
    attendee-count: uint,
    status: (string-ascii 20),
    vendor-fee: uint,
    active: bool
  }
)

(define-map vendors
  { vendor-id: uint }
  {
    festival-id: uint,
    owner: principal,
    business-name: (string-ascii 100),
    category: (string-ascii 50),
    booth-size: (string-ascii 20),
    fee-paid: bool,
    approved: bool
  }
)

(define-map volunteers
  { volunteer-id: uint }
  {
    festival-id: uint,
    volunteer: principal,
    name: (string-ascii 100),
    role: (string-ascii 50),
    hours-committed: uint,
    approved: bool,
    checked-in: bool
  }
)

(define-map permits
  { permit-id: uint }
  {
    festival-id: uint,
    permit-type: (string-ascii 50),
    authority: (string-ascii 100),
    status: (string-ascii 20),
    expiry-date: uint,
    fee: uint
  }
)

(define-map attendee-registrations
  { festival-id: uint, attendee: principal }
  {
    registered-at: uint,
    ticket-type: (string-ascii 30),
    checked-in: bool
  }
)

;; Create new festival
(define-public (create-festival (name (string-ascii 100)) (location (string-ascii 200)) (start-date uint) (end-date uint) (capacity uint) (vendor-fee uint))
  (let ((festival-id (var-get next-festival-id)))
    (map-set festivals
      { festival-id: festival-id }
      {
        organizer: tx-sender,
        name: name,
        location: location,
        start-date: start-date,
        end-date: end-date,
        capacity: capacity,
        attendee-count: u0,
        status: "planning",
        vendor-fee: vendor-fee,
        active: true
      }
    )
    (var-set next-festival-id (+ festival-id u1))
    (ok festival-id)
  )
)

;; Register as vendor
(define-public (register-vendor (festival-id uint) (business-name (string-ascii 100)) (category (string-ascii 50)) (booth-size (string-ascii 20)))
  (let ((vendor-id (var-get next-vendor-id))
        (festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found)))
    (asserts! (get active festival) err-festival-not-active)
    (map-set vendors
      { vendor-id: vendor-id }
      {
        festival-id: festival-id,
        owner: tx-sender,
        business-name: business-name,
        category: category,
        booth-size: booth-size,
        fee-paid: false,
        approved: false
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

;; Approve vendor application
(define-public (approve-vendor (vendor-id uint))
  (let ((vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) err-not-found))
        (festival (unwrap! (map-get? festivals { festival-id: (get festival-id vendor) }) err-not-found)))
    (asserts! (is-eq (get organizer festival) tx-sender) err-unauthorized)
    (map-set vendors
      { vendor-id: vendor-id }
      (merge vendor { approved: true })
    )
    (ok true)
  )
)

;; Register as volunteer
(define-public (register-volunteer (festival-id uint) (name (string-ascii 100)) (role (string-ascii 50)) (hours-committed uint))
  (let ((volunteer-id (var-get next-volunteer-id))
        (festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found)))
    (asserts! (get active festival) err-festival-not-active)
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        festival-id: festival-id,
        volunteer: tx-sender,
        name: name,
        role: role,
        hours-committed: hours-committed,
        approved: false,
        checked-in: false
      }
    )
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

;; Approve volunteer
(define-public (approve-volunteer (volunteer-id uint))
  (let ((volunteer (unwrap! (map-get? volunteers { volunteer-id: volunteer-id }) err-not-found))
        (festival (unwrap! (map-get? festivals { festival-id: (get festival-id volunteer) }) err-not-found)))
    (asserts! (is-eq (get organizer festival) tx-sender) err-unauthorized)
    (map-set volunteers
      { volunteer-id: volunteer-id }
      (merge volunteer { approved: true })
    )
    (ok true)
  )
)

;; Create permit requirement
(define-public (create-permit (festival-id uint) (permit-type (string-ascii 50)) (authority (string-ascii 100)) (expiry-date uint) (fee uint))
  (let ((permit-id (var-get next-permit-id))
        (festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found)))
    (asserts! (is-eq (get organizer festival) tx-sender) err-unauthorized)
    (map-set permits
      { permit-id: permit-id }
      {
        festival-id: festival-id,
        permit-type: permit-type,
        authority: authority,
        status: "pending",
        expiry-date: expiry-date,
        fee: fee
      }
    )
    (var-set next-permit-id (+ permit-id u1))
    (ok permit-id)
  )
)

;; Register attendee
(define-public (register-attendee (festival-id uint) (ticket-type (string-ascii 30)))
  (let ((festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found)))
    (asserts! (get active festival) err-festival-not-active)
    (asserts! (< (get attendee-count festival) (get capacity festival)) err-capacity-full)
    (map-set attendee-registrations
      { festival-id: festival-id, attendee: tx-sender }
      {
        registered-at: stacks-block-height,
        ticket-type: ticket-type,
        checked-in: false
      }
    )
    (map-set festivals
      { festival-id: festival-id }
      (merge festival { attendee-count: (+ (get attendee-count festival) u1) })
    )
    (ok true)
  )
)

;; Check-in attendee
(define-public (checkin-attendee (festival-id uint) (attendee principal))
  (let ((festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found))
        (registration (unwrap! (map-get? attendee-registrations { festival-id: festival-id, attendee: attendee }) err-not-found)))
    (asserts! (is-eq (get organizer festival) tx-sender) err-unauthorized)
    (map-set attendee-registrations
      { festival-id: festival-id, attendee: attendee }
      (merge registration { checked-in: true })
    )
    (ok true)
  )
)

;; Update festival status
(define-public (update-festival-status (festival-id uint) (status (string-ascii 20)))
  (let ((festival (unwrap! (map-get? festivals { festival-id: festival-id }) err-not-found)))
    (asserts! (is-eq (get organizer festival) tx-sender) err-unauthorized)
    (map-set festivals
      { festival-id: festival-id }
      (merge festival { status: status })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-festival (festival-id uint))
  (map-get? festivals { festival-id: festival-id })
)

(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits { permit-id: permit-id })
)

(define-read-only (get-attendee-registration (festival-id uint) (attendee principal))
  (map-get? attendee-registrations { festival-id: festival-id, attendee: attendee })
)

(define-read-only (get-total-festivals)
  (- (var-get next-festival-id) u1)
)

(define-read-only (get-total-vendors)
  (- (var-get next-vendor-id) u1)
)

(define-read-only (get-total-volunteers)
  (- (var-get next-volunteer-id) u1)
)


;; title: festival-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

