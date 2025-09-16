;; After-school Program Management Smart Contract
;; Manages enrollment, activities, transportation, and parent communication

;; Define constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-AUTHORIZED (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-CAPACITY-FULL (err u105))

;; Data variables
(define-data-var next-student-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-session-id uint u1)

;; Define data maps
;; Program staff
(define-map program-staff
  { staff: principal }
  {
    name: (string-ascii 50),
    role: (string-ascii 30),
    certifications: (string-ascii 200),
    contact-info: (string-ascii 100),
    active: bool
  }
)

;; Student enrollments
(define-map student-enrollments
  { student-id: uint }
  {
    student-name: (string-ascii 50),
    grade-level: uint,
    parent-contact: (string-ascii 100),
    emergency-contact: (string-ascii 100),
    medical-info: (string-ascii 200),
    pickup-authorized: (list 5 (string-ascii 50)),
    enrollment-date: uint,
    status: (string-ascii 20)
  }
)

;; Activity definitions
(define-map activities
  { activity-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 300),
    category: (string-ascii 50),
    max-participants: uint,
    age-range: (string-ascii 20),
    staff-required: uint,
    materials-needed: (string-ascii 200),
    active: bool
  }
)

;; Activity sessions
(define-map activity-sessions
  { session-id: uint }
  {
    activity-id: uint,
    scheduled-date: uint,
    start-time: uint,
    duration-minutes: uint,
    assigned-staff: (list 3 principal),
    enrolled-students: uint,
    max-capacity: uint,
    location: (string-ascii 50),
    status: (string-ascii 20)
  }
)

;; Student activity participation
(define-map student-participation
  { student-id: uint, session-id: uint }
  {
    registration-date: uint,
    attendance-status: (string-ascii 20),
    pickup-person: (optional (string-ascii 50)),
    pickup-time: (optional uint),
    notes: (optional (string-ascii 200))
  }
)

;; Transportation requests
(define-map transportation
  { student-id: uint, date: uint }
  {
    pickup-location: (string-ascii 100),
    dropoff-location: (string-ascii 100),
    pickup-time: uint,
    dropoff-time: uint,
    driver-assigned: (optional principal),
    status: (string-ascii 20)
  }
)

;; Parent communications
(define-map communications
  { student-id: uint, message-id: uint }
  {
    sender: principal,
    subject: (string-ascii 100),
    message: (string-ascii 500),
    timestamp: uint,
    urgent: bool,
    read-status: bool
  }
)

;; Program administrators
(define-map administrators
  { admin: principal }
  {
    program-name: (string-ascii 100),
    contact-info: (string-ascii 100),
    authorized: bool
  }
)

;; Public functions

;; Register staff member (administrators only)
(define-public (register-staff
    (staff principal)
    (name (string-ascii 50))
    (role (string-ascii 30))
    (certifications (string-ascii 200))
    (contact-info (string-ascii 100)))
  (let
    (
      (admin-data (map-get? administrators { admin: tx-sender }))
    )
    (asserts! (is-some admin-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! admin-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set program-staff
      { staff: staff }
      {
        name: name,
        role: role,
        certifications: certifications,
        contact-info: contact-info,
        active: true
      }
    )
    (ok true)
  )
)

;; Enroll student (parents or administrators)
(define-public (enroll-student
    (student-name (string-ascii 50))
    (grade-level uint)
    (parent-contact (string-ascii 100))
    (emergency-contact (string-ascii 100))
    (medical-info (string-ascii 200))
    (pickup-authorized (list 5 (string-ascii 50))))
  (let
    (
      (student-id (var-get next-student-id))
    )
    (map-set student-enrollments
      { student-id: student-id }
      {
        student-name: student-name,
        grade-level: grade-level,
        parent-contact: parent-contact,
        emergency-contact: emergency-contact,
        medical-info: medical-info,
        pickup-authorized: pickup-authorized,
        enrollment-date: burn-block-height,
        status: "enrolled"
      }
    )
    
    (var-set next-student-id (+ student-id u1))
    (ok student-id)
  )
)

;; Create activity (staff only)
(define-public (create-activity
    (name (string-ascii 100))
    (description (string-ascii 300))
    (category (string-ascii 50))
    (max-participants uint)
    (age-range (string-ascii 20))
    (staff-required uint)
    (materials-needed (string-ascii 200)))
  (let
    (
      (activity-id (var-get next-activity-id))
      (staff-data (map-get? program-staff { staff: tx-sender }))
    )
    (asserts! (is-some staff-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active (unwrap! staff-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set activities
      { activity-id: activity-id }
      {
        name: name,
        description: description,
        category: category,
        max-participants: max-participants,
        age-range: age-range,
        staff-required: staff-required,
        materials-needed: materials-needed,
        active: true
      }
    )
    
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)
  )
)

;; Schedule activity session (staff only)
(define-public (schedule-session
    (activity-id uint)
    (scheduled-date uint)
    (start-time uint)
    (duration-minutes uint)
    (assigned-staff (list 3 principal))
    (location (string-ascii 50)))
  (let
    (
      (session-id (var-get next-session-id))
      (activity (unwrap! (map-get? activities { activity-id: activity-id }) ERR-NOT-FOUND))
      (staff-data (map-get? program-staff { staff: tx-sender }))
    )
    (asserts! (is-some staff-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active (unwrap! staff-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    (asserts! (get active activity) ERR-INVALID-STATUS)
    
    (map-set activity-sessions
      { session-id: session-id }
      {
        activity-id: activity-id,
        scheduled-date: scheduled-date,
        start-time: start-time,
        duration-minutes: duration-minutes,
        assigned-staff: assigned-staff,
        enrolled-students: u0,
        max-capacity: (get max-participants activity),
        location: location,
        status: "scheduled"
      }
    )
    
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

;; Register student for activity session (parents or staff)
(define-public (register-for-session (student-id uint) (session-id uint))
  (let
    (
      (session (unwrap! (map-get? activity-sessions { session-id: session-id }) ERR-NOT-FOUND))
      (student (unwrap! (map-get? student-enrollments { student-id: student-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get status student) "enrolled") ERR-INVALID-STATUS)
    (asserts! (is-eq (get status session) "scheduled") ERR-INVALID-STATUS)
    (asserts! (< (get enrolled-students session) (get max-capacity session)) ERR-CAPACITY-FULL)
    (asserts! (is-none (map-get? student-participation { student-id: student-id, session-id: session-id })) ERR-ALREADY-EXISTS)
    
    ;; Create participation record
    (map-set student-participation
      { student-id: student-id, session-id: session-id }
      {
        registration-date: burn-block-height,
        attendance-status: "registered",
        pickup-person: none,
        pickup-time: none,
        notes: none
      }
    )
    
    ;; Update session enrollment count
    (map-set activity-sessions
      { session-id: session-id }
      (merge session { enrolled-students: (+ (get enrolled-students session) u1) })
    )
    
    (ok true)
  )
)

;; Record attendance (staff only)
(define-public (record-attendance
    (student-id uint)
    (session-id uint)
    (attendance-status (string-ascii 20))
    (notes (optional (string-ascii 200))))
  (let
    (
      (participation (unwrap! (map-get? student-participation { student-id: student-id, session-id: session-id }) ERR-NOT-FOUND))
      (staff-data (map-get? program-staff { staff: tx-sender }))
    )
    (asserts! (is-some staff-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active (unwrap! staff-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set student-participation
      { student-id: student-id, session-id: session-id }
      (merge participation {
        attendance-status: attendance-status,
        notes: notes
      })
    )
    (ok true)
  )
)

;; Record pickup (staff only)
(define-public (record-pickup
    (student-id uint)
    (session-id uint)
    (pickup-person (string-ascii 50)))
  (let
    (
      (participation (unwrap! (map-get? student-participation { student-id: student-id, session-id: session-id }) ERR-NOT-FOUND))
      (staff-data (map-get? program-staff { staff: tx-sender }))
    )
    (asserts! (is-some staff-data) ERR-NOT-AUTHORIZED)
    (asserts! (get active (unwrap! staff-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set student-participation
      { student-id: student-id, session-id: session-id }
      (merge participation {
        pickup-person: (some pickup-person),
        pickup-time: (some burn-block-height)
      })
    )
    (ok true)
  )
)

;; Request transportation (parents or staff)
(define-public (request-transportation
    (student-id uint)
    (date uint)
    (pickup-location (string-ascii 100))
    (dropoff-location (string-ascii 100))
    (pickup-time uint)
    (dropoff-time uint))
  (let
    (
      (student (unwrap! (map-get? student-enrollments { student-id: student-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get status student) "enrolled") ERR-INVALID-STATUS)
    
    (map-set transportation
      { student-id: student-id, date: date }
      {
        pickup-location: pickup-location,
        dropoff-location: dropoff-location,
        pickup-time: pickup-time,
        dropoff-time: dropoff-time,
        driver-assigned: none,
        status: "requested"
      }
    )
    (ok true)
  )
)

;; Authorize administrator (contract owner only)
(define-public (authorize-admin
    (admin principal)
    (program-name (string-ascii 100))
    (contact-info (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set administrators
      { admin: admin }
      {
        program-name: program-name,
        contact-info: contact-info,
        authorized: true
      }
    )
    (ok true)
  )
)

;; Read-only functions

;; Get student enrollment
(define-read-only (get-student (student-id uint))
  (map-get? student-enrollments { student-id: student-id })
)

;; Get activity details
(define-read-only (get-activity (activity-id uint))
  (map-get? activities { activity-id: activity-id })
)

;; Get session details
(define-read-only (get-session (session-id uint))
  (map-get? activity-sessions { session-id: session-id })
)

;; Get student participation
(define-read-only (get-participation (student-id uint) (session-id uint))
  (map-get? student-participation { student-id: student-id, session-id: session-id })
)

;; Get transportation request
(define-read-only (get-transportation (student-id uint) (date uint))
  (map-get? transportation { student-id: student-id, date: date })
)

;; Get staff member
(define-read-only (get-staff (staff principal))
  (map-get? program-staff { staff: staff })
)

;; Get next IDs
(define-read-only (get-next-student-id)
  (var-get next-student-id)
)

(define-read-only (get-next-activity-id)
  (var-get next-activity-id)
)

(define-read-only (get-next-session-id)
  (var-get next-session-id)
)


;; title: program-manager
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

