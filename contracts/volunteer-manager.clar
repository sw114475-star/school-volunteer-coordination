;; School Volunteer Coordination Smart Contract
;; Manages volunteer opportunities, registration, and tracking

;; Define constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-AUTHORIZED (err u103))
(define-constant ERR-INVALID-STATUS (err u104))

;; Data variables
(define-data-var next-opportunity-id uint u1)
(define-data-var next-volunteer-id uint u1)

;; Define data maps
;; Volunteer opportunities
(define-map volunteer-opportunities
  { opportunity-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 100),
    date: uint,
    max-volunteers: uint,
    current-volunteers: uint,
    organizer: principal,
    active: bool
  }
)

;; Volunteer registrations
(define-map volunteer-registrations
  { volunteer-id: uint }
  {
    opportunity-id: uint,
    volunteer: principal,
    registration-date: uint,
    status: (string-ascii 20),
    hours-completed: uint,
    background-checked: bool
  }
)

;; Volunteer profiles
(define-map volunteer-profiles
  { volunteer: principal }
  {
    name: (string-ascii 50),
    email: (string-ascii 100),
    phone: (string-ascii 20),
    total-hours: uint,
    background-check-date: (optional uint)
  }
)

;; School organizers
(define-map school-organizers
  { organizer: principal }
  {
    school-name: (string-ascii 100),
    contact-email: (string-ascii 100),
    authorized: bool
  }
)

;; Public functions

;; Create volunteer opportunity (organizers only)
(define-public (create-opportunity
    (title (string-ascii 100))
    (description (string-ascii 500))
    (location (string-ascii 100))
    (date uint)
    (max-volunteers uint))
  (let
    (
      (opportunity-id (var-get next-opportunity-id))
      (organizer-data (map-get? school-organizers { organizer: tx-sender }))
    )
    (asserts! (is-some organizer-data) ERR-NOT-AUTHORIZED)
    (asserts! (get authorized (unwrap! organizer-data ERR-NOT-AUTHORIZED)) ERR-NOT-AUTHORIZED)
    
    (map-set volunteer-opportunities
      { opportunity-id: opportunity-id }
      {
        title: title,
        description: description,
        location: location,
        date: date,
        max-volunteers: max-volunteers,
        current-volunteers: u0,
        organizer: tx-sender,
        active: true
      }
    )
    
    (var-set next-opportunity-id (+ opportunity-id u1))
    (ok opportunity-id)
  )
)

;; Register volunteer profile
(define-public (register-volunteer
    (name (string-ascii 50))
    (email (string-ascii 100))
    (phone (string-ascii 20)))
  (begin
    (map-set volunteer-profiles
      { volunteer: tx-sender }
      {
        name: name,
        email: email,
        phone: phone,
        total-hours: u0,
        background-check-date: none
      }
    )
    (ok true)
  )
)

;; Sign up for volunteer opportunity
(define-public (signup-opportunity (opportunity-id uint))
  (let
    (
      (opportunity (unwrap! (map-get? volunteer-opportunities { opportunity-id: opportunity-id }) ERR-NOT-FOUND))
      (volunteer-id (var-get next-volunteer-id))
    )
    (asserts! (get active opportunity) ERR-INVALID-STATUS)
    (asserts! (< (get current-volunteers opportunity) (get max-volunteers opportunity)) ERR-INVALID-STATUS)
    (asserts! (is-some (map-get? volunteer-profiles { volunteer: tx-sender })) ERR-NOT-AUTHORIZED)
    
    ;; Create registration
    (map-set volunteer-registrations
      { volunteer-id: volunteer-id }
      {
        opportunity-id: opportunity-id,
        volunteer: tx-sender,
        registration-date: burn-block-height,
        status: "registered",
        hours-completed: u0,
        background-checked: false
      }
    )
    
    ;; Update opportunity volunteer count
    (map-set volunteer-opportunities
      { opportunity-id: opportunity-id }
      (merge opportunity { current-volunteers: (+ (get current-volunteers opportunity) u1) })
    )
    
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

;; Update volunteer hours (organizers only)
(define-public (update-volunteer-hours (volunteer-id uint) (hours uint))
  (let
    (
      (registration (unwrap! (map-get? volunteer-registrations { volunteer-id: volunteer-id }) ERR-NOT-FOUND))
      (opportunity (unwrap! (map-get? volunteer-opportunities { opportunity-id: (get opportunity-id registration) }) ERR-NOT-FOUND))
      (volunteer-profile (unwrap! (map-get? volunteer-profiles { volunteer: (get volunteer registration) }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get organizer opportunity)) ERR-NOT-AUTHORIZED)
    
    ;; Update registration hours
    (map-set volunteer-registrations
      { volunteer-id: volunteer-id }
      (merge registration { hours-completed: hours, status: "completed" })
    )
    
    ;; Update volunteer total hours
    (map-set volunteer-profiles
      { volunteer: (get volunteer registration) }
      (merge volunteer-profile { total-hours: (+ (get total-hours volunteer-profile) hours) })
    )
    
    (ok true)
  )
)

;; Authorize school organizer (contract owner only)
(define-public (authorize-organizer 
    (organizer principal)
    (school-name (string-ascii 100))
    (contact-email (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set school-organizers
      { organizer: organizer }
      {
        school-name: school-name,
        contact-email: contact-email,
        authorized: true
      }
    )
    (ok true)
  )
)

;; Update background check status (organizers only)
(define-public (update-background-check (volunteer-id uint) (checked bool))
  (let
    (
      (registration (unwrap! (map-get? volunteer-registrations { volunteer-id: volunteer-id }) ERR-NOT-FOUND))
      (opportunity (unwrap! (map-get? volunteer-opportunities { opportunity-id: (get opportunity-id registration) }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get organizer opportunity)) ERR-NOT-AUTHORIZED)
    
    (map-set volunteer-registrations
      { volunteer-id: volunteer-id }
      (merge registration { background-checked: checked })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get opportunity details
(define-read-only (get-opportunity (opportunity-id uint))
  (map-get? volunteer-opportunities { opportunity-id: opportunity-id })
)

;; Get volunteer registration details
(define-read-only (get-registration (volunteer-id uint))
  (map-get? volunteer-registrations { volunteer-id: volunteer-id })
)

;; Get volunteer profile
(define-read-only (get-volunteer-profile (volunteer principal))
  (map-get? volunteer-profiles { volunteer: volunteer })
)

;; Get organizer details
(define-read-only (get-organizer (organizer principal))
  (map-get? school-organizers { organizer: organizer })
)

;; Get next opportunity ID
(define-read-only (get-next-opportunity-id)
  (var-get next-opportunity-id)
)

;; Get next volunteer ID
(define-read-only (get-next-volunteer-id)
  (var-get next-volunteer-id)
)


;; title: volunteer-manager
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

