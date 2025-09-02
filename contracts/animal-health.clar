;; title: animal-health
;; version: 1.0.0
;; summary: Livestock health management system for tracking animal records, vaccinations, and health events
;; description: A comprehensive system for managing animal health data including vaccination records, health events, and status tracking

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ANIMAL-NOT-FOUND (err u101))
(define-constant ERR-INVALID-DATA (err u102))
(define-constant ERR-VACCINATION-EXISTS (err u103))
(define-constant ERR-HEALTH-EVENT-EXISTS (err u104))

;; data vars
(define-data-var next-animal-id uint u1)
(define-data-var next-vaccination-id uint u1)
(define-data-var next-health-event-id uint u1)

;; data maps
(define-map animals 
  uint 
  {
    owner: principal,
    species: (string-ascii 20),
    breed: (string-ascii 30),
    birth-date: uint,
    gender: (string-ascii 10),
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map vaccinations 
  uint 
  {
    animal-id: uint,
    vaccine-type: (string-ascii 50),
    date-administered: uint,
    veterinarian: principal,
    batch-number: (string-ascii 20),
    next-due-date: (optional uint),
    created-at: uint
  }
)

(define-map health-events 
  uint 
  {
    animal-id: uint,
    event-type: (string-ascii 30),
    description: (string-ascii 200),
    severity: (string-ascii 10),
    date-recorded: uint,
    veterinarian: principal,
    treatment: (optional (string-ascii 200)),
    created-at: uint
  }
)

(define-map animal-vaccinations uint (list 50 uint))
(define-map animal-health-events uint (list 50 uint))

;; public functions
(define-public (register-animal (species (string-ascii 20)) (breed (string-ascii 30)) (birth-date uint) (gender (string-ascii 10)))
  (let ((animal-id (var-get next-animal-id)))
    (begin
      (asserts! (> (len species) u0) ERR-INVALID-DATA)
      (asserts! (> (len breed) u0) ERR-INVALID-DATA)
      (asserts! (> birth-date u0) ERR-INVALID-DATA)
      (map-set animals animal-id {
        owner: tx-sender,
        species: species,
        breed: breed,
        birth-date: birth-date,
        gender: gender,
        status: "healthy",
        created-at: stacks-block-height
      })
      (map-set animal-vaccinations animal-id (list))
      (map-set animal-health-events animal-id (list))
      (var-set next-animal-id (+ animal-id u1))
      (ok animal-id)
    )
  )
)

(define-public (add-vaccination (animal-id uint) (vaccine-type (string-ascii 50)) (date-administered uint) (batch-number (string-ascii 20)) (next-due-date (optional uint)))
  (let (
    (vaccination-id (var-get next-vaccination-id))
    (animal (unwrap! (map-get? animals animal-id) ERR-ANIMAL-NOT-FOUND))
    (current-vaccinations (default-to (list) (map-get? animal-vaccinations animal-id)))
  )
    (begin
      (asserts! (is-eq tx-sender (get owner animal)) ERR-UNAUTHORIZED)
      (asserts! (> (len vaccine-type) u0) ERR-INVALID-DATA)
      (asserts! (> date-administered u0) ERR-INVALID-DATA)
      (map-set vaccinations vaccination-id {
        animal-id: animal-id,
        vaccine-type: vaccine-type,
        date-administered: date-administered,
        veterinarian: tx-sender,
        batch-number: batch-number,
        next-due-date: next-due-date,
        created-at: stacks-block-height
      })
      (map-set animal-vaccinations animal-id (unwrap! (as-max-len? (append current-vaccinations vaccination-id) u50) ERR-INVALID-DATA))
      (var-set next-vaccination-id (+ vaccination-id u1))
      (ok vaccination-id)
    )
  )
)

(define-public (record-health-event (animal-id uint) (event-type (string-ascii 30)) (description (string-ascii 200)) (severity (string-ascii 10)) (date-recorded uint) (treatment (optional (string-ascii 200))))
  (let (
    (health-event-id (var-get next-health-event-id))
    (animal (unwrap! (map-get? animals animal-id) ERR-ANIMAL-NOT-FOUND))
    (current-events (default-to (list) (map-get? animal-health-events animal-id)))
  )
    (begin
      (asserts! (is-eq tx-sender (get owner animal)) ERR-UNAUTHORIZED)
      (asserts! (> (len event-type) u0) ERR-INVALID-DATA)
      (asserts! (> (len description) u0) ERR-INVALID-DATA)
      (asserts! (> date-recorded u0) ERR-INVALID-DATA)
      (map-set health-events health-event-id {
        animal-id: animal-id,
        event-type: event-type,
        description: description,
        severity: severity,
        date-recorded: date-recorded,
        veterinarian: tx-sender,
        treatment: treatment,
        created-at: stacks-block-height
      })
      (map-set animal-health-events animal-id (unwrap! (as-max-len? (append current-events health-event-id) u50) ERR-INVALID-DATA))
      (var-set next-health-event-id (+ health-event-id u1))
      (ok health-event-id)
    )
  )
)

(define-public (update-animal-status (animal-id uint) (new-status (string-ascii 20)))
  (let ((animal (unwrap! (map-get? animals animal-id) ERR-ANIMAL-NOT-FOUND)))
    (begin
      (asserts! (is-eq tx-sender (get owner animal)) ERR-UNAUTHORIZED)
      (asserts! (> (len new-status) u0) ERR-INVALID-DATA)
      (map-set animals animal-id (merge animal { status: new-status }))
      (ok true)
    )
  )
)

;; read only functions
(define-read-only (get-animal (animal-id uint))
  (map-get? animals animal-id)
)

(define-read-only (get-vaccination (vaccination-id uint))
  (map-get? vaccinations vaccination-id)
)

(define-read-only (get-health-event (health-event-id uint))
  (map-get? health-events health-event-id)
)

(define-read-only (get-animal-vaccinations (animal-id uint))
  (map-get? animal-vaccinations animal-id)
)

(define-read-only (get-animal-health-events (animal-id uint))
  (map-get? animal-health-events animal-id)
)

(define-read-only (get-next-animal-id)
  (var-get next-animal-id)
)

(define-read-only (is-animal-owner (animal-id uint) (address principal))
  (match (map-get? animals animal-id)
    animal (is-eq address (get owner animal))
    false
  )
)

