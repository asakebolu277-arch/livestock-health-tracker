;; title: meat-safety
;; version: 1.0.0
;; summary: Meat safety verification system for tracking slaughter records, inspections, and certifications
;; description: A system for ensuring meat safety through comprehensive tracking of processing, inspections, and quality certifications

;; constants
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-RECORD-NOT-FOUND (err u201))
(define-constant ERR-INVALID-DATA (err u202))
(define-constant ERR-INSPECTION-EXISTS (err u203))
(define-constant ERR-ALREADY-CERTIFIED (err u204))
(define-constant ERR-NOT-CERTIFIED (err u205))

;; data vars
(define-data-var next-slaughter-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var next-certification-id uint u1)

;; data maps
(define-map slaughter-records
  uint
  {
    animal-id: uint,
    slaughter-date: uint,
    facility: principal,
    inspector: principal,
    weight: uint,
    grade: (string-ascii 10),
    temperature-at-slaughter: uint,
    ph-level: uint,
    created-at: uint
  }
)

(define-map inspections
  uint
  {
    slaughter-id: uint,
    inspector: principal,
    inspection-date: uint,
    inspection-type: (string-ascii 30),
    result: (string-ascii 20),
    notes: (string-ascii 300),
    bacteria-test: bool,
    chemical-residue-test: bool,
    parasite-test: bool,
    created-at: uint
  }
)

(define-map certifications
  uint
  {
    slaughter-id: uint,
    certifying-authority: principal,
    certification-date: uint,
    certification-type: (string-ascii 50),
    valid-until: uint,
    batch-number: (string-ascii 30),
    quality-grade: (string-ascii 20),
    safety-status: (string-ascii 20),
    created-at: uint
  }
)

(define-map slaughter-inspections uint (list 20 uint))
(define-map slaughter-certifications uint (list 10 uint))

;; authorized facilities and inspectors
(define-map authorized-facilities principal bool)
(define-map authorized-inspectors principal bool)
(define-map authorized-certifiers principal bool)

;; contract owner for authorization management
(define-data-var contract-owner principal tx-sender)

;; public functions
(define-public (record-slaughter (animal-id uint) (slaughter-date uint) (weight uint) (grade (string-ascii 10)) (temperature-at-slaughter uint) (ph-level uint))
  (let ((slaughter-id (var-get next-slaughter-id)))
    (begin
      (asserts! (default-to false (map-get? authorized-facilities tx-sender)) ERR-UNAUTHORIZED)
      (asserts! (> animal-id u0) ERR-INVALID-DATA)
      (asserts! (> slaughter-date u0) ERR-INVALID-DATA)
      (asserts! (> weight u0) ERR-INVALID-DATA)
      (asserts! (> (len grade) u0) ERR-INVALID-DATA)
      (map-set slaughter-records slaughter-id {
        animal-id: animal-id,
        slaughter-date: slaughter-date,
        facility: tx-sender,
        inspector: tx-sender,
        weight: weight,
        grade: grade,
        temperature-at-slaughter: temperature-at-slaughter,
        ph-level: ph-level,
        created-at: stacks-block-height
      })
      (map-set slaughter-inspections slaughter-id (list))
      (map-set slaughter-certifications slaughter-id (list))
      (var-set next-slaughter-id (+ slaughter-id u1))
      (ok slaughter-id)
    )
  )
)

(define-public (add-inspection (slaughter-id uint) (inspection-date uint) (inspection-type (string-ascii 30)) (result (string-ascii 20)) (notes (string-ascii 300)) (bacteria-test bool) (chemical-residue-test bool) (parasite-test bool))
  (let (
    (inspection-id (var-get next-inspection-id))
    (slaughter-record (unwrap! (map-get? slaughter-records slaughter-id) ERR-RECORD-NOT-FOUND))
    (current-inspections (default-to (list) (map-get? slaughter-inspections slaughter-id)))
  )
    (begin
      (asserts! (default-to false (map-get? authorized-inspectors tx-sender)) ERR-UNAUTHORIZED)
      (asserts! (> inspection-date u0) ERR-INVALID-DATA)
      (asserts! (> (len inspection-type) u0) ERR-INVALID-DATA)
      (asserts! (> (len result) u0) ERR-INVALID-DATA)
      (map-set inspections inspection-id {
        slaughter-id: slaughter-id,
        inspector: tx-sender,
        inspection-date: inspection-date,
        inspection-type: inspection-type,
        result: result,
        notes: notes,
        bacteria-test: bacteria-test,
        chemical-residue-test: chemical-residue-test,
        parasite-test: parasite-test,
        created-at: stacks-block-height
      })
      (map-set slaughter-inspections slaughter-id (unwrap! (as-max-len? (append current-inspections inspection-id) u20) ERR-INVALID-DATA))
      (var-set next-inspection-id (+ inspection-id u1))
      (ok inspection-id)
    )
  )
)

(define-public (issue-certification (slaughter-id uint) (certification-type (string-ascii 50)) (valid-until uint) (batch-number (string-ascii 30)) (quality-grade (string-ascii 20)) (safety-status (string-ascii 20)))
  (let (
    (certification-id (var-get next-certification-id))
    (slaughter-record (unwrap! (map-get? slaughter-records slaughter-id) ERR-RECORD-NOT-FOUND))
    (current-certifications (default-to (list) (map-get? slaughter-certifications slaughter-id)))
  )
    (begin
      (asserts! (default-to false (map-get? authorized-certifiers tx-sender)) ERR-UNAUTHORIZED)
      (asserts! (> valid-until stacks-block-height) ERR-INVALID-DATA)
      (asserts! (> (len certification-type) u0) ERR-INVALID-DATA)
      (asserts! (> (len batch-number) u0) ERR-INVALID-DATA)
      (map-set certifications certification-id {
        slaughter-id: slaughter-id,
        certifying-authority: tx-sender,
        certification-date: stacks-block-height,
        certification-type: certification-type,
        valid-until: valid-until,
        batch-number: batch-number,
        quality-grade: quality-grade,
        safety-status: safety-status,
        created-at: stacks-block-height
      })
      (map-set slaughter-certifications slaughter-id (unwrap! (as-max-len? (append current-certifications certification-id) u10) ERR-INVALID-DATA))
      (var-set next-certification-id (+ certification-id u1))
      (ok certification-id)
    )
  )
)

;; authorization functions (only contract owner)
(define-public (authorize-facility (facility principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set authorized-facilities facility true)
    (ok true)
  )
)

(define-public (authorize-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set authorized-inspectors inspector true)
    (ok true)
  )
)

(define-public (authorize-certifier (certifier principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
    (map-set authorized-certifiers certifier true)
    (ok true)
  )
)

;; read only functions
(define-read-only (get-slaughter-record (slaughter-id uint))
  (map-get? slaughter-records slaughter-id)
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections inspection-id)
)

(define-read-only (get-certification (certification-id uint))
  (map-get? certifications certification-id)
)

(define-read-only (get-slaughter-inspections (slaughter-id uint))
  (map-get? slaughter-inspections slaughter-id)
)

(define-read-only (get-slaughter-certifications (slaughter-id uint))
  (map-get? slaughter-certifications slaughter-id)
)

(define-read-only (is-facility-authorized (facility principal))
  (default-to false (map-get? authorized-facilities facility))
)

(define-read-only (is-inspector-authorized (inspector principal))
  (default-to false (map-get? authorized-inspectors inspector))
)

(define-read-only (is-certifier-authorized (certifier principal))
  (default-to false (map-get? authorized-certifiers certifier))
)

(define-read-only (get-next-slaughter-id)
  (var-get next-slaughter-id)
)

(define-read-only (verify-meat-safety (slaughter-id uint))
  (let (
    (slaughter-record (map-get? slaughter-records slaughter-id))
    (certifications-list (map-get? slaughter-certifications slaughter-id))
  )
    (match slaughter-record
      record {
        has-record: true,
        has-certifications: (> (len (default-to (list) certifications-list)) u0),
        slaughter-date: (get slaughter-date record),
        facility: (get facility record)
      }
      {
        has-record: false,
        has-certifications: false,
        slaughter-date: u0,
        facility: tx-sender
      }
    )
  )
)

