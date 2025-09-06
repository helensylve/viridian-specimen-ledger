;; ViridianSpecimenChain
;; Enables scientific collaboration through distributed ledger technology
;; Maintains specimen provenance and taxonomic integrity across research institutions

;; ===============================
;; SYSTEM CONFIGURATION CONSTANTS
;; ===============================

;; Administrative Authority Configuration
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; Protocol Error Definitions
(define-constant ERROR_SPECIMEN_NOT_FOUND (err u701))
(define-constant ERROR_DUPLICATE_SPECIMEN_ENTRY (err u702))
(define-constant ERROR_INVALID_NOMENCLATURE_FORMAT (err u703))
(define-constant ERROR_MORPHOMETRIC_BOUNDS_VIOLATION (err u704))
(define-constant ERROR_ACCESS_PERMISSION_DENIED (err u705))
(define-constant ERROR_UNAUTHORIZED_OPERATION (err u700))

;; Sequential Entry Counter
(define-data-var specimen-counter uint u0)

;; ===============================
;; PRIMARY DATA STORAGE STRUCTURES
;; ===============================

;; Central Specimen Repository Schema
(define-map botanical-specimen-vault
  { specimen-id: uint }
  {
    scientific-name: (string-ascii 80),
    specimen-curator: principal,
    measurement-data: uint,
    registration-block: uint,
    description-field: (string-ascii 256),
    genetic-identifiers: (list 8 (string-ascii 40))
  }
)

;; Research Access Control Matrix
(define-map research-access-permissions
  { specimen-id: uint, researcher: principal }
  { view-authorization: bool }
)

;; ===============================
;; INTERNAL VALIDATION UTILITIES
;; ===============================

;; Verifies specimen record existence in vault
(define-private (specimen-record-exists (specimen-id uint))
  (is-some (map-get? botanical-specimen-vault { specimen-id: specimen-id }))
)

;; Validates genetic marker collection format
(define-private (validate-genetic-markers (marker-list (list 8 (string-ascii 40))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u8)
    (is-eq (len (filter validate-single-marker marker-list)) (len marker-list))
  )
)

;; Individual genetic marker validation
(define-private (validate-single-marker (marker (string-ascii 40)))
  (and 
    (> (len marker) u0)
    (< (len marker) u41)
  )
)

;; Confirms curator ownership of specimen
(define-private (confirm-curator-authority (specimen-id uint) (user principal))
  (match (map-get? botanical-specimen-vault { specimen-id: specimen-id })
    specimen-data (is-eq (get specimen-curator specimen-data) user)
    false
  )
)

;; Retrieves morphometric measurement from record
(define-private (get-measurement-value (specimen-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? botanical-specimen-vault { specimen-id: specimen-id })
    )
  )
)

;; ===============================
;; SPECIMEN REGISTRATION FUNCTIONS
;; ===============================

;; Primary specimen registration interface
(define-public (register-botanical-specimen (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (new-specimen-id (+ (var-get specimen-counter) u1))
    )
    ;; Scientific name validation protocols
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Morphometric data validation
    (asserts! (> measurements u0) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)
    (asserts! (< measurements u2000000000) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)

    ;; Description field validation
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Genetic marker validation
    (asserts! (validate-genetic-markers genetic-markers) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Store specimen in botanical vault
    (map-insert botanical-specimen-vault
      { specimen-id: new-specimen-id }
      {
        scientific-name: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        description-field: description,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Initialize access permissions for curator
    (map-insert research-access-permissions
      { specimen-id: new-specimen-id, researcher: tx-sender }
      { view-authorization: true }
    )

    ;; Update specimen counter
    (var-set specimen-counter new-specimen-id)
    (ok new-specimen-id)
  )
)

;; Alternative specimen cataloging method
(define-public (catalog-plant-specimen (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (let
    (
      (next-id (+ (var-get specimen-counter) u1))
    )
    ;; Nomenclature compliance verification
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Measurement data bounds checking
    (asserts! (> measurements u0) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)
    (asserts! (< measurements u2000000000) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)

    ;; Taxonomic description validation
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Molecular marker verification
    (asserts! (validate-genetic-markers genetic-markers) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Commit specimen to distributed ledger
    (map-insert botanical-specimen-vault
      { specimen-id: next-id }
      {
        scientific-name: scientific-name,
        specimen-curator: tx-sender,
        measurement-data: measurements,
        registration-block: block-height,
        description-field: description,
        genetic-identifiers: genetic-markers
      }
    )

    ;; Establish curator access rights
    (map-insert research-access-permissions
      { specimen-id: next-id, researcher: tx-sender }
      { view-authorization: true }
    )

    ;; Increment specimen counter
    (var-set specimen-counter next-id)
    (ok next-id)
  )
)

;; ===============================
;; SPECIMEN MODIFICATION FUNCTIONS
;; ===============================

;; Updates existing specimen with revised data
(define-public (modify-specimen-record (specimen-id uint) (updated-name (string-ascii 80)) (updated-measurements uint) (updated-description (string-ascii 256)) (updated-markers (list 8 (string-ascii 40))))
  (let
    (
      (current-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has modification rights
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator current-record) tx-sender) ERROR_ACCESS_PERMISSION_DENIED)

    ;; Validate updated scientific name
    (asserts! (> (len updated-name) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len updated-name) u81) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Validate updated measurements
    (asserts! (> updated-measurements u0) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)
    (asserts! (< updated-measurements u2000000000) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)

    ;; Validate updated description
    (asserts! (> (len updated-description) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len updated-description) u257) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Validate updated genetic markers
    (asserts! (validate-genetic-markers updated-markers) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Apply modifications to specimen record
    (map-set botanical-specimen-vault
      { specimen-id: specimen-id }
      (merge current-record { 
        scientific-name: updated-name, 
        measurement-data: updated-measurements, 
        description-field: updated-description, 
        genetic-identifiers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Removes specimen from botanical vault
(define-public (remove-specimen-record (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Verify specimen exists and user has deletion authority
    (asserts! (specimen-record-exists specimen-id) ERROR_SPECIMEN_NOT_FOUND)
    (asserts! (is-eq (get specimen-curator specimen-record) tx-sender) ERROR_ACCESS_PERMISSION_DENIED)

    ;; Execute specimen removal from vault
    (map-delete botanical-specimen-vault { specimen-id: specimen-id })
    (ok true)
  )
)

;; ===============================
;; DATA RETRIEVAL FUNCTIONS
;; ===============================

;; Retrieves complete specimen visualization data
(define-public (get-specimen-display-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Generate comprehensive display package
    (ok {
      interface-section: "Specimen Display Data",
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      description-field: (get description-field specimen-record),
      genetic-identifiers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Essential specimen information retrieval
(define-public (fetch-basic-specimen-info (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return core specimen identification data
    (ok {
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record),
      measurement-data: (get measurement-data specimen-record)
    })
  )
)

;; Comprehensive specimen data compilation
(define-public (compile-complete-specimen-data (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Assemble full specimen dataset
    (ok {
      nomenclature: (get scientific-name specimen-record),
      custodian: (get specimen-curator specimen-record),
      morphometry: (get measurement-data specimen-record),
      annotation: (get description-field specimen-record),
      markers: (get genetic-identifiers specimen-record)
    })
  )
)

;; Minimal specimen identification query
(define-public (get-minimal-specimen-id (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    ;; Return citation-ready minimal data
    (ok {
      scientific-name: (get scientific-name specimen-record),
      specimen-curator: (get specimen-curator specimen-record)
    })
  )
)

;; ===============================
;; SPECIALIZED QUERY FUNCTIONS
;; ===============================

;; Extracts taxonomic description from specimen
(define-public (retrieve-taxonomic-description (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? botanical-specimen-vault { specimen-id: specimen-id }) ERROR_SPECIMEN_NOT_FOUND))
    )
    (ok (get description-field specimen-record))
  )
)

;; Validates specimen registration parameters
(define-public (verify-registration-parameters (scientific-name (string-ascii 80)) (measurements uint) (description (string-ascii 256)) (genetic-markers (list 8 (string-ascii 40))))
  (begin
    ;; Scientific nomenclature validation
    (asserts! (> (len scientific-name) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len scientific-name) u81) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Morphometric measurement validation
    (asserts! (> measurements u0) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)
    (asserts! (< measurements u2000000000) ERROR_MORPHOMETRIC_BOUNDS_VIOLATION)

    ;; Taxonomic description validation
    (asserts! (> (len description) u0) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (asserts! (< (len description) u257) ERROR_INVALID_NOMENCLATURE_FORMAT)

    ;; Genetic marker collection validation
    (asserts! (validate-genetic-markers genetic-markers) ERROR_INVALID_NOMENCLATURE_FORMAT)
    (ok true)
  )
)

