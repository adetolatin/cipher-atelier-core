;; Cipher-Atelier-System

;; ============================================================
;; Error Response Definitions and System Constants
;; ============================================================
(define-constant PRIME-OPERATOR tx-sender)
(define-constant ERR-ARTIFACT-MISSING (err u301))
(define-constant ERR-EXISTING-RECORD (err u302))
(define-constant ERR-INVALID-FORMAT (err u303))
(define-constant ERR-PARAMETER-OVERFLOW (err u304))
(define-constant ERR-AUTHENTICATION-FAILURE (err u305))
(define-constant ERR-PERMISSION-DENIED (err u306))
(define-constant ERR-SUPERVISOR-ACCESS-REQUIRED (err u307))
(define-constant ERR-OPERATION-FORBIDDEN (err u308))

;; ============================================================
;; Global State Management Variables
;; ============================================================
(define-data-var compilation-sequence-tracker uint u0)
(define-data-var artifact-index-counter uint u0)

;; ============================================================
;; Core Data Structure Mappings
;; ============================================================

;; Master artifact database with comprehensive metadata storage
(define-map artifact-master-index
    {record-id: uint}
    {
        designation: (string-ascii 64),
        originator: (string-ascii 32),
        controller: principal,
        temporal-span: uint,
        creation-epoch: uint,
        category-type: (string-ascii 32),
        descriptor-array: (list 8 (string-ascii 24))
    }
)

;; Access authorization matrix for artifact permissions
(define-map authorization-matrix
    {artifact-ref: uint, authorized-party: principal}
    {access-granted: bool}
)

;; Compilation registry for grouped artifact collections
(define-map compilation-master-registry
    {record-identifier: uint}
    {
        compilation-title: (string-ascii 64),
        summary-text: (string-ascii 256),
        orchestrator: principal,
        thematic-focus: (string-ascii 32),
        genesis-height: uint,
        modification-timestamp: uint,
        element-total: uint,
        community-access: bool
    }
)

;; Compilation membership tracking system
(define-map compilation-membership-log
    {compilation-ref: uint, member-address: principal}
    {
        membership-status: bool,
        enrollment-height: uint,
        orchestrator-role: bool
    }
)

;; Artifact assignment within compilation structures
(define-map compilation-artifact-mapping
    {compilation-ref: uint, artifact-ref: uint}
    {
        contributor-address: principal,
        integration-height: uint
    }
)

;; Individual curator portfolio management system
(define-map curator-portfolio-registry
    {portfolio-owner: principal, portfolio-index: uint}
    {
        portfolio-name: (string-ascii 64),
        portfolio-details: (string-ascii 128),
        establishment-height: uint,
        last-update-height: uint,
        contained-elements: uint,
        visibility-mode: bool
    }
)

;; Portfolio content organization mapping
(define-map portfolio-content-index
    {curator-address: principal, portfolio-ref: uint, artifact-ref: uint}
    {
        inclusion-height: uint,
        sequence-number: uint
    }
)

;; Curator identification counter system
(define-map curator-identification-registry
    {curator-identity: principal}
    {sequential-portfolio-id: uint}
)

;; Authorization transaction history ledger
(define-map authorization-transaction-history
    {artifact-ref: uint, authorization-provider: principal, authorization-recipient: principal}
    {
        authorization-timestamp: uint,
        revocation-timestamp: uint,
        current-validity: bool
    }
)

;; Community evaluation and feedback system
(define-map community-evaluation-registry
    {artifact-ref: uint, evaluator-address: principal}
    {
        evaluation-score: uint,
        feedback-content: (optional (string-ascii 256)),
        recent-update: uint,
        initial-evaluation: uint
    }
)

;; Statistical aggregation for evaluation metrics
(define-map evaluation-statistics-registry
    {artifact-ref: uint}
    {
        total-evaluations: uint,
        latest-evaluation-timestamp: uint
    }
)

;; ============================================================
;; Internal Validation and Utility Functions
;; ============================================================

;; Verification function for artifact existence in master index
(define-private (verify-artifact-presence (artifact-reference uint))
    (is-some (map-get? artifact-master-index {record-id: artifact-reference}))
)

;; Retrieval function for artifact temporal span information
(define-private (extract-artifact-duration (artifact-reference uint))
    (default-to u0 
        (get temporal-span 
            (map-get? artifact-master-index {record-id: artifact-reference})
        )
    )
)

;; Descriptor format validation for individual tags
(define-private (validate-descriptor-format (single-descriptor (string-ascii 24)))
    (and 
        (> (len single-descriptor) u0)
        (< (len single-descriptor) u25)
    )
)

;; Comprehensive descriptor array validation function
(define-private (validate-descriptor-collection (descriptor-set (list 8 (string-ascii 24))))
    (and
        (> (len descriptor-set) u0)
        (<= (len descriptor-set) u8)
        (is-eq (len (filter validate-descriptor-format descriptor-set)) (len descriptor-set))
    )
)

;; Controller authority verification for specific artifacts
(define-private (confirm-controller-authority (artifact-reference uint) (claimed-controller principal))
    (match (map-get? artifact-master-index {record-id: artifact-reference})
        artifact-record (is-eq (get controller artifact-record) claimed-controller)
        false
    )
)

;; Portfolio sequence identifier generation for curators
(define-private (generate-portfolio-sequence (curator-identity principal))
    (get sequential-portfolio-id (default-to {sequential-portfolio-id: u0} 
        (map-get? curator-identification-registry {curator-identity: curator-identity})))
)

;; ============================================================
;; Primary Public Interface Functions
;; ============================================================

;; Digital artifact registration with comprehensive metadata capture
(define-public (establish-digital-artifact 
        (artifact-designation (string-ascii 64))
        (creator-identity (string-ascii 32))
        (duration-specification uint)
        (classification-label (string-ascii 32))
        (metadata-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-artifact-identifier (+ (var-get artifact-index-counter) u1)))

        ;; Comprehensive input parameter validation
        (asserts! (and (> (len artifact-designation) u0) (< (len artifact-designation) u65)) ERR-INVALID-FORMAT)
        (asserts! (and (> (len creator-identity) u0) (< (len creator-identity) u33)) ERR-INVALID-FORMAT)
        (asserts! (and (> duration-specification u0) (< duration-specification u10000)) ERR-PARAMETER-OVERFLOW)
        (asserts! (and (> (len classification-label) u0) (< (len classification-label) u33)) ERR-INVALID-FORMAT)
        (asserts! (validate-descriptor-collection metadata-descriptors) ERR-INVALID-FORMAT)

        ;; Master index record creation and population
        (map-insert artifact-master-index
            {record-id: fresh-artifact-identifier}
            {
                designation: artifact-designation,
                originator: creator-identity,
                controller: tx-sender,
                temporal-span: duration-specification,
                creation-epoch: block-height,
                category-type: classification-label,
                descriptor-array: metadata-descriptors
            }
        )

        ;; Initial authorization establishment for creator
        (map-insert authorization-matrix
            {artifact-ref: fresh-artifact-identifier, authorized-party: tx-sender}
            {access-granted: true}
        )

        ;; Global counter increment and return operation
        (var-set artifact-index-counter fresh-artifact-identifier)
        (ok fresh-artifact-identifier)
    )
)

;; Artifact removal and cleanup from registry system
(define-public (remove-digital-artifact (artifact-reference uint))
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING)))

        ;; Authority and existence validation procedures
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (is-eq (get controller artifact-record) tx-sender) ERR-AUTHENTICATION-FAILURE)

        ;; Registry cleanup and record removal
        (map-delete artifact-master-index {record-id: artifact-reference})
        (map-delete authorization-matrix {artifact-ref: artifact-reference, authorized-party: tx-sender})
        (ok true)
    )
)

;; Controller transfer mechanism for artifact ownership
(define-public (reassign-artifact-controller (artifact-reference uint) (successor-controller principal))
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING)))

        ;; Authority validation and existence confirmation
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (is-eq (get controller artifact-record) tx-sender) ERR-AUTHENTICATION-FAILURE)

        ;; Controller reassignment in master registry
        (map-set artifact-master-index
            {record-id: artifact-reference}
            (merge artifact-record {controller: successor-controller})
        )
        (ok true)
    )
)

;; Comprehensive metadata modification interface
(define-public (modify-artifact-properties 
        (artifact-reference uint) 
        (updated-designation (string-ascii 64)) 
        (revised-duration uint) 
        (new-classification (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING)))

        ;; Authority validation and parameter verification
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (is-eq (get controller artifact-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) ERR-INVALID-FORMAT)
        (asserts! (and (> revised-duration u0) (< revised-duration u10000)) ERR-PARAMETER-OVERFLOW)
        (asserts! (and (> (len new-classification) u0) (< (len new-classification) u33)) ERR-INVALID-FORMAT)
        (asserts! (validate-descriptor-collection updated-descriptors) ERR-INVALID-FORMAT)

        ;; Metadata update operation in master registry
        (map-set artifact-master-index
            {record-id: artifact-reference}
            (merge artifact-record {
                designation: updated-designation,
                temporal-span: revised-duration,
                category-type: new-classification,
                descriptor-array: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Authorization grant mechanism for artifact access
(define-public (establish-artifact-authorization 
        (artifact-reference uint)
        (recipient-party principal)
    )
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING)))

        ;; Authority validation and duplicate prevention
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (is-eq (get controller artifact-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender recipient-party)) ERR-INVALID-FORMAT)

        ;; Existing authorization conflict detection
        (asserts! (is-none (map-get? authorization-matrix {artifact-ref: artifact-reference, authorized-party: recipient-party})) 
                 ERR-EXISTING-RECORD)

        ;; Authorization record establishment
        (map-insert authorization-matrix
            {artifact-ref: artifact-reference, authorized-party: recipient-party}
            {access-granted: true}
        )

        ;; Historical transaction logging
        (map-insert authorization-transaction-history
            {artifact-ref: artifact-reference, authorization-provider: tx-sender, authorization-recipient: recipient-party}
            {
                authorization-timestamp: block-height,
                revocation-timestamp: u0,
                current-validity: true
            }
        )

        (ok true)
    )
)

;; Authorization revocation mechanism for access control
(define-public (revoke-artifact-authorization 
        (artifact-reference uint)
        (target-party principal)
    )
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING))
         (authorization-record (unwrap! (map-get? authorization-transaction-history {artifact-ref: artifact-reference, authorization-provider: tx-sender, authorization-recipient: target-party}) ERR-ARTIFACT-MISSING)))

        ;; Authority validation and active authorization verification
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (is-eq (get controller artifact-record) tx-sender) ERR-AUTHENTICATION-FAILURE)
        (asserts! (get current-validity authorization-record) ERR-PERMISSION-DENIED)

        (ok true)
    )
)

;; Portfolio content integration function
(define-public (integrate-artifact-to-portfolio 
        (portfolio-reference uint)
        (artifact-reference uint)
    )
    (let
        ((portfolio-record (unwrap! (map-get? curator-portfolio-registry {portfolio-owner: tx-sender, portfolio-index: portfolio-reference}) ERR-ARTIFACT-MISSING))
         (artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING))
         (authorization-status (default-to {access-granted: false} (map-get? authorization-matrix {artifact-ref: artifact-reference, authorized-party: tx-sender}))))

        ;; Comprehensive validation procedures
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (or 
                    (is-eq (get controller artifact-record) tx-sender)
                    (get access-granted authorization-status)
                  ) 
                ERR-PERMISSION-DENIED)

        ;; Duplicate entry prevention mechanism
        (asserts! (is-none (map-get? portfolio-content-index {curator-address: tx-sender, portfolio-ref: portfolio-reference, artifact-ref: artifact-reference})) 
                 ERR-EXISTING-RECORD)

        (ok true)
    )
)

;; Community evaluation submission interface
(define-public (submit-community-evaluation 
        (artifact-reference uint)
        (evaluation-score uint)
        (evaluation-notes (optional (string-ascii 256)))
    )
    (let
        ((artifact-record (unwrap! (map-get? artifact-master-index {record-id: artifact-reference}) ERR-ARTIFACT-MISSING))
         (authorization-status (default-to {access-granted: false} (map-get? authorization-matrix {artifact-ref: artifact-reference, authorized-party: tx-sender})))
         (existing-evaluation (map-get? community-evaluation-registry {artifact-ref: artifact-reference, evaluator-address: tx-sender})))

        ;; Authority and parameter validation procedures
        (asserts! (verify-artifact-presence artifact-reference) ERR-ARTIFACT-MISSING)
        (asserts! (or 
                    (is-eq (get controller artifact-record) tx-sender)
                    (get access-granted authorization-status)
                  ) 
                ERR-PERMISSION-DENIED)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERR-INVALID-FORMAT)

        ;; Optional notes validation when provided
        (if (is-some evaluation-notes)
            (asserts! (and 
                        (> (len (default-to "" evaluation-notes)) u0) 
                        (< (len (default-to "" evaluation-notes)) u257)
                      ) 
                    ERR-INVALID-FORMAT)
            true
        )

        ;; Evaluation record management logic
        (if (is-some existing-evaluation)
            ;; Update existing evaluation record
            (map-set community-evaluation-registry
                {artifact-ref: artifact-reference, evaluator-address: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    feedback-content: evaluation-notes,
                    recent-update: block-height,
                    initial-evaluation: (get initial-evaluation (unwrap! existing-evaluation ERR-ARTIFACT-MISSING))
                }
            )
            ;; Create new evaluation record
            (map-insert community-evaluation-registry
                {artifact-ref: artifact-reference, evaluator-address: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    feedback-content: evaluation-notes,
                    recent-update: block-height,
                    initial-evaluation: block-height
                }
            )
        )

        ;; Statistical aggregation update procedures
        (match (map-get? evaluation-statistics-registry {artifact-ref: artifact-reference})
            current-statistics (map-set evaluation-statistics-registry
                {artifact-ref: artifact-reference}
                (merge current-statistics {
                    total-evaluations: (if (is-some existing-evaluation) 
                                      (get total-evaluations current-statistics) 
                                      (+ (get total-evaluations current-statistics) u1)),
                    latest-evaluation-timestamp: block-height
                })
            )
            (map-insert evaluation-statistics-registry
                {artifact-ref: artifact-reference}
                {
                    total-evaluations: u1,
                    latest-evaluation-timestamp: block-height
                }
            )
        )

        (ok true)
    )
)


