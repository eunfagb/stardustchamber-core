;; StardustChamber-Core

;; ------------------------------------------------------------
;; Administrative Constants and Core Configuration
;; ------------------------------------------------------------
(define-constant PRIMARY-ADMIN tx-sender)
(define-constant FAILURE-ITEM-MISSING (err u301))
(define-constant FAILURE-DUPLICATE-ENTRY (err u302))
(define-constant FAILURE-FORMAT-INVALID (err u303))
(define-constant FAILURE-LIMITS-EXCEEDED (err u304))
(define-constant FAILURE-AUTH-REJECTED (err u305))
(define-constant FAILURE-PERMISSION-DENIED (err u306))
(define-constant FAILURE-ADMIN-ONLY (err u307))
(define-constant FAILURE-OPERATION-BLOCKED (err u308))

;; ------------------------------------------------------------
;; Global System Trackers
;; ------------------------------------------------------------
(define-data-var compilation-sequence uint u0)
(define-data-var content-index-tracker uint u0)

;; ------------------------------------------------------------
;; Content Management Data Maps
;; ------------------------------------------------------------

;; Master content repository storing all registered creative works
(define-map content-repository
    {content-id: uint}
    {
        work-name: (string-ascii 64),
        originator: (string-ascii 32),
        rights-holder: principal,
        time-span: uint,
        birth-block: uint,
        genre-type: (string-ascii 32),
        descriptor-list: (list 8 (string-ascii 24))
    }
)

;; Access authorization tracking for content usage rights
(define-map usage-authorizations
    {content-ref: uint, authorized-user: principal}
    {authorization-status: bool}
)

;; Collection metadata registry for curated content groups
(define-map collection-metadata
    {collection-ref: uint}
    {
        collection-title: (string-ascii 64),
        description-text: (string-ascii 256),
        collection-owner: principal,
        subject-matter: (string-ascii 32),
        established-block: uint,
        modified-block: uint,
        item-tally: uint,
        accepts-submissions: bool
    }
)

;; Contributor tracking for collaborative collections
(define-map contributor-registry
    {collection-ref: uint, contributor-address: principal}
    {
        participation-active: bool,
        entry-block: uint,
        owner-privilege: bool
    }
)

;; Collection content association mapping
(define-map collection-content-links
    {collection-ref: uint, content-ref: uint}
    {
        added-by: principal,
        inclusion-block: uint
    }
)

;; Individual user content libraries
(define-map user-content-libraries
    {library-owner: principal, library-ref: uint}
    {
        library-name: (string-ascii 64),
        library-info: (string-ascii 128),
        inception-block: uint,
        revision-block: uint,
        content-quantity: uint,
        visibility-public: bool
    }
)

;; Library content membership tracking
(define-map library-content-registry
    {owner-address: principal, library-ref: uint, content-ref: uint}
    {
        insertion-block: uint,
        sequence-number: uint
    }
)

;; User library counters for unique ID generation
(define-map user-library-counters
    {user-address: principal}
    {subsequent-library-id: uint}
)

;; Historical record of authorization grants and revocations
(define-map authorization-chronicles
    {content-ref: uint, grantor-address: principal, recipient-address: principal}
    {
        approval-block: uint,
        cancellation-block: uint,
        current-status: bool
    }
)

;; User feedback and rating system
(define-map content-evaluations
    {content-ref: uint, evaluator: principal}
    {
        score-value: uint,
        feedback-text: (optional (string-ascii 256)),
        updated-block: uint,
        initial-block: uint
    }
)

;; Aggregated evaluation statistics per content item
(define-map evaluation-analytics
    {content-ref: uint}
    {
        total-evaluations: uint,
        recent-evaluation-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Confirms existence of content in the repository
(define-private (content-record-exists (content-ref uint))
    (is-some (map-get? content-repository {content-id: content-ref}))
)

;; Extracts time span value for specified content
(define-private (extract-content-duration (content-ref uint))
    (default-to u0 
        (get time-span 
            (map-get? content-repository {content-id: content-ref})
        )
    )
)

;; Validates individual descriptor tag format
(define-private (descriptor-format-valid (descriptor (string-ascii 24)))
    (and 
        (> (len descriptor) u0)
        (< (len descriptor) u25)
    )
)

;; Validates complete descriptor collection against system constraints
(define-private (descriptor-collection-valid (descriptors (list 8 (string-ascii 24))))
    (and
        (> (len descriptors) u0)
        (<= (len descriptors) u8)
        (is-eq (len (filter descriptor-format-valid descriptors)) (len descriptors))
    )
)

;; Confirms rights holder status for content modification operations
(define-private (confirm-ownership-rights (content-ref uint) (claimed-owner principal))
    (match (map-get? content-repository {content-id: content-ref})
        content-record (is-eq (get rights-holder content-record) claimed-owner)
        false
    )
)

;; Determines next sequential library identifier for user
(define-private (determine-next-library-id (user-address principal))
    (get subsequent-library-id (default-to {subsequent-library-id: u0} 
        (map-get? user-library-counters {user-address: user-address})))
)

;; ------------------------------------------------------------
;; Public Interface Functions
;; ------------------------------------------------------------

;; Creates new content record in the repository system
(define-public (create-content-record
        (work-name (string-ascii 64))
        (originator (string-ascii 32))
        (time-span uint)
        (genre-type (string-ascii 32))
        (descriptor-list (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-content-id (+ (var-get content-index-tracker) u1)))

        ;; Comprehensive input validation sequence
        (asserts! (and (> (len work-name) u0) (< (len work-name) u65)) FAILURE-FORMAT-INVALID)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) FAILURE-FORMAT-INVALID)
        (asserts! (and (> time-span u0) (< time-span u10000)) FAILURE-LIMITS-EXCEEDED)
        (asserts! (and (> (len genre-type) u0) (< (len genre-type) u33)) FAILURE-FORMAT-INVALID)
        (asserts! (descriptor-collection-valid descriptor-list) FAILURE-FORMAT-INVALID)

        ;; Insert content record into repository
        (map-insert content-repository
            {content-id: fresh-content-id}
            {
                work-name: work-name,
                originator: originator,
                rights-holder: tx-sender,
                time-span: time-span,
                birth-block: block-height,
                genre-type: genre-type,
                descriptor-list: descriptor-list
            }
        )

        ;; Establish initial usage authorization for creator
        (map-insert usage-authorizations
            {content-ref: fresh-content-id, authorized-user: tx-sender}
            {authorization-status: true}
        )

        ;; Update global tracking counter
        (var-set content-index-tracker fresh-content-id)
        (ok fresh-content-id)
    )
)

;; Removes content record from repository system
(define-public (remove-content-record (content-ref uint))
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING)))

        ;; Authorization verification sequence
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) FAILURE-AUTH-REJECTED)

        ;; Execute record removal operations
        (map-delete content-repository {content-id: content-ref})
        (map-delete usage-authorizations {content-ref: content-ref, authorized-user: tx-sender})
        (ok true)
    )
)

;; Transfers ownership rights to different principal
(define-public (transfer-ownership-rights (content-ref uint) (recipient-address principal))
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING)))

        ;; Ownership verification and transfer authorization
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) FAILURE-AUTH-REJECTED)

        ;; Execute ownership transfer operation
        (map-set content-repository
            {content-id: content-ref}
            (merge content-record {rights-holder: recipient-address})
        )
        (ok true)
    )
)

;; Updates content metadata with new information
(define-public (modify-content-metadata
        (content-ref uint) 
        (updated-name (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING)))

        ;; Authorization and validation checks
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) FAILURE-AUTH-REJECTED)
        (asserts! (and (> (len updated-name) u0) (< (len updated-name) u65)) FAILURE-FORMAT-INVALID)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) FAILURE-LIMITS-EXCEEDED)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) FAILURE-FORMAT-INVALID)
        (asserts! (descriptor-collection-valid updated-descriptors) FAILURE-FORMAT-INVALID)

        ;; Apply metadata modifications
        (map-set content-repository
            {content-id: content-ref}
            (merge content-record {
                work-name: updated-name,
                time-span: updated-duration,
                genre-type: updated-genre,
                descriptor-list: updated-descriptors
            })
        )
        (ok true)
    )
)

;; Establishes usage authorization for specified user
(define-public (establish-usage-authorization
        (content-ref uint)
        (recipient-user principal)
    )
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING)))

        ;; Permission verification sequence
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) FAILURE-AUTH-REJECTED)
        (asserts! (not (is-eq tx-sender recipient-user)) FAILURE-FORMAT-INVALID)

        ;; Prevent duplicate authorization entries
        (asserts! (is-none (map-get? usage-authorizations {content-ref: content-ref, authorized-user: recipient-user})) 
                 FAILURE-DUPLICATE-ENTRY)

        ;; Create authorization record
        (map-insert usage-authorizations
            {content-ref: content-ref, authorized-user: recipient-user}
            {authorization-status: true}
        )

        ;; Document authorization in historical record
        (map-insert authorization-chronicles
            {content-ref: content-ref, grantor-address: tx-sender, recipient-address: recipient-user}
            {
                approval-block: block-height,
                cancellation-block: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted usage authorization
(define-public (revoke-usage-authorization
        (content-ref uint)
        (target-user principal)
    )
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING))
         (authorization-record (unwrap! (map-get? authorization-chronicles {content-ref: content-ref, grantor-address: tx-sender, recipient-address: target-user}) FAILURE-ITEM-MISSING)))

        ;; Authorization verification for revocation
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (is-eq (get rights-holder content-record) tx-sender) FAILURE-AUTH-REJECTED)
        (asserts! (get current-status authorization-record) FAILURE-PERMISSION-DENIED)

        (ok true)
    )
)

;; Incorporates content into user's personal library
(define-public (incorporate-into-library
        (library-ref uint)
        (content-ref uint)
    )
    (let
        ((library-record (unwrap! (map-get? user-content-libraries {library-owner: tx-sender, library-ref: library-ref}) FAILURE-ITEM-MISSING))
         (content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING))
         (auth-record (default-to {authorization-status: false} (map-get? usage-authorizations {content-ref: content-ref, authorized-user: tx-sender}))))

        ;; Comprehensive access verification
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (or 
                    (is-eq (get rights-holder content-record) tx-sender)
                    (get authorization-status auth-record)
                  ) 
                FAILURE-PERMISSION-DENIED)

        ;; Duplicate prevention check
        (asserts! (is-none (map-get? library-content-registry {owner-address: tx-sender, library-ref: library-ref, content-ref: content-ref})) 
                 FAILURE-DUPLICATE-ENTRY)

        (ok true)
    )
)

;; Records user evaluation and feedback for content
(define-public (record-content-evaluation
        (content-ref uint)
        (score-value uint)
        (feedback-text (optional (string-ascii 256)))
    )
    (let
        ((content-record (unwrap! (map-get? content-repository {content-id: content-ref}) FAILURE-ITEM-MISSING))
         (auth-record (default-to {authorization-status: false} (map-get? usage-authorizations {content-ref: content-ref, authorized-user: tx-sender})))
         (existing-evaluation (map-get? content-evaluations {content-ref: content-ref, evaluator: tx-sender})))

        ;; Access and input validation sequence
        (asserts! (content-record-exists content-ref) FAILURE-ITEM-MISSING)
        (asserts! (or 
                    (is-eq (get rights-holder content-record) tx-sender)
                    (get authorization-status auth-record)
                  ) 
                FAILURE-PERMISSION-DENIED)
        (asserts! (and (>= score-value u1) (<= score-value u5)) FAILURE-FORMAT-INVALID)

        ;; Validate feedback text length when provided
        (if (is-some feedback-text)
            (asserts! (and 
                        (> (len (default-to "" feedback-text)) u0) 
                        (< (len (default-to "" feedback-text)) u257)
                      ) 
                    FAILURE-FORMAT-INVALID)
            true
        )

        ;; Handle evaluation creation or update
        (if (is-some existing-evaluation)
            ;; Modify existing evaluation record
            (map-set content-evaluations
                {content-ref: content-ref, evaluator: tx-sender}
                {
                    score-value: score-value,
                    feedback-text: feedback-text,
                    updated-block: block-height,
                    initial-block: (get initial-block (unwrap! existing-evaluation FAILURE-ITEM-MISSING))
                }
            )
            ;; Establish new evaluation record
            (map-insert content-evaluations
                {content-ref: content-ref, evaluator: tx-sender}
                {
                    score-value: score-value,
                    feedback-text: feedback-text,
                    updated-block: block-height,
                    initial-block: block-height
                }
            )
        )

        ;; Update aggregated analytics
        (match (map-get? evaluation-analytics {content-ref: content-ref})
            current-analytics (map-set evaluation-analytics
                {content-ref: content-ref}
                (merge current-analytics {
                    total-evaluations: (if (is-some existing-evaluation) 
                                      (get total-evaluations current-analytics) 
                                      (+ (get total-evaluations current-analytics) u1)),
                    recent-evaluation-block: block-height
                })
            )
            (map-insert evaluation-analytics
                {content-ref: content-ref}
                {
                    total-evaluations: u1,
                    recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

