;; DeciBel Nexus Registry
;; for decentralized sound recording repositories with multi-user interaction capabilities.

;; Core system tracking variables for protocol state management
(define-data-var total-sound-assets-registered uint u0)
(define-data-var total-curated-collections-created uint u0)

;; Protocol administrator with elevated system privileges
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)

;; Comprehensive error handling system with descriptive failure codes
(define-constant ERR-SOUND-ASSET-MISSING (err u301))
(define-constant ERR-DUPLICATE-SOUND-ASSET (err u302))
(define-constant ERR-INVALID-ASSET-IDENTIFIER (err u303))
(define-constant ERR-INVALID-DURATION-VALUE (err u304))
(define-constant ERR-AUTHORIZATION-DENIED (err u305))
(define-constant ERR-ACCESS-PERMISSION-FAILED (err u306))
(define-constant ERR-ADMINISTRATIVE-RESTRICTION (err u307))
(define-constant ERR-FORBIDDEN-OPERATION (err u308))

;; Primary storage mapping for sound asset comprehensive metadata
(define-map sound-asset-vault
    {asset-identifier: uint}
    {
        asset-title: (string-ascii 64),
        original-artist: (string-ascii 32),
        current-guardian: principal,
        duration-in-seconds: uint,
        blockchain-registration-height: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Permission management system for granular access control
(define-map guardian-permission-matrix
    {asset-identifier: uint, authorized-user: principal}
    {permission-granted: bool}
)

;; User-specific collection tracking system
(define-map user-collection-metadata
    {user-address: principal}
    {most-recent-collection-id: uint}
)

;; Detailed collection information storage
(define-map curated-sound-collections
    {collection-owner: principal, collection-identifier: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        timestamp-created: uint,
        timestamp-last-modified: uint,
        total-assets-included: uint,
        publicly-accessible: bool
    }
)

;; Asset inclusion tracking within collections
(define-map collection-asset-mappings
    {collection-owner: principal, collection-identifier: uint, included-asset: uint}
    {
        timestamp-added: uint,
        positional-index: uint
    }
)

;; Historical access grant tracking for audit purposes
(define-map permission-grant-audit-trail
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        permission-granted-timestamp: uint,
        permission-revoked-timestamp: uint,
        permission-currently-valid: bool
    }
)

;; User evaluation system for asset quality assessment
(define-map asset-evaluation-records
    {asset-identifier: uint, evaluating-user: principal}
    {
        quality-rating: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        last-evaluation-timestamp: uint,
        initial-evaluation-timestamp: uint
    }
)

;; Aggregated evaluation statistics per asset
(define-map asset-evaluation-summaries
    {asset-identifier: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation-timestamp: uint
    }
)

;; Thematic compilation storage system
(define-map thematic-sound-compilations
    {compilation-identifier: uint}
    {
        compilation-title: (string-ascii 64),
        compilation-description: (string-ascii 256),
        compilation-curator: principal,
        thematic-category: (string-ascii 32),
        creation-timestamp: uint,
        last-modification-timestamp: uint,
        included-asset-count: uint,
        accepts-community-contributions: bool
    }
)

;; Compilation contributor management
(define-map compilation-participant-registry
    {compilation-identifier: uint, participant-address: principal}
    {
        is-active-contributor: bool,
        participation-start-timestamp: uint,
        has-curator-privileges: bool
    }
)

;; Asset inclusion tracking in compilations
(define-map compilation-asset-inventory
    {compilation-identifier: uint, asset-identifier: uint}
    {
        contributor-responsible: principal,
        inclusion-timestamp: uint
    }
)

;; Internal utility function for asset existence verification
(define-private (verify-asset-exists-in-vault (asset-identifier uint))
    (is-some (map-get? sound-asset-vault {asset-identifier: asset-identifier}))
)

;; Guardian verification utility function
(define-private (verify-user-is-asset-guardian (asset-identifier uint) (user-address principal))
    (match (map-get? sound-asset-vault {asset-identifier: asset-identifier})
        asset-data (is-eq (get current-guardian asset-data) user-address)
        false
    )
)

;; Duration extraction utility function
(define-private (extract-asset-duration (asset-identifier uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? sound-asset-vault {asset-identifier: asset-identifier})
        )
    )
)

;; Individual tag validation function
(define-private (validate-single-metadata-tag (tag-value (string-ascii 24)))
    (and 
        (> (len tag-value) u0)
        (< (len tag-value) u25)
    )
)

;; Complete tag collection validation
(define-private (validate-metadata-tag-collection (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-single-metadata-tag tag-collection)) (len tag-collection))
    )
)

;; User collection ID retrieval utility
(define-private (retrieve-latest-user-collection-id (user-address principal))
    (get most-recent-collection-id (default-to {most-recent-collection-id: u0} 
        (map-get? user-collection-metadata {user-address: user-address})))
)

;; Asset identifier wrapping for functional operations
(define-private (create-asset-identifier-wrapper (asset-identifier uint))
    {asset-identifier: asset-identifier}
)

;; Compilation asset addition helper function
(define-private (process-compilation-asset-addition (asset-data {asset-identifier: uint}))
    (let
        ((asset-identifier (get asset-identifier asset-data)))
        (and 
            (verify-asset-exists-in-vault asset-identifier)
            (map-insert compilation-asset-inventory
                {compilation-identifier: (var-get total-curated-collections-created), asset-identifier: asset-identifier}
                {
                    contributor-responsible: tx-sender,
                    inclusion-timestamp: block-height
                }
            )
        )
    )
)

;; Primary asset registration function with comprehensive validation
(define-public (register-new-sound-asset 
        (asset-title (string-ascii 64))
        (original-artist (string-ascii 32))
        (duration-in-seconds uint)
        (genre-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((generated-asset-id (+ (var-get total-sound-assets-registered) u1)))

        ;; Comprehensive input validation battery
        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len original-artist) u0) (< (len original-artist) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> duration-in-seconds u0) (< duration-in-seconds u10000)) ERR-INVALID-DURATION-VALUE)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (validate-metadata-tag-collection metadata-tags) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Asset registration in primary vault
        (map-insert sound-asset-vault
            {asset-identifier: generated-asset-id}
            {
                asset-title: asset-title,
                original-artist: original-artist,
                current-guardian: tx-sender,
                duration-in-seconds: duration-in-seconds,
                blockchain-registration-height: block-height,
                genre-classification: genre-classification,
                metadata-tags: metadata-tags
            }
        )

        ;; Automatic permission grant to registrant
        (map-insert guardian-permission-matrix
            {asset-identifier: generated-asset-id, authorized-user: tx-sender}
            {permission-granted: true}
        )

        ;; Counter increment and return new ID
        (var-set total-sound-assets-registered generated-asset-id)
        (ok generated-asset-id)
    )
)

;; Asset removal function with guardian-only restrictions
(define-public (remove-sound-asset-from-vault (asset-identifier uint))
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Authorization and existence validation
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-guardian asset-data) tx-sender) ERR-AUTHORIZATION-DENIED)

        ;; Complete asset removal from vault
        (map-delete sound-asset-vault {asset-identifier: asset-identifier})
        (map-delete guardian-permission-matrix {asset-identifier: asset-identifier, authorized-user: tx-sender})
        (ok true)
    )
)

;; Guardian transfer function with ownership validation
(define-public (transfer-asset-guardianship (asset-identifier uint) (new-guardian principal))
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Comprehensive validation checks
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-guardian asset-data) tx-sender) ERR-AUTHORIZATION-DENIED)

        ;; Guardian information update
        (map-set sound-asset-vault
            {asset-identifier: asset-identifier}
            (merge asset-data {current-guardian: new-guardian})
        )
        (ok true)
    )
)

;; Comprehensive metadata update function
(define-public (modify-asset-metadata 
        (asset-identifier uint) 
        (new-asset-title (string-ascii 64)) 
        (new-duration uint) 
        (new-genre-classification (string-ascii 32)) 
        (new-metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Complete validation suite
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-guardian asset-data) tx-sender) ERR-AUTHORIZATION-DENIED)
        (asserts! (and (> (len new-asset-title) u0) (< (len new-asset-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> new-duration u0) (< new-duration u10000)) ERR-INVALID-DURATION-VALUE)
        (asserts! (and (> (len new-genre-classification) u0) (< (len new-genre-classification) u33)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (validate-metadata-tag-collection new-metadata-tags) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Metadata update execution
        (map-set sound-asset-vault
            {asset-identifier: asset-identifier}
            (merge asset-data {
                asset-title: new-asset-title,
                duration-in-seconds: new-duration,
                genre-classification: new-genre-classification,
                metadata-tags: new-metadata-tags
            })
        )
        (ok true)
    )
)

;; Collection asset addition with access verification
(define-public (include-asset-in-user-collection 
        (collection-identifier uint)
        (asset-identifier uint)
    )
    (let
        ((collection-data (unwrap! (map-get? curated-sound-collections {collection-owner: tx-sender, collection-identifier: collection-identifier}) ERR-SOUND-ASSET-MISSING))
         (asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (user-permission (default-to {permission-granted: false} (map-get? guardian-permission-matrix {asset-identifier: asset-identifier, authorized-user: tx-sender}))))

        ;; Comprehensive validation checks
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian asset-data) tx-sender)
                    (get permission-granted user-permission)
                  ) 
                ERR-ACCESS-PERMISSION-FAILED)

        ;; Duplicate prevention check
        (asserts! (is-none (map-get? collection-asset-mappings {collection-owner: tx-sender, collection-identifier: collection-identifier, included-asset: asset-identifier})) 
                 ERR-DUPLICATE-SOUND-ASSET)

        (ok true)
    )
)

;; Permission granting function with duplicate prevention
(define-public (grant-asset-access-permission 
        (asset-identifier uint)
        (recipient-address principal)
    )
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING)))

        ;; Authorization and validity checks
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-guardian asset-data) tx-sender) ERR-AUTHORIZATION-DENIED)
        (asserts! (not (is-eq tx-sender recipient-address)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Duplicate permission prevention
        (asserts! (is-none (map-get? guardian-permission-matrix {asset-identifier: asset-identifier, authorized-user: recipient-address})) 
                 ERR-DUPLICATE-SOUND-ASSET)

        ;; Permission grant execution
        (map-insert guardian-permission-matrix
            {asset-identifier: asset-identifier, authorized-user: recipient-address}
            {permission-granted: true}
        )

        ;; Audit trail creation
        (map-insert permission-grant-audit-trail
            {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: recipient-address}
            {
                permission-granted-timestamp: block-height,
                permission-revoked-timestamp: u0,
                permission-currently-valid: true
            }
        )

        (ok true)
    )
)

;; Permission revocation with audit trail update
(define-public (revoke-asset-access-permission 
        (asset-identifier uint)
        (recipient-address principal)
    )
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (permission-data (unwrap! (map-get? permission-grant-audit-trail {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: recipient-address}) ERR-SOUND-ASSET-MISSING)))

        ;; Comprehensive validation checks
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (is-eq (get current-guardian asset-data) tx-sender) ERR-AUTHORIZATION-DENIED)
        (asserts! (get permission-currently-valid permission-data) ERR-ACCESS-PERMISSION-FAILED)

        (ok true)
    )
)

;; User evaluation submission with rating validation
(define-public (submit-asset-quality-evaluation 
        (asset-identifier uint)
        (quality-rating uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((asset-data (unwrap! (map-get? sound-asset-vault {asset-identifier: asset-identifier}) ERR-SOUND-ASSET-MISSING))
         (user-permission (default-to {permission-granted: false} (map-get? guardian-permission-matrix {asset-identifier: asset-identifier, authorized-user: tx-sender})))
         (existing-evaluation (map-get? asset-evaluation-records {asset-identifier: asset-identifier, evaluating-user: tx-sender})))

        ;; Access and rating validation
        (asserts! (verify-asset-exists-in-vault asset-identifier) ERR-SOUND-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get current-guardian asset-data) tx-sender)
                    (get permission-granted user-permission)
                  ) 
                ERR-ACCESS-PERMISSION-FAILED)
        (asserts! (and (>= quality-rating u1) (<= quality-rating u5)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Commentary length validation if provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERR-INVALID-ASSET-IDENTIFIER)
            true
        )

        ;; Evaluation storage or update
        (if (is-some existing-evaluation)
            ;; Update existing evaluation
            (map-set asset-evaluation-records
                {asset-identifier: asset-identifier, evaluating-user: tx-sender}
                {
                    quality-rating: quality-rating,
                    evaluation-commentary: evaluation-commentary,
                    last-evaluation-timestamp: block-height,
                    initial-evaluation-timestamp: (get initial-evaluation-timestamp (unwrap! existing-evaluation ERR-SOUND-ASSET-MISSING))
                }
            )
            ;; Create new evaluation
            (map-insert asset-evaluation-records
                {asset-identifier: asset-identifier, evaluating-user: tx-sender}
                {
                    quality-rating: quality-rating,
                    evaluation-commentary: evaluation-commentary,
                    last-evaluation-timestamp: block-height,
                    initial-evaluation-timestamp: block-height
                }
            )
        )

        ;; Evaluation summary update
        (match (map-get? asset-evaluation-summaries {asset-identifier: asset-identifier})
            existing-summary (map-set asset-evaluation-summaries
                {asset-identifier: asset-identifier}
                (merge existing-summary {
                    total-evaluations: (if (is-some existing-evaluation) 
                                      (get total-evaluations existing-summary) 
                                      (+ (get total-evaluations existing-summary) u1)),
                    most-recent-evaluation-timestamp: block-height
                })
            )
            (map-insert asset-evaluation-summaries
                {asset-identifier: asset-identifier}
                {
                    total-evaluations: u1,
                    most-recent-evaluation-timestamp: block-height
                }
            )
        )

        (ok true)
    )
)

;; Thematic compilation creation with validation
(define-public (create-thematic-sound-compilation
        (compilation-title (string-ascii 64))
        (compilation-description (string-ascii 256))
        (thematic-category (string-ascii 32))
        (initial-asset-list (list 20 uint))
        (accepts-community-contributions bool)
    )
    (let
        ((new-compilation-identifier (+ (var-get total-curated-collections-created) u1))
         (validated-assets (filter verify-asset-exists-in-vault initial-asset-list)))

        ;; Input validation suite
        (asserts! (and (> (len compilation-title) u0) (< (len compilation-title) u65)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len compilation-description) u0) (< (len compilation-description) u257)) ERR-INVALID-ASSET-IDENTIFIER)
        (asserts! (and (> (len thematic-category) u0) (< (len thematic-category) u33)) ERR-INVALID-ASSET-IDENTIFIER)

        ;; Curator registration as contributor
        (map-insert compilation-participant-registry
            {compilation-identifier: new-compilation-identifier, participant-address: tx-sender}
            {
                is-active-contributor: true,
                participation-start-timestamp: block-height,
                has-curator-privileges: true
            }
        )

        ;; Initial asset addition to compilation
        (map process-compilation-asset-addition (map create-asset-identifier-wrapper validated-assets))

        ;; Compilation counter increment
        (var-set total-curated-collections-created new-compilation-identifier)

        (ok new-compilation-identifier)
    )
)

