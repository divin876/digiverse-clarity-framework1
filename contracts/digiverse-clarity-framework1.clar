;; DigiVerse-Framework

;; Error code definitions for system operations
(define-constant UNAUTHORIZED-OPERATION (err u306))
(define-constant ADMIN-PRIVILEGE-REQUIRED (err u307)) 
(define-constant OPERATION-FORBIDDEN (err u308))
(define-constant RESOURCE-NOT-LOCATED (err u301))
(define-constant INVALID-PARAMETER-SIZE (err u304))
(define-constant AUTHENTICATION-FAILURE (err u305))
(define-constant ENTRY-ALREADY-EXISTS (err u302))
(define-constant IDENTIFIER-MALFORMED (err u303))

;; System administrator designation
(define-constant SYSTEM-ADMINISTRATOR tx-sender)

;; Global state tracking variables
(define-data-var total-assets-registered uint u0)
(define-data-var active-collection-count uint u0)

;; Core asset registry for all digital creations
(define-map quantum-vault-registry
    {asset-identifier: uint}
    {
        content-title: (string-ascii 64),
        original-creator: (string-ascii 32),
        current-owner: principal,
        content-duration: uint,
        creation-timestamp: uint,
        content-category: (string-ascii 32),
        metadata-labels: (list 8 (string-ascii 24))
    }
)

;; Collection structure for grouping related assets
(define-map asset-collection-registry
    {collection-identifier: uint}
    {
        collection-name: (string-ascii 64),
        collection-description: (string-ascii 256),
        collection-creator: principal,
        collection-type: (string-ascii 32),
        creation-block-height: uint,
        modification-block-height: uint,
        contained-items-count: uint,
        collaboration-enabled: bool
    }
)

;; Tracking collection membership and participation rights
(define-map collection-member-registry
    {collection-identifier: uint, member-principal: principal}
    {
        membership-status: bool,
        join-block-height: uint,
        creator-privileges: bool
    }
)

;; Asset-to-collection relationship mapping
(define-map collection-asset-mapping
    {collection-identifier: uint, asset-identifier: uint}
    {
        contributing-member: principal,
        addition-block-height: uint
    }
)

;; Access control system for asset viewing permissions
(define-map vault-access-controls
    {asset-identifier: uint, authorized-viewer: principal}
    {viewing-permission: bool}
)

;; Historical record of permission grants and revocations
(define-map access-permission-log
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        permission-grant-block: uint,
        permission-revoke-block: uint,
        current-access-status: bool
    }
)

;; User rating and review system
(define-map community-feedback-registry
    {asset-identifier: uint, feedback-author: principal}
    {
        numerical-rating: uint,
        written-commentary: (optional (string-ascii 256)),
        feedback-update-block: uint,
        initial-feedback-block: uint
    }
)

;; Aggregated feedback statistics per asset
(define-map feedback-statistical-summary
    {asset-identifier: uint}
    {
        total-feedback-count: uint,
        most-recent-feedback-block: uint
    }
)

;; Personal library counter for each user
(define-map user-library-tracking
    {library-owner: principal}
    {most-recent-library-number: uint}
)

;; Personal library definitions and metadata
(define-map personal-library-registry
    {library-owner: principal, library-number: uint}
    {
        library-title: (string-ascii 64),
        library-summary: (string-ascii 128),
        library-creation-block: uint,
        library-update-block: uint,
        library-asset-count: uint,
        public-visibility: bool
    }
)

;; Mapping assets to personal libraries
(define-map library-asset-collection
    {library-owner: principal, library-number: uint, asset-identifier: uint}
    {
        asset-addition-block: uint,
        sorting-position: uint
    }
)

;; Validation function to confirm asset existence
(define-private (verify-asset-exists (asset-id uint))
    (is-some (map-get? quantum-vault-registry {asset-identifier: asset-id}))
)

;; Authorization check for asset ownership
(define-private (confirm-asset-ownership (asset-id uint) (user-principal principal))
    (match (map-get? quantum-vault-registry {asset-identifier: asset-id})
        asset-record (is-eq (get current-owner asset-record) user-principal)
        false
    )
)

;; Retrieve asset duration value with default fallback
(define-private (extract-asset-duration (asset-id uint))
    (default-to u0 
        (get content-duration 
            (map-get? quantum-vault-registry {asset-identifier: asset-id})
        )
    )
)

;; Tag validation for metadata compliance
(define-private (validate-metadata-tag (tag-value (string-ascii 24)))
    (and 
        (> (len tag-value) u0)
        (< (len tag-value) u25)
    )
)

;; Comprehensive tag list validation
(define-private (validate-all-metadata-tags (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-metadata-tag tag-collection)) (len tag-collection))
    )
)

;; Get most recent library identifier for user
(define-private (get-user-latest-library (user-principal principal))
    (get most-recent-library-number (default-to {most-recent-library-number: u0} 
        (map-get? user-library-tracking {library-owner: user-principal})))
)

;; Transform asset ID for batch processing operations
(define-private (format-asset-for-batch (asset-id uint))
    {asset-identifier: asset-id}
)

;; Add asset to collection during batch operations
(define-private (execute-collection-asset-addition (asset-record {asset-identifier: uint}))
    (let
        ((target-asset-id (get asset-identifier asset-record)))
        (and 
            (verify-asset-exists target-asset-id)
            (map-insert collection-asset-mapping
                {collection-identifier: (var-get active-collection-count), asset-identifier: target-asset-id}
                {
                    contributing-member: tx-sender,
                    addition-block-height: block-height
                }
            )
        )
    )
)

;; Primary function for registering new digital assets
(define-public (register-quantum-asset
        (title-string (string-ascii 64))
        (creator-name (string-ascii 32))
        (duration-units uint)
        (category-type (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-identifier (+ (var-get total-assets-registered) u1)))

        ;; Parameter validation checks
        (asserts! (and (> (len title-string) u0) (< (len title-string) u65)) IDENTIFIER-MALFORMED)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) IDENTIFIER-MALFORMED)
        (asserts! (and (> duration-units u0) (< duration-units u10000)) INVALID-PARAMETER-SIZE)
        (asserts! (and (> (len category-type) u0) (< (len category-type) u33)) IDENTIFIER-MALFORMED)
        (asserts! (validate-all-metadata-tags metadata-tags) IDENTIFIER-MALFORMED)

        ;; Create new asset record in registry
        (map-insert quantum-vault-registry
            {asset-identifier: next-asset-identifier}
            {
                content-title: title-string,
                original-creator: creator-name,
                current-owner: tx-sender,
                content-duration: duration-units,
                creation-timestamp: block-height,
                content-category: category-type,
                metadata-labels: metadata-tags
            }
        )

        ;; Grant default viewing permission to creator
        (map-insert vault-access-controls
            {asset-identifier: next-asset-identifier, authorized-viewer: tx-sender}
            {viewing-permission: true}
        )

        ;; Increment global asset counter
        (var-set total-assets-registered next-asset-identifier)
        (ok next-asset-identifier)
    )
)

;; Function to permanently remove asset from registry
(define-public (deregister-quantum-asset (target-asset-id uint))
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED)))

        ;; Verify asset exists and ownership
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) AUTHENTICATION-FAILURE)

        ;; Remove asset and associated permissions
        (map-delete quantum-vault-registry {asset-identifier: target-asset-id})
        (map-delete vault-access-controls {asset-identifier: target-asset-id, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Transfer asset ownership to different principal
(define-public (execute-ownership-transfer (target-asset-id uint) (recipient-principal principal))
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED)))

        ;; Validation of transfer prerequisites
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) AUTHENTICATION-FAILURE)

        ;; Execute ownership change
        (map-set quantum-vault-registry
            {asset-identifier: target-asset-id}
            (merge asset-record {current-owner: recipient-principal})
        )
        (ok true)
    )
)

;; Modify existing asset metadata and properties
(define-public (modify-asset-properties 
        (target-asset-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED)))

        ;; Ownership and parameter validation
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) IDENTIFIER-MALFORMED)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) INVALID-PARAMETER-SIZE)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) IDENTIFIER-MALFORMED)
        (asserts! (validate-all-metadata-tags updated-tags) IDENTIFIER-MALFORMED)

        ;; Apply updates to asset record
        (map-set quantum-vault-registry
            {asset-identifier: target-asset-id}
            (merge asset-record {
                content-title: updated-title,
                content-duration: updated-duration,
                content-category: updated-category,
                metadata-labels: updated-tags
            })
        )
        (ok true)
    )
)

;; Add asset to user's personal library collection
(define-public (include-in-personal-library 
        (library-number uint)
        (target-asset-id uint)
    )
    (let
        ((library-record (unwrap! (map-get? personal-library-registry {library-owner: tx-sender, library-number: library-number}) RESOURCE-NOT-LOCATED))
         (asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED))
         (access-permissions (default-to {viewing-permission: false} (map-get? vault-access-controls {asset-identifier: target-asset-id, authorized-viewer: tx-sender}))))

        ;; Verify prerequisites for library addition
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get viewing-permission access-permissions)
                  ) 
                UNAUTHORIZED-OPERATION)

        ;; Prevent duplicate entries in library
        (asserts! (is-none (map-get? library-asset-collection {library-owner: tx-sender, library-number: library-number, asset-identifier: target-asset-id})) 
                 ENTRY-ALREADY-EXISTS)

        (ok true)
    )
)

;; Grant viewing access to another user
(define-public (authorize-asset-access 
        (target-asset-id uint)
        (recipient-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED)))

        ;; Validate authorization prerequisites
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender recipient-user)) IDENTIFIER-MALFORMED)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? vault-access-controls {asset-identifier: target-asset-id, authorized-viewer: recipient-user})) 
                 ENTRY-ALREADY-EXISTS)

        ;; Create access permission entry
        (map-insert vault-access-controls
            {asset-identifier: target-asset-id, authorized-viewer: recipient-user}
            {viewing-permission: true}
        )

        ;; Document permission grant in history
        (map-insert access-permission-log
            {asset-identifier: target-asset-id, permission-grantor: tx-sender, permission-recipient: recipient-user}
            {
                permission-grant-block: block-height,
                permission-revoke-block: u0,
                current-access-status: true
            }
        )

        (ok true)
    )
)

;; Revoke previously granted viewing access
(define-public (revoke-asset-authorization 
        (target-asset-id uint)
        (target-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED))
         (permission-record (unwrap! (map-get? access-permission-log {asset-identifier: target-asset-id, permission-grantor: tx-sender, permission-recipient: target-user}) RESOURCE-NOT-LOCATED)))

        ;; Validate revocation prerequisites
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) AUTHENTICATION-FAILURE)
        (asserts! (get current-access-status permission-record) UNAUTHORIZED-OPERATION)

        (ok true)
    )
)

;; Submit community feedback and rating for asset
(define-public (provide-community-feedback 
        (target-asset-id uint)
        (numerical-score uint)
        (written-review (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? quantum-vault-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED))
         (user-permissions (default-to {viewing-permission: false} (map-get? vault-access-controls {asset-identifier: target-asset-id, authorized-viewer: tx-sender})))
         (prior-feedback (map-get? community-feedback-registry {asset-identifier: target-asset-id, feedback-author: tx-sender})))

        ;; Validate feedback submission requirements
        (asserts! (verify-asset-exists target-asset-id) RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get viewing-permission user-permissions)
                  ) 
                UNAUTHORIZED-OPERATION)
        (asserts! (and (>= numerical-score u1) (<= numerical-score u5)) IDENTIFIER-MALFORMED)

        ;; Validate review text length when provided
        (if (is-some written-review)
            (asserts! (and 
                        (> (len (default-to "" written-review)) u0) 
                        (< (len (default-to "" written-review)) u257)
                      ) 
                    IDENTIFIER-MALFORMED)
            true
        )

        ;; Update existing feedback or create new entry
        (if (is-some prior-feedback)
            ;; Modify existing feedback record
            (map-set community-feedback-registry
                {asset-identifier: target-asset-id, feedback-author: tx-sender}
                {
                    numerical-rating: numerical-score,
                    written-commentary: written-review,
                    feedback-update-block: block-height,
                    initial-feedback-block: (get initial-feedback-block (unwrap! prior-feedback RESOURCE-NOT-LOCATED))
                }
            )
            ;; Insert new feedback record
            (map-insert community-feedback-registry
                {asset-identifier: target-asset-id, feedback-author: tx-sender}
                {
                    numerical-rating: numerical-score,
                    written-commentary: written-review,
                    feedback-update-block: block-height,
                    initial-feedback-block: block-height
                }
            )
        )

        ;; Update statistical summary for asset
        (match (map-get? feedback-statistical-summary {asset-identifier: target-asset-id})
            current-stats (map-set feedback-statistical-summary
                {asset-identifier: target-asset-id}
                (merge current-stats {
                    total-feedback-count: (if (is-some prior-feedback) 
                                              (get total-feedback-count current-stats) 
                                              (+ (get total-feedback-count current-stats) u1)),
                    most-recent-feedback-block: block-height
                })
            )
            (map-insert feedback-statistical-summary
                {asset-identifier: target-asset-id}
                {
                    total-feedback-count: u1,
                    most-recent-feedback-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establish new themed collection with initial assets
(define-public (establish-asset-collection
        (collection-title (string-ascii 64))
        (collection-overview (string-ascii 256))
        (collection-genre (string-ascii 32))
        (founding-assets (list 20 uint))
        (enable-collaboration bool)
    )
    (let
        ((next-collection-identifier (+ (var-get active-collection-count) u1))
         (verified-assets (filter verify-asset-exists founding-assets)))

        ;; Parameter validation for collection creation
        (asserts! (and (> (len collection-title) u0) (< (len collection-title) u65)) IDENTIFIER-MALFORMED)
        (asserts! (and (> (len collection-overview) u0) (< (len collection-overview) u257)) IDENTIFIER-MALFORMED)
        (asserts! (and (> (len collection-genre) u0) (< (len collection-genre) u33)) IDENTIFIER-MALFORMED)

        ;; Register collection creator as founding member
        (map-insert collection-member-registry
            {collection-identifier: next-collection-identifier, member-principal: tx-sender}
            {
                membership-status: true,
                join-block-height: block-height,
                creator-privileges: true
            }
        )

        ;; Process and add verified assets to collection
        (map execute-collection-asset-addition (map format-asset-for-batch verified-assets))

        ;; Increment collection counter
        (var-set active-collection-count next-collection-identifier)

        (ok next-collection-identifier)
    )
)

