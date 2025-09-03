;; Harmonic Vault Protocol: Distributed Audio Asset Orchestration Platform
;; 
;; Facilitates decentralized management of audio asset repositories
;; Enables registration of audio works, permission delegation, and curation workflows
;; Implemented using Clarity for transparent and immutable audio asset governance

;; ------------------------------------------------------------
;; Protocol Error Response Codes
;; ------------------------------------------------------------
(define-constant VAULT-ADMIN-PRINCIPAL tx-sender)  
(define-constant RESPONSE-DURATION-BOUNDS-VIOLATED (err u304)) 
(define-constant RESPONSE-UNAUTHORIZED-OPERATION (err u305)) 
(define-constant RESPONSE-ACCESS-DENIED (err u306)) 
(define-constant RESPONSE-ADMIN-PRIVILEGES-REQUIRED (err u307)) 
(define-constant RESPONSE-FORBIDDEN-ACTION (err u308))    
(define-constant RESPONSE-UNKNOWN-ASSET (err u301))  
(define-constant RESPONSE-DUPLICATE-ASSET (err u302))   
(define-constant RESPONSE-MALFORMED-IDENTIFIER (err u303))   

;; ------------------------------------------------------------
;; Global State Tracking Variables
;; ------------------------------------------------------------
(define-data-var vault-item-counter uint u0)   
(define-data-var orchestra-counter uint u0)      

;; ------------------------------------------------------------
;; Core Data Architecture Maps
;; ------------------------------------------------------------

;; Orchestra membership tracking
(define-map orchestra-membership
    {group-uid: uint, member: principal}  
    {
        participation-active: bool,    
        enrollment-block: uint,     
        leadership-role: bool         
    }
)

;; Orchestra catalog entries
(define-map orchestra-catalog
    {group-uid: uint, vault-item: uint}  
    {
        curator: principal,     
        catalog-block: uint    
    }
)

;; Primary vault asset registry
(define-map vault-asset-registry
    {uid: uint}  
    {
        title: (string-ascii 64),           
        artist: (string-ascii 32),       
        owner: principal,          
        duration: uint,              
        creation-block: uint,          
        genre: (string-ascii 32),       
        metadata-tags: (list 8 (string-ascii 24))  
    }
)

;; Orchestra group definitions
(define-map orchestra-groups
    {uid: uint}  
    {
        name: (string-ascii 64),           
        about: (string-ascii 256),    
        creator: principal,                 
        theme: (string-ascii 32),           
        genesis-block: uint,           
        update-block: uint,       
        item-count: uint,            
        open-collaboration: bool          
    }
)

;; Permission matrix for vault access
(define-map vault-permissions
    {asset-uid: uint, accessor: principal}  
    {permitted: bool}  
)

;; Personal curation tracking
(define-map curator-state
    {curator: principal}  
    {active-collection-uid: uint}  
)

;; Personal collection definitions
(define-map personal-collections
    {curator: principal, collection-uid: uint}  
    {
        label: (string-ascii 64),           
        description: (string-ascii 128),        
        genesis-block: uint,           
        last-modified-block: uint,       
        asset-count: uint,            
        public-visibility: bool           
    }
)

;; Collection membership tracking
(define-map collection-membership
    {curator: principal, collection-uid: uint, asset-uid: uint}  
    {
        inclusion-block: uint,  
        ordering-index: uint    
    }
)

;; Permission delegation history
(define-map delegation-log
    {asset-uid: uint, delegator: principal, delegate: principal}  
    {
        delegation-block: uint,     
        revocation-block: uint, 
        currently-active: bool      
    }
)

;; User evaluation system
(define-map user-evaluations
    {asset-uid: uint, reviewer: principal}  
    {
        rating: uint,                           
        review-text: (optional (string-ascii 256)),  
        latest-update-block: uint,                
        first-review-block: uint     
    }
)

;; Evaluation metrics aggregation
(define-map evaluation-metrics
    {asset-uid: uint}  
    {
        total-reviews: uint,       
        most-recent-review-block: uint  
    }
)

;; ------------------------------------------------------------
;; Internal Validation and Helper Functions
;; ------------------------------------------------------------

;; Confirms existence of vault asset
(define-private (vault-asset-exists (asset-uid uint))
    (is-some (map-get? vault-asset-registry {uid: asset-uid}))
)

;; Validates ownership permissions for vault asset
(define-private (verify-asset-ownership (asset-uid uint) (claimant principal))
    (match (map-get? vault-asset-registry {uid: asset-uid})
        asset-record (is-eq (get owner asset-record) claimant)
        false
    )
)

;; Extracts duration value from vault asset
(define-private (extract-asset-duration (asset-uid uint))
    (default-to u0 
        (get duration 
            (map-get? vault-asset-registry {uid: asset-uid})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-single-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-tag-collection (tags (list 8 (string-ascii 24))))
    (and
        (> (len tags) u0)
        (<= (len tags) u8)
        (is-eq (len (filter validate-single-tag tags)) (len tags))
    )
)

;; Retrieves most recent collection identifier for curator
(define-private (fetch-current-collection-uid (curator principal))
    (get active-collection-uid (default-to {active-collection-uid: u0} 
        (map-get? curator-state {curator: curator})))
)

;; Transforms asset identifier for batch processing
(define-private (transform-asset-uid (asset-uid uint))
    {asset-uid: asset-uid}
)

;; Integrates asset into orchestra during batch operations
(define-private (orchestrate-asset-integration (asset-record {asset-uid: uint}))
    (let
        ((target-asset-uid (get asset-uid asset-record)))
        (and 
            (vault-asset-exists target-asset-uid)
            (map-insert orchestra-catalog
                {group-uid: (var-get orchestra-counter), vault-item: target-asset-uid}
                {
                    curator: tx-sender,
                    catalog-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Primary Protocol Interface Functions
;; ------------------------------------------------------------

;; Establishes new orchestra collective
(define-public (orchestrate-new-collective
        (collective-name (string-ascii 64))
        (collective-about (string-ascii 256))
        (collective-theme (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((fresh-orchestra-uid (+ (var-get orchestra-counter) u1))
         (verified-assets (filter vault-asset-exists founding-assets)))

        ;; Input boundary validation
        (asserts! (and (> (len collective-name) u0) (< (len collective-name) u65)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> (len collective-about) u0) (< (len collective-about) u257)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> (len collective-theme) u0) (< (len collective-theme) u33)) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Establish orchestra membership for founder
        (map-insert orchestra-membership
            {group-uid: fresh-orchestra-uid, member: tx-sender}
            {
                participation-active: true,
                enrollment-block: block-height,
                leadership-role: true
            }
        )

        ;; Integrate verified assets into orchestra
        (map orchestrate-asset-integration (map transform-asset-uid verified-assets))
        ;; Increment global orchestra counter
        (var-set orchestra-counter fresh-orchestra-uid)

        (ok fresh-orchestra-uid)
    )
)

;; Evaluates and records user assessment of vault asset
(define-public (record-vault-assessment 
        (target-asset-uid uint)
        (assessment-score uint)
        (assessment-notes (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET))
         (accessor-permission (default-to {permitted: false} (map-get? vault-permissions {asset-uid: target-asset-uid, accessor: tx-sender})))
         (prior-assessment (map-get? user-evaluations {asset-uid: target-asset-uid, reviewer: tx-sender})))

        ;; Authorization verification
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (or 
                    (is-eq (get owner asset-record) tx-sender)
                    (get permitted accessor-permission)
                  ) 
                RESPONSE-ACCESS-DENIED)
        (asserts! (and (>= assessment-score u1) (<= assessment-score u5)) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Assessment notes validation when provided
        (if (is-some assessment-notes)
            (asserts! (and 
                        (> (len (default-to "" assessment-notes)) u0) 
                        (< (len (default-to "" assessment-notes)) u257)
                      ) 
                    RESPONSE-MALFORMED-IDENTIFIER)
            true
        )

        ;; Update or create assessment record
        (if (is-some prior-assessment)
            ;; Modify existing assessment
            (map-set user-evaluations
                {asset-uid: target-asset-uid, reviewer: tx-sender}
                {
                    rating: assessment-score,
                    review-text: assessment-notes,
                    latest-update-block: block-height,
                    first-review-block: (get first-review-block (unwrap! prior-assessment RESPONSE-UNKNOWN-ASSET))
                }
            )
            ;; Register new assessment
            (map-insert user-evaluations
                {asset-uid: target-asset-uid, reviewer: tx-sender}
                {
                    rating: assessment-score,
                    review-text: assessment-notes,
                    latest-update-block: block-height,
                    first-review-block: block-height
                }
            )
        )

        ;; Refresh evaluation metrics
        (match (map-get? evaluation-metrics {asset-uid: target-asset-uid})
            current-metrics (map-set evaluation-metrics
                {asset-uid: target-asset-uid}
                (merge current-metrics {
                    total-reviews: (if (is-some prior-assessment) 
                                      (get total-reviews current-metrics) 
                                      (+ (get total-reviews current-metrics) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert evaluation-metrics
                {asset-uid: target-asset-uid}
                {
                    total-reviews: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Withdraws previously granted vault access
(define-public (withdraw-vault-permission 
        (target-asset-uid uint)
        (target-delegate principal)
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET))
         (delegation-record (unwrap! (map-get? delegation-log {asset-uid: target-asset-uid, delegator: tx-sender, delegate: target-delegate}) RESPONSE-UNKNOWN-ASSET)))

        ;; Ownership and delegation verification
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (is-eq (get owner asset-record) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (get currently-active delegation-record) RESPONSE-ACCESS-DENIED)
        (ok true)
    )
)

;; Delegates vault access permissions to specified principal
(define-public (delegate-vault-permission 
        (target-asset-uid uint)
        (target-delegate principal)
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET)))

        ;; Authorization and duplicate validation
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (is-eq (get owner asset-record) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (not (is-eq tx-sender target-delegate)) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Prevent duplicate delegations
        (asserts! (is-none (map-get? vault-permissions {asset-uid: target-asset-uid, accessor: target-delegate})) 
                 RESPONSE-DUPLICATE-ASSET)

        ;; Establish permission delegation
        (map-insert vault-permissions
            {asset-uid: target-asset-uid, accessor: target-delegate}
            {permitted: true}
        )

        ;; Log delegation transaction
        (map-insert delegation-log
            {asset-uid: target-asset-uid, delegator: tx-sender, delegate: target-delegate}
            {
                delegation-block: block-height,
                revocation-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Incorporates vault asset into personal curation
(define-public (incorporate-into-curation 
        (curation-uid uint)
        (target-asset-uid uint)
    )
    (let
        ((curation-record (unwrap! (map-get? personal-collections {curator: tx-sender, collection-uid: curation-uid}) RESPONSE-UNKNOWN-ASSET))
         (asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET))
         (accessor-rights (default-to {permitted: false} (map-get? vault-permissions {asset-uid: target-asset-uid, accessor: tx-sender}))))

        ;; Asset existence and access validation
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (or 
                    (is-eq (get owner asset-record) tx-sender)
                    (get permitted accessor-rights)
                  ) 
                RESPONSE-ACCESS-DENIED)

        ;; Prevent duplicate inclusions
        (asserts! (is-none (map-get? collection-membership {curator: tx-sender, collection-uid: curation-uid, asset-uid: target-asset-uid})) 
                 RESPONSE-DUPLICATE-ASSET)
        (ok true)
    )
)

;; Modifies existing vault asset properties
(define-public (modify-vault-asset-properties 
        (target-asset-uid uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET)))

        ;; Ownership and input validation
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (is-eq (get owner asset-record) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) RESPONSE-DURATION-BOUNDS-VIOLATED)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (validate-tag-collection updated-metadata) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Apply modifications to asset record
        (map-set vault-asset-registry
            {uid: target-asset-uid}
            (merge asset-record {
                title: updated-title,
                duration: updated-duration,
                genre: updated-genre,
                metadata-tags: updated-metadata
            })
        )
        (ok true)
    )
)

;; Transfers vault asset ownership to new principal
(define-public (transfer-vault-ownership (target-asset-uid uint) (recipient-principal principal))
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET)))

        ;; Ownership validation
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (is-eq (get owner asset-record) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)

        ;; Execute ownership transfer
        (map-set vault-asset-registry
            {uid: target-asset-uid}
            (merge asset-record {owner: recipient-principal})
        )

        (ok true)
    )
)

;; Removes vault asset from system registry
(define-public (expunge-vault-asset (target-asset-uid uint))
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {uid: target-asset-uid}) RESPONSE-UNKNOWN-ASSET)))

        ;; Ownership verification
        (asserts! (vault-asset-exists target-asset-uid) RESPONSE-UNKNOWN-ASSET)
        (asserts! (is-eq (get owner asset-record) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)

        ;; Execute asset removal
        (map-delete vault-asset-registry {uid: target-asset-uid})
        (map-delete vault-permissions {asset-uid: target-asset-uid, accessor: tx-sender})
        (ok true)
    )
)

;; Establishes new vault asset entry
(define-public (establish-vault-entry 
        (asset-title (string-ascii 64))
        (creator-name (string-ascii 32))
        (playback-duration uint)
        (genre-classification (string-ascii 32))
        (metadata-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-asset-uid (+ (var-get vault-item-counter) u1)))

        ;; Comprehensive input validation
        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> (len creator-name) u0) (< (len creator-name) u33)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> playback-duration u0) (< playback-duration u10000)) RESPONSE-DURATION-BOUNDS-VIOLATED)
        (asserts! (and (> (len genre-classification) u0) (< (len genre-classification) u33)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (validate-tag-collection metadata-descriptors) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Register asset in primary vault
        (map-insert vault-asset-registry
            {uid: fresh-asset-uid}
            {
                title: asset-title,
                artist: creator-name,
                owner: tx-sender,
                duration: playback-duration,
                creation-block: block-height,
                genre: genre-classification,
                metadata-tags: metadata-descriptors
            }
        )

        ;; Grant foundational access rights
        (map-insert vault-permissions
            {asset-uid: fresh-asset-uid, accessor: tx-sender}
            {permitted: true}
        )

        ;; Update global asset counter
        (var-set vault-item-counter fresh-asset-uid)
        (ok fresh-asset-uid)
    )
)

;; Establishes new personal curation collection
(define-public (establish-personal-curation 
        (curation-label (string-ascii 64))
        (curation-description (string-ascii 128))
        (visibility-public bool)
    )
    (let
        ((fresh-curation-uid (+ (fetch-current-collection-uid tx-sender) u1)))

        ;; Input format validation
        (asserts! (and (> (len curation-label) u0) (< (len curation-label) u65)) RESPONSE-MALFORMED-IDENTIFIER)
        (asserts! (and (> (len curation-description) u0) (< (len curation-description) u129)) RESPONSE-MALFORMED-IDENTIFIER)

        ;; Update curator state tracking
        (map-set curator-state
            {curator: tx-sender}
            {active-collection-uid: fresh-curation-uid}
        )

        (ok fresh-curation-uid)
    )
)

;; ------------------------------------------------------------
;; Extended System Read-Only Functions
;; ------------------------------------------------------------

;; Retrieves comprehensive vault asset information
(define-read-only (fetch-vault-asset-details (target-asset-uid uint))
    (map-get? vault-asset-registry {uid: target-asset-uid})
)

;; Checks permission status for asset access
(define-read-only (verify-access-permission (target-asset-uid uint) (accessor principal))
    (default-to {permitted: false} 
        (map-get? vault-permissions {asset-uid: target-asset-uid, accessor: accessor}))
)

;; Retrieves orchestra group information
(define-read-only (fetch-orchestra-details (orchestra-uid uint))
    (map-get? orchestra-groups {uid: orchestra-uid})
)

;; Checks orchestra membership status
(define-read-only (verify-orchestra-membership (orchestra-uid uint) (member principal))
    (default-to {participation-active: false, enrollment-block: u0, leadership-role: false} 
        (map-get? orchestra-membership {group-uid: orchestra-uid, member: member}))
)

;; Retrieves personal collection details
(define-read-only (fetch-curation-details (curator principal) (curation-uid uint))
    (map-get? personal-collections {curator: curator, collection-uid: curation-uid})
)

;; Fetches user evaluation for specific asset
(define-read-only (fetch-user-assessment (target-asset-uid uint) (reviewer principal))
    (map-get? user-evaluations {asset-uid: target-asset-uid, reviewer: reviewer})
)

;; Retrieves aggregated evaluation statistics
(define-read-only (fetch-evaluation-statistics (target-asset-uid uint))
    (map-get? evaluation-metrics {asset-uid: target-asset-uid})
)

;; Returns current vault registry size
(define-read-only (get-vault-registry-size)
    (var-get vault-item-counter)
)

;; Returns current orchestra registry size
(define-read-only (get-orchestra-registry-size)
    (var-get orchestra-counter)
)

;; Retrieves delegation history between principals
(define-read-only (fetch-delegation-history (target-asset-uid uint) (delegator principal) (delegate principal))
    (map-get? delegation-log {asset-uid: target-asset-uid, delegator: delegator, delegate: delegate})
)

;; Checks collection membership for asset
(define-read-only (verify-collection-membership (curator principal) (curation-uid uint) (target-asset-uid uint))
    (map-get? collection-membership {curator: curator, collection-uid: curation-uid, asset-uid: target-asset-uid})
)

;; Retrieves orchestra catalog entry
(define-read-only (fetch-orchestra-catalog-entry (orchestra-uid uint) (target-asset-uid uint))
    (map-get? orchestra-catalog {group-uid: orchestra-uid, vault-item: target-asset-uid})
)

;; Returns current curator state
(define-read-only (fetch-curator-state (curator principal))
    (map-get? curator-state {curator: curator})
)

;; Administrative function to verify system administrator
(define-read-only (verify-system-administrator (claimant principal))
    (is-eq claimant VAULT-ADMIN-PRINCIPAL)
)

;; Validates asset ownership for external verification
(define-read-only (validate-external-ownership (target-asset-uid uint) (claimant principal))
    (verify-asset-ownership target-asset-uid claimant)
)

;; Checks asset existence for external validation
(define-read-only (validate-external-asset-existence (target-asset-uid uint))
    (vault-asset-exists target-asset-uid)
)

