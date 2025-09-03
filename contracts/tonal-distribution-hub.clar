;; Tonal Distribution Hub: Distributed Audio Asset Management Infrastructure
;; 
;; This protocol enables decentralized management of audio assets through blockchain technology
;; Facilitates registration of audio works, rights management, and community-driven collections
;; Implemented in Clarity for secure and transparent audio asset ecosystem


;; ------------------------------------------------------------
;; System Error Constants Configuration
;; ------------------------------------------------------------
(define-constant ERR-DURATION-BOUNDS-EXCEEDED (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS-ATTEMPT (err u305)) 
(define-constant ERR-ACCESS-REQUEST-DENIED (err u306))
(define-constant ERR-SYSTEM-ADMIN-PRIVILEGES-REQUIRED (err u307))
(define-constant ERR-OPERATION-POLICY-VIOLATION (err u308))
(define-constant ERR-RESOURCE-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-RESOURCE-CONFLICT (err u302))
(define-constant ERR-IDENTIFIER-VALIDATION-FAILED (err u303))
(define-constant VAULT-PROTOCOL-ADMIN tx-sender)

;; ------------------------------------------------------------
;; Global State Tracking Variables
;; ------------------------------------------------------------
(define-data-var total-registered-tracks uint u0)
(define-data-var total-active-playlists uint u0)

;; ------------------------------------------------------------
;; Primary Data Structure Mappings
;; ------------------------------------------------------------

;; Core audio track registry with comprehensive metadata
(define-map track-metadata-registry
    {track-uid: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        ownership-principal: principal,
        duration-in-seconds: uint,
        registration-block-height: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Access control system for track permissions
(define-map track-access-control
    {track-reference: uint, authorized-principal: principal}
    {permission-granted: bool}
)

;; User collection management system
(define-map user-collection-metadata
    {collection-owner: principal, collection-uid: uint}
    {
        collection-name: (string-ascii 64),
        collection-description: (string-ascii 128),
        created-at-block: uint,
        last-modified-block: uint,
        total-track-count: uint,
        public-visibility: bool
    }
)

;; Collection membership tracking
(define-map collection-track-membership
    {collection-owner: principal, collection-uid: uint, track-reference: uint}
    {
        added-at-block: uint,
        position-index: uint
    }
)

;; User collection counter management
(define-map collection-counter-registry
    {owner-principal: principal}
    {highest-collection-id: uint}
)

;; Community playlist system
(define-map community-playlist-registry
    {playlist-uid: uint}
    {
        playlist-name: (string-ascii 64),
        playlist-summary: (string-ascii 256),
        creator-principal: principal,
        musical-style: (string-ascii 32),
        genesis-block: uint,
        last-update-block: uint,
        included-tracks-count: uint,
        collaboration-enabled: bool
    }
)

;; Playlist contributor management
(define-map playlist-contributor-registry
    {playlist-reference: uint, contributor-principal: principal}
    {
        active-contributor: bool,
        joined-at-block: uint,
        is-original-creator: bool
    }
)

;; Playlist track inclusions
(define-map playlist-track-inclusions
    {playlist-reference: uint, track-reference: uint}
    {
        added-by-principal: principal,
        inclusion-block: uint
    }
)

;; Permission grant tracking system
(define-map permission-audit-trail
    {track-reference: uint, grantor-principal: principal, grantee-principal: principal}
    {
        permission-granted-block: uint,
        permission-revoked-block: uint,
        current-permission-status: bool
    }
)

;; User rating and review system
(define-map track-evaluation-registry
    {track-reference: uint, reviewer-principal: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-update-block: uint,
        initial-review-block: uint
    }
)

;; Aggregated rating statistics
(define-map track-rating-aggregates
    {track-reference: uint}
    {
        total-review-count: uint,
        most-recent-review-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Validation Functions
;; ------------------------------------------------------------

;; Validates track existence in registry
(define-private (validate-track-exists (track-reference uint))
    (is-some (map-get? track-metadata-registry {track-uid: track-reference}))
)

;; Validates ownership privileges for track
(define-private (validate-ownership-rights (track-reference uint) (claiming-principal principal))
    (match (map-get? track-metadata-registry {track-uid: track-reference})
        track-info (is-eq (get ownership-principal track-info) claiming-principal)
        false
    )
)

;; Retrieves track duration from registry
(define-private (fetch-track-duration (track-reference uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? track-metadata-registry {track-uid: track-reference})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag-value (string-ascii 24)))
    (and 
        (> (len tag-value) u0)
        (< (len tag-value) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-metadata-collection (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-metadata-tag tag-collection)) (len tag-collection))
    )
)

;; Retrieves most recent collection identifier for user
(define-private (fetch-latest-collection-id (owner-principal principal))
    (get highest-collection-id (default-to {highest-collection-id: u0} 
        (map-get? collection-counter-registry {owner-principal: owner-principal})))
)

;; Prepares track reference for batch processing
(define-private (format-track-reference (track-reference uint))
    {track-reference: track-reference}
)

;; Processes track inclusion in playlist during batch operations
(define-private (process-playlist-track-inclusion (track-data {track-reference: uint}))
    (let
        ((track-reference (get track-reference track-data)))
        (and 
            (validate-track-exists track-reference)
            (map-insert playlist-track-inclusions
                {playlist-reference: (var-get total-active-playlists), track-reference: track-reference}
                {
                    added-by-principal: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions
;; ------------------------------------------------------------

;; Registers new audio track in the vault system
(define-public (register-audio-track 
        (track-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (duration-seconds uint)
        (genre-category (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-track-id (+ (var-get total-registered-tracks) u1)))

        ;; Input parameter validation
        (asserts! (and (> (len track-title) u0) (< (len track-title) u65)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (and (> duration-seconds u0) (< duration-seconds u10000)) ERR-DURATION-BOUNDS-EXCEEDED)
        (asserts! (and (> (len genre-category) u0) (< (len genre-category) u33)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (validate-metadata-collection metadata-tags) ERR-IDENTIFIER-VALIDATION-FAILED)

        ;; Store track metadata in registry
        (map-insert track-metadata-registry
            {track-uid: next-track-id}
            {
                track-title: track-title,
                artist-name: artist-name,
                ownership-principal: tx-sender,
                duration-in-seconds: duration-seconds,
                registration-block-height: block-height,
                genre-classification: genre-category,
                metadata-tags: metadata-tags
            }
        )

        ;; Grant initial access to track owner
        (map-insert track-access-control
            {track-reference: next-track-id, authorized-principal: tx-sender}
            {permission-granted: true}
        )

        ;; Update global track counter
        (var-set total-registered-tracks next-track-id)
        (ok next-track-id)
    )
)

;; Removes track from vault registry
(define-public (unregister-audio-track (track-reference uint))
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND)))

        ;; Verify track exists and ownership
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-info) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)

        ;; Remove track and associated permissions
        (map-delete track-metadata-registry {track-uid: track-reference})
        (map-delete track-access-control {track-reference: track-reference, authorized-principal: tx-sender})
        (ok true)
    )
)

;; Modifies existing track metadata information
(define-public (modify-track-metadata 
        (track-reference uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND)))

        ;; Verify track exists and ownership
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-info) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERR-DURATION-BOUNDS-EXCEEDED)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (validate-metadata-collection updated-tags) ERR-IDENTIFIER-VALIDATION-FAILED)

        ;; Apply metadata updates
        (map-set track-metadata-registry
            {track-uid: track-reference}
            (merge track-info {
                track-title: updated-title,
                duration-in-seconds: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-tags
            })
        )
        (ok true)
    )
)

;; Transfers track ownership to different principal
(define-public (transfer-track-ownership (track-reference uint) (recipient-principal principal))
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND)))

        ;; Verify track exists and current ownership
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-info) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)

        ;; Execute ownership transfer
        (map-set track-metadata-registry
            {track-uid: track-reference}
            (merge track-info {ownership-principal: recipient-principal})
        )
        (ok true)
    )
)

;; Authorizes access permissions for specific track
(define-public (authorize-track-access 
        (track-reference uint)
        (grantee-principal principal)
    )
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND)))

        ;; Verify track exists, ownership, and prevent self-granting
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-info) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
        (asserts! (not (is-eq tx-sender grantee-principal)) ERR-IDENTIFIER-VALIDATION-FAILED)

        ;; Prevent duplicate permission grants
        (asserts! (is-none (map-get? track-access-control {track-reference: track-reference, authorized-principal: grantee-principal})) 
                 ERR-DUPLICATE-RESOURCE-CONFLICT)

        ;; Create permission record
        (map-insert track-access-control
            {track-reference: track-reference, authorized-principal: grantee-principal}
            {permission-granted: true}
        )

        ;; Document permission grant in audit trail
        (map-insert permission-audit-trail
            {track-reference: track-reference, grantor-principal: tx-sender, grantee-principal: grantee-principal}
            {
                permission-granted-block: block-height,
                permission-revoked-block: u0,
                current-permission-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted track access permissions
(define-public (revoke-track-access 
        (track-reference uint)
        (target-principal principal)
    )
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND))
         (permission-record (unwrap! (map-get? permission-audit-trail {track-reference: track-reference, grantor-principal: tx-sender, grantee-principal: target-principal}) ERR-RESOURCE-NOT-FOUND)))

        ;; Verify track exists, ownership, and active permissions
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (is-eq (get ownership-principal track-info) tx-sender) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
        (asserts! (get current-permission-status permission-record) ERR-ACCESS-REQUEST-DENIED)

        (ok true)
    )
)

;; Includes track in user's personal collection
(define-public (include-in-personal-collection 
        (collection-reference uint)
        (track-reference uint)
    )
    (let
        ((collection-info (unwrap! (map-get? user-collection-metadata {collection-owner: tx-sender, collection-uid: collection-reference}) ERR-RESOURCE-NOT-FOUND))
         (track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND))
         (user-access-status (default-to {permission-granted: false} (map-get? track-access-control {track-reference: track-reference, authorized-principal: tx-sender}))))

        ;; Verify track exists and user has access
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal track-info) tx-sender)
                    (get permission-granted user-access-status)
                  ) 
                ERR-ACCESS-REQUEST-DENIED)

        ;; Prevent duplicate additions to collection
        (asserts! (is-none (map-get? collection-track-membership {collection-owner: tx-sender, collection-uid: collection-reference, track-reference: track-reference})) 
                 ERR-DUPLICATE-RESOURCE-CONFLICT)

        (ok true)
    )
)

;; Records user evaluation and feedback for tracks
(define-public (record-track-evaluation 
        (track-reference uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((track-info (unwrap! (map-get? track-metadata-registry {track-uid: track-reference}) ERR-RESOURCE-NOT-FOUND))
         (user-access-status (default-to {permission-granted: false} (map-get? track-access-control {track-reference: track-reference, authorized-principal: tx-sender})))
         (previous-evaluation (map-get? track-evaluation-registry {track-reference: track-reference, reviewer-principal: tx-sender})))

        ;; Verify track exists and user has access
        (asserts! (validate-track-exists track-reference) ERR-RESOURCE-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-principal track-info) tx-sender)
                    (get permission-granted user-access-status)
                  ) 
                ERR-ACCESS-REQUEST-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-IDENTIFIER-VALIDATION-FAILED)

        ;; Validate commentary if provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    ERR-IDENTIFIER-VALIDATION-FAILED)
            true
        )

        ;; Process evaluation record
        (if (is-some previous-evaluation)
            ;; Update existing evaluation
            (map-set track-evaluation-registry
                {track-reference: track-reference, reviewer-principal: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    initial-review-block: (get initial-review-block (unwrap! previous-evaluation ERR-RESOURCE-NOT-FOUND))
                }
            )
            ;; Create new evaluation record
            (map-insert track-evaluation-registry
                {track-reference: track-reference, reviewer-principal: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    last-update-block: block-height,
                    initial-review-block: block-height
                }
            )
        )

        ;; Update aggregate rating statistics
        (match (map-get? track-rating-aggregates {track-reference: track-reference})
            current-stats (map-set track-rating-aggregates
                {track-reference: track-reference}
                (merge current-stats {
                    total-review-count: (if (is-some previous-evaluation) 
                                      (get total-review-count current-stats) 
                                      (+ (get total-review-count current-stats) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert track-rating-aggregates
                {track-reference: track-reference}
                {
                    total-review-count: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Creates collaborative community playlist
(define-public (create-community-playlist
        (playlist-name (string-ascii 64))
        (playlist-summary (string-ascii 256))
        (musical-style (string-ascii 32))
        (initial-track-list (list 20 uint))
        (enable-collaboration bool)
    )
    (let
        ((next-playlist-id (+ (var-get total-active-playlists) u1))
         (verified-tracks (filter validate-track-exists initial-track-list)))

        ;; Validate input parameters
        (asserts! (and (> (len playlist-name) u0) (< (len playlist-name) u65)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (and (> (len playlist-summary) u0) (< (len playlist-summary) u257)) ERR-IDENTIFIER-VALIDATION-FAILED)
        (asserts! (and (> (len musical-style) u0) (< (len musical-style) u33)) ERR-IDENTIFIER-VALIDATION-FAILED)

        ;; Register playlist creator as contributor
        (map-insert playlist-contributor-registry
            {playlist-reference: next-playlist-id, contributor-principal: tx-sender}
            {
                active-contributor: true,
                joined-at-block: block-height,
                is-original-creator: true
            }
        )

        ;; Process verified tracks for playlist inclusion
        (map process-playlist-track-inclusion (map format-track-reference verified-tracks))

        ;; Update global playlist counter
        (var-set total-active-playlists next-playlist-id)

        (ok next-playlist-id)
    )
)

