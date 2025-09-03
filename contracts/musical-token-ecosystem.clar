;; Musical Token Ecosystem: Decentralized Audio Asset Distribution Framework
;;
;; Implements a comprehensive blockchain-based system for audio content management
;; Enables creators to tokenize their works and manage distribution rights
;; Supports community-driven curation and collaborative playlist creation

;; Global system tracking variables
(define-data-var total-registered-tracks uint u0)
(define-data-var total-active-playlists uint u0)

;; Primary system administrator designation
(define-constant SYSTEM-ADMIN tx-sender)

;; System response codes for various operational states
(define-constant RESP-DURATION-INVALID (err u304))
(define-constant RESP-ACCESS-DENIED (err u305))
(define-constant RESP-PERMISSION-INVALID (err u306))
(define-constant RESP-ADMIN-ONLY (err u307))
(define-constant RESP-ACTION-BLOCKED (err u308))
(define-constant RESP-TRACK-NOT-FOUND (err u301))
(define-constant RESP-TRACK-DUPLICATE (err u302))
(define-constant RESP-METADATA-INVALID (err u303))

;; Core audio track registration mapping
(define-map audio-track-vault
    {track-uuid: uint}
    {
        track-title: (string-ascii 64),
        artist-name: (string-ascii 32),
        owner-address: principal,
        duration-in-seconds: uint,
        created-at-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; User permission management for track access
(define-map track-access-control
    {target-track: uint, requesting-user: principal}
    {has-permission: bool}
)

;; Personal curation system for users
(define-map user-playlist-vault
    {playlist-owner: principal, playlist-number: uint}
    {
        playlist-name: (string-ascii 64),
        playlist-info: (string-ascii 128),
        established-block: uint,
        last-modified-block: uint,
        track-count: uint,
        is-public-visible: bool
    }
)

;; Track membership within playlists
(define-map playlist-track-membership
    {owner: principal, list-id: uint, track-ref: uint}
    {
        added-at-block: uint,
        position-index: uint
    }
)

;; User playlist counter management
(define-map user-playlist-counter
    {user-principal: principal}
    {current-max-id: uint}
)

;; Community playlist ecosystem
(define-map collaborative-playlist-hub
    {hub-id: uint}
    {
        hub-name: (string-ascii 64),
        hub-description: (string-ascii 256),
        hub-creator: principal,
        musical-theme: (string-ascii 32),
        birth-block: uint,
        update-block: uint,
        member-track-count: uint,
        open-collaboration: bool
    }
)

;; Playlist contributor management
(define-map playlist-member-registry
    {target-hub: uint, member-address: principal}
    {
        active-membership: bool,
        joined-at-block: uint,
        is-founding-member: bool
    }
)

;; Hub track collection mapping
(define-map hub-track-collection
    {hub-reference: uint, track-reference: uint}
    {
        added-by-member: principal,
        inclusion-block: uint
    }
)

;; Access grant chronology
(define-map permission-audit-trail
    {audio-id: uint, granter: principal, grantee: principal}
    {
        granted-at-block: uint,
        revoked-at-block: uint,
        currently-active: bool
    }
)

;; User rating and review system
(define-map track-evaluation-system
    {evaluated-track: uint, reviewer: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        last-updated-block: uint,
        first-review-block: uint
    }
)

;; Aggregated rating statistics
(define-map track-rating-summary
    {summarized-track: uint}
    {
        total-reviews: uint,
        most-recent-review-block: uint
    }
)

;; Internal validation functions

;; Confirms track existence in registry
(define-private (verify-track-exists (track-id uint))
    (is-some (map-get? audio-track-vault {track-uuid: track-id}))
)

;; Confirms ownership rights for track
(define-private (verify-track-ownership (track-id uint) (claimed-owner principal))
    (match (map-get? audio-track-vault {track-uuid: track-id})
        track-info (is-eq (get owner-address track-info) claimed-owner)
        false
    )
)

;; Extracts track duration from registry
(define-private (extract-track-duration (track-id uint))
    (default-to u0 
        (get duration-in-seconds 
            (map-get? audio-track-vault {track-uuid: track-id})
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
(define-private (validate-metadata-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
    )
)

;; Retrieves user's highest playlist ID
(define-private (fetch-user-max-playlist-id (user principal))
    (get current-max-id (default-to {current-max-id: u0} 
        (map-get? user-playlist-counter {user-principal: user})))
)

;; Formats track ID for batch processing
(define-private (format-track-reference (track-id uint))
    {track-reference: track-id}
)

;; Processes track addition to collaborative hub
(define-private (process-hub-track-addition (track-info {track-reference: uint}))
    (let
        ((track-id (get track-reference track-info)))
        (and 
            (verify-track-exists track-id)
            (map-insert hub-track-collection
                {hub-reference: (var-get total-active-playlists), track-reference: track-id}
                {
                    added-by-member: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; Public interface functions

;; Creates new audio track registration
(define-public (create-audio-registration 
        (title (string-ascii 64))
        (artist (string-ascii 32))
        (duration uint)
        (genre (string-ascii 32))
        (tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-track-id (+ (var-get total-registered-tracks) u1)))

        ;; Input validation sequence
        (asserts! (and (> (len title) u0) (< (len title) u65)) RESP-METADATA-INVALID)
        (asserts! (and (> (len artist) u0) (< (len artist) u33)) RESP-METADATA-INVALID)
        (asserts! (and (> duration u0) (< duration u10000)) RESP-DURATION-INVALID)
        (asserts! (and (> (len genre) u0) (< (len genre) u33)) RESP-METADATA-INVALID)
        (asserts! (validate-metadata-collection tags) RESP-METADATA-INVALID)

        ;; Register track in vault
        (map-insert audio-track-vault
            {track-uuid: next-track-id}
            {
                track-title: title,
                artist-name: artist,
                owner-address: tx-sender,
                duration-in-seconds: duration,
                created-at-block: block-height,
                genre-classification: genre,
                metadata-tags: tags
            }
        )

        ;; Initialize owner access rights
        (map-insert track-access-control
            {target-track: next-track-id, requesting-user: tx-sender}
            {has-permission: true}
        )

        ;; Update global counter
        (var-set total-registered-tracks next-track-id)
        (ok next-track-id)
    )
)

;; Removes track from system registry
(define-public (remove-track-registration (target-track-id uint))
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: target-track-id}) RESP-TRACK-NOT-FOUND)))

        ;; Verify track exists and ownership
        (asserts! (verify-track-exists target-track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (is-eq (get owner-address track-info) tx-sender) RESP-ACCESS-DENIED)

        ;; Remove track and associated permissions
        (map-delete audio-track-vault {track-uuid: target-track-id})
        (map-delete track-access-control {target-track: target-track-id, requesting-user: tx-sender})
        (ok true)
    )
)

;; Transfers ownership rights to new principal
(define-public (execute-ownership-transfer (track-id uint) (new-owner principal))
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-id}) RESP-TRACK-NOT-FOUND)))

        ;; Validate operation permissions
        (asserts! (verify-track-exists track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (is-eq (get owner-address track-info) tx-sender) RESP-ACCESS-DENIED)

        ;; Execute ownership transfer
        (map-set audio-track-vault
            {track-uuid: track-id}
            (merge track-info {owner-address: new-owner})
        )
        (ok true)
    )
)

;; Modifies existing track metadata
(define-public (modify-track-metadata 
        (track-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-tags (list 8 (string-ascii 24)))
    )
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-id}) RESP-TRACK-NOT-FOUND)))

        ;; Verify permissions and validate inputs
        (asserts! (verify-track-exists track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (is-eq (get owner-address track-info) tx-sender) RESP-ACCESS-DENIED)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) RESP-METADATA-INVALID)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) RESP-DURATION-INVALID)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) RESP-METADATA-INVALID)
        (asserts! (validate-metadata-collection updated-tags) RESP-METADATA-INVALID)

        ;; Apply metadata updates
        (map-set audio-track-vault
            {track-uuid: track-id}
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

;; Integrates track into personal playlist
(define-public (integrate-track-to-playlist 
        (playlist-ref uint)
        (track-ref uint)
    )
    (let
        ((playlist-info (unwrap! (map-get? user-playlist-vault {playlist-owner: tx-sender, playlist-number: playlist-ref}) RESP-TRACK-NOT-FOUND))
         (track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-ref}) RESP-TRACK-NOT-FOUND))
         (user-permissions (default-to {has-permission: false} (map-get? track-access-control {target-track: track-ref, requesting-user: tx-sender}))))

        ;; Validate track exists and user has access
        (asserts! (verify-track-exists track-ref) RESP-TRACK-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner-address track-info) tx-sender)
                    (get has-permission user-permissions)
                  ) 
                RESP-PERMISSION-INVALID)

        ;; Prevent duplicate additions
        (asserts! (is-none (map-get? playlist-track-membership {owner: tx-sender, list-id: playlist-ref, track-ref: track-ref})) 
                 RESP-TRACK-DUPLICATE)

        (ok true)
    )
)

;; Authorizes track access for specified user
(define-public (authorize-track-access 
        (track-id uint)
        (target-user principal)
    )
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-id}) RESP-TRACK-NOT-FOUND)))

        ;; Validate track ownership and prevent self-authorization
        (asserts! (verify-track-exists track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (is-eq (get owner-address track-info) tx-sender) RESP-ACCESS-DENIED)
        (asserts! (not (is-eq tx-sender target-user)) RESP-METADATA-INVALID)

        ;; Ensure no existing authorization
        (asserts! (is-none (map-get? track-access-control {target-track: track-id, requesting-user: target-user})) 
                 RESP-TRACK-DUPLICATE)

        ;; Create access authorization
        (map-insert track-access-control
            {target-track: track-id, requesting-user: target-user}
            {has-permission: true}
        )

        ;; Document authorization event
        (map-insert permission-audit-trail
            {audio-id: track-id, granter: tx-sender, grantee: target-user}
            {
                granted-at-block: block-height,
                revoked-at-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted track access
(define-public (revoke-track-authorization 
        (track-id uint)
        (target-user principal)
    )
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-id}) RESP-TRACK-NOT-FOUND))
         (audit-record (unwrap! (map-get? permission-audit-trail {audio-id: track-id, granter: tx-sender, grantee: target-user}) RESP-TRACK-NOT-FOUND)))

        ;; Validate revocation conditions
        (asserts! (verify-track-exists track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (is-eq (get owner-address track-info) tx-sender) RESP-ACCESS-DENIED)
        (asserts! (get currently-active audit-record) RESP-PERMISSION-INVALID)

        (ok true)
    )
)

;; Records user evaluation of track quality
(define-public (record-track-evaluation 
        (track-id uint)
        (rating uint)
        (review-comment (optional (string-ascii 256)))
    )
    (let
        ((track-info (unwrap! (map-get? audio-track-vault {track-uuid: track-id}) RESP-TRACK-NOT-FOUND))
         (user-permissions (default-to {has-permission: false} (map-get? track-access-control {target-track: track-id, requesting-user: tx-sender})))
         (previous-evaluation (map-get? track-evaluation-system {evaluated-track: track-id, reviewer: tx-sender})))

        ;; Validate access and rating bounds
        (asserts! (verify-track-exists track-id) RESP-TRACK-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get owner-address track-info) tx-sender)
                    (get has-permission user-permissions)
                  ) 
                RESP-PERMISSION-INVALID)
        (asserts! (and (>= rating u1) (<= rating u5)) RESP-METADATA-INVALID)

        ;; Validate review comment if provided
        (if (is-some review-comment)
            (asserts! (and 
                        (> (len (default-to "" review-comment)) u0) 
                        (< (len (default-to "" review-comment)) u257)
                      ) 
                    RESP-METADATA-INVALID)
            true
        )

        ;; Process evaluation submission
        (if (is-some previous-evaluation)
            ;; Update existing evaluation
            (map-set track-evaluation-system
                {evaluated-track: track-id, reviewer: tx-sender}
                {
                    rating-value: rating,
                    review-text: review-comment,
                    last-updated-block: block-height,
                    first-review-block: (get first-review-block (unwrap! previous-evaluation RESP-TRACK-NOT-FOUND))
                }
            )
            ;; Create new evaluation
            (map-insert track-evaluation-system
                {evaluated-track: track-id, reviewer: tx-sender}
                {
                    rating-value: rating,
                    review-text: review-comment,
                    last-updated-block: block-height,
                    first-review-block: block-height
                }
            )
        )

        ;; Update aggregate statistics
        (match (map-get? track-rating-summary {summarized-track: track-id})
            current-stats (map-set track-rating-summary
                {summarized-track: track-id}
                (merge current-stats {
                    total-reviews: (if (is-some previous-evaluation) 
                                  (get total-reviews current-stats) 
                                  (+ (get total-reviews current-stats) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert track-rating-summary
                {summarized-track: track-id}
                {
                    total-reviews: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes collaborative music hub
(define-public (create-collaborative-hub
        (hub-title (string-ascii 64))
        (hub-info (string-ascii 256))
        (theme (string-ascii 32))
        (seed-tracks (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-hub-id (+ (var-get total-active-playlists) u1))
         (verified-tracks (filter verify-track-exists seed-tracks)))

        ;; Validate hub parameters
        (asserts! (and (> (len hub-title) u0) (< (len hub-title) u65)) RESP-METADATA-INVALID)
        (asserts! (and (> (len hub-info) u0) (< (len hub-info) u257)) RESP-METADATA-INVALID)
        (asserts! (and (> (len theme) u0) (< (len theme) u33)) RESP-METADATA-INVALID)

        ;; Initialize hub creator membership
        (map-insert playlist-member-registry
            {target-hub: new-hub-id, member-address: tx-sender}
            {
                active-membership: true,
                joined-at-block: block-height,
                is-founding-member: true
            }
        )

        ;; Process initial track collection
        (map process-hub-track-addition (map format-track-reference verified-tracks))

        ;; Increment global hub counter
        (var-set total-active-playlists new-hub-id)

        (ok new-hub-id)
    )
)

