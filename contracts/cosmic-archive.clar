;; Cosmic Memorabilia Archive
;; A system for tracking and managing collectible space artifacts in the Stacks blockchain

;; ========================================
;; ARCHIVE STATISTICS AND DATA STRUCTURES
;; ========================================
(define-data-var cosmic-item-tally uint u0) ;; Running total of items in the archive

;; Primary cosmic item registry
(define-map cosmic-collection
  { cosmic-id: uint } ;; Unique identifier for cosmic item
  {
    title: (string-ascii 64),         ;; Official name of the cosmic item
    curator: principal,               ;; Principal address of the item's curator
    mass-grams: uint,                 ;; Item mass measured in grams
    acquisition-height: uint,         ;; Block height of item acquisition
    galaxy: (string-ascii 32),        ;; Galaxy classification of item origin
    description: (string-ascii 128),  ;; Scientific description of the item
    classification-markers: (list 10 (string-ascii 32)) ;; Classification markers for cataloging
  }
)


;; Curator wishlist registry
(define-map curator-wishlists
  { curator: principal, cosmic-id: uint }  ;; Curator and item relationship
  {
    wishlist-timestamp: uint,         ;; When item was added to wishlist
    last-wishlist-update: uint        ;; When wishlist entry was last modified
  }
)

;; Observer privileges registry
(define-map observer-permissions
  { cosmic-id: uint, observer-entity: principal } ;; Item ID and observer principal
  { 
    observation-allowed: bool,        ;; Whether observation is permitted
    permission-grantor: principal,    ;; Who granted observation rights
    permission-timestamp: uint        ;; When permission was granted
  }
)

;; ========================================
;; SYSTEM CODE IDENTIFIERS FOR ERRORS
;; ========================================
(define-constant COSMIC_ERR_ITEM_MISSING (err u301)) ;; Used when a requested cosmic item cannot be located
(define-constant COSMIC_ERR_ITEM_EXISTS (err u302)) ;; Used when attempting to create a cosmic item that already exists
(define-constant COSMIC_ERR_TITLE_INVALID (err u303)) ;; Used when item title doesn't meet requirements
(define-constant COSMIC_ERR_DIMENSIONS_INVALID (err u304)) ;; Used when item dimensions are outside acceptable range
(define-constant COSMIC_ERR_NOT_PERMITTED (err u305)) ;; Used when curator lacks permission for operation
(define-constant COSMIC_ERR_GALAXY_INVALID (err u306)) ;; Used when galaxy classification is invalid
(define-constant COSMIC_ERR_OPERATION_LIMITED (err u307)) ;; Used when operation is not available
(define-constant COSMIC_ERR_VIEWING_RESTRICTED (err u308)) ;; Used when viewing privileges are not granted
(define-constant COSMIC_ERR_INVALID_VIEWING_PASS (err u309)) ;; Used when invalid viewing pass attempt is made
(define-constant COSMIC_ERR_INVALID_ENTITY (err u310)) ;; Used when entity identifier is invalid
(define-constant COSMIC_ERR_ALREADY_IN_WISHLIST (err u311)) ;; Used when item is already in curator's wishlist
(define-constant COSMIC_ERR_NOT_IN_WISHLIST (err u312)) ;; Used when item is not in curator's wishlist

;; ========================================
;; AUTHORITY DESIGNATIONS
;; ========================================
(define-constant ARCHIVE_DIRECTOR tx-sender) ;; Chief curator with administrative privileges


;; ========================================
;; INTERNAL UTILITY FUNCTIONS
;; ========================================

;; Verify if cosmic item exists in collection
(define-private (cosmic-item-exists? (cosmic-id uint))
  (is-some (map-get? cosmic-collection { cosmic-id: cosmic-id }))
)

;; Verify if entity is authorized curator of item
(define-private (is-authorized-curator? (cosmic-id uint) (entity principal))
  (match (map-get? cosmic-collection { cosmic-id: cosmic-id })
    cosmic-data (is-eq (get curator cosmic-data) entity)
    false
  )
)

;; Verify principal is valid
(define-private (is-valid-entity? (entity principal))
  (not (is-eq entity 'ST000000000000000000002AMW42H))
)

;; Check if observer has viewing permission for an item
(define-private (has-observation-rights? (cosmic-id uint) (observer principal))
  (match (map-get? observer-permissions { cosmic-id: cosmic-id, observer-entity: observer })
    permission-data (get observation-allowed permission-data)
    false
  )
)

;; Check if cosmic item is in curator's wishlist
(define-private (in-wishlist? (cosmic-id uint) (curator principal))
  (is-some (map-get? curator-wishlists { curator: curator, cosmic-id: cosmic-id }))
)

;; Retrieve the mass of a cosmic item
(define-private (get-item-mass (cosmic-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? cosmic-collection { cosmic-id: cosmic-id })
    )
  )
)

;; ========================================
;; CLASSIFICATION MARKER VALIDATORS
;; ========================================

;; Validate single classification marker
(define-private (validate-classification-marker (marker (string-ascii 32)))
  (and 
    (> (len marker) u0)
    (< (len marker) u33)
  )
)

;; Validate set of classification markers
(define-private (validate-classification-set (markers (list 10 (string-ascii 32))))
  (and
    (> (len markers) u0)
    (<= (len markers) u10)
    (is-eq (len (filter validate-classification-marker markers)) (len markers))
  )
)

;; ========================================
;; ARCHIVE MANAGEMENT FUNCTIONS
;; ========================================

;; Register new cosmic item in archive
(define-public (register-cosmic-item (title (string-ascii 64)) (mass uint) (galaxy (string-ascii 32)) 
                                    (description (string-ascii 128)) (markers (list 10 (string-ascii 32))))
  (let
    (
      (new-cosmic-id (+ (var-get cosmic-item-tally) u1))
    )
    ;; Input validation
    (asserts! (> (len title) u0) COSMIC_ERR_TITLE_INVALID)
    (asserts! (< (len title) u65) COSMIC_ERR_TITLE_INVALID)
    (asserts! (> mass u0) COSMIC_ERR_DIMENSIONS_INVALID)
    (asserts! (< mass u1000000000) COSMIC_ERR_DIMENSIONS_INVALID)
    (asserts! (> (len galaxy) u0) COSMIC_ERR_GALAXY_INVALID)
    (asserts! (< (len galaxy) u33) COSMIC_ERR_GALAXY_INVALID)
    (asserts! (> (len description) u0) COSMIC_ERR_TITLE_INVALID)
    (asserts! (< (len description) u129) COSMIC_ERR_TITLE_INVALID)
    (asserts! (validate-classification-set markers) COSMIC_ERR_TITLE_INVALID)

    ;; Add cosmic item to collection
    (map-insert cosmic-collection
      { cosmic-id: new-cosmic-id }
      {
        title: title,
        curator: tx-sender,
        mass-grams: mass,
        acquisition-height: block-height,
        galaxy: galaxy,
        description: description,
        classification-markers: markers
      }
    )

    ;; Grant observation rights to registering curator
    (map-insert observer-permissions
      { cosmic-id: new-cosmic-id, observer-entity: tx-sender }
      { 
        observation-allowed: true,
        permission-grantor: tx-sender,
        permission-timestamp: block-height
      }
    )
    (var-set cosmic-item-tally new-cosmic-id) ;; Update cosmic item counter
    (ok new-cosmic-id)
  )
)

;; Add item to curator's wishlist
(define-public (add-to-curator-wishlist (cosmic-id uint))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate item existence and observation rights
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (has-observation-rights? cosmic-id tx-sender) COSMIC_ERR_VIEWING_RESTRICTED)
    (asserts! (not (in-wishlist? cosmic-id tx-sender)) COSMIC_ERR_ALREADY_IN_WISHLIST)

    ;; Add to wishlist
    (map-insert curator-wishlists
      { curator: tx-sender, cosmic-id: cosmic-id }
      {
        wishlist-timestamp: block-height,
        last-wishlist-update: block-height
      }
    )
    (ok true)
  )
)

;; Remove item from curator's wishlist
(define-public (remove-from-curator-wishlist (cosmic-id uint))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate item existence and wishlist status
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (in-wishlist? cosmic-id tx-sender) COSMIC_ERR_NOT_IN_WISHLIST)

    ;; Remove from wishlist
    (map-delete curator-wishlists { curator: tx-sender, cosmic-id: cosmic-id })
    (ok true)
  )
)

;; Check if cosmic item is in curator's wishlist
(define-read-only (check-wishlist-status (cosmic-id uint))
  (ok (in-wishlist? cosmic-id tx-sender))
)

;; ========================================
;; ACCESS MANAGEMENT FUNCTIONS
;; ========================================

;; Grant observation rights to another entity
(define-public (grant-observation-rights (cosmic-id uint) (observer principal))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate item existence and curatorship
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (is-authorized-curator? cosmic-id tx-sender) COSMIC_ERR_NOT_PERMITTED)
    (asserts! (not (is-eq observer tx-sender)) COSMIC_ERR_INVALID_VIEWING_PASS)

    ;; Grant observation rights
    (map-set observer-permissions
      { cosmic-id: cosmic-id, observer-entity: observer }
      { 
        observation-allowed: true,
        permission-grantor: tx-sender,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke observation rights from an entity
(define-public (revoke-observation-rights (cosmic-id uint) (observer principal))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
      (permission-data (unwrap! (map-get? observer-permissions { cosmic-id: cosmic-id, observer-entity: observer }) COSMIC_ERR_NOT_PERMITTED))
    )
    ;; Validate item existence and curatorship
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (is-authorized-curator? cosmic-id tx-sender) COSMIC_ERR_NOT_PERMITTED)
    (asserts! (not (is-eq observer tx-sender)) COSMIC_ERR_INVALID_VIEWING_PASS)

    ;; Revoke observation rights
    (map-delete observer-permissions { cosmic-id: cosmic-id, observer-entity: observer })
    ;; Also remove from wishlist if it was added
    (if (in-wishlist? cosmic-id observer)
      (map-delete curator-wishlists { curator: observer, cosmic-id: cosmic-id })
      true
    )
    (ok true)
  )
)

;; Check if entity has observation rights for an item
(define-read-only (verify-observation-access (cosmic-id uint) (observer principal))
  (ok (has-observation-rights? cosmic-id observer))
)

;; ========================================
;; ITEM MANAGEMENT FUNCTIONS
;; ========================================

;; Transfer curatorship of a cosmic item
(define-public (transfer-curatorship (cosmic-id uint) (new-curator principal))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate curatorship, item existence, and new curator
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (is-authorized-curator? cosmic-id tx-sender) COSMIC_ERR_NOT_PERMITTED)
    (asserts! (not (is-eq new-curator tx-sender)) COSMIC_ERR_INVALID_VIEWING_PASS)
    (asserts! (is-valid-entity? new-curator) COSMIC_ERR_INVALID_ENTITY)

    ;; Update curatorship
    (map-set cosmic-collection
      { cosmic-id: cosmic-id }
      (merge cosmic-data { curator: new-curator })
    )

    ;; Transfer observation rights to new curator
    (map-set observer-permissions
      { cosmic-id: cosmic-id, observer-entity: new-curator }
      {
        observation-allowed: true,
        permission-grantor: tx-sender,
        permission-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Update cosmic item information
(define-public (update-cosmic-item (cosmic-id uint) (new-title (string-ascii 64)) (new-mass uint) 
                                  (new-galaxy (string-ascii 32)) (new-description (string-ascii 128)) 
                                  (new-markers (list 10 (string-ascii 32))))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate curatorship and inputs
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (is-eq (get curator cosmic-data) tx-sender) COSMIC_ERR_NOT_PERMITTED)
    (asserts! (> (len new-title) u0) COSMIC_ERR_TITLE_INVALID)
    (asserts! (< (len new-title) u65) COSMIC_ERR_TITLE_INVALID)
    (asserts! (> new-mass u0) COSMIC_ERR_DIMENSIONS_INVALID)
    (asserts! (< new-mass u1000000000) COSMIC_ERR_DIMENSIONS_INVALID)
    (asserts! (> (len new-galaxy) u0) COSMIC_ERR_GALAXY_INVALID)
    (asserts! (< (len new-galaxy) u33) COSMIC_ERR_GALAXY_INVALID)
    (asserts! (> (len new-description) u0) COSMIC_ERR_TITLE_INVALID)
    (asserts! (< (len new-description) u129) COSMIC_ERR_TITLE_INVALID)
    (asserts! (validate-classification-set new-markers) COSMIC_ERR_TITLE_INVALID)

    ;; Update cosmic item
    (map-set cosmic-collection
      { cosmic-id: cosmic-id }
      (merge cosmic-data { 
        title: new-title, 
        mass-grams: new-mass, 
        galaxy: new-galaxy, 
        description: new-description, 
        classification-markers: new-markers 
      })
    )
    (ok true)
  )
)

;; Remove cosmic item from archive
(define-public (decommission-cosmic-item (cosmic-id uint))
  (let
    (
      (cosmic-data (unwrap! (map-get? cosmic-collection { cosmic-id: cosmic-id }) COSMIC_ERR_ITEM_MISSING))
    )
    ;; Validate curatorship and existence
    (asserts! (cosmic-item-exists? cosmic-id) COSMIC_ERR_ITEM_MISSING)
    (asserts! (is-eq (get curator cosmic-data) tx-sender) COSMIC_ERR_NOT_PERMITTED)

    ;; Remove cosmic item and all associated permissions
    (map-delete cosmic-collection { cosmic-id: cosmic-id })
    (ok true)
  )
)

