;; Music NFT Platform
;; Decentralized marketplace for music NFT collectibles

(define-constant PLATFORM_CONTROLLER tx-sender)
(define-constant ERR_ACCESS_FORBIDDEN (err u600))
(define-constant ERR_TRACK_NOT_FOUND (err u601))
(define-constant ERR_LISTING_EXISTS (err u602))
(define-constant ERR_PAYMENT_FAILED (err u603))
(define-constant ERR_PRICE_ERROR (err u604))
(define-constant ERR_SELF_PURCHASE_BLOCKED (err u605))
(define-constant ERR_OWNERSHIP_ERROR (err u606))
(define-constant ERR_PARAMETER_ERROR (err u607))
(define-constant ERR_BID_EXPIRED (err u608))

;; Music track listings
(define-map track-marketplace uint {
    music-contract: principal,
    track-id: uint,
    artist: principal,
    price: uint,
    active: bool,
    created-block: uint
})

;; Fan bids on tracks
(define-map fan-bids { track-listing: uint, fan: principal } {
    bid-price: uint,
    expires-block: uint,
    is-valid: bool
})

;; Artist and fan metrics
(define-map music-metrics principal {
    tracks-sold: uint,
    revenue-earned: uint,
    active-tracks: uint
})

;; Platform configuration
(define-data-var royalty-rate uint u250) ;; 2.5% in basis points
(define-data-var next-track-listing uint u1)
(define-data-var total-music-volume uint u0)

;; List music track for sale
(define-public (list-music-track (music-contract <music-nft-trait>) (track-id uint) (price uint))
    (let ((listing-id (var-get next-track-listing))
          (artist tx-sender)
          (contract-principal (contract-of music-contract)))
        
        ;; Validate parameters
        (asserts! (> price u0) ERR_PRICE_ERROR)
        (asserts! (<= price u1800000000) ERR_PRICE_ERROR)
        (asserts! (<= track-id u4294967295) ERR_PARAMETER_ERROR)
        
        ;; Verify track ownership
        (asserts! (is-some (unwrap-panic (contract-call? music-contract get-owner track-id))) ERR_OWNERSHIP_ERROR)
        
        ;; Create track listing
        (map-set track-marketplace listing-id {
            music-contract: contract-principal,
            track-id: track-id,
            artist: artist,
            price: price,
            active: true,
            created-block: stacks-block-height
        })
        
        ;; Update artist metrics
        (let ((artist-metrics (default-to { tracks-sold: u0, revenue-earned: u0, active-tracks: u0 }
                                          (map-get? music-metrics artist))))
            (map-set music-metrics artist
                (merge artist-metrics { active-tracks: (+ (get active-tracks artist-metrics) u1) }))
        )
        
        (var-set next-track-listing (+ listing-id u1))
        (ok listing-id)
    ))

;; Purchase music track
(define-public (buy-music-track (listing-id uint))
    (let ((listing (unwrap! (map-get? track-marketplace listing-id) ERR_TRACK_NOT_FOUND))
          (fan tx-sender)
          (track-price (get price listing))
          (artist (get artist listing))
          (royalty (/ (* track-price (var-get royalty-rate)) u10000))
          (artist-earnings (- track-price royalty)))
        
        (asserts! (get active listing) ERR_TRACK_NOT_FOUND)
        (asserts! (not (is-eq fan artist)) ERR_SELF_PURCHASE_BLOCKED)
        
        ;; Process payment
        (try! (stx-transfer? artist-earnings fan artist))
        (try! (stx-transfer? royalty fan PLATFORM_CONTROLLER))
        
        ;; Update listing status
        (map-set track-marketplace listing-id (merge listing { active: false }))
        
        ;; Update metrics
        (let ((artist-metrics (default-to { tracks-sold: u0, revenue-earned: u0, active-tracks: u0 }
                                          (map-get? music-metrics artist)))
              (fan-metrics (default-to { tracks-sold: u0, revenue-earned: u0, active-tracks: u0 }
                                       (map-get? music-metrics fan))))
            (map-set music-metrics artist
                (merge artist-metrics {
                    tracks-sold: (+ (get tracks-sold artist-metrics) u1),
                    revenue-earned: (+ (get revenue-earned artist-metrics) track-price),
                    active-tracks: (- (get active-tracks artist-metrics) u1)
                }))
            (map-set music-metrics fan
                (merge fan-metrics {
                    revenue-earned: (+ (get revenue-earned fan-metrics) track-price)
                }))
        )
        
        (var-set total-music-volume (+ (var-get total-music-volume) track-price))
        (ok true)
    ))

;; Place bid on music track
(define-public (place-track-bid (listing-id uint) (bid-price uint) (duration uint))
    (let ((listing (unwrap! (map-get? track-marketplace listing-id) ERR_TRACK_NOT_FOUND))
          (fan tx-sender))
        
        (asserts! (> bid-price u0) ERR_PRICE_ERROR)
        (asserts! (<= bid-price u1800000000) ERR_PRICE_ERROR)
        (asserts! (> duration u0) ERR_PARAMETER_ERROR)
        (asserts! (<= duration u144000) ERR_PARAMETER_ERROR)
        
        (let ((expires-block (+ stacks-block-height duration)))
            (asserts! (get active listing) ERR_TRACK_NOT_FOUND)
            (asserts! (not (is-eq fan (get artist listing))) ERR_SELF_PURCHASE_BLOCKED)
            
            ;; Escrow bid amount
            (try! (stx-transfer? bid-price fan (as-contract tx-sender)))
            
            ;; Create bid record
            (map-set fan-bids { track-listing: listing-id, fan: fan } {
                bid-price: bid-price,
                expires-block: expires-block,
                is-valid: true
            })
            
            (ok true)
        )
    ))

;; Accept fan bid
(define-public (accept-fan-bid (listing-id uint) (fan principal))
    (let ((listing (unwrap! (map-get? track-marketplace listing-id) ERR_TRACK_NOT_FOUND))
          (artist tx-sender)
          (bid-key { track-listing: listing-id, fan: fan }))
        
        (asserts! (> listing-id u0) ERR_PARAMETER_ERROR)
        (asserts! (<= listing-id (var-get next-track-listing)) ERR_PARAMETER_ERROR)
        
        (let ((bid (unwrap! (map-get? fan-bids bid-key) ERR_TRACK_NOT_FOUND))
              (amount (get bid-price bid))
              (royalty (/ (* amount (var-get royalty-rate)) u10000))
              (artist-earnings (- amount royalty)))
            
            (asserts! (is-eq artist (get artist listing)) ERR_ACCESS_FORBIDDEN)
            (asserts! (get active listing) ERR_TRACK_NOT_FOUND)
            (asserts! (get is-valid bid) ERR_TRACK_NOT_FOUND)
            (asserts! (<= stacks-block-height (get expires-block bid)) ERR_BID_EXPIRED)
            
            ;; Transfer from escrow
            (try! (as-contract (stx-transfer? artist-earnings tx-sender artist)))
            (try! (as-contract (stx-transfer? royalty tx-sender PLATFORM_CONTROLLER)))
            
            ;; Update listing and bid status
            (map-set track-marketplace listing-id (merge listing { active: false }))
            (map-set fan-bids bid-key (merge bid { is-valid: false }))
            
            (var-set total-music-volume (+ (var-get total-music-volume) amount))
            (ok true)
        )
    ))

;; Cancel track listing
(define-public (cancel-track-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? track-marketplace listing-id) ERR_TRACK_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get artist listing)) ERR_ACCESS_FORBIDDEN)
        (asserts! (get active listing) ERR_TRACK_NOT_FOUND)
        
        (map-set track-marketplace listing-id (merge listing { active: false }))
        (ok true)
    ))

;; Withdraw expired bid
(define-public (withdraw-expired-bid (listing-id uint))
    (let ((bid-key { track-listing: listing-id, fan: tx-sender }))
        (asserts! (> listing-id u0) ERR_PARAMETER_ERROR)
        (asserts! (<= listing-id (var-get next-track-listing)) ERR_PARAMETER_ERROR)
        
        (let ((bid (unwrap! (map-get? fan-bids bid-key) ERR_TRACK_NOT_FOUND)))
            (asserts! (get is-valid bid) ERR_TRACK_NOT_FOUND)
            (asserts! (> stacks-block-height (get expires-block bid)) ERR_ACCESS_FORBIDDEN)
            
            (try! (as-contract (stx-transfer? (get bid-price bid) tx-sender tx-sender)))
            (map-set fan-bids bid-key (merge bid { is-valid: false }))
            (ok (get bid-price bid))
        )
    ))

;; Update royalty rate (controller only)
(define-public (update-royalty-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender PLATFORM_CONTROLLER) ERR_ACCESS_FORBIDDEN)
        (asserts! (<= new-rate u1000) ERR_PRICE_ERROR)
        (var-set royalty-rate new-rate)
        (ok new-rate)
    ))

;; Read-only functions
(define-read-only (get-track-listing (listing-id uint))
    (map-get? track-marketplace listing-id))

(define-read-only (get-fan-bid (listing-id uint) (fan principal))
    (map-get? fan-bids { track-listing: listing-id, fan: fan }))

(define-read-only (get-music-stats (user principal))
    (map-get? music-metrics user))

(define-read-only (get-royalty-rate)
    (var-get royalty-rate))

(define-read-only (get-total-volume)
    (var-get total-music-volume))

(define-read-only (calculate-royalties (price uint))
    (let ((royalty (/ (* price (var-get royalty-rate)) u10000)))
        {
            royalty: royalty,
            artist-earnings: (- price royalty)
        }
    ))

;; Music NFT trait definition
(define-trait music-nft-trait
    (
        (get-owner (uint) (response (optional principal) uint))
        (transfer (uint principal principal) (response bool uint))
    ))
