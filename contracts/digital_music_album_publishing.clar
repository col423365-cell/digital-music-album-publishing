;; title: digital_music_album_publishing
;; version: 1.0.0
;; summary: Smart contract for Digital Music Album Publishing

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND (err u1))
(define-constant ERR-UNAUTHORIZED (err u2))
(define-constant ERR-INVALID-INPUT (err u3))
(define-constant ERR-ALBUM-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-BALANCE (err u5))
(define-constant ERR-ROYALTY-TRANSFER-FAILED (err u6))

(define-data-var next-album-id uint u0)
(define-data-var platform-fee-percent uint u5)
(define-data-var total-royalties-distributed uint u0)

(define-map albums
  { album-id: uint }
  {
    artist: principal,
    title: (string-ascii 256),
    release-date: uint,
    total-tracks: uint,
    royalty-percent: uint,
    is-published: bool,
    total-streams: uint
  }
)

(define-map tracks
  { album-id: uint, track-id: uint }
  {
    title: (string-ascii 256),
    duration: uint,
    genre: (string-ascii 64),
    streams: uint
  }
)

(define-map artist-balances
  { artist: principal }
  {
    total-earned: uint,
    total-withdrawn: uint,
    pending-royalties: uint
  }
)

(define-map album-ownership
  { album-id: uint }
  {
    primary-artist: principal,
    collaborators: (list 10 principal)
  }
)

(define-map listener-streams
  { listener: principal, album-id: uint }
  {
    stream-count: uint,
    last-stream-block: uint
  }
)

(define-read-only (get-album (album-id uint))
  (map-get? albums { album-id: album-id })
)

(define-read-only (get-track (album-id uint) (track-id uint))
  (map-get? tracks { album-id: album-id, track-id: track-id })
)

(define-read-only (get-artist-balance (artist principal))
  (map-get? artist-balances { artist: artist })
)

(define-read-only (get-next-album-id)
  (var-get next-album-id)
)

(define-read-only (calculate-royalties (streams uint) (royalty-percent uint))
  (/ (* streams royalty-percent) u100)
)

(define-public (publish-album
  (title (string-ascii 256))
  (total-tracks uint)
  (royalty-percent uint)
)
  (let ((album-id (var-get next-album-id)))
    (asserts! (and (> total-tracks u0) (<= total-tracks u500)) ERR-INVALID-INPUT)
    (asserts! (and (> royalty-percent u0) (<= royalty-percent u100)) ERR-INVALID-INPUT)
    (map-insert albums
      { album-id: album-id }
      {
        artist: tx-sender,
        title: title,
        release-date: burn-block-height,
        total-tracks: total-tracks,
        royalty-percent: royalty-percent,
        is-published: true,
        total-streams: u0
      }
    )
    (map-insert album-ownership
      { album-id: album-id }
      {
        primary-artist: tx-sender,
        collaborators: (list)
      }
    )
    (var-set next-album-id (+ album-id u1))
    (ok album-id)
  )
)

(define-public (add-track
  (album-id uint)
  (track-id uint)
  (title (string-ascii 256))
  (duration uint)
  (genre (string-ascii 64))
)
  (let ((album (unwrap! (map-get? albums { album-id: album-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq (get artist album) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (< track-id (get total-tracks album)) ERR-INVALID-INPUT)
    (asserts! (> duration u0) ERR-INVALID-INPUT)
    (map-insert tracks
      { album-id: album-id, track-id: track-id }
      {
        title: title,
        duration: duration,
        genre: genre,
        streams: u0
      }
    )
    (ok track-id)
  )
)

(define-public (record-stream
  (album-id uint)
  (listener principal)
)
  (let (
    (album (unwrap! (map-get? albums { album-id: album-id }) ERR-NOT-FOUND))
    (current-streams (map-get? listener-streams { listener: listener, album-id: album-id }))
  )
    (map-set albums
      { album-id: album-id }
      (merge album { total-streams: (+ (get total-streams album) u1) })
    )
    (if (is-some current-streams)
      (let ((stream-data (unwrap-panic current-streams)))
        (map-set listener-streams
          { listener: listener, album-id: album-id }
          { stream-count: (+ (get stream-count stream-data) u1), last-stream-block: burn-block-height }
        )
      )
      (map-insert listener-streams
        { listener: listener, album-id: album-id }
        { stream-count: u1, last-stream-block: burn-block-height }
      )
    )
    (ok true)
  )
)

(define-public (distribute-royalties
  (album-id uint)
)
  (let (
    (album (unwrap! (map-get? albums { album-id: album-id }) ERR-NOT-FOUND))
    (artist (get artist album))
    (royalties (calculate-royalties (get total-streams album) (get royalty-percent album)))
    (current-balance (default-to { total-earned: u0, total-withdrawn: u0, pending-royalties: u0 } (map-get? artist-balances { artist: artist })))
  )
    (asserts! (> royalties u0) ERR-INVALID-INPUT)
    (map-set artist-balances
      { artist: artist }
      {
        total-earned: (+ (get total-earned current-balance) royalties),
        total-withdrawn: (get total-withdrawn current-balance),
        pending-royalties: (+ (get pending-royalties current-balance) royalties)
      }
    )
    (var-set total-royalties-distributed (+ (var-get total-royalties-distributed) royalties))
    (ok royalties)
  )
)

(define-public (withdraw-royalties
  (amount uint)
)
  (let (
    (artist tx-sender)
    (balance (unwrap! (map-get? artist-balances { artist: artist }) ERR-NOT-FOUND))
  )
    (asserts! (<= amount (get pending-royalties balance)) ERR-INSUFFICIENT-BALANCE)
    (map-set artist-balances
      { artist: artist }
      {
        total-earned: (get total-earned balance),
        total-withdrawn: (+ (get total-withdrawn balance) amount),
        pending-royalties: (- (get pending-royalties balance) amount)
      }
    )
    (ok true)
  )
)

(define-public (set-platform-fee (fee-percent uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) ERR-UNAUTHORIZED)
    (asserts! (<= fee-percent u20) ERR-INVALID-INPUT)
    (var-set platform-fee-percent fee-percent)
    (ok fee-percent)
  )
)
