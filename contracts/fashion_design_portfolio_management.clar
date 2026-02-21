;; title: fashion_design_portfolio_management
;; version: 1.0.0
;; summary: Smart contract for Fashion Design Portfolio Management

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_INVALID_INPUT (err u400))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INSUFFICIENT_PERMISSIONS (err u403))

(define-data-var next-portfolio-id uint u0)
(define-data-var next-design-id uint u0)
(define-data-var portfolio-count uint u0)

(define-map portfolios
  { portfolio-id: uint }
  {
    owner: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    created-at: uint,
    updated-at: uint,
    is-public: bool,
    total-designs: uint,
    rating: uint
  }
)

(define-map designs
  { design-id: uint }
  {
    portfolio-id: uint,
    title: (string-ascii 128),
    description: (string-ascii 512),
    image-hash: (string-ascii 64),
    category: (string-ascii 64),
    created-at: uint,
    likes: uint,
    is-featured: bool
  }
)

(define-map portfolio-collaborators
  { portfolio-id: uint, collaborator: principal }
  {
    role: (string-ascii 32),
    added-at: uint
  }
)

(define-map design-comments
  { design-id: uint, comment-id: uint }
  {
    author: principal,
    content: (string-ascii 256),
    created-at: uint,
    likes: uint
  }
)

(define-map design-likes
  { design-id: uint, liker: principal }
  { liked-at: uint }
)

(define-map portfolio-ratings
  { portfolio-id: uint, rater: principal }
  { rating: uint, rated-at: uint }
)

(define-read-only (get-portfolio (portfolio-id uint))
  (map-get? portfolios { portfolio-id: portfolio-id })
)

(define-read-only (get-design (design-id uint))
  (map-get? designs { design-id: design-id })
)

(define-read-only (get-portfolio-count)
  (var-get portfolio-count)
)

(define-read-only (get-next-portfolio-id)
  (var-get next-portfolio-id)
)

(define-read-only (get-design-likes (design-id uint))
  (default-to u0
    (get likes (map-get? designs { design-id: design-id }))
  )
)

(define-read-only (get-portfolio-rating (portfolio-id uint))
  (default-to u0
    (get rating (map-get? portfolios { portfolio-id: portfolio-id }))
  )
)

(define-read-only (has-liked-design (design-id uint) (liker principal))
  (is-some (map-get? design-likes { design-id: design-id, liker: liker }))
)

(define-read-only (is-collaborator (portfolio-id uint) (collaborator principal))
  (is-some (map-get? portfolio-collaborators { portfolio-id: portfolio-id, collaborator: collaborator }))
)

(define-public (create-portfolio (title (string-ascii 128)) (description (string-ascii 512)) (is-public bool))
  (let
    (
      (portfolio-id (var-get next-portfolio-id))
      (current-time burn-block-height)
    )
    (map-set portfolios
      { portfolio-id: portfolio-id }
      {
        owner: tx-sender,
        title: title,
        description: description,
        created-at: current-time,
        updated-at: current-time,
        is-public: is-public,
        total-designs: u0,
        rating: u0
      }
    )
    (var-set next-portfolio-id (+ portfolio-id u1))
    (var-set portfolio-count (+ (var-get portfolio-count) u1))
    (ok portfolio-id)
  )
)

(define-public (add-design (portfolio-id uint) (title (string-ascii 128)) (description (string-ascii 512)) (image-hash (string-ascii 64)) (category (string-ascii 64)))
  (let
    (
      (portfolio (map-get? portfolios { portfolio-id: portfolio-id }))
      (design-id (var-get next-design-id))
      (current-time burn-block-height)
    )
    (match portfolio
      portfolio-data
      (if (or
            (is-eq (get owner portfolio-data) tx-sender)
            (is-some (map-get? portfolio-collaborators { portfolio-id: portfolio-id, collaborator: tx-sender }))
          )
        (begin
          (map-set designs
            { design-id: design-id }
            {
              portfolio-id: portfolio-id,
              title: title,
              description: description,
              image-hash: image-hash,
              category: category,
              created-at: current-time,
              likes: u0,
              is-featured: false
            }
          )
          (map-set portfolios
            { portfolio-id: portfolio-id }
            (merge portfolio-data { total-designs: (+ (get total-designs portfolio-data) u1), updated-at: current-time })
          )
          (var-set next-design-id (+ design-id u1))
          (ok design-id)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)

(define-public (like-design (design-id uint))
  (let
    (
      (design (map-get? designs { design-id: design-id }))
      (current-time burn-block-height)
    )
    (match design
      design-data
      (if (is-some (map-get? design-likes { design-id: design-id, liker: tx-sender }))
        ERR_ALREADY_EXISTS
        (begin
          (map-set design-likes
            { design-id: design-id, liker: tx-sender }
            { liked-at: current-time }
          )
          (map-set designs
            { design-id: design-id }
            (merge design-data { likes: (+ (get likes design-data) u1) })
          )
          (ok true)
        )
      )
      ERR_NOT_FOUND
    )
  )
)

(define-public (rate-portfolio (portfolio-id uint) (rating uint))
  (let
    (
      (portfolio (map-get? portfolios { portfolio-id: portfolio-id }))
      (current-time burn-block-height)
    )
    (if (or (> rating u5) (< rating u1))
      ERR_INVALID_INPUT
      (match portfolio
        portfolio-data
        (begin
          (map-set portfolio-ratings
            { portfolio-id: portfolio-id, rater: tx-sender }
            { rating: rating, rated-at: current-time }
          )
          (ok true)
        )
        ERR_NOT_FOUND
      )
    )
  )
)

(define-public (add-collaborator (portfolio-id uint) (collaborator principal) (role (string-ascii 32)))
  (let
    (
      (portfolio (map-get? portfolios { portfolio-id: portfolio-id }))
      (current-time burn-block-height)
    )
    (match portfolio
      portfolio-data
      (if (is-eq (get owner portfolio-data) tx-sender)
        (begin
          (map-set portfolio-collaborators
            { portfolio-id: portfolio-id, collaborator: collaborator }
            { role: role, added-at: current-time }
          )
          (ok true)
        )
        ERR_UNAUTHORIZED
      )
      ERR_NOT_FOUND
    )
  )
)
