
(define-constant err-unauthorized (err u1))
(define-constant err-content-not-found (err u2))
(define-constant err-invalid-status (err u3))

(define-data-var content-id-counter uint u0)
(define-data-var campaign-counter uint u0)
(define-data-var distribution-counter uint u0)

(define-map agencies
  { agency-id: uint }
  {
    name: (string-ascii 128),
    address: principal,
    created-at: uint,
    total-content: uint,
    total-campaigns: uint
  }
)

(define-map content-items
  { content-id: uint }
  {
    agency-id: uint,
    title: (string-ascii 256),
    content-type: (string-ascii 32),
    status: (string-ascii 32),
    created-at: uint,
    modified-at: uint,
    version: uint
  }
)

(define-map campaigns
  { campaign-id: uint }
  {
    agency-id: uint,
    campaign-name: (string-ascii 256),
    target-audience: (string-ascii 128),
    start-date: uint,
    end-date: uint,
    total-reach: uint,
    engagement-rate: uint
  }
)

(define-map campaign-content
  { campaign-id: uint, content-id: uint }
  { assigned-at: uint, performance-score: uint }
)

(define-map distribution-channels
  { distribution-id: uint }
  {
    agency-id: uint,
    channel-name: (string-ascii 64),
    content-count: uint,
    performance-metric: uint
  }
)

(define-public (register-agency (name (string-ascii 128)))
  (let
    (
      (new-id (+ (var-get campaign-counter) u1))
      (caller tx-sender)
    )
    (map-set agencies
      { agency-id: new-id }
      {
        name: name,
        address: caller,
        created-at: u0,
        total-content: u0,
        total-campaigns: u0
      }
    )
    (var-set campaign-counter new-id)
    (ok new-id)
  )
)

(define-public (create-content (agency-id uint) (title (string-ascii 256)) (content-type (string-ascii 32)))
  (let
    (
      (agency (map-get? agencies { agency-id: agency-id }))
      (new-content-id (+ (var-get content-id-counter) u1))
    )
    (match agency
      agency-data
        (if (is-eq (get address agency-data) tx-sender)
          (begin
            (map-set content-items
              { content-id: new-content-id }
              {
                agency-id: agency-id,
                title: title,
                content-type: content-type,
                status: "draft",
                created-at: u0,
                modified-at: u0,
                version: u1
              }
            )
            (var-set content-id-counter new-content-id)
            (ok new-content-id)
          )
          err-unauthorized
        )
      err-content-not-found
    )
  )
)

(define-public (update-content-status (content-id uint) (new-status (string-ascii 32)))
  (let ((content (map-get? content-items { content-id: content-id })))
    (match content
      content-data
        (begin
          (map-set content-items
            { content-id: content-id }
            (merge content-data
              {
                status: new-status,
                modified-at: u0,
                version: (+ (get version content-data) u1)
              }
            )
          )
          (ok true)
        )
      err-content-not-found
    )
  )
)

(define-public (create-campaign (agency-id uint) (campaign-name (string-ascii 256)) (target-audience (string-ascii 128)))
  (let
    (
      (agency (map-get? agencies { agency-id: agency-id }))
      (new-campaign-id (+ (var-get campaign-counter) u1))
    )
    (match agency
      agency-data
        (if (is-eq (get address agency-data) tx-sender)
          (begin
            (map-set campaigns
              { campaign-id: new-campaign-id }
              {
                agency-id: agency-id,
                campaign-name: campaign-name,
                target-audience: target-audience,
                start-date: u0,
                end-date: u0,
                total-reach: u0,
                engagement-rate: u0
              }
            )
            (var-set campaign-counter new-campaign-id)
            (ok new-campaign-id)
          )
          err-unauthorized
        )
      err-content-not-found
    )
  )
)

(define-public (assign-content-to-campaign (campaign-id uint) (content-id uint))
  (let
    (
      (campaign (map-get? campaigns { campaign-id: campaign-id }))
      (content (map-get? content-items { content-id: content-id }))
    )
    (match campaign
      campaign-data
        (match content
          content-data
            (begin
              (map-set campaign-content
                { campaign-id: campaign-id, content-id: content-id }
                { assigned-at: u0, performance-score: u0 }
              )
              (ok true)
            )
          err-content-not-found
        )
      err-invalid-status
    )
  )
)

(define-public (register-distribution-channel (agency-id uint) (channel-name (string-ascii 64)))
  (let
    (
      (new-dist-id (+ (var-get distribution-counter) u1))
    )
    (map-set distribution-channels
      { distribution-id: new-dist-id }
      {
        agency-id: agency-id,
        channel-name: channel-name,
        content-count: u0,
        performance-metric: u0
      }
    )
    (var-set distribution-counter new-dist-id)
    (ok new-dist-id)
  )
)

(define-public (update-campaign-performance (campaign-id uint) (reach uint) (engagement uint))
  (let ((campaign (map-get? campaigns { campaign-id: campaign-id })))
    (match campaign
      campaign-data
        (begin
          (map-set campaigns
            { campaign-id: campaign-id }
            (merge campaign-data
              {
                total-reach: reach,
                engagement-rate: engagement
              }
            )
          )
          (ok true)
        )
      err-invalid-status
    )
  )
)

(define-read-only (get-agency-info (agency-id uint))
  (map-get? agencies { agency-id: agency-id })
)

(define-read-only (get-content-info (content-id uint))
  (map-get? content-items { content-id: content-id })
)

(define-read-only (get-campaign-info (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-campaign-content-status (campaign-id uint) (content-id uint))
  (map-get? campaign-content { campaign-id: campaign-id, content-id: content-id })
)

(define-read-only (get-distribution-channel (distribution-id uint))
  (map-get? distribution-channels { distribution-id: distribution-id })
)

(define-read-only (get-total-content)
  (var-get content-id-counter)
)

(define-read-only (get-total-campaigns)
  (var-get campaign-counter)
)

