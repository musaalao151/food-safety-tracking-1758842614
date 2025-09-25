;; Food Safety Tracking Contract
;; Record food production, processing, and distribution with quality certifications

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u402))
(define-constant ERR-INVALID-INPUT (err u403))
(define-constant ERR-ALREADY-EXISTS (err u404))
(define-constant ERR-EXPIRED (err u405))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var total-products uint u0)
(define-data-var total-certifications uint u0)

;; Data Maps
(define-map food-products
  { product-id: uint }
  {
    producer: principal,
    product-name: (string-ascii 100),
    origin-location: (string-ascii 100),
    production-date: uint,
    expiry-date: uint,
    batch-number: (string-ascii 50),
    quality-score: uint,
    certified: bool,
    status: (string-ascii 20)
  }
)

(define-map supply-chain-events
  { product-id: uint, event-index: uint }
  {
    event-type: (string-ascii 50),
    location: (string-ascii 100),
    timestamp: uint,
    handler: principal,
    temperature: (optional uint),
    quality-check: bool
  }
)

(define-map quality-certifications
  { certification-id: uint }
  {
    product-id: uint,
    certifier: principal,
    certification-type: (string-ascii 50),
    issue-date: uint,
    valid-until: uint,
    passed: bool
  }
)

;; Public Functions
(define-public (register-food-product (product-name (string-ascii 100)) (origin-location (string-ascii 100)) (production-date uint) (expiry-date uint) (batch-number (string-ascii 50)))
  (let ((product-id (var-get next-product-id)))
    (asserts! (> (len product-name) u0) ERR-INVALID-INPUT)
    (asserts! (> expiry-date production-date) ERR-INVALID-INPUT)
    
    (map-set food-products
      { product-id: product-id }
      {
        producer: tx-sender,
        product-name: product-name,
        origin-location: origin-location,
        production-date: production-date,
        expiry-date: expiry-date,
        batch-number: batch-number,
        quality-score: u100,
        certified: false,
        status: "produced"
      }
    )
    
    (var-set next-product-id (+ product-id u1))
    (var-set total-products (+ (var-get total-products) u1))
    (ok product-id)
  )
)

(define-public (add-supply-chain-event (product-id uint) (event-type (string-ascii 50)) (location (string-ascii 100)) (temperature (optional uint)))
  (let (
    (product-data (unwrap! (map-get? food-products { product-id: product-id }) ERR-NOT-FOUND))
    (event-index (+ (var-get total-certifications) stacks-block-height))
  )
    (map-set supply-chain-events
      { product-id: product-id, event-index: event-index }
      {
        event-type: event-type,
        location: location,
        timestamp: stacks-block-height,
        handler: tx-sender,
        temperature: temperature,
        quality-check: true
      }
    )
    
    (ok event-index)
  )
)

(define-public (certify-product (product-id uint) (certification-type (string-ascii 50)))
  (let (
    (product-data (unwrap! (map-get? food-products { product-id: product-id }) ERR-NOT-FOUND))
    (cert-id (+ (var-get total-certifications) u1))
  )
    (map-set quality-certifications
      { certification-id: cert-id }
      {
        product-id: product-id,
        certifier: tx-sender,
        certification-type: certification-type,
        issue-date: stacks-block-height,
        valid-until: (+ stacks-block-height u52560),
        passed: true
      }
    )
    
    (map-set food-products
      { product-id: product-id }
      (merge product-data { certified: true })
    )
    
    (var-set total-certifications cert-id)
    (ok cert-id)
  )
)

(define-public (update-product-status (product-id uint) (new-status (string-ascii 20)))
  (let ((product-data (unwrap! (map-get? food-products { product-id: product-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get producer product-data)) ERR-NOT-AUTHORIZED)
    
    (map-set food-products
      { product-id: product-id }
      (merge product-data { status: new-status })
    )
    
    (ok true)
  )
)

(define-public (initiate-recall (product-id uint) (reason (string-ascii 200)))
  (let ((product-data (unwrap! (map-get? food-products { product-id: product-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get producer product-data)) ERR-NOT-AUTHORIZED)
    
    (map-set food-products
      { product-id: product-id }
      (merge product-data { status: "recalled" })
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-food-product (product-id uint))
  (map-get? food-products { product-id: product-id })
)

(define-read-only (get-supply-chain-event (product-id uint) (event-index uint))
  (map-get? supply-chain-events { product-id: product-id, event-index: event-index })
)

(define-read-only (get-certification (certification-id uint))
  (map-get? quality-certifications { certification-id: certification-id })
)

(define-read-only (is-product-safe (product-id uint))
  (match (map-get? food-products { product-id: product-id })
    product-data
    (and (get certified product-data)
         (not (is-eq (get status product-data) "recalled"))
         (> (get expiry-date product-data) stacks-block-height))
    false
  )
)

(define-read-only (get-system-stats)
  {
    total-products: (var-get total-products),
    total-certifications: (var-get total-certifications),
    next-product-id: (var-get next-product-id)
  }
)
