(define-constant ERR-NOT-AUTHORIZED u100)
(define-constant ERR-PRODUCT-NOT-FOUND u101)
(define-constant ERR-INVALID-STATE u102)
(define-constant ERR-QUALITY-CHECK-FAILED u103)

(define-data-var contract-owner principal tx-sender)

;; Product data structure
(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    origin: (string-ascii 100),
    current-holder: principal,
    status: (string-ascii 20), ;; e.g., "produced", "shipped", "delivered"
    quality-passed: bool,
    price: uint
  }
)

;; Track milestones for a product
(define-map milestones
  { product-id: uint, milestone-id: uint }
  {
    description: (string-ascii 100),
    completed: bool,
    payment-amount: uint,
    recipient: principal
  }
)

;; Counter for product IDs
(define-data-var product-counter uint u0)

;; Register a new product
(define-public (register-product (name (string-ascii 50)) (origin (string-ascii 100)) (price uint))
  (let
    ((product-id (+ (var-get product-counter) u1)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-NOT-AUTHORIZED))
    (map-insert products
      { product-id: product-id }
      {
        name: name,
        origin: origin,
        current-holder: tx-sender,
        status: "produced",
        quality-passed: false,
        price: price
      }
    )
    (var-set product-counter product-id)
    (ok product-id)
  )
)

;; Transfer product to new holder
(define-public (transfer-product (product-id uint) (new-holder principal))
  (let
    ((product (unwrap! (map-get? products { product-id: product-id }) (err ERR-PRODUCT-NOT-FOUND))))
    (asserts! (is-eq tx-sender (get current-holder product)) (err ERR-NOT-AUTHORIZED))
    (asserts! (is-eq (get status product) "produced") (err ERR-INVALID-STATE))
    (map-set products
      { product-id: product-id }
      (merge product { current-holder: new-holder, status: "shipped" })
    )
    (ok true)
  )
)

;; Add a milestone for a product
(define-public (add-milestone (product-id uint) (milestone-id uint) (description (string-ascii 100)) (payment-amount uint) (recipient principal))
  (let
    ((product (unwrap! (map-get? products { product-id: product-id }) (err ERR-PRODUCT-NOT-FOUND))))
    (asserts! (is-eq tx-sender (get current-holder product)) (err ERR-NOT-AUTHORIZED))
    (map-insert milestones
      { product-id: product-id, milestone-id: milestone-id }
      {
        description: description,
        completed: false,
        payment-amount: payment-amount,
        recipient: recipient
      }
    )
    (ok true)
  )
)

;; Complete a milestone and trigger payment
(define-public (complete-milestone (product-id uint) (milestone-id uint))
  (let
    ((product (unwrap! (map-get? products { product-id: product-id }) (err ERR-PRODUCT-NOT-FOUND)))
     (milestone (unwrap! (map-get? milestones { product-id: product-id, milestone-id: milestone-id }) (err ERR-INVALID-STATE))))
    (asserts! (is-eq tx-sender (get current-holder product)) (err ERR-NOT-AUTHORIZED))
    (asserts! (not (get completed milestone)) (err ERR-INVALID-STATE))
    ;; Simulate payment (in a real scenario, integrate STX transfer or sBTC)
    (map-set milestones
      { product-id: product-id, milestone-id: milestone-id }
      (merge milestone { completed: true })
    )
    (if (is-eq (get status product) "shipped")
      (begin
        (map-set products
          { product-id: product-id }
          (merge product { status: "delivered" })
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Perform quality check (simulated oracle input)
(define-public (perform-quality-check (product-id uint) (passed bool))
  (let
    ((product (unwrap! (map-get? products { product-id: product-id }) (err ERR-PRODUCT-NOT-FOUND))))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-NOT-AUTHORIZED))
    (map-set products
      { product-id: product-id }
      (merge product { quality-passed: passed })
    )
    (ok passed)
  )
)

;; Read-only: Get product details
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

;; Read-only: Get milestone details
(define-read-only (get-milestone (product-id uint) (milestone-id uint))
  (map-get? milestones { product-id: product-id, milestone-id: milestone-id })
)