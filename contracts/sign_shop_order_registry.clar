;; title: sign_shop_order_registry
;; version: 1.0.0
;; summary: Smart contract for Sign Shop Order Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-DUPLICATE-ORDER u409)

(define-data-var order-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map orders
  { order-id: uint }
  {
    customer-name: (string-ascii 100),
    order-description: (string-ascii 255),
    status: (string-ascii 20),
    total-cost: uint,
    created-at: uint,
    updated-at: uint,
    created-by: principal
  }
)

(define-map order-tracking
  { order-id: uint }
  {
    design-approved: bool,
    materials-received: bool,
    production-started: bool,
    quality-checked: bool,
    ready-for-pickup: bool
  }
)

(define-map customer-orders
  { customer: principal }
  { order-ids: (list 100 uint) }
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-order-tracking (order-id uint))
  (map-get? order-tracking { order-id: order-id })
)

(define-read-only (get-customer-orders (customer principal))
  (map-get? customer-orders { customer: customer })
)

(define-public (create-order
  (customer-name (string-ascii 100))
  (order-description (string-ascii 255))
  (total-cost uint)
)
  (let
    (
      (new-order-id (+ (var-get order-counter) u1))
    )
    (map-set orders
      { order-id: new-order-id }
      {
        customer-name: customer-name,
        order-description: order-description,
        status: "pending",
        total-cost: total-cost,
        created-at: burn-block-height,
        updated-at: burn-block-height,
        created-by: tx-sender
      }
    )
    (map-set order-tracking
      { order-id: new-order-id }
      {
        design-approved: false,
        materials-received: false,
        production-started: false,
        quality-checked: false,
        ready-for-pickup: false
      }
    )
    (var-set order-counter new-order-id)
    (ok new-order-id)
  )
)

(define-public (update-order-status
  (order-id uint)
  (new-status (string-ascii 20))
)
  (let
    (
      (order (map-get? orders { order-id: order-id }))
    )
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set orders
            { order-id: order-id }
            (merge (unwrap-panic order) { status: new-status, updated-at: burn-block-height })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (mark-tracking-step
  (order-id uint)
  (step (string-ascii 20))
)
  (let
    (
      (tracking (map-get? order-tracking { order-id: order-id }))
    )
    (if (is-none tracking)
      (err ERR-NOT-FOUND)
      (begin
        (if (is-eq step "design-approved")
          (map-set order-tracking
            { order-id: order-id }
            (merge (unwrap-panic tracking) { design-approved: true })
          )
          (if (is-eq step "materials-received")
            (map-set order-tracking
              { order-id: order-id }
              (merge (unwrap-panic tracking) { materials-received: true })
            )
            (if (is-eq step "production-started")
              (map-set order-tracking
                { order-id: order-id }
                (merge (unwrap-panic tracking) { production-started: true })
              )
              (if (is-eq step "quality-checked")
                (map-set order-tracking
                  { order-id: order-id }
                  (merge (unwrap-panic tracking) { quality-checked: true })
                )
                (if (is-eq step "ready-for-pickup")
                  (map-set order-tracking
                    { order-id: order-id }
                    (merge (unwrap-panic tracking) { ready-for-pickup: true })
                  )
                  false
                )
              )
            )
          )
        )
        (ok true)
      )
    )
  )
)

(define-public (cancel-order (order-id uint))
  (let
    (
      (order (map-get? orders { order-id: order-id }))
    )
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set orders
            { order-id: order-id }
            (merge (unwrap-panic order) { status: "cancelled" })
          )
          (ok true)
        )
      )
    )
  )
)
