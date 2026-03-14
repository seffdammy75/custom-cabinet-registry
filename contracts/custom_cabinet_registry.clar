;; title: custom_cabinet_registry
;; version: 1.0.0
;; summary: Smart contract for Custom Cabinet Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-cabinet-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map cabinets
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    material: (string-ascii 50),
    width: uint,
    height: uint,
    depth: uint,
    color: (string-ascii 30),
    price: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map cabinet-orders
  { order-id: uint }
  {
    cabinet-id: uint,
    buyer: principal,
    quantity: uint,
    total-price: uint,
    status: (string-ascii 20),
    ordered-at: uint
  }
)

(define-data-var next-order-id uint u1)

(define-public (register-cabinet (name (string-ascii 100)) (description (string-ascii 500)) (material (string-ascii 50)) (width uint) (height uint) (depth uint) (color (string-ascii 30)) (price uint))
  (let ((cabinet-id (var-get next-cabinet-id)))
    (map-set cabinets
      { id: cabinet-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        material: material,
        width: width,
        height: height,
        depth: depth,
        color: color,
        price: price,
        created-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (var-set next-cabinet-id (+ cabinet-id u1))
    (ok cabinet-id)
  )
)

(define-public (update-cabinet (cabinet-id uint) (name (string-ascii 100)) (price uint))
  (let ((cabinet (map-get? cabinets { id: cabinet-id })))
    (if (is-none cabinet)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (get owner (unwrap-panic cabinet))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set cabinets
            { id: cabinet-id }
            (merge (unwrap-panic cabinet) { name: name, price: price, updated-at: burn-block-height })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (place-order (cabinet-id uint) (quantity uint))
  (let ((cabinet (map-get? cabinets { id: cabinet-id })) (order-id (var-get next-order-id)))
    (if (is-none cabinet)
      (err ERR-NOT-FOUND)
      (begin
        (map-set cabinet-orders
          { order-id: order-id }
          {
            cabinet-id: cabinet-id,
            buyer: tx-sender,
            quantity: quantity,
            total-price: (* (get price (unwrap-panic cabinet)) quantity),
            status: "pending",
            ordered-at: burn-block-height
          }
        )
        (var-set next-order-id (+ order-id u1))
        (ok order-id)
      )
    )
  )
)

(define-public (fulfill-order (order-id uint))
  (let ((order (map-get? cabinet-orders { order-id: order-id })))
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender (var-get contract-owner)))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set cabinet-orders
            { order-id: order-id }
            (merge (unwrap-panic order) { status: "fulfilled" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-cabinet (cabinet-id uint))
  (map-get? cabinets { id: cabinet-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? cabinet-orders { order-id: order-id })
)

(define-read-only (get-cabinet-count)
  (ok (var-get next-cabinet-id))
)
