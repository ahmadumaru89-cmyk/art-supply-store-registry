;; title: art_supply_store_registry
;; version: 1.0.0
;; summary: Smart contract for Art Supply Store Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map stores
  { store-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    address: (string-ascii 200),
    phone: (string-ascii 20),
    created-at: uint,
    is-active: bool
  }
)

(define-map inventory
  { store-id: uint, product-id: uint }
  {
    product-name: (string-ascii 100),
    category: (string-ascii 50),
    quantity: uint,
    price: uint,
    last-updated: uint
  }
)

(define-map store-owners
  { owner: principal }
  { store-id: uint }
)

(define-data-var next-store-id uint u1)
(define-data-var next-product-id uint u1)
(define-data-var total-stores uint u0)

(define-public (register-store (name (string-ascii 100)) (address (string-ascii 200)) (phone (string-ascii 20)))
  (let ((store-id (var-get next-store-id)))
    (if (is-some (map-get? store-owners { owner: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set stores
          { store-id: store-id }
          {
            name: name,
            owner: tx-sender,
            address: address,
            phone: phone,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (map-set store-owners { owner: tx-sender } { store-id: store-id })
        (var-set next-store-id (+ store-id u1))
        (var-set total-stores (+ (var-get total-stores) u1))
        (ok store-id)
      )
    )
  )
)

(define-public (add-product (store-id uint) (product-name (string-ascii 100)) (category (string-ascii 50)) (quantity uint) (price uint))
  (let ((store (map-get? stores { store-id: store-id })))
    (if (is-none store)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! store (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((product-id (var-get next-product-id)))
          (map-set inventory
            { store-id: store-id, product-id: product-id }
            {
              product-name: product-name,
              category: category,
              quantity: quantity,
              price: price,
              last-updated: burn-block-height
            }
          )
          (var-set next-product-id (+ product-id u1))
          (ok product-id)
        )
      )
    )
  )
)

(define-public (update-inventory (store-id uint) (product-id uint) (new-quantity uint))
  (let ((product (map-get? inventory { store-id: store-id, product-id: product-id })))
    (if (is-none product)
      (err ERR-NOT-FOUND)
      (let ((store (map-get? stores { store-id: store-id })))
        (if (not (is-eq (get owner (unwrap! store (err ERR-NOT-FOUND))) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set inventory
              { store-id: store-id, product-id: product-id }
              (merge (unwrap! product (err ERR-NOT-FOUND)) { quantity: new-quantity, last-updated: burn-block-height })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-store (store-id uint))
  (let ((store (map-get? stores { store-id: store-id })))
    (if (is-none store)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! store (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set stores
            { store-id: store-id }
            (merge (unwrap! store (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-product (store-id uint) (product-id uint))
  (map-get? inventory { store-id: store-id, product-id: product-id })
)

(define-read-only (get-store-count)
  (ok (var-get total-stores))
)
