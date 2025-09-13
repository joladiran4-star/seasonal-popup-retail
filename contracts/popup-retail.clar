;; title: popup-retail
;; version: 1.0.0
;; summary: Seasonal Pop-up Retail Management Contract
;; description: Manages temporary retail locations, permits, inventory, and sales tracking

;; constants
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-LOCATION (err u101))
(define-constant ERR-LOCATION-OCCUPIED (err u102))
(define-constant ERR-PERMIT-EXPIRED (err u103))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u104))
(define-constant ERR-INVALID-PRODUCT (err u105))
(define-constant ERR-LOCATION-NOT-FOUND (err u106))

;; data vars
(define-data-var next-location-id uint u1)
(define-data-var next-permit-id uint u1)
(define-data-var next-product-id uint u1)

;; data maps
(define-map locations
  uint
  {
    owner: principal,
    address: (string-ascii 100),
    size: uint,
    daily-rate: uint,
    is-available: bool
  }
)

(define-map permits
  uint
  {
    location-id: uint,
    tenant: principal,
    start-date: uint,
    end-date: uint,
    total-cost: uint,
    is-active: bool
  }
)

(define-map products
  uint
  {
    permit-id: uint,
    name: (string-ascii 50),
    price: uint,
    quantity: uint
  }
)

(define-map sales
  {permit-id: uint, product-id: uint}
  {
    quantity-sold: uint,
    total-revenue: uint
  }
)

;; public functions

;; Register a new location for popup retail
(define-public (register-location (address (string-ascii 100)) (size uint) (daily-rate uint))
  (let
    ((location-id (var-get next-location-id)))
    (map-set locations location-id {
      owner: tx-sender,
      address: address,
      size: size,
      daily-rate: daily-rate,
      is-available: true
    })
    (var-set next-location-id (+ location-id u1))
    (ok location-id)
  )
)

;; Apply for a permit to use a location
(define-public (apply-for-permit (location-id uint) (start-date uint) (end-date uint))
  (let
    ((location (unwrap! (map-get? locations location-id) ERR-LOCATION-NOT-FOUND))
     (permit-id (var-get next-permit-id))
     (duration (- end-date start-date))
     (total-cost (* duration (get daily-rate location))))
    (asserts! (get is-available location) ERR-LOCATION-OCCUPIED)
    (asserts! (> end-date start-date) ERR-INVALID-LOCATION)
    
    ;; Mark location as occupied
    (map-set locations location-id (merge location {is-available: false}))
    
    ;; Create permit
    (map-set permits permit-id {
      location-id: location-id,
      tenant: tx-sender,
      start-date: start-date,
      end-date: end-date,
      total-cost: total-cost,
      is-active: true
    })
    (var-set next-permit-id (+ permit-id u1))
    (ok permit-id)
  )
)

;; Add product to inventory
(define-public (add-product (permit-id uint) (name (string-ascii 50)) (price uint) (quantity uint))
  (let
    ((permit (unwrap! (map-get? permits permit-id) ERR-INVALID-LOCATION))
     (product-id (var-get next-product-id)))
    (asserts! (is-eq (get tenant permit) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get is-active permit) ERR-PERMIT-EXPIRED)
    
    (map-set products product-id {
      permit-id: permit-id,
      name: name,
      price: price,
      quantity: quantity
    })
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Process a sale
(define-public (process-sale (permit-id uint) (product-id uint) (quantity uint))
  (let
    ((permit (unwrap! (map-get? permits permit-id) ERR-INVALID-LOCATION))
     (product (unwrap! (map-get? products product-id) ERR-INVALID-PRODUCT))
     (current-sales (default-to {quantity-sold: u0, total-revenue: u0} 
                                (map-get? sales {permit-id: permit-id, product-id: product-id})))
     (sale-amount (* quantity (get price product))))
    
    (asserts! (is-eq (get tenant permit) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get permit-id product) permit-id) ERR-INVALID-PRODUCT)
    (asserts! (>= (get quantity product) quantity) ERR-INSUFFICIENT-INVENTORY)
    (asserts! (get is-active permit) ERR-PERMIT-EXPIRED)
    
    ;; Update inventory
    (map-set products product-id (merge product {
      quantity: (- (get quantity product) quantity)
    }))
    
    ;; Update sales record
    (map-set sales {permit-id: permit-id, product-id: product-id} {
      quantity-sold: (+ (get quantity-sold current-sales) quantity),
      total-revenue: (+ (get total-revenue current-sales) sale-amount)
    })
    
    (ok sale-amount)
  )
)

;; Terminate permit early
(define-public (terminate-permit (permit-id uint))
  (let
    ((permit (unwrap! (map-get? permits permit-id) ERR-INVALID-LOCATION)))
    (asserts! (is-eq (get tenant permit) tx-sender) ERR-UNAUTHORIZED)
    
    ;; Mark permit as inactive
    (map-set permits permit-id (merge permit {is-active: false}))
    
    ;; Mark location as available again
    (match (map-get? locations (get location-id permit))
      location (map-set locations (get location-id permit) (merge location {is-available: true}))
      false
    )
    (ok true)
  )
)

;; read only functions

(define-read-only (get-location (location-id uint))
  (map-get? locations location-id)
)

(define-read-only (get-permit (permit-id uint))
  (map-get? permits permit-id)
)

(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

(define-read-only (get-sales-data (permit-id uint) (product-id uint))
  (map-get? sales {permit-id: permit-id, product-id: product-id})
)

(define-read-only (get-available-locations)
  ;; This is a simplified version - in practice you'd want pagination
  (ok "Available locations can be queried by iterating through location IDs")
)

(define-read-only (calculate-permit-cost (location-id uint) (start-date uint) (end-date uint))
  (match (map-get? locations location-id)
    location (let
      ((duration (- end-date start-date)))
      (ok (* duration (get daily-rate location))))
    ERR-LOCATION-NOT-FOUND
  )
)
