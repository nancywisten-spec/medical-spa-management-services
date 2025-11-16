
(define-map appointments
  { appointment-id: uint }
  { client-id: principal, treatment-type: (string-ascii 64), therapist-id: principal, appointment-date: uint, status: (string-ascii 16) }
)

(define-map inventory
  { product-id: uint }
  { product-name: (string-ascii 64), category: (string-ascii 32), quantity: uint, reorder-level: uint }
)

(define-map compliance-records
  { record-id: uint }
  { compliance-type: (string-ascii 64), inspection-date: uint, inspector: principal, status: (string-ascii 16) }
)

(define-map marketing-campaigns
  { campaign-id: uint }
  { campaign-name: (string-ascii 64), start-date: uint, end-date: uint, budget: uint, active: bool }
)

(define-data-var next-appointment-id uint u0)
(define-data-var next-product-id uint u0)
(define-data-var next-record-id uint u0)
(define-data-var next-campaign-id uint u0)
(define-data-var spa-manager principal tx-sender)

(define-public (book-appointment (client-id principal) (treatment-type (string-ascii 64)) (therapist-id principal) (appointment-date uint))
  (begin
    (asserts! (> (len treatment-type) u0) (err u1))
    (let ((appointment-id (var-get next-appointment-id)))
      (begin
        (map-set appointments { appointment-id: appointment-id }
          { client-id: client-id, treatment-type: treatment-type, therapist-id: therapist-id, appointment-date: appointment-date, status: "booked" }
        )
        (var-set next-appointment-id (+ appointment-id u1))
        (ok appointment-id)
      )
    )
  )
)

(define-public (update-appointment-status (appointment-id uint) (new-status (string-ascii 16)))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (asserts! (is-some (map-get? appointments { appointment-id: appointment-id })) (err u3))
    (let ((appt (unwrap! (map-get? appointments { appointment-id: appointment-id }) (err u3))))
      (ok (map-set appointments { appointment-id: appointment-id }
        { client-id: (get client-id appt), treatment-type: (get treatment-type appt), therapist-id: (get therapist-id appt), appointment-date: (get appointment-date appt), status: new-status }
      ))
    )
  )
)

(define-public (add-inventory-item (product-name (string-ascii 64)) (category (string-ascii 32)) (quantity uint) (reorder-level uint))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (asserts! (> quantity u0) (err u4))
    (let ((product-id (var-get next-product-id)))
      (begin
        (map-set inventory { product-id: product-id }
          { product-name: product-name, category: category, quantity: quantity, reorder-level: reorder-level }
        )
        (var-set next-product-id (+ product-id u1))
        (ok product-id)
      )
    )
  )
)

(define-public (update-inventory (product-id uint) (new-quantity uint))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (asserts! (is-some (map-get? inventory { product-id: product-id })) (err u5))
    (let ((product (unwrap! (map-get? inventory { product-id: product-id }) (err u5))))
      (ok (map-set inventory { product-id: product-id }
        { product-name: (get product-name product), category: (get category product), quantity: new-quantity, reorder-level: (get reorder-level product) }
      ))
    )
  )
)

(define-public (record-compliance (compliance-type (string-ascii 64)) (inspection-date uint) (inspector principal) (status (string-ascii 16)))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (let ((record-id (var-get next-record-id)))
      (begin
        (map-set compliance-records { record-id: record-id }
          { compliance-type: compliance-type, inspection-date: inspection-date, inspector: inspector, status: status }
        )
        (var-set next-record-id (+ record-id u1))
        (ok record-id)
      )
    )
  )
)

(define-public (create-marketing-campaign (campaign-name (string-ascii 64)) (start-date uint) (end-date uint) (budget uint))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (asserts! (> end-date start-date) (err u6))
    (let ((campaign-id (var-get next-campaign-id)))
      (begin
        (map-set marketing-campaigns { campaign-id: campaign-id }
          { campaign-name: campaign-name, start-date: start-date, end-date: end-date, budget: budget, active: true }
        )
        (var-set next-campaign-id (+ campaign-id u1))
        (ok campaign-id)
      )
    )
  )
)

(define-public (deactivate-campaign (campaign-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get spa-manager)) (err u2))
    (asserts! (is-some (map-get? marketing-campaigns { campaign-id: campaign-id })) (err u7))
    (let ((campaign (unwrap! (map-get? marketing-campaigns { campaign-id: campaign-id }) (err u7))))
      (ok (map-set marketing-campaigns { campaign-id: campaign-id }
        { campaign-name: (get campaign-name campaign), start-date: (get start-date campaign), end-date: (get end-date campaign), budget: (get budget campaign), active: false }
      ))
    )
  )
)

(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments { appointment-id: appointment-id })
)

(define-read-only (get-inventory-item (product-id uint))
  (map-get? inventory { product-id: product-id })
)

(define-read-only (get-compliance-record (record-id uint))
  (map-get? compliance-records { record-id: record-id })
)

(define-read-only (get-marketing-campaign (campaign-id uint))
  (map-get? marketing-campaigns { campaign-id: campaign-id })
)

(define-read-only (get-spa-manager)
  (var-get spa-manager)
)

