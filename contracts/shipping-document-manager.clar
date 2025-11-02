;; Shipping Document Manager
;; Digital bills of lading with ownership tracking

(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u102))

(define-data-var document-counter uint u0)

(define-map shipping-documents
  uint
  { issuer: principal, shipper: principal, consignee: principal, cargo-description: (string-utf8 200), current-owner: principal, delivered: bool }
)

(define-map ownership-transfers
  { document-id: uint, transfer-id: uint }
  { from: principal, to: principal, timestamp: uint }
)

(define-read-only (get-document (document-id uint))
  (map-get? shipping-documents document-id)
)

(define-read-only (verify-ownership (document-id uint) (owner principal))
  (match (map-get? shipping-documents document-id)
    doc (ok (is-eq (get current-owner doc) owner))
    err-not-found
  )
)

(define-public (issue-document (shipper principal) (consignee principal) (cargo-description (string-utf8 200)))
  (let ((document-id (+ (var-get document-counter) u1)))
    (map-set shipping-documents document-id {
      issuer: tx-sender,
      shipper: shipper,
      consignee: consignee,
      cargo-description: cargo-description,
      current-owner: shipper,
      delivered: false
    })
    (var-set document-counter document-id)
    (ok document-id)
  )
)

(define-public (transfer-ownership (document-id uint) (new-owner principal) (transfer-id uint))
  (let ((doc (unwrap! (map-get? shipping-documents document-id) err-not-found)))
    (asserts! (is-eq (get current-owner doc) tx-sender) err-not-authorized)
    (asserts! (not (get delivered doc)) err-not-authorized)
    (map-set shipping-documents document-id (merge doc { current-owner: new-owner }))
    (map-set ownership-transfers
      { document-id: document-id, transfer-id: transfer-id }
      { from: tx-sender, to: new-owner, timestamp: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (confirm-delivery (document-id uint))
  (let ((doc (unwrap! (map-get? shipping-documents document-id) err-not-found)))
    (asserts! (is-eq (get current-owner doc) tx-sender) err-not-authorized)
    (map-set shipping-documents document-id (merge doc { delivered: true }))
    (ok true)
  )
)
