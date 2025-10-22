;; Property Registry Contract
;; Immutable property ownership and transaction records

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROPERTY-EXISTS (err u101))
(define-constant ERR-PROPERTY-NOT-FOUND (err u102))
(define-constant ERR-NOT-OWNER (err u103))
(define-constant ERR-LIEN-EXISTS (err u104))
(define-constant ERR-INVALID-TRANSFER (err u105))

(define-data-var property-counter uint u0)
(define-data-var transfer-counter uint u0)
(define-data-var lien-counter uint u0)

;; Property records
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 200),
    parcel-id: (string-ascii 50),
    area: uint,
    registered-at: uint,
    last-transfer: uint,
    metadata-hash: (string-ascii 64)
  }
)

;; Property transfers
(define-map transfers
  { transfer-id: uint }
  {
    property-id: uint,
    from-owner: principal,
    to-owner: principal,
    sale-price: uint,
    transfer-date: uint,
    transfer-type: (string-ascii 20)
  }
)

;; Liens and encumbrances
(define-map liens
  { lien-id: uint }
  {
    property-id: uint,
    lien-holder: principal,
    amount: uint,
    lien-type: (string-ascii 30),
    created-at: uint,
    released: bool
  }
)

;; Property to liens mapping
(define-map property-liens
  { property-id: uint, lien-id: uint }
  { active: bool }
)

;; Transfer history
(define-map property-history
  { property-id: uint, sequence: uint }
  { transfer-id: uint }
)

(define-map property-transfer-count
  { property-id: uint }
  { count: uint }
)

;; Authorized registrars
(define-map registrars
  { registrar: principal }
  {
    authorized: bool,
    authorized-at: uint,
    jurisdiction: (string-ascii 50)
  }
)

;; User property ownership
(define-map user-properties
  { owner: principal, index: uint }
  { property-id: uint }
)

(define-map user-property-count
  { owner: principal }
  { count: uint }
)

(define-private (is-property-owner (property-id uint))
  (match (map-get? properties { property-id: property-id })
    property (is-eq tx-sender (get owner property))
    false
  )
)

(define-private (is-registrar)
  (match (map-get? registrars { registrar: tx-sender })
    registrar-info (get authorized registrar-info)
    false
  )
)

(define-private (add-to-user-properties (owner principal) (property-id uint))
  (let
    (
      (current-count (default-to u0 (get count (map-get? user-property-count { owner: owner }))))
      (next-index (+ current-count u1))
    )
    (map-set user-properties
      { owner: owner, index: next-index }
      { property-id: property-id }
    )
    (map-set user-property-count
      { owner: owner }
      { count: next-index }
    )
  )
)

(define-private (add-transfer-to-history (property-id uint) (transfer-id uint))
  (let
    (
      (current-count (default-to u0 (get count (map-get? property-transfer-count { property-id: property-id }))))
      (next-seq (+ current-count u1))
    )
    (map-set property-history
      { property-id: property-id, sequence: next-seq }
      { transfer-id: transfer-id }
    )
    (map-set property-transfer-count
      { property-id: property-id }
      { count: next-seq }
    )
  )
)

;; Register new property
(define-public (register-property
    (address (string-ascii 200))
    (parcel-id (string-ascii 50))
    (area uint)
    (metadata-hash (string-ascii 64))
  )
  (let
    (
      (new-property-id (+ (var-get property-counter) u1))
    )
    (asserts! (is-registrar) ERR-NOT-AUTHORIZED)
    (var-set property-counter new-property-id)
    (map-set properties
      { property-id: new-property-id }
      {
        owner: tx-sender,
        address: address,
        parcel-id: parcel-id,
        area: area,
        registered-at: block-height,
        last-transfer: block-height,
        metadata-hash: metadata-hash
      }
    )
    (add-to-user-properties tx-sender new-property-id)
    (ok new-property-id)
  )
)

;; Transfer property ownership
(define-public (transfer-property
    (property-id uint)
    (new-owner principal)
    (sale-price uint)
    (transfer-type (string-ascii 20))
  )
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
      (new-transfer-id (+ (var-get transfer-counter) u1))
    )
    (asserts! (is-property-owner property-id) ERR-NOT-OWNER)
    (var-set transfer-counter new-transfer-id)
    (map-set transfers
      { transfer-id: new-transfer-id }
      {
        property-id: property-id,
        from-owner: tx-sender,
        to-owner: new-owner,
        sale-price: sale-price,
        transfer-date: block-height,
        transfer-type: transfer-type
      }
    )
    (map-set properties
      { property-id: property-id }
      (merge property {
        owner: new-owner,
        last-transfer: block-height
      })
    )
    (add-to-user-properties new-owner property-id)
    (add-transfer-to-history property-id new-transfer-id)
    (ok new-transfer-id)
  )
)

;; Record lien
(define-public (record-lien
    (property-id uint)
    (amount uint)
    (lien-type (string-ascii 30))
  )
  (let
    (
      (property (unwrap! (map-get? properties { property-id: property-id }) ERR-PROPERTY-NOT-FOUND))
      (new-lien-id (+ (var-get lien-counter) u1))
    )
    (asserts! (is-registrar) ERR-NOT-AUTHORIZED)
    (var-set lien-counter new-lien-id)
    (map-set liens
      { lien-id: new-lien-id }
      {
        property-id: property-id,
        lien-holder: tx-sender,
        amount: amount,
        lien-type: lien-type,
        created-at: block-height,
        released: false
      }
    )
    (map-set property-liens
      { property-id: property-id, lien-id: new-lien-id }
      { active: true }
    )
    (ok new-lien-id)
  )
)

;; Release lien
(define-public (release-lien (lien-id uint))
  (let
    (
      (lien (unwrap! (map-get? liens { lien-id: lien-id }) ERR-PROPERTY-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get lien-holder lien)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get released lien)) ERR-INVALID-TRANSFER)
    (map-set liens
      { lien-id: lien-id }
      (merge lien { released: true })
    )
    (map-set property-liens
      { property-id: (get property-id lien), lien-id: lien-id }
      { active: false }
    )
    (ok true)
  )
)

;; Add registrar
(define-public (add-registrar (registrar principal) (jurisdiction (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set registrars
      { registrar: registrar }
      {
        authorized: true,
        authorized-at: block-height,
        jurisdiction: jurisdiction
      }
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-transfer (transfer-id uint))
  (map-get? transfers { transfer-id: transfer-id })
)

(define-read-only (get-lien (lien-id uint))
  (map-get? liens { lien-id: lien-id })
)

(define-read-only (get-property-transfer-count (property-id uint))
  (map-get? property-transfer-count { property-id: property-id })
)

(define-read-only (get-user-property-count (owner principal))
  (map-get? user-property-count { owner: owner })
)

(define-read-only (get-stats)
  (ok {
    total-properties: (var-get property-counter),
    total-transfers: (var-get transfer-counter),
    total-liens: (var-get lien-counter)
  })
)


;; title: property-registry
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

