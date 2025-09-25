;; Property Title Examination Platform
;; Handles ownership verification, lien searches, and closing facilitation

;; Data Variables
(define-data-var title-examiner principal tx-sender)
(define-data-var next-title-id uint u1)
(define-data-var next-lien-id uint u1)
(define-data-var next-closing-id uint u1)

;; Data Maps
(define-map property-titles
  { title-id: uint }
  {
    property-address: (string-ascii 200),
    current-owner: principal,
    previous-owner: (optional principal),
    legal-description: (string-ascii 500),
    title-status: (string-ascii 20),
    examination-date: uint,
    examiner: principal,
    verified: bool
  }
)

(define-map property-liens
  { lien-id: uint }
  {
    title-id: uint,
    lienholder: (string-ascii 100),
    lien-amount: uint,
    lien-type: (string-ascii 50),
    filing-date: uint,
    status: (string-ascii 20),
    priority: uint
  }
)

(define-map title-insurance
  { title-id: uint }
  {
    policy-number: (string-ascii 50),
    insurer: (string-ascii 100),
    coverage-amount: uint,
    premium: uint,
    effective-date: uint,
    expiration-date: uint,
    active: bool
  }
)

(define-map closing-transactions
  { closing-id: uint }
  {
    title-id: uint,
    buyer: principal,
    seller: principal,
    purchase-price: uint,
    closing-date: uint,
    title-agent: principal,
    status: (string-ascii 20),
    documents-complete: bool
  }
)

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-TITLE-NOT-FOUND (err u101))
(define-constant ERR-LIEN-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-TITLE-NOT-VERIFIED (err u104))
(define-constant ERR-CLOSING-NOT-FOUND (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

;; Private Functions
(define-private (calculate-insurance-premium (coverage-amount uint))
  (/ (* coverage-amount u5) u1000)
)

(define-private (verify-title-clear (title-id uint))
  (let ((active-liens (filter-active-liens title-id)))
    (is-eq (len active-liens) u0)
  )
)

(define-private (filter-active-liens (title-id uint))
  ;; Simplified implementation - in practice would iterate through liens
  (list)
)

;; Public Functions
(define-public (create-title-record (property-address (string-ascii 200)) (current-owner principal) (legal-description (string-ascii 500)))
  (let ((title-id (var-get next-title-id)))
    (asserts! (is-eq tx-sender (var-get title-examiner)) ERR-NOT-AUTHORIZED)
    
    (map-set property-titles
      { title-id: title-id }
      {
        property-address: property-address,
        current-owner: current-owner,
        previous-owner: none,
        legal-description: legal-description,
        title-status: "pending",
        examination-date: stacks-block-height,
        examiner: tx-sender,
        verified: false
      }
    )
    
    (var-set next-title-id (+ title-id u1))
    (ok title-id)
  )
)

(define-public (record-lien (title-id uint) (lienholder (string-ascii 100)) (lien-amount uint) (lien-type (string-ascii 50)) (priority uint))
  (let ((lien-id (var-get next-lien-id))
        (title (unwrap! (map-get? property-titles { title-id: title-id }) ERR-TITLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get title-examiner)) ERR-NOT-AUTHORIZED)
    (asserts! (> lien-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set property-liens
      { lien-id: lien-id }
      {
        title-id: title-id,
        lienholder: lienholder,
        lien-amount: lien-amount,
        lien-type: lien-type,
        filing-date: stacks-block-height,
        status: "active",
        priority: priority
      }
    )
    
    (var-set next-lien-id (+ lien-id u1))
    (ok lien-id)
  )
)

(define-public (verify-ownership (title-id uint))
  (let ((title (unwrap! (map-get? property-titles { title-id: title-id }) ERR-TITLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get title-examiner)) ERR-NOT-AUTHORIZED)
    
    (map-set property-titles
      { title-id: title-id }
      (merge title {
        title-status: "verified",
        verified: true
      })
    )
    
    (ok true)
  )
)

(define-public (create-title-insurance (title-id uint) (policy-number (string-ascii 50)) (insurer (string-ascii 100)) (coverage-amount uint))
  (let ((title (unwrap! (map-get? property-titles { title-id: title-id }) ERR-TITLE-NOT-FOUND))
        (premium (calculate-insurance-premium coverage-amount)))
    (asserts! (get verified title) ERR-TITLE-NOT-VERIFIED)
    (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
    
    (map-set title-insurance
      { title-id: title-id }
      {
        policy-number: policy-number,
        insurer: insurer,
        coverage-amount: coverage-amount,
        premium: premium,
        effective-date: stacks-block-height,
        expiration-date: (+ stacks-block-height u52560), ;; ~1 year in blocks
        active: true
      }
    )
    
    (ok premium)
  )
)

(define-public (initiate-closing (title-id uint) (buyer principal) (seller principal) (purchase-price uint))
  (let ((closing-id (var-get next-closing-id))
        (title (unwrap! (map-get? property-titles { title-id: title-id }) ERR-TITLE-NOT-FOUND)))
    (asserts! (get verified title) ERR-TITLE-NOT-VERIFIED)
    (asserts! (is-eq (get current-owner title) seller) ERR-NOT-AUTHORIZED)
    (asserts! (> purchase-price u0) ERR-INVALID-AMOUNT)
    
    (map-set closing-transactions
      { closing-id: closing-id }
      {
        title-id: title-id,
        buyer: buyer,
        seller: seller,
        purchase-price: purchase-price,
        closing-date: stacks-block-height,
        title-agent: tx-sender,
        status: "in-progress",
        documents-complete: false
      }
    )
    
    (var-set next-closing-id (+ closing-id u1))
    (ok closing-id)
  )
)

(define-public (complete-closing (closing-id uint))
  (let ((closing (unwrap! (map-get? closing-transactions { closing-id: closing-id }) ERR-CLOSING-NOT-FOUND))
        (title (unwrap! (map-get? property-titles { title-id: (get title-id closing) }) ERR-TITLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get title-agent closing)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status closing) "in-progress") ERR-INVALID-STATUS)
    
    ;; Update title ownership
    (map-set property-titles
      { title-id: (get title-id closing) }
      (merge title {
        current-owner: (get buyer closing),
        previous-owner: (some (get current-owner title))
      })
    )
    
    ;; Update closing status
    (map-set closing-transactions
      { closing-id: closing-id }
      (merge closing {
        status: "completed",
        documents-complete: true
      })
    )
    
    (ok true)
  )
)

(define-public (release-lien (lien-id uint))
  (let ((lien (unwrap! (map-get? property-liens { lien-id: lien-id }) ERR-LIEN-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get title-examiner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status lien) "active") ERR-INVALID-STATUS)
    
    (map-set property-liens
      { lien-id: lien-id }
      (merge lien { status: "released" })
    )
    
    (ok true)
  )
)

(define-public (update-title-status (title-id uint) (new-status (string-ascii 20)))
  (let ((title (unwrap! (map-get? property-titles { title-id: title-id }) ERR-TITLE-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get title-examiner)) ERR-NOT-AUTHORIZED)
    
    (map-set property-titles
      { title-id: title-id }
      (merge title { title-status: new-status })
    )
    
    (ok new-status)
  )
)

;; Read-only Functions
(define-read-only (get-title-record (title-id uint))
  (map-get? property-titles { title-id: title-id })
)

(define-read-only (get-property-liens (lien-id uint))
  (map-get? property-liens { lien-id: lien-id })
)

(define-read-only (get-title-insurance (title-id uint))
  (map-get? title-insurance { title-id: title-id })
)

(define-read-only (get-closing-transaction (closing-id uint))
  (map-get? closing-transactions { closing-id: closing-id })
)

(define-read-only (get-title-examiner)
  (var-get title-examiner)
)

(define-read-only (get-next-title-id)
  (var-get next-title-id)
)

(define-read-only (get-next-lien-id)
  (var-get next-lien-id)
)

(define-read-only (get-next-closing-id)
  (var-get next-closing-id)
)


;; title: title-examination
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

