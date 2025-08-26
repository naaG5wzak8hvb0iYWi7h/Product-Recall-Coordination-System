;; Supplier Liability Tracking Contract
;; Manages cost allocation, liability assignment, and financial settlements

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u400))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u401))
(define-constant ERR-LIABILITY-NOT-FOUND (err u402))
(define-constant ERR-INVALID-PERCENTAGE (err u403))
(define-constant ERR-INVALID-STATUS (err u404))
(define-constant ERR-INVALID-INPUT (err u405))
(define-constant ERR-SETTLEMENT-ALREADY-PROCESSED (err u406))
(define-constant ERR-INSUFFICIENT-FUNDS (err u407))
(define-constant ERR-DISPUTE-ACTIVE (err u408))
(define-constant ERR-INVALID-FAULT-LEVEL (err u409))

;; Data Variables
(define-data-var next-liability-id uint u1)
(define-data-var next-settlement-id uint u1)
(define-data-var total-liability-cases uint u0)
(define-data-var total-settlements uint u0)
(define-data-var total-disputed-amount uint u0)

;; Data Maps
(define-map suppliers
  { supplier-id: principal }
  {
    company-name: (string-ascii 100),
    supplier-type: (string-ascii 50), ;; manufacturer, distributor, retailer, etc.
    registration-date: uint,
    total-liability-cases: uint,
    total-liability-amount: uint,
    total-settlements-paid: uint,
    credit-rating: uint, ;; 1-10 scale
    insurance-coverage: uint,
    is-active: bool,
    last-updated: uint
  }
)

(define-map liability-cases
  { liability-id: uint }
  {
    recall-id: uint,
    case-title: (string-ascii 100),
    total-cost: uint,
    fault-determination: (string-ascii 200),
    liability-assignments: (list 10 { supplier: principal, percentage: uint, amount: uint }),
    case-status: (string-ascii 20),
    investigation-notes: (string-ascii 500),
    created-date: uint,
    resolved-date: (optional uint),
    created-by: principal,
    assigned-investigator: (optional principal)
  }
)

(define-map supplier-liabilities
  { supplier-id: principal, liability-id: uint }
  {
    assigned-percentage: uint,
    assigned-amount: uint,
    fault-category: (string-ascii 50),
    fault-severity: uint, ;; 1-5 scale
    evidence-summary: (string-ascii 300),
    dispute-status: (string-ascii 20),
    settlement-status: (string-ascii 20),
    assigned-date: uint
  }
)

(define-map settlements
  { settlement-id: uint }
  {
    liability-id: uint,
    payer-supplier: principal,
    recipient: principal, ;; Could be another supplier or the contract owner
    settlement-amount: uint,
    settlement-type: (string-ascii 30), ;; direct-payment, insurance-claim, etc.
    payment-method: (string-ascii 20),
    settlement-date: uint,
    settlement-status: (string-ascii 20),
    payment-reference: (string-ascii 100),
    processed-by: principal
  }
)

(define-map recall-costs
  { recall-id: uint }
  {
    notification-costs: uint,
    return-processing-costs: uint,
    refund-amounts: uint,
    investigation-costs: uint,
    regulatory-fines: uint,
    legal-costs: uint,
    brand-damage-costs: uint,
    total-costs: uint,
    cost-breakdown-complete: bool,
    last-updated: uint
  }
)

(define-map disputes
  { liability-id: uint, supplier-id: principal }
  {
    dispute-reason: (string-ascii 200),
    disputed-amount: uint,
    dispute-status: (string-ascii 20),
    filed-date: uint,
    resolution-date: (optional uint),
    arbitrator: (optional principal),
    resolution-notes: (string-ascii 300)
  }
)

(define-map authorized-investigators
  { investigator: principal }
  {
    is-authorized: bool,
    specialization: (string-ascii 50),
    cases-handled: uint,
    authorization-date: uint
  }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-authorized-investigator)
  (or
    (is-contract-owner)
    (default-to false (get is-authorized (map-get? authorized-investigators { investigator: tx-sender })))
  )
)

;; Validation Functions
(define-private (is-valid-case-status (status (string-ascii 20)))
  (or
    (is-eq status "investigating")
    (is-eq status "fault-determined")
    (is-eq status "disputed")
    (is-eq status "settled")
    (is-eq status "closed")
  )
)

(define-private (is-valid-settlement-status (status (string-ascii 20)))
  (or
    (is-eq status "pending")
    (is-eq status "approved")
    (is-eq status "paid")
    (is-eq status "failed")
    (is-eq status "disputed")
  )
)

(define-private (is-valid-dispute-status (status (string-ascii 20)))
  (or
    (is-eq status "filed")
    (is-eq status "under-review")
    (is-eq status "mediation")
    (is-eq status "arbitration")
    (is-eq status "resolved")
    (is-eq status "dismissed")
  )
)

(define-private (is-valid-fault-severity (severity uint))
  (and (>= severity u1) (<= severity u5))
)

;; Helper Functions
(define-private (calculate-liability-amount (total-cost uint) (percentage uint))
  (/ (* total-cost percentage) u100)
)

(define-private (validate-percentage-total (assignments (list 10 { supplier: principal, percentage: uint, amount: uint })))
  (let ((total-percentage (fold sum-percentages assignments u0)))
    (<= total-percentage u100)
  )
)

(define-private (sum-percentages (assignment { supplier: principal, percentage: uint, amount: uint }) (acc uint))
  (+ acc (get percentage assignment))
)

(define-private (update-supplier-liability-stats (supplier-id principal) (amount uint))
  (match (map-get? suppliers { supplier-id: supplier-id })
    supplier-data (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier-data {
        total-liability-cases: (+ (get total-liability-cases supplier-data) u1),
        total-liability-amount: (+ (get total-liability-amount supplier-data) amount),
        last-updated: block-height
      })
    )
    false
  )
)

;; Public Functions

;; Register supplier
(define-public (register-supplier
  (supplier-id principal)
  (company-name (string-ascii 100))
  (supplier-type (string-ascii 50))
  (credit-rating uint)
  (insurance-coverage uint))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (asserts! (> (len company-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len supplier-type) u0) ERR-INVALID-INPUT)
    (asserts! (and (>= credit-rating u1) (<= credit-rating u10)) ERR-INVALID-INPUT)

    (map-set suppliers
      { supplier-id: supplier-id }
      {
        company-name: company-name,
        supplier-type: supplier-type,
        registration-date: block-height,
        total-liability-cases: u0,
        total-liability-amount: u0,
        total-settlements-paid: u0,
        credit-rating: credit-rating,
        insurance-coverage: insurance-coverage,
        is-active: true,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Authorize investigator
(define-public (authorize-investigator (investigator principal) (specialization (string-ascii 50)))
  (begin
    (asserts! (is-contract-owner) ERR-NOT-AUTHORIZED)
    (map-set authorized-investigators
      { investigator: investigator }
      {
        is-authorized: true,
        specialization: specialization,
        cases-handled: u0,
        authorization-date: block-height
      }
    )
    (ok true)
  )
)

;; Create liability case
(define-public (create-liability-case
  (recall-id uint)
  (case-title (string-ascii 100))
  (total-cost uint)
  (fault-determination (string-ascii 200)))
  (let ((liability-id (var-get next-liability-id)))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
      (asserts! (> (len case-title) u0) ERR-INVALID-INPUT)
      (asserts! (> total-cost u0) ERR-INVALID-INPUT)
      (asserts! (> (len fault-determination) u0) ERR-INVALID-INPUT)

      (map-set liability-cases
        { liability-id: liability-id }
        {
          recall-id: recall-id,
          case-title: case-title,
          total-cost: total-cost,
          fault-determination: fault-determination,
          liability-assignments: (list),
          case-status: "investigating",
          investigation-notes: "",
          created-date: block-height,
          resolved-date: none,
          created-by: tx-sender,
          assigned-investigator: (some tx-sender)
        }
      )

      (var-set next-liability-id (+ liability-id u1))
      (var-set total-liability-cases (+ (var-get total-liability-cases) u1))

      (ok liability-id)
    )
  )
)

;; Assign liability to supplier
(define-public (assign-supplier-liability
  (liability-id uint)
  (supplier-id principal)
  (assigned-percentage uint)
  (fault-category (string-ascii 50))
  (fault-severity uint)
  (evidence-summary (string-ascii 300)))
  (let ((case-data (unwrap! (map-get? liability-cases { liability-id: liability-id }) ERR-LIABILITY-NOT-FOUND))
        (assigned-amount (calculate-liability-amount (get total-cost case-data) assigned-percentage)))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
      (asserts! (<= assigned-percentage u100) ERR-INVALID-PERCENTAGE)
      (asserts! (is-valid-fault-severity fault-severity) ERR-INVALID-FAULT-LEVEL)
      (asserts! (is-some (map-get? suppliers { supplier-id: supplier-id })) ERR-SUPPLIER-NOT-FOUND)

      ;; Create supplier liability record
      (map-set supplier-liabilities
        { supplier-id: supplier-id, liability-id: liability-id }
        {
          assigned-percentage: assigned-percentage,
          assigned-amount: assigned-amount,
          fault-category: fault-category,
          fault-severity: fault-severity,
          evidence-summary: evidence-summary,
          dispute-status: "none",
          settlement-status: "pending",
          assigned-date: block-height
        }
      )

      ;; Update supplier stats
      (update-supplier-liability-stats supplier-id assigned-amount)

      (ok assigned-amount)
    )
  )
)

;; Update case status
(define-public (update-case-status (liability-id uint) (new-status (string-ascii 20)) (notes (string-ascii 500)))
  (let ((case-data (unwrap! (map-get? liability-cases { liability-id: liability-id }) ERR-LIABILITY-NOT-FOUND)))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
      (asserts! (is-valid-case-status new-status) ERR-INVALID-STATUS)

      (map-set liability-cases
        { liability-id: liability-id }
        (merge case-data {
          case-status: new-status,
          investigation-notes: notes,
          resolved-date: (if (or (is-eq new-status "settled") (is-eq new-status "closed"))
                           (some block-height)
                           (get resolved-date case-data))
        })
      )
      (ok true)
    )
  )
)

;; Create settlement
(define-public (create-settlement
  (liability-id uint)
  (payer-supplier principal)
  (recipient principal)
  (settlement-amount uint)
  (settlement-type (string-ascii 30))
  (payment-method (string-ascii 20)))
  (let ((settlement-id (var-get next-settlement-id)))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
      (asserts! (> settlement-amount u0) ERR-INVALID-INPUT)
      (asserts! (is-some (map-get? liability-cases { liability-id: liability-id })) ERR-LIABILITY-NOT-FOUND)
      (asserts! (is-some (map-get? suppliers { supplier-id: payer-supplier })) ERR-SUPPLIER-NOT-FOUND)

      (map-set settlements
        { settlement-id: settlement-id }
        {
          liability-id: liability-id,
          payer-supplier: payer-supplier,
          recipient: recipient,
          settlement-amount: settlement-amount,
          settlement-type: settlement-type,
          payment-method: payment-method,
          settlement-date: block-height,
          settlement-status: "pending",
          payment-reference: "",
          processed-by: tx-sender
        }
      )

      (var-set next-settlement-id (+ settlement-id u1))
      (var-set total-settlements (+ (var-get total-settlements) u1))

      (ok settlement-id)
    )
  )
)

;; Process settlement payment
(define-public (process-settlement-payment (settlement-id uint) (payment-reference (string-ascii 100)))
  (let ((settlement-data (unwrap! (map-get? settlements { settlement-id: settlement-id }) ERR-LIABILITY-NOT-FOUND)))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)
      (asserts! (not (is-eq (get settlement-status settlement-data) "paid")) ERR-SETTLEMENT-ALREADY-PROCESSED)

      ;; Update settlement status
      (map-set settlements
        { settlement-id: settlement-id }
        (merge settlement-data {
          settlement-status: "paid",
          payment-reference: payment-reference
        })
      )

      ;; Update supplier settlement stats
      (match (map-get? suppliers { supplier-id: (get payer-supplier settlement-data) })
        supplier-data (map-set suppliers
          { supplier-id: (get payer-supplier settlement-data) }
          (merge supplier-data {
            total-settlements-paid: (+ (get total-settlements-paid supplier-data) (get settlement-amount settlement-data)),
            last-updated: block-height
          })
        )
        false
      )

      (ok true)
    )
  )
)

;; File dispute
(define-public (file-dispute
  (liability-id uint)
  (supplier-id principal)
  (dispute-reason (string-ascii 200))
  (disputed-amount uint))
  (begin
    (asserts! (or (is-eq tx-sender supplier-id) (is-authorized-investigator)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len dispute-reason) u0) ERR-INVALID-INPUT)
    (asserts! (> disputed-amount u0) ERR-INVALID-INPUT)
    (asserts! (is-some (map-get? supplier-liabilities { supplier-id: supplier-id, liability-id: liability-id })) ERR-LIABILITY-NOT-FOUND)

    (map-set disputes
      { liability-id: liability-id, supplier-id: supplier-id }
      {
        dispute-reason: dispute-reason,
        disputed-amount: disputed-amount,
        dispute-status: "filed",
        filed-date: block-height,
        resolution-date: none,
        arbitrator: none,
        resolution-notes: ""
      }
    )

    ;; Update supplier liability dispute status
    (match (map-get? supplier-liabilities { supplier-id: supplier-id, liability-id: liability-id })
      liability-data (map-set supplier-liabilities
        { supplier-id: supplier-id, liability-id: liability-id }
        (merge liability-data { dispute-status: "active" })
      )
      false
    )

    (var-set total-disputed-amount (+ (var-get total-disputed-amount) disputed-amount))
    (ok true)
  )
)

;; Record recall costs
(define-public (record-recall-costs
  (recall-id uint)
  (notification-costs uint)
  (return-processing-costs uint)
  (refund-amounts uint)
  (investigation-costs uint)
  (regulatory-fines uint)
  (legal-costs uint)
  (brand-damage-costs uint))
  (let ((total-costs (+ (+ (+ notification-costs return-processing-costs) (+ refund-amounts investigation-costs))
                       (+ (+ regulatory-fines legal-costs) brand-damage-costs))))
    (begin
      (asserts! (is-authorized-investigator) ERR-NOT-AUTHORIZED)

      (map-set recall-costs
        { recall-id: recall-id }
        {
          notification-costs: notification-costs,
          return-processing-costs: return-processing-costs,
          refund-amounts: refund-amounts,
          investigation-costs: investigation-costs,
          regulatory-fines: regulatory-fines,
          legal-costs: legal-costs,
          brand-damage-costs: brand-damage-costs,
          total-costs: total-costs,
          cost-breakdown-complete: true,
          last-updated: block-height
        }
      )

      (ok total-costs)
    )
  )
)

;; Read-only Functions

;; Get supplier details
(define-read-only (get-supplier (supplier-id principal))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get liability case
(define-read-only (get-liability-case (liability-id uint))
  (map-get? liability-cases { liability-id: liability-id })
)

;; Get supplier liability
(define-read-only (get-supplier-liability (supplier-id principal) (liability-id uint))
  (map-get? supplier-liabilities { supplier-id: supplier-id, liability-id: liability-id })
)

;; Get settlement details
(define-read-only (get-settlement (settlement-id uint))
  (map-get? settlements { settlement-id: settlement-id })
)

;; Get recall costs
(define-read-only (get-recall-costs (recall-id uint))
  (map-get? recall-costs { recall-id: recall-id })
)

;; Get dispute details
(define-read-only (get-dispute (liability-id uint) (supplier-id principal))
  (map-get? disputes { liability-id: liability-id, supplier-id: supplier-id })
)

;; Check if investigator is authorized
(define-read-only (is-investigator-authorized (investigator principal))
  (default-to false (get is-authorized (map-get? authorized-investigators { investigator: investigator })))
)

;; Get total liability cases
(define-read-only (get-total-liability-cases)
  (var-get total-liability-cases)
)

;; Get total settlements
(define-read-only (get-total-settlements)
  (var-get total-settlements)
)

;; Get total disputed amount
(define-read-only (get-total-disputed-amount)
  (var-get total-disputed-amount)
)

;; Calculate liability amount
(define-read-only (calculate-supplier-liability (total-cost uint) (percentage uint))
  (calculate-liability-amount total-cost percentage)
)
