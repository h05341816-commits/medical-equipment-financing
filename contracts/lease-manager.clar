(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INSUFFICIENT-CREDIT (err u400))

(define-data-var lease-counter uint u0)
(define-data-var equipment-counter uint u0)

(define-map active-leases
  { lease-id: uint }
  { lessee: principal, equipment-id: uint, monthly-payment: uint, months-remaining: uint, active: bool }
)

(define-map equipment-inventory
  { equipment-id: uint }
  { equipment-type: (string-ascii 64), cost-usd: uint, available: bool, leased-by: principal }
)

(define-map lessee-credit-scores
  { lessee: principal }
  { credit-score: uint, payment-history: uint, active-leases-count: uint, total-paid: uint }
)

(define-map payment-history
  { lease-id: uint, payment-num: uint }
  { amount-paid: uint, on-time: bool, paid-date: uint }
)

(define-public (initiate-lease (lessee principal) (equipment-id uint) (credit-score uint) (monthly-amount uint) (lease-months uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> credit-score u600) ERR-INSUFFICIENT-CREDIT)
    (asserts! (is-some (map-get? equipment-inventory { equipment-id: equipment-id })) ERR-NOT-FOUND)
    (let ((lease-id (var-get lease-counter)))
      (begin
        (map-set active-leases
          { lease-id: lease-id }
          { lessee: lessee, equipment-id: equipment-id, monthly-payment: monthly-amount, months-remaining: lease-months, active: true }
        )
        (let ((credit (map-get? lessee-credit-scores { lessee: lessee })))
          (match credit
            c (map-set lessee-credit-scores
              { lessee: lessee }
              { credit-score: credit-score, payment-history: (get payment-history c), active-leases-count: (+ (get active-leases-count c) u1), total-paid: (get total-paid c) }
            )
            (map-set lessee-credit-scores
              { lessee: lessee }
              { credit-score: credit-score, payment-history: u100, active-leases-count: u1, total-paid: u0 }
            )
          )
        )
        (let ((equip (unwrap! (map-get? equipment-inventory { equipment-id: equipment-id }) ERR-NOT-FOUND)))
          (map-set equipment-inventory
            { equipment-id: equipment-id }
            { equipment-type: (get equipment-type equip), cost-usd: (get cost-usd equip), available: false, leased-by: lessee }
          )
        )
        (var-set lease-counter (+ lease-id u1))
        (ok lease-id)
      )
    )
  )
)

(define-public (record-payment (lease-id uint) (amount-paid uint) (on-time bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (let ((lease (unwrap! (map-get? active-leases { lease-id: lease-id }) ERR-NOT-FOUND)))
      (begin
        (let ((new-months (if (> (get months-remaining lease) u0) (- (get months-remaining lease) u1) u0)))
          (map-set active-leases
            { lease-id: lease-id }
            { lessee: (get lessee lease), equipment-id: (get equipment-id lease), monthly-payment: (get monthly-payment lease), months-remaining: new-months, active: (> new-months u0) }
          )
        )
        (map-set payment-history
          { lease-id: lease-id, payment-num: u0 }
          { amount-paid: amount-paid, on-time: on-time, paid-date: u0 }
        )
        (let ((credit (unwrap! (map-get? lessee-credit-scores { lessee: (get lessee lease) }) ERR-NOT-FOUND)))
          (map-set lessee-credit-scores
            { lessee: (get lessee lease) }
            { credit-score: (get credit-score credit), payment-history: (if on-time (get payment-history credit) u90), active-leases-count: (get active-leases-count credit), total-paid: (+ (get total-paid credit) amount-paid) }
          )
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-lease (lease-id uint))
  (map-get? active-leases { lease-id: lease-id })
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment-inventory { equipment-id: equipment-id })
)

(define-read-only (get-credit-score (lessee principal))
  (map-get? lessee-credit-scores { lessee: lessee })
)

