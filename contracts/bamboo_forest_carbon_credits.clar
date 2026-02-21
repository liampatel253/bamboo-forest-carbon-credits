;; title: bamboo_forest_carbon_credits
;; version: 1.0.0
;; summary: Smart contract for Bamboo Forest Carbon Credits

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-INVALID-AMOUNT u3)
(define-constant ERR-ALREADY-RETIRED u4)

(define-data-var total-credits-issued uint u0)
(define-data-var total-credits-retired uint u0)

(define-map forest-plots
  { plot-id: uint }
  {
    owner: principal,
    bamboo-hectares: uint,
    credits-generated: uint,
    created-at: uint,
    retired: bool
  }
)

(define-map carbon-credits
  { credit-id: uint }
  {
    plot-id: uint,
    owner: principal,
    amount: uint,
    retired: bool,
    retired-at: uint
  }
)

(define-map user-credits
  { user: principal }
  { balance: uint }
)

(define-data-var plot-counter uint u0)
(define-data-var credit-counter uint u0)

(define-public (register-forest-plot (hectares uint))
  (let ((plot-id (var-get plot-counter)))
    (if (> hectares u0)
      (begin
        (map-set forest-plots
          { plot-id: plot-id }
          {
            owner: tx-sender,
            bamboo-hectares: hectares,
            credits-generated: u0,
            created-at: burn-block-height,
            retired: false
          }
        )
        (var-set plot-counter (+ plot-id u1))
        (ok plot-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (issue-credits (plot-id uint) (amount uint))
  (let ((plot (map-get? forest-plots { plot-id: plot-id })))
    (match plot
      plot-data
        (if (is-eq (get owner plot-data) tx-sender)
          (if (> amount u0)
            (let ((credit-id (var-get credit-counter)))
              (map-set carbon-credits
                { credit-id: credit-id }
                {
                  plot-id: plot-id,
                  owner: tx-sender,
                  amount: amount,
                  retired: false,
                  retired-at: u0
                }
              )
              (map-set user-credits
                { user: tx-sender }
                { balance: (+ (get-user-balance tx-sender) amount) }
              )
              (var-set credit-counter (+ credit-id u1))
              (var-set total-credits-issued (+ (var-get total-credits-issued) amount))
              (ok credit-id)
            )
            (err ERR-INVALID-AMOUNT)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (retire-credits (credit-id uint))
  (let ((credit (map-get? carbon-credits { credit-id: credit-id })))
    (match credit
      credit-data
        (if (and
          (is-eq (get owner credit-data) tx-sender)
          (not (get retired credit-data))
        )
          (begin
            (map-set carbon-credits
              { credit-id: credit-id }
              (merge credit-data {
                retired: true,
                retired-at: burn-block-height
              })
            )
            (map-set user-credits
              { user: tx-sender }
              { balance: (- (get-user-balance tx-sender) (get amount credit-data)) }
            )
            (var-set total-credits-retired (+ (var-get total-credits-retired) (get amount credit-data)))
            (ok true)
          )
          (err ERR-ALREADY-RETIRED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (transfer-credits (credit-id uint) (recipient principal))
  (let ((credit (map-get? carbon-credits { credit-id: credit-id })))
    (match credit
      credit-data
        (if (is-eq (get owner credit-data) tx-sender)
          (begin
            (map-set carbon-credits
              { credit-id: credit-id }
              (merge credit-data { owner: recipient })
            )
            (map-set user-credits
              { user: tx-sender }
              { balance: (- (get-user-balance tx-sender) (get amount credit-data)) }
            )
            (map-set user-credits
              { user: recipient }
              { balance: (+ (get-user-balance recipient) (get amount credit-data)) }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-credits { user: user })))
)

(define-read-only (get-forest-plot (plot-id uint))
  (map-get? forest-plots { plot-id: plot-id })
)

(define-read-only (get-carbon-credit (credit-id uint))
  (map-get? carbon-credits { credit-id: credit-id })
)

(define-read-only (get-total-stats)
  {
    total-issued: (var-get total-credits-issued),
    total-retired: (var-get total-credits-retired),
    active: (- (var-get total-credits-issued) (var-get total-credits-retired))
  }
)
