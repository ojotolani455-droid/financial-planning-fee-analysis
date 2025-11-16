;; Financial Planning Fee Analysis Smart Contract
;; Manages fee benchmarking, pricing strategy, value communication, and implementation tracking

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-FEE (err u102))
(define-constant ERR-BENCHMARK-EXISTS (err u103))

(define-data-var firm-counter uint u0)
(define-data-var strategy-counter uint u0)
(define-data-var owner principal tx-sender)

(define-map planning-firms
  { firm-id: uint }
  { firm-name: (string-ascii 100),
    aum-managed: uint,
    service-model: (string-ascii 50),
    registered-by: principal }
)

(define-map fee-benchmarks
  { benchmark-id: uint }
  { benchmark-name: (string-ascii 100),
    aum-tier: uint,
    market-average-fee: uint,
    percentile-25: uint,
    percentile-75: uint,
    recorded-by: principal }
)

(define-map pricing-strategies
  { strategy-id: uint }
  { firm-id: uint,
    proposed-fee-basis-points: uint,
    value-proposition: (string-ascii 200),
    competitiveness-score: uint,
    created-by: principal }
)

(define-map implementation-tracking
  { firm-id: uint }
  { strategy-id: uint,
    implementation-status: (string-ascii 30),
    client-adoption-rate: uint,
    revenue-impact: uint }
)

(define-public (register-planning-firm (firm-name (string-ascii 100))
                                       (aum uint)
                                       (service-model (string-ascii 50)))
  (let ((f-id (var-get firm-counter)))
    (map-insert planning-firms
      { firm-id: f-id }
      { firm-name: firm-name,
        aum-managed: aum,
        service-model: service-model,
        registered-by: tx-sender })
    (var-set firm-counter (+ f-id u1))
    (ok f-id)))

(define-public (record-fee-benchmark (benchmark-name (string-ascii 100))
                                     (aum-tier uint)
                                     (avg-fee uint)
                                     (p25 uint)
                                     (p75 uint))
  (if (and (> avg-fee u0) (<= p25 avg-fee) (<= avg-fee p75))
    (let ((bench-id (var-get strategy-counter)))
      (map-insert fee-benchmarks
        { benchmark-id: bench-id }
        { benchmark-name: benchmark-name,
          aum-tier: aum-tier,
          market-average-fee: avg-fee,
          percentile-25: p25,
          percentile-75: p75,
          recorded-by: tx-sender })
      (var-set strategy-counter (+ bench-id u1))
      (ok bench-id))
    ERR-INVALID-FEE))

(define-public (develop-pricing-strategy (firm-id uint)
                                         (proposed-fee uint)
                                         (value-prop (string-ascii 200)))
  (let ((firm (map-get? planning-firms { firm-id: firm-id }))
        (strat-id (var-get strategy-counter)))
    (if (and (is-some firm) (> proposed-fee u0) (<= proposed-fee u1000))
      (begin
        (map-insert pricing-strategies
          { strategy-id: strat-id }
          { firm-id: firm-id,
            proposed-fee-basis-points: proposed-fee,
            value-proposition: value-prop,
            competitiveness-score: u0,
            created-by: tx-sender })
        (var-set strategy-counter (+ strat-id u1))
        (ok strat-id))
      ERR-NOT-FOUND)))

(define-public (update-implementation (firm-id uint)
                                      (strategy-id uint)
                                      (status (string-ascii 30))
                                      (adoption-rate uint))
  (let ((firm (map-get? planning-firms { firm-id: firm-id }))
        (strategy (map-get? pricing-strategies { strategy-id: strategy-id })))
    (if (and (is-some firm) (is-some strategy) (<= adoption-rate u100))
      (begin
        (map-insert implementation-tracking
          { firm-id: firm-id }
          { strategy-id: strategy-id,
            implementation-status: status,
            client-adoption-rate: adoption-rate,
            revenue-impact: u0 })
        (ok true))
      ERR-INVALID-FEE)))

(define-read-only (get-planning-firm (firm-id uint))
  (map-get? planning-firms { firm-id: firm-id }))

(define-read-only (get-fee-benchmark (benchmark-id uint))
  (map-get? fee-benchmarks { benchmark-id: benchmark-id }))

(define-read-only (get-pricing-strategy (strategy-id uint))
  (map-get? pricing-strategies { strategy-id: strategy-id }))

(define-read-only (get-implementation (firm-id uint))
  (map-get? implementation-tracking { firm-id: firm-id }))

(define-read-only (get-firm-count)
  (var-get firm-counter))

(define-read-only (get-strategy-count)
  (var-get strategy-counter))

