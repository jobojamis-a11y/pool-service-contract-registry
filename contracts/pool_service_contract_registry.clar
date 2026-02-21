;; title: pool_service_contract_registry
;; version: 1.0.0
;; summary: Smart contract for Pool Service Contract Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant CONTRACT-OWNER tx-sender)

(define-map service-contracts
  { contract-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    service-type: (string-ascii 50),
    hourly-rate: uint,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
  }
)

(define-map service-ratings
  { contract-id: uint }
  {
    total-rating: uint,
    review-count: uint,
    average-rating: uint
  }
)

(define-data-var contract-counter uint u0)
(define-data-var registry-owner principal tx-sender)

(define-public (register-service-contract (name (string-ascii 100)) (service-type (string-ascii 50)) (hourly-rate uint))
  (let
    ((contract-id (+ (var-get contract-counter) u1)))
    (if (> hourly-rate u0)
      (begin
        (map-set service-contracts
          { contract-id: contract-id }
          {
            name: name,
            owner: tx-sender,
            service-type: service-type,
            hourly-rate: hourly-rate,
            status: "active",
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set service-ratings
          { contract-id: contract-id }
          {
            total-rating: u0,
            review-count: u0,
            average-rating: u0
          }
        )
        (var-set contract-counter contract-id)
        (ok contract-id)
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (update-service-status (contract-id uint) (new-status (string-ascii 20)))
  (let
    ((contract (map-get? service-contracts { contract-id: contract-id })))
    (match contract
      contract-data
        (if (is-eq (get owner contract-data) tx-sender)
          (begin
            (map-set service-contracts
              { contract-id: contract-id }
              (merge contract-data { status: new-status, updated-at: burn-block-height })
            )
            (ok true)
          )
          ERR-UNAUTHORIZED
        )
      ERR-NOT-FOUND
    )
  )
)

(define-public (submit-service-review (contract-id uint) (rating uint))
  (let
    ((contract (map-get? service-contracts { contract-id: contract-id }))
     (current-ratings (map-get? service-ratings { contract-id: contract-id })))
    (if (and (>= rating u1) (<= rating u5))
      (match current-ratings
        ratings-data
          (let
            ((new-total (+ (get total-rating ratings-data) rating))
             (new-count (+ (get review-count ratings-data) u1)))
            (begin
              (map-set service-ratings
                { contract-id: contract-id }
                {
                  total-rating: new-total,
                  review-count: new-count,
                  average-rating: (/ new-total new-count)
                }
              )
              (ok true)
            )
          )
        ERR-NOT-FOUND
      )
      ERR-INVALID-INPUT
    )
  )
)

(define-public (deactivate-contract (contract-id uint))
  (let
    ((contract (map-get? service-contracts { contract-id: contract-id })))
    (match contract
      contract-data
        (if (is-eq (get owner contract-data) tx-sender)
          (begin
            (map-set service-contracts
              { contract-id: contract-id }
              (merge contract-data { status: "inactive", updated-at: burn-block-height })
            )
            (ok true)
          )
          ERR-UNAUTHORIZED
        )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-service-contract (contract-id uint))
  (map-get? service-contracts { contract-id: contract-id })
)

(define-read-only (get-service-rating (contract-id uint))
  (map-get? service-ratings { contract-id: contract-id })
)

(define-read-only (get-total-contracts)
  (ok (var-get contract-counter))
)
