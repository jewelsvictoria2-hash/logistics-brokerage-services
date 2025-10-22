;; Freight Board Contract
;; Load board platform for logistics brokerage with freight matching and carrier vetting

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-matched (err u103))
(define-constant err-invalid-status (err u104))

;; Data Variables
(define-data-var load-nonce uint u0)

;; Data Maps
(define-map loads
    { load-id: uint }
    {
        shipper: principal,
        carrier: (optional principal),
        origin: (string-ascii 100),
        destination: (string-ascii 100),
        rate: uint,
        weight: uint,
        status: (string-ascii 20),
        created-at: uint,
        matched-at: (optional uint)
    }
)

(define-map carrier-ratings
    { carrier: principal }
    {
        total-loads: uint,
        rating-sum: uint,
        vetted: bool
    }
)

(define-map load-bids
    { load-id: uint, carrier: principal }
    { bid-amount: uint, timestamp: uint }
)

;; Public Functions

(define-public (post-load (origin (string-ascii 100)) (destination (string-ascii 100)) (rate uint) (weight uint))
    (let
        (
            (load-id (var-get load-nonce))
        )
        (map-set loads
            { load-id: load-id }
            {
                shipper: tx-sender,
                carrier: none,
                origin: origin,
                destination: destination,
                rate: rate,
                weight: weight,
                status: "open",
                created-at: burn-block-height,
                matched-at: none
            }
        )
        (var-set load-nonce (+ load-id u1))
        (ok load-id)
    )
)

(define-public (place-bid (load-id uint) (bid-amount uint))
    (let
        (
            (load-data (unwrap! (map-get? loads { load-id: load-id }) err-not-found))
        )
        (asserts! (is-eq (get status load-data) "open") err-invalid-status)
        (map-set load-bids
            { load-id: load-id, carrier: tx-sender }
            { bid-amount: bid-amount, timestamp: burn-block-height }
        )
        (ok true)
    )
)

(define-public (accept-carrier (load-id uint) (carrier principal))
    (let
        (
            (load-data (unwrap! (map-get? loads { load-id: load-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get shipper load-data)) err-unauthorized)
        (asserts! (is-eq (get status load-data) "open") err-already-matched)
        (map-set loads
            { load-id: load-id }
            (merge load-data {
                carrier: (some carrier),
                status: "matched",
                matched-at: (some burn-block-height)
            })
        )
        (ok true)
    )
)

(define-public (complete-load (load-id uint))
    (let
        (
            (load-data (unwrap! (map-get? loads { load-id: load-id }) err-not-found))
            (carrier (unwrap! (get carrier load-data) err-invalid-status))
        )
        (asserts! (is-eq tx-sender (get shipper load-data)) err-unauthorized)
        (asserts! (is-eq (get status load-data) "matched") err-invalid-status)
        (map-set loads
            { load-id: load-id }
            (merge load-data { status: "completed" })
        )
        (let
            (
                (carrier-stats (default-to 
                    { total-loads: u0, rating-sum: u0, vetted: false }
                    (map-get? carrier-ratings { carrier: carrier })
                ))
            )
            (map-set carrier-ratings
                { carrier: carrier }
                (merge carrier-stats { total-loads: (+ (get total-loads carrier-stats) u1) })
            )
        )
        (ok true)
    )
)

(define-public (rate-carrier (load-id uint) (rating uint))
    (let
        (
            (load-data (unwrap! (map-get? loads { load-id: load-id }) err-not-found))
            (carrier (unwrap! (get carrier load-data) err-invalid-status))
        )
        (asserts! (is-eq tx-sender (get shipper load-data)) err-unauthorized)
        (asserts! (is-eq (get status load-data) "completed") err-invalid-status)
        (asserts! (<= rating u5) err-invalid-status)
        (let
            (
                (carrier-stats (default-to 
                    { total-loads: u0, rating-sum: u0, vetted: false }
                    (map-get? carrier-ratings { carrier: carrier })
                ))
            )
            (map-set carrier-ratings
                { carrier: carrier }
                (merge carrier-stats { rating-sum: (+ (get rating-sum carrier-stats) rating) })
            )
        )
        (ok true)
    )
)

(define-public (vet-carrier (carrier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (let
            (
                (carrier-stats (default-to 
                    { total-loads: u0, rating-sum: u0, vetted: false }
                    (map-get? carrier-ratings { carrier: carrier })
                ))
            )
            (map-set carrier-ratings
                { carrier: carrier }
                (merge carrier-stats { vetted: true })
            )
        )
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-load (load-id uint))
    (ok (map-get? loads { load-id: load-id }))
)

(define-read-only (get-carrier-stats (carrier principal))
    (ok (map-get? carrier-ratings { carrier: carrier }))
)

(define-read-only (get-bid (load-id uint) (carrier principal))
    (ok (map-get? load-bids { load-id: load-id, carrier: carrier }))
)

(define-read-only (get-total-loads)
    (ok (var-get load-nonce))
)

