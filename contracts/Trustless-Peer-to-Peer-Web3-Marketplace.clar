(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-LISTING-EXISTS (err u101))
(define-constant ERR-INVALID-PRICE (err u102))
(define-constant ERR-LISTING-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-PURCHASED (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-NOT-BUYER (err u106))
(define-constant ERR-NOT-SELLER (err u107))
(define-constant ERR-INVALID-STATE (err u108))
(define-constant ERR-NOT-JUROR (err u109))

(define-data-var next-listing-id uint u1)
(define-data-var next-dispute-id uint u1)
(define-data-var juror-stake uint u100)

(define-map listings 
    uint 
    {
        seller: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        price: uint,
        state: (string-ascii 20),
        buyer: (optional principal)
    }
)

(define-map disputes
    uint 
    {
        listing-id: uint,
        buyer: principal,
        seller: principal,
        state: (string-ascii 20),
        resolution: (optional (string-ascii 500))
    }
)

(define-map jurors principal uint)

(define-public (create-listing (title (string-ascii 100)) (description (string-ascii 500)) (price uint))
    (let ((listing-id (var-get next-listing-id)))
        (asserts! (> price u0) ERR-INVALID-PRICE)
        (map-insert listings listing-id {
            seller: tx-sender,
            title: title,
            description: description,
            price: price,
            state: "active",
            buyer: none
        })
        (var-set next-listing-id (+ listing-id u1))
        (ok listing-id)
    )
)

(define-public (purchase-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? listings listing-id) ERR-LISTING-NOT-FOUND)))
        (asserts! (is-eq (get state listing) "active") ERR-INVALID-STATE)
        (asserts! (is-none (get buyer listing)) ERR-ALREADY-PURCHASED)
        (try! (stx-transfer? (get price listing) tx-sender (as-contract tx-sender)))
        (map-set listings listing-id (merge listing {
            state: "purchased",
            buyer: (some tx-sender)
        }))
        (ok true)
    )
)

(define-public (confirm-delivery (listing-id uint))
    (let ((listing (unwrap! (map-get? listings listing-id) ERR-LISTING-NOT-FOUND)))
        (asserts! (is-eq (some tx-sender) (get buyer listing)) ERR-NOT-BUYER)
        (asserts! (is-eq (get state listing) "purchased") ERR-INVALID-STATE)
        (try! (stx-transfer? (get price listing) (as-contract tx-sender) (get seller listing)))
        (map-set listings listing-id (merge listing {
            state: "completed"
        }))
        (ok true)
    )
)

(define-public (open-dispute (listing-id uint))
    (let (
        (listing (unwrap! (map-get? listings listing-id) ERR-LISTING-NOT-FOUND))
        (dispute-id (var-get next-dispute-id))
    )
        (asserts! (is-eq (some tx-sender) (get buyer listing)) ERR-NOT-BUYER)
        (asserts! (is-eq (get state listing) "purchased") ERR-INVALID-STATE)
        (map-set disputes dispute-id {
            listing-id: listing-id,
            buyer: tx-sender,
            seller: (get seller listing),
            state: "open",
            resolution: none
        })
        (map-set listings listing-id (merge listing {
            state: "disputed"
        }))
        (var-set next-dispute-id (+ dispute-id u1))
        (ok dispute-id)
    )
)

(define-public (become-juror)
    (begin
        (try! (stx-transfer? (var-get juror-stake) tx-sender (as-contract tx-sender)))
        (map-set jurors tx-sender (var-get juror-stake))
        (ok true)
    )
)

(define-public (resolve-dispute (dispute-id uint) (resolution (string-ascii 500)) (refund-buyer bool))
    (let (
        (dispute (unwrap! (map-get? disputes dispute-id) ERR-LISTING-NOT-FOUND))
        (listing (unwrap! (map-get? listings (get listing-id dispute)) ERR-LISTING-NOT-FOUND))
    )
        (asserts! (is-some (map-get? jurors tx-sender)) ERR-NOT-JUROR)
        (asserts! (is-eq (get state dispute) "open") ERR-INVALID-STATE)
        
        (if refund-buyer
            (try! (stx-transfer? (get price listing) (as-contract tx-sender) (unwrap! (get buyer listing) ERR-LISTING-NOT-FOUND)))
            (try! (stx-transfer? (get price listing) (as-contract tx-sender) (get seller listing)))
        )
        
        (map-set disputes dispute-id (merge dispute {
            state: "resolved",
            resolution: (some resolution)
        }))
        (map-set listings (get listing-id dispute) (merge listing {
            state: "resolved"
        }))
        (ok true)
    )
)

(define-read-only (get-listing (listing-id uint))
    (map-get? listings listing-id)
)

(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes dispute-id)
)