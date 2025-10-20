;; ArtisanMarket: Decentralized Marketplace for Handmade Goods
;; Version: 1.0.0

(define-constant ERR-UNAUTHORIZED-ACCESS (err u1))
(define-constant ERR-PRODUCT-NOT-EXISTS (err u2))
(define-constant ERR-ALREADY-LISTED (err u3))
(define-constant ERR-INVALID-STATE (err u4))
(define-constant ERR-INVALID-PRICE (err u5))
(define-constant ERR-INVALID-CATEGORY (err u6))
(define-constant ERR-INVALID-QUALITY-TIER (err u7))
(define-constant ERR-INVALID-PRODUCT-NAME (err u8))
(define-constant ERR-INVALID-DESCRIPTION (err u9))

(define-constant MIN-PRICE u1)

(define-data-var next-product-id uint u1)

(define-map artisan-products
    uint
    {
        artisan: principal,
        product-name: (string-utf8 50),
        description: (string-utf8 200),
        category: (string-utf8 15),
        quality-tier: (string-utf8 10),
        listing-status: (string-utf8 15),
        price-usd: uint
    }
)

(define-private (validate-category (category (string-utf8 15)))
    (or 
        (is-eq category u"Jewelry")
        (is-eq category u"Textiles")
        (is-eq category u"Pottery")
        (is-eq category u"Woodwork")
        (is-eq category u"Metalwork")
        (is-eq category u"Glasswork")
    )
)

(define-private (validate-quality-tier (quality-tier (string-utf8 10)))
    (or 
        (is-eq quality-tier u"Standard")
        (is-eq quality-tier u"Premium")
        (is-eq quality-tier u"Luxury")
        (is-eq quality-tier u"Bespoke")
        (is-eq quality-tier u"Heirloom")
    )
)

(define-private (validate-text-content (text (string-utf8 200)) (min-length uint) (max-length uint))
    (let 
        (
            (text-length (len text))
        )
        (and 
            (>= text-length min-length)
            (<= text-length max-length)
        )
    )
)

(define-public (list-product 
    (product-name (string-utf8 50))
    (description (string-utf8 200))
    (category (string-utf8 15))
    (quality-tier (string-utf8 10))
    (price-usd uint)
)
    (let
        (
            (product-id (var-get next-product-id))
        )
        (asserts! (validate-text-content product-name u3 u50) ERR-INVALID-PRODUCT-NAME)
        (asserts! (validate-text-content description u10 u200) ERR-INVALID-DESCRIPTION)
        (asserts! (>= price-usd MIN-PRICE) ERR-INVALID-PRICE)
        (asserts! (validate-category category) ERR-INVALID-CATEGORY)
        (asserts! (validate-quality-tier quality-tier) ERR-INVALID-QUALITY-TIER)
        
        (map-set artisan-products product-id {
            artisan: tx-sender,
            product-name: product-name,
            description: description,
            category: category,
            quality-tier: quality-tier,
            listing-status: u"active",
            price-usd: price-usd
        })
        (var-set next-product-id (+ product-id u1))
        (ok product-id)
    )
)

(define-public (delist-product (product-id uint))
    (let
        (
            (product (unwrap! (map-get? artisan-products product-id) ERR-PRODUCT-NOT-EXISTS))
        )
        (asserts! (is-eq tx-sender (get artisan product)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get listing-status product) u"active") ERR-INVALID-STATE)
        (ok (map-set artisan-products product-id (merge product { listing-status: u"delisted" })))
    )
)

(define-read-only (get-product (product-id uint))
    (ok (map-get? artisan-products product-id))
)

(define-read-only (get-artisan (product-id uint))
    (ok (get artisan (unwrap! (map-get? artisan-products product-id) ERR-PRODUCT-NOT-EXISTS)))
)