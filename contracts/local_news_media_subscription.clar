;; title: local_news_media_subscription
;; version: 1.0.0
;; summary: Smart contract for Local News Media Subscription

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u1001))
(define-constant ERR-UNAUTHORIZED (err u1002))
(define-constant ERR-INVALID-SUBSCRIPTION (err u1003))
(define-constant ERR-EXPIRED-SUBSCRIPTION (err u1004))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1005))
(define-constant ERR-ALREADY-SUBSCRIBED (err u1006))
(define-constant ERR-INVALID-PRICE (err u1007))

(define-data-var subscription-price uint u50000000)
(define-data-var subscription-duration uint u2592000)
(define-data-var total-subscribers uint u0)
(define-data-var platform-balance uint u0)

(define-map subscriptions
  { subscriber: principal }
  {
    start-block: uint,
    end-block: uint,
    subscription-tier: (string-ascii 20),
    active: bool,
    renewal-auto: bool
  }
)

(define-map subscription-tiers
  { tier-name: (string-ascii 20) }
  {
    price: uint,
    duration: uint,
    access-level: uint,
    description: (string-ascii 100)
  }
)

(define-map article-access
  { article-id: uint, subscriber: principal }
  { access-granted: bool, access-time: uint }
)

(define-map publication-stats
  { publication-id: uint }
  {
    total-views: uint,
    total-revenue: uint,
    active-subscribers: uint,
    creation-block: uint
  }
)

(define-read-only (get-subscription (subscriber principal))
  (map-get? subscriptions { subscriber: subscriber })
)

(define-read-only (is-subscriber-active (subscriber principal))
  (let ((sub (map-get? subscriptions { subscriber: subscriber })))
    (match sub
      subscription-data
        (and
          (get active subscription-data)
          (< burn-block-height (get end-block subscription-data))
        )
      false
    )
  )
)

(define-read-only (get-subscription-tier (tier-name (string-ascii 20)))
  (map-get? subscription-tiers { tier-name: tier-name })
)

(define-read-only (get-article-access (article-id uint) (subscriber principal))
  (map-get? article-access { article-id: article-id, subscriber: subscriber })
)

(define-read-only (get-platform-balance)
  (ok (var-get platform-balance))
)

(define-read-only (get-total-subscribers)
  (ok (var-get total-subscribers))
)

(define-read-only (get-subscription-price)
  (ok (var-get subscription-price))
)

(define-read-only (get-publication-stats (publication-id uint))
  (map-get? publication-stats { publication-id: publication-id })
)

(define-public (create-subscription-tier (tier-name (string-ascii 20)) (price uint) (duration uint) (access-level uint) (description (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> price u0) ERR-INVALID-PRICE)
    (asserts! (> duration u0) ERR-INVALID-SUBSCRIPTION)
    (ok (map-set subscription-tiers
      { tier-name: tier-name }
      {
        price: price,
        duration: duration,
        access-level: access-level,
        description: description
      }
    ))
  )
)

(define-public (subscribe (tier-name (string-ascii 20)))
  (let (
    (tier (map-get? subscription-tiers { tier-name: tier-name }))
    (existing-sub (map-get? subscriptions { subscriber: tx-sender }))
  )
    (asserts! (is-some tier) ERR-NOT-FOUND)
    (asserts! (is-none existing-sub) ERR-ALREADY-SUBSCRIBED)
    
    (let ((tier-data (unwrap! tier ERR-NOT-FOUND)))
      (match (stx-transfer? (get price tier-data) tx-sender CONTRACT-OWNER)
        success
          (begin
            (map-set subscriptions
              { subscriber: tx-sender }
              {
                start-block: burn-block-height,
                end-block: (+ burn-block-height (get duration tier-data)),
                subscription-tier: tier-name,
                active: true,
                renewal-auto: false
              }
            )
            (var-set total-subscribers (+ (var-get total-subscribers) u1))
            (var-set platform-balance (+ (var-get platform-balance) (get price tier-data)))
            (ok true)
          )
        error
          ERR-INSUFFICIENT-BALANCE
      )
    )
  )
)

(define-public (renew-subscription (tier-name (string-ascii 20)))
  (let (
    (current-sub (map-get? subscriptions { subscriber: tx-sender }))
    (tier (map-get? subscription-tiers { tier-name: tier-name }))
  )
    (asserts! (is-some current-sub) ERR-NOT-FOUND)
    (asserts! (is-some tier) ERR-NOT-FOUND)
    
    (let (
      (sub-data (unwrap! current-sub ERR-NOT-FOUND))
      (tier-data (unwrap! tier ERR-NOT-FOUND))
    )
      (match (stx-transfer? (get price tier-data) tx-sender CONTRACT-OWNER)
        success
          (begin
            (map-set subscriptions
              { subscriber: tx-sender }
              {
                start-block: burn-block-height,
                end-block: (+ burn-block-height (get duration tier-data)),
                subscription-tier: tier-name,
                active: true,
                renewal-auto: (get renewal-auto sub-data)
              }
            )
            (var-set platform-balance (+ (var-get platform-balance) (get price tier-data)))
            (ok true)
          )
        error
          ERR-INSUFFICIENT-BALANCE
      )
    )
  )
)

(define-public (grant-article-access (article-id uint) (subscriber principal))
  (let ((sub (map-get? subscriptions { subscriber: subscriber })))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-some sub) ERR-NOT-FOUND)
    
    (let ((sub-data (unwrap! sub ERR-NOT-FOUND)))
      (asserts! (< burn-block-height (get end-block sub-data)) ERR-EXPIRED-SUBSCRIPTION)
      (ok (map-set article-access
        { article-id: article-id, subscriber: subscriber }
        {
          access-granted: true,
          access-time: burn-block-height
        }
      ))
    )
  )
)

(define-public (cancel-subscription)
  (let ((sub (map-get? subscriptions { subscriber: tx-sender })))
    (asserts! (is-some sub) ERR-NOT-FOUND)
    
    (let ((sub-data (unwrap! sub ERR-NOT-FOUND)))
      (begin
        (map-set subscriptions
          { subscriber: tx-sender }
          (merge sub-data { active: false })
        )
        (var-set total-subscribers (- (var-get total-subscribers) u1))
        (ok true)
      )
    )
  )
)

(define-public (update-subscription-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    (var-set subscription-price new-price)
    (ok true)
  )
)
