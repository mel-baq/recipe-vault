
;; title: recipe-vault
;; version: 1.0.0
;; summary: IP registry smart contract for culinary recipe ownership and commercial licensing
;; description: A comprehensive system for registering recipes, managing ownership, licensing, and royalties

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-RECIPE-NOT-FOUND (err u102))
(define-constant ERR-RECIPE-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-LICENSE-TYPE (err u104))
(define-constant ERR-LICENSE-EXPIRED (err u105))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u106))
(define-constant ERR-INVALID-ROYALTY-RATE (err u107))

;; License types
(define-constant LICENSE-PERSONAL u1)
(define-constant LICENSE-COMMERCIAL u2)
(define-constant LICENSE-EXCLUSIVE u3)

;; data vars
(define-data-var next-recipe-id uint u1)
(define-data-var contract-revenue uint u0)

;; data maps
;; Recipe registry - maps recipe ID to recipe details
(define-map recipes
  uint
  {
    owner: principal,
    title: (string-ascii 256),
    description: (string-ascii 1024),
    ingredients-hash: (buff 32),
    instructions-hash: (buff 32),
    created-at: uint,
    royalty-rate: uint, ;; percentage (0-10000 for 0-100%)
    is-active: bool
  }
)

;; Recipe ownership by name - prevents duplicate recipe titles
(define-map recipe-names (string-ascii 256) uint)

;; Licenses issued for recipes
(define-map licenses
  { recipe-id: uint, licensee: principal }
  {
    license-type: uint,
    granted-at: uint,
    expires-at: (optional uint),
    price-paid: uint,
    is-active: bool
  }
)

;; Revenue tracking per recipe
(define-map recipe-revenue uint uint)

;; Authorized licensors (can grant licenses on behalf of owners)
(define-map authorized-licensors { recipe-id: uint, licensor: principal } bool)

;; public functions

;; Register a new recipe
(define-public (register-recipe
  (title (string-ascii 256))
  (description (string-ascii 1024))
  (ingredients-hash (buff 32))
  (instructions-hash (buff 32))
  (royalty-rate uint)
)
  (let (
    (recipe-id (var-get next-recipe-id))
  )
    (asserts! (<= royalty-rate u10000) ERR-INVALID-ROYALTY-RATE)
    (asserts! (is-none (map-get? recipe-names title)) ERR-RECIPE-ALREADY-EXISTS)

    (map-set recipes recipe-id {
      owner: tx-sender,
      title: title,
      description: description,
      ingredients-hash: ingredients-hash,
      instructions-hash: instructions-hash,
      created-at: block-height,
      royalty-rate: royalty-rate,
      is-active: true
    })

    (map-set recipe-names title recipe-id)
    (map-set recipe-revenue recipe-id u0)
    (var-set next-recipe-id (+ recipe-id u1))

    (ok recipe-id)
  )
)

;; Transfer recipe ownership
(define-public (transfer-recipe-ownership (recipe-id uint) (new-owner principal))
  (let (
    (recipe (unwrap! (map-get? recipes recipe-id) ERR-RECIPE-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner recipe)) ERR-NOT-AUTHORIZED)

    (map-set recipes recipe-id (merge recipe { owner: new-owner }))
    (ok true)
  )
)

;; Purchase a license for a recipe
(define-public (purchase-license
  (recipe-id uint)
  (license-type uint)
  (duration-blocks (optional uint))
)
  (let (
    (recipe (unwrap! (map-get? recipes recipe-id) ERR-RECIPE-NOT-FOUND))
    (base-price (calculate-license-price recipe-id license-type duration-blocks))
    (royalty-amount (/ (* base-price (get royalty-rate recipe)) u10000))
    (contract-fee (/ base-price u20)) ;; 5% contract fee
    (owner-payment (- base-price (+ royalty-amount contract-fee)))
  )
    (asserts! (get is-active recipe) ERR-RECIPE-NOT-FOUND)
    (asserts! (or (is-eq license-type LICENSE-PERSONAL)
                  (is-eq license-type LICENSE-COMMERCIAL)
                  (is-eq license-type LICENSE-EXCLUSIVE)) ERR-INVALID-LICENSE-TYPE)

    ;; Transfer payment to recipe owner
    (try! (stx-transfer? owner-payment tx-sender (get owner recipe)))

    ;; Update contract revenue
    (var-set contract-revenue (+ (var-get contract-revenue) contract-fee))

    ;; Update recipe revenue
    (map-set recipe-revenue recipe-id
      (+ (default-to u0 (map-get? recipe-revenue recipe-id)) base-price))

    ;; Grant license
    (map-set licenses { recipe-id: recipe-id, licensee: tx-sender } {
      license-type: license-type,
      granted-at: block-height,
      expires-at: (match duration-blocks
        duration (some (+ block-height duration))
        none
      ),
      price-paid: base-price,
      is-active: true
    })

    (ok true)
  )
)

;; Revoke a license (owner only)
(define-public (revoke-license (recipe-id uint) (licensee principal))
  (let (
    (recipe (unwrap! (map-get? recipes recipe-id) ERR-RECIPE-NOT-FOUND))
    (license (unwrap! (map-get? licenses { recipe-id: recipe-id, licensee: licensee }) ERR-NOT-AUTHORIZED))
  )
    (asserts! (is-eq tx-sender (get owner recipe)) ERR-NOT-AUTHORIZED)

    (map-set licenses { recipe-id: recipe-id, licensee: licensee }
      (merge license { is-active: false }))

    (ok true)
  )
)

;; Authorize a licensor to grant licenses on behalf of owner
(define-public (authorize-licensor (recipe-id uint) (licensor principal))
  (let (
    (recipe (unwrap! (map-get? recipes recipe-id) ERR-RECIPE-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner recipe)) ERR-NOT-AUTHORIZED)

    (map-set authorized-licensors { recipe-id: recipe-id, licensor: licensor } true)
    (ok true)
  )
)

;; Deactivate a recipe (owner only)
(define-public (deactivate-recipe (recipe-id uint))
  (let (
    (recipe (unwrap! (map-get? recipes recipe-id) ERR-RECIPE-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner recipe)) ERR-NOT-AUTHORIZED)

    (map-set recipes recipe-id (merge recipe { is-active: false }))
    (ok true)
  )
)

;; Withdraw contract revenue (contract owner only)
(define-public (withdraw-contract-revenue (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= amount (var-get contract-revenue)) ERR-INSUFFICIENT-PAYMENT)

    (try! (stx-transfer? amount (as-contract tx-sender) CONTRACT-OWNER))
    (var-set contract-revenue (- (var-get contract-revenue) amount))

    (ok true)
  )
)

;; read only functions

;; Get recipe details
(define-read-only (get-recipe (recipe-id uint))
  (map-get? recipes recipe-id)
)

;; Get recipe by title
(define-read-only (get-recipe-by-title (title (string-ascii 256)))
  (match (map-get? recipe-names title)
    recipe-id (map-get? recipes recipe-id)
    none
  )
)

;; Check if user has valid license
(define-read-only (has-valid-license (recipe-id uint) (user principal))
  (match (map-get? licenses { recipe-id: recipe-id, licensee: user })
    license (and
      (get is-active license)
      (match (get expires-at license)
        expiry (< block-height expiry)
        true
      )
    )
    false
  )
)

;; Get license details
(define-read-only (get-license (recipe-id uint) (licensee principal))
  (map-get? licenses { recipe-id: recipe-id, licensee: licensee })
)

;; Get recipe revenue
(define-read-only (get-recipe-revenue (recipe-id uint))
  (default-to u0 (map-get? recipe-revenue recipe-id))
)

;; Get contract revenue
(define-read-only (get-contract-revenue)
  (var-get contract-revenue)
)

;; Get next recipe ID
(define-read-only (get-next-recipe-id)
  (var-get next-recipe-id)
)

;; Check if licensor is authorized
(define-read-only (is-authorized-licensor (recipe-id uint) (licensor principal))
  (default-to false (map-get? authorized-licensors { recipe-id: recipe-id, licensor: licensor }))
)

;; private functions

;; Calculate license price based on type and duration
(define-private (calculate-license-price
  (recipe-id uint)
  (license-type uint)
  (duration-blocks (optional uint))
)
  (let (
    (base-price (if (is-eq license-type LICENSE-PERSONAL)
      u1000000 ;; 1 STX for personal license
      (if (is-eq license-type LICENSE-COMMERCIAL)
        u5000000 ;; 5 STX for commercial license
        u50000000 ;; 50 STX for exclusive license
      )
    ))
    (duration-multiplier (match duration-blocks
      duration (if (> duration u144000) ;; ~1 year in blocks
        u3
        (if (> duration u14400) ;; ~100 days
          u2
          u1
        )
      )
      u1
    ))
  )
    (* base-price duration-multiplier)
  )
)
