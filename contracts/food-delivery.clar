;; Local Food Delivery - Meals Contract
;; Manages meal postings, dietary filters, and availability

;; ===== CONSTANTS =====
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u403))
(define-constant ERR_INVALID_PARAMS (err u400))
(define-constant ERR_MEAL_INACTIVE (err u410))
(define-constant ERR_INSUFFICIENT_QUANTITY (err u422))

;; ===== DATA VARIABLES =====
(define-data-var meal-id-nonce uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5% in basis points

;; ===== DATA MAPS =====
;; Core meal data
(define-map meals
  { meal-id: uint }
  {
    cook: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    price-per-serving: uint, ;; in microSTX
    total-servings: uint,
    remaining-servings: uint,
    dietary-tags: (list 10 (string-ascii 20)), ;; vegetarian, vegan, gluten-free, etc.
    preparation-time: uint, ;; minutes
    pickup-location: (string-ascii 200),
    available-from: uint, ;; block height
    available-until: uint, ;; block height
    is-active: bool,
    created-at: uint
  }
)

;; Cook profiles
(define-map cook-profiles
  { cook: principal }
  {
    name: (string-ascii 50),
    bio: (string-ascii 300),
    rating-total: uint,
    rating-count: uint,
    total-meals-cooked: uint,
    is-verified: bool
  }
)

;; Meal ratings
(define-map meal-ratings
  { meal-id: uint, customer: principal }
  {
    rating: uint, ;; 1-5 stars
    review: (string-ascii 300),
    created-at: uint
  }
)

;; ===== PUBLIC FUNCTIONS =====

;; Create cook profile
(define-public (create-cook-profile (name (string-ascii 50)) (bio (string-ascii 300)))
  (let ((existing-profile (map-get? cook-profiles { cook: tx-sender })))
    (asserts! (is-none existing-profile) ERR_UNAUTHORIZED)
    (asserts! (and (> (len name) u0) (<= (len name) u50)) ERR_INVALID_PARAMS)
    (asserts! (<= (len bio) u300) ERR_INVALID_PARAMS)
    (map-set cook-profiles
      { cook: tx-sender }
      {
        name: name,
        bio: bio,
        rating-total: u0,
        rating-count: u0,
        total-meals-cooked: u0,
        is-verified: false
      }
    )
    (ok true)
  )
)

;; Update cook profile
(define-public (update-cook-profile (name (string-ascii 50)) (bio (string-ascii 300)))
  (let ((profile (unwrap! (map-get? cook-profiles { cook: tx-sender }) ERR_NOT_FOUND)))
    (asserts! (and (> (len name) u0) (<= (len name) u50)) ERR_INVALID_PARAMS)
    (asserts! (<= (len bio) u300) ERR_INVALID_PARAMS)
    (map-set cook-profiles
      { cook: tx-sender }
      (merge profile { name: name, bio: bio })
    )
    (ok true)
  )
)

;; Post a new meal
(define-public (post-meal
  (title (string-ascii 100))
  (description (string-ascii 500))
  (price-per-serving uint)
  (total-servings uint)
  (dietary-tags (list 10 (string-ascii 20)))
  (preparation-time uint)
  (pickup-location (string-ascii 200))
  (available-hours uint)) ;; hours from now
  (let (
    (meal-id (+ (var-get meal-id-nonce) u1))
    (current-height stacks-block-height)
    (available-until (+ current-height (* available-hours u6))) ;; ~6 blocks per hour
  )
    ;; Validate inputs
    (asserts! (and (> (len title) u0) (<= (len title) u100)) ERR_INVALID_PARAMS)
    (asserts! (<= (len description) u500) ERR_INVALID_PARAMS)
    (asserts! (> price-per-serving u0) ERR_INVALID_PARAMS)
    (asserts! (and (> total-servings u0) (<= total-servings u1000)) ERR_INVALID_PARAMS)
    (asserts! (<= (len dietary-tags) u10) ERR_INVALID_PARAMS)
    (asserts! (> preparation-time u0) ERR_INVALID_PARAMS)
    (asserts! (and (> (len pickup-location) u0) (<= (len pickup-location) u200)) ERR_INVALID_PARAMS)
    (asserts! (and (>= available-hours u1) (<= available-hours u168)) ERR_INVALID_PARAMS) ;; max 1 week

    ;; Ensure cook has profile
    (unwrap! (map-get? cook-profiles { cook: tx-sender }) ERR_UNAUTHORIZED)

    ;; Create meal
    (map-set meals
      { meal-id: meal-id }
      {
        cook: tx-sender,
        title: title,
        description: description,
        price-per-serving: price-per-serving,
        total-servings: total-servings,
        remaining-servings: total-servings,
        dietary-tags: dietary-tags,
        preparation-time: preparation-time,
        pickup-location: pickup-location,
        available-from: current-height,
        available-until: available-until,
        is-active: true,
        created-at: current-height
      }
    )

    ;; Update nonce
    (var-set meal-id-nonce meal-id)

    ;; Emit event
    (print {
      event: "meal-posted",
      meal-id: meal-id,
      cook: tx-sender,
      title: title,
      price-per-serving: price-per-serving,
      total-servings: total-servings
    })

    (ok meal-id)
  )
)

;; Update meal availability
(define-public (update-meal-availability (meal-id uint) (is-active bool))
  (let ((meal (unwrap! (map-get? meals { meal-id: meal-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq (get cook meal) tx-sender) ERR_UNAUTHORIZED)
    (map-set meals
      { meal-id: meal-id }
      (merge meal { is-active: is-active })
    )
    (print {
      event: "meal-availability-updated",
      meal-id: meal-id,
      is-active: is-active
    })
    (ok true)
  )
)

;; Reserve servings (called by orders contract)
(define-public (reserve-servings (meal-id uint) (quantity uint))
  (let (
    (meal (unwrap! (map-get? meals { meal-id: meal-id }) ERR_NOT_FOUND))
    (current-height stacks-block-height)
  )
    ;; Only orders contract can call this
    (asserts! (is-eq contract-caller .orders) ERR_UNAUTHORIZED)

    ;; Validate meal is available
    (asserts! (get is-active meal) ERR_MEAL_INACTIVE)
    (asserts! (<= current-height (get available-until meal)) ERR_MEAL_INACTIVE)
    (asserts! (>= current-height (get available-from meal)) ERR_MEAL_INACTIVE)
    (asserts! (>= (get remaining-servings meal) quantity) ERR_INSUFFICIENT_QUANTITY)

    ;; Update remaining servings
    (map-set meals
      { meal-id: meal-id }
      (merge meal { remaining-servings: (- (get remaining-servings meal) quantity) })
    )

    (ok {
      price-per-serving: (get price-per-serving meal),
      cook: (get cook meal),
      title: (get title meal)
    })
  )
)

;; Rate a meal
(define-public (rate-meal (meal-id uint) (rating uint) (review (string-ascii 300)))
  (let ((meal (unwrap! (map-get? meals { meal-id: meal-id }) ERR_NOT_FOUND)))
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_PARAMS)
    (asserts! (<= (len review) u300) ERR_INVALID_PARAMS)
    (asserts! (not (is-eq (get cook meal) tx-sender)) ERR_UNAUTHORIZED) ;; Can't rate own meal

    ;; Check if already rated
    (asserts! (is-none (map-get? meal-ratings { meal-id: meal-id, customer: tx-sender })) ERR_UNAUTHORIZED)

    ;; Add rating
    (map-set meal-ratings
      { meal-id: meal-id, customer: tx-sender }
      {
        rating: rating,
        review: review,
        created-at: stacks-block-height
      }
    )

    ;; Update cook's rating
    (let ((cook-profile (unwrap! (map-get? cook-profiles { cook: (get cook meal) }) ERR_NOT_FOUND)))
      (map-set cook-profiles
        { cook: (get cook meal) }
        (merge cook-profile {
          rating-total: (+ (get rating-total cook-profile) rating),
          rating-count: (+ (get rating-count cook-profile) u1)
        })
      )
    )

    (print {
      event: "meal-rated",
      meal-id: meal-id,
      rating: rating,
      customer: tx-sender
    })

    (ok true)
  )
)

;; ===== READ-ONLY FUNCTIONS =====

;; Get meal details
(define-read-only (get-meal (meal-id uint))
  (map-get? meals { meal-id: meal-id })
)

;; Get cook profile
(define-read-only (get-cook-profile (cook principal))
  (map-get? cook-profiles { cook: cook })
)

;; Get meal rating
(define-read-only (get-meal-rating (meal-id uint) (customer principal))
  (map-get? meal-ratings { meal-id: meal-id, customer: customer })
)

;; Get current meal ID
(define-read-only (get-current-meal-id)
  (var-get meal-id-nonce)
)

;; Get platform fee
(define-read-only (get-platform-fee-percentage)
  (var-get platform-fee-percentage)
)

;; Check if meal is available
(define-read-only (is-meal-available (meal-id uint))
  (match (map-get? meals { meal-id: meal-id })
    meal (let ((current-height stacks-block-height))
           (and
             (get is-active meal)
             (>= current-height (get available-from meal))
             (<= current-height (get available-until meal))
             (> (get remaining-servings meal) u0)
           ))
    false
  )
)

;; Calculate cook rating
(define-read-only (get-cook-rating (cook principal))
  (match (map-get? cook-profiles { cook: cook })
    profile (if (> (get rating-count profile) u0)
              (some (/ (get rating-total profile) (get rating-count profile)))
              none)
    none
  )
)

;; ===== ADMIN FUNCTIONS =====

;; Set platform fee (only contract owner)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee u1000) ERR_INVALID_PARAMS) ;; max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)

;; Verify cook (only contract owner)
(define-public (verify-cook (cook principal))
  (let ((profile (unwrap! (map-get? cook-profiles { cook: cook }) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set cook-profiles
      { cook: cook }
      (merge profile { is-verified: true })
    )
    (ok true)
  )
)
