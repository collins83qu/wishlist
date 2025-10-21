;; Wish List - Decentralized Gift Registry and Crowdfunding Platform
;; Create wishlists, receive contributions, automatic distribution when goals met

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-already-contributed (err u105))
(define-constant err-goal-reached (err u106))
(define-constant err-deadline-passed (err u107))
(define-constant err-contract-paused (err u108))
(define-constant err-not-funded (err u109))

;; Data Variables
(define-data-var next-wishlist-id uint u1)
(define-data-var next-wish-id uint u1)
(define-data-var platform-fee uint u200) ;; 2% in basis points
(define-data-var min-contribution uint u1000000) ;; 1 STX minimum
(define-data-var contract-paused bool false)

;; Data Maps
(define-map wishlists
    { wishlist-id: uint }
    {
        owner: principal,
        title: (string-ascii 64),
        description: (string-ascii 256),
        occasion: (string-ascii 32),
        deadline: uint,
        is-public: bool,
        total-wishes: uint,
        funded-wishes: uint,
        total-raised: uint,
        contributor-count: uint,
        status: (string-ascii 16),
        created-at: uint
    }
)

(define-map wishes
    { wish-id: uint }
    {
        wishlist-id: uint,
        item-name: (string-ascii 64),
        item-description: (string-ascii 256),
        item-url: (string-ascii 128),
        target-amount: uint,
        current-amount: uint,
        priority: uint,
        is-funded: bool,
        contributor-count: uint,
        created-at: uint
    }
)

(define-map wish-contributions
    { wish-id: uint, contributor: principal }
    {
        amount: uint,
        message: (string-ascii 128),
        is-anonymous: bool,
        contributed-at: uint
    }
)

(define-map user-profiles
    { user: principal }
    {
        display-name: (string-ascii 32),
        wishlists-created: uint,
        wishes-funded: uint,
        total-contributed: uint,
        total-received: uint,
        reputation-score: uint
    }
)

(define-map wishlist-followers
    { wishlist-id: uint, follower: principal }
    {
        following: bool,
        notifications-enabled: bool,
        followed-at: uint
    }
)

(define-map thank-you-notes
    { wish-id: uint }
    {
        note: (string-ascii 256),
        sent-at: uint
    }
)

;; Authorization Functions
(define-private (is-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (is-wishlist-owner (wishlist-id uint))
    (match (map-get? wishlists { wishlist-id: wishlist-id })
        wishlist (is-eq tx-sender (get owner wishlist))
        false
    )
)

(define-private (has-contributed (wish-id uint) (contributor principal))
    (is-some (map-get? wish-contributions { wish-id: wish-id, contributor: contributor }))
)

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-input)
        (var-set platform-fee new-fee)
        (ok true)
    )
)

(define-public (set-min-contribution (new-min uint))
    (begin
        (asserts! (is-owner) err-owner-only)
        (var-set min-contribution new-min)
        (ok true)
    )
)

(define-public (pause-contract)
    (begin
        (asserts! (is-owner) err-owner-only)
        (var-set contract-paused true)
        (ok true)
    )
)

(define-public (unpause-contract)
    (begin
        (asserts! (is-owner) err-owner-only)
        (var-set contract-paused false)
        (ok true)
    )
)

;; User Profile Functions
(define-public (create-profile (display-name (string-ascii 32)))
    (let
        ((existing-profile (map-get? user-profiles { user: tx-sender })))
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (is-none existing-profile) err-already-contributed)
            (asserts! (> (len display-name) u0) err-invalid-input)
            
            (map-set user-profiles
                { user: tx-sender }
                {
                    display-name: display-name,
                    wishlists-created: u0,
                    wishes-funded: u0,
                    total-contributed: u0,
                    total-received: u0,
                    reputation-score: u100
                }
            )
            (ok true)
        )
    )
)

;; Wishlist Creation and Management
(define-public (create-wishlist
    (title (string-ascii 64))
    (description (string-ascii 256))
    (occasion (string-ascii 32))
    (deadline uint)
    (is-public bool))
    (let
        (
            (wishlist-id (var-get next-wishlist-id))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (> (len title) u0) err-invalid-input)
            (asserts! (> deadline u0) err-invalid-input)
            
            (map-set wishlists
                { wishlist-id: wishlist-id }
                {
                    owner: tx-sender,
                    title: title,
                    description: description,
                    occasion: occasion,
                    deadline: deadline,
                    is-public: is-public,
                    total-wishes: u0,
                    funded-wishes: u0,
                    total-raised: u0,
                    contributor-count: u0,
                    status: "active",
                    created-at: u0
                }
            )
            
            ;; Update user stats
            (update-user-wishlist-stats tx-sender)
            
            ;; Increment wishlist ID
            (var-set next-wishlist-id (+ wishlist-id u1))
            
            (ok wishlist-id)
        )
    )
)

(define-public (add-wish
    (wishlist-id uint)
    (item-name (string-ascii 64))
    (item-description (string-ascii 256))
    (item-url (string-ascii 128))
    (target-amount uint)
    (priority uint))
    (let
        (
            (wish-id (var-get next-wish-id))
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: wishlist-id }) err-not-found))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (is-wishlist-owner wishlist-id) err-unauthorized)
            (asserts! (is-eq (get status wishlist-data) "active") err-deadline-passed)
            (asserts! (> (len item-name) u0) err-invalid-input)
            (asserts! (> target-amount u0) err-invalid-input)
            (asserts! (and (>= priority u1) (<= priority u5)) err-invalid-input)
            
            (map-set wishes
                { wish-id: wish-id }
                {
                    wishlist-id: wishlist-id,
                    item-name: item-name,
                    item-description: item-description,
                    item-url: item-url,
                    target-amount: target-amount,
                    current-amount: u0,
                    priority: priority,
                    is-funded: false,
                    contributor-count: u0,
                    created-at: u0
                }
            )
            
            ;; Update wishlist total wishes
            (map-set wishlists
                { wishlist-id: wishlist-id }
                (merge wishlist-data {
                    total-wishes: (+ (get total-wishes wishlist-data) u1)
                })
            )
            
            ;; Increment wish ID
            (var-set next-wish-id (+ wish-id u1))
            
            (ok wish-id)
        )
    )
)

(define-public (contribute-to-wish
    (wish-id uint)
    (amount uint)
    (message (string-ascii 128))
    (is-anonymous bool))
    (let
        (
            (wish-data (unwrap! (map-get? wishes { wish-id: wish-id }) err-not-found))
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: (get wishlist-id wish-data) }) err-not-found))
            (platform-fee-amount (/ (* amount (var-get platform-fee)) u10000))
            (net-contribution (- amount platform-fee-amount))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (>= amount (var-get min-contribution)) err-insufficient-funds)
            (asserts! (not (is-eq tx-sender (get owner wishlist-data))) err-unauthorized)
            (asserts! (not (get is-funded wish-data)) err-goal-reached)
            (asserts! (>= (get deadline wishlist-data) u0) err-deadline-passed)
            
            ;; Transfer contribution to contract
            (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
            
            ;; Pay platform fee
            (try! (as-contract (stx-transfer? platform-fee-amount tx-sender contract-owner)))
            
            ;; Record contribution
            (map-set wish-contributions
                { wish-id: wish-id, contributor: tx-sender }
                {
                    amount: net-contribution,
                    message: message,
                    is-anonymous: is-anonymous,
                    contributed-at: u0
                }
            )
            
            ;; Update wish amounts
            (let
                (
                    (new-current-amount (+ (get current-amount wish-data) net-contribution))
                    (is-now-funded (>= new-current-amount (get target-amount wish-data)))
                )
                (begin
                    (map-set wishes
                        { wish-id: wish-id }
                        (merge wish-data {
                            current-amount: new-current-amount,
                            is-funded: is-now-funded,
                            contributor-count: (+ (get contributor-count wish-data) u1)
                        })
                    )
                    
                    ;; Update wishlist stats
                    (map-set wishlists
                        { wishlist-id: (get wishlist-id wish-data) }
                        (merge wishlist-data {
                            total-raised: (+ (get total-raised wishlist-data) net-contribution),
                            funded-wishes: (if is-now-funded 
                                (+ (get funded-wishes wishlist-data) u1)
                                (get funded-wishes wishlist-data)
                            ),
                            contributor-count: (+ (get contributor-count wishlist-data) u1)
                        })
                    )
                    
                    ;; Update contributor stats
                    (update-contributor-stats tx-sender net-contribution is-now-funded)
                    
                    ;; If wish is now fully funded, disburse to owner
                    (if is-now-funded
                        (disburse-wish-funds wish-id)
                        (ok true)
                    )
                )
            )
        )
    )
)

(define-private (disburse-wish-funds (wish-id uint))
    (let
        (
            (wish-data (unwrap! (map-get? wishes { wish-id: wish-id }) err-not-found))
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: (get wishlist-id wish-data) }) err-not-found))
            (amount-to-disburse (get current-amount wish-data))
        )
        (begin
            ;; Transfer funds to wishlist owner
            (try! (as-contract (stx-transfer? amount-to-disburse tx-sender (get owner wishlist-data))))
            
            ;; Update owner stats
            (update-owner-received-stats (get owner wishlist-data) amount-to-disburse)
            
            (ok true)
        )
    )
)

(define-public (withdraw-partial-funds (wish-id uint))
    (let
        (
            (wish-data (unwrap! (map-get? wishes { wish-id: wish-id }) err-not-found))
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: (get wishlist-id wish-data) }) err-not-found))
            (current-amount (get current-amount wish-data))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (is-wishlist-owner (get wishlist-id wish-data)) err-unauthorized)
            (asserts! (< u0 (get deadline wishlist-data)) err-invalid-input)
            (asserts! (> current-amount u0) err-not-funded)
            (asserts! (not (get is-funded wish-data)) err-goal-reached)
            
            ;; Transfer available funds to owner
            (try! (as-contract (stx-transfer? current-amount tx-sender (get owner wishlist-data))))
            
            ;; Update wish to show funds withdrawn
            (map-set wishes
                { wish-id: wish-id }
                (merge wish-data {
                    current-amount: u0
                })
            )
            
            ;; Update owner stats
            (update-owner-received-stats (get owner wishlist-data) current-amount)
            
            (ok current-amount)
        )
    )
)

(define-public (send-thank-you-note
    (wish-id uint)
    (note (string-ascii 256)))
    (let
        (
            (wish-data (unwrap! (map-get? wishes { wish-id: wish-id }) err-not-found))
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: (get wishlist-id wish-data) }) err-not-found))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (is-eq tx-sender (get owner wishlist-data)) err-unauthorized)
            (asserts! (get is-funded wish-data) err-not-funded)
            (asserts! (> (len note) u0) err-invalid-input)
            
            (map-set thank-you-notes
                { wish-id: wish-id }
                {
                    note: note,
                    sent-at: u0
                }
            )
            
            (ok true)
        )
    )
)

(define-public (follow-wishlist (wishlist-id uint) (enable-notifications bool))
    (let
        (
            (wishlist-data (unwrap! (map-get? wishlists { wishlist-id: wishlist-id }) err-not-found))
        )
        (begin
            (asserts! (not (var-get contract-paused)) err-contract-paused)
            (asserts! (get is-public wishlist-data) err-unauthorized)
            (asserts! (not (is-eq tx-sender (get owner wishlist-data))) err-unauthorized)
            
            (map-set wishlist-followers
                { wishlist-id: wishlist-id, follower: tx-sender }
                {
                    following: true,
                    notifications-enabled: enable-notifications,
                    followed-at: u0
                }
            )
            
            (ok true)
        )
    )
)

(define-public (unfollow-wishlist (wishlist-id uint))
    (begin
        (asserts! (not (var-get contract-paused)) err-contract-paused)
        
        (map-set wishlist-followers
            { wishlist-id: wishlist-id, follower: tx-sender }
            {
                following: false,
                notifications-enabled: false,
                followed-at: u0
            }
        )
        
        (ok true)
    )
)

;; Helper Functions (Optimized)
(define-private (update-user-wishlist-stats (user principal))
    (match (map-get? user-profiles { user: user })
        profile (begin
            (map-set user-profiles
                { user: user }
                (merge profile {
                    wishlists-created: (+ (get wishlists-created profile) u1)
                })
            )
            true
        )
        true
    )
)

(define-private (update-contributor-stats (contributor principal) (amount uint) (is-funded bool))
    (match (map-get? user-profiles { user: contributor })
        profile (begin
            (map-set user-profiles
                { user: contributor }
                (merge profile {
                    wishes-funded: (if is-funded 
                        (+ (get wishes-funded profile) u1)
                        (get wishes-funded profile)
                    ),
                    total-contributed: (+ (get total-contributed profile) amount),
                    reputation-score: (+ (get reputation-score profile) u5)
                })
            )
            true
        )
        true
    )
)

(define-private (update-owner-received-stats (owner principal) (amount uint))
    (match (map-get? user-profiles { user: owner })
        profile (begin
            (map-set user-profiles
                { user: owner }
                (merge profile {
                    total-received: (+ (get total-received profile) amount)
                })
            )
            true
        )
        true
    )
)

;; Optimized batch query functions
(define-public (get-multiple-wishlists (wishlist-ids (list 20 uint)))
    (ok (map get-wishlist-safe wishlist-ids))
)

(define-private (get-wishlist-safe (wishlist-id uint))
    (map-get? wishlists { wishlist-id: wishlist-id })
)

(define-public (get-multiple-wishes (wish-ids (list 20 uint)))
    (ok (map get-wish-safe wish-ids))
)

(define-private (get-wish-safe (wish-id uint))
    (map-get? wishes { wish-id: wish-id })
)

;; Read-Only Functions
(define-read-only (get-wishlist (wishlist-id uint))
    (map-get? wishlists { wishlist-id: wishlist-id })
)

(define-read-only (get-wish (wish-id uint))
    (map-get? wishes { wish-id: wish-id })
)

(define-read-only (get-contribution (wish-id uint) (contributor principal))
    (map-get? wish-contributions { wish-id: wish-id, contributor: contributor })
)

(define-read-only (get-user-profile (user principal))
    (map-get? user-profiles { user: user })
)

(define-read-only (get-follower-status (wishlist-id uint) (follower principal))
    (map-get? wishlist-followers { wishlist-id: wishlist-id, follower: follower })
)

(define-read-only (get-thank-you-note (wish-id uint))
    (map-get? thank-you-notes { wish-id: wish-id })
)

(define-read-only (get-contract-info)
    {
        next-wishlist-id: (var-get next-wishlist-id),
        next-wish-id: (var-get next-wish-id),
        platform-fee: (var-get platform-fee),
        min-contribution: (var-get min-contribution),
        is-paused: (var-get contract-paused)
    }
)

(define-read-only (get-wish-progress (wish-id uint))
    (match (map-get? wishes { wish-id: wish-id })
        wish (some {
            target-amount: (get target-amount wish),
            current-amount: (get current-amount wish),
            percentage-funded: (if (> (get target-amount wish) u0)
                (/ (* (get current-amount wish) u100) (get target-amount wish))
                u0
            ),
            amount-remaining: (if (> (get target-amount wish) (get current-amount wish))
                (- (get target-amount wish) (get current-amount wish))
                u0
            ),
            is-funded: (get is-funded wish),
            contributor-count: (get contributor-count wish)
        })
        none
    )
)

(define-read-only (get-wishlist-summary (wishlist-id uint))
    (match (map-get? wishlists { wishlist-id: wishlist-id })
        wishlist (some {
            total-wishes: (get total-wishes wishlist),
            funded-wishes: (get funded-wishes wishlist),
            completion-rate: (if (> (get total-wishes wishlist) u0)
                (/ (* (get funded-wishes wishlist) u100) (get total-wishes wishlist))
                u0
            ),
            total-raised: (get total-raised wishlist),
            contributor-count: (get contributor-count wishlist),
            status: (get status wishlist),
            is-expired: (< (get deadline wishlist) u0)
        })
        none
    )
)

;; Emergency Functions
(define-public (emergency-withdraw)
    (begin
        (asserts! (is-owner) err-owner-only)
        (asserts! (var-get contract-paused) err-unauthorized)
        (as-contract (stx-transfer? (stx-get-balance tx-sender) tx-sender contract-owner))
    )
)