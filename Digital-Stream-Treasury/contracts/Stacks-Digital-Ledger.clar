;; Decentralized Music Royalty Distribution Contract
;; A comprehensive smart contract for managing music streaming royalties,
;; enabling transparent revenue sharing between artists, platforms, and rights holders.
;; Supports real-time streaming data processing, automated royalty calculations,
;; and secure STX-based payments to registered music creators.

;; CONSTANTS & ERROR DEFINITIONS
;; Contract Configuration
(define-constant contract-administrator tx-sender)
(define-constant maximum-royalty-percentage u100)
(define-constant minimum-revenue-per-stream u1)
(define-constant maximum-creator-id u999999)
(define-constant maximum-track-id u999999)
(define-constant maximum-platform-id u999999)

;; Error Constants - All validation and operational errors
(define-constant ERR-UNAUTHORIZED-ACCESS (err u1001))
(define-constant ERR-MUSIC-CREATOR-NOT-REGISTERED (err u1002))
(define-constant ERR-TRACK-RECORD-NOT-FOUND (err u1003))
(define-constant ERR-INSUFFICIENT-CONTRACT-BALANCE (err u1004))
(define-constant ERR-INVALID-ROYALTY-PERCENTAGE (err u1005))
(define-constant ERR-DUPLICATE-TRACK-REGISTRATION (err u1006))
(define-constant ERR-DUPLICATE-ARTIST-REGISTRATION (err u1007))
(define-constant ERR-INVALID-MONETARY-AMOUNT (err u1008))
(define-constant ERR-INACTIVE-ARTIST-ACCOUNT (err u1009))
(define-constant ERR-ZERO-PENDING-ROYALTIES (err u1010))
(define-constant ERR-STREAMING-PLATFORM-NOT-AUTHORIZED (err u1011))
(define-constant ERR-INVALID-INPUT-DATA (err u1012))
(define-constant ERR-EMPTY-STRING-INPUT (err u1013))
(define-constant ERR-INVALID-ID-RANGE (err u1014))
(define-constant ERR-INVALID-PRINCIPAL-ADDRESS (err u1015))

;; DATA STORAGE VARIABLES
;; Global Contract State
(define-data-var total-contract-balance uint u0)
(define-data-var registered-artists-count uint u0)
(define-data-var registered-tracks-count uint u0)
(define-data-var total-streams-processed uint u0)
(define-data-var contract-deployment-height uint stacks-block-height)

;; DATA MAPS - ORGANIZED BY ENTITY TYPE
;; Artist/Creator Registry
(define-map music-creators-registry
  { creator-unique-id: uint }
  {
    wallet-address: principal,
    display-name: (string-ascii 64),
    assigned-royalty-rate: uint,
    lifetime-earnings-total: uint,
    account-status-active: bool,
    registration-block-height: uint
  }
)

;; Music Track Catalog
(define-map music-tracks-catalog
  { track-unique-id: uint }
  {
    owner-creator-id: uint,
    track-title: (string-ascii 128),
    cumulative-stream-count: uint,
    earnings-per-single-stream: uint,
    total-track-revenue: uint,
    track-creation-timestamp: uint
  }
)

;; Creator-Track Ownership Mapping
(define-map creator-track-ownership-links
  { owner-creator-id: uint, owned-track-id: uint }
  { ownership-verified: bool }
)

;; Pending Royalty Distributions
(define-map pending-creator-payments
  { beneficiary-creator-id: uint }
  { accumulated-royalty-amount: uint }
)

;; Authorized Streaming Platform Registry
(define-map streaming-service-providers
  { platform-unique-id: uint }
  {
    service-display-name: (string-ascii 64),
    platform-wallet-address: principal,
    authorization-status-active: bool,
    total-streams-reported: uint
  }
)

;; Revenue Distribution History
(define-map historical-payment-records
  { payment-transaction-id: uint }
  {
    recipient-creator-id: uint,
    distributed-amount: uint,
    distribution-block-height: uint
  }
)

;; PRIVATE UTILITY FUNCTIONS
;; Administrative Access Verification
(define-private (verify-administrator-privileges)
  (is-eq tx-sender contract-administrator)
)

;; Creator Account Validation
(define-private (validate-creator-exists-and-active (target-creator-id uint))
  (match (map-get? music-creators-registry { creator-unique-id: target-creator-id })
    creator-account-data 
    (and 
      (is-some (some creator-account-data))
      (get account-status-active creator-account-data)
    )
    false
  )
)

;; Royalty Percentage Bounds Checking
(define-private (validate-royalty-percentage-bounds (percentage-value uint))
  (and (> percentage-value u0) (<= percentage-value maximum-royalty-percentage))
)

;; Principal Address Validation
(define-private (validate-principal-address (wallet-address principal))
  (not (is-eq wallet-address 'SP000000000000000000002Q6VF78))
)

;; Input Validation Functions
(define-private (validate-string-not-empty (input-string (string-ascii 64)))
  (> (len input-string) u0)
)

(define-private (validate-long-string-not-empty (input-string (string-ascii 128)))
  (> (len input-string) u0)
)

(define-private (validate-creator-id-range (creator-id uint))
  (and (> creator-id u0) (<= creator-id maximum-creator-id))
)

(define-private (validate-track-id-range (track-id uint))
  (and (> track-id u0) (<= track-id maximum-track-id))
)

(define-private (validate-platform-id-range (platform-id uint))
  (and (> platform-id u0) (<= platform-id maximum-platform-id))
)

;; PUBLIC FUNCTIONS - ARTIST MANAGEMENT
;; Register New Music Creator/Artist
(define-public (register-new-music-creator (creator-display-name (string-ascii 64)) (initial-royalty-percentage uint))
  (let ((next-available-creator-id (+ (var-get registered-artists-count) u1)))
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-string-not-empty creator-display-name) ERR-EMPTY-STRING-INPUT)
    (asserts! (validate-royalty-percentage-bounds initial-royalty-percentage) ERR-INVALID-ROYALTY-PERCENTAGE)
    (asserts! (validate-creator-id-range next-available-creator-id) ERR-INVALID-ID-RANGE)
    (asserts! (is-none (map-get? music-creators-registry { creator-unique-id: next-available-creator-id })) 
              ERR-DUPLICATE-ARTIST-REGISTRATION)
    
    ;; Create new creator record with validated inputs
    (map-set music-creators-registry
      { creator-unique-id: next-available-creator-id }
      {
        wallet-address: tx-sender,
        display-name: creator-display-name,
        assigned-royalty-rate: initial-royalty-percentage,
        lifetime-earnings-total: u0,
        account-status-active: true,
        registration-block-height: stacks-block-height
      }
    )
    
    ;; Update global counter
    (var-set registered-artists-count next-available-creator-id)
    (ok next-available-creator-id)
  )
)

;; Update Creator's Royalty Rate (Self-Service)
(define-public (modify-creator-royalty-rate (target-creator-id uint) (updated-royalty-percentage uint))
  (let ((existing-creator-data (unwrap! (map-get? music-creators-registry { creator-unique-id: target-creator-id }) 
                                        ERR-MUSIC-CREATOR-NOT-REGISTERED)))
    (asserts! (validate-creator-id-range target-creator-id) ERR-INVALID-ID-RANGE)
    (asserts! (is-eq tx-sender (get wallet-address existing-creator-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-royalty-percentage-bounds updated-royalty-percentage) ERR-INVALID-ROYALTY-PERCENTAGE)
    (asserts! (get account-status-active existing-creator-data) ERR-INACTIVE-ARTIST-ACCOUNT)
    
    ;; Apply royalty rate update with validated input
    (map-set music-creators-registry
      { creator-unique-id: target-creator-id }
      (merge existing-creator-data { assigned-royalty-rate: updated-royalty-percentage })
    )
    
    (ok updated-royalty-percentage)
  )
)

;; Deactivate Creator Account
(define-public (deactivate-creator-account (target-creator-id uint))
  (let ((existing-creator-data (unwrap! (map-get? music-creators-registry { creator-unique-id: target-creator-id }) 
                                        ERR-MUSIC-CREATOR-NOT-REGISTERED)))
    (asserts! (validate-creator-id-range target-creator-id) ERR-INVALID-ID-RANGE)
    (asserts! (or 
                (verify-administrator-privileges) 
                (is-eq tx-sender (get wallet-address existing-creator-data))) 
              ERR-UNAUTHORIZED-ACCESS)
    
    ;; Set account status to inactive with validated ID
    (map-set music-creators-registry
      { creator-unique-id: target-creator-id }
      (merge existing-creator-data { account-status-active: false })
    )
    
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - TRACK MANAGEMENT  
;; Register New Music Track
(define-public (register-new-music-track (track-owner-creator-id uint) (track-title (string-ascii 128)) (revenue-per-stream-amount uint))
  (let ((next-available-track-id (+ (var-get registered-tracks-count) u1)))
    (asserts! (validate-creator-id-range track-owner-creator-id) ERR-INVALID-ID-RANGE)
    (asserts! (validate-track-id-range next-available-track-id) ERR-INVALID-ID-RANGE)
    (asserts! (validate-long-string-not-empty track-title) ERR-EMPTY-STRING-INPUT)
    (asserts! (validate-creator-exists-and-active track-owner-creator-id) ERR-MUSIC-CREATOR-NOT-REGISTERED)
    (asserts! (>= revenue-per-stream-amount minimum-revenue-per-stream) ERR-INVALID-MONETARY-AMOUNT)
    
    ;; Create track record with validated inputs
    (map-set music-tracks-catalog
      { track-unique-id: next-available-track-id }
      {
        owner-creator-id: track-owner-creator-id,
        track-title: track-title,
        cumulative-stream-count: u0,
        earnings-per-single-stream: revenue-per-stream-amount,
        total-track-revenue: u0,
        track-creation-timestamp: stacks-block-height
      }
    )
    
    ;; Establish ownership link with validated IDs
    (map-set creator-track-ownership-links
      { owner-creator-id: track-owner-creator-id, owned-track-id: next-available-track-id }
      { ownership-verified: true }
    )
    
    ;; Update global counter
    (var-set registered-tracks-count next-available-track-id)
    (ok next-available-track-id)
  )
)

;; PUBLIC FUNCTIONS - STREAMING & ROYALTIES
;; Process Streaming Data and Calculate Royalties
(define-public (process-streaming-data-and-royalties (target-track-id uint) (new-streams-count uint))
  (let (
    (existing-track-data (unwrap! (map-get? music-tracks-catalog { track-unique-id: target-track-id }) 
                                  ERR-TRACK-RECORD-NOT-FOUND))
    (track-owner-data (unwrap! (map-get? music-creators-registry { creator-unique-id: (get owner-creator-id existing-track-data) }) 
                               ERR-MUSIC-CREATOR-NOT-REGISTERED))
    (updated-total-streams (+ (get cumulative-stream-count existing-track-data) new-streams-count))
    (newly-generated-revenue (* new-streams-count (get earnings-per-single-stream existing-track-data)))
    (updated-track-total-revenue (+ (get total-track-revenue existing-track-data) newly-generated-revenue))
    (calculated-creator-royalty (/ (* newly-generated-revenue (get assigned-royalty-rate track-owner-data)) u100))
    (existing-pending-royalties (default-to u0 (get accumulated-royalty-amount 
                                                    (map-get? pending-creator-payments { beneficiary-creator-id: (get owner-creator-id existing-track-data) }))))
  )
    (asserts! (validate-track-id-range target-track-id) ERR-INVALID-ID-RANGE)
    (asserts! (> new-streams-count u0) ERR-INVALID-MONETARY-AMOUNT)
    (asserts! (get account-status-active track-owner-data) ERR-INACTIVE-ARTIST-ACCOUNT)
    
    ;; Update track streaming statistics with validated track ID
    (map-set music-tracks-catalog
      { track-unique-id: target-track-id }
      (merge existing-track-data {
        cumulative-stream-count: updated-total-streams,
        total-track-revenue: updated-track-total-revenue
      })
    )
    
    ;; Accumulate pending creator royalties
    (map-set pending-creator-payments
      { beneficiary-creator-id: (get owner-creator-id existing-track-data) }
      { accumulated-royalty-amount: (+ existing-pending-royalties calculated-creator-royalty) }
    )
    
    ;; Update global contract state
    (var-set total-contract-balance (+ (var-get total-contract-balance) newly-generated-revenue))
    (var-set total-streams-processed (+ (var-get total-streams-processed) new-streams-count))
    
    (ok {
      processed-streams: new-streams-count,
      generated-revenue: newly-generated-revenue,
      creator-royalty-earned: calculated-creator-royalty
    })
  )
)

;; Execute Royalty Distribution to Creator
(define-public (execute-royalty-distribution (beneficiary-creator-id uint))
  (let (
    (creator-account-data (unwrap! (map-get? music-creators-registry { creator-unique-id: beneficiary-creator-id }) 
                                   ERR-MUSIC-CREATOR-NOT-REGISTERED))
    (pending-payment-amount (default-to u0 (get accumulated-royalty-amount 
                                               (map-get? pending-creator-payments { beneficiary-creator-id: beneficiary-creator-id }))))
  )
    (asserts! (validate-creator-id-range beneficiary-creator-id) ERR-INVALID-ID-RANGE)
    (asserts! (> pending-payment-amount u0) ERR-ZERO-PENDING-ROYALTIES)
    (asserts! (>= (var-get total-contract-balance) pending-payment-amount) ERR-INSUFFICIENT-CONTRACT-BALANCE)
    (asserts! (get account-status-active creator-account-data) ERR-INACTIVE-ARTIST-ACCOUNT)
    
    ;; Execute STX transfer to creator
    (try! (stx-transfer? pending-payment-amount (as-contract tx-sender) (get wallet-address creator-account-data)))
    
    ;; Update creator's lifetime earnings with validated ID
    (map-set music-creators-registry
      { creator-unique-id: beneficiary-creator-id }
      (merge creator-account-data {
        lifetime-earnings-total: (+ (get lifetime-earnings-total creator-account-data) pending-payment-amount)
      })
    )
    
    ;; Clear pending royalties with validated ID
    (map-delete pending-creator-payments { beneficiary-creator-id: beneficiary-creator-id })
    
    ;; Update contract balance
    (var-set total-contract-balance (- (var-get total-contract-balance) pending-payment-amount))
    
    (ok pending-payment-amount)
  )
)

;; PUBLIC FUNCTIONS - PLATFORM MANAGEMENT
;; Register Authorized Streaming Platform
(define-public (register-streaming-platform (platform-identifier uint) (platform-display-name (string-ascii 64)) (platform-wallet principal))
  (begin
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-platform-id-range platform-identifier) ERR-INVALID-ID-RANGE)
    (asserts! (validate-string-not-empty platform-display-name) ERR-EMPTY-STRING-INPUT)
    (asserts! (validate-principal-address platform-wallet) ERR-INVALID-PRINCIPAL-ADDRESS)
    
    ;; Register platform with validated inputs
    (map-set streaming-service-providers
      { platform-unique-id: platform-identifier }
      {
        service-display-name: platform-display-name,
        platform-wallet-address: platform-wallet,
        authorization-status-active: true,
        total-streams-reported: u0
      }
    )
    
    (ok true)
  )
)

;; Contract Funding by Streaming Platforms
(define-public (contribute-platform-revenue)
  (let ((contribution-amount (stx-get-balance tx-sender)))
    (asserts! (> contribution-amount u0) ERR-INVALID-MONETARY-AMOUNT)
    
    (try! (stx-transfer? contribution-amount tx-sender (as-contract tx-sender)))
    (var-set total-contract-balance (+ (var-get total-contract-balance) contribution-amount))
    
    (ok contribution-amount)
  )
)

;; READ-ONLY QUERY FUNCTIONS
;; Retrieve Creator Profile Information
(define-read-only (get-creator-profile-details (creator-identifier uint))
  (if (validate-creator-id-range creator-identifier)
    (map-get? music-creators-registry { creator-unique-id: creator-identifier })
    none
  )
)

;; Retrieve Track Information
(define-read-only (get-track-details (track-identifier uint))
  (if (validate-track-id-range track-identifier)
    (map-get? music-tracks-catalog { track-unique-id: track-identifier })
    none
  )
)

;; Check Pending Royalty Amount
(define-read-only (get-pending-creator-royalties (creator-identifier uint))
  (if (validate-creator-id-range creator-identifier)
    (default-to u0 (get accumulated-royalty-amount 
                       (map-get? pending-creator-payments { beneficiary-creator-id: creator-identifier })))
    u0
  )
)

;; Get Current Contract Financial Status
(define-read-only (get-contract-financial-summary)
  {
    total-balance: (var-get total-contract-balance),
    registered-creators: (var-get registered-artists-count),
    registered-tracks: (var-get registered-tracks-count),
    total-streams: (var-get total-streams-processed)
  }
)

;; Verify Creator-Track Ownership
(define-read-only (verify-track-ownership (creator-identifier uint) (track-identifier uint))
  (if (and (validate-creator-id-range creator-identifier) (validate-track-id-range track-identifier))
    (is-some (map-get? creator-track-ownership-links { owner-creator-id: creator-identifier, owned-track-id: track-identifier }))
    false
  )
)

;; Get Streaming Platform Information
(define-read-only (get-streaming-platform-details (platform-identifier uint))
  (if (validate-platform-id-range platform-identifier)
    (map-get? streaming-service-providers { platform-unique-id: platform-identifier })
    none
  )
)

;; Calculate Projected Royalty for Stream Count
(define-read-only (calculate-projected-royalty-earnings (track-identifier uint) (projected-stream-count uint))
  (if (and (validate-track-id-range track-identifier) (> projected-stream-count u0))
    (match (map-get? music-tracks-catalog { track-unique-id: track-identifier })
      track-information 
      (match (map-get? music-creators-registry { creator-unique-id: (get owner-creator-id track-information) })
        creator-information
        (let (
          (projected-gross-revenue (* projected-stream-count (get earnings-per-single-stream track-information)))
          (projected-creator-royalty (/ (* projected-gross-revenue (get assigned-royalty-rate creator-information)) u100))
        )
          (some {
            gross-revenue-projection: projected-gross-revenue,
            creator-royalty-projection: projected-creator-royalty,
            platform-retention: (- projected-gross-revenue projected-creator-royalty)
          })
        )
        none
      )
      none
    )
    none
  )
)

;; Get Contract Deployment Information
(define-read-only (get-contract-deployment-info)
  {
    administrator: contract-administrator,
    deployment-height: (var-get contract-deployment-height),
    current-height: stacks-block-height
  }
)