
;; title: genetic-profile-matcher
;; version: 1.0
;; summary: Matches patients with suitable genetic therapies while preserving privacy
;; description: Advanced system for genomic compatibility analysis and personalized therapy recommendations

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-NOT-FOUND (err u301))
(define-constant ERR-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-PROFILE (err u303))
(define-constant ERR-INCOMPATIBLE-THERAPY (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-INSUFFICIENT-COMPATIBILITY (err u306))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var profile-counter uint u0)
(define-data-var therapy-counter uint u0)
(define-data-var match-counter uint u0)
(define-data-var min-compatibility-score uint u70) ;; Minimum 70% compatibility
(define-data-var matching-fee uint u100000) ;; 0.1 STX fee for matching service

;; Privacy levels
(define-constant PRIVACY-PUBLIC u0)
(define-constant PRIVACY-RESTRICTED u1)
(define-constant PRIVACY-PRIVATE u2)

;; Therapy categories
(define-constant THERAPY-GENE u1)
(define-constant THERAPY-CELL u2)
(define-constant THERAPY-IMMUNOTHERAPY u3)
(define-constant THERAPY-CRISPR u4)
(define-constant THERAPY-RNA u5)

;; Data maps
(define-map genetic-profiles
    { patient-id: principal }
    {
        profile-hash: (buff 64), ;; Hash of genetic markers
        privacy-level: uint,
        created-at: uint,
        last-updated: uint,
        authorized-researchers: (list 10 principal),
        therapy-history: (list 20 uint),
        compatibility-scores: (list 50 { therapy-id: uint, score: uint }),
        is-verified: bool
    }
)

(define-map genetic-therapies
    { therapy-id: uint }
    {
        name: (string-ascii 100),
        description: (string-ascii 500),
        target-markers: (list 20 (buff 32)), ;; Genetic markers required
        category: uint,
        success-rate: uint,
        side-effects: (string-ascii 200),
        provider: principal,
        cost: uint,
        approval-status: (string-ascii 50),
        patient-count: uint,
        effectiveness-rating: uint
    }
)

(define-map therapy-matches
    { match-id: uint }
    {
        patient: principal,
        therapy-id: uint,
        compatibility-score: uint,
        recommendation-level: uint, ;; 1=low, 2=medium, 3=high
        created-at: uint,
        status: uint, ;; 0=pending, 1=accepted, 2=declined, 3=completed
        outcomes: (optional (string-ascii 300)),
        side-effects-reported: (optional (string-ascii 200))
    }
)

(define-map patient-outcomes
    { patient: principal, therapy-id: uint }
    {
        treatment-start: uint,
        treatment-duration: uint,
        effectiveness-score: uint, ;; 1-100 scale
        side-effects: (string-ascii 200),
        quality-of-life-improvement: uint,
        would-recommend: bool,
        follow-up-required: bool
    }
)

(define-map healthcare-providers
    { provider: principal }
    {
        name: (string-ascii 100),
        specializations: (list 10 uint),
        success-rate: uint,
        patient-count: uint,
        certification-level: uint,
        is-verified: bool
    }
)

(define-map research-access-logs
    { log-id: uint }
    {
        researcher: principal,
        patient: principal,
        data-accessed: (string-ascii 100),
        purpose: (string-ascii 200),
        timestamp: uint,
        consent-given: bool
    }
)

;; Public functions
(define-public (create-genetic-profile (profile-hash (buff 64)) (privacy-level uint))
    (let (
        (patient tx-sender)
        (profile-id (+ (var-get profile-counter) u1))
    )
        ;; Validate privacy level
        (asserts! (and (>= privacy-level u0) (<= privacy-level u2)) ERR-INVALID-PROFILE)
        
        ;; Check if profile already exists
        (asserts! (is-none (map-get? genetic-profiles { patient-id: patient })) ERR-ALREADY-EXISTS)
        
        ;; Create genetic profile
        (map-set genetic-profiles
            { patient-id: patient }
            {
                profile-hash: profile-hash,
                privacy-level: privacy-level,
                created-at: block-height,
                last-updated: block-height,
                authorized-researchers: (list),
                therapy-history: (list),
                compatibility-scores: (list),
                is-verified: false
            }
        )
        
        ;; Update counter
        (var-set profile-counter profile-id)
        
        (ok profile-id)
    )
)

(define-public (register-therapy 
    (name (string-ascii 100))
    (description (string-ascii 500))
    (target-markers (list 20 (buff 32)))
    (category uint)
    (success-rate uint)
    (side-effects (string-ascii 200))
    (cost uint)
)
    (let (
        (therapy-id (+ (var-get therapy-counter) u1))
        (provider tx-sender)
    )
        ;; Validate inputs
        (asserts! (and (>= category u1) (<= category u5)) ERR-INVALID-PROFILE)
        (asserts! (<= success-rate u100) ERR-INVALID-PROFILE)
        
        ;; Create therapy entry
        (map-set genetic-therapies
            { therapy-id: therapy-id }
            {
                name: name,
                description: description,
                target-markers: target-markers,
                category: category,
                success-rate: success-rate,
                side-effects: side-effects,
                provider: provider,
                cost: cost,
                approval-status: "pending",
                patient-count: u0,
                effectiveness-rating: u0
            }
        )
        
        ;; Update counter
        (var-set therapy-counter therapy-id)
        
        (ok therapy-id)
    )
)

(define-public (find-compatible-therapies (patient principal))
    (let (
        (patient-profile (unwrap! (map-get? genetic-profiles { patient-id: patient }) ERR-NOT-FOUND))
        (match-id (+ (var-get match-counter) u1))
    )
        ;; Pay matching fee
        (try! (stx-transfer? (var-get matching-fee) tx-sender (as-contract tx-sender)))
        
        ;; Perform compatibility analysis (simplified for demonstration)
        (let (
            (compatibility-score (calculate-compatibility-score patient))
        )
            ;; Only proceed if minimum compatibility is met
            (asserts! (>= compatibility-score (var-get min-compatibility-score)) ERR-INSUFFICIENT-COMPATIBILITY)
            
            ;; Create match record
            (map-set therapy-matches
                { match-id: match-id }
                {
                    patient: patient,
                    therapy-id: u1, ;; Simplified - would be determined by algorithm
                    compatibility-score: compatibility-score,
                    recommendation-level: (if (>= compatibility-score u90) u3 (if (>= compatibility-score u75) u2 u1)),
                    created-at: block-height,
                    status: u0,
                    outcomes: none,
                    side-effects-reported: none
                }
            )
            
            ;; Update counter
            (var-set match-counter match-id)
            
            (ok match-id)
        )
    )
)

(define-public (accept-therapy-recommendation (match-id uint))
    (let (
        (match-info (unwrap! (map-get? therapy-matches { match-id: match-id }) ERR-NOT-FOUND))
        (patient (get patient match-info))
    )
        ;; Verify patient authorization
        (asserts! (is-eq tx-sender patient) ERR-UNAUTHORIZED)
        
        ;; Update match status
        (map-set therapy-matches
            { match-id: match-id }
            (merge match-info { status: u1 })
        )
        
        ;; Update patient profile with therapy history
        (update-therapy-history patient (get therapy-id match-info))
        
        (ok true)
    )
)

(define-public (report-treatment-outcome 
    (match-id uint)
    (effectiveness-score uint)
    (side-effects (string-ascii 200))
    (quality-improvement uint)
    (would-recommend bool)
)
    (let (
        (match-info (unwrap! (map-get? therapy-matches { match-id: match-id }) ERR-NOT-FOUND))
        (patient (get patient match-info))
        (therapy-id (get therapy-id match-info))
    )
        ;; Verify patient authorization
        (asserts! (is-eq tx-sender patient) ERR-UNAUTHORIZED)
        
        ;; Record outcome
        (map-set patient-outcomes
            { patient: patient, therapy-id: therapy-id }
            {
                treatment-start: block-height,
                treatment-duration: u30, ;; Simplified duration
                effectiveness-score: effectiveness-score,
                side-effects: side-effects,
                quality-of-life-improvement: quality-improvement,
                would-recommend: would-recommend,
                follow-up-required: (< effectiveness-score u50)
            }
        )
        
        ;; Update match status
        (map-set therapy-matches
            { match-id: match-id }
            (merge match-info { 
                status: u3,
                outcomes: (some "Treatment completed"),
                side-effects-reported: (some side-effects)
            })
        )
        
        (ok true)
    )
)

(define-public (authorize-researcher (researcher principal))
    (let (
        (patient tx-sender)
        (current-profile (unwrap! (map-get? genetic-profiles { patient-id: patient }) ERR-NOT-FOUND))
        (current-researchers (get authorized-researchers current-profile))
    )
        ;; Add researcher to authorized list if not already present
        (if (is-some (index-of current-researchers researcher))
            (ok false) ;; Already authorized
            (begin
                (map-set genetic-profiles
                    { patient-id: patient }
                    (merge current-profile { 
                        authorized-researchers: (unwrap! (as-max-len? (append current-researchers researcher) u10) ERR-INVALID-PROFILE)
                    })
                )
                (ok true)
            )
        )
    )
)

(define-public (verify-genetic-profile (patient principal))
    (let (
        (current-profile (unwrap! (map-get? genetic-profiles { patient-id: patient }) ERR-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        
        (map-set genetic-profiles
            { patient-id: patient }
            (merge current-profile { is-verified: true })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-genetic-profile (patient principal))
    (map-get? genetic-profiles { patient-id: patient })
)

(define-read-only (get-therapy-info (therapy-id uint))
    (map-get? genetic-therapies { therapy-id: therapy-id })
)

(define-read-only (get-match-info (match-id uint))
    (map-get? therapy-matches { match-id: match-id })
)

(define-read-only (get-patient-outcome (patient principal) (therapy-id uint))
    (map-get? patient-outcomes { patient: patient, therapy-id: therapy-id })
)

(define-read-only (calculate-compatibility-score (patient principal))
    ;; Simplified compatibility calculation - in reality would use complex genomic analysis
    (let (
        (profile (map-get? genetic-profiles { patient-id: patient }))
    )
        (match profile
            some-profile u85 ;; Default compatibility score
            u0 ;; No profile found
        )
    )
)

(define-read-only (get-recommendation-level (compatibility-score uint))
    (if (>= compatibility-score u90)
        u3 ;; High recommendation
        (if (>= compatibility-score u75)
            u2 ;; Medium recommendation
            u1 ;; Low recommendation
        )
    )
)

(define-read-only (is-authorized-researcher (patient principal) (researcher principal))
    (let (
        (profile (unwrap! (map-get? genetic-profiles { patient-id: patient }) (ok false)))
        (authorized-list (get authorized-researchers profile))
    )
        (ok (is-some (index-of authorized-list researcher)))
    )
)

(define-read-only (get-therapy-statistics (therapy-id uint))
    (let (
        (therapy-info (unwrap! (map-get? genetic-therapies { therapy-id: therapy-id }) (ok none)))
    )
        (ok (some {
            patient-count: (get patient-count therapy-info),
            success-rate: (get success-rate therapy-info),
            effectiveness-rating: (get effectiveness-rating therapy-info)
        }))
    )
)

;; Private functions
(define-private (update-therapy-history (patient principal) (therapy-id uint))
    (let (
        (current-profile (unwrap! (map-get? genetic-profiles { patient-id: patient }) false))
        (current-history (get therapy-history current-profile))
    )
        (map-set genetic-profiles
            { patient-id: patient }
            (merge current-profile { 
                therapy-history: (unwrap! (as-max-len? (append current-history therapy-id) u20) false),
                last-updated: block-height
            })
        )
        true
    )
)

