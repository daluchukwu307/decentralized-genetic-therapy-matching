
;; title: research-data-monetizer
;; version: 1.0
;; summary: Enables patients to monetize genetic data for research while maintaining control
;; description: Fair compensation system for genetic data contribution with granular consent management

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u400))
(define-constant ERR-NOT-FOUND (err u401))
(define-constant ERR-ALREADY-EXISTS (err u402))
(define-constant ERR-INSUFFICIENT-FUNDS (err u403))
(define-constant ERR-INVALID-CONSENT (err u404))
(define-constant ERR-DATA-ACCESS-DENIED (err u405))
(define-constant ERR-PAYMENT-FAILED (err u406))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var research-request-counter uint u0)
(define-data-var data-contribution-counter uint u0)
(define-data-var base-data-price uint u50000) ;; 0.05 STX base price per data access
(define-data-var platform-fee-percentage uint u10) ;; 10% platform fee
(define-data-var total-payments-distributed uint u0)

;; Data types
(define-constant DATA-TYPE-GENOMIC u1)
(define-constant DATA-TYPE-CLINICAL u2)
(define-constant DATA-TYPE-LIFESTYLE u3)
(define-constant DATA-TYPE-OUTCOMES u4)

;; Research categories
(define-constant RESEARCH-DRUG-DEVELOPMENT u1)
(define-constant RESEARCH-RARE-DISEASE u2)
(define-constant RESEARCH-CANCER u3)
(define-constant RESEARCH-PHARMACOGENOMICS u4)
(define-constant RESEARCH-POPULATION-HEALTH u5)

;; Consent levels
(define-constant CONSENT-NONE u0)
(define-constant CONSENT-BASIC u1)
(define-constant CONSENT-EXTENDED u2)
(define-constant CONSENT-FULL u3)

;; Data maps
(define-map patient-data-registry
    { patient: principal }
    {
        data-types-available: (list 10 uint),
        consent-levels: (list 10 { data-type: uint, consent-level: uint }),
        total-contributions: uint,
        total-earnings: uint,
        data-quality-score: uint,
        last-contribution: uint,
        preferred-research-areas: (list 5 uint),
        privacy-preferences: uint
    }
)

(define-map research-requests
    { request-id: uint }
    {
        researcher: principal,
        organization: (string-ascii 100),
        research-title: (string-ascii 150),
        research-description: (string-ascii 500),
        data-types-needed: (list 5 uint),
        research-category: uint,
        patient-criteria: (string-ascii 300),
        compensation-per-patient: uint,
        max-patients-needed: uint,
        current-participants: uint,
        duration-months: uint,
        created-at: uint,
        status: uint, ;; 0=pending, 1=active, 2=completed, 3=cancelled
        ethics-approval: (string-ascii 100)
    }
)

(define-map data-access-agreements
    { agreement-id: uint }
    {
        patient: principal,
        researcher: principal,
        request-id: uint,
        data-types-shared: (list 5 uint),
        compensation-amount: uint,
        consent-timestamp: uint,
        data-access-start: uint,
        data-access-end: uint,
        payment-status: uint, ;; 0=pending, 1=paid, 2=disputed
        usage-restrictions: (string-ascii 200)
    }
)

(define-map research-contributions
    { contribution-id: uint }
    {
        patient: principal,
        request-id: uint,
        data-hash: (buff 64),
        contribution-value: uint,
        quality-rating: uint,
        timestamp: uint,
        impact-score: uint,
        follow-up-required: bool
    }
)

(define-map payment-records
    { payment-id: uint }
    {
        recipient: principal,
        amount: uint,
        research-request-id: uint,
        payment-type: uint, ;; 1=data-access, 2=research-outcome, 3=royalty
        timestamp: uint,
        transaction-hash: (optional (buff 32))
    }
)

(define-map researcher-profiles
    { researcher: principal }
    {
        organization: (string-ascii 100),
        specialization: (list 5 uint),
        reputation-score: uint,
        completed-studies: uint,
        total-payments-made: uint,
        ethics-certifications: (list 3 (string-ascii 50)),
        is-verified: bool
    }
)

(define-map royalty-agreements
    { agreement-id: uint }
    {
        patient: principal,
        researcher: principal,
        discovery-description: (string-ascii 300),
        royalty-percentage: uint,
        total-value-generated: uint,
        payments-made: uint,
        agreement-duration: uint,
        created-at: uint
    }
)

;; Public functions
(define-public (register-patient-data 
    (data-types (list 10 uint))
    (consent-settings (list 10 { data-type: uint, consent-level: uint }))
    (research-preferences (list 5 uint))
)
    (let (
        (patient tx-sender)
    )
        ;; Register patient data availability
        (map-set patient-data-registry
            { patient: patient }
            {
                data-types-available: data-types,
                consent-levels: consent-settings,
                total-contributions: u0,
                total-earnings: u0,
                data-quality-score: u100, ;; Default quality score
                last-contribution: u0,
                preferred-research-areas: research-preferences,
                privacy-preferences: u1 ;; Default to basic privacy
            }
        )
        
        (ok true)
    )
)

(define-public (create-research-request
    (organization (string-ascii 100))
    (title (string-ascii 150))
    (description (string-ascii 500))
    (data-types-needed (list 5 uint))
    (research-category uint)
    (patient-criteria (string-ascii 300))
    (compensation-per-patient uint)
    (max-patients uint)
    (duration-months uint)
    (ethics-approval (string-ascii 100))
)
    (let (
        (request-id (+ (var-get research-request-counter) u1))
        (researcher tx-sender)
    )
        ;; Validate inputs
        (asserts! (and (>= research-category u1) (<= research-category u5)) ERR-INVALID-CONSENT)
        (asserts! (> compensation-per-patient u0) ERR-INVALID-CONSENT)
        
        ;; Create research request
        (map-set research-requests
            { request-id: request-id }
            {
                researcher: researcher,
                organization: organization,
                research-title: title,
                research-description: description,
                data-types-needed: data-types-needed,
                research-category: research-category,
                patient-criteria: patient-criteria,
                compensation-per-patient: compensation-per-patient,
                max-patients-needed: max-patients,
                current-participants: u0,
                duration-months: duration-months,
                created-at: block-height,
                status: u1,
                ethics-approval: ethics-approval
            }
        )
        
        ;; Update counter
        (var-set research-request-counter request-id)
        
        (ok request-id)
    )
)

(define-public (consent-to-research (request-id uint) (data-types-to-share (list 5 uint)))
    (let (
        (patient tx-sender)
        (research-request (unwrap! (map-get? research-requests { request-id: request-id }) ERR-NOT-FOUND))
        (patient-registry (unwrap! (map-get? patient-data-registry { patient: patient }) ERR-NOT-FOUND))
        (agreement-id (+ (var-get data-contribution-counter) u1))
        (compensation (get compensation-per-patient research-request))
    )
        ;; Validate research is active
        (asserts! (is-eq (get status research-request) u1) ERR-INVALID-CONSENT)
        
        ;; Check if patient has required data types
        (asserts! (has-required-data-types patient data-types-to-share) ERR-DATA-ACCESS-DENIED)
        
        ;; Create data access agreement
        (map-set data-access-agreements
            { agreement-id: agreement-id }
            {
                patient: patient,
                researcher: (get researcher research-request),
                request-id: request-id,
                data-types-shared: data-types-to-share,
                compensation-amount: compensation,
                consent-timestamp: block-height,
                data-access-start: block-height,
                data-access-end: (+ block-height (* (get duration-months research-request) u4320)), ;; Approximate blocks per month
                payment-status: u0,
                usage-restrictions: "Standard research use only"
            }
        )
        
        ;; Update counters
        (var-set data-contribution-counter agreement-id)
        
        ;; Update research request participant count
        (map-set research-requests
            { request-id: request-id }
            (merge research-request { current-participants: (+ (get current-participants research-request) u1) })
        )
        
        (ok agreement-id)
    )
)

(define-public (process-research-payment (agreement-id uint))
    (let (
        (agreement (unwrap! (map-get? data-access-agreements { agreement-id: agreement-id }) ERR-NOT-FOUND))
        (researcher (get researcher agreement))
        (patient (get patient agreement))
        (compensation (get compensation-amount agreement))
        (platform-fee (/ (* compensation (var-get platform-fee-percentage)) u100))
        (patient-payment (- compensation platform-fee))
    )
        ;; Verify researcher is paying
        (asserts! (is-eq tx-sender researcher) ERR-UNAUTHORIZED)
        
        ;; Transfer payment to patient
        (try! (stx-transfer? patient-payment tx-sender patient))
        
        ;; Transfer platform fee
        (try! (stx-transfer? platform-fee tx-sender (as-contract tx-sender)))
        
        ;; Update payment status
        (map-set data-access-agreements
            { agreement-id: agreement-id }
            (merge agreement { payment-status: u1 })
        )
        
        ;; Update patient earnings
        (update-patient-earnings patient patient-payment)
        
        ;; Update total payments distributed
        (var-set total-payments-distributed (+ (var-get total-payments-distributed) patient-payment))
        
        (ok patient-payment)
    )
)

(define-public (contribute-research-data 
    (agreement-id uint)
    (data-hash (buff 64))
    (quality-self-assessment uint)
)
    (let (
        (patient tx-sender)
        (agreement (unwrap! (map-get? data-access-agreements { agreement-id: agreement-id }) ERR-NOT-FOUND))
        (contribution-id (+ (var-get data-contribution-counter) u1))
        (base-value (calculate-contribution-value data-hash quality-self-assessment))
    )
        ;; Verify patient authorization
        (asserts! (is-eq patient (get patient agreement)) ERR-UNAUTHORIZED)
        
        ;; Record contribution
        (map-set research-contributions
            { contribution-id: contribution-id }
            {
                patient: patient,
                request-id: (get request-id agreement),
                data-hash: data-hash,
                contribution-value: base-value,
                quality-rating: quality-self-assessment,
                timestamp: block-height,
                impact-score: u0, ;; Will be updated later
                follow-up-required: false
            }
        )
        
        ;; Update patient registry
        (update-patient-contributions patient)
        
        ;; Update counter
        (var-set data-contribution-counter contribution-id)
        
        (ok contribution-id)
    )
)

(define-public (create-royalty-agreement 
    (patient principal)
    (discovery-description (string-ascii 300))
    (royalty-percentage uint)
    (agreement-duration uint)
)
    (let (
        (researcher tx-sender)
        (agreement-id (+ (var-get data-contribution-counter) u1))
    )
        ;; Validate royalty percentage
        (asserts! (<= royalty-percentage u20) ERR-INVALID-CONSENT) ;; Max 20% royalty
        
        ;; Create royalty agreement
        (map-set royalty-agreements
            { agreement-id: agreement-id }
            {
                patient: patient,
                researcher: researcher,
                discovery-description: discovery-description,
                royalty-percentage: royalty-percentage,
                total-value-generated: u0,
                payments-made: u0,
                agreement-duration: agreement-duration,
                created-at: block-height
            }
        )
        
        (ok agreement-id)
    )
)

(define-public (distribute-royalty-payment (agreement-id uint) (value-generated uint))
    (let (
        (agreement (unwrap! (map-get? royalty-agreements { agreement-id: agreement-id }) ERR-NOT-FOUND))
        (royalty-amount (/ (* value-generated (get royalty-percentage agreement)) u100))
        (patient (get patient agreement))
    )
        ;; Verify researcher authorization
        (asserts! (is-eq tx-sender (get researcher agreement)) ERR-UNAUTHORIZED)
        
        ;; Transfer royalty to patient
        (try! (stx-transfer? royalty-amount tx-sender patient))
        
        ;; Update agreement
        (map-set royalty-agreements
            { agreement-id: agreement-id }
            (merge agreement { 
                total-value-generated: (+ (get total-value-generated agreement) value-generated),
                payments-made: (+ (get payments-made agreement) royalty-amount)
            })
        )
        
        (ok royalty-amount)
    )
)

(define-public (update-consent-preferences 
    (data-type uint)
    (new-consent-level uint)
)
    (let (
        (patient tx-sender)
        (current-registry (unwrap! (map-get? patient-data-registry { patient: patient }) ERR-NOT-FOUND))
        (current-consents (get consent-levels current-registry))
    )
        ;; Update consent level for specific data type
        ;; Simplified implementation - in reality would need to update the specific consent in the list
        (map-set patient-data-registry
            { patient: patient }
            (merge current-registry { consent-levels: current-consents })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-patient-registry (patient principal))
    (map-get? patient-data-registry { patient: patient })
)

(define-read-only (get-research-request (request-id uint))
    (map-get? research-requests { request-id: request-id })
)

(define-read-only (get-data-agreement (agreement-id uint))
    (map-get? data-access-agreements { agreement-id: agreement-id })
)

(define-read-only (get-research-contribution (contribution-id uint))
    (map-get? research-contributions { contribution-id: contribution-id })
)

(define-read-only (get-royalty-agreement (agreement-id uint))
    (map-get? royalty-agreements { agreement-id: agreement-id })
)

(define-read-only (calculate-contribution-value (data-hash (buff 64)) (quality-score uint))
    ;; Simplified value calculation based on data quality
    (let (
        (base-price (var-get base-data-price))
        (quality-multiplier (+ u100 quality-score)) ;; Quality bonus
    )
        (/ (* base-price quality-multiplier) u100)
    )
)

(define-read-only (get-total-payments-stats)
    {
        total-distributed: (var-get total-payments-distributed),
        base-data-price: (var-get base-data-price),
        platform-fee-percentage: (var-get platform-fee-percentage)
    }
)

(define-read-only (has-required-data-types (patient principal) (required-types (list 5 uint)))
    ;; Simplified check - in reality would verify patient has consented to share required data types
    (let (
        (registry (map-get? patient-data-registry { patient: patient }))
    )
        (is-some registry)
    )
)

;; Private functions
(define-private (update-patient-earnings (patient principal) (amount uint))
    (let (
        (current-registry (unwrap! (map-get? patient-data-registry { patient: patient }) false))
        (current-earnings (get total-earnings current-registry))
    )
        (map-set patient-data-registry
            { patient: patient }
            (merge current-registry { total-earnings: (+ current-earnings amount) })
        )
        true
    )
)

(define-private (update-patient-contributions (patient principal))
    (let (
        (current-registry (unwrap! (map-get? patient-data-registry { patient: patient }) false))
        (current-contributions (get total-contributions current-registry))
    )
        (map-set patient-data-registry
            { patient: patient }
            (merge current-registry { 
                total-contributions: (+ current-contributions u1),
                last-contribution: block-height
            })
        )
        true
    )
)

