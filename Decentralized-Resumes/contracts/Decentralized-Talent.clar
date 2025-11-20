;; PROFESSIONAL RESUME REGISTRY SMART CONTRACT
;; A decentralized platform for creating, managing, and verifying professional 
;; resumes with peer endorsements and immutable credential tracking on Stacks

;; CONSTANTS & ERROR CODES

(define-constant CONTRACT-DEPLOYER-ADDRESS tx-sender)
(define-constant MAXIMUM-SKILLS-ALLOWED u20)
(define-constant MAXIMUM-STRING-LENGTH u100)
(define-constant MAXIMUM-DESCRIPTION-LENGTH u1000)
(define-constant MAXIMUM-SUMMARY-LENGTH u500)
(define-constant MAXIMUM-ENDORSEMENT-LENGTH u500)
(define-constant MAXIMUM-PHONE-LENGTH u20)
(define-constant STANDARD-DATE-LENGTH u10)
(define-constant MAXIMUM-GPA-LENGTH u10)
(define-constant MAXIMUM-SKILL-LENGTH u50)

;; Error codes following ERR-KEBAB-CASE convention
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESUME-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT-DATA (err u102))
(define-constant ERR-RESUME-ALREADY-EXISTS (err u103))
(define-constant ERR-ENDORSER-NOT-REGISTERED (err u104))
(define-constant ERR-SELF-ENDORSEMENT-FORBIDDEN (err u105))
(define-constant ERR-ENDORSEMENT-ALREADY-EXISTS (err u106))
(define-constant ERR-EXPERIENCE-NOT-FOUND (err u107))
(define-constant ERR-EDUCATION-NOT-FOUND (err u108))
(define-constant ERR-CERTIFICATION-NOT-FOUND (err u109))

;; DATA STRUCTURES - STORAGE MAPS


;; Core professional profile information for registered users
(define-map professional-profiles
    { profile-owner-address: principal }
    {
        personal-contact-details: {
            user-full-name: (string-ascii 100),
            user-email-address: (string-ascii 100),
            user-phone-number: (string-ascii 20),
            user-current-location: (string-ascii 100)
        },
        user-professional-summary: (string-utf8 500),
        user-technical-skills-list: (list 20 (string-ascii 50)),
        profile-creation-timestamp: uint,
        profile-last-update-timestamp: uint,
        profile-is-publicly-visible: bool,
        profile-total-endorsements-count: uint,
        profile-verification-status: bool
    }
)

;; Professional work experience history records
(define-map career-work-experiences
    { experience-owner-address: principal, experience-unique-id: uint }
    {
        experience-company-name: (string-ascii 100),
        experience-job-title: (string-ascii 100),
        experience-employment-start-date: (string-ascii 10),
        experience-employment-end-date: (optional (string-ascii 10)),
        experience-role-description: (string-utf8 1000),
        experience-is-current-position: bool,
        experience-industry-sector: (string-ascii 50)
    }
)

;; Educational background and academic achievements
(define-map educational-academic-records
    { education-owner-address: principal, education-record-unique-id: uint }
    {
        education-institution-name: (string-ascii 100),
        education-degree-type: (string-ascii 100),
        education-field-of-study: (string-ascii 100),
        education-graduation-year: uint,
        education-grade-point-average: (optional (string-ascii 10)),
        education-honors-and-awards: (optional (string-ascii 100))
    }
)

;; Professional certifications and credentials
(define-map professional-certifications-credentials
    { certification-owner-address: principal, certification-unique-id: uint }
    {
        certification-credential-title: (string-ascii 100),
        certification-issuing-organization: (string-ascii 100),
        certification-issue-date: (string-ascii 10),
        certification-expiration-date: (optional (string-ascii 10)),
        certification-credential-identifier: (optional (string-ascii 100)),
        certification-verification-url-link: (optional (string-ascii 200))
    }
)

;; Peer-to-peer professional endorsements
(define-map professional-peer-endorsements
    { endorsement-recipient-address: principal, endorsement-provider-address: principal }
    {
        endorsement-testimonial-message: (string-utf8 500),
        endorsement-provider-full-name: (string-ascii 100),
        endorsement-provider-job-title: (string-ascii 100),
        endorsement-creation-timestamp: uint,
        endorsement-skill-category: (string-ascii 50)
    }
)

;; DATA VARIABLES - GLOBAL STATE TRACKERS


(define-data-var global-next-work-experience-id uint u1)
(define-data-var global-next-education-record-id uint u1)
(define-data-var global-next-certification-id uint u1)
(define-data-var global-total-registered-profiles uint u0)
(define-data-var global-contract-version-number (string-ascii 10) "v1.0.0")

;; PRIVATE UTILITY FUNCTIONS - VALIDATION & HELPERS


;; Verify that the transaction sender is the profile owner
(define-private (verify-profile-ownership (profile-owner-address principal))
    (is-eq tx-sender profile-owner-address)
)

;; Check if a professional profile exists for given address
(define-private (verify-profile-existence (profile-owner-address principal))
    (is-some (map-get? professional-profiles { profile-owner-address: profile-owner-address }))
)

;; Get current blockchain height as timestamp
(define-private (get-current-blockchain-timestamp)
    stacks-block-height
)

;; Validate that ASCII string is not empty
(define-private (validate-ascii-string-not-empty (input-string-value (string-ascii 100)))
    (> (len input-string-value) u0)
)

;; Validate that UTF8 string is not empty
(define-private (validate-utf8-string-not-empty (input-string-value (string-utf8 1000)))
    (> (len input-string-value) u0)
)

;; Validate year is within reasonable range
(define-private (validate-year-range (year-value uint))
    (and (>= year-value u1900) (<= year-value u2100))
)

;; Validate date string format (YYYY-MM-DD)
(define-private (validate-date-string-format (date-string-value (string-ascii 10)))
    (and (>= (len date-string-value) u8) (<= (len date-string-value) u10))
)

;; Validate optional string values
(define-private (validate-optional-string-value (optional-string-value (optional (string-ascii 200))))
    (match optional-string-value
        some-string-value (> (len some-string-value) u0)
        true)
)

;; Validate skills list doesn't exceed maximum count
(define-private (validate-skills-list-length (skills-list-value (list 20 (string-ascii 50))))
    (<= (len skills-list-value) MAXIMUM-SKILLS-ALLOWED)
)

;; Verify if profile is accessible (public or owned by caller)
(define-private (verify-profile-access-permission (profile-owner-address principal))
    (match (map-get? professional-profiles { profile-owner-address: profile-owner-address })
        retrieved-profile-data (or (get profile-is-publicly-visible retrieved-profile-data) 
                                   (is-eq tx-sender profile-owner-address))
        false
    )
)

;; Increment the global profile counter
(define-private (increment-registered-profiles-counter)
    (var-set global-total-registered-profiles 
             (+ (var-get global-total-registered-profiles) u1))
)

;; PUBLIC FUNCTIONS - PROFILE MANAGEMENT


;; Create a new professional resume profile
(define-public (create-new-professional-resume-profile
    (user-full-name (string-ascii 100))
    (user-email-address (string-ascii 100))
    (user-phone-number (string-ascii 20))
    (user-current-location (string-ascii 100))
    (user-professional-summary (string-utf8 500))
    (user-technical-skills-list (list 20 (string-ascii 50)))
    (profile-is-publicly-visible bool))
    
    (begin
        ;; Comprehensive input validation
        (asserts! (not (verify-profile-existence tx-sender)) 
                  ERR-RESUME-ALREADY-EXISTS)
        (asserts! (validate-ascii-string-not-empty user-full-name) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty user-email-address) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-utf8-string-not-empty user-professional-summary) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-skills-list-length user-technical-skills-list) 
                  ERR-INVALID-INPUT-DATA)
        
        ;; Store the new professional profile
        (map-set professional-profiles 
            { profile-owner-address: tx-sender }
            {
                personal-contact-details: {
                    user-full-name: user-full-name,
                    user-email-address: user-email-address,
                    user-phone-number: user-phone-number,
                    user-current-location: user-current-location
                },
                user-professional-summary: user-professional-summary,
                user-technical-skills-list: user-technical-skills-list,
                profile-creation-timestamp: (get-current-blockchain-timestamp),
                profile-last-update-timestamp: (get-current-blockchain-timestamp),
                profile-is-publicly-visible: profile-is-publicly-visible,
                profile-total-endorsements-count: u0,
                profile-verification-status: false
            }
        )
        
        (increment-registered-profiles-counter)
        (ok true)
    )
)

;; Update existing professional profile information
(define-public (update-existing-professional-profile
    (user-full-name (string-ascii 100))
    (user-email-address (string-ascii 100))
    (user-phone-number (string-ascii 20))
    (user-current-location (string-ascii 100))
    (user-professional-summary (string-utf8 500))
    (user-technical-skills-list (list 20 (string-ascii 50)))
    (profile-is-publicly-visible bool))
    
    (let ((existing-profile-data (unwrap! (map-get? professional-profiles 
                                                     { profile-owner-address: tx-sender }) 
                                          ERR-RESUME-NOT-FOUND)))
        ;; Validate all input parameters
        (asserts! (validate-ascii-string-not-empty user-full-name) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty user-email-address) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-utf8-string-not-empty user-professional-summary) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-skills-list-length user-technical-skills-list) 
                  ERR-INVALID-INPUT-DATA)
        
        ;; Update profile with new information
        (map-set professional-profiles 
            { profile-owner-address: tx-sender }
            (merge existing-profile-data {
                personal-contact-details: {
                    user-full-name: user-full-name,
                    user-email-address: user-email-address,
                    user-phone-number: user-phone-number,
                    user-current-location: user-current-location
                },
                user-professional-summary: user-professional-summary,
                user-technical-skills-list: user-technical-skills-list,
                profile-last-update-timestamp: (get-current-blockchain-timestamp),
                profile-is-publicly-visible: profile-is-publicly-visible
            })
        )
        (ok true)
    )
)

;; Toggle profile visibility between public and private
(define-public (toggle-profile-visibility-setting (profile-is-publicly-visible bool))
    (let ((existing-profile-data (unwrap! (map-get? professional-profiles 
                                                     { profile-owner-address: tx-sender }) 
                                          ERR-RESUME-NOT-FOUND)))
        (map-set professional-profiles 
            { profile-owner-address: tx-sender }
            (merge existing-profile-data {
                profile-is-publicly-visible: profile-is-publicly-visible,
                profile-last-update-timestamp: (get-current-blockchain-timestamp)
            })
        )
        (ok true)
    )
)

;; PUBLIC FUNCTIONS - WORK EXPERIENCE MANAGEMENT


;; Add new professional work experience entry
(define-public (add-new-work-experience-entry
    (experience-company-name (string-ascii 100))
    (experience-job-title (string-ascii 100))
    (experience-employment-start-date (string-ascii 10))
    (experience-employment-end-date (optional (string-ascii 10)))
    (experience-role-description (string-utf8 1000))
    (experience-is-current-position bool)
    (experience-industry-sector (string-ascii 50)))
    
    (let ((new-work-entry-id (var-get global-next-work-experience-id)))
        ;; Comprehensive validation of all inputs
        (asserts! (verify-profile-existence tx-sender) 
                  ERR-RESUME-NOT-FOUND)
        (asserts! (validate-ascii-string-not-empty experience-company-name) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty experience-job-title) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-date-string-format experience-employment-start-date) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-utf8-string-not-empty experience-role-description) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty experience-industry-sector) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (match experience-employment-end-date
            some-end-date (validate-date-string-format some-end-date)
            true) 
            ERR-INVALID-INPUT-DATA)
        
        ;; Store work experience record
        (map-set career-work-experiences
            { experience-owner-address: tx-sender, experience-unique-id: new-work-entry-id }
            {
                experience-company-name: experience-company-name,
                experience-job-title: experience-job-title,
                experience-employment-start-date: experience-employment-start-date,
                experience-employment-end-date: experience-employment-end-date,
                experience-role-description: experience-role-description,
                experience-is-current-position: experience-is-current-position,
                experience-industry-sector: experience-industry-sector
            }
        )
        
        (var-set global-next-work-experience-id (+ new-work-entry-id u1))
        (ok new-work-entry-id)
    )
)

;; PUBLIC FUNCTIONS - EDUCATION RECORDS MANAGEMENT


;; Add new educational qualification record
(define-public (add-new-educational-qualification
    (education-institution-name (string-ascii 100))
    (education-degree-type (string-ascii 100))
    (education-field-of-study (string-ascii 100))
    (education-graduation-year uint)
    (education-grade-point-average (optional (string-ascii 10)))
    (education-honors-and-awards (optional (string-ascii 100))))
    
    (let ((new-education-record-id (var-get global-next-education-record-id)))
        ;; Validate all education-related inputs
        (asserts! (verify-profile-existence tx-sender) 
                  ERR-RESUME-NOT-FOUND)
        (asserts! (validate-ascii-string-not-empty education-institution-name) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty education-degree-type) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty education-field-of-study) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-year-range education-graduation-year) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (match education-grade-point-average
            some-gpa-value (and (> (len some-gpa-value) u0) 
                               (<= (len some-gpa-value) u10))
            true) 
            ERR-INVALID-INPUT-DATA)
        (asserts! (match education-honors-and-awards
            some-honors-value (> (len some-honors-value) u0)
            true) 
            ERR-INVALID-INPUT-DATA)
        
        ;; Store educational academic record
        (map-set educational-academic-records
            { education-owner-address: tx-sender, education-record-unique-id: new-education-record-id }
            {
                education-institution-name: education-institution-name,
                education-degree-type: education-degree-type,
                education-field-of-study: education-field-of-study,
                education-graduation-year: education-graduation-year,
                education-grade-point-average: education-grade-point-average,
                education-honors-and-awards: education-honors-and-awards
            }
        )
        
        (var-set global-next-education-record-id (+ new-education-record-id u1))
        (ok new-education-record-id)
    )
)

;; PUBLIC FUNCTIONS - CERTIFICATION MANAGEMENT


;; Add new professional certification credential
(define-public (add-new-professional-certification
    (certification-credential-title (string-ascii 100))
    (certification-issuing-organization (string-ascii 100))
    (certification-issue-date (string-ascii 10))
    (certification-expiration-date (optional (string-ascii 10)))
    (certification-credential-identifier (optional (string-ascii 100)))
    (certification-verification-url-link (optional (string-ascii 200))))
    
    (let ((new-certification-id (var-get global-next-certification-id)))
        ;; Validate certification information
        (asserts! (verify-profile-existence tx-sender) 
                  ERR-RESUME-NOT-FOUND)
        (asserts! (validate-ascii-string-not-empty certification-credential-title) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty certification-issuing-organization) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-date-string-format certification-issue-date) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (match certification-expiration-date
            some-expiry-date (validate-date-string-format some-expiry-date)
            true) 
            ERR-INVALID-INPUT-DATA)
        (asserts! (match certification-credential-identifier
            some-credential-id (> (len some-credential-id) u0)
            true) 
            ERR-INVALID-INPUT-DATA)
        (asserts! (match certification-verification-url-link
            some-url-value (> (len some-url-value) u0)
            true) 
            ERR-INVALID-INPUT-DATA)
        
        ;; Store professional certification
        (map-set professional-certifications-credentials
            { certification-owner-address: tx-sender, certification-unique-id: new-certification-id }
            {
                certification-credential-title: certification-credential-title,
                certification-issuing-organization: certification-issuing-organization,
                certification-issue-date: certification-issue-date,
                certification-expiration-date: certification-expiration-date,
                certification-credential-identifier: certification-credential-identifier,
                certification-verification-url-link: certification-verification-url-link
            }
        )
        
        (var-set global-next-certification-id (+ new-certification-id u1))
        (ok new-certification-id)
    )
)

;; PUBLIC FUNCTIONS - ENDORSEMENT SYSTEM


;; Submit a professional endorsement for another user
(define-public (submit-new-professional-endorsement
    (endorsement-recipient-address principal)
    (endorsement-testimonial-message (string-utf8 500))
    (endorsement-provider-full-name (string-ascii 100))
    (endorsement-provider-job-title (string-ascii 100))
    (endorsement-skill-category (string-ascii 50)))
    
    (let ((recipient-profile-data (unwrap! (map-get? professional-profiles 
                                                      { profile-owner-address: endorsement-recipient-address }) 
                                           ERR-RESUME-NOT-FOUND)))
        ;; Comprehensive endorsement validation
        (asserts! (not (is-eq tx-sender endorsement-recipient-address)) 
                  ERR-SELF-ENDORSEMENT-FORBIDDEN)
        (asserts! (verify-profile-existence tx-sender) 
                  ERR-ENDORSER-NOT-REGISTERED)
        (asserts! (is-none (map-get? professional-peer-endorsements 
                                     { endorsement-recipient-address: endorsement-recipient-address, 
                                       endorsement-provider-address: tx-sender })) 
                  ERR-ENDORSEMENT-ALREADY-EXISTS)
        (asserts! (> (len endorsement-testimonial-message) u0) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty endorsement-provider-full-name) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty endorsement-provider-job-title) 
                  ERR-INVALID-INPUT-DATA)
        (asserts! (validate-ascii-string-not-empty endorsement-skill-category) 
                  ERR-INVALID-INPUT-DATA)
        
        ;; Create endorsement record
        (map-set professional-peer-endorsements
            { endorsement-recipient-address: endorsement-recipient-address, 
              endorsement-provider-address: tx-sender }
            {
                endorsement-testimonial-message: endorsement-testimonial-message,
                endorsement-provider-full-name: endorsement-provider-full-name,
                endorsement-provider-job-title: endorsement-provider-job-title,
                endorsement-creation-timestamp: (get-current-blockchain-timestamp),
                endorsement-skill-category: endorsement-skill-category
            }
        )
        
        ;; Increment endorsement counter on recipient's profile
        (map-set professional-profiles 
            { profile-owner-address: endorsement-recipient-address }
            (merge recipient-profile-data {
                profile-total-endorsements-count: (+ (get profile-total-endorsements-count 
                                                          recipient-profile-data) u1)
            })
        )
        
        (ok true)
    )
)

;; READ-ONLY FUNCTIONS - DATA RETRIEVAL


;; Retrieve complete professional profile for a user
(define-read-only (retrieve-complete-professional-profile (profile-owner-address principal))
    (let ((profile-data-retrieved (map-get? professional-profiles 
                                            { profile-owner-address: profile-owner-address })))
        (if (is-some profile-data-retrieved)
            (let ((unwrapped-profile-data (unwrap-panic profile-data-retrieved)))
                (if (verify-profile-access-permission profile-owner-address)
                    (ok unwrapped-profile-data)
                    ERR-UNAUTHORIZED-ACCESS))
            ERR-RESUME-NOT-FOUND)
    )
)

;; Retrieve specific work experience entry
(define-read-only (retrieve-work-experience-entry 
                   (profile-owner-address principal) 
                   (experience-unique-id uint))
    (if (verify-profile-access-permission profile-owner-address)
        (ok (map-get? career-work-experiences 
                      { experience-owner-address: profile-owner-address, 
                        experience-unique-id: experience-unique-id }))
        ERR-UNAUTHORIZED-ACCESS)
)

;; Retrieve specific educational record
(define-read-only (retrieve-educational-record 
                   (profile-owner-address principal) 
                   (education-record-unique-id uint))
    (if (verify-profile-access-permission profile-owner-address)
        (ok (map-get? educational-academic-records 
                      { education-owner-address: profile-owner-address, 
                        education-record-unique-id: education-record-unique-id }))
        ERR-UNAUTHORIZED-ACCESS)
)

;; Retrieve specific professional certification
(define-read-only (retrieve-professional-certification 
                   (profile-owner-address principal) 
                   (certification-unique-id uint))
    (if (verify-profile-access-permission profile-owner-address)
        (ok (map-get? professional-certifications-credentials 
                      { certification-owner-address: profile-owner-address, 
                        certification-unique-id: certification-unique-id }))
        ERR-UNAUTHORIZED-ACCESS)
)

;; Retrieve specific endorsement details
(define-read-only (retrieve-endorsement-details 
                   (endorsement-recipient-address principal) 
                   (endorsement-provider-address principal))
    (if (verify-profile-access-permission endorsement-recipient-address)
        (ok (map-get? professional-peer-endorsements 
                      { endorsement-recipient-address: endorsement-recipient-address, 
                        endorsement-provider-address: endorsement-provider-address }))
        ERR-UNAUTHORIZED-ACCESS)
)

;; Check if a professional profile exists
(define-read-only (check-if-profile-exists (profile-owner-address principal))
    (ok (verify-profile-existence profile-owner-address))
)

;; Get comprehensive platform statistics
(define-read-only (retrieve-platform-statistics)
    (ok {
        contract-deployer-address: CONTRACT-DEPLOYER-ADDRESS,
        total-registered-profiles-count: (var-get global-total-registered-profiles),
        next-work-experience-id: (var-get global-next-work-experience-id),
        next-education-record-id: (var-get global-next-education-record-id),
        next-certification-id: (var-get global-next-certification-id),
        contract-version-number: (var-get global-contract-version-number)
    })
)

;; Get contract metadata information
(define-read-only (retrieve-contract-metadata)
    (ok {
        contract-name: "Professional Resume Registry",
        contract-description: "Decentralized platform for professional resume management with peer endorsements",
        contract-version: (var-get global-contract-version-number),
        maximum-skills-allowed: MAXIMUM-SKILLS-ALLOWED,
        maximum-endorsement-message-length: MAXIMUM-ENDORSEMENT-LENGTH
    })
)