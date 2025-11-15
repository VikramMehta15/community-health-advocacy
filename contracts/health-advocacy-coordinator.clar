;; Health Advocacy Coordinator
;; Coordinates community health campaigns, policy tracking, and health equity programs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-params (err u104))
(define-constant err-campaign-closed (err u105))
(define-constant err-already-registered (err u106))

;; Data Variables
(define-data-var next-campaign-id uint u1)
(define-data-var next-policy-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-outcome-id uint u1)
(define-data-var next-event-id uint u1)

;; Health Campaigns
(define-map health-campaigns
    uint
    {
        campaign-id: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        organizer: principal,
        health-focus: (string-ascii 100),
        start-date: uint,
        end-date: uint,
        status: (string-ascii 20),
        volunteers-needed: uint,
        volunteers-registered: uint,
        communities-reached: uint
    }
)

;; Policy Tracking
(define-map health-policies
    uint
    {
        policy-id: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        category: (string-ascii 50),
        jurisdiction: (string-ascii 100),
        status: (string-ascii 30),
        submitted-by: principal,
        submitted-at: uint,
        impact-score: uint,
        advocates-supporting: uint
    }
)

;; Volunteer Profiles
(define-map volunteers
    principal
    {
        volunteer-id: uint,
        name: (string-ascii 100),
        skills: (string-ascii 200),
        interests: (string-ascii 200),
        campaigns-joined: uint,
        hours-contributed: uint,
        active: bool,
        joined-at: uint
    }
)

;; Campaign Registrations
(define-map campaign-registrations
    {campaign-id: uint, volunteer: principal}
    {
        registered-at: uint,
        role: (string-ascii 50),
        hours-logged: uint,
        contributions: (string-ascii 300)
    }
)

;; Policy Advocacy
(define-map policy-support
    {policy-id: uint, advocate: principal}
    {
        supported-at: uint,
        advocacy-type: (string-ascii 50),
        testimony-submitted: bool,
        contact-officials: uint
    }
)

;; Community Events
(define-map community-events
    uint
    {
        event-id: uint,
        title: (string-ascii 100),
        event-type: (string-ascii 50),
        organizer: principal,
        date: uint,
        location: (string-ascii 200),
        attendees: uint,
        capacity: uint,
        health-topic: (string-ascii 100)
    }
)

;; Health Outcomes
(define-map health-outcomes
    uint
    {
        outcome-id: uint,
        campaign-id: uint,
        metric: (string-ascii 100),
        baseline: uint,
        current: uint,
        target: uint,
        measurement-date: uint,
        recorded-by: principal
    }
)

;; Advocacy Strategy
(define-map advocacy-strategies
    {campaign-id: uint, strategy-type: (string-ascii 50)}
    {
        description: (string-ascii 500),
        priority-level: uint,
        resources-needed: (string-ascii 300),
        timeline: (string-ascii 100),
        success-metrics: (string-ascii 200)
    }
)

;; Read-only functions

(define-read-only (get-campaign (campaign-id uint))
    (map-get? health-campaigns campaign-id)
)

(define-read-only (get-policy (policy-id uint))
    (map-get? health-policies policy-id)
)

(define-read-only (get-volunteer (volunteer principal))
    (map-get? volunteers volunteer)
)

(define-read-only (get-registration (campaign-id uint) (volunteer principal))
    (map-get? campaign-registrations {campaign-id: campaign-id, volunteer: volunteer})
)

(define-read-only (get-policy-support (policy-id uint) (advocate principal))
    (map-get? policy-support {policy-id: policy-id, advocate: advocate})
)

(define-read-only (get-event (event-id uint))
    (map-get? community-events event-id)
)

(define-read-only (get-outcome (outcome-id uint))
    (map-get? health-outcomes outcome-id)
)

;; Public functions

;; Create health campaign
(define-public (create-campaign (title (string-ascii 100)) (description (string-ascii 500)) (health-focus (string-ascii 100)) (start-date uint) (end-date uint) (volunteers-needed uint))
    (let
        (
            (campaign-id (var-get next-campaign-id))
            (caller tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-params)
        (asserts! (> end-date start-date) err-invalid-params)
        
        (map-set health-campaigns campaign-id {
            campaign-id: campaign-id,
            title: title,
            description: description,
            organizer: caller,
            health-focus: health-focus,
            start-date: start-date,
            end-date: end-date,
            status: "active",
            volunteers-needed: volunteers-needed,
            volunteers-registered: u0,
            communities-reached: u0
        })
        
        (var-set next-campaign-id (+ campaign-id u1))
        (ok campaign-id)
    )
)

;; Submit policy for tracking
(define-public (submit-policy (title (string-ascii 100)) (description (string-ascii 500)) (category (string-ascii 50)) (jurisdiction (string-ascii 100)) (impact-score uint))
    (let
        (
            (policy-id (var-get next-policy-id))
            (caller tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-params)
        (asserts! (<= impact-score u10) err-invalid-params)
        
        (map-set health-policies policy-id {
            policy-id: policy-id,
            title: title,
            description: description,
            category: category,
            jurisdiction: jurisdiction,
            status: "proposed",
            submitted-by: caller,
            submitted-at: stacks-block-height,
            impact-score: impact-score,
            advocates-supporting: u0
        })
        
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

;; Register as volunteer
(define-public (register-volunteer (name (string-ascii 100)) (skills (string-ascii 200)) (interests (string-ascii 200)))
    (let
        (
            (caller tx-sender)
            (new-id (var-get next-volunteer-id))
        )
        (asserts! (is-none (map-get? volunteers caller)) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-params)
        
        (map-set volunteers caller {
            volunteer-id: new-id,
            name: name,
            skills: skills,
            interests: interests,
            campaigns-joined: u0,
            hours-contributed: u0,
            active: true,
            joined-at: stacks-block-height
        })
        
        (var-set next-volunteer-id (+ new-id u1))
        (ok new-id)
    )
)

;; Join campaign
(define-public (join-campaign (campaign-id uint) (role (string-ascii 50)))
    (let
        (
            (campaign-data (unwrap! (map-get? health-campaigns campaign-id) err-not-found))
            (volunteer-data (unwrap! (map-get? volunteers tx-sender) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq (get status campaign-data) "active") err-campaign-closed)
        (asserts! (< (get volunteers-registered campaign-data) (get volunteers-needed campaign-data)) err-invalid-params)
        (asserts! (is-none (map-get? campaign-registrations {campaign-id: campaign-id, volunteer: caller})) err-already-registered)
        
        (map-set campaign-registrations
            {campaign-id: campaign-id, volunteer: caller}
            {
                registered-at: stacks-block-height,
                role: role,
                hours-logged: u0,
                contributions: ""
            }
        )
        
        (map-set health-campaigns campaign-id
            (merge campaign-data {volunteers-registered: (+ (get volunteers-registered campaign-data) u1)})
        )
        
        (map-set volunteers caller
            (merge volunteer-data {campaigns-joined: (+ (get campaigns-joined volunteer-data) u1)})
        )
        
        (ok true)
    )
)

;; Support policy
(define-public (support-policy (policy-id uint) (advocacy-type (string-ascii 50)))
    (let
        (
            (policy-data (unwrap! (map-get? health-policies policy-id) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? policy-support {policy-id: policy-id, advocate: caller})) err-already-registered)
        
        (map-set policy-support
            {policy-id: policy-id, advocate: caller}
            {
                supported-at: stacks-block-height,
                advocacy-type: advocacy-type,
                testimony-submitted: false,
                contact-officials: u0
            }
        )
        
        (map-set health-policies policy-id
            (merge policy-data {advocates-supporting: (+ (get advocates-supporting policy-data) u1)})
        )
        
        (ok true)
    )
)

;; Create community event
(define-public (create-event (title (string-ascii 100)) (event-type (string-ascii 50)) (date uint) (location (string-ascii 200)) (capacity uint) (health-topic (string-ascii 100)))
    (let
        (
            (event-id (var-get next-event-id))
            (caller tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-params)
        (asserts! (> capacity u0) err-invalid-params)
        
        (map-set community-events event-id {
            event-id: event-id,
            title: title,
            event-type: event-type,
            organizer: caller,
            date: date,
            location: location,
            attendees: u0,
            capacity: capacity,
            health-topic: health-topic
        })
        
        (var-set next-event-id (+ event-id u1))
        (ok event-id)
    )
)

;; Record health outcome
(define-public (record-outcome (campaign-id uint) (metric (string-ascii 100)) (baseline uint) (current uint) (target uint))
    (let
        (
            (outcome-id (var-get next-outcome-id))
            (campaign-data (unwrap! (map-get? health-campaigns campaign-id) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get organizer campaign-data)) err-unauthorized)
        
        (map-set health-outcomes outcome-id {
            outcome-id: outcome-id,
            campaign-id: campaign-id,
            metric: metric,
            baseline: baseline,
            current: current,
            target: target,
            measurement-date: stacks-block-height,
            recorded-by: caller
        })
        
        (var-set next-outcome-id (+ outcome-id u1))
        (ok outcome-id)
    )
)

;; Log volunteer hours
(define-public (log-hours (campaign-id uint) (volunteer principal) (hours uint))
    (let
        (
            (campaign-data (unwrap! (map-get? health-campaigns campaign-id) err-not-found))
            (registration (unwrap! (map-get? campaign-registrations {campaign-id: campaign-id, volunteer: volunteer}) err-not-found))
            (volunteer-data (unwrap! (map-get? volunteers volunteer) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get organizer campaign-data)) err-unauthorized)
        
        (map-set campaign-registrations
            {campaign-id: campaign-id, volunteer: volunteer}
            (merge registration {hours-logged: (+ (get hours-logged registration) hours)})
        )
        
        (map-set volunteers volunteer
            (merge volunteer-data {hours-contributed: (+ (get hours-contributed volunteer-data) hours)})
        )
        
        (ok true)
    )
)

;; Update policy status
(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 30)))
    (let
        (
            (policy-data (unwrap! (map-get? health-policies policy-id) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get submitted-by policy-data)) err-unauthorized)
        
        (map-set health-policies policy-id
            (merge policy-data {status: new-status})
        )
        (ok true)
    )
)

;; Update campaign status
(define-public (update-campaign-status (campaign-id uint) (new-status (string-ascii 20)))
    (let
        (
            (campaign-data (unwrap! (map-get? health-campaigns campaign-id) err-not-found))
            (caller tx-sender)
        )
        (asserts! (is-eq caller (get organizer campaign-data)) err-unauthorized)
        
        (map-set health-campaigns campaign-id
            (merge campaign-data {status: new-status})
        )
        (ok true)
    )
)

