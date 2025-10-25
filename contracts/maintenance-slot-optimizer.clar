;; Maintenance Slot Optimizer
;; Tracks maintenance schedules, allocates maintenance slots, coordinates spare parts,
;; verifies compliance, and manages invoicing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-slot-unavailable (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-already-booked (err u105))
(define-constant err-not-completed (err u106))
(define-constant err-already-verified (err u107))
(define-constant err-insufficient-verifications (err u108))
(define-constant err-invalid-status (err u109))
(define-constant err-part-unavailable (err u110))

;; Data Variables
(define-data-var schedule-nonce uint u0)
(define-data-var slot-nonce uint u0)
(define-data-var part-nonce uint u0)
(define-data-var invoice-nonce uint u0)
(define-data-var min-verifications-required uint u2)

;; Status Constants
(define-constant status-scheduled u1)
(define-constant status-in-progress u2)
(define-constant status-completed u3)
(define-constant status-verified u4)
(define-constant status-cancelled u5)

;; Data Maps

;; Maintenance Schedules
(define-map maintenance-schedules
    { schedule-id: uint }
    {
        airline: principal,
        aircraft-id: (string-ascii 50),
        mro-facility: principal,
        slot-id: uint,
        maintenance-type: (string-ascii 100),
        scheduled-start: uint,
        scheduled-end: uint,
        status: uint,
        cost: uint,
        created-at: uint
    }
)

;; Maintenance Slots (by MRO facilities)
(define-map maintenance-slots
    { slot-id: uint }
    {
        mro-facility: principal,
        capacity: uint,
        available-capacity: uint,
        start-time: uint,
        end-time: uint,
        price-per-slot: uint,
        certification-level: (string-ascii 50),
        is-active: bool
    }
)

;; Spare Parts Inventory
(define-map spare-parts
    { part-id: uint }
    {
        part-name: (string-ascii 100),
        part-number: (string-ascii 50),
        supplier: principal,
        quantity: uint,
        reserved-quantity: uint,
        price-per-unit: uint,
        location: (string-ascii 100)
    }
)

;; Parts Reservations
(define-map parts-reservations
    { schedule-id: uint, part-id: uint }
    {
        quantity: uint,
        reserved-at: uint,
        released: bool
    }
)

;; Compliance Verifications
(define-map compliance-verifications
    { schedule-id: uint, verifier: principal }
    {
        verified: bool,
        verification-notes: (string-ascii 200),
        verified-at: uint
    }
)

;; Schedule Verification Count
(define-map schedule-verification-count
    { schedule-id: uint }
    {
        count: uint
    }
)

;; Authorized Verifiers
(define-map authorized-verifiers
    { verifier: principal }
    {
        certification-level: (string-ascii 50),
        verified-count: uint,
        is-active: bool,
        registered-at: uint
    }
)

;; Invoices
(define-map invoices
    { invoice-id: uint }
    {
        schedule-id: uint,
        airline: principal,
        mro-facility: principal,
        base-cost: uint,
        parts-cost: uint,
        total-cost: uint,
        paid: bool,
        created-at: uint,
        paid-at: uint
    }
)

;; MRO Facility Profiles
(define-map mro-facilities
    { facility: principal }
    {
        name: (string-ascii 100),
        certification-level: (string-ascii 50),
        total-slots: uint,
        completed-maintenances: uint,
        registered-at: uint
    }
)

;; Private Functions
(define-private (is-slot-available (slot-id uint))
    (match (map-get? maintenance-slots { slot-id: slot-id })
        slot-data (and 
            (get is-active slot-data)
            (> (get available-capacity slot-data) u0)
        )
        false
    )
)

;; Public Functions

;; Register MRO Facility
(define-public (register-mro-facility 
    (name (string-ascii 100))
    (certification-level (string-ascii 50)))
    (begin
        (asserts! (is-none (map-get? mro-facilities { facility: tx-sender })) (err u102))
        (ok (map-set mro-facilities
            { facility: tx-sender }
            {
                name: name,
                certification-level: certification-level,
                total-slots: u0,
                completed-maintenances: u0,
                registered-at: block-height
            }
        ))
    )
)

;; Register Maintenance Slot
(define-public (register-maintenance-slot
    (capacity uint)
    (start-time uint)
    (end-time uint)
    (price-per-slot uint)
    (certification-level (string-ascii 50)))
    (let
        (
            (slot-id (var-get slot-nonce))
            (facility-data (unwrap! (map-get? mro-facilities { facility: tx-sender }) err-unauthorized))
        )
        (map-set maintenance-slots
            { slot-id: slot-id }
            {
                mro-facility: tx-sender,
                capacity: capacity,
                available-capacity: capacity,
                start-time: start-time,
                end-time: end-time,
                price-per-slot: price-per-slot,
                certification-level: certification-level,
                is-active: true
            }
        )
        (map-set mro-facilities
            { facility: tx-sender }
            (merge facility-data { total-slots: (+ (get total-slots facility-data) u1) })
        )
        (var-set slot-nonce (+ slot-id u1))
        (ok slot-id)
    )
)

;; Add Spare Part to Inventory
(define-public (add-spare-part
    (part-name (string-ascii 100))
    (part-number (string-ascii 50))
    (quantity uint)
    (price-per-unit uint)
    (location (string-ascii 100)))
    (let
        (
            (part-id (var-get part-nonce))
        )
        (map-set spare-parts
            { part-id: part-id }
            {
                part-name: part-name,
                part-number: part-number,
                supplier: tx-sender,
                quantity: quantity,
                reserved-quantity: u0,
                price-per-unit: price-per-unit,
                location: location
            }
        )
        (var-set part-nonce (+ part-id u1))
        (ok part-id)
    )
)

;; Schedule Maintenance
(define-public (schedule-maintenance
    (aircraft-id (string-ascii 50))
    (slot-id uint)
    (maintenance-type (string-ascii 100)))
    (let
        (
            (schedule-id (var-get schedule-nonce))
            (slot-data (unwrap! (map-get? maintenance-slots { slot-id: slot-id }) err-not-found))
        )
        (asserts! (is-slot-available slot-id) err-slot-unavailable)
        
        ;; Transfer payment to contract for escrow
        (try! (stx-transfer? (get price-per-slot slot-data) tx-sender (as-contract tx-sender)))
        
        ;; Create schedule
        (map-set maintenance-schedules
            { schedule-id: schedule-id }
            {
                airline: tx-sender,
                aircraft-id: aircraft-id,
                mro-facility: (get mro-facility slot-data),
                slot-id: slot-id,
                maintenance-type: maintenance-type,
                scheduled-start: (get start-time slot-data),
                scheduled-end: (get end-time slot-data),
                status: status-scheduled,
                cost: (get price-per-slot slot-data),
                created-at: block-height
            }
        )
        
        ;; Update slot capacity
        (map-set maintenance-slots
            { slot-id: slot-id }
            (merge slot-data { available-capacity: (- (get available-capacity slot-data) u1) })
        )
        
        ;; Initialize verification count
        (map-set schedule-verification-count
            { schedule-id: schedule-id }
            { count: u0 }
        )
        
        (var-set schedule-nonce (+ schedule-id u1))
        (ok schedule-id)
    )
)

;; Reserve Parts for Maintenance
(define-public (reserve-parts (schedule-id uint) (part-id uint) (quantity uint))
    (let
        (
            (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
            (part (unwrap! (map-get? spare-parts { part-id: part-id }) err-not-found))
            (available (- (get quantity part) (get reserved-quantity part)))
        )
        (asserts! (is-eq tx-sender (get airline schedule)) err-unauthorized)
        (asserts! (>= available quantity) err-part-unavailable)
        
        (map-set parts-reservations
            { schedule-id: schedule-id, part-id: part-id }
            {
                quantity: quantity,
                reserved-at: block-height,
                released: false
            }
        )
        
        (map-set spare-parts
            { part-id: part-id }
            (merge part { reserved-quantity: (+ (get reserved-quantity part) quantity) })
        )
        (ok true)
    )
)

;; Start Maintenance
(define-public (start-maintenance (schedule-id uint))
    (let
        (
            (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get mro-facility schedule)) err-unauthorized)
        (asserts! (is-eq (get status schedule) status-scheduled) err-invalid-status)
        
        (ok (map-set maintenance-schedules
            { schedule-id: schedule-id }
            (merge schedule { status: status-in-progress })
        ))
    )
)

;; Complete Maintenance
(define-public (complete-maintenance (schedule-id uint))
    (let
        (
            (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get mro-facility schedule)) err-unauthorized)
        (asserts! (is-eq (get status schedule) status-in-progress) err-invalid-status)
        
        (ok (map-set maintenance-schedules
            { schedule-id: schedule-id }
            (merge schedule { status: status-completed })
        ))
    )
)

;; Register as Compliance Verifier
(define-public (register-verifier (certification-level (string-ascii 50)))
    (begin
        (asserts! (is-none (map-get? authorized-verifiers { verifier: tx-sender })) (err u102))
        (ok (map-set authorized-verifiers
            { verifier: tx-sender }
            {
                certification-level: certification-level,
                verified-count: u0,
                is-active: true,
                registered-at: block-height
            }
        ))
    )
)

;; Verify Compliance
(define-public (verify-compliance 
    (schedule-id uint)
    (verification-notes (string-ascii 200)))
    (let
        (
            (verifier-data (unwrap! (map-get? authorized-verifiers { verifier: tx-sender }) err-unauthorized))
            (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
            (verification-count-data (unwrap! (map-get? schedule-verification-count { schedule-id: schedule-id }) err-not-found))
            (existing-verification (map-get? compliance-verifications { schedule-id: schedule-id, verifier: tx-sender }))
        )
        (asserts! (get is-active verifier-data) err-unauthorized)
        (asserts! (is-eq (get status schedule) status-completed) err-not-completed)
        (asserts! (is-none existing-verification) err-already-verified)
        
        (map-set compliance-verifications
            { schedule-id: schedule-id, verifier: tx-sender }
            {
                verified: true,
                verification-notes: verification-notes,
                verified-at: block-height
            }
        )
        
        (let
            (
                (new-count (+ (get count verification-count-data) u1))
                (min-required (var-get min-verifications-required))
            )
            (map-set schedule-verification-count
                { schedule-id: schedule-id }
                { count: new-count }
            )
            
            (if (>= new-count min-required)
                (map-set maintenance-schedules
                    { schedule-id: schedule-id }
                    (merge schedule { status: status-verified })
                )
                true
            )
        )
        
        (map-set authorized-verifiers
            { verifier: tx-sender }
            (merge verifier-data { verified-count: (+ (get verified-count verifier-data) u1) })
        )
        (ok true)
    )
)

;; Generate Invoice
(define-public (generate-invoice (schedule-id uint))
    (let
        (
            (schedule (unwrap! (map-get? maintenance-schedules { schedule-id: schedule-id }) err-not-found))
            (invoice-id (var-get invoice-nonce))
        )
        (asserts! (is-eq tx-sender (get mro-facility schedule)) err-unauthorized)
        (asserts! (is-eq (get status schedule) status-verified) err-invalid-status)
        
        (map-set invoices
            { invoice-id: invoice-id }
            {
                schedule-id: schedule-id,
                airline: (get airline schedule),
                mro-facility: (get mro-facility schedule),
                base-cost: (get cost schedule),
                parts-cost: u0,
                total-cost: (get cost schedule),
                paid: false,
                created-at: block-height,
                paid-at: u0
            }
        )
        (var-set invoice-nonce (+ invoice-id u1))
        (ok invoice-id)
    )
)

;; Pay Invoice
(define-public (pay-invoice (invoice-id uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get airline invoice)) err-unauthorized)
        (asserts! (not (get paid invoice)) (err u102))
        
        ;; Release escrowed funds to MRO facility
        (try! (as-contract (stx-transfer? (get base-cost invoice) tx-sender (get mro-facility invoice))))
        
        (map-set invoices
            { invoice-id: invoice-id }
            (merge invoice { paid: true, paid-at: block-height })
        )
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-schedule (schedule-id uint))
    (map-get? maintenance-schedules { schedule-id: schedule-id })
)

(define-read-only (get-slot (slot-id uint))
    (map-get? maintenance-slots { slot-id: slot-id })
)

(define-read-only (get-part (part-id uint))
    (map-get? spare-parts { part-id: part-id })
)

(define-read-only (get-invoice (invoice-id uint))
    (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-mro-facility (facility principal))
    (map-get? mro-facilities { facility: facility })
)

(define-read-only (get-verifier (verifier principal))
    (map-get? authorized-verifiers { verifier: verifier })
)

(define-read-only (get-verification-count (schedule-id uint))
    (map-get? schedule-verification-count { schedule-id: schedule-id })
)

