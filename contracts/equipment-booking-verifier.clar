;; Equipment Booking Verifier Contract
;; Construction equipment sharing platform with booking, maintenance tracking, and condition verification

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u101))
(define-constant ERR-BOOKING-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-EQUIPMENT-UNAVAILABLE (err u104))
(define-constant ERR-BOOKING-CONFLICT (err u105))
(define-constant ERR-INVALID-DATES (err u106))
(define-constant ERR-POOR-CONDITION (err u107))
(define-constant ERR-MAINTENANCE-OVERDUE (err u108))

;; Equipment Types
(define-constant TYPE-EXCAVATOR u1)
(define-constant TYPE-BULLDOZER u2)
(define-constant TYPE-CRANE u3)
(define-constant TYPE-LOADER u4)
(define-constant TYPE-COMPACTOR u5)

;; Booking Status
(define-constant STATUS-PENDING u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Data Variables
(define-data-var equipment-nonce uint u0)
(define-data-var booking-nonce uint u0)
(define-data-var maintenance-nonce uint u0)
(define-data-var total-bookings uint u0)
(define-data-var total-revenue uint u0)

;; Data Maps
(define-map equipment
    uint
    {
        owner: principal,
        equipment-type: uint,
        name: (string-ascii 100),
        description: (string-utf8 300),
        hourly-rate: uint,
        daily-rate: uint,
        location: (string-ascii 100),
        condition-score: uint,
        is-available: bool,
        last-maintenance: uint,
        next-maintenance-due: uint,
        total-usage-hours: uint,
        total-bookings: uint,
        total-earned: uint
    }
)

(define-map bookings
    uint
    {
        equipment-id: uint,
        renter: principal,
        owner: principal,
        start-block: uint,
        end-block: uint,
        total-cost: uint,
        status: uint,
        booking-created: uint,
        condition-before: uint,
        condition-after: uint,
        damage-reported: bool
    }
)

(define-map maintenance-records
    uint
    {
        equipment-id: uint,
        maintenance-type: (string-ascii 50),
        performed-by: principal,
        maintenance-date: uint,
        cost: uint,
        next-due: uint,
        notes: (string-utf8 200)
    }
)

(define-map owner-equipment
    principal
    (list 50 uint)
)

(define-map renter-bookings
    principal
    (list 100 uint)
)

(define-map equipment-bookings
    uint
    (list 100 uint)
)

;; Private Functions
(define-private (is-equipment-owner (equipment-id uint) (user principal))
    (match (map-get? equipment equipment-id)
        equip (is-eq (get owner equip) user)
        false
    )
)

(define-private (check-booking-conflict (equipment-id uint) (start uint) (end uint))
    (let
        ((bookings-list (default-to (list) (map-get? equipment-bookings equipment-id))))
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-equipment (equipment-id uint))
    (ok (map-get? equipment equipment-id))
)

(define-read-only (get-booking (booking-id uint))
    (ok (map-get? bookings booking-id))
)

(define-read-only (get-maintenance-record (record-id uint))
    (ok (map-get? maintenance-records record-id))
)

(define-read-only (get-owner-equipment (owner principal))
    (ok (default-to (list) (map-get? owner-equipment owner)))
)

(define-read-only (get-renter-bookings (renter principal))
    (ok (default-to (list) (map-get? renter-bookings renter)))
)

(define-read-only (get-contract-stats)
    (ok {
        total-equipment: (var-get equipment-nonce),
        total-bookings: (var-get total-bookings),
        total-revenue: (var-get total-revenue)
    })
)

;; Public Functions
(define-public (list-equipment
    (equipment-type uint)
    (equipment-name (string-ascii 100))
    (description (string-utf8 300))
    (hourly-rate uint)
    (daily-rate uint)
    (location (string-ascii 100))
    (condition-score uint)
)
    (let
        ((equipment-id (var-get equipment-nonce)))
        (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
        (asserts! (<= condition-score u100) ERR-INVALID-AMOUNT)
        
        (map-set equipment equipment-id {
            owner: tx-sender,
            equipment-type: equipment-type,
            name: equipment-name,
            description: description,
            hourly-rate: hourly-rate,
            daily-rate: daily-rate,
            location: location,
            condition-score: condition-score,
            is-available: true,
            last-maintenance: stacks-block-height,
            next-maintenance-due: (+ stacks-block-height u4320), ;; ~30 days
            total-usage-hours: u0,
            total-bookings: u0,
            total-earned: u0
        })
        
        (map-set owner-equipment tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? owner-equipment tx-sender)) equipment-id)
                u50
            ))
        )
        
        (var-set equipment-nonce (+ equipment-id u1))
        (ok equipment-id)
    )
)

(define-public (create-booking
    (equipment-id uint)
    (start-block uint)
    (end-block uint)
)
    (let
        (
            (equip (unwrap! (map-get? equipment equipment-id) ERR-EQUIPMENT-NOT-FOUND))
            (booking-id (var-get booking-nonce))
            (duration (- end-block start-block))
            (total-cost (* duration (get hourly-rate equip)))
        )
        (asserts! (get is-available equip) ERR-EQUIPMENT-UNAVAILABLE)
        (asserts! (< start-block end-block) ERR-INVALID-DATES)
        (asserts! (>= (get condition-score equip) u60) ERR-POOR-CONDITION)
        
        (map-set bookings booking-id {
            equipment-id: equipment-id,
            renter: tx-sender,
            owner: (get owner equip),
            start-block: start-block,
            end-block: end-block,
            total-cost: total-cost,
            status: STATUS-PENDING,
            booking-created: stacks-block-height,
            condition-before: (get condition-score equip),
            condition-after: u0,
            damage-reported: false
        })
        
        (map-set renter-bookings tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? renter-bookings tx-sender)) booking-id)
                u100
            ))
        )
        
        (map-set equipment-bookings equipment-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? equipment-bookings equipment-id)) booking-id)
                u100
            ))
        )
        
        (map-set equipment equipment-id (merge equip {
            total-bookings: (+ (get total-bookings equip) u1)
        }))
        
        (var-set booking-nonce (+ booking-id u1))
        (var-set total-bookings (+ (var-get total-bookings) u1))
        
        (ok booking-id)
    )
)

(define-public (complete-booking (booking-id uint) (condition-after uint))
    (let
        (
            (booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND))
            (equip (unwrap! (map-get? equipment (get equipment-id booking)) ERR-EQUIPMENT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get renter booking)) ERR-NOT-AUTHORIZED)
        (asserts! (<= condition-after u100) ERR-INVALID-AMOUNT)
        
        (map-set bookings booking-id (merge booking {
            status: STATUS-COMPLETED,
            condition-after: condition-after
        }))
        
        (map-set equipment (get equipment-id booking) (merge equip {
            condition-score: condition-after,
            total-earned: (+ (get total-earned equip) (get total-cost booking))
        }))
        
        (var-set total-revenue (+ (var-get total-revenue) (get total-cost booking)))
        
        (ok true)
    )
)

(define-public (record-maintenance
    (equipment-id uint)
    (maintenance-type (string-ascii 50))
    (cost uint)
    (notes (string-utf8 200))
)
    (let
        (
            (equip (unwrap! (map-get? equipment equipment-id) ERR-EQUIPMENT-NOT-FOUND))
            (record-id (var-get maintenance-nonce))
        )
        (asserts! (is-equipment-owner equipment-id tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set maintenance-records record-id {
            equipment-id: equipment-id,
            maintenance-type: maintenance-type,
            performed-by: tx-sender,
            maintenance-date: stacks-block-height,
            cost: cost,
            next-due: (+ stacks-block-height u4320),
            notes: notes
        })
        
        (map-set equipment equipment-id (merge equip {
            last-maintenance: stacks-block-height,
            next-maintenance-due: (+ stacks-block-height u4320),
            condition-score: (if (< (get condition-score equip) u80)
                (+ (get condition-score equip) u20)
                u100
            )
        }))
        
        (var-set maintenance-nonce (+ record-id u1))
        (ok record-id)
    )
)

(define-public (update-availability (equipment-id uint) (available bool))
    (let
        ((equip (unwrap! (map-get? equipment equipment-id) ERR-EQUIPMENT-NOT-FOUND)))
        (asserts! (is-equipment-owner equipment-id tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set equipment equipment-id (merge equip {
            is-available: available
        }))
        
        (ok true)
    )
)

(define-public (cancel-booking (booking-id uint))
    (let
        ((booking (unwrap! (map-get? bookings booking-id) ERR-BOOKING-NOT-FOUND)))
        (asserts! (or 
            (is-eq tx-sender (get renter booking))
            (is-eq tx-sender (get owner booking))
        ) ERR-NOT-AUTHORIZED)
        
        (map-set bookings booking-id (merge booking {
            status: STATUS-CANCELLED
        }))
        
        (ok true)
    )
)
