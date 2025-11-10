;; Sterile Compounding Manager
;; A smart contract for managing pharmaceutical sterile compounding operations and USP 797 compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-expired (err u105))
(define-constant err-threshold-exceeded (err u106))

;; Data Variables
(define-data-var batch-counter uint u0)
(define-data-var cleanroom-counter uint u0)
(define-data-var personnel-counter uint u0)
(define-data-var alert-counter uint u0)

;; Temperature thresholds (in tenths of degrees Celsius)
(define-data-var min-temperature int 20)
(define-data-var max-temperature int 250)

;; Humidity thresholds (percentage)
(define-data-var min-humidity uint u30)
(define-data-var max-humidity uint u60)

;; Particle count threshold (particles per cubic meter)
(define-data-var max-particle-count uint u3520)

;; Data Maps

;; Cleanroom environmental monitoring records
(define-map cleanroom-records
    uint
    {
        room-id: (string-ascii 50),
        temperature: int,
        humidity: uint,
        particle-count: uint,
        differential-pressure: int,
        recorded-by: principal,
        timestamp: uint,
        compliant: bool
    }
)

;; Personnel validation and certification
(define-map personnel-validation
    principal
    {
        id: uint,
        name: (string-ascii 100),
        certification-date: uint,
        expiration-date: uint,
        media-fill-passed: bool,
        last-validation: uint,
        validation-count: uint,
        is-active: bool
    }
)

;; Batch preparation records
(define-map batch-records
    uint
    {
        batch-number: (string-ascii 50),
        formulation: (string-ascii 200),
        prepared-by: principal,
        verified-by: principal,
        preparation-date: uint,
        beyond-use-date: uint,
        iso-class: (string-ascii 20),
        storage-condition: (string-ascii 100),
        quantity: uint,
        is-recalled: bool
    }
)

;; Ingredient tracking for batches
(define-map batch-ingredients
    {batch-id: uint, ingredient-index: uint}
    {
        ingredient-name: (string-ascii 100),
        lot-number: (string-ascii 50),
        expiration-date: uint,
        quantity-used: uint,
        verified: bool
    }
)

;; Quality control checkpoints
(define-map quality-checkpoints
    {batch-id: uint, checkpoint-index: uint}
    {
        checkpoint-type: (string-ascii 50),
        performed-by: principal,
        timestamp: uint,
        result: (string-ascii 200),
        passed: bool
    }
)

;; Non-conformance tracking
(define-map non-conformances
    uint
    {
        nc-id: uint,
        description: (string-ascii 500),
        severity: (string-ascii 20),
        reported-by: principal,
        report-date: uint,
        corrective-action: (string-ascii 500),
        resolved: bool,
        resolution-date: uint
    }
)

;; Alert system for threshold violations
(define-map alerts
    uint
    {
        alert-type: (string-ascii 50),
        message: (string-ascii 200),
        severity: (string-ascii 20),
        triggered-at: uint,
        acknowledged: bool,
        acknowledged-by: (optional principal)
    }
)

;; Read-only functions

(define-read-only (get-cleanroom-record (record-id uint))
    (ok (map-get? cleanroom-records record-id))
)

(define-read-only (get-personnel-validation (person principal))
    (ok (map-get? personnel-validation person))
)

(define-read-only (get-batch-record (batch-id uint))
    (ok (map-get? batch-records batch-id))
)

(define-read-only (get-batch-ingredient (batch-id uint) (ingredient-index uint))
    (ok (map-get? batch-ingredients {batch-id: batch-id, ingredient-index: ingredient-index}))
)

(define-read-only (get-quality-checkpoint (batch-id uint) (checkpoint-index uint))
    (ok (map-get? quality-checkpoints {batch-id: batch-id, checkpoint-index: checkpoint-index}))
)

(define-read-only (get-non-conformance (nc-id uint))
    (ok (map-get? non-conformances nc-id))
)

(define-read-only (get-alert (alert-id uint))
    (ok (map-get? alerts alert-id))
)

(define-read-only (get-batch-counter)
    (ok (var-get batch-counter))
)

(define-read-only (get-cleanroom-counter)
    (ok (var-get cleanroom-counter))
)

(define-read-only (get-personnel-counter)
    (ok (var-get personnel-counter))
)

(define-read-only (check-batch-expired (batch-id uint))
    (match (map-get? batch-records batch-id)
        batch (ok (> block-height (get beyond-use-date batch)))
        (err err-not-found)
    )
)

(define-read-only (check-personnel-certification-valid (person principal))
    (match (map-get? personnel-validation person)
        personnel (ok (and 
            (get is-active personnel)
            (< block-height (get expiration-date personnel))
        ))
        (err err-not-found)
    )
)

(define-read-only (get-environmental-thresholds)
    (ok {
        min-temp: (var-get min-temperature),
        max-temp: (var-get max-temperature),
        min-humidity: (var-get min-humidity),
        max-humidity: (var-get max-humidity),
        max-particles: (var-get max-particle-count)
    })
)

;; Private functions

(define-private (check-environmental-compliance (temperature int) (humidity uint) (particle-count uint))
    (and
        (>= temperature (var-get min-temperature))
        (<= temperature (var-get max-temperature))
        (>= humidity (var-get min-humidity))
        (<= humidity (var-get max-humidity))
        (<= particle-count (var-get max-particle-count))
    )
)

(define-private (create-alert (alert-type (string-ascii 50)) (message (string-ascii 200)) (severity (string-ascii 20)))
    (let
        (
            (alert-id (var-get alert-counter))
        )
        (map-set alerts alert-id {
            alert-type: alert-type,
            message: message,
            severity: severity,
            triggered-at: block-height,
            acknowledged: false,
            acknowledged-by: none
        })
        (var-set alert-counter (+ alert-id u1))
        (ok alert-id)
    )
)

;; Public functions

;; Record cleanroom environmental conditions
(define-public (record-cleanroom-conditions 
    (room-id (string-ascii 50))
    (temperature int)
    (humidity uint)
    (particle-count uint)
    (differential-pressure int))
    (let
        (
            (record-id (var-get cleanroom-counter))
            (is-compliant (check-environmental-compliance temperature humidity particle-count))
        )
        (map-set cleanroom-records record-id {
            room-id: room-id,
            temperature: temperature,
            humidity: humidity,
            particle-count: particle-count,
            differential-pressure: differential-pressure,
            recorded-by: tx-sender,
            timestamp: block-height,
            compliant: is-compliant
        })
        (var-set cleanroom-counter (+ record-id u1))
        
        ;; Create alert if not compliant
        (unwrap! (if (not is-compliant)
            (create-alert "Environmental" "Cleanroom conditions out of specification" "High")
            (ok u0)
        ) (ok record-id))
        
        (ok record-id)
    )
)

;; Register or update personnel validation
(define-public (register-personnel-validation
    (person principal)
    (name (string-ascii 100))
    (certification-date uint)
    (expiration-date uint)
    (media-fill-passed bool))
    (let
        (
            (person-id (var-get personnel-counter))
        )
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender person)) err-unauthorized)
        (asserts! (< certification-date expiration-date) err-invalid-data)
        
        (map-set personnel-validation person {
            id: person-id,
            name: name,
            certification-date: certification-date,
            expiration-date: expiration-date,
            media-fill-passed: media-fill-passed,
            last-validation: block-height,
            validation-count: u1,
            is-active: true
        })
        (var-set personnel-counter (+ person-id u1))
        (ok person-id)
    )
)

;; Create batch preparation record
(define-public (create-batch-record
    (batch-number (string-ascii 50))
    (formulation (string-ascii 200))
    (verified-by principal)
    (beyond-use-date uint)
    (iso-class (string-ascii 20))
    (storage-condition (string-ascii 100))
    (quantity uint))
    (let
        (
            (batch-id (var-get batch-counter))
        )
        ;; Verify preparer is certified
        (asserts! (unwrap! (check-personnel-certification-valid tx-sender) err-unauthorized) err-unauthorized)
        
        (map-set batch-records batch-id {
            batch-number: batch-number,
            formulation: formulation,
            prepared-by: tx-sender,
            verified-by: verified-by,
            preparation-date: block-height,
            beyond-use-date: beyond-use-date,
            iso-class: iso-class,
            storage-condition: storage-condition,
            quantity: quantity,
            is-recalled: false
        })
        (var-set batch-counter (+ batch-id u1))
        (ok batch-id)
    )
)

;; Add ingredient to batch
(define-public (add-batch-ingredient
    (batch-id uint)
    (ingredient-index uint)
    (ingredient-name (string-ascii 100))
    (lot-number (string-ascii 50))
    (expiration-date uint)
    (quantity-used uint))
    (begin
        (asserts! (is-some (map-get? batch-records batch-id)) err-not-found)
        
        (map-set batch-ingredients {batch-id: batch-id, ingredient-index: ingredient-index} {
            ingredient-name: ingredient-name,
            lot-number: lot-number,
            expiration-date: expiration-date,
            quantity-used: quantity-used,
            verified: true
        })
        (ok true)
    )
)

;; Record quality checkpoint
(define-public (record-quality-checkpoint
    (batch-id uint)
    (checkpoint-index uint)
    (checkpoint-type (string-ascii 50))
    (result (string-ascii 200))
    (passed bool))
    (begin
        (asserts! (is-some (map-get? batch-records batch-id)) err-not-found)
        
        (map-set quality-checkpoints {batch-id: batch-id, checkpoint-index: checkpoint-index} {
            checkpoint-type: checkpoint-type,
            performed-by: tx-sender,
            timestamp: block-height,
            result: result,
            passed: passed
        })
        (ok true)
    )
)

;; Recall a batch
(define-public (recall-batch (batch-id uint) (reason (string-ascii 200)))
    (let
        (
            (batch (unwrap! (map-get? batch-records batch-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set batch-records batch-id (merge batch {is-recalled: true}))
        (unwrap! (create-alert "Recall" reason "Critical") err-not-found)
        (ok true)
    )
)

;; Report non-conformance
(define-public (report-non-conformance
    (description (string-ascii 500))
    (severity (string-ascii 20))
    (corrective-action (string-ascii 500)))
    (let
        (
            (nc-id (var-get alert-counter))
        )
        (map-set non-conformances nc-id {
            nc-id: nc-id,
            description: description,
            severity: severity,
            reported-by: tx-sender,
            report-date: block-height,
            corrective-action: corrective-action,
            resolved: false,
            resolution-date: u0
        })
        (var-set alert-counter (+ nc-id u1))
        (ok nc-id)
    )
)

;; Acknowledge alert
(define-public (acknowledge-alert (alert-id uint))
    (match (map-get? alerts alert-id)
        alert (begin
            (map-set alerts alert-id (merge alert {
                acknowledged: true,
                acknowledged-by: (some tx-sender)
            }))
            (ok true)
        )
        (err err-not-found)
    )
)

;; Update environmental thresholds (owner only)
(define-public (update-thresholds
    (min-temp int)
    (max-temp int)
    (min-hum uint)
    (max-hum uint)
    (max-particles uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set min-temperature min-temp)
        (var-set max-temperature max-temp)
        (var-set min-humidity min-hum)
        (var-set max-humidity max-hum)
        (var-set max-particle-count max-particles)
        (ok true)
    )
)

;; Deactivate personnel
(define-public (deactivate-personnel (person principal))
    (let
        (
            (personnel (unwrap! (map-get? personnel-validation person) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set personnel-validation person (merge personnel {is-active: false}))
        (ok true)
    )
)

