;; Climate Data Aggregator - Weather station network with quality verification

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-not-found (err u103))
(define-constant err-invalid-data (err u104))
(define-constant err-quality-too-low (err u105))

(define-data-var next-station-id uint u0)
(define-data-var next-reading-id uint u0)
(define-data-var next-buyer-id uint u0)
(define-data-var min-quality-score uint u70)

(define-map stations uint
  { operator: principal, location: (string-ascii 100), lat: int, lon: int,
    equipment-type: (string-ascii 50), verified: bool, active: bool,
    total-readings: uint, quality-score: uint, earnings: uint })

(define-map station-operators principal uint)

(define-map readings uint
  { station-id: uint, temperature: int, humidity: uint, pressure: uint,
    wind-speed: uint, timestamp: uint, quality-score: uint,
    verified: bool, compensation: uint })

(define-map data-buyers uint
  { address: principal, organization: (string-ascii 100),
    buyer-type: (string-ascii 50), registered-at: uint, active: bool })

(define-map buyer-addresses principal uint)

(define-map data-purchases { buyer-id: uint, reading-id: uint }
  { price-paid: uint, purchased-at: uint })

;; Register weather station
(define-public (register-station (location (string-ascii 100)) (lat int) (lon int)
    (equipment (string-ascii 50)))
  (let ((id (var-get next-station-id)))
    (asserts! (is-none (map-get? station-operators tx-sender)) (err u106))
    (map-set stations id
      { operator: tx-sender, location: location, lat: lat, lon: lon,
        equipment-type: equipment, verified: false, active: true,
        total-readings: u0, quality-score: u50, earnings: u0 })
    (map-set station-operators tx-sender id)
    (var-set next-station-id (+ id u1))
    (ok id)))

;; Verify station (owner only)
(define-public (verify-station (station-id uint))
  (let ((station (unwrap! (map-get? stations station-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set stations station-id (merge station { verified: true })))))

;; Submit weather reading
(define-public (submit-reading (temp int) (humidity uint) (pressure uint) (wind uint))
  (let ((station-id (unwrap! (map-get? station-operators tx-sender) err-not-found))
        (station (unwrap! (map-get? stations station-id) err-not-found))
        (reading-id (var-get next-reading-id))
        (quality (calculate-quality temp humidity pressure wind)))
    (asserts! (get verified station) err-not-authorized)
    (asserts! (get active station) err-not-authorized)
    (asserts! (>= quality (var-get min-quality-score)) err-quality-too-low)
    (map-set readings reading-id
      { station-id: station-id, temperature: temp, humidity: humidity,
        pressure: pressure, wind-speed: wind, timestamp: burn-block-height,
        quality-score: quality, verified: true, compensation: u0 })
    (map-set stations station-id
      (merge station { total-readings: (+ (get total-readings station) u1),
        quality-score: (/ (+ (get quality-score station) quality) u2) }))
    (var-set next-reading-id (+ reading-id u1))
    (ok reading-id)))

;; Register data buyer
(define-public (register-buyer (org (string-ascii 100)) (buyer-type (string-ascii 50)))
  (let ((id (var-get next-buyer-id)))
    (asserts! (is-none (map-get? buyer-addresses tx-sender)) (err u106))
    (map-set data-buyers id
      { address: tx-sender, organization: org, buyer-type: buyer-type,
        registered-at: burn-block-height, active: true })
    (map-set buyer-addresses tx-sender id)
    (var-set next-buyer-id (+ id u1))
    (ok id)))

;; Purchase data
(define-public (purchase-data (reading-id uint) (price uint))
  (let ((buyer-id (unwrap! (map-get? buyer-addresses tx-sender) err-not-found))
        (reading (unwrap! (map-get? readings reading-id) err-not-found))
        (station (unwrap! (map-get? stations (get station-id reading)) err-not-found)))
    (map-set data-purchases { buyer-id: buyer-id, reading-id: reading-id }
      { price-paid: price, purchased-at: burn-block-height })
    (map-set readings reading-id (merge reading { compensation: price }))
    (ok (map-set stations (get station-id reading)
      (merge station { earnings: (+ (get earnings station) price) })))))

;; Claim earnings
(define-public (claim-earnings)
  (let ((station-id (unwrap! (map-get? station-operators tx-sender) err-not-found))
        (station (unwrap! (map-get? stations station-id) err-not-found))
        (amount (get earnings station)))
    (asserts! (> amount u0) err-invalid-data)
    (ok (map-set stations station-id (merge station { earnings: u0 })))))

;; Deactivate station
(define-public (deactivate-station (station-id uint))
  (let ((station (unwrap! (map-get? stations station-id) err-not-found)))
    (asserts! (or (is-eq tx-sender (get operator station))
                  (is-eq tx-sender contract-owner)) err-not-authorized)
    (ok (map-set stations station-id (merge station { active: false })))))

;; Read-only
(define-read-only (get-station (id uint)) (map-get? stations id))
(define-read-only (get-reading (id uint)) (map-get? readings id))
(define-read-only (get-buyer (id uint)) (map-get? data-buyers id))
(define-read-only (get-station-by-operator (operator principal))
  (match (map-get? station-operators operator) s-id (map-get? stations s-id) none))

;; Private - Calculate data quality score
(define-private (calculate-quality (temp int) (humidity uint) (pressure uint) (wind uint))
  (let ((temp-valid (and (>= temp -50) (<= temp 50)))
        (humidity-valid (<= humidity u100))
        (pressure-valid (and (>= pressure u900) (<= pressure u1100)))
        (wind-valid (<= wind u200)))
    (if (and temp-valid humidity-valid pressure-valid wind-valid) u95 u50)))

;; title: climate-data-aggregator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

