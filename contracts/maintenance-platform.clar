;; Solar Panel Cleaning Maintenance Platform

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))

(define-map solar-installations
  { installation-id: uint }
  {
    owner: principal,
    location: (string-ascii 150),
    panel-count: uint,
    total-capacity: uint,
    installation-date: uint
  }
)

(define-map cleaning-schedules
  { schedule-id: uint }
  {
    installation-id: uint,
    frequency: (string-ascii 20),
    last-cleaning: uint,
    next-scheduled: uint,
    technician: principal
  }
)

(define-map performance-monitoring
  { monitoring-id: uint }
  {
    installation-id: uint,
    measurement-date: uint,
    output-before-cleaning: uint,
    output-after-cleaning: uint,
    efficiency-gain: uint,
    recorded-by: principal
  }
)

(define-map water-efficiency
  { efficiency-id: uint }
  {
    schedule-id: uint,
    water-used: uint,
    cleaning-method: (string-ascii 50),
    eco-rating: (string-ascii 20),
    timestamp: uint
  }
)

(define-map service-reports
  { report-id: uint }
  {
    installation-id: uint,
    service-date: uint,
    panels-cleaned: uint,
    issues-found: (string-ascii 200),
    completion-status: (string-ascii 20),
    technician: principal
  }
)

(define-data-var installation-nonce uint u0)
(define-data-var schedule-nonce uint u0)
(define-data-var monitoring-nonce uint u0)
(define-data-var efficiency-nonce uint u0)
(define-data-var report-nonce uint u0)

(define-public (register-installation (location (string-ascii 150)) (panel-count uint) (total-capacity uint) (installation-date uint))
  (let
    (
      (installation-id (+ (var-get installation-nonce) u1))
    )
    (asserts! (> panel-count u0) err-invalid-data)
    (map-set solar-installations
      { installation-id: installation-id }
      {
        owner: tx-sender,
        location: location,
        panel-count: panel-count,
        total-capacity: total-capacity,
        installation-date: installation-date
      }
    )
    (var-set installation-nonce installation-id)
    (ok installation-id)
  )
)

(define-public (create-cleaning-schedule (installation-id uint) (frequency (string-ascii 20)) (next-scheduled uint) (technician principal))
  (let
    (
      (schedule-id (+ (var-get schedule-nonce) u1))
      (installation (unwrap! (map-get? solar-installations { installation-id: installation-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner installation)) err-unauthorized)
    (map-set cleaning-schedules
      { schedule-id: schedule-id }
      {
        installation-id: installation-id,
        frequency: frequency,
        last-cleaning: u0,
        next-scheduled: next-scheduled,
        technician: technician
      }
    )
    (var-set schedule-nonce schedule-id)
    (ok schedule-id)
  )
)

(define-public (record-performance (installation-id uint) (output-before uint) (output-after uint))
  (let
    (
      (monitoring-id (+ (var-get monitoring-nonce) u1))
      (installation (unwrap! (map-get? solar-installations { installation-id: installation-id }) err-not-found))
      (efficiency-gain (if (> output-after output-before)
                           (- output-after output-before)
                           u0))
    )
    (map-set performance-monitoring
      { monitoring-id: monitoring-id }
      {
        installation-id: installation-id,
        measurement-date: stacks-block-height,
        output-before-cleaning: output-before,
        output-after-cleaning: output-after,
        efficiency-gain: efficiency-gain,
        recorded-by: tx-sender
      }
    )
    (var-set monitoring-nonce monitoring-id)
    (ok monitoring-id)
  )
)

(define-public (track-water-usage (schedule-id uint) (water-used uint) (cleaning-method (string-ascii 50)) (eco-rating (string-ascii 20)))
  (let
    (
      (efficiency-id (+ (var-get efficiency-nonce) u1))
      (schedule (unwrap! (map-get? cleaning-schedules { schedule-id: schedule-id }) err-not-found))
    )
    (map-set water-efficiency
      { efficiency-id: efficiency-id }
      {
        schedule-id: schedule-id,
        water-used: water-used,
        cleaning-method: cleaning-method,
        eco-rating: eco-rating,
        timestamp: stacks-block-height
      }
    )
    (var-set efficiency-nonce efficiency-id)
    (ok efficiency-id)
  )
)

(define-public (create-service-report (installation-id uint) (panels-cleaned uint) (issues-found (string-ascii 200)) (completion-status (string-ascii 20)))
  (let
    (
      (report-id (+ (var-get report-nonce) u1))
      (installation (unwrap! (map-get? solar-installations { installation-id: installation-id }) err-not-found))
    )
    (map-set service-reports
      { report-id: report-id }
      {
        installation-id: installation-id,
        service-date: stacks-block-height,
        panels-cleaned: panels-cleaned,
        issues-found: issues-found,
        completion-status: completion-status,
        technician: tx-sender
      }
    )
    (var-set report-nonce report-id)
    (ok report-id)
  )
)

(define-public (update-schedule-after-cleaning (schedule-id uint) (next-scheduled uint))
  (let
    (
      (schedule (unwrap! (map-get? cleaning-schedules { schedule-id: schedule-id }) err-not-found))
      (installation (unwrap! (map-get? solar-installations { installation-id: (get installation-id schedule) }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get technician schedule)) (is-eq tx-sender (get owner installation))) err-unauthorized)
    (map-set cleaning-schedules
      { schedule-id: schedule-id }
      (merge schedule { last-cleaning: stacks-block-height, next-scheduled: next-scheduled })
    )
    (ok true)
  )
)

(define-read-only (get-installation (installation-id uint))
  (map-get? solar-installations { installation-id: installation-id })
)

(define-read-only (get-cleaning-schedule (schedule-id uint))
  (map-get? cleaning-schedules { schedule-id: schedule-id })
)

(define-read-only (get-performance-data (monitoring-id uint))
  (map-get? performance-monitoring { monitoring-id: monitoring-id })
)

(define-read-only (get-water-efficiency (efficiency-id uint))
  (map-get? water-efficiency { efficiency-id: efficiency-id })
)

(define-read-only (get-service-report (report-id uint))
  (map-get? service-reports { report-id: report-id })
)


;; title: maintenance-platform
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

