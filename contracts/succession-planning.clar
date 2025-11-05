(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))

(define-map farm-transitions
  { transition-id: uint }
  {
    current-owner: principal,
    successor: (optional principal),
    farm-name: (string-ascii 100),
    valuation-amount: uint,
    valuation-status: (string-ascii 50),
    mediation-status: (string-ascii 50),
    legal-status: (string-ascii 50),
    implementation-status: (string-ascii 50),
    active: bool
  }
)

(define-map valuation-services
  { transition-id: uint }
  {
    appraiser: (optional principal),
    land-value: uint,
    equipment-value: uint,
    livestock-value: uint,
    total-value: uint,
    valuation-date: uint,
    report-complete: bool
  }
)

(define-map mediation-sessions
  { transition-id: uint, session-id: uint }
  {
    mediator: (optional principal),
    session-date: uint,
    participants: (string-ascii 256),
    agreements-reached: (string-ascii 256),
    follow-up-needed: bool
  }
)

(define-map legal-coordination
  { transition-id: uint }
  {
    attorney: (optional principal),
    estate-planning-complete: bool,
    transfer-documents-ready: bool,
    tax-planning-complete: bool,
    final-approval: bool
  }
)

(define-data-var transition-nonce uint u0)

(define-public (initiate-transition (current-owner principal) (farm-name (string-ascii 100)))
  (let ((transition-id (+ (var-get transition-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set farm-transitions
      { transition-id: transition-id }
      {
        current-owner: current-owner,
        successor: none,
        farm-name: farm-name,
        valuation-amount: u0,
        valuation-status: "pending",
        mediation-status: "not-started",
        legal-status: "pending",
        implementation-status: "planning",
        active: true
      }
    )
    (var-set transition-nonce transition-id)
    (ok transition-id)
  )
)

(define-public (complete-valuation (transition-id uint) (land-value uint) (equipment-value uint) (livestock-value uint))
  (let 
    (
      (transition (unwrap! (map-get? farm-transitions { transition-id: transition-id }) err-not-found))
      (total (+ (+ land-value equipment-value) livestock-value))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set valuation-services
      { transition-id: transition-id }
      {
        appraiser: (some tx-sender),
        land-value: land-value,
        equipment-value: equipment-value,
        livestock-value: livestock-value,
        total-value: total,
        valuation-date: stacks-block-height,
        report-complete: true
      }
    )
    (ok (map-set farm-transitions
      { transition-id: transition-id }
      (merge transition { valuation-amount: total, valuation-status: "completed" })
    ))
  )
)

(define-public (record-mediation-session (transition-id uint) (session-id uint) (participants (string-ascii 256)) (agreements (string-ascii 256)) (follow-up bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? farm-transitions { transition-id: transition-id })) err-not-found)
    (ok (map-set mediation-sessions
      { transition-id: transition-id, session-id: session-id }
      {
        mediator: (some tx-sender),
        session-date: stacks-block-height,
        participants: participants,
        agreements-reached: agreements,
        follow-up-needed: follow-up
      }
    ))
  )
)

(define-public (update-mediation-status (transition-id uint) (status (string-ascii 50)))
  (let ((transition (unwrap! (map-get? farm-transitions { transition-id: transition-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set farm-transitions
      { transition-id: transition-id }
      (merge transition { mediation-status: status })
    ))
  )
)

(define-public (setup-legal-coordination (transition-id uint) (attorney principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? farm-transitions { transition-id: transition-id })) err-not-found)
    (ok (map-set legal-coordination
      { transition-id: transition-id }
      {
        attorney: (some attorney),
        estate-planning-complete: false,
        transfer-documents-ready: false,
        tax-planning-complete: false,
        final-approval: false
      }
    ))
  )
)

(define-public (update-legal-progress (transition-id uint) (estate-done bool) (docs-ready bool) (tax-done bool) (approved bool))
  (let ((legal (unwrap! (map-get? legal-coordination { transition-id: transition-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set legal-coordination
      { transition-id: transition-id }
      (merge legal {
        estate-planning-complete: estate-done,
        transfer-documents-ready: docs-ready,
        tax-planning-complete: tax-done,
        final-approval: approved
      })
    ))
  )
)

(define-public (assign-successor (transition-id uint) (successor principal))
  (let ((transition (unwrap! (map-get? farm-transitions { transition-id: transition-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set farm-transitions
      { transition-id: transition-id }
      (merge transition { successor: (some successor) })
    ))
  )
)

(define-public (update-implementation-status (transition-id uint) (status (string-ascii 50)))
  (let ((transition (unwrap! (map-get? farm-transitions { transition-id: transition-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set farm-transitions
      { transition-id: transition-id }
      (merge transition { implementation-status: status })
    ))
  )
)

(define-read-only (get-transition (transition-id uint))
  (ok (map-get? farm-transitions { transition-id: transition-id }))
)

(define-read-only (get-valuation (transition-id uint))
  (ok (map-get? valuation-services { transition-id: transition-id }))
)

(define-read-only (get-mediation-session (transition-id uint) (session-id uint))
  (ok (map-get? mediation-sessions { transition-id: transition-id, session-id: session-id }))
)

(define-read-only (get-legal-coordination (transition-id uint))
  (ok (map-get? legal-coordination { transition-id: transition-id }))
)

(define-read-only (get-transition-count)
  (ok (var-get transition-nonce))
)
