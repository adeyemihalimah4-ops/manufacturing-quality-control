;; title: manufacturing_quality_control
;; version: 1.0.0
;; summary: Smart contract for Manufacturing Quality Control

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-INSPECTION-FAILED (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-STATUS (err u105))

(define-data-var next-batch-id uint u0)
(define-data-var next-inspection-id uint u0)
(define-data-var quality-threshold uint u95)

(define-map batches
  { batch-id: uint }
  {
    product-name: (string-ascii 128),
    quantity: uint,
    creation-height: uint,
    status: (string-ascii 32),
    defect-rate: uint,
    inspector-principal: principal
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    batch-id: uint,
    inspection-height: uint,
    passed-count: uint,
    failed-count: uint,
    notes: (string-ascii 256),
    inspector: principal,
    quality-score: uint
  }
)

(define-map inspector-records
  { inspector: principal }
  {
    total-inspections: uint,
    passed-inspections: uint,
    failed-inspections: uint,
    reputation-score: uint
  }
)

(define-map batch-history
  { batch-id: uint, history-index: uint }
  {
    status-change: (string-ascii 32),
    change-height: uint,
    changed-by: principal
  }
)

(define-public (create-batch (product-name (string-ascii 128)) (quantity uint))
  (begin
    (asserts! (> quantity u0) ERR-INVALID-INPUT)
    (let ((batch-id (var-get next-batch-id)))
      (map-insert batches
        { batch-id: batch-id }
        {
          product-name: product-name,
          quantity: quantity,
          creation-height: burn-block-height,
          status: "created",
          defect-rate: u0,
          inspector-principal: tx-sender
        }
      )
      (var-set next-batch-id (+ batch-id u1))
      (ok batch-id)
    )
  )
)

(define-public (submit-inspection (batch-id uint) (passed-count uint) (failed-count uint) (notes (string-ascii 256)))
  (begin
    (let ((batch (map-get? batches { batch-id: batch-id })))
      (asserts! (is-some batch) ERR-NOT-FOUND)
      (let ((batch-data (unwrap! batch ERR-NOT-FOUND)))
        (asserts! (<= (+ passed-count failed-count) (get quantity batch-data)) ERR-INVALID-INPUT)
        (let ((total-inspected (+ passed-count failed-count)))
          (if (> total-inspected u0)
            (let ((quality-score (/ (* passed-count u100) total-inspected)))
              (asserts! (>= quality-score (var-get quality-threshold)) ERR-INSPECTION-FAILED)
              (let ((inspection-id (var-get next-inspection-id)))
                (map-insert inspections
                  { inspection-id: inspection-id }
                  {
                    batch-id: batch-id,
                    inspection-height: burn-block-height,
                    passed-count: passed-count,
                    failed-count: failed-count,
                    notes: notes,
                    inspector: tx-sender,
                    quality-score: quality-score
                  }
                )
                (map-set batches
                  { batch-id: batch-id }
                  (merge batch-data {
                    status: "inspected",
                    defect-rate: (/ (* failed-count u100) total-inspected),
                    inspector-principal: tx-sender
                  })
                )
                (update-inspector-record tx-sender true)
                (var-set next-inspection-id (+ inspection-id u1))
                (ok inspection-id)
              )
            )
            ERR-INVALID-INPUT
          )
        )
      )
    )
  )
)

(define-public (approve-batch (batch-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (let ((batch (map-get? batches { batch-id: batch-id })))
      (asserts! (is-some batch) ERR-NOT-FOUND)
      (let ((batch-data (unwrap! batch ERR-NOT-FOUND)))
        (map-set batches
          { batch-id: batch-id }
          (merge batch-data { status: "approved" })
        )
        (ok true)
      )
    )
  )
)

(define-public (reject-batch (batch-id uint) (reason (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (let ((batch (map-get? batches { batch-id: batch-id })))
      (asserts! (is-some batch) ERR-NOT-FOUND)
      (let ((batch-data (unwrap! batch ERR-NOT-FOUND)))
        (map-set batches
          { batch-id: batch-id }
          (merge batch-data { status: "rejected" })
        )
        (ok true)
      )
    )
  )
)

(define-public (set-quality-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (and (>= new-threshold u0) (<= new-threshold u100)) ERR-INVALID-INPUT)
    (var-set quality-threshold new-threshold)
    (ok true)
  )
)

(define-read-only (get-batch-details (batch-id uint))
  (map-get? batches { batch-id: batch-id })
)

(define-read-only (get-inspection-details (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-inspector-stats (inspector principal))
  (map-get? inspector-records { inspector: inspector })
)

(define-read-only (get-quality-threshold)
  (var-get quality-threshold)
)

(define-read-only (get-batch-status (batch-id uint))
  (match (map-get? batches { batch-id: batch-id })
    batch-data (ok (get status batch-data))
    ERR-NOT-FOUND
  )
)

(define-private (update-inspector-record (inspector principal) (passed bool))
  (let ((current-record (map-get? inspector-records { inspector: inspector })))
    (match current-record
      record
      (map-set inspector-records
        { inspector: inspector }
        (merge record {
          total-inspections: (+ (get total-inspections record) u1),
          passed-inspections: (if passed (+ (get passed-inspections record) u1) (get passed-inspections record)),
          failed-inspections: (if passed (get failed-inspections record) (+ (get failed-inspections record) u1))
        })
      )
      (map-insert inspector-records
        { inspector: inspector }
        {
          total-inspections: u1,
          passed-inspections: (if passed u1 u0),
          failed-inspections: (if passed u0 u1),
          reputation-score: u0
        }
      )
    )
  )
)
