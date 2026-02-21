;; title: brewery_batch_quality_control
;; version: 1.0.0
;; summary: Smart contract for Brewery Batch Quality Control

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-BATCH-NOT-FOUND u404)
(define-constant ERR-INVALID-SCORE u400)
(define-constant ERR-BATCH-LOCKED u409)

(define-data-var batch-counter uint u0)
(define-data-var quality-threshold uint u70)

(define-map batches
  { batch-id: uint }
  {
    brewer: principal,
    beer-type: (string-ascii 50),
    created-at: uint,
    abv: uint,
    ibu: uint,
    quality-score: uint,
    status: (string-ascii 20),
    locked: bool
  }
)

(define-map quality-tests
  { batch-id: uint, test-number: uint }
  {
    test-type: (string-ascii 30),
    result: (string-ascii 100),
    timestamp: uint,
    tester: principal
  }
)

(define-public (create-batch (beer-type (string-ascii 50)) (abv uint) (ibu uint))
  (let ((new-id (+ (var-get batch-counter) u1)))
    (map-set batches
      { batch-id: new-id }
      {
        brewer: tx-sender,
        beer-type: beer-type,
        created-at: burn-block-height,
        abv: abv,
        ibu: ibu,
        quality-score: u0,
        status: "pending",
        locked: false
      }
    )
    (var-set batch-counter new-id)
    (ok new-id)
  )
)

(define-public (submit-quality-score (batch-id uint) (score uint))
  (let ((batch (map-get? batches { batch-id: batch-id })))
    (if (is-none batch)
      (err ERR-BATCH-NOT-FOUND)
      (if (or (> score u100) (< score u0))
        (err ERR-INVALID-SCORE)
        (if (get locked (unwrap-panic batch))
          (err ERR-BATCH-LOCKED)
          (let ((current-batch (unwrap-panic batch)))
            (map-set batches
              { batch-id: batch-id }
              {
                brewer: (get brewer current-batch),
                beer-type: (get beer-type current-batch),
                created-at: (get created-at current-batch),
                abv: (get abv current-batch),
                ibu: (get ibu current-batch),
                quality-score: score,
                status: (get status current-batch),
                locked: (get locked current-batch)
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (add-quality-test (batch-id uint) (test-type (string-ascii 30)) (result (string-ascii 100)))
  (let ((batch (map-get? batches { batch-id: batch-id })) (test-num (+ batch-id u1)))
    (if (is-none batch)
      (err ERR-BATCH-NOT-FOUND)
      (begin
        (map-set quality-tests
          { batch-id: batch-id, test-number: test-num }
          {
            test-type: test-type,
            result: result,
            timestamp: burn-block-height,
            tester: tx-sender
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (finalize-batch (batch-id uint))
  (let ((batch (map-get? batches { batch-id: batch-id })))
    (if (is-none batch)
      (err ERR-BATCH-NOT-FOUND)
      (if (not (is-eq (get brewer (unwrap-panic batch)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((score (get quality-score (unwrap-panic batch))) (current-batch (unwrap-panic batch)))
          (if (>= score (var-get quality-threshold))
            (begin
              (map-set batches
                { batch-id: batch-id }
                {
                  brewer: (get brewer current-batch),
                  beer-type: (get beer-type current-batch),
                  created-at: (get created-at current-batch),
                  abv: (get abv current-batch),
                  ibu: (get ibu current-batch),
                  quality-score: (get quality-score current-batch),
                  status: "approved",
                  locked: true
                }
              )
              (ok "approved")
            )
            (begin
              (map-set batches
                { batch-id: batch-id }
                {
                  brewer: (get brewer current-batch),
                  beer-type: (get beer-type current-batch),
                  created-at: (get created-at current-batch),
                  abv: (get abv current-batch),
                  ibu: (get ibu current-batch),
                  quality-score: (get quality-score current-batch),
                  status: "rejected",
                  locked: true
                }
              )
              (ok "rejected")
            )
          )
        )
      )
    )
  )
)

(define-read-only (get-batch (batch-id uint))
  (map-get? batches { batch-id: batch-id })
)

(define-read-only (get-quality-test (batch-id uint) (test-number uint))
  (map-get? quality-tests { batch-id: batch-id, test-number: test-number })
)

(define-read-only (is-batch-approved (batch-id uint))
  (let ((batch (map-get? batches { batch-id: batch-id })))
    (if (is-none batch)
      (err ERR-BATCH-NOT-FOUND)
      (ok (is-eq (get status (unwrap-panic batch)) "approved"))
    )
  )
)
