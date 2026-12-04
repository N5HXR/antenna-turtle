#lang racket/base

(require rackunit
         racket/list
         racket/port
         "../antenna-turtle/private/core.rkt"
         "../antenna-turtle/private/material.rkt"
         "../antenna-turtle/private/model-shake.rkt"
         "../antenna-turtle/private/model-scene-snapshot.rkt"
         "../antenna-turtle/private/optimization-experiment.rkt")

(define test-insulation
  (make-dielectric #:name 'test-insulation #:relative-permittivity 2.1))

(define (build-snapshot-fixture!)
  (reset-model!)
  (wire-diameter 0.002)
  (call-with-conductivity
   5.8e7
   (lambda ()
     (call-with-wire-coating
      test-insulation 0.003
      (lambda ()
        (call-with-maximum-segment-length
         0.01
         (lambda ()
           (call-with-wire-path-mark
            'boom
            (lambda ()
              (call-with-wire
               (lambda ()
                 (mark-feed (make-feed-spec 'center "driven" 1.0 0.0))
                 (forward 1)))))))))))
  ;; A second edge begins at the first edge's endpoint, producing a shared
  ;; authored junction that must remain object-identical in the clone.
  (call-with-wire (lambda () (turn-z 90) (forward 0.25)))
  (void))

(define (synthetic-measure #:fail-index [fail-index #f])
  (lambda (variant)
    (define index (model-shake-variant-index variant))
    (when (and fail-index (= index fail-index))
      (error 'synthetic-measure "rejected prototype variant ~a" index))
    (measurements
     (metric 'quality (+ 100 index))
     (metric-unavailable 'optional #:reason "not requested in synthetic test")
     (attachment 'variant-index index))))

(define (variant-plan-key variant)
  (list (model-shake-variant-index variant)
        (model-shake-variant-baseline? variant)
        (model-shake-variant-physical-plan variant)
        (model-shake-variant-engine-plan variant)))

(test-case "model shaker records baseline, failures, and requested successes"
  (define audit
    (run-model-shake
     'synthetic
     #:measure (synthetic-measure #:fail-index 2)
     #:variants 3
     #:attempt-limit 6
     #:seed 314159
     #:silent? #t))
  (check-true (model-shake-audit? audit))
  (check-equal? (trial-status (model-shake-audit-baseline-trial audit))
                'succeeded)
  (check-equal? (length (model-shake-audit-variant-trials audit)) 4)
  (check-equal? (length (model-shake-audit-successful-variants audit)) 3)
  (check-equal? (length (model-shake-audit-failed-attempts audit)) 1)
  (check-equal?
   (map model-shake-variant-index
        (model-shake-audit-successful-variants audit))
   '(1 3 4))
  (define first-result
    (trial-measurements (first (model-shake-audit-variant-trials audit))))
  (check-equal? (metric-value first-result 'quality) 101)
  (check-false (metric-available? first-result 'optional))
  (define provenance
    (hash-ref
     (trial-metadata (first (model-shake-audit-variant-trials audit)))
     'proposal-provenance))
  (check-true
   (model-shake-physical-plan? (hash-ref provenance 'physical-plan))))

(test-case "variant plans are independent of earlier trial failure"
  (define failed-run
    (run-model-shake
     'synthetic #:measure (synthetic-measure #:fail-index 2)
     #:variants 3 #:attempt-limit 6 #:seed 1729 #:silent? #t))
  (define clean-run
    (run-model-shake
     'synthetic #:measure (synthetic-measure)
     #:variants 3 #:attempt-limit 6 #:seed 1729 #:silent? #t))
  (define failed-plan-3
    (findf (lambda (variant) (= (model-shake-variant-index variant) 3))
           (model-shake-audit-variants failed-run)))
  (define clean-plan-3
    (findf (lambda (variant) (= (model-shake-variant-index variant) 3))
           (model-shake-audit-variants clean-run)))
  (check-equal? (variant-plan-key failed-plan-3)
                (variant-plan-key clean-plan-3)))

(test-case "silent mode suppresses progress output"
  (define output
    (with-output-to-string
      (lambda ()
        (run-model-shake
         'synthetic #:measure (synthetic-measure)
         #:variants 1 #:seed 7 #:silent? #t))))
  (check-equal? output ""))

(test-case "ordinary mode prints baseline and variant measurements"
  (define output
    (with-output-to-string
      (lambda ()
        (run-model-shake
         'synthetic #:measure (synthetic-measure)
         #:variants 1 #:seed 7))))
  (check-regexp-match #rx"\\[shake baseline\\].*quality=100" output)
  (check-regexp-match #rx"\\[shake variant 1\\].*quality=101" output))

(test-case "wire snapshot preserves graph identity and edge metadata"
  (build-snapshot-fixture!)
  (define original (current-antenna-model))
  (define snapshot (capture-model-scene))
  (define frozen
    (wire-scene-snapshot->antenna-model
     (model-scene-snapshot-ref snapshot 'wires)))
  (check-false (eq? original frozen))
  (define edges (antenna-model-edges frozen))
  (check-eq? (wire-edge-end (first edges))
             (wire-edge-start (second edges)))
  (define first-edge (first edges))
  (check-equal? (wire-edge-id first-edge)
                (wire-edge-id (first (antenna-model-edges original))))
  (check-equal? (wire-edge-feed-name first-edge) "driven")
  (check-equal? (wire-edge-conductivity first-edge) 5.8e7)
  (check-equal? (wire-coating-spec-outside-diameter
                 (wire-edge-coating first-edge))
                0.003)
  (check-equal? (wire-edge-maximum-segment-length first-edge) 0.01)
  (check-equal? (wire-edge-path-marks first-edge) '(boom)))

(test-case "snapshot installation is isolated and always restores authored scene"
  (build-snapshot-fixture!)
  (define authored (current-antenna-model))
  (define authored-first-point
    (vertex-point (wire-edge-start (first (antenna-model-edges authored)))))
  (define snapshot (capture-model-scene))
  (define shifted
    (model-scene-snapshot-update
     snapshot 'wires
     (lambda (wires)
       (transform-wire-scene-snapshot
        wires
        (lambda (point)
          (point3 (+ 10 (point3-x point))
                  (point3-y point)
                  (point3-z point)))))))
  (check-equal?
   (call-with-model-scene-snapshot
    shifted
    (lambda ()
      (define installed (current-antenna-model))
      (check-false (eq? installed authored))
      (point3-x
       (vertex-point
        (wire-edge-start (first (antenna-model-edges installed)))))))
   (+ 10 (point3-x authored-first-point)))
  (check-eq? (current-antenna-model) authored)
  (with-handlers ([exn:fail? void])
    (call-with-model-scene-snapshot
     shifted (lambda () (error 'snapshot-test "deliberate failure"))))
  (check-eq? (current-antenna-model) authored)
  (check-equal?
   (vertex-point (wire-edge-start (first (antenna-model-edges authored))))
   authored-first-point))

(test-case "run-model-shake isolates callback mutations and restores exact model"
  (build-snapshot-fixture!)
  (define authored (current-antenna-model))
  (define observed-counts '())
  (run-model-shake
   'synthetic
   #:variants 2
   #:silent? #t
   #:measure
   (lambda (variant)
     (set! observed-counts
           (append observed-counts (list (length (model-edges)))))
     (clear-wires)
     (when (= (model-shake-variant-index variant) 1)
       (error 'isolated-measure "deliberate rejection"))
     (measurements (metric 'quality 1))))
  (check-equal? observed-counts '(2 2 2 2))
  (check-eq? (current-antenna-model) authored)
  (check-equal? (length (model-edges)) 2))

(test-case "active unsupported scene providers fail before measurement"
  (build-snapshot-fixture!)
  (define unsupported-active? (make-parameter #t))
  (register-model-scene-provider!
   (model-scene-provider
    'test-unsupported-feature
    unsupported-active?
    (lambda () 'present)
    (lambda (_state thunk) (thunk))
    #f))
  (define measured? #f)
  (check-exn
   #rx"test-unsupported-feature"
   (lambda ()
     (run-model-shake
      'synthetic #:variants 1 #:silent? #t
      #:measure
      (lambda (_variant)
        (set! measured? #t)
        (measurements (metric 'quality 1))))))
  (check-false measured?)
  ;; Leave the sentinel registered but inactive so later tests and interactive
  ;; use in this process are unaffected.
  (unsupported-active? #f))

(test-case "variant callback sees the planned displaced geometry"
  (reset-model!)
  (call-with-wire (lambda () (forward 1)))
  (define authored (current-antenna-model))
  (define checked-variant? #f)
  (run-model-shake
   'synthetic #:variants 1 #:seed 2026 #:degree 0.05 #:silent? #t
   #:measure
   (lambda (variant)
     (unless (model-shake-variant-baseline? variant)
       (define entry
         (first
          (model-shake-physical-plan-vertex-offsets
           (model-shake-variant-physical-plan variant))))
       (define installed-point (vertex-point (first (model-vertices))))
       (define baseline-point (model-shake-vertex-offset-baseline-point entry))
       (define offset (model-shake-vertex-offset-offset entry))
       (check-equal?
        installed-point
        (point3 (+ (point3-x baseline-point) (point3-x offset))
                (+ (point3-y baseline-point) (point3-y offset))
                (+ (point3-z baseline-point) (point3-z offset))))
       (set! checked-variant? #t))
     (measurements (metric 'quality 1))))
  (check-true checked-variant?)
  (check-eq? (current-antenna-model) authored))
