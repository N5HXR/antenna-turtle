#lang racket/base

(require rackunit
         racket/list
         racket/port
         racket/string
         "../antenna-turtle/private/core.rkt"
         "../antenna-turtle/private/material.rkt"
         "../antenna-turtle/private/model-shake.rkt"
         "../antenna-turtle/private/model-shake-nec2c.rkt"
         "../antenna-turtle/private/model-shake-view.rkt"
         "../antenna-turtle/private/model-scene-snapshot.rkt"
         "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/export-nec2c.rkt"
         "../antenna-turtle/private/wire-lumped.rkt"
         "../antenna-turtle/private/wire-network.rkt")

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

(test-case "omitting a seed generates and prominently records a replay seed"
  (define audit #f)
  (define output
    (with-output-to-string
      (lambda ()
        (set! audit
              (run-model-shake
               'synthetic #:measure (synthetic-measure) #:variants 1)))))
  (define seed (model-shake-audit-seed audit))
  (check-true (exact-positive-integer? seed))
  (check-regexp-match
   (regexp (format "Model Shaker seed: ~a .*replay with #:seed ~a" seed seed))
   output)
  (check-equal?
   (hash-ref (optimization-experiment-metadata
              (model-shake-audit-experiment audit))
             'seed)
   seed))

(test-case "an explicit seed remains unchanged and reproducible"
  (define output
    (with-output-to-string
      (lambda ()
        (run-model-shake
         'synthetic #:measure (synthetic-measure)
         #:variants 1 #:seed 271828))))
  (check-regexp-match #rx"Model Shaker seed: 271828" output)
  (check-false (regexp-match? #rx"generated" output)))

(test-case "easy model-shake form defers its measurement expression"
  (reset-model!)
  (call-with-wire (lambda () (forward 1)))
  (define evaluations 0)
  (define installed-edge-counts '())
  (define audit
    (model-shake
     'synthetic
     #:variants 2
     #:degree 0
     #:seed 2026
     #:silent? #t
     #:measure
     (begin
       (set! evaluations (add1 evaluations))
       (set! installed-edge-counts
             (cons (length (model-edges)) installed-edge-counts))
       (measurements (metric 'observation evaluations)))))
  (check-equal? evaluations 3)
  (check-equal? installed-edge-counts '(1 1 1))
  (check-equal?
   (map (lambda (trial)
          (metric-value (trial-measurements trial) 'observation))
        (model-shake-audit-attempts audit))
   '(1 2 3)))

(test-case "explicit color mode colorizes live shaker output"
  (define output
    (with-output-to-string
      (lambda ()
        (run-model-shake
         'synthetic #:measure (synthetic-measure)
         #:variants 1 #:seed 7 #:color? #t))))
  (check-true (string-contains? output "\u001b[36mshake"))
  (check-true (string-contains? output "\u001b[97m101")))

(test-case "model shaker summarizes arbitrary metrics and failure classes"
  (define audit
    (run-model-shake
     'synthetic #:measure (synthetic-measure #:fail-index 2)
     #:variants 3 #:attempt-limit 6 #:seed 1729 #:silent? #t))
  (define summary (summarize-model-shake audit))
  (check-equal? (model-shake-summary-successful-variants summary) 3)
  (check-equal? (model-shake-summary-variant-attempts summary) 4)
  (check-equal? (model-shake-summary-total-attempts summary) 5)
  (check-equal? (model-shake-summary-failed-attempts summary) 1)
  (check-equal? (hash-ref (model-shake-summary-failure-counts summary)
                          'measurement-failure)
                1)
  (define quality
    (findf (lambda (entry)
             (eq? 'quality (model-shake-metric-summary-name entry)))
           (model-shake-summary-metrics summary)))
  (check-equal? (model-shake-metric-summary-baseline quality) 100)
  (check-equal? (model-shake-metric-summary-median quality) 103)
  (check-equal? (model-shake-metric-summary-minimum quality) 101)
  (check-equal? (model-shake-metric-summary-maximum quality) 104)
  (check-equal?
   (model-shake-metric-summary-maximum-baseline-deviation quality) 4)
  (define report
    (with-output-to-string
      (lambda () (model-shake-report audit #:metrics '(quality)))))
  (check-regexp-match
   #rx"Variants: 3/3 succeeded in 4 variant attempts; 5 total attempts"
   report)
  (check-regexp-match #rx"measurement-failure=1" report)
  (check-regexp-match #rx"quality.*100.*103.*101.*104" report)
  (check-equal?
   (map (lambda (entry) (hash-ref entry 'index))
        (model-shake-metric-data audit 'quality))
   '(0 1 3 4)))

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
   #:degree 0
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

(test-case "NEC2C plans refine globally while retaining legal feed parity"
  (reset-model!)
  (maximum-segment-length 0.2)
  (call-with-wire
   (lambda ()
     (mark-feed (make-feed-spec 'center "driven" 1.0 0.0))
     (forward 1)))
  (call-with-wire (lambda () (turn-z 90) (forward 1)))
  (define wires (model-scene-snapshot-ref (capture-model-scene) 'wires))
  (define plan
    (make-nec2c-shake-plan wires 99 1 '(2.0 2.0)))
  (define entries (model-shake-nec2c-plan-edge-plans plan))
  (check-equal? (model-shake-nec2c-plan-factor plan) 2.0)
  (check-equal?
   (map model-shake-nec2c-edge-plan-baseline-count entries) '(5 5))
  ;; The centered feed must remain on the middle segment, so the even 10
  ;; segment upper bound is adjusted down to the nearest legal odd count.
  (check-equal?
   (map model-shake-nec2c-edge-plan-realized-count entries) '(9 10))
  (define installed (apply-nec2c-shake-plan wires plan))
  (check-equal?
   (for/list ([edge (in-list
                     (antenna-model-edges
                      (wire-scene-snapshot->antenna-model installed)))])
     (nec2c-edge-segment-count
      edge (or (wire-edge-maximum-segment-length edge)
               (maximum-segment-length))))
   '(9 10)))

(test-case "NEC2C segmentation plans are seed reproducible and index distinct"
  (reset-model!)
  (maximum-segment-length 0.1)
  (call-with-wire (lambda () (forward 1)))
  (define wires (model-scene-snapshot-ref (capture-model-scene) 'wires))
  (define plan-1a (make-nec2c-shake-plan wires 1729 1 '(1.0 2.0)))
  (define plan-1b (make-nec2c-shake-plan wires 1729 1 '(1.0 2.0)))
  (define plan-2 (make-nec2c-shake-plan wires 1729 2 '(1.0 2.0)))
  (check-equal? plan-1a plan-1b)
  (check-not-equal? (model-shake-nec2c-plan-factor plan-1a)
                    (model-shake-nec2c-plan-factor plan-2)))

(test-case "NEC2C custom callbacks see their exact installed segment plan"
  (reset-model!)
  (maximum-segment-length 0.2)
  (call-with-wire
   (lambda ()
     (mark-feed (make-feed-spec 'center "driven" 1.0 0.0))
     (forward 1)))
  (define observed '())
  (define audit
    (run-model-shake
     'nec2c
     #:measure
     (lambda (variant)
       (define edge (first (model-edges)))
       (define count
         (nec2c-edge-segment-count
          edge (or (wire-edge-maximum-segment-length edge)
                   (maximum-segment-length))))
       (set! observed (append observed (list count)))
       (measurements (metric 'segments count)))
     #:degree 0
     #:segment-count-range '(2.0 2.0)
     #:variants 1
     #:silent? #t))
  (check-equal? observed '(5 9))
  (define variant (first (model-shake-audit-successful-variants audit)))
  (check-true (model-shake-nec2c-plan?
               (model-shake-variant-engine-plan variant)))
  (check-equal?
   (metric-value (trial-measurements
                  (first (model-shake-audit-variant-trials audit)))
                 'segments)
   9))

(test-case "bowed lumped-element variants retain their attachment and export"
  (reset-model!)
  (maximum-segment-length 0.1)
  (call-with-wire
   (lambda ()
     (mark-feed (make-feed-spec 'center "driven"))
     (forward 0.5)
     (add-lumped-element-declaration
      'forward #:name 'load #:resistance 50 #:gap 0.01)
     (forward 0.5)))
  (define saw-bowed-variant? #f)
  (run-model-shake
   'nec2c #:variants 1 #:degree 0.01 #:seed 1729 #:silent? #t
   #:measure
   (lambda (variant)
     (define deck
       (with-output-to-string
         (lambda () (write-nec2c-deck (current-output-port)))))
     (check-regexp-match #rx"(?m:^LD )" deck)
     (check-equal? (length (model-wire-lumped-elements)) 1)
     (unless (model-shake-variant-baseline? variant)
       (set! saw-bowed-variant? (> (length (model-edges)) 2)))
     (measurements (metric 'quality 1))))
  (check-true saw-bowed-variant?))

(test-case "network snapshots rebind ports and TL/NT declarations"
  (reset-model!)
  (maximum-segment-length 0.05)
  (define input
    (add-wire-port-declaration
     'forward #:name 'input #:gap 0.02 #:feed-name "driven"))
  (forward 0.5)
  (define output
    (add-wire-port-declaration 'forward #:name 'output #:gap 0.02))
  (add-transmission-line-declaration
   #:name 'line #:input input #:output output
   #:impedance 50 #:physical-length 0.5 #:velocity-factor 0.66)
  (add-y-network-declaration
   #:name 'network #:input input #:output output
   #:y11 0.02 #:y12 -0.01 #:y22 0.02)
  (define saw-variant? #f)
  (run-model-shake
   'nec2c #:variants 1 #:degree 0.01 #:seed 99 #:silent? #t
   #:measure
   (lambda (variant)
     (define ports (model-wire-ports))
     (define line (first (model-wire-transmission-lines)))
     (define network (first (model-wire-y-networks)))
     (check-not-false (memq (wire-transmission-line-input-port line) ports))
     (check-not-false (memq (wire-transmission-line-output-port line) ports))
     (check-not-false (memq (wire-y-network-input-port network) ports))
     (check-not-false (memq (wire-y-network-output-port network) ports))
     (for ([port (in-list ports)])
       (check-not-false
        (memq (wire-port-declaration-edge port) (model-edges))))
     (define deck
       (with-output-to-string
         (lambda () (write-nec2c-deck (current-output-port)))))
     (check-regexp-match #rx"(?m:^TL )" deck)
     (check-regexp-match #rx"(?m:^NT )" deck)
     (unless (model-shake-variant-baseline? variant) (set! saw-variant? #t))
     (measurements (metric 'quality 1))))
  (check-true saw-variant?))
