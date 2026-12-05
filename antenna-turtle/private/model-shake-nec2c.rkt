#lang racket/base

(require racket/list
         racket/math
         "core.rkt"
         "export-nec2c.rkt"
         "measurement-network.rkt"
         "measurement-power.rkt"
         "measurement-radiation.rkt"
         "model-shake-failure.rkt"
         "model-scene-snapshot.rkt"
         "nec2c.rkt"
         "optimization-experiment.rkt"
         "wire-network.rkt")

(provide
 (struct-out model-shake-nec2c-edge-plan)
 (struct-out model-shake-nec2c-plan)
 make-nec2c-shake-plan
 apply-nec2c-shake-plan
 nec2c-shake-measurement)

;; The edge plan records counts, rather than a floating maximum length, because
;; counts are the numerical experiment.  Installation derives a local maximum
;; length from the already physically-shaken edge and verifies the exporter
;; reaches the recorded legal count.
(struct model-shake-nec2c-edge-plan
  (edge-id baseline-count realized-count)
  #:transparent)
(struct model-shake-nec2c-plan
  (factor edge-plans)
  #:transparent)

(define maximum-u64 #xFFFFFFFFFFFFFFFF)

(define (deterministic-string-hash text)
  (for/fold ([value #xCBF29CE484222325])
            ([byte (in-bytes (string->bytes/utf-8 text))])
    (bitwise-and
     maximum-u64
     (* (bitwise-xor value byte) #x100000001B3))))

(define (deterministic-unit seed index)
  (/ (deterministic-string-hash
      (format "model-shake-nec2c-v1|~a|~a|segmentation" seed index))
     (+ maximum-u64 1.0)))

(define (validate-count-range who count-range)
  (unless (and (list? count-range)
               (= (length count-range) 2)
               (andmap (lambda (value)
                         (and (real? value) (rational? value)))
                       count-range)
               (<= 1 (first count-range) (second count-range) 2))
    (raise-argument-error
     who "(list/c finite-real-in-[1,2] finite-real-in-[minimum,2])"
     count-range)))

(define (legal-refined-count edge baseline factor)
  (cond
    ;; NEC ports have an exporter-owned one-segment fixture and cannot be
    ;; subdivided by changing edge-local policy.
    [(wire-port-edge? edge) baseline]
    [else
     (define maximum (* 2 baseline))
     (define wanted
       (min maximum
            (max baseline
                 (inexact->exact (ceiling (* baseline factor))))))
     (if (and (eq? (wire-edge-feed-location edge) 'center)
              (even? wanted))
         (if (< wanted maximum) (add1 wanted) (sub1 wanted))
         wanted)]))

(define (make-nec2c-shake-plan wires seed index count-range
                                #:baseline? [baseline? #f]
                                #:minimum-two-segment-edges
                                [minimum-two-segment-edges '()])
  (unless (wire-scene-snapshot? wires)
    (raise-argument-error
     'make-nec2c-shake-plan "wire-scene-snapshot?" wires))
  (unless (exact-integer? seed)
    (raise-argument-error 'make-nec2c-shake-plan "exact-integer?" seed))
  (unless (exact-nonnegative-integer? index)
    (raise-argument-error
     'make-nec2c-shake-plan "exact-nonnegative-integer?" index))
  (validate-count-range 'make-nec2c-shake-plan count-range)
  (define factor
    (if baseline?
        1.0
        (+ (first count-range)
           (* (- (second count-range) (first count-range))
              (deterministic-unit seed index)))))
  (define model (wire-scene-snapshot->antenna-model wires))
  (model-shake-nec2c-plan
   factor
   (for/list ([edge (in-list (antenna-model-edges model))])
     (define baseline-count
       (nec2c-edge-segment-count
        edge (or (wire-edge-maximum-segment-length edge)
                 (maximum-segment-length))))
     (define realized
       (if baseline?
           baseline-count
           (legal-refined-count edge baseline-count factor)))
     (model-shake-nec2c-edge-plan
      (wire-edge-id edge)
      baseline-count
      (if (member (wire-edge-id edge) minimum-two-segment-edges)
          (max 2 realized)
          realized)))))

(define (edge-local-length-for-count edge count)
  ;; Asking for a ratio just below COUNT makes ceiling return COUNT without
  ;; relying on an exact floating division landing on an integer boundary.
  (/ (edge-length edge) (- count 1/4)))

(define (apply-nec2c-shake-plan wires plan)
  (unless (wire-scene-snapshot? wires)
    (raise-argument-error
     'apply-nec2c-shake-plan "wire-scene-snapshot?" wires))
  (unless (model-shake-nec2c-plan? plan)
    (raise-argument-error
     'apply-nec2c-shake-plan "model-shake-nec2c-plan?" plan))
  (define model
    (clone-antenna-model (wire-scene-snapshot->antenna-model wires)))
  (define plans-by-id
    (for/hash ([entry (in-list (model-shake-nec2c-plan-edge-plans plan))])
      (values (model-shake-nec2c-edge-plan-edge-id entry) entry)))
  (define groups
    (for/fold ([result (hash)]) ([edge (in-list (antenna-model-edges model))])
      (define authored-id
        (wire-edge-provenance-authored-id (wire-edge-provenance-of edge)))
      (hash-update result authored-id
                   (lambda (existing) (append existing (list edge))) '())))
  (define (allocate-counts edges target)
    (unless (>= target (length edges))
      (raise-arguments-error
       'apply-nec2c-shake-plan
       "planned segment count cannot represent the bowed wire path"
       "authored edge" (wire-edge-provenance-authored-id
                         (wire-edge-provenance-of (first edges)))
       "path parts" (length edges)
       "planned count" target))
    (let loop ([counts (make-list (length edges) 1)]
               [remaining (- target (length edges))])
      (if (zero? remaining)
          counts
          (let* ([scores
                  (for/list ([edge (in-list edges)] [count (in-list counts)])
                    (/ (edge-length edge) count))]
                 [winner
                  (for/fold ([best 0]) ([score (in-list (rest scores))]
                                        [index (in-naturals 1)])
                    (if (> score (list-ref scores best)) index best))])
            (loop
             (for/list ([count (in-list counts)] [index (in-naturals)])
               (if (= index winner) (add1 count) count))
             (sub1 remaining))))))
  (for ([(authored-id edges) (in-hash groups)])
    (define entry
      (hash-ref
       plans-by-id authored-id
       (lambda ()
         (raise-arguments-error
          'apply-nec2c-shake-plan
          "plan does not describe an installed authored edge"
          "authored edge id" authored-id))))
    (define target (model-shake-nec2c-edge-plan-realized-count entry))
    (define ordered
      (sort edges < #:key
            (lambda (edge)
              (wire-edge-provenance-part-index
               (wire-edge-provenance-of edge)))))
    (define counts (allocate-counts ordered target))
    (for ([edge (in-list ordered)] [count (in-list counts)])
      (set-wire-edge-maximum-segment-length!
       edge (edge-local-length-for-count edge count)))
    (define realized
      (for/sum ([edge (in-list ordered)])
        (nec2c-edge-segment-count
         edge (or (wire-edge-maximum-segment-length edge)
                  (maximum-segment-length)))))
    (unless (= realized target)
      (raise-arguments-error
       'apply-nec2c-shake-plan
       "could not realize the planned legal NEC2C segment count"
       "authored edge id" authored-id
       "planned count" target
       "realized count" realized)))
  (wire-scene-snapshot
   (antenna-model-vertices model)
   (antenna-model-edges model)))

(define (available-metric name value #:units [units #f])
  (if (real? value)
      (if units (metric name value #:units units) (metric name value))
      (metric-unavailable name #:reason "NEC2C did not provide this quantity")))

(define (db-power value)
  (* 10.0 (/ (log value) (log 10.0))))

(define (nec2c-shake-measurement frequency
                                  #:theta-step [theta-step 5]
                                  #:phi-step [phi-step 5])
  (define pattern
    (with-handlers ([exn:fail:nec2c?
                     (lambda (error)
                       (raise-model-shake-failure 'solver-failure error))]
                    [exn:fail?
                     (lambda (error)
                       (raise-model-shake-failure 'export-failure error))])
      (nec2c-radiation-grid
       #:frequency frequency #:theta-step theta-step #:phi-step phi-step)))
  (define diagnostics (nec2c-pattern-grid-diagnostics pattern))
  (define feeds (nec2c-diagnostics-feedpoints diagnostics))
  (unless (= (length feeds) 1)
    (raise-arguments-error
     'nec2c-shake-measurement
     "the standard audit measurement requires exactly one feed"
     "feeds" (length feeds)))
  (define feed (first feeds))
  (define impedance (nec2c-feedpoint-sample-impedance feed))
  (define admittance (nec2c-feedpoint-sample-admittance feed))
  (define reflection
    (impedance->reflection-coefficient impedance (model-impedance)))
  (define mismatch-efficiency
    (reflection-mismatch-efficiency reflection))
  (define gain (maximum-gain pattern))
  (define power (analyze-power pattern))
  (measurements
   (metric 'gain gain #:units 'dBi)
   (available-metric
    'realized-gain
    (and (positive? mismatch-efficiency)
         (+ gain (db-power mismatch-efficiency)))
    #:units 'dBi)
   (metric 'front-to-back (front-to-back-ratio pattern) #:units 'dB)
   (metric 'front-to-side (front-to-side-ratio pattern) #:units 'dB)
   (metric 'return-loss (impedance->return-loss impedance) #:units 'dB)
   (metric 'vswr (impedance->vswr impedance))
   (metric 'resistance (real-part impedance) #:units 'ohms)
   (metric 'reactance (imag-part impedance) #:units 'ohms)
   (metric 'impedance-magnitude (magnitude impedance) #:units 'ohms)
   (metric 'conductance (real-part admittance) #:units 'siemens)
   (metric 'susceptance (imag-part admittance) #:units 'siemens)
   (metric 'admittance-magnitude (magnitude admittance) #:units 'siemens)
   (available-metric 'average-gain-test
                     (power-metrics-radiation-efficiency power))
   (available-metric 'input-power
                     (power-metrics-accepted-power-w power) #:units 'watts)
   (available-metric 'radiated-power
                     (power-metrics-air-radiated-power-w power) #:units 'watts)
   (available-metric 'structure-loss
                     (power-metrics-structure-loss-w power) #:units 'watts)
   (available-metric 'network-loss
                     (power-metrics-network-loss-w power) #:units 'watts)
   (available-metric 'power-closure-error
                     (power-metrics-residual-loss-w power) #:units 'watts)
   (attachment 'result pattern)
   (attachment 'pattern pattern)
   (attachment 'run (nec2c-pattern-grid-run pattern))
   (attachment 'diagnostics diagnostics)
   (attachment 'power power)))
