#lang racket

(require rackunit
         "../antenna-turtle/private/optimization-experiment.rkt")

(define space
  (make-parameter-space
   (list (continuous-parameter 'width 0.25 0.40 #:units 'm)
         (integer-parameter 'segments 11 31)
         (choice-parameter 'wire-type '(copper aluminum)))))

(test-case "mixed parameter spaces validate immutable candidates"
  (define candidate
    (make-candidate
     space
     '((segments . 21) (wire-type . copper) (width . 0.33))))
  (check-true (candidate? candidate))
  (check-equal? (candidate-ref candidate 'width) 0.33)
  (check-equal? (candidate->alist candidate)
                '((width . 0.33) (segments . 21) (wire-type . copper)))
  (check-exn exn:fail?
             (lambda ()
               (make-candidate
                space
                '((width . 0.8) (segments . 21) (wire-type . copper)))))
  (check-exn exn:fail?
             (lambda ()
               (make-candidate
                space
                '((width . 0.3) (segments . 21)
                  (wire-type . copper) (extra . 1))))))

(test-case "measurements retain custom metrics and arbitrary attachments"
  (define pattern (vector 'opaque 'pattern 'value))
  (define result
    (measurements
     (metric 'gain 6.1 #:units 'dBi #:description "peak gain")
     (metric 'hood-current-rms 0.018 #:units 'A/m)
     (metric-unavailable
      'front-to-back #:reason "rear direction absent from pattern")
     (attachment 'radiation-pattern pattern)))
  (check-equal? (metric-value result 'gain) 6.1)
  (check-equal? (metric-units (metric-ref result 'gain)) 'dBi)
  (check-false (metric-available? result 'front-to-back))
  (check-equal? (metric-value result 'front-to-back #f) #f)
  (check-eq? (attachment-value (attachment-ref result 'radiation-pattern))
             pattern)
  (check-exn exn:fail?
             (lambda () (metric-value result 'front-to-back)))
  (check-exn exn:fail?
             (lambda ()
               (measurements (metric 'gain 1) (metric 'gain 2)))))

(test-case "proposals remain distinct from authoritative trials"
  (define candidate
    (make-candidate
     space
     #hasheq((width . 0.31) (segments . 19) (wire-type . aluminum))))
  (define proposal
    (make-proposal
     candidate
     #:provenance 'manual
     #:predictions (measurements (metric 'gain 5.5))
     #:uncertainty 0.4
     #:acquisition 1.2))
  (define trial
    (make-trial
     candidate
     #:status 'succeeded
     #:measurements (measurements (metric 'gain 5.2))))
  (check-true (proposal? proposal))
  (check-true (trial? trial))
  (check-equal? (metric-value (proposal-predictions proposal) 'gain) 5.5)
  (check-equal? (proposal-uncertainty proposal) 0.4)
  (check-equal? (proposal-acquisition proposal) 1.2)
  (check-equal? (metric-value (trial-measurements trial) 'gain) 5.2)
  (check-false (equal? (proposal-id proposal) (trial-id trial))))

(test-case "memory experiments retain successes failures and cohorts"
  (define store (make-memory-experiment-store))
  (define experiment
    (make-optimization-experiment "foundation acceptance" space #:store store))
  (define stage (experiment-add-stage! experiment 'manual-sample))

  (define (candidate width)
    (make-candidate
     space
     `((width . ,width) (segments . 21) (wire-type . copper))))

  (define successful
    (make-trial
     (candidate 0.30)
     #:status 'succeeded
     #:stage-id (optimization-stage-id stage)
     #:measurements
     (measurements
      (metric 'gain 5.8 #:units 'dBi)
      (metric-unavailable 'front-to-back #:reason "not sampled")
      (attachment 'solver-result (box 'opaque)))))
  (define failed
    (make-trial
     (candidate 0.32)
     #:status 'failed
     #:stage-id (optimization-stage-id stage)
     #:failure
     (make-trial-failure 'measure "solver exited" #:details '(status 1))))
  (define interrupted
    (make-trial
     (candidate 0.34)
     #:status 'interrupted
     #:stage-id (optimization-stage-id stage)))
  (define second-success
    (make-trial
     (candidate 0.36)
     #:status 'succeeded
     #:stage-id (optimization-stage-id stage)
     #:measurements (measurements (metric 'gain 6.2 #:units 'dBi))))

  (for ([trial (in-list (list successful failed interrupted second-success))])
    (experiment-record-trial! experiment trial))

  (check-equal? (length (experiment-trials experiment)) 4)
  (check-equal? (map trial-id (experiment-failures experiment))
                (list (trial-id failed)))
  (check-equal? (length (experiment-stages experiment)) 1)

  (define all (experiment-select experiment #:name 'all))
  (define succeeded (cohort-succeeded all))
  (define ordered
    (cohort-sort
     succeeded
     #:by (lambda (trial)
            (metric-value (trial-measurements trial) 'gain))
     #:less-than? >
     #:name 'gain-order))
  (define winner (cohort-take ordered 1 #:name 'winner))

  (check-equal? (map trial-id (cohort-trials succeeded))
                (list (trial-id successful) (trial-id second-success)))
  (check-equal? (map trial-id (cohort-trials winner))
                (list (trial-id second-success)))
  (check-equal? (length (cohort-trials (cohort-failed all))) 1)
  (check-equal? (hash-ref (first (cohort->table winner)) 'status)
                'succeeded)
  (check-equal? (length (experiment-cohorts experiment)) 1))

(test-case "record identifiers do not come from a store"
  (define candidate
    (make-candidate
     space
     #hasheq((width . 0.3) (segments . 17) (wire-type . copper))))
  (define id-before-store (candidate-id candidate))
  (define experiment
    (make-optimization-experiment 'independent-identifiers space))
  (experiment-record-trial!
   experiment
   (make-trial candidate
               #:status 'succeeded
               #:measurements (measurements (metric 'gain 1))))
  (check-equal? (candidate-id candidate) id-before-store)
  (check-true (string? id-before-store)))

(test-case "record identifiers do not consume strategy randomness"
  (define generator-with-id (make-pseudo-random-generator))
  (define generator-without-id (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator generator-with-id])
    (random-seed 1729))
  (parameterize ([current-pseudo-random-generator generator-without-id])
    (random-seed 1729))
  (define-values (first-with-id second-with-id)
    (parameterize ([current-pseudo-random-generator generator-with-id])
      (define first (random 1000000))
      (make-candidate
       space
       #hasheq((width . 0.3) (segments . 17) (wire-type . copper)))
      (values first (random 1000000))))
  (check-equal? first-with-id (random 1000000 generator-without-id))
  (check-equal? second-with-id (random 1000000 generator-without-id)))
