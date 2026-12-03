#lang racket

(require rackunit
         "../antenna-turtle/private/core.rkt"
         "../antenna-turtle/private/optimization-easy.rkt"
         "../antenna-turtle/private/optimization-experiment.rkt")

(test-case "planner derives mapping and multi-region refinement from dimension"
  (define plan
    (easy-optimization-plan
     (list (continuous-parameter 'length 1 2)
           (continuous-parameter 'spacing 1 3))
     #:effort 'standard))
  (check-equal? (hash-ref plan 'mapping-trials) 8)
  (check-equal? (hash-ref plan 'max-regions) 3)
  (check-equal? (hash-ref plan 'refinement-rounds) 5)
  (check-equal? (hash-ref plan 'neighborhood-pass-budget) 5)
  (check-equal? (hash-ref plan 'estimated-total-trials) 33)
  (check-equal? (hash-ref plan 'maximum-total-trials) 48))

(test-case "planner honors a hard total budget"
  (define plan
    (easy-optimization-plan
     (list (continuous-parameter 'x 0 1)
           (continuous-parameter 'y 0 1))
     #:budget 12))
  (check-equal? (hash-ref plan 'mapping-trials) 8)
  (check-equal? (hash-ref plan 'refinement-budget) 4)
  (check-equal? (hash-ref plan 'maximum-total-trials) 12)
  (check-exn
   exn:fail?
   (lambda ()
     (easy-optimization-plan
      (list (continuous-parameter 'x 0 1))
      #:budget 4 #:mapping-trials 5))))

(test-case "body-oriented optimize binds parameters and restores the winner"
  (reset-model!)
  (define current-x #f)
  (define applications 0)
  (define experiment
    (optimize
      (#:measure
       (measurements
        (metric 'gain (- 10 (sqr (- x 6.0))) #:units 'dBi))
       #:optimize gain
       #:require ([gain 0])
       #:budget 8
       #:effort quick
       #:seed 1729
       #:silent? #t)

      ([x 0.1 10.0 #:units 'm])

      (set! current-x x)
      (set! applications (add1 applications))
      (call-with-wire (lambda () (forward x)))))
  (check-true (optimization-experiment? experiment))
  (check-equal? (length (experiment-trials experiment)) 8)
  ;; Applying the selected candidate after the search does not consume a trial.
  (check-equal? applications 9)
  (define best (optimization-best-candidate experiment))
  (check-equal? current-x (candidate-ref best 'x))
  ;; Implicit clearing prevents the eight trial geometries from accumulating.
  (check-equal? (length (model-edges)) 1)
  (check-equal? (metric-value (optimization-best-measurements experiment) 'gain)
                (metric-value
                 (trial-measurements (optimization-best experiment)) 'gain)))

(test-case "unknown easy metrics direct the user to expert mode"
  (check-exn
   #rx"not available in easy mode"
   (lambda ()
     (optimize
       (#:measure (measurements (metric 'hood-current 1))
        #:optimize hood-current
        #:budget 1
        #:silent? #t)
       ([x 0 1])
       (void)))))

(test-case "easy progress output shares the semantic color controls"
  (define colored
    (with-output-to-string
      (lambda ()
        (optimize
          (#:measure (measurements (metric 'gain x))
           #:optimize gain
           #:budget 1
           #:color? #t)
          ([x 0 1])
          (void)))))
  (define plain
    (with-output-to-string
      (lambda ()
        (optimize
          (#:measure (measurements (metric 'gain x))
           #:optimize gain
           #:budget 1
           #:color? #f)
          ([x 0 1])
          (void)))))
  (check-true (regexp-match? #rx"\u001b\\[" colored))
  (check-false (regexp-match? #rx"\u001b\\[" plain))
  (check-true (regexp-match? #rx"Selected candidate" plain)))
