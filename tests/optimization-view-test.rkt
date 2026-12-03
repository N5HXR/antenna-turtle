#lang racket

(require rackunit
         "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt"
         "../antenna-turtle/private/optimization-stage.rkt"
         "../antenna-turtle/private/optimization-view.rkt")

(define space
  (make-parameter-space
   (list (continuous-parameter 'x 0 4)
         (choice-parameter 'mode '(light robust)))))

(define (measure-candidate candidate)
  (define x (candidate-ref candidate 'x))
  (define robust? (eq? (candidate-ref candidate 'mode) 'robust))
  (measurements
   (metric 'quality (+ (- 10 (sqr (- x 2))) (if robust? 1 0)))
   (metric 'cost (+ x (if robust? 2 0)))))

(define (sample-experiment)
  (define experiment (make-optimization-experiment 'views space))
  (define stage
    (run-optimization-stage!
     experiment
     #:name 'sample
     #:strategy
     (exhaustive-grid '((x 0 2 4) (mode light robust)))
     #:apply void
     #:measure measure-candidate))
  (values experiment stage))

(test-case "progress summarizes stages without a separate reporting model"
  (define-values (experiment stage) (sample-experiment))
  (define progress (optimization-progress experiment))
  (check-equal? (length progress) 1)
  (check-equal? (hash-ref (car progress) 'name) 'sample)
  (check-equal? (hash-ref (car progress) 'evaluations) 6)
  (check-equal? (hash-ref (car progress) 'status) 'completed)
  (check-false (hash-ref (car progress) 'strategy-state)))

(test-case "trial table selects parameters metrics and fitness"
  (define-values (experiment stage) (sample-experiment))
  (define policy (fitness-policy #:objective (maximize 'quality)))
  (define rows
    (optimization-trial-table
     experiment
     #:cohort (stage-output-cohort experiment stage)
     #:parameters '(x mode)
     #:metrics '(quality)
     #:fitness policy))
  (check-equal? (length rows) 6)
  (check-equal? (hash-ref (car rows) 'evaluation) 1)
  (check-equal? (map car (hash-ref (car rows) 'parameters)) '(x mode))
  (check-equal? (map car (hash-ref (car rows) 'metrics)) '(quality))
  (check-true (hash? (hash-ref (car rows) 'fitness)))
  (define output (open-output-string))
  (display-optimization-trial-table
   experiment #:metrics '(quality cost) #:port output)
  (define rendered (get-output-string output))
  (check-true (regexp-match? #rx"quality" rendered))
  (check-true (regexp-match? #rx"robust" rendered)))

(test-case "convergence is based only on authoritative incumbent trials"
  (define-values (experiment stage) (sample-experiment))
  (define policy (fitness-policy #:objective (maximize 'quality)))
  (define data (optimization-convergence-data experiment policy))
  (check-equal? (length data) 6)
  (check-equal? (map (lambda (row) (hash-ref row 'objective)) data)
                '(6 7 10 11 11 11))
  (check-equal? (hash-ref (last data) 'candidate)
                '((x . 2) (mode . robust))))

(test-case "tradeoff axes may mix parameters and measurements"
  (define-values (experiment stage) (sample-experiment))
  (define parameter-vs-metric
    (optimization-tradeoff-data experiment #:x 'x #:y 'quality))
  (define metric-vs-metric
    (optimization-tradeoff-data experiment #:x 'cost #:y 'quality))
  (check-equal? (length parameter-vs-metric) 6)
  (check-equal? (length metric-vs-metric) 6)
  (check-equal? (hash-ref (third parameter-vs-metric) 'x) 2)
  (check-equal? (hash-ref (third parameter-vs-metric) 'y) 10))
