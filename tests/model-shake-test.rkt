#lang racket/base

(require rackunit
         racket/list
         racket/port
         "../antenna-turtle/private/model-shake.rkt"
         "../antenna-turtle/private/optimization-experiment.rkt")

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
  (check-false (metric-available? first-result 'optional)))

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
