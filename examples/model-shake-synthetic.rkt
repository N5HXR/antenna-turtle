#lang antenna-turtle

;; Milestone 1 acceptance exercise.  This deliberately uses no antenna model
;; or solver: it makes the audit lifecycle, retries, measurements, and
;; deterministic variant plans cheap to inspect before geometry is involved.

(define (measure-synthetic variant)
  (define index (model-shake-variant-index variant))
  ;; Demonstrate that a failed realization is retained and replaced by the
  ;; next deterministic index instead of reducing the requested sample.
  (when (= index 2)
    (error 'synthetic-measurement "deliberate rejection for variant 2"))
  (measurements
   (metric 'gain-like (+ 7.0 (* index 0.1)) #:units 'dBi)
   (metric 'match-like (- 15.0 index) #:units 'dB)
   (metric-unavailable
    'optional-detail #:reason "not requested in this acceptance exercise")))

(define (run-acceptance-audit #:silent? [silent? #f])
  (run-model-shake
   'synthetic
   #:variants 3
   #:attempt-limit 6
   #:seed 314159
   #:silent? silent?
   #:measure measure-synthetic))

(define audit (run-acceptance-audit))

(displayln
 (format
  "Successful variant indices: ~a"
  (map model-shake-variant-index
       (model-shake-audit-successful-variants audit))))
(displayln
 (format "Failed attempts retained: ~a"
         (length (model-shake-audit-failed-attempts audit))))
(displayln
 (format "Underlying experiment trials: ~a"
         (length (experiment-trials
                  (model-shake-audit-experiment audit)))))

(define repeated-audit (run-acceptance-audit #:silent? #t))
(define (reproducible-plan variant)
  (list (model-shake-variant-index variant)
        (model-shake-variant-physical-plan variant)
        (model-shake-variant-engine-plan variant)))
(displayln
 (format "Same seed reproduces plans: ~a"
         (equal? (map reproducible-plan (model-shake-audit-variants audit))
                 (map reproducible-plan
                      (model-shake-audit-variants repeated-audit)))))
