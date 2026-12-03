#lang racket/base

(require racket/format
         racket/list
         racket/string
         "optimization-experiment.rkt"
         "optimization-fitness.rkt"
         "optimization-output.rkt"
         "optimization-stage.rkt")

(provide
 auto-optimize
 auto-optimization-summary
 explain-auto-optimization)

(define (normalize-space value)
  (cond
    [(parameter-space? value) value]
    [(list? value) (make-parameter-space value)]
    [else
     (raise-argument-error
      'auto-optimize "parameter-space? or list of parameter definitions" value)]))

(define (default-initial-count space budget)
  (if (= budget 1)
      1
      (min (sub1 budget)
           (max 8 (* 4 (length (parameter-space-parameters space)))))))

(define (auto-final-cohort experiment)
  (findf
   (lambda (cohort)
     (hash-ref (cohort-metadata cohort) 'auto-optimization-final? #f))
   (reverse (experiment-cohorts experiment))))

(define (auto-configuration experiment)
  (hash-ref (optimization-experiment-metadata experiment)
            'auto-optimization #f))

(define (compact-value value)
  (cond
    [(exact-integer? value) (format "~a" value)]
    [(real? value) (~r value #:precision '(= 4))]
    [else (format "~a" value)]))

(define (named-values->string values #:false-label [false-label "#f"])
  (string-join
   (for/list ([entry (in-list values)])
     (format "~a=~a" (car entry)
             (if (cdr entry)
                 (compact-value (cdr entry))
                 false-label)))
   " "))

(define (refinement-neighborhood space candidate fraction)
  (string-join
   (for/list ([parameter (in-list (parameter-space-parameters space))])
     (define name (parameter-name parameter))
     (define value (candidate-ref candidate name))
     (case (parameter-kind parameter)
       [(continuous)
        (define domain (parameter-domain parameter))
        (define step (* (- (cdr domain) (car domain)) fraction))
        (format "~a=[~a, ~a] (initial step ~a)"
                name
                (compact-value (max (car domain) (- value step)))
                (compact-value (min (cdr domain) (+ value step)))
                (compact-value step))]
       [(integer)
        (define domain (parameter-domain parameter))
        (define step
          (max 1 (inexact->exact
                  (round (* (- (cdr domain) (car domain)) fraction)))))
        (format "~a=[~a, ~a] (initial step ~a)"
                name
                (max (car domain) (- value step))
                (min (cdr domain) (+ value step))
                step)]
       [(choice)
        (format "~a choices ~s" name (parameter-domain parameter))]))
   "; "))

(define (auto-optimize apply-candidate
                       #:name [name 'automatic-optimization]
                       #:parameters parameters
                       #:measure measure-candidate
                       #:fitness fitness
                       #:budget budget
                       #:seed [seed 1729]
                       #:initial-count [requested-initial-count #f]
                       #:refinement-rounds [rounds 5]
                       #:initial-step [initial-step 1/4]
                       #:shrink [shrink 1/2]
                       #:color? [color-mode 'auto]
                       #:silent? [silent? #f]
                       #:on-error [on-error 'continue]
                       #:store [store (make-memory-experiment-store)]
                       #:metadata [metadata #hasheq()])
  (unless (and (procedure? apply-candidate)
               (procedure-arity-includes? apply-candidate 1))
    (raise-argument-error
     'auto-optimize "one-argument candidate application procedure"
     apply-candidate))
  (unless (and (procedure? measure-candidate)
               (procedure-arity-includes? measure-candidate 1))
    (raise-argument-error
     'auto-optimize "one-argument measurement procedure" measure-candidate))
  (unless (fitness-policy? fitness)
    (raise-argument-error 'auto-optimize "fitness-policy?" fitness))
  (unless (exact-positive-integer? budget)
    (raise-argument-error 'auto-optimize "exact-positive-integer? budget" budget))
  (unless (exact-integer? seed)
    (raise-argument-error 'auto-optimize "exact-integer? seed" seed))
  (unless (boolean? silent?)
    (raise-argument-error 'auto-optimize "boolean?" silent?))
  (unless (memq color-mode '(auto #t #f))
    (raise-argument-error 'auto-optimize "(or/c 'auto #t #f)" color-mode))
  (unless (hash? metadata)
    (raise-argument-error 'auto-optimize "hash? metadata" metadata))
  (define space (normalize-space parameters))
  (define initial-count
    (or requested-initial-count (default-initial-count space budget)))
  (unless (and (exact-positive-integer? initial-count)
               (<= initial-count budget))
    (raise-arguments-error
     'auto-optimize
     "initial count must be positive and no greater than the total budget"
     "initial-count" initial-count "budget" budget))
  (define refinement-budget (- budget initial-count))
  (define use-color?
    (optimization-color-output? color-mode (current-output-port)))
  (define (logf format-string . arguments)
    (unless silent?
      (define line (apply format format-string arguments))
      (displayln
       (if use-color? (colorize-optimization-output line) line))
      (flush-output)))
  (define completed-measurements 0)
  (define (measure-and-report candidate)
    (define result (measure-candidate candidate))
    (set! completed-measurements (add1 completed-measurements))
    (logf "[optimization ~a/~a] ~a -> ~a"
          completed-measurements budget
          (named-values->string (candidate->alist candidate))
          (named-values->string
           (measurements->alist result) #:false-label "unavailable"))
    result)
  (define configuration
    (hasheq
     'budget budget
     'seed seed
     'initial-count initial-count
     'refinement-budget refinement-budget
     'refinement-rounds rounds
     'initial-step initial-step
     'shrink shrink
     'fitness-policy fitness))
  (define experiment
    (make-optimization-experiment
     name space #:store store
     #:metadata (hash-set metadata 'auto-optimization configuration)))
  (logf
   "Optimization plan: ~a evaluations; ~a space-filling samples (seed ~a); up to ~a refinement evaluations."
   budget initial-count seed refinement-budget)
  (define initial-stage
    (run-optimization-stage!
     experiment
     #:name 'automatic-space-filling
     #:strategy (space-filling #:count initial-count #:seed seed)
     #:apply apply-candidate
     #:measure measure-and-report
     #:budget initial-count
     #:on-error on-error
     #:metadata
     (hasheq 'automatic? #t 'role 'initial-sampling)))
  (define initial-cohort (stage-output-cohort experiment initial-stage))
  (define eligible-seed (cohort-best initial-cohort fitness))
  (define initial-summary (stage-summary experiment initial-stage))
  (logf "Initial sampling ~a: ~a succeeded, ~a failed."
        (hash-ref initial-summary 'status)
        (hash-ref initial-summary 'succeeded)
        (hash-ref initial-summary 'failed))
  (when eligible-seed
    (define seed-score (score-trial fitness eligible-seed))
    (logf "Initial incumbent: ~a; objective ~a; penalty ~a."
          (named-values->string
           (candidate->alist (trial-candidate eligible-seed)))
          (compact-value (fitness-score-objective-value seed-score))
          (compact-value (fitness-score-penalty seed-score))))
  (when (and (positive? refinement-budget) eligible-seed)
    (logf "Refinement neighborhood: ~a"
          (refinement-neighborhood
           space (trial-candidate eligible-seed) initial-step)))
  (define refinement-stage
    (and (positive? refinement-budget)
         eligible-seed
         (run-adaptive-stage!
          experiment
          #:name 'automatic-local-refinement
          #:strategy
          (local-refinement
           #:fitness fitness #:rounds rounds
           #:initial-fraction initial-step #:shrink shrink)
          #:from initial-cohort
          #:apply apply-candidate
          #:measure measure-and-report
          #:budget refinement-budget
          #:on-error on-error
          #:metadata
          (hasheq 'automatic? #t 'role 'refinement))))
  (when refinement-stage
    (define refinement-summary (stage-summary experiment refinement-stage))
    (logf "Refinement ~a after ~a evaluations (~a); ~a succeeded, ~a failed."
          (hash-ref refinement-summary 'status)
          (hash-ref refinement-summary 'evaluations)
          (hash-ref refinement-summary 'stopping-reason)
          (hash-ref refinement-summary 'succeeded)
          (hash-ref refinement-summary 'failed)))
  (when (and (positive? refinement-budget) (not eligible-seed))
    (logf "Refinement skipped: initial sampling produced no eligible candidate."))
  (define final-trials
    (append
     (stage-trials experiment initial-stage)
     (if refinement-stage
         (stage-trials experiment refinement-stage)
         '())))
  (experiment-add-cohort!
   experiment 'automatic-final final-trials
   #:metadata
   (hasheq 'auto-optimization-final? #t
           'fitness-policy-id (fitness-policy-id fitness)
           'refinement-ran? (and refinement-stage #t)
           'requested-budget budget
           'used-budget (length final-trials)))
  (define final-winner
    (cohort-best (auto-final-cohort experiment) fitness))
  (if final-winner
      (logf "Selected candidate after ~a/~a evaluations: ~a"
            (length final-trials) budget
            (named-values->string
             (candidate->alist (trial-candidate final-winner))))
      (logf "No eligible candidate was produced after ~a/~a evaluations."
            (length final-trials) budget))
  experiment)

(define (auto-optimization-summary experiment)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'auto-optimization-summary "optimization-experiment?" experiment))
  (define configuration (auto-configuration experiment))
  (unless configuration
    (raise-arguments-error
     'auto-optimization-summary
     "experiment was not created by auto-optimize"
     "experiment" (optimization-experiment-name experiment)))
  (define final-cohort (auto-final-cohort experiment))
  (unless final-cohort
    (raise-arguments-error
     'auto-optimization-summary "automatic final cohort is missing"
     "experiment" (optimization-experiment-name experiment)))
  (define fitness (hash-ref configuration 'fitness-policy))
  (define winner (cohort-best final-cohort fitness))
  (hasheq
   'experiment-id (optimization-experiment-id experiment)
   'requested-budget (hash-ref configuration 'budget)
   'used-budget (length (cohort-trials final-cohort))
   'seed (hash-ref configuration 'seed)
   'initial-count (hash-ref configuration 'initial-count)
   'refinement-budget (hash-ref configuration 'refinement-budget)
   'stages (optimization-progress-like experiment)
   'winner-trial-id (and winner (trial-id winner))
   'winner-candidate (and winner (candidate->alist (trial-candidate winner)))
   'winner-score (and winner (score-trial fitness winner))))

;; Keep this module independent of the plotting module while returning the same
;; basic progress vocabulary used by optimization-progress.
(define (optimization-progress-like experiment)
  (for/list ([stage (in-list (experiment-stages experiment))]
             #:when (hash-ref (optimization-stage-metadata stage)
                              'automatic? #f))
    (stage-summary experiment stage)))

(define (explain-auto-optimization experiment)
  (define summary (auto-optimization-summary experiment))
  (define stages (hash-ref summary 'stages))
  (define stage-lines
    (for/list ([stage (in-list stages)])
      (format "~a: ~a evaluations, ~a (~a)"
              (hash-ref stage 'name)
              (hash-ref stage 'evaluations)
              (hash-ref stage 'status)
              (hash-ref stage 'stopping-reason))))
  (string-append
   (format
    "Automatic optimization used seed ~a and ~a of ~a authorized evaluations.\n"
    (hash-ref summary 'seed)
    (hash-ref summary 'used-budget)
    (hash-ref summary 'requested-budget))
   (format "Initial space-filling allocation: ~a; refinement allocation: ~a.\n"
           (hash-ref summary 'initial-count)
           (hash-ref summary 'refinement-budget))
   (string-join stage-lines "\n")
   "\n"
   (if (hash-ref summary 'winner-candidate)
       (format "Selected candidate: ~s"
               (hash-ref summary 'winner-candidate))
       "No eligible candidate was produced.")))
