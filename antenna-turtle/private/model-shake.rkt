#lang racket/base

(require racket/format
         racket/generic
         racket/list
         racket/string
         "core.rkt"
         "model-shake-geometry.rkt"
         "model-scene-snapshot.rkt"
         "optimization-experiment.rkt"
         "optimization-stage.rkt")

(provide
 (struct-out model-shake-variant)
 (struct-out model-shake-audit)
 run-model-shake
 model-shake-audit-baseline-trial
 model-shake-audit-attempts
 model-shake-audit-variant-trials
 model-shake-audit-successful-variants
 model-shake-audit-failed-attempts
 (all-from-out "model-shake-geometry.rkt"))

;; Milestone 1 deliberately contains no model capture or geometry mutation.
;; These records and the runner establish the experiment lifecycle that later
;; milestones will feed with real physical and engine-specific plans.
(struct model-shake-variant
  (trial-id index baseline? physical-plan engine-plan)
  #:transparent)

(struct model-shake-audit
  (engine seed requested-success-count attempt-limit
          baseline-trial-id variant-trial-ids options experiment variants)
  #:transparent)

(define (deterministic-string-hash text)
  ;; FNV-1a with fixed-width arithmetic: unlike equal-hash-code, this is a
  ;; documented part of the shaker's reproducibility boundary.
  (for/fold ([value #xCBF29CE484222325])
            ([byte (in-bytes (string->bytes/utf-8 text))])
    (bitwise-and
     #xFFFFFFFFFFFFFFFF
     (* (bitwise-xor value byte) #x100000001B3))))

(define (plan-token seed index domain)
  (deterministic-string-hash
   (format "model-shake-v1|~a|~a|~a" seed index domain)))

(define (variant-plans seed index baseline? [physical-plan #f])
  (if baseline?
      (values (or physical-plan (make-baseline-physical-plan seed))
              #hasheq((kind . baseline)))
      (values
       (or physical-plan
           (hasheq 'kind 'prototype-physical-plan
                   'token (plan-token seed index 'physical)))
       (hasheq 'kind 'prototype-engine-plan
               'token (plan-token seed index 'engine)))))

(define (make-variant seed index baseline? [trial-id #f] [planned-physical #f])
  (define-values (physical-plan engine-plan)
    (variant-plans seed index baseline? planned-physical))
  (model-shake-variant
   trial-id index baseline? physical-plan engine-plan))

(struct shaker-state (next-index succeeded) #:transparent)

(struct shaker-strategy (seed requested-successes plan-maker)
  #:transparent
  #:methods gen:adaptive-optimization-strategy
  [(define (adaptive-strategy-kind _strategy) 'model-shaker)
   (define (adaptive-strategy-initialize _strategy _context)
     (shaker-state 1 0))
   (define (adaptive-strategy-next strategy state context)
     (define index (shaker-state-next-index state))
     (define experiment (strategy-context-experiment context))
     (define candidate
       (make-candidate
        (optimization-experiment-parameter-space experiment)
        (hasheq 'variant-index index)))
     (define planned-variant
       (make-variant
        (shaker-strategy-seed strategy) index #f #f
        ((shaker-strategy-plan-maker strategy) index #f)))
     (strategy-step-proposals
      (list
       (make-proposal
        candidate
        #:stage-id (strategy-context-stage-id context)
        #:provenance
        (hasheq 'kind 'model-shake
                'seed (shaker-strategy-seed strategy)
                'variant-index index
                'physical-plan
                (model-shake-variant-physical-plan planned-variant)
                'engine-plan
                (model-shake-variant-engine-plan planned-variant))))
      (shaker-state (add1 index) (shaker-state-succeeded state))))
   (define (adaptive-strategy-observe-batch _strategy state observations _context)
     (shaker-state
      (shaker-state-next-index state)
      (+ (shaker-state-succeeded state)
         (count
          (lambda (observation)
            (eq? (trial-status (strategy-observation-trial observation))
                 'succeeded))
          observations))))
   (define (adaptive-strategy-finished-reason strategy state _context)
     (and (>= (shaker-state-succeeded state)
              (shaker-strategy-requested-successes strategy))
          'requested-variants-completed))
   (define (adaptive-strategy-describe-state _strategy state _context)
     (hasheq 'next-index (shaker-state-next-index state)
             'succeeded (shaker-state-succeeded state)))
   (define (adaptive-strategy-description strategy)
     (hasheq 'kind 'model-shaker
             'seed (shaker-strategy-seed strategy)
             'requested-successes
             (shaker-strategy-requested-successes strategy)))])

(define (trial-for-candidate experiment candidate)
  (for/first ([trial (in-list (reverse (experiment-trials experiment)))]
              #:when (equal? (candidate-id (trial-candidate trial))
                             (candidate-id candidate)))
    trial))

(define (variant-for-candidate experiment seed candidate plan-maker)
  (define index (candidate-ref candidate 'variant-index))
  (define trial (trial-for-candidate experiment candidate))
  (make-variant seed index (zero? index) (and trial (trial-id trial))
                (plan-maker index (zero? index))))

(define (format-measurements result)
  (string-join
   (for/list ([entry (in-list (measurements->alist result))])
     (format "~a=~a" (car entry) (if (cdr entry) (~r (cdr entry) #:precision 6) "—")))
   " "))

(define (run-model-shake engine
                         #:measure measure
                         #:variants [requested-successes 24]
                         #:attempt-limit
                         [attempt-limit (* 10 requested-successes)]
                         #:seed [seed 1729]
                         #:degree [degree 0.01]
                         #:maximum-excursion [maximum-excursion #f]
                         #:silent? [silent? #f]
                         #:store [store (make-memory-experiment-store)])
  (unless (symbol? engine)
    (raise-argument-error 'run-model-shake "symbol?" engine))
  (unless (and (procedure? measure) (procedure-arity-includes? measure 1))
    (raise-argument-error
     'run-model-shake "one-argument measurement procedure" measure))
  (unless (exact-positive-integer? requested-successes)
    (raise-argument-error
     'run-model-shake "exact-positive-integer?" requested-successes))
  (unless (and (exact-positive-integer? attempt-limit)
               (>= attempt-limit requested-successes))
    (raise-arguments-error
     'run-model-shake
     "attempt limit must be an exact positive integer at least as large as variants"
     "variants" requested-successes
     "attempt-limit" attempt-limit))
  (unless (exact-integer? seed)
    (raise-argument-error 'run-model-shake "exact-integer?" seed))
  (unless (and (real? degree) (rational? degree) (>= degree 0))
    (raise-argument-error
     'run-model-shake "nonnegative finite real degree" degree))
  (unless (or (not maximum-excursion)
              (and (real? maximum-excursion)
                   (rational? maximum-excursion)
                   (positive? maximum-excursion)))
    (raise-argument-error
     'run-model-shake
     "positive finite real maximum excursion or #f"
     maximum-excursion))
  (unless (boolean? silent?)
    (raise-argument-error 'run-model-shake "boolean?" silent?))
  (unless (experiment-store? store)
    (raise-argument-error 'run-model-shake "experiment-store?" store))

  ;; Capture once, before any baseline or variant work. Every measurement sees
  ;; an isolated clone and dynamic installation restores the exact authored
  ;; scene after ordinary completion and exceptions alike.
  (define frozen-scene (capture-model-scene))
  (define frozen-wires (model-scene-snapshot-ref frozen-scene 'wires))
  (define baseline-grounded? (model-grounded?))
  (define baseline-height (model-height))
  (define baseline-ground-tolerance (snap-length))
  (define plan-cache (make-hash))
  (define (physical-plan index baseline?)
    (hash-ref!
     plan-cache index
     (lambda ()
       (if baseline?
           (make-baseline-physical-plan seed)
           (make-physical-shake-plan
            frozen-wires seed index degree maximum-excursion
            #:grounded? baseline-grounded?
            #:height baseline-height
            #:ground-tolerance baseline-ground-tolerance)))))

  (define space
    (make-parameter-space
     (list (integer-parameter 'variant-index 0 attempt-limit))))
  (define experiment
    (make-optimization-experiment
     'model-shake space #:store store
     #:metadata
     (hasheq 'kind 'model-shake
             'engine engine
             'seed seed
             'requested-successes requested-successes
             'attempt-limit attempt-limit
             'degree degree
             'maximum-excursion maximum-excursion)))

  (define (measure-candidate candidate)
    (define variant
      (variant-for-candidate experiment seed candidate physical-plan))
    (with-handlers
        ([exn:fail?
          (lambda (error)
            (unless silent?
              (printf "[shake ~a] failed: ~a\n"
                      (if (model-shake-variant-baseline? variant)
                          "baseline"
                          (format "variant ~a" (model-shake-variant-index variant)))
                      (exn-message error)))
            (raise error))])
      (define variant-scene
        (model-scene-snapshot-update
         frozen-scene 'wires
         (lambda (_wires)
           (apply-physical-shake-plan
              frozen-wires
              (model-shake-variant-physical-plan variant)
              #:grounded? baseline-grounded?
              #:height baseline-height))))
      (define result
        (call-with-model-scene-snapshot
         variant-scene
         (lambda () (measure variant))))
      (unless silent?
        (printf "[shake ~a] ~a\n"
                (if (model-shake-variant-baseline? variant)
                    "baseline"
                    (format "variant ~a" (model-shake-variant-index variant)))
                (if (measurements? result)
                    (format-measurements result)
                    (format "invalid measurement: ~e" result))))
      result))

  (define baseline-candidate
    (make-candidate space (hasheq 'variant-index 0)))
  (define baseline-stage
    (run-optimization-stage!
     experiment
     #:name 'model-shake-baseline
     #:strategy (manual-search (list baseline-candidate))
     #:apply void
     #:measure measure-candidate
     #:on-error 'continue
     #:metadata (hasheq 'kind 'model-shake-baseline)))
  (define baseline-trial (first (stage-trials experiment baseline-stage)))

  (when (eq? (trial-status baseline-trial) 'succeeded)
    (run-adaptive-stage!
     experiment
     #:name 'model-shake-variants
     #:strategy (shaker-strategy seed requested-successes physical-plan)
     #:from (stage-output-cohort experiment baseline-stage)
     #:apply void
     #:measure measure-candidate
     #:budget attempt-limit
     #:on-error 'continue
     #:metadata (hasheq 'kind 'model-shake-variants 'seed seed)))

  (define all-trials (experiment-trials experiment))
  (define variant-trials
    (filter
     (lambda (trial)
       (positive? (candidate-ref (trial-candidate trial) 'variant-index)))
     all-trials))
  (define variants
    (for/list ([trial (in-list all-trials)])
      (make-variant
       seed
       (candidate-ref (trial-candidate trial) 'variant-index)
       (zero? (candidate-ref (trial-candidate trial) 'variant-index))
       (trial-id trial)
       (physical-plan
        (candidate-ref (trial-candidate trial) 'variant-index)
        (zero? (candidate-ref (trial-candidate trial) 'variant-index))))))
  (model-shake-audit
   engine seed requested-successes attempt-limit
   (trial-id baseline-trial) (map trial-id variant-trials)
   (hasheq 'silent? silent?
           'degree degree
           'maximum-excursion maximum-excursion)
   experiment variants))

(define (trial-by-id audit id)
  (for/first ([trial (in-list (experiment-trials
                               (model-shake-audit-experiment audit)))]
              #:when (equal? (trial-id trial) id))
    trial))

(define (model-shake-audit-baseline-trial audit)
  (trial-by-id audit (model-shake-audit-baseline-trial-id audit)))

(define (model-shake-audit-attempts audit)
  (experiment-trials (model-shake-audit-experiment audit)))

(define (model-shake-audit-variant-trials audit)
  (filter values
          (map (lambda (id) (trial-by-id audit id))
               (model-shake-audit-variant-trial-ids audit))))

(define (model-shake-audit-successful-variants audit)
  (define succeeded-ids
    (for/list ([trial (in-list (model-shake-audit-variant-trials audit))]
               #:when (eq? (trial-status trial) 'succeeded))
      (trial-id trial)))
  (filter
   (lambda (variant)
     (member (model-shake-variant-trial-id variant) succeeded-ids))
   (model-shake-audit-variants audit)))

(define (model-shake-audit-failed-attempts audit)
  (filter
   (lambda (trial) (memq (trial-status trial) '(failed interrupted)))
   (model-shake-audit-attempts audit)))
