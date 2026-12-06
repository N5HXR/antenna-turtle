#lang racket/base

(require racket/format
         racket/generic
         racket/list
         racket/string
         "core.rkt"
         "model-shake-geometry.rkt"
         "model-shake-failure.rkt"
         "model-shake-nec2c.rkt"
         "model-scene-snapshot.rkt"
         "optimization-experiment.rkt"
         "optimization-output.rkt"
         "optimization-stage.rkt")

(require (for-syntax racket/base))

(provide
 (struct-out model-shake-variant)
 (struct-out model-shake-audit)
 model-shake
 run-model-shake
 model-shake-audit-baseline-trial
 model-shake-audit-attempts
 model-shake-audit-variant-trials
 model-shake-audit-successful-variants
 model-shake-audit-failed-attempts
 (all-from-out "model-shake-failure.rkt")
 (all-from-out "model-shake-geometry.rkt")
 (all-from-out "model-shake-nec2c.rkt"))

;; Easy mode deliberately accepts a measurement expression rather than a
;; callback.  Rewriting only that keyword keeps all ordinary keyword behavior
;; in run-model-shake while ensuring the solver expression is evaluated once
;; for each installed realization, not while the audit is being configured.
(begin-for-syntax
  (define (model-shake-easy-arguments stx arguments)
    (let loop ([remaining arguments] [rewritten '()] [saw-measure? #f])
      (cond
        [(null? remaining) (reverse rewritten)]
        [else
         (define keyword-stx (car remaining))
         (define keyword (syntax-e keyword-stx))
         (unless (keyword? keyword)
           (raise-syntax-error
            'model-shake "expected a keyword option" stx keyword-stx))
         (when (null? (cdr remaining))
           (raise-syntax-error
            'model-shake "option is missing its value" stx keyword-stx))
         (define value-stx (cadr remaining))
         (when (and (eq? keyword '#:measure) saw-measure?)
           (raise-syntax-error
            'model-shake "duplicate #:measure option" stx keyword-stx))
         (loop
          (cddr remaining)
          (cons (if (eq? keyword '#:measure)
                    #`(lambda (_model-shake-variant) #,value-stx)
                    value-stx)
                (cons keyword-stx rewritten))
          (or saw-measure? (eq? keyword '#:measure)))]))))

(define-syntax (model-shake stx)
  (syntax-case stx ()
    [(_ engine option ...)
     (with-syntax ([(rewritten-option ...)
                    (model-shake-easy-arguments
                     stx (syntax->list #'(option ...)))])
       #'(run-model-shake engine rewritten-option ...))]))

;; Public shaker vocabulary wraps the optimizer experiment substrate without
;; exposing ranking, incumbent, or fitness concepts to robustness audits.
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

(define (variant-plans seed index baseline?
                       [physical-plan #f] [engine-plan #f])
  (if baseline?
      (values (or physical-plan (make-baseline-physical-plan seed))
              (or engine-plan #hasheq((kind . baseline))))
      (values
       (or physical-plan
           (hasheq 'kind 'prototype-physical-plan
                   'token (plan-token seed index 'physical)))
       (or engine-plan
           (hasheq 'kind 'prototype-engine-plan
                   'token (plan-token seed index 'engine))))))

(define (make-variant seed index baseline? [trial-id #f]
                      [planned-physical #f] [planned-engine #f])
  (define-values (physical-plan engine-plan)
    (variant-plans seed index baseline? planned-physical planned-engine))
  (model-shake-variant
   trial-id index baseline? physical-plan engine-plan))

(struct shaker-state (next-index succeeded) #:transparent)

(struct shaker-strategy (seed requested-successes plan-maker engine-plan-maker)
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
        ((shaker-strategy-plan-maker strategy) index #f)
        ((shaker-strategy-engine-plan-maker strategy) index #f)))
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

(define (variant-for-candidate experiment seed candidate plan-maker
                               engine-plan-maker)
  (define index (candidate-ref candidate 'variant-index))
  (define trial (trial-for-candidate experiment candidate))
  (make-variant seed index (zero? index) (and trial (trial-id trial))
                (plan-maker index (zero? index))
                (engine-plan-maker index (zero? index))))

(define (format-measurements result)
  (string-join
   (for/list ([entry (in-list (measurements->alist result))])
     (format "~a=~a" (car entry) (if (cdr entry) (~r (cdr entry) #:precision 6) "—")))
   " "))

(define (run-model-shake engine
                         #:measure [measure #f]
                         #:frequency [frequency #f]
                         #:segment-count-range [segment-count-range '(1.0 2.0)]
                         #:variants [requested-successes 24]
                         #:attempt-limit
                         [attempt-limit (* 10 requested-successes)]
                         #:seed [requested-seed #f]
                         #:degree [degree 0.01]
                         #:maximum-excursion [maximum-excursion #f]
                         #:silent? [silent? #f]
                         #:color? [color-mode 'auto]
                         #:store [store (make-memory-experiment-store)])
  (unless (symbol? engine)
    (raise-argument-error 'run-model-shake "symbol?" engine))
  (when (and measure frequency)
    (raise-arguments-error
     'run-model-shake
     "#:measure and #:frequency are mutually exclusive"
     "measure" measure "frequency" frequency))
  (unless (or (not measure)
              (and (procedure? measure) (procedure-arity-includes? measure 1)))
    (raise-argument-error
     'run-model-shake "one-argument measurement procedure or #f" measure))
  (unless (or frequency
              measure
              (eq? engine 'nec2c))
    (raise-arguments-error
     'run-model-shake
     "this engine has no standard audit measurement; supply #:measure"
     "engine" engine))
  (when frequency
    (unless (and (real? frequency) (rational? frequency) (positive? frequency))
      (raise-argument-error
       'run-model-shake "positive finite real frequency" frequency)))
  (when (and (not (eq? engine 'nec2c))
             (not (equal? segment-count-range '(1.0 2.0))))
    (raise-arguments-error
     'run-model-shake
     "#:segment-count-range is supported only by the NEC2C backend"
     "engine" engine
     "segment-count-range" segment-count-range))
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
  (unless (or (not requested-seed) (exact-integer? requested-seed))
    (raise-argument-error
     'run-model-shake "exact-integer? or #f" requested-seed))
  ;; An omitted seed should make a fresh audit while still leaving a complete
  ;; replay key in the returned value and the live transcript.  Keep the
  ;; generated value in the portable positive fixnum range.
  (define generated-seed? (not requested-seed))
  (define seed
    (or requested-seed (add1 (random 2147483646))))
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
  (define use-color?
    (optimization-color-output? color-mode (current-output-port)))
  (unless (experiment-store? store)
    (raise-argument-error 'run-model-shake "experiment-store?" store))

  (unless silent?
    (define seed-line
      (if generated-seed?
          (format "Model Shaker seed: ~a (generated; replay with #:seed ~a)"
                  seed seed)
          (format "Model Shaker seed: ~a" seed)))
    (displayln
     (if use-color? (colorize-optimization-output seed-line) seed-line)))

  ;; Capture once, before any baseline or variant work. Every measurement sees
  ;; an isolated clone and dynamic installation restores the exact authored
  ;; scene after ordinary completion and exceptions alike.
  (define frozen-scene (capture-model-scene))
  (define frozen-wires (model-scene-snapshot-ref frozen-scene 'wires))
  (define baseline-grounded? (model-grounded?))
  (define baseline-height (model-height))
  (define baseline-ground-tolerance (snap-length))
  (define plan-cache (make-hash))
  (define engine-plan-cache (make-hash))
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
  (define (engine-plan index baseline?)
    (hash-ref!
     engine-plan-cache index
     (lambda ()
       (if (eq? engine 'nec2c)
           (make-nec2c-shake-plan
            frozen-wires seed index segment-count-range
            #:baseline? baseline?
            #:minimum-two-segment-edges
            (for/list ([bow (in-list
                             (model-shake-physical-plan-edge-bows
                              (physical-plan index baseline?)))]
                       #:unless
                       (and (zero? (point3-x (model-shake-edge-bow-offset bow)))
                            (zero? (point3-y (model-shake-edge-bow-offset bow)))
                            (zero? (point3-z (model-shake-edge-bow-offset bow)))))
              (model-shake-edge-bow-edge-id bow)))
           (if baseline?
               #hasheq((kind . baseline))
               (hasheq 'kind 'prototype-engine-plan
                       'token (plan-token seed index 'engine)))))))
  ;; Constructing the baseline plan here performs backend option validation
  ;; before the first expensive solver call.
  (engine-plan 0 #t)
  (define selected-frequency (or frequency (and (eq? engine 'nec2c)
                                                 (model-frequency))))
  (define selected-measure
    (or measure
        (and (eq? engine 'nec2c)
             (lambda (_variant)
               (nec2c-shake-measurement selected-frequency)))))
  (define (emit line)
    (unless silent?
      (displayln
       (if use-color? (colorize-optimization-output line) line))))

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
             'maximum-excursion maximum-excursion
             'color? color-mode
             'frequency selected-frequency
             'segment-count-range segment-count-range)))

  (define (measure-candidate candidate)
    (define variant
      (variant-for-candidate
       experiment seed candidate physical-plan engine-plan))
    (with-handlers
        ([exn:fail?
          (lambda (error)
            (emit
             (format "[shake ~a] ~a: ~a"
                     (if (model-shake-variant-baseline? variant)
                         "baseline"
                         (format "variant ~a" (model-shake-variant-index variant)))
                     (if (exn:fail:model-shake? error)
                         (exn:fail:model-shake-category error)
                         'measurement-failure)
                     (exn-message error)))
            (raise error))])
      (define variant-scene
        (call-with-model-shake-failure-category
         'geometry-rejection
         (lambda ()
           (define physical-scene
             (model-scene-snapshot-update
              frozen-scene 'wires
              (lambda (_wires)
                (apply-physical-shake-plan
                 frozen-wires
                 (model-shake-variant-physical-plan variant)
                 #:grounded? baseline-grounded?
                 #:height baseline-height))))
           (if (eq? engine 'nec2c)
               (model-scene-snapshot-update
                physical-scene 'wires
                (lambda (wires)
                  (apply-nec2c-shake-plan
                   wires (model-shake-variant-engine-plan variant))))
               physical-scene))))
      (define result
        (call-with-model-shake-failure-category
         'measurement-failure
         (lambda ()
           (call-with-model-scene-snapshot
            variant-scene
            (lambda () (selected-measure variant))))))
      (emit
       (format "[shake ~a] ~a"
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
     #:strategy (shaker-strategy
                 seed requested-successes physical-plan engine-plan)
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
        (zero? (candidate-ref (trial-candidate trial) 'variant-index)))
       (engine-plan
        (candidate-ref (trial-candidate trial) 'variant-index)
        (zero? (candidate-ref (trial-candidate trial) 'variant-index))))))
  (model-shake-audit
   engine seed requested-successes attempt-limit
   (trial-id baseline-trial) (map trial-id variant-trials)
   (hasheq 'silent? silent?
           'color? color-mode
           'degree degree
           'maximum-excursion maximum-excursion
           'frequency selected-frequency
           'segment-count-range segment-count-range)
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
