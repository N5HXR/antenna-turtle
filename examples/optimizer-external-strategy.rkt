#lang racket

(require "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-stage.rkt")

;; A deliberately small strategy implemented outside the optimizer core.  It
;; proposes two candidates at a time, observes the completed generation as a
;; batch, and centers the next generation on its best authoritative trial.
(struct generation-state (generation incumbent batch-sizes) #:transparent)

(define (trial-quality trial)
  (metric-value (trial-measurements trial) 'quality))

(struct two-generation-search ()
  #:transparent
  #:methods gen:adaptive-optimization-strategy
  [(define (adaptive-strategy-kind _strategy) 'two-generation-search)

   (define (adaptive-strategy-initialize _strategy context)
     (define initial
       (argmax trial-quality
               (cohort-trials (strategy-context-input-cohort context))))
     (generation-state 0 initial '()))

   (define (adaptive-strategy-next _strategy state context)
     (define generation (generation-state-generation state))
     (cond
       [(>= generation 2)
        (strategy-step-stop 'generation-limit state)]
       [(< (strategy-context-budget-remaining context) 2)
        (strategy-step-stop 'incomplete-generation-budget state)]
       [else
        (define center
          (candidate-ref
           (trial-candidate (generation-state-incumbent state)) 'x))
        (define offsets (if (zero? generation) '(-3 3) '(-1/2 1/2)))
        (define space
          (optimization-experiment-parameter-space
           (strategy-context-experiment context)))
        (define proposals
          (for/list ([offset (in-list offsets)] [member (in-naturals)])
            (make-proposal
             (make-candidate space `((x . ,(max 0 (min 10 (+ center offset))))))
             #:stage-id (strategy-context-stage-id context)
             #:provenance
             (hasheq 'strategy 'two-generation-search
                     'generation generation
                     'member member
                     'parent-trial-id
                     (trial-id (generation-state-incumbent state))))))
        (strategy-step-proposals proposals state)]))

   (define (adaptive-strategy-observe-batch _strategy state observations _context)
     (define trials (map strategy-observation-trial observations))
     (define best-new (argmax trial-quality trials))
     (define incumbent
       (if (> (trial-quality best-new)
              (trial-quality (generation-state-incumbent state)))
           best-new
           (generation-state-incumbent state)))
     (generation-state
      (add1 (generation-state-generation state))
      incumbent
      (append (generation-state-batch-sizes state)
              (list (length observations)))))

   (define (adaptive-strategy-finished-reason _strategy state _context)
     (and (>= (generation-state-generation state) 2) 'generation-limit))

   (define (adaptive-strategy-describe-state _strategy state _context)
     (hasheq
      'generation (generation-state-generation state)
      'incumbent-candidate
      (candidate->alist
       (trial-candidate (generation-state-incumbent state)))
      'batch-sizes (generation-state-batch-sizes state)))

   (define (adaptive-strategy-description _strategy)
     (hasheq 'kind 'two-generation-search
             'population-size 2
             'generation-limit 2))])

(define space
  (make-parameter-space (list (continuous-parameter 'x 0 10))))
(define experiment (make-optimization-experiment 'external-strategy space))

(define (measure candidate)
  (define x (candidate-ref candidate 'x))
  (measurements (metric 'quality (- 25 (sqr (- x 6.5))))))

;; Supply one authoritative observation from an ordinary built-in strategy.
(define seed
  (run-optimization-stage!
   experiment
   #:name 'seed
   #:strategy (manual-search (list (make-candidate space '((x . 4)))))
   #:apply void
   #:measure measure))

(define strategy (two-generation-search))
(printf "External strategy: ~s\n" (adaptive-strategy-description strategy))

;; One two-member generation consumes the first budget allocation.
(define paused
  (run-adaptive-stage!
   experiment
   #:name 'external-generations
   #:strategy strategy
   #:from (stage-output-cohort experiment seed)
   #:budget 2
   #:apply void
   #:measure measure))
(printf "Paused: ~s\n" (stage-summary experiment paused))

;; Resuming evaluates the second generation without repeating the first.
(define finished
  (resume-adaptive-stage!
   experiment paused
   #:additional-budget 2
   #:apply void
   #:measure measure))
(printf "Finished: ~s\n" (stage-summary experiment finished))
