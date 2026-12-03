#lang racket

(require rackunit
         "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt"
         "../antenna-turtle/private/optimization-stage.rkt")

(define space
  (make-parameter-space
   (list (continuous-parameter 'x -2 2)
         (integer-parameter 'n 1 3)
         (choice-parameter 'material '(copper aluminum)))))

(define (analytic-measure candidate)
  (define x (candidate-ref candidate 'x))
  (define n (candidate-ref candidate 'n))
  (measurements
   (metric 'quality (- 10 (sqr (- x 1)) (abs (- n 2))))
   (metric 'cost (+ n (if (eq? (candidate-ref candidate 'material) 'copper)
                          1
                          0)))))

;; This deliberately lives outside optimization-stage.rkt.  It is a small
;; generation-oriented strategy used to prove that future GA/SADEA engines can
;; plug into the public protocol and retain batch observation boundaries.
(struct test-generation-state (next-index observed batch-sizes contexts)
  #:transparent)

(struct test-generation-strategy (limit batch-size)
  #:transparent
  #:methods gen:adaptive-optimization-strategy
  [(define (adaptive-strategy-kind _strategy) 'test-generation)
   (define (adaptive-strategy-initialize _strategy _context)
     (test-generation-state 0 0 '() '()))
   (define (adaptive-strategy-next strategy state context)
     (define outstanding
       (- (test-generation-strategy-limit strategy)
          (test-generation-state-next-index state)))
     (define count
       (min outstanding
            (test-generation-strategy-batch-size strategy)
            (strategy-context-budget-remaining context)))
     (if (zero? count)
         (strategy-step-stop 'generation-limit state)
         (let* ([start (test-generation-state-next-index state)]
                [space
                 (optimization-experiment-parameter-space
                  (strategy-context-experiment context))]
                [proposals
                 (for/list ([index (in-range start (+ start count))])
                   (make-proposal
                    (make-candidate
                     space
                     `((x . ,(- index 1))
                       (n . 2)
                       (material . copper)))
                    #:stage-id (strategy-context-stage-id context)
                    #:provenance
                    (hasheq 'strategy 'test-generation
                            'generation (quotient start count)
                            'member index)))])
           (strategy-step-proposals
            proposals
            (struct-copy test-generation-state state
                         [next-index (+ start count)])))))
   (define (adaptive-strategy-observe-batch _strategy state observations context)
     (check-true
      (andmap
       (lambda (observation)
         (equal?
          (proposal-id (strategy-observation-proposal observation))
          (hash-ref
           (trial-metadata (strategy-observation-trial observation))
           'proposal-id)))
       observations))
     (struct-copy
      test-generation-state state
      [observed (+ (test-generation-state-observed state)
                   (length observations))]
      [batch-sizes
       (append (test-generation-state-batch-sizes state)
               (list (length observations)))]
      [contexts
       (append
        (test-generation-state-contexts state)
        (list (list (strategy-context-budget-used context)
                    (strategy-context-budget-remaining context))))]))
   (define (adaptive-strategy-finished-reason strategy state _context)
     (and (>= (test-generation-state-observed state)
              (test-generation-strategy-limit strategy))
          'generation-limit))
   (define (adaptive-strategy-describe-state _strategy state _context)
     (hasheq 'observed (test-generation-state-observed state)
             'batch-sizes (test-generation-state-batch-sizes state)
             'contexts (test-generation-state-contexts state)))
   (define (adaptive-strategy-description strategy)
     (hasheq 'kind 'test-generation
             'limit (test-generation-strategy-limit strategy)
             'batch-size (test-generation-strategy-batch-size strategy)))])

(test-case "an exhaustive stage stops at its budget and resumes"
  (define experiment (make-optimization-experiment 'grid-stage space))
  (define applied '())
  (define strategy
    (exhaustive-grid
     '((x -1 1)
       (n 1 2)
       (material copper aluminum))))
  (define first
    (run-optimization-stage!
     experiment
     #:name 'coarse-grid
     #:strategy strategy
     #:budget 3
     #:apply (lambda (candidate)
               (set! applied (append applied (list (candidate->alist candidate)))))
     #:measure analytic-measure))
  (check-equal? (optimization-stage-status first) 'stopped)
  (check-equal? (optimization-stage-stopping-reason first) 'budget-exhausted)
  (check-equal? (optimization-stage-budget-used first) 3)
  (check-equal? (length (stage-trials experiment first)) 3)
  (check-equal? (length (cohort-trials (stage-output-cohort experiment first))) 3)

  (define finished
    (resume-optimization-stage!
     experiment first
     #:additional-budget 5
     #:apply (lambda (candidate)
               (set! applied (append applied (list (candidate->alist candidate)))))
     #:measure analytic-measure))
  (check-equal? (optimization-stage-status finished) 'completed)
  (check-equal? (optimization-stage-stopping-reason finished) 'completed)
  (check-equal? (optimization-stage-budget-used finished) 8)
  (check-equal? (length applied) 8)
  (check-equal? (length (stage-trials experiment finished)) 8)
  (check-equal? (length (experiment-stages experiment)) 1)
  ;; Each immutable output cohort remains available as a snapshot.
  (check-equal? (length (experiment-cohorts experiment)) 2)
  (check-exn
   exn:fail?
   (lambda ()
     (resume-optimization-stage!
      experiment first
      #:additional-budget 1
      #:apply void
      #:measure analytic-measure))))

(test-case "space-filling proposals are reproducible and seed-isolated"
  (define strategy (space-filling #:count 12 #:seed 1729))
  (define first-experiment (make-optimization-experiment 'first space))
  (define second-experiment (make-optimization-experiment 'second space))
  (define first
    (strategy-proposals first-experiment "stage-a" strategy))
  (define second
    (strategy-proposals second-experiment "stage-b" strategy))
  (check-equal? (map (compose candidate->alist proposal-candidate) first)
                (map (compose candidate->alist proposal-candidate) second))
  (check-equal? (strategy-candidate-count strategy) 12)
  (check-true
   (andmap (lambda (proposal)
             (equal? (hash-ref (proposal-provenance proposal) 'seed) 1729))
           first)))

(test-case "manual stages accept validated candidate lists"
  (define experiment (make-optimization-experiment 'manual space))
  (define candidates
    (list
     (make-candidate space '((x . 0) (n . 1) (material . copper)))
     (make-candidate space '((x . 1) (n . 2) (material . aluminum)))))
  (define stage
    (run-optimization-stage!
     experiment
     #:name 'manual-check
     #:strategy (manual-search candidates)
     #:apply void
     #:measure analytic-measure))
  (check-equal? (optimization-stage-status stage) 'completed)
  (check-equal? (map (compose candidate-id trial-candidate)
                     (stage-trials experiment stage))
                (map candidate-id candidates)))

(test-case "stage execution captures apply and measurement failures"
  (define experiment (make-optimization-experiment 'failures space))
  (define strategy
    (exhaustive-grid
     '((x 0 1 2)
       (n 2)
       (material copper))))
  (define stage
    (run-optimization-stage!
     experiment
     #:name 'failure-capture
     #:strategy strategy
     #:on-error 'continue
     #:apply
     (lambda (candidate)
       (when (= (candidate-ref candidate 'x) 0)
         (error 'apply "invalid geometry")))
     #:measure
     (lambda (candidate)
       (when (= (candidate-ref candidate 'x) 1)
         (error 'measure "solver failed"))
       (analytic-measure candidate))))
  (define trials (stage-trials experiment stage))
  (check-equal? (map trial-status trials) '(failed failed succeeded))
  (check-equal? (map (compose trial-failure-phase trial-failure)
                     (take trials 2))
                '(apply measure))
  (check-equal? (optimization-stage-status stage) 'completed)
  (check-equal? (hash-ref (stage-summary experiment stage) 'failed) 2))

(test-case "on-error stop leaves remaining proposals resumable"
  (define experiment (make-optimization-experiment 'stop-on-error space))
  (define fail? #t)
  (define strategy
    (exhaustive-grid
     '((x 0 1 2)
       (n 2)
       (material copper))))
  (define stopped
    (run-optimization-stage!
     experiment
     #:name 'stop
     #:strategy strategy
     #:on-error 'stop
     #:apply void
     #:measure
     (lambda (candidate)
       (when fail?
         (set! fail? #f)
         (error 'measure "first trial fails"))
       (analytic-measure candidate))))
  (check-equal? (optimization-stage-status stopped) 'stopped)
  (check-equal? (optimization-stage-stopping-reason stopped) 'trial-failure)
  (check-equal? (length (stage-trials experiment stopped)) 1)
  (define resumed
    (resume-optimization-stage!
     experiment stopped
     #:additional-budget 2
     #:apply void
     #:measure analytic-measure))
  (check-equal? (optimization-stage-status resumed) 'completed)
  (check-equal? (map trial-status (stage-trials experiment resumed))
                '(failed succeeded succeeded)))

(test-case "a completed stage output can be ranked under multiple policies"
  (define experiment (make-optimization-experiment 'ranking space))
  (define stage
    (run-optimization-stage!
     experiment
     #:name 'rankable
     #:strategy
     (exhaustive-grid
      '((x 0 1)
        (n 1 2)
        (material copper)))
     #:apply void
     #:measure analytic-measure))
  (define output (stage-output-cohort experiment stage))
  (define quality-policy
    (fitness-policy #:objective (maximize 'quality)))
  (define cost-policy
    (fitness-policy #:objective (minimize 'cost)))
  (check-not-equal?
   (trial-id (cohort-best output quality-policy))
   (trial-id (cohort-best output cost-policy)))
  (check-equal? (length (experiment-trials experiment)) 4))

(test-case "adaptive local refinement observes each trial and resumes exactly"
  (define adaptive-space
    (make-parameter-space
     (list (continuous-parameter 'x -4 4)
           (continuous-parameter 'y -4 4))))
  (define experiment
    (make-optimization-experiment 'adaptive adaptive-space))
  (define (measure-point candidate)
    (define x (candidate-ref candidate 'x))
    (define y (candidate-ref candidate 'y))
    (measurements
     (metric 'quality (- 20 (sqr (- x 1.3)) (sqr (+ y 0.7))))))
  (define seed-stage
    (run-optimization-stage!
     experiment
     #:name 'seed
     #:strategy
     (manual-search
      (list (make-candidate adaptive-space '((x . 0) (y . 0)))))
     #:apply void
     #:measure measure-point))
  (define seed-cohort (stage-output-cohort experiment seed-stage))
  (define policy (fitness-policy #:objective (maximize 'quality)))
  (define strategy
    (local-refinement
     #:fitness policy #:rounds 5 #:initial-fraction 1/4 #:shrink 1/2))
  (define paused
    (run-adaptive-stage!
     experiment
     #:name 'refine
     #:strategy strategy
     #:from seed-cohort
     #:budget 3
     #:apply void
     #:measure measure-point))
  (check-equal? (optimization-stage-status paused) 'stopped)
  (check-equal? (optimization-stage-stopping-reason paused) 'budget-exhausted)
  (check-equal? (length (stage-proposals experiment paused)) 3)
  (check-equal? (length (stage-trials experiment paused)) 3)
  (check-true
   (andmap (lambda (proposal) (not (proposal-predictions proposal)))
           (stage-proposals experiment paused)))
  (define paused-summary
    (adaptive-strategy-state-summary
     strategy (optimization-stage-strategy-state paused)))
  (check-equal? (hash-ref paused-summary 'evaluations) 3)

  (define finished
    (resume-adaptive-stage!
     experiment paused
     #:additional-budget 50
     #:apply void
     #:measure measure-point))
  (check-equal? (optimization-stage-status finished) 'completed)
  (check-equal? (optimization-stage-stopping-reason finished) 'round-limit)
  (define final-summary
    (adaptive-strategy-state-summary
     strategy (optimization-stage-strategy-state finished)))
  (define best-values (hash-ref final-summary 'incumbent-candidate))
  (check-= (cdr (assq 'x best-values)) 1.25 0.001)
  (check-= (cdr (assq 'y best-values)) -0.75 0.001)
  (check-true (> (hash-ref final-summary 'evaluations) 3))
  (check-exn
   exn:fail?
   (lambda ()
     (resume-adaptive-stage!
      experiment paused
      #:additional-budget 1
      #:apply void
      #:measure measure-point))))

(test-case "an external adaptive strategy preserves generation boundaries"
  (define experiment (make-optimization-experiment 'external-batches space))
  (define seed-stage
    (run-optimization-stage!
     experiment
     #:name 'seed
     #:strategy
     (manual-search
      (list
       (make-candidate
        space '((x . 0) (n . 2) (material . copper)))))
     #:apply void
     #:measure analytic-measure))
  (define strategy (test-generation-strategy 4 2))
  (check-true (adaptive-strategy? strategy))
  (check-equal? (strategy-name strategy) 'test-generation)
  (check-equal? (hash-ref (adaptive-strategy-description strategy) 'batch-size) 2)
  (define paused
    (run-adaptive-stage!
     experiment
     #:name 'external-generations
     #:strategy strategy
     #:from (stage-output-cohort experiment seed-stage)
     #:budget 2
     #:apply void
     #:measure analytic-measure))
  (check-equal? (optimization-stage-stopping-reason paused) 'budget-exhausted)
  (check-equal?
   (hash-ref (optimization-stage-metadata paused) 'strategy-description)
   (hasheq 'kind 'test-generation 'limit 4 'batch-size 2))
  (define paused-state (optimization-stage-strategy-state paused))
  (check-equal? (test-generation-state-batch-sizes paused-state) '(2))
  (check-equal? (test-generation-state-contexts paused-state) '((2 0)))
  (define finished
    (resume-adaptive-stage!
     experiment paused
     #:additional-budget 2
     #:apply void
     #:measure analytic-measure))
  (check-equal? (optimization-stage-status finished) 'completed)
  (check-equal? (optimization-stage-stopping-reason finished) 'generation-limit)
  (define final-state (optimization-stage-strategy-state finished))
  (check-equal? (test-generation-state-batch-sizes final-state) '(2 2))
  (check-equal? (test-generation-state-contexts final-state) '((2 0) (4 0)))
  (check-equal? (length (stage-proposals experiment finished)) 4)
  (check-equal? (length (stage-trials experiment finished)) 4)
  (check-equal? (hash-ref (stage-summary experiment finished) 'strategy-state)
                (hasheq 'observed 4
                        'batch-sizes '(2 2)
                        'contexts '((2 0) (4 0)))))
