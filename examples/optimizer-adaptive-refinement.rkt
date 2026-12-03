#lang racket

(require "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt"
         "../antenna-turtle/private/optimization-stage.rkt"
         "../antenna-turtle/private/optimization-view.rkt")

;; This analytic stand-in keeps the acceptance run fast while preserving the
;; code shape of a real antenna investigation: apply a parameterization, run a
;; measurement, and return named metrics.
(define space
  (make-parameter-space
   (list (continuous-parameter 'width 0 10 #:units 'cm)
         (continuous-parameter 'length 0 10 #:units 'cm))))

(define experiment
  (make-optimization-experiment 'adaptive-acceptance space))

(define applied-candidates '())

(define (apply-design candidate)
  (set! applied-candidates
        (append applied-candidates (list (candidate->alist candidate)))))

(define (measure-design candidate)
  (define width (candidate-ref candidate 'width))
  (define length (candidate-ref candidate 'length))
  (define quality
    (- 20 (sqr (- width 6.3)) (sqr (- length 3.7))))
  (measurements
   (metric 'quality quality)
   (metric 'return-loss (+ 12 (/ quality 4)) #:units 'dB)
   (metric 'material (+ width length) #:units 'cm)))

(define policy
  (fitness-policy #:objective (maximize 'quality)))

;; A deliberately coarse first stage supplies the adaptive stage's initial
;; authoritative observations.
(define coarse
  (run-optimization-stage!
   experiment
   #:name 'coarse
   #:strategy
   (exhaustive-grid '((width 0 5 10) (length 0 5 10)))
   #:apply apply-design
   #:measure measure-design))

(define coarse-best
  (cohort-best (stage-output-cohort experiment coarse) policy))

(printf "Coarse best: ~s, quality ~a\n"
        (candidate->alist (trial-candidate coarse-best))
        (metric-value (metric-ref (trial-measurements coarse-best) 'quality)))

(define strategy
  (local-refinement
   #:fitness policy
   #:rounds 5
   #:initial-fraction 1/4
   #:shrink 1/2))

;; Stop intentionally after three adaptive evaluations so pause/resume and the
;; inspectable strategy state are part of the normal user workflow.
(define paused
  (run-adaptive-stage!
   experiment
   #:name 'refine
   #:strategy strategy
   #:from (stage-output-cohort experiment coarse)
   #:budget 3
   #:apply apply-design
   #:measure measure-design))

(printf "Paused: ~a after ~a adaptive evaluations\n"
        (optimization-stage-stopping-reason paused)
        (optimization-stage-budget-used paused))
(printf "Paused state: ~s\n"
        (adaptive-strategy-state-summary
         strategy (optimization-stage-strategy-state paused)))

(define finished
  (resume-adaptive-stage!
   experiment paused
   #:additional-budget 50
   #:apply apply-design
   #:measure measure-design))

(define final-state
  (adaptive-strategy-state-summary
   strategy (optimization-stage-strategy-state finished)))
(define incumbent-id (hash-ref final-state 'incumbent-trial-id))
(define incumbent
  (findf (lambda (trial) (equal? (trial-id trial) incumbent-id))
         (experiment-trials experiment)))

(printf "Finished: ~a after ~a adaptive evaluations\n"
        (optimization-stage-stopping-reason finished)
        (optimization-stage-budget-used finished))
(printf "Refined best: ~s, quality ~a\n"
        (candidate->alist (trial-candidate incumbent))
        (metric-value (metric-ref (trial-measurements incumbent) 'quality)))
(printf "Proposals: ~a; measured adaptive trials: ~a; predictions stored as trials: 0\n"
        (length (stage-proposals experiment finished))
        (length (stage-trials experiment finished)))

(newline)
(displayln "Stage progress:")
(for ([summary (in-list (optimization-progress experiment))])
  (printf "  ~a: ~a evaluations, ~a (~a)\n"
          (hash-ref summary 'name)
          (hash-ref summary 'evaluations)
          (hash-ref summary 'status)
          (hash-ref summary 'stopping-reason)))

(newline)
(displayln "Adaptive trial table:")
(display-optimization-trial-table
 experiment
 #:cohort (stage-output-cohort experiment finished)
 #:parameters '(width length)
 #:metrics '(quality return-loss material)
 #:fitness policy)

;; Pass --plots to exercise the interactive convergence and tradeoff windows.
(when (member "--plots" (vector->list (current-command-line-arguments)))
  (show-optimization-convergence
   experiment policy #:title "Adaptive refinement convergence")
  (show-optimization-tradeoff
   experiment #:x 'material #:y 'quality
   #:title "Quality versus material"))
