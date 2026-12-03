#lang racket

(require "../antenna-turtle/main.rkt")

;; A solver-free acceptance exercise for the staged optimizer API.  The
;; synthetic task has a known peak at x=2, y=-1.  Robust mode adds a small
;; quality bonus and is the only mode that satisfies the reliability
;; constraint, while light mode is cheaper under a second policy.

(define space
  (make-parameter-space
   (list (continuous-parameter 'x -3 3)
         (continuous-parameter 'y -3 3)
         (choice-parameter 'mode '(light robust)))))

(define experiment
  (make-optimization-experiment "Staged analytic search" space))

;; This box stands in for mutable antenna-model state.  The optimizer does not
;; reset it; apply-candidate deliberately establishes the complete varying
;; state before every measurement.
(define current-candidate (box #f))

(define (apply-candidate candidate)
  (set-box! current-candidate candidate))

(define (measure-candidate candidate)
  (unless (eq? candidate (unbox current-candidate))
    (error 'measure-candidate "candidate was not applied"))
  (define x (candidate-ref candidate 'x))
  (define y (candidate-ref candidate 'y))
  (define robust? (eq? (candidate-ref candidate 'mode) 'robust))
  (measurements
   (metric 'quality
           (+ 20
              (- (sqr (- x 2)))
              (- (* 2 (sqr (+ y 1))))
              (if robust? 0.5 0)))
   (metric 'reliability (if robust? 1.0 0.7))
   (metric 'cost (if robust? 4 1))))

(define quality-policy
  (fitness-policy
   #:name 'reliable-quality
   #:objective (maximize 'quality)
   #:constraints
   (list (hard-at-least 'reliability 0.8 #:tolerance 0.1))))

(define coarse-strategy
  (exhaustive-grid
   '((x 0 1 2 3)
     (y -2 -1 0)
     (mode light robust))))

(displayln "Run six coarse-grid evaluations")
(define partial
  (run-optimization-stage!
   experiment
   #:name 'coarse-grid
   #:strategy coarse-strategy
   #:budget 6
   #:apply apply-candidate
   #:measure measure-candidate))
(printf "  status: ~a (~a), evaluations: ~a / ~a\n"
        (optimization-stage-status partial)
        (optimization-stage-stopping-reason partial)
        (optimization-stage-budget-used partial)
        (length (optimization-stage-proposal-ids partial)))

(displayln "Resume the same stage through the remaining grid")
(define coarse
  (resume-optimization-stage!
   experiment partial
   #:additional-budget 24
   #:apply apply-candidate
   #:measure measure-candidate))
(printf "  status: ~a (~a), evaluations: ~a / ~a\n"
        (optimization-stage-status coarse)
        (optimization-stage-stopping-reason coarse)
        (optimization-stage-budget-used coarse)
        (length (optimization-stage-proposal-ids coarse)))

(define coarse-output (stage-output-cohort experiment coarse))
(define best-quality (cohort-best coarse-output quality-policy))
(printf "  best reliable candidate: ~s\n"
        (candidate->alist (trial-candidate best-quality)))
(printf "  quality: ~a, reliability: ~a, cost: ~a\n"
        (metric-value (trial-measurements best-quality) 'quality)
        (metric-value (trial-measurements best-quality) 'reliability)
        (metric-value (trial-measurements best-quality) 'cost))

(displayln "Rerank the same trials for minimum cost (no reevaluation)")
(define cheapest
  (cohort-best
   coarse-output
   (fitness-policy #:name 'minimum-cost #:objective (minimize 'cost))))
(printf "  cheapest candidate: ~s, cost: ~a\n"
        (candidate->alist (trial-candidate cheapest))
        (metric-value (trial-measurements cheapest) 'cost))

(displayln "Run a reproducible twelve-point space-filling stage")
(define sampled
  (run-optimization-stage!
   experiment
   #:name 'seeded-sample
   #:strategy (space-filling #:count 12 #:seed 1729)
   #:apply apply-candidate
   #:measure measure-candidate))
(define sampled-best
  (cohort-best (stage-output-cohort experiment sampled) quality-policy))
(printf "  seed: ~a, evaluations: ~a, best quality: ~a\n"
        (optimization-stage-seed sampled)
        (optimization-stage-budget-used sampled)
        (metric-value (trial-measurements sampled-best) 'quality))
