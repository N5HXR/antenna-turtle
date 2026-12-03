#lang racket

(require "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt"
         "../antenna-turtle/private/optimization-auto.rkt"
         "../antenna-turtle/private/optimization-view.rkt")

(define parameters
  (list (continuous-parameter 'width 0 10 #:units 'cm)
        (continuous-parameter 'length 0 10 #:units 'cm)))

(define (measure-design candidate)
  (define width (candidate-ref candidate 'width))
  (define length (candidate-ref candidate 'length))
  (define quality (- 20 (sqr (- width 6.3)) (sqr (- length 3.7))))
  (measurements
   (metric 'quality quality)
   (metric 'return-loss (+ 12 (/ quality 4)) #:units 'dB)
   (metric 'material (+ width length) #:units 'cm)))

(define policy
  (fitness-policy
   #:objective (maximize 'quality)
   #:goals
   (list (at-least 'return-loss 15 #:weight 1 #:tolerance 1))))

(define experiment
  (auto-optimize
   ;; The analytic example has no geometry to build.  A real campaign supplies
   ;; its parameterized antenna builder here instead of void.
   void
   #:name 'minimal-automatic-example
   #:parameters parameters
   #:measure measure-design
   #:fitness policy
   #:budget 32
   #:seed 1729))

;; The facade reports each completed measurement and its stage decisions while
;; it runs.  Add #:silent? #t above for unattended or machine-consumed runs.
;; Color defaults to automatic REPL/terminal detection; #:color? #t or #f
;; overrides it.

(displayln (explain-auto-optimization experiment))
(newline)
(display-optimization-trial-table
 experiment #:parameters '(width length)
 #:metrics '(quality return-loss material) #:fitness policy)

(when (member "--plots" (vector->list (current-command-line-arguments)))
  (show-optimization-convergence experiment policy)
  (show-optimization-tradeoff experiment #:x 'material #:y 'quality))
