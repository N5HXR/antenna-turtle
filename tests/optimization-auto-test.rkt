#lang racket

(require rackunit
         "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt"
         "../antenna-turtle/private/optimization-stage.rkt"
         "../antenna-turtle/private/optimization-auto.rkt")

(define parameters
  (list (continuous-parameter 'x -4 4)
        (continuous-parameter 'y -4 4)))

(define (measure-point candidate)
  (define x (candidate-ref candidate 'x))
  (define y (candidate-ref candidate 'y))
  (measurements
   (metric 'quality (- 20 (sqr (- x 1.3)) (sqr (+ y 0.7))))
   (metric 'cost (+ (abs x) (abs y)))))

(define policy
  (fitness-policy #:objective (maximize 'quality)))

(test-case "automatic facade returns the complete inspectable experiment"
  (define applied 0)
  (define experiment
    (auto-optimize
     (lambda (_candidate) (set! applied (add1 applied)))
     #:name 'automatic-test
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 24
     #:initial-count 8
     #:seed 1729
     #:silent? #t))
  (check-true (optimization-experiment? experiment))
  (check-equal? applied (length (experiment-trials experiment)))
  (check-true (<= applied 24))
  (check-equal? (length (experiment-stages experiment)) 2)
  (define summary (auto-optimization-summary experiment))
  (check-equal? (hash-ref summary 'requested-budget) 24)
  (check-equal? (hash-ref summary 'initial-count) 8)
  (check-equal? (hash-ref summary 'refinement-budget) 16)
  (check-true (pair? (hash-ref summary 'winner-candidate)))
  (check-true (regexp-match? #rx"Selected candidate"
                             (explain-auto-optimization experiment)))
  ;; Automatic use is not a dead end: continue the returned experiment with
  ;; the expert API and its original parameter space.
  (define continuation
    (run-optimization-stage!
     experiment
     #:name 'manual-follow-up
     #:strategy
     (manual-search
      (list
       (make-candidate
        (optimization-experiment-parameter-space experiment)
        '((x . 1.3) (y . -0.7)))))
     #:apply void
     #:measure measure-point))
  (check-equal? (optimization-stage-status continuation) 'completed)
  (check-equal? (length (experiment-stages experiment)) 3))

(test-case "automatic defaults are deterministic and budget-explicit"
  (define (run)
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 12
     #:seed 44
     #:silent? #t))
  (define first (run))
  (define second (run))
  (check-equal?
   (map (compose candidate->alist trial-candidate)
        (experiment-trials first))
   (map (compose candidate->alist trial-candidate)
        (experiment-trials second)))
  (check-equal? (hash-ref (auto-optimization-summary first) 'initial-count) 8)
  (check-exn
   exn:fail?
   (lambda ()
     (auto-optimize void
                    #:parameters parameters
                    #:measure measure-point
                    #:fitness policy
                    #:budget 0
                    #:silent? #t))))

(test-case "a single-evaluation budget produces a valid inspectable campaign"
  (define experiment
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1
     #:silent? #t))
  (define summary (auto-optimization-summary experiment))
  (check-equal? (hash-ref summary 'used-budget) 1)
  (check-equal? (length (experiment-stages experiment)) 1)
  (check-equal? (hash-ref summary 'refinement-budget) 0))

(test-case "automatic facade reports trials and stage decisions live"
  (define output (open-output-string))
  (parameterize ([current-output-port output])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 4
     #:initial-count 2
     #:seed 44))
  (define text (get-output-string output))
  (check-regexp-match #rx"Optimization plan: 4 evaluations" text)
  (check-regexp-match #rx"\\[optimization 1/4\\] x=" text)
  (check-regexp-match #rx"quality=" text)
  (check-regexp-match #rx"Initial incumbent:" text)
  (check-regexp-match #rx"Refinement neighborhood:" text)
  (check-regexp-match #rx"Selected candidate after" text))

(test-case "silent automatic facade emits no live progress"
  (define output (open-output-string))
  (parameterize ([current-output-port output])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 2
     #:initial-count 1
     #:silent? #t))
  (check-equal? (get-output-string output) ""))

(test-case "color can be forced on or off independently of port detection"
  (define colored-output (open-output-string))
  (parameterize ([current-output-port colored-output])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1
     #:color? #t))
  (define colored (get-output-string colored-output))
  (check-true (string-contains? colored "\u001b[36mOptimization\u001b[0m"))
  (check-true (string-contains? colored "\u001b[97m1\u001b[0m"))
  (check-true (string-contains? colored "\u001b[2m:\u001b[0m"))

  (define plain-output (open-output-string))
  (parameterize ([current-output-port plain-output])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1
     #:color? #f))
  (check-false (string-contains? (get-output-string plain-output) "\u001b[")))

(test-case "automatic color recognizes a Racket Mode REPL output port"
  ;; This has the same object name and output-port wrapper shape used by
  ;; Racket Mode, without making the test depend on a running Emacs process.
  (struct repl-output-port (port) #:property prop:output-port 0)
  (define captured (open-output-string))
  (define environment
    (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! environment #"NO_COLOR" #f)
  ;; A graphical Emacs session may correctly advertise TERM=dumb: Racket
  ;; Mode is not a terminal, but its output filter still interprets ANSI.
  (environment-variables-set! environment #"TERM" #"dumb")
  (parameterize ([current-environment-variables environment]
                 [current-output-port (repl-output-port captured)])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1))
  (check-true (string-contains? (get-output-string captured) "\u001b[36m")))

(test-case "automatic color recognizes Emacs while preserving redirections"
  (struct emacs-output-port (port) #:property prop:output-port 0)
  (define environment
    (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! environment #"NO_COLOR" #f)
  (environment-variables-set! environment #"TERM" #"dumb")
  (environment-variables-set! environment #"INSIDE_EMACS" #"30.1,comint")

  (define emacs-output (open-output-string))
  (parameterize ([current-environment-variables environment]
                 [current-output-port (emacs-output-port emacs-output)])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1))
  (check-true (string-contains? (get-output-string emacs-output) "\u001b[36m"))

  ;; The same Emacs environment must not add ANSI to an explicitly captured
  ;; string port.
  (define redirected-output (open-output-string))
  (parameterize ([current-environment-variables environment]
                 [current-output-port redirected-output])
    (auto-optimize
     void
     #:parameters parameters
     #:measure measure-point
     #:fitness policy
     #:budget 1))
  (check-false
   (string-contains? (get-output-string redirected-output) "\u001b[")))
