#lang antenna-turtle

;; Small real-solver optimizer example.  Unlike the analytic acceptance
;; examples, every evaluation runs NEC2C, so this is an explicit opt-in run.
(model title "NEC2C dipole optimization"
       frequency 14.1
       max-length {wavelength / 50}
       ground real)

(define (build-dipole candidate)
  (clear-wires)
  (move up (candidate-ref candidate 'height))
  (with-wire
    (spread left (candidate-ref candidate 'length) feed center)))

(define parameters
  (list
   (continuous-parameter
    'length {1/3 * wavelength} {2/3 * wavelength}
    #:units 'm #:description "overall dipole length")
   (continuous-parameter
    'height {1/10 * wavelength} {3/4 * wavelength}
    #:units 'm #:description "height above real ground")))

(define (measure-dipole _candidate)
  (define sweep (nec2c-vswr-sweep 10 18))
  (define pattern (nec2c-radiation-grid))
  (measurements
   (metric 'gain (maximum-gain pattern) #:units 'dBi)
   (metric 'return-loss (return-loss-at sweep 14.1) #:units 'dB)
   (attachment 'sweep sweep)
   (attachment 'pattern pattern)))

(define policy
  (fitness-policy
   #:objective (maximize 'gain)
   #:goals
   (list (at-least 'return-loss 12 #:weight 1 #:tolerance 1))))

(define experiment
  (auto-optimize
   build-dipole
   #:name 'nec2c-dipole
   #:parameters parameters
   #:measure measure-dipole
   #:fitness policy
   #:budget 32
   #:seed 1729))

(displayln (explain-auto-optimization experiment))
(newline)
(display-optimization-trial-table
 experiment
 #:parameters '(length height)
 #:metrics '(gain return-loss)
 #:fitness policy)

(define summary (auto-optimization-summary experiment))
(define winner-id (hash-ref summary 'winner-trial-id))
(define winner
  (findf (lambda (trial) (equal? (trial-id trial) winner-id))
         (experiment-trials experiment)))

(when (member "--plots" (vector->list (current-command-line-arguments)))
  (show-optimization-convergence experiment policy)
  (show-optimization-tradeoff experiment #:x 'gain #:y 'return-loss))

(when (and winner
           (member "--winner" (vector->list (current-command-line-arguments))))
  (define result (trial-measurements winner))
  (show-return-loss-sweep (attachment-value (attachment-ref result 'sweep)))
  (show-radiation-pattern-opengl
   (attachment-value (attachment-ref result 'pattern))))
