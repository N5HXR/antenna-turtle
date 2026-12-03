#lang racket

(require rackunit
         "../antenna-turtle/private/optimization-experiment.rkt"
         "../antenna-turtle/private/optimization-fitness.rkt")

(define space
  (make-parameter-space
   (list (continuous-parameter 'length 0.5 1.0 #:units 'm))))

(define (candidate length)
  (make-candidate space `((length . ,length))))

(define (successful-trial length . metric-records)
  (make-trial
   (candidate length)
   #:status 'succeeded
   #:measurements (apply measurements metric-records)))

(define (cohort-from trials)
  (define experiment
    (make-optimization-experiment 'fitness-test space))
  (for ([trial (in-list trials)])
    (experiment-record-trial! experiment trial))
  (experiment-select experiment #:name 'test-cases))

(test-case "feasibility-first makes hard constraints authoritative"
  (define high-gain-bad-match
    (successful-trial
     0.6
     (metric 'gain 7 #:units 'dBi)
     (metric 'return-loss 10 #:units 'dB)
     (metric 'front-to-back 22 #:units 'dB)))
  (define lower-gain-good-match
    (successful-trial
     0.7
     (metric 'gain 6 #:units 'dBi)
     (metric 'return-loss 14 #:units 'dB)
     (metric 'front-to-back 20 #:units 'dB)))
  (define policy
    (fitness-policy
     #:objective (maximize 'gain)
     #:goals (list (at-least 'front-to-back 20
                             #:weight 1 #:tolerance 2))
     #:constraints (list (hard-at-least 'return-loss 12 #:tolerance 2))
     #:ranking 'feasibility-first))
  (define cases (cohort-from (list high-gain-bad-match lower-gain-good-match)))
  (check-eq? (cohort-best cases policy) lower-gain-good-match)
  (check-false (fitness-score-feasible?
                (score-trial policy high-gain-bad-match)))
  (check-true (fitness-score-feasible?
               (score-trial policy lower-gain-good-match))))

(test-case "soft goal weights combine normalized violations"
  (define trial
    (successful-trial
     0.65
     (metric 'gain 5)
     (metric 'front-to-back 16)
     (metric 'return-loss 11)))
  (define policy
    (fitness-policy
     #:objective (maximize 'gain)
     #:goals
     (list (at-least 'front-to-back 20 #:weight 3 #:tolerance 2)
           (at-least 'return-loss 12 #:weight 1 #:tolerance 1))))
  ;; Violations are 2 and 1.  The normalized weighted mean is
  ;; ((3 * 2) + (1 * 1)) / 4 = 1.75.
  (define score (score-trial policy trial))
  (check-= (fitness-score-soft-penalty score) 1.75 1e-12)
  (check-= (fitness-score-penalty score) 1.75 1e-12)
  (check-equal? (length (fitness-score-components score)) 2))

(test-case "ranking modes differ for infeasible tradeoffs"
  (define lower-hard-higher-soft
    (successful-trial
     0.6
     (metric 'gain 5)
     (metric 'match 9)
     (metric 'linearity 0)))
  (define higher-hard-lower-soft
    (successful-trial
     0.7
     (metric 'gain 5)
     (metric 'match 8)
     (metric 'linearity 10)))
  (define cases
    (cohort-from (list lower-hard-higher-soft higher-hard-lower-soft)))
  (define (policy ranking)
    (fitness-policy
     #:objective (maximize 'gain)
     #:goals (list (at-least 'linearity 10 #:tolerance 1))
     #:constraints (list (hard-at-least 'match 10 #:tolerance 1))
     #:ranking ranking))
  (check-eq? (cohort-best cases (policy 'feasibility-first))
             lower-hard-higher-soft)
  (check-eq? (cohort-best cases (policy 'weighted-penalty))
             higher-hard-lower-soft))

(test-case "the same raw trials can be reranked without mutation"
  (define high-gain-high-current
    (successful-trial 0.6 (metric 'gain 7) (metric 'current 3)))
  (define low-gain-low-current
    (successful-trial 0.8 (metric 'gain 5) (metric 'current 1)))
  (define cases
    (cohort-from (list high-gain-high-current low-gain-low-current)))
  (define gain-policy (fitness-policy #:objective (maximize 'gain)))
  (define current-policy (fitness-policy #:objective (minimize 'current)))
  (check-eq? (cohort-best cases gain-policy) high-gain-high-current)
  (check-eq? (cohort-best cases current-policy) low-gain-low-current)
  (check-equal? (map trial-id (cohort-trials cases))
                (list (trial-id high-gain-high-current)
                      (trial-id low-gain-low-current))))

(test-case "missing metric policies reject ignore or penalize explicitly"
  (define trial
    (successful-trial
     0.6
     (metric 'gain 5)
     (metric-unavailable 'front-to-back #:reason "not sampled")))
  (define (policy missing)
    (fitness-policy
     #:objective (maximize 'gain)
     #:goals
     (list (at-least 'front-to-back 20
                     #:tolerance 2
                     #:missing missing))))
  (check-false (fitness-score-eligible? (score-trial (policy 'reject) trial)))
  (check-true (fitness-score-eligible? (score-trial (policy 'ignore) trial)))
  (check-equal? (fitness-score-soft-penalty
                 (score-trial (policy 3) trial))
                3))

(test-case "failed trials are retained but never rank as winners"
  (define good
    (successful-trial 0.6 (metric 'gain 4)))
  (define failed
    (make-trial
     (candidate 0.7)
     #:status 'failed
     #:failure (make-trial-failure 'measure "solver failed")))
  (define policy (fitness-policy #:objective (maximize 'gain)))
  (define cases (cohort-from (list failed good)))
  (check-false (fitness-score-eligible? (score-trial policy failed)))
  (check-eq? (cohort-best cases policy) good))

(test-case "score tables expose component explanations"
  (define trial
    (successful-trial
     0.6
     (metric 'gain 5)
     (metric 'return-loss 10)))
  (define policy
    (fitness-policy
     #:name 'documented-policy
     #:version 3
     #:objective (maximize 'gain)
     #:constraints
     (list (hard-at-least 'return-loss 12 #:tolerance 2))))
  (define score (score-trial policy trial))
  (define row (first (cohort-score-table (cohort-from (list trial)) policy)))
  (check-equal? (fitness-score-policy-version score) 3)
  (check-equal? (fitness-score-constraint-violation score) 1)
  (check-true (string? (fitness-score-explanation score)))
  (check-equal? (hash-ref row 'feasible?) #f)
  (check-equal? (length (hash-ref row 'components)) 1))
