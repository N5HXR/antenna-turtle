#lang racket/base

(require racket/list
         racket/generic
         racket/match
         "optimization-experiment.rkt"
         "optimization-fitness.rkt")

(provide
 manual-search
 exhaustive-grid
 space-filling
 local-refinement
 optimization-strategy?
 adaptive-strategy?
 gen:adaptive-optimization-strategy
 adaptive-optimization-strategy?
 adaptive-strategy-kind
 adaptive-strategy-initialize
 adaptive-strategy-next
 adaptive-strategy-observe-batch
 adaptive-strategy-finished-reason
 adaptive-strategy-describe-state
 adaptive-strategy-description
 strategy-context?
 strategy-context-experiment
 strategy-context-stage-id
 strategy-context-input-cohort
 strategy-context-budget-limit
 strategy-context-budget-used
 strategy-context-budget-remaining
 strategy-observation?
 strategy-observation-proposal
 strategy-observation-trial
 strategy-step-proposals
 strategy-step-proposals?
 strategy-step-proposals-proposals
 strategy-step-proposals-state
 strategy-step-stop
 strategy-step-stop?
 strategy-step-stop-reason
 strategy-step-stop-state
 strategy-name
 strategy-candidate-count
 strategy-proposals
 run-optimization-stage!
 resume-optimization-stage!
 run-adaptive-stage!
 resume-adaptive-stage!
 adaptive-strategy-start
 adaptive-strategy-propose
 adaptive-strategy-observe
 adaptive-strategy-stop-reason
 adaptive-strategy-state-summary
 stage-proposals
 stage-trials
 stage-output-cohort
 stage-summary)

;; Public extension protocol.  Ordinary optimizer users never need these
;; records: they let an independently implemented adaptive engine participate
;; in the same stage runner without adding a new case to this module.
(struct strategy-context
  (experiment stage-id input-cohort budget-limit budget-used budget-remaining)
  #:transparent)
(struct strategy-observation (proposal trial) #:transparent)
(struct strategy-step-proposals (proposals state) #:transparent
  #:guard
  (lambda (proposals state _type)
    (unless (and (list? proposals) (pair? proposals) (andmap proposal? proposals))
      (raise-argument-error
       'strategy-step-proposals "non-empty (listof proposal?)" proposals))
    (values proposals state)))
(struct strategy-step-stop (reason state) #:transparent
  #:guard
  (lambda (reason state _type)
    (unless (symbol? reason)
      (raise-argument-error 'strategy-step-stop "symbol?" reason))
    (values reason state)))

(define-generics adaptive-optimization-strategy
  (adaptive-strategy-kind adaptive-optimization-strategy)
  (adaptive-strategy-initialize adaptive-optimization-strategy context)
  (adaptive-strategy-next adaptive-optimization-strategy state context)
  (adaptive-strategy-observe-batch
   adaptive-optimization-strategy state observations context)
  (adaptive-strategy-finished-reason
   adaptive-optimization-strategy state context)
  (adaptive-strategy-describe-state
   adaptive-optimization-strategy state context)
  (adaptive-strategy-description adaptive-optimization-strategy))

(struct manual-strategy (candidates) #:transparent)
(struct grid-strategy (assignments) #:transparent)
(struct space-filling-strategy (count seed) #:transparent)
(struct local-refinement-strategy
  (fitness rounds initial-fraction shrink minimum-fraction)
  #:transparent
  #:methods gen:adaptive-optimization-strategy
  [(define (adaptive-strategy-kind _strategy) 'local-refinement)
   (define (adaptive-strategy-initialize strategy context)
     (local-refinement-start
      strategy
      (strategy-context-experiment context)
      (strategy-context-input-cohort context)))
   (define (adaptive-strategy-next strategy state context)
     (define-values (proposal next-state)
       (local-refinement-propose
        strategy state
        (strategy-context-experiment context)
        (strategy-context-stage-id context)))
     (if proposal
         (strategy-step-proposals (list proposal) next-state)
         (strategy-step-stop
          (or (local-refinement-stop-reason strategy next-state)
              'no-proposal)
          next-state)))
   (define (adaptive-strategy-observe-batch strategy state observations context)
     (for/fold ([current state]) ([observation (in-list observations)])
       (local-refinement-observe
        strategy current (strategy-observation-trial observation)
        (strategy-context-experiment context))))
   (define (adaptive-strategy-finished-reason strategy state _context)
     (local-refinement-stop-reason strategy state))
   (define (adaptive-strategy-describe-state strategy state _context)
     (local-refinement-state-summary strategy state))
   (define (adaptive-strategy-description strategy)
     (hasheq 'kind 'local-refinement
             'rounds (local-refinement-strategy-rounds strategy)
             'initial-fraction
             (local-refinement-strategy-initial-fraction strategy)
             'shrink (local-refinement-strategy-shrink strategy)
             'minimum-fraction
             (local-refinement-strategy-minimum-fraction strategy)))])

(struct local-refinement-state
  (incumbent fraction round moves visited last-move evaluations)
  #:transparent)

(define (adaptive-strategy? value)
  (adaptive-optimization-strategy? value))

(define (optimization-strategy? value)
  (or (manual-strategy? value)
      (grid-strategy? value)
      (space-filling-strategy? value)
      (adaptive-strategy? value)))

(define (local-refinement #:fitness fitness
                          #:rounds [rounds 4]
                          #:initial-fraction [initial-fraction 1/8]
                          #:shrink [shrink 1/2]
                          #:minimum-fraction [minimum-fraction 1/1000])
  (unless (fitness-policy? fitness)
    (raise-argument-error 'local-refinement "fitness-policy?" fitness))
  (unless (exact-positive-integer? rounds)
    (raise-argument-error 'local-refinement "exact-positive-integer?" rounds))
  (for ([value (in-list (list initial-fraction shrink minimum-fraction))]
        [name (in-list '(initial-fraction shrink minimum-fraction))])
    (unless (and (real? value) (> value 0) (<= value 1))
      (raise-arguments-error
       'local-refinement "fractions must be in (0, 1]" name value)))
  (local-refinement-strategy
   fitness rounds initial-fraction shrink minimum-fraction))

(define (manual-search candidates)
  (unless (and (list? candidates) (andmap candidate? candidates))
    (raise-argument-error 'manual-search "(listof candidate?)" candidates))
  (define ids (map candidate-id candidates))
  (unless (= (length ids) (length (remove-duplicates ids equal?)))
    (raise-arguments-error
     'manual-search "candidate identifiers must be unique" "ids" ids))
  (manual-strategy candidates))

(define (exhaustive-grid assignments)
  (unless (and (list? assignments)
               (andmap (lambda (entry)
                         (and (pair? entry)
                              (symbol? (car entry))
                              (list? (cdr entry))
                              (pair? (cdr entry))))
                       assignments))
    (raise-argument-error
     'exhaustive-grid
     "association list mapping parameter symbols to non-empty value lists"
     assignments))
  (define names (map car assignments))
  (unless (= (length names) (length (remove-duplicates names eq?)))
    (raise-arguments-error
     'exhaustive-grid "parameter names must be unique" "names" names))
  (grid-strategy assignments))

(define (space-filling #:count count #:seed seed)
  (unless (exact-positive-integer? count)
    (raise-argument-error 'space-filling "exact-positive-integer?" count))
  (unless (exact-integer? seed)
    (raise-argument-error 'space-filling "exact-integer?" seed))
  (space-filling-strategy count seed))

(define (strategy-name strategy)
  (cond
    [(manual-strategy? strategy) 'manual]
    [(grid-strategy? strategy) 'exhaustive-grid]
    [(space-filling-strategy? strategy) 'space-filling]
    [(adaptive-strategy? strategy) (adaptive-strategy-kind strategy)]
    [else (raise-argument-error 'strategy-name "optimization-strategy?" strategy)]))

(define (strategy-candidate-count strategy)
  (when (adaptive-strategy? strategy)
    (raise-arguments-error
     'strategy-candidate-count
     "adaptive strategies do not have a candidate count before evaluation"
     "strategy" (strategy-name strategy)))
  (cond
    [(manual-strategy? strategy) (length (manual-strategy-candidates strategy))]
    [(grid-strategy? strategy)
     (for/product ([entry (in-list (grid-strategy-assignments strategy))])
       (length (cdr entry)))]
    [(space-filling-strategy? strategy) (space-filling-strategy-count strategy)]
    [else
     (raise-argument-error
      'strategy-candidate-count "optimization-strategy?" strategy)]))

(define (cartesian-product value-lists)
  (if (null? value-lists)
      (list '())
      (for*/list ([value (in-list (car value-lists))]
                  [rest (in-list (cartesian-product (cdr value-lists)))])
        (cons value rest))))

(define (grid-candidates space strategy)
  (define parameters (parameter-space-parameters space))
  (define assignments (grid-strategy-assignments strategy))
  (define expected-names (map parameter-name parameters))
  (define supplied-names (map car assignments))
  (unless (and (= (length expected-names) (length supplied-names))
               (andmap (lambda (name) (memq name supplied-names)) expected-names))
    (raise-arguments-error
     'strategy-proposals
     "grid must provide values for exactly the experiment parameters"
     "expected" expected-names
     "supplied" supplied-names))
  (define ordered-value-lists
    (for/list ([name (in-list expected-names)])
      (cdr (assq name assignments))))
  (for/list ([values (in-list (cartesian-product ordered-value-lists))])
    (make-candidate space (map cons expected-names values))))

(define (continuous-samples domain count)
  (define minimum (car domain))
  (define maximum (cdr domain))
  (define span (- maximum minimum))
  (for/list ([stratum (in-list (shuffle (range count)))])
    (+ minimum (* span (/ (+ stratum (random)) count)))))

(define (integer-samples domain count)
  (define minimum (car domain))
  (define maximum (cdr domain))
  (define width (add1 (- maximum minimum)))
  (for/list ([stratum (in-list (shuffle (range count)))])
    (+ minimum
       (min (sub1 width)
            (inexact->exact
             (floor (* width (/ (+ stratum (random)) count))))))))

(define (choice-samples choices count)
  (define repeated
    (for/list ([index (in-range count)])
      (list-ref choices (modulo index (length choices)))))
  (shuffle repeated))

(define (space-filling-candidates space strategy)
  (define count (space-filling-strategy-count strategy))
  (define generator (make-pseudo-random-generator))
  (parameterize ([current-pseudo-random-generator generator])
    (random-seed (space-filling-strategy-seed strategy))
    (define columns
      (for/list ([parameter (in-list (parameter-space-parameters space))])
        (case (parameter-kind parameter)
          [(continuous) (continuous-samples (parameter-domain parameter) count)]
          [(integer) (integer-samples (parameter-domain parameter) count)]
          [(choice) (choice-samples (parameter-domain parameter) count)])))
    (for/list ([index (in-range count)])
      (make-candidate
       space
       (for/list ([parameter (in-list (parameter-space-parameters space))]
                  [column (in-list columns)])
         (cons (parameter-name parameter) (list-ref column index)))))))

(define (strategy-candidates experiment strategy)
  (define space (optimization-experiment-parameter-space experiment))
  (cond
    [(manual-strategy? strategy)
     ;; Revalidate values against this experiment's parameter space; a manual
     ;; candidate may have originated in another experiment.
     (for/list ([candidate (in-list (manual-strategy-candidates strategy))])
       (make-candidate space (candidate->alist candidate) #:id (candidate-id candidate)))]
    [(grid-strategy? strategy) (grid-candidates space strategy)]
    [(space-filling-strategy? strategy)
     (space-filling-candidates space strategy)]
    [else
     (raise-argument-error
      'strategy-proposals "optimization-strategy?" strategy)]))

(define (strategy-proposals experiment stage-id strategy)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'strategy-proposals "optimization-experiment?" experiment))
  (unless (optimization-strategy? strategy)
    (raise-argument-error
     'strategy-proposals "optimization-strategy?" strategy))
  (when (adaptive-strategy? strategy)
    (raise-arguments-error
     'strategy-proposals
     "adaptive strategies propose incrementally; use adaptive-strategy-propose"
     "strategy" (strategy-name strategy)))
  (for/list ([candidate (in-list (strategy-candidates experiment strategy))]
             [index (in-naturals)])
    (make-proposal
     candidate
     #:stage-id stage-id
     #:provenance
     (hasheq 'strategy (strategy-name strategy)
             'index index
             'seed (and (space-filling-strategy? strategy)
                        (space-filling-strategy-seed strategy))))))

(define (record-by-id records id accessor)
  (findf (lambda (record) (equal? (accessor record) id)) records))

(define (stage-proposals experiment stage)
  (for/list ([id (in-list (optimization-stage-proposal-ids stage))])
    (or (record-by-id (experiment-proposals experiment) id proposal-id)
        (raise-arguments-error
         'stage-proposals "stage references an unknown proposal" "id" id))))

(define (stage-trials experiment stage)
  (for/list ([id (in-list (optimization-stage-trial-ids stage))])
    (or (record-by-id (experiment-trials experiment) id trial-id)
        (raise-arguments-error
         'stage-trials "stage references an unknown trial" "id" id))))

(define (stage-output-cohort experiment stage)
  (define id (optimization-stage-output-cohort-id stage))
  (and id
       (or (record-by-id (experiment-cohorts experiment) id cohort-id)
           (raise-arguments-error
            'stage-output-cohort "stage references an unknown cohort" "id" id))))

(define (stage-copy stage
                    #:status [status (optimization-stage-status stage)]
                    #:output-cohort-id
                    [output-cohort-id (optimization-stage-output-cohort-id stage)]
                    #:trial-ids [trial-ids (optimization-stage-trial-ids stage)]
                    #:budget-limit
                    [budget-limit (optimization-stage-budget-limit stage)]
                    #:budget-used [budget-used (optimization-stage-budget-used stage)]
                    #:stopping-reason
                    [stopping-reason (optimization-stage-stopping-reason stage)]
                    #:strategy-state
                    [strategy-state (optimization-stage-strategy-state stage)]
                    #:proposal-ids
                    [proposal-ids (optimization-stage-proposal-ids stage)])
  (make-optimization-stage
   (optimization-stage-experiment-id stage)
   (optimization-stage-name stage)
   #:id (optimization-stage-id stage)
   #:status status
   #:strategy (optimization-stage-strategy stage)
   #:strategy-state strategy-state
   #:input-cohort-id (optimization-stage-input-cohort-id stage)
   #:output-cohort-id output-cohort-id
   #:proposal-ids proposal-ids
   #:trial-ids trial-ids
   #:budget-limit budget-limit
   #:budget-used budget-used
   #:seed (optimization-stage-seed stage)
   #:stopping-reason stopping-reason
   #:metadata (optimization-stage-metadata stage)))

(define (elapsed-seconds started-at)
  (/ (- (current-inexact-milliseconds) started-at) 1000.0))

(define (completed-trial running status
                         #:measurements [result #f]
                         #:failure [failure #f]
                         #:metadata [metadata (trial-metadata running)])
  (make-trial
   (trial-candidate running)
   #:id (trial-id running)
   #:status status
   #:measurements result
   #:failure failure
   #:stage-id (trial-stage-id running)
   #:started-at (trial-started-at running)
   #:duration (elapsed-seconds (trial-started-at running))
   #:metadata metadata))

(define (evaluate-proposal! experiment stage proposal apply-candidate measure-candidate)
  (define started-at (current-inexact-milliseconds))
  (define proposal-trial-metadata
    (hasheq 'proposal-id (proposal-id proposal)
            'proposal-provenance (proposal-provenance proposal)))
  (define running
    (make-trial
     (proposal-candidate proposal)
     #:status 'running
     #:stage-id (optimization-stage-id stage)
     #:started-at started-at
     #:metadata proposal-trial-metadata))
  (experiment-record-trial! experiment running)
  (define phase 'apply)
  (define completed
    (with-handlers
        ([exn:break?
          (lambda (error)
            (completed-trial
             running 'interrupted
             #:metadata
             (hash-set proposal-trial-metadata
                       'message (exn-message error))))]
         [exn:fail?
          (lambda (error)
            (completed-trial
             running 'failed
             #:failure
             (make-trial-failure
              phase (exn-message error) #:details error)))])
      (apply-candidate (proposal-candidate proposal))
      (set! phase 'measure)
      (define result (measure-candidate (proposal-candidate proposal)))
      (unless (measurements? result)
        (raise-arguments-error
         'run-optimization-stage!
         "measurement procedure must return measurements"
         "result" result))
      (completed-trial running 'succeeded #:measurements result)))
  (experiment-update-trial! experiment completed)
  completed)

(define (validate-run-procedures who apply-candidate measure-candidate on-error)
  (unless (and (procedure? apply-candidate)
               (procedure-arity-includes? apply-candidate 1))
    (raise-argument-error who "one-argument candidate application procedure"
                          apply-candidate))
  (unless (and (procedure? measure-candidate)
               (procedure-arity-includes? measure-candidate 1))
    (raise-argument-error who "one-argument measurement procedure"
                          measure-candidate))
  (unless (memq on-error '(continue stop))
    (raise-argument-error who "(or/c 'continue 'stop)" on-error)))

(define (finish-stage! experiment stage trials status stopping-reason budget-limit)
  (define cohort
    (experiment-add-cohort!
     experiment
     (format "~a output" (optimization-stage-name stage))
     trials
     #:metadata (hasheq 'stage-id (optimization-stage-id stage))))
  (define completed
    (stage-copy
     stage
     #:status status
     #:output-cohort-id (cohort-id cohort)
     #:trial-ids (map trial-id trials)
     #:budget-limit budget-limit
     #:budget-used (length trials)
     #:stopping-reason stopping-reason))
  (experiment-update-stage! experiment completed)
  completed)

(define (evaluate-stage-range! experiment stage proposals budget
                               apply-candidate measure-candidate on-error)
  (define previous-trials (stage-trials experiment stage))
  (define evaluated-candidate-ids
    (map (lambda (trial) (candidate-id (trial-candidate trial))) previous-trials))
  (define remaining
    (filter (lambda (proposal)
              (not (member (candidate-id (proposal-candidate proposal))
                           evaluated-candidate-ids)))
            proposals))
  (define commissioned (take remaining (min budget (length remaining))))
  (define new-trials '())
  (define stop-reason #f)
  (for ([proposal (in-list commissioned)] #:break stop-reason)
    (define trial
      (evaluate-proposal!
       experiment stage proposal apply-candidate measure-candidate))
    (set! new-trials (append new-trials (list trial)))
    (cond
      [(eq? (trial-status trial) 'interrupted)
       (set! stop-reason 'interrupted)]
      [(and (eq? (trial-status trial) 'failed) (eq? on-error 'stop))
       (set! stop-reason 'trial-failure)]))
  (define all-trials (append previous-trials new-trials))
  (define used (length all-trials))
  (define all-proposals-used? (= used (length proposals)))
  (define-values (status reason)
    (cond
      [(eq? stop-reason 'interrupted) (values 'interrupted 'interrupted)]
      [(eq? stop-reason 'trial-failure) (values 'stopped 'trial-failure)]
      [all-proposals-used? (values 'completed 'completed)]
      [else (values 'stopped 'budget-exhausted)]))
  (finish-stage!
   experiment stage all-trials status reason
   (if (null? previous-trials)
       (optimization-stage-budget-limit stage)
       (min (length proposals)
            (+ (or (optimization-stage-budget-limit stage) 0) budget)))))

(define (run-optimization-stage! experiment
                                 #:name name
                                 #:strategy strategy
                                 #:from [input-cohort #f]
                                 #:apply apply-candidate
                                 #:measure measure-candidate
                                 #:budget [budget #f]
                                 #:on-error [on-error 'continue]
                                 #:metadata [metadata #hasheq()])
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'run-optimization-stage! "optimization-experiment?" experiment))
  (unless (optimization-strategy? strategy)
    (raise-argument-error
     'run-optimization-stage! "optimization-strategy?" strategy))
  (when (adaptive-strategy? strategy)
    (raise-arguments-error
     'run-optimization-stage!
     "adaptive strategies require run-adaptive-stage!"
     "strategy" (strategy-name strategy)))
  (when input-cohort
    (unless (cohort? input-cohort)
      (raise-argument-error 'run-optimization-stage! "cohort? or #f" input-cohort))
    (unless (equal? (cohort-experiment-id input-cohort)
                    (optimization-experiment-id experiment))
      (raise-arguments-error
       'run-optimization-stage! "input cohort belongs to another experiment"
       "cohort-experiment-id" (cohort-experiment-id input-cohort)
       "experiment-id" (optimization-experiment-id experiment))))
  (validate-run-procedures
   'run-optimization-stage! apply-candidate measure-candidate on-error)
  (define count (strategy-candidate-count strategy))
  (define requested-budget (or budget count))
  (unless (exact-nonnegative-integer? requested-budget)
    (raise-argument-error
     'run-optimization-stage! "exact-nonnegative-integer? budget" requested-budget))
  (define actual-budget (min count requested-budget))
  (define seed
    (and (space-filling-strategy? strategy)
         (space-filling-strategy-seed strategy)))
  (define initial
    (experiment-add-stage!
     experiment name
     #:status 'running
     #:strategy strategy
     #:input-cohort-id (and input-cohort (cohort-id input-cohort))
     #:budget-limit actual-budget
     #:seed seed
     #:metadata metadata))
  (define proposals (strategy-proposals experiment (optimization-stage-id initial)
                                        strategy))
  (for ([proposal (in-list proposals)])
    (experiment-record-proposal! experiment proposal))
  (define staged
    (stage-copy initial #:status 'running
                #:stopping-reason #f
                #:trial-ids '()))
  ;; stage-copy preserves the old empty proposal list, so construct the one
  ;; transition that installs the generated proposal IDs explicitly.
  (define with-proposals
    (make-optimization-stage
     (optimization-stage-experiment-id staged)
     (optimization-stage-name staged)
     #:id (optimization-stage-id staged)
     #:status 'running
     #:strategy strategy
     #:input-cohort-id (optimization-stage-input-cohort-id staged)
     #:proposal-ids (map proposal-id proposals)
     #:budget-limit actual-budget
     #:seed seed
     #:metadata metadata))
  (experiment-update-stage! experiment with-proposals)
  (evaluate-stage-range!
   experiment with-proposals proposals actual-budget
   apply-candidate measure-candidate on-error))

(define (resume-optimization-stage! experiment stage
                                    #:apply apply-candidate
                                    #:measure measure-candidate
                                    #:additional-budget additional-budget
                                    #:on-error [on-error 'continue])
  (validate-run-procedures
   'resume-optimization-stage! apply-candidate measure-candidate on-error)
  (define current-stage
    (record-by-id (experiment-stages experiment)
                  (optimization-stage-id stage)
                  optimization-stage-id))
  (unless current-stage
    (raise-arguments-error
     'resume-optimization-stage! "stage does not belong to the experiment"
     "stage-id" (optimization-stage-id stage)))
  (unless (equal? current-stage stage)
    (raise-arguments-error
     'resume-optimization-stage!
     "stage handle is stale; resume the latest stage record"
     "stage-id" (optimization-stage-id stage)
     "current-status" (optimization-stage-status current-stage)))
  (unless (and (exact-positive-integer? additional-budget))
    (raise-argument-error
     'resume-optimization-stage! "exact-positive-integer?" additional-budget))
  (unless (memq (optimization-stage-status current-stage) '(stopped interrupted))
    (raise-arguments-error
     'resume-optimization-stage!
     "only a stopped or interrupted stage can be resumed"
     "status" (optimization-stage-status current-stage)))
  (define proposals (stage-proposals experiment current-stage))
  (when (= (length (stage-trials experiment current-stage)) (length proposals))
    (raise-arguments-error
     'resume-optimization-stage! "stage has no unevaluated proposals"
     "stage-id" (optimization-stage-id current-stage)))
  (define running
    (stage-copy current-stage #:status 'running #:stopping-reason #f))
  (experiment-update-stage! experiment running)
  (evaluate-stage-range!
   experiment running proposals additional-budget
   apply-candidate measure-candidate on-error))

;; -------------------------------------------------------------------------
;; Incremental adaptive strategies
;; -------------------------------------------------------------------------

(define (candidate-values-with values name replacement)
  (for/list ([entry (in-list values)])
    (if (eq? (car entry) name)
        (cons name replacement)
        entry)))

(define (numeric-neighbors parameter value fraction)
  (define domain (parameter-domain parameter))
  (define minimum (car domain))
  (define maximum (cdr domain))
  (define raw-step (* (- maximum minimum) fraction))
  (define step
    (if (eq? (parameter-kind parameter) 'integer)
        (max 1 (inexact->exact (round raw-step)))
        raw-step))
  (remove-duplicates
   (filter (lambda (next) (not (= next value)))
           (list (max minimum (- value step))
                 (min maximum (+ value step))))
   =))

(define (refinement-moves space incumbent fraction visited)
  (define values (candidate->alist (trial-candidate incumbent)))
  (for*/list
      ([parameter (in-list (parameter-space-parameters space))]
       [next (in-list
              (case (parameter-kind parameter)
                [(continuous integer)
                 (numeric-neighbors
                  parameter (candidate-ref (trial-candidate incumbent)
                                           (parameter-name parameter))
                  fraction)]
                [(choice)
                 (remove
                  (candidate-ref (trial-candidate incumbent)
                                 (parameter-name parameter))
                  (parameter-domain parameter)
                  equal?)]))]
       #:unless
       (member (candidate-values-with values (parameter-name parameter) next)
               visited equal?))
    (hasheq 'parameter (parameter-name parameter)
            'value next
            'values (candidate-values-with values
                                           (parameter-name parameter) next))))

(define (local-refinement-start strategy experiment input-cohort)
  (unless (adaptive-strategy? strategy)
    (raise-argument-error
     'local-refinement-start "adaptive-strategy?" strategy))
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'local-refinement-start "optimization-experiment?" experiment))
  (unless (cohort? input-cohort)
    (raise-argument-error 'local-refinement-start "cohort?" input-cohort))
  (define fitness (local-refinement-strategy-fitness strategy))
  (define incumbent (cohort-best input-cohort fitness))
  (unless incumbent
    (raise-arguments-error
     'local-refinement-start
     "input cohort must contain an eligible successful trial"
     "cohort" (cohort-name input-cohort)))
  (define visited
    (map (compose candidate->alist trial-candidate)
         (cohort-trials input-cohort)))
  (define fraction (local-refinement-strategy-initial-fraction strategy))
  (local-refinement-state
   incumbent fraction 0
   (refinement-moves
    (optimization-experiment-parameter-space experiment)
    incumbent fraction visited)
   visited #f 0))

(define (local-refinement-stop-reason strategy state)
  (unless (and (adaptive-strategy? strategy)
               (local-refinement-state? state))
    (raise-arguments-error
     'local-refinement-stop-reason
     "strategy and state must be an adaptive strategy pair"
     "strategy" strategy "state" state))
  (cond
    [(>= (local-refinement-state-round state)
         (local-refinement-strategy-rounds strategy))
     'round-limit]
    [(< (local-refinement-state-fraction state)
        (local-refinement-strategy-minimum-fraction strategy))
     'minimum-step]
    [else #f]))

(define (advance-empty-refinement strategy experiment state)
  (let loop ([current state])
    (cond
      [(local-refinement-stop-reason strategy current) current]
      [(pair? (local-refinement-state-moves current)) current]
      [else
       (define next-fraction
         (* (local-refinement-state-fraction current)
            (local-refinement-strategy-shrink strategy)))
       (define next-round (add1 (local-refinement-state-round current)))
       (define next
         (struct-copy
          local-refinement-state current
          [fraction next-fraction]
          [round next-round]
          [moves
           (refinement-moves
            (optimization-experiment-parameter-space experiment)
            (local-refinement-state-incumbent current)
            next-fraction
            (local-refinement-state-visited current))]))
       (loop next)])))

(define (local-refinement-propose strategy state experiment stage-id)
  (unless (adaptive-strategy? strategy)
    (raise-argument-error
     'local-refinement-propose "adaptive-strategy?" strategy))
  (define ready (advance-empty-refinement strategy experiment state))
  (define reason (local-refinement-stop-reason strategy ready))
  (if reason
      (values #f ready)
      (let* ([move (car (local-refinement-state-moves ready))]
             [candidate-values (hash-ref move 'values)]
             [candidate
              (make-candidate
               (optimization-experiment-parameter-space experiment)
               candidate-values)]
             [proposal
              (make-proposal
               candidate
               #:stage-id stage-id
               #:provenance
               (hasheq
                'strategy 'local-refinement
                'parent-trial-id
                (trial-id (local-refinement-state-incumbent ready))
                'round (local-refinement-state-round ready)
                'step-fraction (local-refinement-state-fraction ready)
                'parameter (hash-ref move 'parameter)
                'value (hash-ref move 'value)))])
        (values
         proposal
         (struct-copy
          local-refinement-state ready
          [moves (cdr (local-refinement-state-moves ready))]
          [visited (append (local-refinement-state-visited ready)
                           (list candidate-values))]
          [last-move move])))))

(define (trial-better? fitness trial incumbent)
  (and (eq? (trial-status trial) 'succeeded)
       (fitness-score-better?
        fitness (score-trial fitness trial) (score-trial fitness incumbent))))

(define (local-refinement-observe strategy state trial experiment)
  (unless (adaptive-strategy? strategy)
    (raise-argument-error 'local-refinement-observe "adaptive-strategy?" strategy))
  (unless (trial? trial)
    (raise-argument-error 'local-refinement-observe "trial?" trial))
  (define fitness (local-refinement-strategy-fitness strategy))
  (define improved?
    (trial-better? fitness trial (local-refinement-state-incumbent state)))
  (define incumbent
    (if improved? trial (local-refinement-state-incumbent state)))
  (struct-copy
   local-refinement-state state
   [incumbent incumbent]
   [moves
    (if improved?
        (refinement-moves
         (optimization-experiment-parameter-space experiment)
         incumbent
         (local-refinement-state-fraction state)
         (local-refinement-state-visited state))
        (local-refinement-state-moves state))]
   [last-move #f]
   [evaluations (add1 (local-refinement-state-evaluations state))]))

(define (local-refinement-state-summary strategy state)
  (unless (and (adaptive-strategy? strategy)
               (local-refinement-state? state))
    (raise-arguments-error
     'local-refinement-state-summary
     "strategy and state must be an adaptive strategy pair"
     "strategy" strategy "state" state))
  (hasheq
   'strategy (strategy-name strategy)
   'round (local-refinement-state-round state)
   'step-fraction (local-refinement-state-fraction state)
   'evaluations (local-refinement-state-evaluations state)
   'pending-moves (length (local-refinement-state-moves state))
   'incumbent-trial-id (trial-id (local-refinement-state-incumbent state))
   'incumbent-candidate
   (candidate->alist
    (trial-candidate (local-refinement-state-incumbent state)))
   'stopping-reason (local-refinement-stop-reason strategy state)))

;; Compatibility wrappers for the Milestone 4 expert API.  New strategy
;; implementations use the context-rich generic operations above.
(define (adaptive-strategy-start strategy experiment input-cohort)
  (adaptive-strategy-initialize
   strategy (strategy-context experiment #f input-cohort #f 0 #f)))

(define (adaptive-strategy-propose strategy state experiment stage-id)
  (define result
    (adaptive-strategy-next
     strategy state (strategy-context experiment stage-id #f #f 0 #f)))
  (cond
    [(strategy-step-stop? result)
     (values #f (strategy-step-stop-state result))]
    [(= (length (strategy-step-proposals-proposals result)) 1)
     (values (car (strategy-step-proposals-proposals result))
             (strategy-step-proposals-state result))]
    [else
     (raise-arguments-error
      'adaptive-strategy-propose
      "legacy single-proposal API cannot represent a proposal batch"
      "batch-size" (length (strategy-step-proposals-proposals result)))]))

(define (adaptive-strategy-observe strategy state trial experiment)
  (define proposal-id-value (hash-ref (trial-metadata trial) 'proposal-id #f))
  (define proposal
    (and proposal-id-value
         (record-by-id (experiment-proposals experiment)
                       proposal-id-value proposal-id)))
  (unless proposal
    (raise-arguments-error
     'adaptive-strategy-observe
     "trial does not identify a recorded proposal"
     "trial-id" (trial-id trial)))
  (adaptive-strategy-observe-batch
   strategy state (list (strategy-observation proposal trial))
   (strategy-context experiment (trial-stage-id trial) #f #f 0 #f)))

(define (adaptive-strategy-stop-reason strategy state)
  (adaptive-strategy-finished-reason
   strategy state (strategy-context #f #f #f #f 0 #f)))

(define (adaptive-strategy-state-summary strategy state)
  (adaptive-strategy-describe-state
   strategy state (strategy-context #f #f #f #f 0 #f)))

(define (finish-adaptive-stage! experiment stage state trials status reason
                                budget-limit proposal-ids)
  (define cohort
    (experiment-add-cohort!
     experiment
     (format "~a output" (optimization-stage-name stage))
     trials
     #:metadata (hasheq 'stage-id (optimization-stage-id stage))))
  (define completed
    (stage-copy
     stage
     #:status status
     #:strategy-state state
     #:output-cohort-id (cohort-id cohort)
     #:proposal-ids proposal-ids
     #:trial-ids (map trial-id trials)
     #:budget-limit budget-limit
     #:budget-used (length trials)
     #:stopping-reason reason))
  (experiment-update-stage! experiment completed)
  completed)

(define (continue-adaptive-stage! experiment stage state budget
                                  apply-candidate measure-candidate on-error)
  (define strategy (optimization-stage-strategy stage))
  (define prior-trials (stage-trials experiment stage))
  (define prior-proposal-ids (optimization-stage-proposal-ids stage))
  (define input-cohort
    (and (optimization-stage-input-cohort-id stage)
         (record-by-id
          (experiment-cohorts experiment)
          (optimization-stage-input-cohort-id stage)
          cohort-id)))
  (define total-budget
    (+ (or (optimization-stage-budget-limit stage) 0) budget))
  (define (context trials remaining)
    (strategy-context
     experiment (optimization-stage-id stage) input-cohort total-budget
     (length trials) remaining))
  (let loop ([state state]
             [trials prior-trials]
             [proposal-ids prior-proposal-ids]
             [remaining budget])
    (define current-context (context trials remaining))
    (define reason
      (adaptive-strategy-finished-reason strategy state current-context))
    (cond
      [reason
       (finish-adaptive-stage!
        experiment stage state trials 'completed reason total-budget
        proposal-ids)]
      [(zero? remaining)
       (finish-adaptive-stage!
        experiment stage state trials 'stopped 'budget-exhausted total-budget
        proposal-ids)]
      [else
       (define step (adaptive-strategy-next strategy state current-context))
       (cond
         [(strategy-step-stop? step)
          (finish-adaptive-stage!
           experiment stage (strategy-step-stop-state step) trials
           'completed (strategy-step-stop-reason step) total-budget
           proposal-ids)]
         [(strategy-step-proposals? step)
          (define proposals (strategy-step-proposals-proposals step))
          (define proposed-state (strategy-step-proposals-state step))
          (when (> (length proposals) remaining)
            (raise-arguments-error
             'run-adaptive-stage!
             "strategy proposed a batch larger than the remaining budget"
             "batch-size" (length proposals)
             "budget-remaining" remaining
             "strategy" (adaptive-strategy-kind strategy)))
          (for ([proposal (in-list proposals)])
            (unless (equal? (proposal-stage-id proposal)
                            (optimization-stage-id stage))
              (raise-arguments-error
               'run-adaptive-stage!
               "strategy proposal has the wrong stage identifier"
               "proposal-id" (proposal-id proposal)
               "proposal-stage-id" (proposal-stage-id proposal)
               "expected-stage-id" (optimization-stage-id stage))))
          (define next-proposal-ids
            (append proposal-ids (map proposal-id proposals)))
          (define commissioning
            (stage-copy
             stage #:status 'running #:strategy-state proposed-state
             #:proposal-ids next-proposal-ids
             #:trial-ids (map trial-id trials) #:stopping-reason #f))
          (for ([proposal (in-list proposals)])
            (experiment-record-proposal! experiment proposal))
          (experiment-update-stage! experiment commissioning)
          (define-values (new-trials observations terminal-reason)
            (let evaluate ([pending proposals]
                           [completed '()]
                           [observed '()])
              (cond
                [(null? pending)
                 (values (reverse completed) (reverse observed) #f)]
                [else
                 (define proposal (car pending))
                 (define trial
                   (evaluate-proposal!
                    experiment commissioning proposal
                    apply-candidate measure-candidate))
                 (define reason
                   (cond
                     [(eq? (trial-status trial) 'interrupted) 'interrupted]
                     [(and (eq? (trial-status trial) 'failed)
                           (eq? on-error 'stop))
                      'trial-failure]
                     [else #f]))
                 (define next-completed (cons trial completed))
                 (define next-observed
                   (cons (strategy-observation proposal trial) observed))
                 (if reason
                     (values (reverse next-completed)
                             (reverse next-observed)
                             reason)
                     (evaluate (cdr pending) next-completed next-observed))])))
          (define next-trials (append trials new-trials))
          (define next-remaining (- remaining (length new-trials)))
          (define observed-state
            (adaptive-strategy-observe-batch
             strategy proposed-state observations
             (context next-trials next-remaining)))
          (cond
            [(eq? terminal-reason 'interrupted)
             (finish-adaptive-stage!
              experiment commissioning observed-state next-trials
              'interrupted 'interrupted total-budget next-proposal-ids)]
            [(eq? terminal-reason 'trial-failure)
             (finish-adaptive-stage!
              experiment commissioning observed-state next-trials
              'stopped 'trial-failure total-budget next-proposal-ids)]
            [else
             (loop observed-state next-trials next-proposal-ids
                   next-remaining)])]
         [else
          (raise-arguments-error
           'run-adaptive-stage!
           "strategy returned an invalid step outcome"
           "strategy" (adaptive-strategy-kind strategy)
           "outcome" step)])])))

(define (check-adaptive-run who experiment strategy input-cohort budget
                            apply-candidate measure-candidate on-error)
  (unless (optimization-experiment? experiment)
    (raise-argument-error who "optimization-experiment?" experiment))
  (unless (adaptive-strategy? strategy)
    (raise-argument-error who "adaptive-strategy?" strategy))
  (unless (cohort? input-cohort)
    (raise-argument-error who "cohort?" input-cohort))
  (unless (equal? (cohort-experiment-id input-cohort)
                  (optimization-experiment-id experiment))
    (raise-arguments-error who "input cohort belongs to another experiment"
                           "cohort" (cohort-id input-cohort)))
  (unless (exact-positive-integer? budget)
    (raise-argument-error who "exact-positive-integer? budget" budget))
  (validate-run-procedures who apply-candidate measure-candidate on-error))

(define (run-adaptive-stage! experiment
                             #:name name
                             #:strategy strategy
                             #:from input-cohort
                             #:apply apply-candidate
                             #:measure measure-candidate
                             #:budget budget
                             #:on-error [on-error 'continue]
                             #:metadata [metadata #hasheq()])
  (check-adaptive-run
   'run-adaptive-stage! experiment strategy input-cohort budget
   apply-candidate measure-candidate on-error)
  (define stage-metadata
    (hash-set
     (make-immutable-hash (hash->list metadata))
     'strategy-description (adaptive-strategy-description strategy)))
  (define stage
    (experiment-add-stage!
     experiment name #:status 'running #:strategy strategy
     #:strategy-state #f #:input-cohort-id (cohort-id input-cohort)
     #:budget-limit 0 #:metadata stage-metadata))
  (define state
    (adaptive-strategy-initialize
     strategy
     (strategy-context experiment (optimization-stage-id stage) input-cohort
                       budget 0 budget)))
  (define initialized (stage-copy stage #:strategy-state state))
  (experiment-update-stage! experiment initialized)
  (continue-adaptive-stage!
   experiment initialized state budget apply-candidate measure-candidate on-error))

(define (resume-adaptive-stage! experiment stage
                                #:apply apply-candidate
                                #:measure measure-candidate
                                #:additional-budget additional-budget
                                #:on-error [on-error 'continue])
  (define current-stage
    (record-by-id (experiment-stages experiment)
                  (optimization-stage-id stage) optimization-stage-id))
  (unless (and current-stage (equal? current-stage stage))
    (raise-arguments-error
     'resume-adaptive-stage!
     "stage is stale or does not belong to the experiment"
     "stage-id" (optimization-stage-id stage)))
  (unless (adaptive-strategy? (optimization-stage-strategy current-stage))
    (raise-arguments-error
     'resume-adaptive-stage! "stage is not adaptive"
     "stage-id" (optimization-stage-id stage)))
  (unless (memq (optimization-stage-status current-stage) '(stopped interrupted))
    (raise-arguments-error
     'resume-adaptive-stage! "only a stopped or interrupted stage can be resumed"
     "status" (optimization-stage-status current-stage)))
  (validate-run-procedures
   'resume-adaptive-stage! apply-candidate measure-candidate on-error)
  (unless (exact-positive-integer? additional-budget)
    (raise-argument-error
     'resume-adaptive-stage! "exact-positive-integer?" additional-budget))
  (define running
    (stage-copy current-stage #:status 'running #:stopping-reason #f))
  (experiment-update-stage! experiment running)
  (continue-adaptive-stage!
   experiment running (optimization-stage-strategy-state running)
   additional-budget apply-candidate measure-candidate on-error))

(define (stage-summary experiment stage)
  (define trials (stage-trials experiment stage))
  (define strategy (optimization-stage-strategy stage))
  (define input-cohort
    (and (optimization-stage-input-cohort-id stage)
         (record-by-id
          (experiment-cohorts experiment)
          (optimization-stage-input-cohort-id stage)
          cohort-id)))
  (define budget-limit (optimization-stage-budget-limit stage))
  (define budget-used (optimization-stage-budget-used stage))
  (define context
    (strategy-context
     experiment (optimization-stage-id stage) input-cohort budget-limit
     budget-used (and budget-limit (max 0 (- budget-limit budget-used)))))
  (hasheq
   'id (optimization-stage-id stage)
   'name (optimization-stage-name stage)
   'strategy (and strategy (strategy-name strategy))
   'strategy-state
   (and (adaptive-strategy? strategy)
        (optimization-stage-strategy-state stage)
        (adaptive-strategy-describe-state
         strategy (optimization-stage-strategy-state stage) context))
   'status (optimization-stage-status stage)
   'proposals (length (optimization-stage-proposal-ids stage))
   'evaluations (length trials)
   'succeeded (count (lambda (trial) (eq? (trial-status trial) 'succeeded)) trials)
   'failed (count (lambda (trial) (eq? (trial-status trial) 'failed)) trials)
   'interrupted
   (count (lambda (trial) (eq? (trial-status trial) 'interrupted)) trials)
   'budget-limit (optimization-stage-budget-limit stage)
   'budget-used (optimization-stage-budget-used stage)
   'seed (optimization-stage-seed stage)
   'stopping-reason (optimization-stage-stopping-reason stage)))
