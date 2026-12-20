#lang racket/base

(require racket/format
         racket/list
         racket/math
         racket/promise
         racket/runtime-path
         racket/string
         "core.rkt"
         "measurement.rkt"
         "nec2c.rkt"
         "optimization-experiment.rkt"
         "optimization-fitness.rkt"
         "optimization-output.rkt"
         "optimization-stage.rkt"
         (for-syntax racket/base
                     racket/list
                     syntax/parse))

(provide
 optimize
 nec2c-metrics
 optimization-best
 optimization-best-candidate
 optimization-best-measurements
 easy-optimization-plan)

;; -------------------------------------------------------------------------
;; Standard easy-mode metrics and policies
;; -------------------------------------------------------------------------

(struct metric-rule (direction relation tolerance) #:transparent)

(define metric-rules
  (hasheq
   'gain            (metric-rule 'maximize 'at-least 0.5)
   'realized-gain   (metric-rule 'maximize 'at-least 0.5)
   'front-to-back   (metric-rule 'maximize 'at-least 2.0)
   'front-to-side   (metric-rule 'maximize 'at-least 2.0)
   'circularity     (metric-rule 'maximize 'at-least 0.05)
   'return-loss     (metric-rule 'maximize 'at-least 2.0)
   'vswr            (metric-rule 'minimize 'at-most 0.25)))

(define (metric-rule-ref who name)
  (or (hash-ref metric-rules name #f)
      (raise-arguments-error
       who
       "metric is not available in easy mode; use the expert fitness API"
       "metric" name
       "available" (sort (hash-keys metric-rules) symbol<?))))

(define (make-easy-policy objective-name requirements)
  (define objective-rule (metric-rule-ref 'optimize objective-name))
  (define objective
    ((if (eq? (metric-rule-direction objective-rule) 'maximize)
         maximize minimize)
     objective-name))
  (define constraints
    (for/list ([requirement (in-list requirements)])
      (define name (car requirement))
      (define target (cdr requirement))
      (define rule (metric-rule-ref 'optimize name))
      ((if (eq? (metric-rule-relation rule) 'at-least)
           hard-at-least hard-at-most)
       name target #:tolerance (metric-rule-tolerance rule))))
  (fitness-policy
   #:name 'easy-optimization
   #:objective objective
   #:constraints constraints
   #:ranking 'feasibility-first))

(define (nec2c-metrics frequency
                       #:theta-step [theta-step 5]
                       #:phi-step [phi-step 5]
                       #:timeout [timeout 30])
  (define result
    (nec2c-gain-sweep
     frequency frequency #:steps 1
     #:theta-step theta-step #:phi-step phi-step
     #:timeout timeout))
  (define pattern (radiation-pattern-at-frequency result frequency))
  (define summary (first (nec2c-gain-sweep-result-samples result)))
  (define peak-direction (maximum-gain-direction pattern))
  (define peak-circularity
    (circularity-at pattern
                    #:azimuth (first peak-direction)
                    #:elevation (second peak-direction)
                    #:interpolate? #f))
  (measurements
   (metric 'gain (maximum-gain-at-frequency result frequency) #:units 'dBi)
   (metric 'realized-gain
           (realized-maximum-gain-at-frequency result frequency)
           #:units 'dBi)
   (metric 'front-to-back (front-to-back-ratio pattern) #:units 'dB)
   (metric 'front-to-side (front-to-side-ratio pattern) #:units 'dB)
   (if peak-circularity
       (metric 'circularity peak-circularity
               #:description
               "absolute signed circularity at maximum-gain direction")
       (metric-unavailable
        'circularity
        #:reason "polarization is undefined at maximum-gain direction"))
   ;; A gain sweep's summary match is the worst active feed.  For a single
   ;; feed this is exactly the traditional S11 value; for an array it makes
   ;; easy-mode constraints conservative without requiring a port selector.
   (metric 'return-loss
           (nec2c-gain-sweep-sample-return-loss-db summary)
           #:units 'dB)
   (metric 'vswr (nec2c-gain-sweep-sample-vswr summary))
   (attachment 'result result)
   (attachment 'pattern pattern)))

;; -------------------------------------------------------------------------
;; Model lifecycle
;; -------------------------------------------------------------------------

;; Keep NEC-only installations usable when the optional Manifold-backed solid
;; modules are unavailable.  A full installation contributes the two solid
;; cleanup operations at run time.
(define-runtime-path solid-core-module "solid-core.rkt")
(define-runtime-path mesh-constraint-module "mesh-constraint.rkt")

(define solid-clearers
  (delay
    (with-handlers ([exn:fail? (lambda (_error) '())])
      (list (dynamic-require solid-core-module 'clear-bodies)
            (dynamic-require mesh-constraint-module
                             'clear-mesh-constraints)))))

(define (clear-easy-model!)
  (clear-wires)
  (for ([clear! (in-list (force solid-clearers))])
    (clear!))
  (void))

;; -------------------------------------------------------------------------
;; Automatic cost planning
;; -------------------------------------------------------------------------

(struct effort-profile
  (mapping-density max-regions rounds neighborhood-reserve)
  #:transparent)

(define effort-profiles
  (hasheq
   'quick    (effort-profile 2 1 3 1.0)
   'standard (effort-profile 4 3 5 1.2)
   'thorough (effort-profile 8 5 7 1.5)))

(define (effort-profile-ref effort)
  (or (hash-ref effort-profiles effort #f)
      (raise-arguments-error
       'optimize "unknown effort level"
       "effort" effort "available" '(quick standard thorough))))

(define (choice-information choices)
  (max 1.0 (/ (log (length choices)) (log 2.0))))

(define (effective-dimensions space)
  (for/sum ([parameter (in-list (parameter-space-parameters space))])
    (case (parameter-kind parameter)
      [(continuous integer) 1.0]
      [(choice) (choice-information (parameter-domain parameter))])))

(define (neighborhood-size space)
  (for/sum ([parameter (in-list (parameter-space-parameters space))])
    (case (parameter-kind parameter)
      [(continuous integer) 2]
      [(choice) (sub1 (length (parameter-domain parameter)))])))

(define (halving-region-counts count rounds)
  (let loop ([active count] [remaining rounds] [counts '()])
    (if (zero? remaining)
        (reverse counts)
        (loop (if (> active 1) (ceiling (/ active 2)) 1)
              (sub1 remaining)
              (cons active counts)))))

(define (calculate-plan space effort requested-budget requested-mapping
                        requested-regions requested-rounds
                        requested-refinement-budget)
  (define profile (effort-profile-ref effort))
  (define dimensions (effective-dimensions space))
  (define mapping-default
    (max 8 (inexact->exact
            (ceiling (* (effort-profile-mapping-density profile)
                        dimensions)))))
  (define max-regions
    (or requested-regions (effort-profile-max-regions profile)))
  (define rounds (or requested-rounds (effort-profile-rounds profile)))
  (define pass-budget
    (max 1
         (inexact->exact
          (ceiling
           (* (effort-profile-neighborhood-reserve profile)
              (neighborhood-size space))))))
  (define maximum-refinement
    (* pass-budget
       (apply + (halving-region-counts max-regions rounds))))
  (define mapping
    (or requested-mapping
        (if requested-budget
            (min mapping-default
                 (if (= requested-budget 1)
                     1
                     (sub1 requested-budget)))
            mapping-default)))
  (when (and requested-budget (> mapping requested-budget))
    (raise-arguments-error
     'easy-optimization-plan
     "mapping trials cannot exceed the total budget"
     "mapping-trials" mapping "budget" requested-budget))
  (define requested-or-derived-refinement
    (or requested-refinement-budget maximum-refinement))
  (define refinement-limit
    (if requested-budget
        (min requested-or-derived-refinement
             (max 0 (- requested-budget mapping)))
        requested-or-derived-refinement))
  (hasheq
   'effort effort
   'effective-dimensions dimensions
   'mapping-trials mapping
   'max-regions max-regions
   'refinement-rounds rounds
   'neighborhood-pass-budget pass-budget
   'refinement-budget refinement-limit
   'estimated-refinement-trials (min refinement-limit (* pass-budget rounds))
   'maximum-refinement-trials maximum-refinement
   'estimated-total-trials
   (+ mapping (min refinement-limit (* pass-budget rounds)))
   'maximum-total-trials (+ mapping refinement-limit)
   'requested-budget requested-budget))

(define (easy-optimization-plan parameters
                                #:effort [effort 'standard]
                                #:budget [budget #f]
                                #:mapping-trials [mapping #f]
                                #:max-regions [regions #f]
                                #:refinement-rounds [rounds #f]
                                #:refinement-budget [refinement #f])
  (define space
    (if (parameter-space? parameters)
        parameters
        (make-parameter-space parameters)))
  (for ([value (in-list (list budget mapping regions rounds refinement))]
        [name (in-list '(budget mapping-trials max-regions
                        refinement-rounds refinement-budget))]
        #:when value)
    (unless (exact-positive-integer? value)
      (raise-arguments-error
       'easy-optimization-plan "planner values must be positive integers"
       name value)))
  (calculate-plan
   space effort budget mapping regions rounds refinement))

;; -------------------------------------------------------------------------
;; Diverse region selection
;; -------------------------------------------------------------------------

(define (normalized-parameter-distance parameter left right)
  (case (parameter-kind parameter)
    [(continuous integer)
     (define domain (parameter-domain parameter))
     (define span (- (cdr domain) (car domain)))
     (if (zero? span) 0 (/ (abs (- left right)) span))]
    [(choice) (if (equal? left right) 0 1)]))

(define (candidate-distance space left right)
  (define parameters (parameter-space-parameters space))
  (sqrt
   (/ (for/sum ([parameter (in-list parameters)])
        (sqr
         (normalized-parameter-distance
          parameter
          (candidate-ref left (parameter-name parameter))
          (candidate-ref right (parameter-name parameter)))))
      (length parameters))))

(define (select-promising-regions cohort policy space maximum
                                   #:minimum-distance [minimum-distance 0.2])
  (define ranked (cohort-trials (rank-cohort cohort policy)))
  (define eligible
    (filter
     (lambda (trial)
       (fitness-score-eligible? (score-trial policy trial)))
     ranked))
  (define feasible
    (filter
     (lambda (trial)
       (fitness-score-feasible? (score-trial policy trial)))
     eligible))
  (define source (if (pair? feasible) feasible eligible))
  (for/fold ([selected '()]) ([trial (in-list source)]
                               #:break (>= (length selected) maximum))
    (if (for/and ([prior (in-list selected)])
          (>= (candidate-distance
               space (trial-candidate trial) (trial-candidate prior))
              minimum-distance))
        (append selected (list trial))
        selected)))

;; -------------------------------------------------------------------------
;; Easy runner
;; -------------------------------------------------------------------------

(define (compact-value value)
  (if (real? value) (~r value #:precision '(= 4)) (format "~a" value)))

(define (named-values values)
  (string-join
   (for/list ([entry (in-list values)])
     (format "~a=~a" (car entry) (compact-value (cdr entry))))
   " "))

(define (constraint-margin component)
  (define observed (fitness-component-observed component))
  (define target (fitness-component-target component))
  (and (real? observed)
       (case (fitness-component-relation component)
         [(at-least) (- observed target)]
         [(at-most) (- target observed)])))

(define (constraint-relation-label relation)
  (case relation
    [(at-least) ">="]
    [(at-most) "<="]
    [else (format "~a" relation)]))

(define (candidate-boundary-notices space candidate
                                    #:fraction [fraction 0.02])
  (append*
   (for/list ([parameter (in-list (parameter-space-parameters space))])
     (case (parameter-kind parameter)
       [(continuous integer)
        (define domain (parameter-domain parameter))
        (define low (car domain))
        (define high (cdr domain))
        (define span (- high low))
        (define value (candidate-ref candidate (parameter-name parameter)))
        (cond
          [(or (zero? span) (not (real? value))) '()]
          [(<= (/ (- value low) span) fraction)
           (list (format "~a is near its minimum ~a (selected ~a)"
                         (parameter-name parameter)
                         (compact-value low) (compact-value value)))]
          [(<= (/ (- high value) span) fraction)
           (list (format "~a is near its maximum ~a (selected ~a)"
                         (parameter-name parameter)
                         (compact-value high) (compact-value value)))]
          [else '()])]
       [else '()]))))

(define (final-cohort experiment)
  (findf
   (lambda (cohort)
     (hash-ref (cohort-metadata cohort) 'easy-optimization-final? #f))
   (reverse (experiment-cohorts experiment))))

(define (easy-policy experiment)
  (hash-ref (optimization-experiment-metadata experiment)
            'easy-fitness-policy #f))

(define (optimization-best experiment)
  (unless (optimization-experiment? experiment)
    (raise-argument-error 'optimization-best "optimization-experiment?" experiment))
  (define policy (easy-policy experiment))
  (define cohort (final-cohort experiment))
  (unless (and policy cohort)
    (raise-arguments-error
     'optimization-best "experiment was not created by optimize"
     "experiment" (optimization-experiment-name experiment)))
  (cohort-best cohort policy))

(define (optimization-best-candidate experiment)
  (define trial (optimization-best experiment))
  (and trial (trial-candidate trial)))

(define (optimization-best-measurements experiment)
  (define trial (optimization-best experiment))
  (and trial (trial-measurements trial)))

(define (run-easy-optimization apply-body measure-body
                               #:parameters parameters
                               #:objective objective-name
                               #:requirements requirements
                               #:name name
                               #:effort effort
                               #:budget budget
                               #:mapping-trials mapping-trials
                               #:max-regions max-regions
                               #:refinement-rounds refinement-rounds
                               #:refinement-budget refinement-budget
                               #:seed seed
                               #:color? color-mode
                               #:silent? silent?)
  (define space (make-parameter-space parameters))
  (define policy (make-easy-policy objective-name requirements))
  (define plan
    (easy-optimization-plan
     space #:effort effort #:budget budget
     #:mapping-trials mapping-trials #:max-regions max-regions
     #:refinement-rounds refinement-rounds
     #:refinement-budget refinement-budget))
  (define experiment
    (make-optimization-experiment
     name space
     #:metadata
     (hasheq 'easy-optimization plan 'easy-fitness-policy policy)))
  (define attempted 0)
  (define total-limit (hash-ref plan 'maximum-total-trials))
  (define use-color?
    (optimization-color-output? color-mode (current-output-port)))
  (define (logf format-string . arguments)
    (unless silent?
      (define line (apply format format-string arguments))
      (displayln
       (if use-color? (colorize-optimization-output line) line))
      (flush-output)))
  (define (log-fragment format-string . arguments)
    (unless silent?
      (define fragment (apply format format-string arguments))
      (display
       (if use-color? (colorize-optimization-output fragment) fragment))
      (flush-output)))
  (define (apply-candidate candidate)
    (clear-easy-model!)
    (apply-body candidate))
  (define (measure-candidate candidate)
    (set! attempted (add1 attempted))
    ;; Print and flush the candidate before entering a potentially expensive
    ;; external solver.  If a solver stalls, the user can identify the exact
    ;; geometry that is in flight rather than seeing only the previous trial.
    (log-fragment "[optimization ~a/~a] ~a"
                  attempted total-limit
                  (named-values (candidate->alist candidate)))
    (with-handlers
        ([exn:break?
          (lambda (failure)
            (logf " -> interrupted")
            (raise failure))]
         [exn:fail?
          (lambda (failure)
            (logf " -> failed: ~a" (exn-message failure))
            (raise failure))])
      (define result (measure-body candidate))
      (logf " -> ~a" (named-values (measurements->alist result)))
      result))
  (logf "Automatic optimization plan")
  (logf "  effective dimensions: ~a"
        (compact-value (hash-ref plan 'effective-dimensions)))
  (logf "  mapping: ~a trials"
        (hash-ref plan 'mapping-trials))
  (logf "  refinement: up to ~a regions, ~a shrinking passes"
        (hash-ref plan 'max-regions)
        (hash-ref plan 'refinement-rounds))
  (logf "  estimated typical total: ~a simulations"
        (hash-ref plan 'estimated-total-trials))
  (logf "  hard maximum: ~a simulations (adaptive stages may stop earlier)"
        (hash-ref plan 'maximum-total-trials))
  (define mapping-stage
    (run-optimization-stage!
     experiment #:name 'easy-space-filling
     #:strategy
     (space-filling #:count (hash-ref plan 'mapping-trials) #:seed seed)
     #:apply apply-candidate #:measure measure-candidate
     #:budget (hash-ref plan 'mapping-trials)
     #:metadata (hasheq 'easy? #t 'role 'mapping)))
  (define mapping-cohort (stage-output-cohort experiment mapping-stage))
  (define regions
    (select-promising-regions
     mapping-cohort policy space (hash-ref plan 'max-regions)))
  (define feasible-count
    (count
     (lambda (trial)
       (and (eq? (trial-status trial) 'succeeded)
            (fitness-score-feasible? (score-trial policy trial))))
     (cohort-trials mapping-cohort)))
  (logf "Mapping completed: ~a succeeded; ~a feasible; ~a promising region~a."
        (length (cohort-trials (cohort-succeeded mapping-cohort))) feasible-count
        (length regions) (if (= (length regions) 1) "" "s"))
  (define rounds (hash-ref plan 'refinement-rounds))
  (define pass-budget (hash-ref plan 'neighborhood-pass-budget))
  (define refinement-left (hash-ref plan 'refinement-budget))
  (define region-schedule
    (if (null? regions) '() (halving-region-counts (length regions) rounds)))
  (when (pair? region-schedule)
    (logf "Refinement plan: active regions ~a; up to ~a additional simulations."
          (string-join (map number->string region-schedule) " -> ")
          (min refinement-left (* pass-budget (apply + region-schedule)))))
  (define all-refinement-trials '())
  (define active regions)
  (for ([round (in-range rounds)]
        #:break (or (null? active) (zero? refinement-left)))
    (define fraction (/ 1 (expt 2 (+ round 2))))
    (logf "Refinement pass ~a/~a: ~a active region~a; step fraction ~a."
          (add1 round) rounds (length active)
          (if (= (length active) 1) "" "s")
          (compact-value fraction))
    (define region-winners '())
    (for ([seed-trial (in-list active)] [region-index (in-naturals 1)]
          #:break (zero? refinement-left))
      (define seed-cohort
        (experiment-add-cohort!
         experiment
         (format "refinement pass ~a region ~a seed" (add1 round) region-index)
         (list seed-trial)
         #:metadata (hasheq 'easy? #t 'role 'refinement-seed)))
      (define authorized (min pass-budget refinement-left))
      (define stage
        (run-adaptive-stage!
         experiment
         #:name (string->symbol
                 (format "easy-refinement-~a-~a" (add1 round) region-index))
         #:strategy
         (local-refinement
          #:fitness policy #:rounds 1
          #:initial-fraction fraction #:shrink 1/2)
         #:from seed-cohort
         #:apply apply-candidate #:measure measure-candidate
         #:budget authorized
         #:metadata
         (hasheq 'easy? #t 'role 'refinement
                 'pass (add1 round) 'region region-index)))
      (define trials (stage-trials experiment stage))
      (set! all-refinement-trials
            (append all-refinement-trials trials))
      (set! refinement-left (- refinement-left (length trials)))
      (define candidates
        (experiment-add-cohort!
         experiment
         (format "refinement pass ~a region ~a candidates"
                 (add1 round) region-index)
         (cons seed-trial trials)
         #:metadata (hasheq 'easy? #t 'role 'refinement-candidates)))
      (define winner (cohort-best candidates policy))
      (when winner
        (set! region-winners (append region-winners (list winner)))))
    (define ranked-winners
      (if (null? region-winners)
          '()
          (cohort-trials
           (rank-cohort
            (experiment-add-cohort!
             experiment (format "refinement pass ~a winners" (add1 round))
             region-winners
             #:metadata (hasheq 'easy? #t 'role 'refinement-winners))
            policy))))
    (define survivor-count
      (if (null? ranked-winners) 0 (ceiling (/ (length ranked-winners) 2))))
    (set! active (take ranked-winners survivor-count)))
  (define final-trials
    (append (cohort-trials mapping-cohort) all-refinement-trials))
  (define final
    (experiment-add-cohort!
     experiment 'easy-final final-trials
     #:metadata
     (hasheq 'easy-optimization-final? #t
             'mapping-trials (length (cohort-trials mapping-cohort))
             'refinement-trials (length all-refinement-trials))))
  (define winner (cohort-best final policy))
  (if winner
      (let* ([winner-score (score-trial policy winner)]
             [succeeded
              (filter (lambda (trial) (eq? (trial-status trial) 'succeeded))
                      final-trials)]
             [feasible-count
              (count (lambda (trial)
                       (fitness-score-feasible? (score-trial policy trial)))
                     succeeded)]
             [boundary-notices
              (candidate-boundary-notices space (trial-candidate winner))]
             [failed
              (for/list ([component
                          (in-list (fitness-score-components winner-score))]
                         #:when (and (eq? (fitness-component-kind component)
                                         'hard-constraint)
                                     (positive?
                                      (fitness-component-violation component))))
                (format "~a" (fitness-component-metric component)))])
        (logf "~a after ~a simulations: ~a -> ~a"
              (if (fitness-score-feasible? winner-score)
                  "Selected feasible candidate"
                  "No feasible candidate; selected least-violating candidate")
              (length final-trials)
              (named-values (candidate->alist (trial-candidate winner)))
              (named-values
               (measurements->alist (trial-measurements winner))))
        (logf "Optimization interpretation")
        (if (fitness-score-feasible? winner-score)
            (logf "  FEASIBLE: ~a of ~a successful trials satisfied every requirement."
                  feasible-count (length succeeded))
            (begin
              (logf "  INFEASIBLE: none of ~a successful trials satisfied every requirement."
                    (length succeeded))
              (logf "  The objective ~a did not govern selection; hard-constraint violation was minimized first."
                    objective-name)))
        (when (pair? (fitness-score-components winner-score))
          (logf "  Requirements:")
          (for ([component (in-list (fitness-score-components winner-score))]
                #:when (eq? (fitness-component-kind component)
                            'hard-constraint))
            (define margin (constraint-margin component))
            (define passed? (zero? (fitness-component-violation component)))
            (if margin
                (logf "    ~a ~a ~a ~a: observed ~a; ~a ~a"
                      (if passed? "PASS" "FAIL")
                      (fitness-component-metric component)
                      (constraint-relation-label
                       (fitness-component-relation component))
                      (compact-value (fitness-component-target component))
                      (compact-value (fitness-component-observed component))
                      (if (negative? margin) "shortfall" "margin")
                      (compact-value (abs margin)))
                (logf "    FAIL ~a: measurement unavailable"
                      (fitness-component-metric component)))))
        (logf "  Objective: ~a ~a; selected value ~a."
              (objective-direction (fitness-policy-objective policy))
              objective-name
              (compact-value (fitness-score-objective-value winner-score)))
        (when (pair? boundary-notices)
          (logf "  Search-boundary guidance:")
          (for ([notice (in-list boundary-notices)])
            (logf "    ~a; consider widening that bound." notice)))
        (unless (fitness-score-feasible? winner-score)
          (when (pair? failed)
            (logf "  Next step: relax ~a, widen relevant parameter bounds, or increase search effort."
                  (string-join failed ", "))))
        ;; Leave the interactive model in the state the user actually selected.
        (apply-candidate (trial-candidate winner)))
      (logf "No eligible candidate was produced after ~a simulations."
            (length final-trials)))
  experiment)

;; -------------------------------------------------------------------------
;; Body-oriented syntax
;; -------------------------------------------------------------------------

(begin-for-syntax
  (define allowed-options
    '(#:measure #:optimize #:require #:name #:effort #:budget
      #:mapping-trials #:max-regions #:refinement-rounds
      #:refinement-budget #:seed #:color? #:silent?))

  (define (option-pairs who options-stx)
    (define items (syntax->list options-stx))
    (let loop ([remaining items] [seen '()] [result (hasheq)])
      (cond
        [(null? remaining) result]
        [(null? (cdr remaining))
         (raise-syntax-error who "option keyword is missing its value"
                             (car remaining))]
        [else
         (define keyword (syntax-e (car remaining)))
         (unless (and (keyword? keyword) (memq keyword allowed-options))
           (raise-syntax-error who "unknown easy-mode option" (car remaining)))
         (when (memq keyword seen)
           (raise-syntax-error who "duplicate easy-mode option" (car remaining)))
         (loop (cddr remaining) (cons keyword seen)
               (hash-set result keyword (cadr remaining)))])))

  (define (required-option who options keyword)
    (or (hash-ref options keyword #f)
        (raise-syntax-error who
                            (format "required option ~a is missing" keyword))))

  (define (symbol-option who stx label)
    (define value (syntax-e stx))
    (unless (symbol? value)
      (raise-syntax-error who (format "~a must be an identifier" label) stx))
    value)

  (define (requirements-expression who stx)
    (syntax-parse stx
      [([name:id target:expr] ...)
       (with-syntax ([(name-symbol ...)
                      (for/list ([name-stx (in-list (syntax->list #'(name ...)))])
                        (datum->syntax name-stx (syntax-e name-stx)))])
         #'(list (cons 'name-symbol target) ...))]
      [_ (raise-syntax-error
          who "requirements must be ([metric target] ...)" stx)])))

(define-syntax (optimize stx)
  (syntax-parse stx
    [(_ (option-item ...)
        ([parameter-name:id minimum:expr maximum:expr parameter-option ...] ...)
        body:expr ...+)
     (define options (option-pairs 'optimize #'(option-item ...)))
     (define measure (required-option 'optimize options '#:measure))
     (define objective-stx (required-option 'optimize options '#:optimize))
     (define objective
       (symbol-option 'optimize objective-stx "optimization metric"))
     (define requirements-stx
       (hash-ref options '#:require #'()))
     (define requirements
       (requirements-expression 'optimize requirements-stx))
     (define effort-stx (hash-ref options '#:effort #'standard))
     (define effort (symbol-option 'optimize effort-stx "effort"))
     (define name-stx (hash-ref options '#:name #'easy-optimization))
     (define name (symbol-option 'optimize name-stx "name"))
     (define budget (hash-ref options '#:budget #'#f))
     (define mapping (hash-ref options '#:mapping-trials #'#f))
     (define regions (hash-ref options '#:max-regions #'#f))
     (define rounds (hash-ref options '#:refinement-rounds #'#f))
     (define refinement (hash-ref options '#:refinement-budget #'#f))
     (define seed (hash-ref options '#:seed #'1729))
     (define color? (hash-ref options '#:color? #''auto))
     (define silent? (hash-ref options '#:silent? #'#f))
     (with-syntax
         ([measure-expression measure]
          [requirements-expression requirements]
          [budget-expression budget]
          [mapping-expression mapping]
          [regions-expression regions]
          [rounds-expression rounds]
          [refinement-expression refinement]
          [seed-expression seed]
          [color-expression color?]
          [silent-expression silent?]
          [objective-symbol (datum->syntax stx objective)]
          [effort-symbol (datum->syntax stx effort)]
          [name-symbol (datum->syntax stx name)])
       #'(let ([parameters
                (list
                 (continuous-parameter
                  'parameter-name minimum maximum parameter-option ...) ...)])
           (run-easy-optimization
            (lambda (candidate)
              (let ([parameter-name
                     (candidate-ref candidate 'parameter-name)] ...)
                body ...))
            (lambda (candidate)
              (let ([parameter-name
                     (candidate-ref candidate 'parameter-name)] ...)
                measure-expression))
            #:parameters parameters
            #:objective 'objective-symbol
            #:requirements requirements-expression
            #:name 'name-symbol
            #:effort 'effort-symbol
            #:budget budget-expression
            #:mapping-trials mapping-expression
            #:max-regions regions-expression
            #:refinement-rounds rounds-expression
            #:refinement-budget refinement-expression
            #:seed seed-expression
            #:color? color-expression
            #:silent? silent-expression)))]))
