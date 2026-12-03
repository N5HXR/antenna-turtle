#lang racket/base

(require racket/format
         racket/generic
         racket/list
         racket/match
         racket/math
         "optimization-id.rkt")

(provide
 ;; Parameters and candidates
 continuous-parameter
 integer-parameter
 choice-parameter
 parameter-definition?
 parameter-name
 parameter-kind
 parameter-domain
 parameter-units
 parameter-description
 make-parameter-space
 parameter-space?
 parameter-space-parameters
 parameter-space-ref
 make-candidate
 candidate?
 candidate-id
 candidate-ref
 candidate->alist

 ;; Measurements and attachments
 metric
 metric-unavailable
 metric?
 unavailable-metric?
 metric-name
 metric-units
 metric-description
 metric-provenance
 metric-unavailable-reason
 metric-available?
 metric-ref
 metric-value
 attachment
 attachment?
 attachment-name
 attachment-value
 attachment-provenance
 measurements
 measurements?
 measurements-metrics
 measurements-attachments
 measurements->alist
 attachment-ref

 ;; Proposals, trials, stages, and cohorts
 make-proposal
 proposal?
 proposal-id
 proposal-candidate
 proposal-stage-id
 proposal-provenance
 proposal-predictions
 proposal-uncertainty
 proposal-acquisition
 proposal-metadata
 make-trial-failure
 trial-failure?
 trial-failure-phase
 trial-failure-message
 trial-failure-details
 make-trial
 trial?
 trial-id
 trial-candidate
 trial-status
 trial-measurements
 trial-failure
 trial-stage-id
 trial-started-at
 trial-duration
 trial-metadata
 make-optimization-stage
 optimization-stage?
 optimization-stage-id
 optimization-stage-experiment-id
 optimization-stage-name
 optimization-stage-status
 optimization-stage-strategy
 optimization-stage-strategy-state
 optimization-stage-input-cohort-id
 optimization-stage-output-cohort-id
 optimization-stage-proposal-ids
 optimization-stage-trial-ids
 optimization-stage-budget-limit
 optimization-stage-budget-used
 optimization-stage-seed
 optimization-stage-stopping-reason
 optimization-stage-metadata
 cohort?
 cohort-id
 cohort-experiment-id
 cohort-name
 cohort-trials
 cohort-metadata
 cohort-succeeded
 cohort-failed
 cohort-filter
 cohort-sort
 cohort-take
 cohort->table

 ;; Storage protocol and in-memory implementation
 gen:experiment-store
 experiment-store?
 store-add-trial!
 store-update-trial!
 store-trials
 store-add-proposal!
 store-proposals
 store-add-stage!
 store-update-stage!
 store-stages
 store-add-cohort!
 store-cohorts
 make-memory-experiment-store
 memory-experiment-store?

 ;; Experiments
 make-optimization-experiment
 optimization-experiment?
 optimization-experiment-id
 optimization-experiment-name
 optimization-experiment-parameter-space
 optimization-experiment-store
 optimization-experiment-metadata
 experiment-record-trial!
 experiment-update-trial!
 experiment-record-proposal!
 experiment-add-stage!
 experiment-update-stage!
 experiment-add-cohort!
 experiment-select
 experiment-trials
 experiment-proposals
 experiment-stages
 experiment-cohorts
 experiment-failures)

(define (nonempty-symbol? value)
  (and (symbol? value)
       (positive? (string-length (symbol->string value)))))

(define (finite-real? value)
  (and (real? value)
       (not (and (inexact? value)
                 (or (nan? value) (infinite? value))))))

(define (immutable-metadata who value)
  (unless (hash? value)
    (raise-argument-error who "hash?" value))
  (if (immutable? value)
      value
      (make-immutable-hash (hash->list value))))

(define (immutable-list-copy values)
  (for/list ([value (in-list values)]) value))

;; -------------------------------------------------------------------------
;; Parameters and candidates
;; -------------------------------------------------------------------------

(struct parameter-definition (kind name domain units description)
  #:transparent
  #:constructor-name make-parameter-definition)

(define (check-parameter-name who name)
  (unless (nonempty-symbol? name)
    (raise-argument-error who "non-empty symbol" name)))

(define (check-record-id who id)
  (unless (and (string? id) (positive? (string-length id)))
    (raise-argument-error who "non-empty string identifier" id)))

(define (continuous-parameter name minimum maximum
                              #:units [units #f]
                              #:description [description #f])
  (check-parameter-name 'continuous-parameter name)
  (unless (and (finite-real? minimum)
               (finite-real? maximum)
               (< minimum maximum))
    (raise-arguments-error
     'continuous-parameter
     "expected finite real bounds with minimum < maximum"
     "minimum" minimum
     "maximum" maximum))
  (make-parameter-definition
   'continuous name (cons minimum maximum) units description))

(define (integer-parameter name minimum maximum
                           #:units [units #f]
                           #:description [description #f])
  (check-parameter-name 'integer-parameter name)
  (unless (and (exact-integer? minimum)
               (exact-integer? maximum)
               (<= minimum maximum))
    (raise-arguments-error
     'integer-parameter
     "expected exact integer bounds with minimum <= maximum"
     "minimum" minimum
     "maximum" maximum))
  (make-parameter-definition
   'integer name (cons minimum maximum) units description))

(define (choice-parameter name choices
                          #:units [units #f]
                          #:description [description #f])
  (check-parameter-name 'choice-parameter name)
  (unless (and (list? choices) (pair? choices))
    (raise-argument-error 'choice-parameter "non-empty list" choices))
  (unless (= (length choices) (length (remove-duplicates choices equal?)))
    (raise-arguments-error
     'choice-parameter "choice values must be unique" "choices" choices))
  (make-parameter-definition
   'choice name (immutable-list-copy choices) units description))

(define parameter-name parameter-definition-name)
(define parameter-kind parameter-definition-kind)
(define parameter-domain parameter-definition-domain)
(define parameter-units parameter-definition-units)
(define parameter-description parameter-definition-description)

(struct parameter-space-record (parameters by-name)
  #:transparent)

(define parameter-space? parameter-space-record?)
(define parameter-space-parameters parameter-space-record-parameters)

(define (make-parameter-space parameters)
  (unless (and (list? parameters)
               (andmap parameter-definition? parameters))
    (raise-argument-error
     'make-parameter-space "(listof parameter-definition?)" parameters))
  (define names (map parameter-name parameters))
  (unless (= (length names) (length (remove-duplicates names eq?)))
    (raise-arguments-error
     'make-parameter-space "parameter names must be unique" "names" names))
  (parameter-space-record
   (immutable-list-copy parameters)
   (make-immutable-hasheq
    (for/list ([parameter (in-list parameters)])
      (cons (parameter-name parameter) parameter)))))

(define no-default (gensym 'no-default))

(define (parameter-space-ref space name [default no-default])
  (unless (parameter-space? space)
    (raise-argument-error 'parameter-space-ref "parameter-space?" space))
  (hash-ref
   (parameter-space-record-by-name space)
   name
   (lambda ()
     (if (eq? default no-default)
         (raise-arguments-error
          'parameter-space-ref "unknown parameter" "name" name)
         default))))

(struct optimization-candidate (id values)
  #:transparent)

(define candidate? optimization-candidate?)
(define candidate-id optimization-candidate-id)

(define (candidate-input-ref who values name)
  (cond
    [(hash? values)
     (hash-ref values name
               (lambda ()
                 (raise-arguments-error who "missing parameter" "name" name)))]
    [(list? values)
     (define pair (assq name values))
     (if pair
         (cdr pair)
         (raise-arguments-error who "missing parameter" "name" name))]
    [else
     (raise-argument-error who "hash or association list" values)]))

(define (candidate-input-names who values)
  (cond
    [(hash? values) (hash-keys values)]
    [(list? values)
     (unless (andmap (lambda (item)
                       (and (pair? item) (symbol? (car item))))
                     values)
       (raise-argument-error who "association list with symbol keys" values))
     (define names (map car values))
     (unless (= (length names) (length (remove-duplicates names eq?)))
       (raise-arguments-error who "parameter names must be unique" "names" names))
     names]
    [else (raise-argument-error who "hash or association list" values)]))

(define (parameter-value-valid? parameter value)
  (match (parameter-kind parameter)
    ['continuous
     (and (finite-real? value)
          (<= (car (parameter-domain parameter))
              value
              (cdr (parameter-domain parameter))))]
    ['integer
     (and (exact-integer? value)
          (<= (car (parameter-domain parameter))
              value
              (cdr (parameter-domain parameter))))]
    ['choice (member value (parameter-domain parameter) equal?)]))

(define (make-candidate space values
                        #:id [id (fresh-optimization-id "candidate")])
  (unless (parameter-space? space)
    (raise-argument-error 'make-candidate "parameter-space?" space))
  (check-record-id 'make-candidate id)
  (define expected (map parameter-name (parameter-space-parameters space)))
  (define supplied (candidate-input-names 'make-candidate values))
  (define extras (filter (lambda (name) (not (memq name expected))) supplied))
  (unless (null? extras)
    (raise-arguments-error
     'make-candidate "unknown parameters" "names" extras))
  (define ordered-values
    (for/list ([parameter (in-list (parameter-space-parameters space))])
      (define name (parameter-name parameter))
      (define value (candidate-input-ref 'make-candidate values name))
      (unless (parameter-value-valid? parameter value)
        (raise-arguments-error
         'make-candidate
         "parameter value is outside its domain"
         "name" name
         "value" value
         "domain" (parameter-domain parameter)))
      (cons name value)))
  (optimization-candidate id (immutable-list-copy ordered-values)))

(define (candidate-ref candidate name [default no-default])
  (unless (candidate? candidate)
    (raise-argument-error 'candidate-ref "candidate?" candidate))
  (define pair (assq name (optimization-candidate-values candidate)))
  (cond
    [pair (cdr pair)]
    [(eq? default no-default)
     (raise-arguments-error 'candidate-ref "unknown parameter" "name" name)]
    [else default]))

(define (candidate->alist candidate)
  (unless (candidate? candidate)
    (raise-argument-error 'candidate->alist "candidate?" candidate))
  (optimization-candidate-values candidate))

;; -------------------------------------------------------------------------
;; Measurements
;; -------------------------------------------------------------------------

(struct scalar-metric (name value units description provenance)
  #:transparent)
(struct unavailable-metric (name reason units description provenance)
  #:transparent)
(struct measurement-attachment (name value provenance)
  #:transparent)
(struct measurement-set (metrics attachments)
  #:transparent)

(define (metric name value
                #:units [units #f]
                #:description [description #f]
                #:provenance [provenance #f])
  (check-parameter-name 'metric name)
  (unless (finite-real? value)
    (raise-argument-error 'metric "finite real number" value))
  (scalar-metric name value units description provenance))

(define (metric-unavailable name
                            #:reason reason
                            #:units [units #f]
                            #:description [description #f]
                            #:provenance [provenance #f])
  (check-parameter-name 'metric-unavailable name)
  (unless (and (string? reason) (positive? (string-length reason)))
    (raise-argument-error 'metric-unavailable "non-empty string" reason))
  (unavailable-metric name reason units description provenance))

(define metric? scalar-metric?)
(define attachment? measurement-attachment?)
(define attachment-name measurement-attachment-name)
(define attachment-value measurement-attachment-value)
(define attachment-provenance measurement-attachment-provenance)
(define measurements? measurement-set?)
(define measurements-metrics measurement-set-metrics)
(define measurements-attachments measurement-set-attachments)

(define (metric-name value)
  (cond
    [(scalar-metric? value) (scalar-metric-name value)]
    [(unavailable-metric? value) (unavailable-metric-name value)]
    [else (raise-argument-error 'metric-name "metric or unavailable-metric" value)]))

(define (metric-units value)
  (cond
    [(scalar-metric? value) (scalar-metric-units value)]
    [(unavailable-metric? value) (unavailable-metric-units value)]
    [else (raise-argument-error 'metric-units "metric or unavailable-metric" value)]))

(define (metric-description value)
  (cond
    [(scalar-metric? value) (scalar-metric-description value)]
    [(unavailable-metric? value) (unavailable-metric-description value)]
    [else
     (raise-argument-error
      'metric-description "metric or unavailable-metric" value)]))

(define (metric-provenance value)
  (cond
    [(scalar-metric? value) (scalar-metric-provenance value)]
    [(unavailable-metric? value) (unavailable-metric-provenance value)]
    [else
     (raise-argument-error
      'metric-provenance "metric or unavailable-metric" value)]))

(define (metric-unavailable-reason value)
  (unless (unavailable-metric? value)
    (raise-argument-error
     'metric-unavailable-reason "unavailable-metric?" value))
  (unavailable-metric-reason value))

(define (attachment name value #:provenance [provenance #f])
  (check-parameter-name 'attachment name)
  (measurement-attachment name value provenance))

(define (measurements . entries)
  (unless (andmap (lambda (entry)
                    (or (scalar-metric? entry)
                        (unavailable-metric? entry)
                        (measurement-attachment? entry)))
                  entries)
    (raise-argument-error
     'measurements
     "metrics, unavailable metrics, and attachments"
     entries))
  (define names
    (for/list ([entry (in-list entries)])
      (if (measurement-attachment? entry)
          (measurement-attachment-name entry)
          (metric-name entry))))
  (unless (= (length names) (length (remove-duplicates names eq?)))
    (raise-arguments-error
     'measurements "entry names must be unique" "names" names))
  (measurement-set
   (immutable-list-copy
    (filter (lambda (entry) (not (measurement-attachment? entry))) entries))
   (immutable-list-copy (filter measurement-attachment? entries))))

(define (metric-ref result name [default no-default])
  (unless (measurements? result)
    (raise-argument-error 'metric-ref "measurements?" result))
  (define found
    (findf (lambda (entry) (eq? (metric-name entry) name))
           (measurement-set-metrics result)))
  (cond
    [found found]
    [(eq? default no-default)
     (raise-arguments-error 'metric-ref "unknown metric" "name" name)]
    [else default]))

(define (metric-available? result [name no-default])
  (cond
    [(eq? name no-default) (scalar-metric? result)]
    [else (scalar-metric? (metric-ref result name #f))]))

(define metric-value
  (case-lambda
    [(value)
     (if (scalar-metric? value)
         (scalar-metric-value value)
         (raise-argument-error 'metric-value "metric?" value))]
    [(result name)
     (define value (metric-ref result name))
     (if (scalar-metric? value)
         (scalar-metric-value value)
         (raise-arguments-error
          'metric-value
          "metric is unavailable"
          "name" name
          "reason" (unavailable-metric-reason value)))]
    [(result name default)
     (define value (metric-ref result name #f))
     (if (scalar-metric? value)
         (scalar-metric-value value)
         default)]))

(define (attachment-ref result name [default no-default])
  (unless (measurements? result)
    (raise-argument-error 'attachment-ref "measurements?" result))
  (define found
    (findf (lambda (entry) (eq? (measurement-attachment-name entry) name))
           (measurement-set-attachments result)))
  (cond
    [found found]
    [(eq? default no-default)
     (raise-arguments-error 'attachment-ref "unknown attachment" "name" name)]
    [else default]))

(define (measurements->alist result)
  (unless (measurements? result)
    (raise-argument-error 'measurements->alist "measurements?" result))
  (for/list ([entry (in-list (measurement-set-metrics result))])
    (cons (metric-name entry)
          (and (scalar-metric? entry) (scalar-metric-value entry)))))

;; -------------------------------------------------------------------------
;; Proposals, trials, stages, and cohorts
;; -------------------------------------------------------------------------

(struct optimization-proposal
  (id candidate stage-id provenance predictions uncertainty acquisition metadata)
  #:transparent)

(define proposal? optimization-proposal?)
(define proposal-id optimization-proposal-id)
(define proposal-candidate optimization-proposal-candidate)
(define proposal-stage-id optimization-proposal-stage-id)
(define proposal-provenance optimization-proposal-provenance)
(define proposal-predictions optimization-proposal-predictions)
(define proposal-uncertainty optimization-proposal-uncertainty)
(define proposal-acquisition optimization-proposal-acquisition)
(define proposal-metadata optimization-proposal-metadata)

(define (make-proposal candidate
                       #:stage-id [stage-id #f]
                       #:provenance [provenance #f]
                       #:predictions [predictions #f]
                       #:uncertainty [uncertainty #f]
                       #:acquisition [acquisition #f]
                       #:metadata [metadata #hasheq()]
                       #:id [id (fresh-optimization-id "proposal")])
  (unless (candidate? candidate)
    (raise-argument-error 'make-proposal "candidate?" candidate))
  (when (and predictions (not (measurements? predictions)))
    (raise-argument-error 'make-proposal "measurements? or #f" predictions))
  (check-record-id 'make-proposal id)
  (optimization-proposal
   id candidate stage-id provenance predictions uncertainty acquisition
   (immutable-metadata 'make-proposal metadata)))

(struct optimization-failure (phase message details)
  #:transparent)

(define trial-failure? optimization-failure?)
(define trial-failure-phase optimization-failure-phase)
(define trial-failure-message optimization-failure-message)
(define trial-failure-details optimization-failure-details)

(define (make-trial-failure phase message #:details [details #f])
  (unless (memq phase '(apply measure))
    (raise-argument-error 'make-trial-failure "(or/c 'apply 'measure)" phase))
  (unless (string? message)
    (raise-argument-error 'make-trial-failure "string?" message))
  (optimization-failure phase message details))

(struct optimization-trial
  (id candidate status measurements failure stage-id started-at duration metadata)
  #:transparent)

(define trial? optimization-trial?)
(define trial-id optimization-trial-id)
(define trial-candidate optimization-trial-candidate)
(define trial-status optimization-trial-status)
(define trial-measurements optimization-trial-measurements)
(define trial-failure optimization-trial-failure)
(define trial-stage-id optimization-trial-stage-id)
(define trial-started-at optimization-trial-started-at)
(define trial-duration optimization-trial-duration)
(define trial-metadata optimization-trial-metadata)

(define trial-statuses '(proposed running succeeded failed interrupted))

(define (make-trial candidate
                    #:status status
                    #:measurements [result #f]
                    #:failure [failure #f]
                    #:stage-id [stage-id #f]
                    #:started-at [started-at #f]
                    #:duration [duration #f]
                    #:metadata [metadata #hasheq()]
                    #:id [id (fresh-optimization-id "trial")])
  (unless (candidate? candidate)
    (raise-argument-error 'make-trial "candidate?" candidate))
  (check-record-id 'make-trial id)
  (unless (memq status trial-statuses)
    (raise-argument-error
     'make-trial
     "(or/c 'proposed 'running 'succeeded 'failed 'interrupted)"
     status))
  (when (and result (not (measurements? result)))
    (raise-argument-error 'make-trial "measurements? or #f" result))
  (when (and failure (not (trial-failure? failure)))
    (raise-argument-error 'make-trial "trial-failure? or #f" failure))
  (when (and (eq? status 'succeeded) (not result))
    (raise-arguments-error
     'make-trial "a succeeded trial requires measurements" "status" status))
  (when (and (eq? status 'failed) (not failure))
    (raise-arguments-error
     'make-trial "a failed trial requires a failure record" "status" status))
  (when (and (not (eq? status 'failed)) failure)
    (raise-arguments-error
     'make-trial "only a failed trial may contain a failure record"
     "status" status))
  (optimization-trial
   id candidate status result failure stage-id started-at duration
   (immutable-metadata 'make-trial metadata)))

(struct optimization-stage
  (id experiment-id name status strategy strategy-state
      input-cohort-id output-cohort-id
      proposal-ids trial-ids budget-limit budget-used seed stopping-reason
      metadata)
  #:transparent)

(define stage-statuses '(planned running completed stopped failed interrupted))

(define (make-optimization-stage experiment-id name
                                 #:status [status 'planned]
                                 #:strategy [strategy #f]
                                 #:strategy-state [strategy-state #f]
                                 #:input-cohort-id [input-cohort-id #f]
                                 #:output-cohort-id [output-cohort-id #f]
                                 #:proposal-ids [proposal-ids '()]
                                 #:trial-ids [trial-ids '()]
                                 #:budget-limit [budget-limit #f]
                                 #:budget-used [budget-used 0]
                                 #:seed [seed #f]
                                 #:stopping-reason [stopping-reason #f]
                                 #:metadata [metadata #hasheq()]
                                 #:id [id (fresh-optimization-id "stage")])
  (unless (string? experiment-id)
    (raise-argument-error 'make-optimization-stage "string?" experiment-id))
  (check-record-id 'make-optimization-stage id)
  (unless (or (symbol? name) (string? name))
    (raise-argument-error 'make-optimization-stage "symbol or string" name))
  (unless (memq status stage-statuses)
    (raise-argument-error 'make-optimization-stage "valid stage status" status))
  (unless (and (list? proposal-ids) (andmap string? proposal-ids))
    (raise-argument-error
     'make-optimization-stage "(listof string?) proposal IDs" proposal-ids))
  (unless (and (list? trial-ids) (andmap string? trial-ids))
    (raise-argument-error
     'make-optimization-stage "(listof string?) trial IDs" trial-ids))
  (unless (or (not budget-limit) (exact-nonnegative-integer? budget-limit))
    (raise-argument-error
     'make-optimization-stage "exact-nonnegative-integer? or #f" budget-limit))
  (unless (exact-nonnegative-integer? budget-used)
    (raise-argument-error
     'make-optimization-stage "exact-nonnegative-integer?" budget-used))
  (optimization-stage
   id experiment-id name status strategy strategy-state
   input-cohort-id output-cohort-id
   (immutable-list-copy proposal-ids) (immutable-list-copy trial-ids)
   budget-limit budget-used seed stopping-reason
   (immutable-metadata 'make-optimization-stage metadata)))

(struct optimization-cohort (id experiment-id name trials metadata)
  #:transparent)

(define cohort? optimization-cohort?)
(define cohort-id optimization-cohort-id)
(define cohort-experiment-id optimization-cohort-experiment-id)
(define cohort-name optimization-cohort-name)
(define cohort-trials optimization-cohort-trials)
(define cohort-metadata optimization-cohort-metadata)

(define (make-cohort-record experiment-id name trials metadata)
  (optimization-cohort
   (fresh-optimization-id "cohort") experiment-id name
   (immutable-list-copy trials)
   (immutable-metadata 'make-cohort-record metadata)))

(define (cohort-succeeded cohort)
  (cohort-filter cohort (lambda (trial) (eq? (trial-status trial) 'succeeded))
                 #:name (format "~a succeeded" (cohort-name cohort))))

(define (cohort-failed cohort)
  (cohort-filter cohort (lambda (trial) (eq? (trial-status trial) 'failed))
                 #:name (format "~a failed" (cohort-name cohort))))

(define (cohort-filter cohort predicate #:name [name (cohort-name cohort)])
  (unless (cohort? cohort)
    (raise-argument-error 'cohort-filter "cohort?" cohort))
  (unless (and (procedure? predicate) (procedure-arity-includes? predicate 1))
    (raise-argument-error 'cohort-filter "procedure accepting one argument" predicate))
  (make-cohort-record
   (cohort-experiment-id cohort) name
   (filter predicate (cohort-trials cohort))
   (cohort-metadata cohort)))

(define (cohort-sort cohort #:by key #:less-than? [less-than? <]
                     #:name [name (cohort-name cohort)])
  (unless (cohort? cohort)
    (raise-argument-error 'cohort-sort "cohort?" cohort))
  (unless (and (procedure? key) (procedure-arity-includes? key 1))
    (raise-argument-error 'cohort-sort "procedure accepting one argument" key))
  (unless (and (procedure? less-than?) (procedure-arity-includes? less-than? 2))
    (raise-argument-error 'cohort-sort "two-argument comparison procedure" less-than?))
  (make-cohort-record
   (cohort-experiment-id cohort) name
   (sort (cohort-trials cohort)
         (lambda (left right) (less-than? (key left) (key right))))
   (cohort-metadata cohort)))

(define (cohort-take cohort count #:name [name (cohort-name cohort)])
  (unless (cohort? cohort)
    (raise-argument-error 'cohort-take "cohort?" cohort))
  (unless (exact-nonnegative-integer? count)
    (raise-argument-error 'cohort-take "exact-nonnegative-integer?" count))
  (make-cohort-record
   (cohort-experiment-id cohort) name
   (take (cohort-trials cohort) (min count (length (cohort-trials cohort))))
   (cohort-metadata cohort)))

(define (cohort->table cohort)
  (unless (cohort? cohort)
    (raise-argument-error 'cohort->table "cohort?" cohort))
  (for/list ([trial (in-list (cohort-trials cohort))])
    (hasheq 'trial-id (trial-id trial)
            'status (trial-status trial)
            'candidate (candidate->alist (trial-candidate trial))
            'metrics (and (trial-measurements trial)
                          (measurements->alist (trial-measurements trial))))))

;; -------------------------------------------------------------------------
;; Store protocol
;; -------------------------------------------------------------------------

(define-generics experiment-store
  (store-add-trial! experiment-store experiment-id trial)
  (store-update-trial! experiment-store experiment-id trial)
  (store-trials experiment-store experiment-id)
  (store-add-proposal! experiment-store experiment-id proposal)
  (store-proposals experiment-store experiment-id)
  (store-add-stage! experiment-store experiment-id stage)
  (store-update-stage! experiment-store experiment-id stage)
  (store-stages experiment-store experiment-id)
  (store-add-cohort! experiment-store experiment-id cohort)
  (store-cohorts experiment-store experiment-id))

(define (table-add! who table experiment-id record id-accessor)
  (define old (hash-ref table experiment-id '()))
  (when (findf (lambda (existing)
                 (equal? (id-accessor existing) (id-accessor record)))
               old)
    (raise-arguments-error who "duplicate record identifier"
                           "id" (id-accessor record)))
  (hash-set! table experiment-id (append old (list record)))
  record)

(define (table-update! who table experiment-id record id-accessor)
  (define old (hash-ref table experiment-id '()))
  (unless (findf (lambda (existing)
                   (equal? (id-accessor existing) (id-accessor record)))
                 old)
    (raise-arguments-error
     who "unknown record identifier" "id" (id-accessor record)))
  (hash-set!
   table experiment-id
   (for/list ([existing (in-list old)])
     (if (equal? (id-accessor existing) (id-accessor record))
         record
         existing)))
  record)

(struct memory-experiment-store
  (trial-table proposal-table stage-table cohort-table)
  #:transparent
  #:methods gen:experiment-store
  [(define (store-add-trial! store experiment-id trial)
     (table-add! 'store-add-trial!
                 (memory-experiment-store-trial-table store)
                 experiment-id trial trial-id))
   (define (store-update-trial! store experiment-id trial)
     (table-update! 'store-update-trial!
                    (memory-experiment-store-trial-table store)
                    experiment-id trial trial-id))
   (define (store-trials store experiment-id)
     (hash-ref (memory-experiment-store-trial-table store) experiment-id '()))
   (define (store-add-proposal! store experiment-id proposal)
     (table-add! 'store-add-proposal!
                 (memory-experiment-store-proposal-table store)
                 experiment-id proposal proposal-id))
   (define (store-proposals store experiment-id)
     (hash-ref (memory-experiment-store-proposal-table store) experiment-id '()))
   (define (store-add-stage! store experiment-id stage)
     (table-add! 'store-add-stage!
                 (memory-experiment-store-stage-table store)
                 experiment-id stage optimization-stage-id))
   (define (store-update-stage! store experiment-id stage)
     (table-update! 'store-update-stage!
                    (memory-experiment-store-stage-table store)
                    experiment-id stage optimization-stage-id))
   (define (store-stages store experiment-id)
     (hash-ref (memory-experiment-store-stage-table store) experiment-id '()))
   (define (store-add-cohort! store experiment-id cohort)
     (table-add! 'store-add-cohort!
                 (memory-experiment-store-cohort-table store)
                 experiment-id cohort cohort-id))
   (define (store-cohorts store experiment-id)
     (hash-ref (memory-experiment-store-cohort-table store) experiment-id '()))])

(define (make-memory-experiment-store)
  (memory-experiment-store
   (make-hash) (make-hash) (make-hash) (make-hash)))

;; -------------------------------------------------------------------------
;; Experiments
;; -------------------------------------------------------------------------

(struct optimization-experiment (id name parameter-space store metadata)
  #:transparent)

(define (make-optimization-experiment name space
                                      #:store [store (make-memory-experiment-store)]
                                      #:metadata [metadata #hasheq()]
                                      #:id [id (fresh-optimization-id "experiment")])
  (unless (or (string? name) (symbol? name))
    (raise-argument-error 'make-optimization-experiment "string or symbol" name))
  (check-record-id 'make-optimization-experiment id)
  (unless (parameter-space? space)
    (raise-argument-error
     'make-optimization-experiment "parameter-space?" space))
  (unless (experiment-store? store)
    (raise-argument-error
     'make-optimization-experiment "experiment-store?" store))
  (optimization-experiment
   id name space store (immutable-metadata 'make-optimization-experiment metadata)))

(define (experiment-record-trial! experiment trial)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'experiment-record-trial! "optimization-experiment?" experiment))
  (unless (trial? trial)
    (raise-argument-error 'experiment-record-trial! "trial?" trial))
  (store-add-trial!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   trial))

(define (experiment-update-trial! experiment trial)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'experiment-update-trial! "optimization-experiment?" experiment))
  (unless (trial? trial)
    (raise-argument-error 'experiment-update-trial! "trial?" trial))
  (store-update-trial!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   trial))

(define (experiment-record-proposal! experiment proposal)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'experiment-record-proposal! "optimization-experiment?" experiment))
  (unless (proposal? proposal)
    (raise-argument-error 'experiment-record-proposal! "proposal?" proposal))
  (store-add-proposal!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   proposal))

(define (experiment-add-stage! experiment name
                               #:status [status 'planned]
                               #:strategy [strategy #f]
                               #:strategy-state [strategy-state #f]
                               #:input-cohort-id [input-cohort-id #f]
                               #:output-cohort-id [output-cohort-id #f]
                               #:proposal-ids [proposal-ids '()]
                               #:trial-ids [trial-ids '()]
                               #:budget-limit [budget-limit #f]
                               #:budget-used [budget-used 0]
                               #:seed [seed #f]
                               #:stopping-reason [stopping-reason #f]
                               #:metadata [metadata #hasheq()])
  (define stage
    (make-optimization-stage
     (optimization-experiment-id experiment) name
     #:status status
     #:strategy strategy
     #:strategy-state strategy-state
     #:input-cohort-id input-cohort-id
     #:output-cohort-id output-cohort-id
     #:proposal-ids proposal-ids
     #:trial-ids trial-ids
     #:budget-limit budget-limit
     #:budget-used budget-used
     #:seed seed
     #:stopping-reason stopping-reason
     #:metadata metadata))
  (store-add-stage!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   stage))

(define (experiment-update-stage! experiment stage)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'experiment-update-stage! "optimization-experiment?" experiment))
  (unless (optimization-stage? stage)
    (raise-argument-error
     'experiment-update-stage! "optimization-stage?" stage))
  (unless (equal? (optimization-stage-experiment-id stage)
                  (optimization-experiment-id experiment))
    (raise-arguments-error
     'experiment-update-stage! "stage belongs to another experiment"
     "stage-experiment-id" (optimization-stage-experiment-id stage)
     "experiment-id" (optimization-experiment-id experiment)))
  (store-update-stage!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   stage))

(define (known-trial? experiment trial)
  (findf (lambda (existing) (equal? (trial-id existing) (trial-id trial)))
         (experiment-trials experiment)))

(define (experiment-add-cohort! experiment name trials
                                #:metadata [metadata #hasheq()])
  (unless (and (list? trials) (andmap trial? trials))
    (raise-argument-error 'experiment-add-cohort! "(listof trial?)" trials))
  (for ([trial (in-list trials)])
    (unless (known-trial? experiment trial)
      (raise-arguments-error
       'experiment-add-cohort!
       "cohort trials must already belong to the experiment"
       "trial-id" (trial-id trial))))
  (define cohort
    (make-cohort-record
     (optimization-experiment-id experiment) name trials metadata))
  (store-add-cohort!
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)
   cohort))

(define (experiment-select experiment
                           #:where [predicate (lambda (trial) #t)]
                           #:name [name 'selection]
                           #:metadata [metadata #hasheq()])
  (experiment-add-cohort!
   experiment name (filter predicate (experiment-trials experiment))
   #:metadata metadata))

(define (experiment-trials experiment)
  (store-trials
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)))

(define (experiment-proposals experiment)
  (store-proposals
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)))

(define (experiment-stages experiment)
  (store-stages
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)))

(define (experiment-cohorts experiment)
  (store-cohorts
   (optimization-experiment-store experiment)
   (optimization-experiment-id experiment)))

(define (experiment-failures experiment)
  (filter (lambda (trial) (eq? (trial-status trial) 'failed))
          (experiment-trials experiment)))
