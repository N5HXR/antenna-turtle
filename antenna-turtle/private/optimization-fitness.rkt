#lang racket/base

(require racket/list
         racket/match
         racket/math
         "optimization-experiment.rkt"
         "optimization-id.rkt")

(provide
 maximize
 minimize
 objective?
 objective-metric
 objective-direction
 at-least
 at-most
 soft-goal?
 hard-at-least
 hard-at-most
 hard-constraint?
 criterion-metric
 criterion-relation
 criterion-target
 criterion-tolerance
 criterion-weight
 criterion-missing-policy
 fitness-policy
 fitness-policy?
 fitness-policy-id
 fitness-policy-name
 fitness-policy-objective
 fitness-policy-goals
 fitness-policy-constraints
 fitness-policy-ranking
 fitness-policy-version
 fitness-policy-metadata
 score-trial
 fitness-score?
 fitness-score-policy-id
 fitness-score-policy-version
 fitness-score-trial-id
 fitness-score-eligible?
 fitness-score-feasible?
 fitness-score-objective-value
 fitness-score-soft-penalty
 fitness-score-constraint-violation
 fitness-score-penalty
 fitness-score-components
 fitness-score-explanation
 fitness-component?
 fitness-component-kind
 fitness-component-metric
 fitness-component-relation
 fitness-component-target
 fitness-component-observed
 fitness-component-tolerance
 fitness-component-weight
 fitness-component-violation
 fitness-component-weighted-violation
 fitness-component-available?
 fitness-component-missing-policy
 fitness-score-better?
 score-cohort
 rank-cohort
 cohort-best
 cohort-score-table)

(define (finite-real? value)
  (and (real? value)
       (not (and (inexact? value)
                 (or (eqv? value +inf.0)
                     (eqv? value -inf.0)
                     (not (= value value)))))))

(define (metric-symbol who value)
  (unless (symbol? value)
    (raise-argument-error who "symbol?" value))
  value)

(struct optimization-objective (metric direction)
  #:transparent)

(define objective? optimization-objective?)
(define objective-metric optimization-objective-metric)
(define objective-direction optimization-objective-direction)

(define (maximize metric)
  (optimization-objective (metric-symbol 'maximize metric) 'maximize))

(define (minimize metric)
  (optimization-objective (metric-symbol 'minimize metric) 'minimize))

(struct fitness-criterion
  (kind metric relation target tolerance weight missing-policy)
  #:transparent)

(define (soft-goal? value)
  (and (fitness-criterion? value)
       (eq? (fitness-criterion-kind value) 'soft-goal)))

(define (hard-constraint? value)
  (and (fitness-criterion? value)
       (eq? (fitness-criterion-kind value) 'hard-constraint)))

(define criterion-metric fitness-criterion-metric)
(define criterion-relation fitness-criterion-relation)
(define criterion-target fitness-criterion-target)
(define criterion-tolerance fitness-criterion-tolerance)
(define criterion-weight fitness-criterion-weight)
(define criterion-missing-policy fitness-criterion-missing-policy)

(define (check-missing-policy who value)
  (unless (or (memq value '(reject ignore))
              (and (finite-real? value) (>= value 0)))
    (raise-argument-error
     who "(or/c 'reject 'ignore nonnegative-finite-real?)" value)))

(define (make-criterion who kind relation metric target tolerance weight missing)
  (metric-symbol who metric)
  (unless (finite-real? target)
    (raise-argument-error who "finite real target" target))
  (unless (and (finite-real? tolerance) (> tolerance 0))
    (raise-argument-error who "positive finite tolerance" tolerance))
  (unless (and (finite-real? weight) (> weight 0))
    (raise-argument-error who "positive finite weight" weight))
  (check-missing-policy who missing)
  (fitness-criterion kind metric relation target tolerance weight missing))

(define (at-least metric target
                  #:weight [weight 1]
                  #:tolerance tolerance
                  #:missing [missing 'reject])
  (make-criterion
   'at-least 'soft-goal 'at-least metric target tolerance weight missing))

(define (at-most metric target
                 #:weight [weight 1]
                 #:tolerance tolerance
                 #:missing [missing 'reject])
  (make-criterion
   'at-most 'soft-goal 'at-most metric target tolerance weight missing))

(define (hard-at-least metric target
                       #:tolerance tolerance
                       #:missing [missing 'reject])
  (make-criterion
   'hard-at-least 'hard-constraint 'at-least
   metric target tolerance 1 missing))

(define (hard-at-most metric target
                      #:tolerance tolerance
                      #:missing [missing 'reject])
  (make-criterion
   'hard-at-most 'hard-constraint 'at-most
   metric target tolerance 1 missing))

(struct optimization-fitness-policy
  (id name objective goals constraints ranking version metadata)
  #:transparent)

(define fitness-policy? optimization-fitness-policy?)
(define fitness-policy-id optimization-fitness-policy-id)
(define fitness-policy-name optimization-fitness-policy-name)
(define fitness-policy-objective optimization-fitness-policy-objective)
(define fitness-policy-goals optimization-fitness-policy-goals)
(define fitness-policy-constraints optimization-fitness-policy-constraints)
(define fitness-policy-ranking optimization-fitness-policy-ranking)
(define fitness-policy-version optimization-fitness-policy-version)
(define fitness-policy-metadata optimization-fitness-policy-metadata)

(define (fitness-policy #:objective objective
                        #:goals [goals '()]
                        #:constraints [constraints '()]
                        #:ranking [ranking 'feasibility-first]
                        #:name [name 'fitness]
                        #:version [version 1]
                        #:metadata [metadata #hasheq()]
                        #:id [id (fresh-optimization-id "fitness-policy")])
  (unless (objective? objective)
    (raise-argument-error 'fitness-policy "objective?" objective))
  (unless (and (list? goals) (andmap soft-goal? goals))
    (raise-argument-error 'fitness-policy "(listof soft-goal?)" goals))
  (unless (and (list? constraints) (andmap hard-constraint? constraints))
    (raise-argument-error
     'fitness-policy "(listof hard-constraint?)" constraints))
  (unless (memq ranking '(weighted-penalty feasibility-first))
    (raise-argument-error
     'fitness-policy "(or/c 'weighted-penalty 'feasibility-first)" ranking))
  (unless (or (symbol? name) (string? name))
    (raise-argument-error 'fitness-policy "symbol or string" name))
  (unless (and (string? id) (positive? (string-length id)))
    (raise-argument-error 'fitness-policy "non-empty string identifier" id))
  (unless (hash? metadata)
    (raise-argument-error 'fitness-policy "hash?" metadata))
  (optimization-fitness-policy
   id name objective goals constraints ranking version
   (if (immutable? metadata)
       metadata
       (make-immutable-hash (hash->list metadata)))))

(struct criterion-score
  (kind metric relation target observed tolerance weight violation
        weighted-violation available? missing-policy)
  #:transparent)

(define fitness-component? criterion-score?)
(define fitness-component-kind criterion-score-kind)
(define fitness-component-metric criterion-score-metric)
(define fitness-component-relation criterion-score-relation)
(define fitness-component-target criterion-score-target)
(define fitness-component-observed criterion-score-observed)
(define fitness-component-tolerance criterion-score-tolerance)
(define fitness-component-weight criterion-score-weight)
(define fitness-component-violation criterion-score-violation)
(define fitness-component-weighted-violation
  criterion-score-weighted-violation)
(define fitness-component-available? criterion-score-available?)
(define fitness-component-missing-policy criterion-score-missing-policy)

(struct optimization-fitness-score
  (policy-id policy-version trial-id eligible? feasible? objective-value
             soft-penalty constraint-violation penalty components explanation)
  #:transparent)

(define fitness-score? optimization-fitness-score?)
(define fitness-score-policy-id optimization-fitness-score-policy-id)
(define fitness-score-policy-version optimization-fitness-score-policy-version)
(define fitness-score-trial-id optimization-fitness-score-trial-id)
(define fitness-score-eligible? optimization-fitness-score-eligible?)
(define fitness-score-feasible? optimization-fitness-score-feasible?)
(define fitness-score-objective-value optimization-fitness-score-objective-value)
(define fitness-score-soft-penalty optimization-fitness-score-soft-penalty)
(define fitness-score-constraint-violation
  optimization-fitness-score-constraint-violation)
(define fitness-score-penalty optimization-fitness-score-penalty)
(define fitness-score-components optimization-fitness-score-components)
(define fitness-score-explanation optimization-fitness-score-explanation)

(define (criterion-violation criterion observed)
  (match (criterion-relation criterion)
    ['at-least
     (max 0 (/ (- (criterion-target criterion) observed)
               (criterion-tolerance criterion)))]
    ['at-most
     (max 0 (/ (- observed (criterion-target criterion))
               (criterion-tolerance criterion)))]))

(define (score-criterion result criterion)
  (define record (metric-ref result (criterion-metric criterion) #f))
  (define available? (and record (metric-available? record)))
  (define missing (criterion-missing-policy criterion))
  (define observed (and available? (metric-value record)))
  (define violation
    (cond
      [available? (criterion-violation criterion observed)]
      [(eq? missing 'ignore) 0]
      [(eq? missing 'reject) +inf.0]
      [else missing]))
  (criterion-score
   (fitness-criterion-kind criterion)
   (criterion-metric criterion)
   (criterion-relation criterion)
   (criterion-target criterion)
   observed
   (criterion-tolerance criterion)
   (criterion-weight criterion)
   violation
   (* (criterion-weight criterion) violation)
   available?
   missing))

(define (normalized-soft-penalty components)
  (cond
    [(null? components) 0]
    [(ormap (lambda (component)
              (infinite? (criterion-score-weighted-violation component)))
            components)
     +inf.0]
    [else
     (/ (for/sum ([component (in-list components)])
          (criterion-score-weighted-violation component))
        (for/sum ([component (in-list components)])
          (criterion-score-weight component)))]))

(define (constraint-total components)
  (for/sum ([component (in-list components)])
    (criterion-score-violation component)))

(define (valid-objective-value result objective)
  (define record (metric-ref result (objective-metric objective) #f))
  (and record (metric-available? record) (metric-value record)))

(define (score-explanation eligible? feasible? objective-value
                           soft-penalty constraint-violation)
  (cond
    [(not eligible?) "ineligible: trial or required metric is unavailable"]
    [(not feasible?)
     (format "infeasible: normalized hard-constraint violation ~a; soft penalty ~a"
             constraint-violation soft-penalty)]
    [else
     (format "feasible: soft penalty ~a; objective ~a"
             soft-penalty objective-value)]))

(define (score-trial policy trial)
  (unless (fitness-policy? policy)
    (raise-argument-error 'score-trial "fitness-policy?" policy))
  (unless (trial? trial)
    (raise-argument-error 'score-trial "trial?" trial))
  (define result (trial-measurements trial))
  (define successful? (and (eq? (trial-status trial) 'succeeded) result))
  (define objective-value
    (and successful?
         (valid-objective-value result (fitness-policy-objective policy))))
  (define soft-components
    (if successful?
        (map (lambda (criterion) (score-criterion result criterion))
             (fitness-policy-goals policy))
        '()))
  (define constraint-components
    (if successful?
        (map (lambda (criterion) (score-criterion result criterion))
             (fitness-policy-constraints policy))
        '()))
  (define soft-penalty
    (if successful? (normalized-soft-penalty soft-components) +inf.0))
  (define constraint-violation
    (if successful? (constraint-total constraint-components) +inf.0))
  (define eligible?
    (and successful?
         objective-value
         (not (infinite? soft-penalty))
         (not (infinite? constraint-violation))))
  (define feasible? (and eligible? (zero? constraint-violation)))
  (define penalty
    (if eligible? (+ soft-penalty constraint-violation) +inf.0))
  (optimization-fitness-score
   (fitness-policy-id policy)
   (fitness-policy-version policy)
   (trial-id trial)
   (and eligible? #t)
   (and feasible? #t)
   objective-value
   soft-penalty
   constraint-violation
   penalty
   (append soft-components constraint-components)
   (score-explanation eligible? feasible? objective-value
                      soft-penalty constraint-violation)))

(define (objective-better? objective left right)
  (case (objective-direction objective)
    [(maximize) (> left right)]
    [(minimize) (< left right)]))

(define (number-less? left right)
  (and (< left right) #t))

(define (fitness-score-better? policy left right)
  (unless (fitness-policy? policy)
    (raise-argument-error 'fitness-score-better? "fitness-policy?" policy))
  (unless (and (fitness-score? left) (fitness-score? right))
    (raise-arguments-error
     'fitness-score-better? "expected two fitness scores"
     "left" left "right" right))
  (unless (and (equal? (fitness-score-policy-id left)
                       (fitness-policy-id policy))
               (equal? (fitness-score-policy-id right)
                       (fitness-policy-id policy)))
    (raise-arguments-error
     'fitness-score-better?
     "scores must have been derived from the supplied policy"
     "policy-id" (fitness-policy-id policy)
     "left-policy-id" (fitness-score-policy-id left)
     "right-policy-id" (fitness-score-policy-id right)))
  (cond
    [(and (fitness-score-eligible? left)
          (not (fitness-score-eligible? right))) #t]
    [(and (not (fitness-score-eligible? left))
          (fitness-score-eligible? right)) #f]
    [(not (fitness-score-eligible? left)) #f]
    [(and (fitness-score-feasible? left)
          (not (fitness-score-feasible? right))) #t]
    [(and (not (fitness-score-feasible? left))
          (fitness-score-feasible? right)) #f]
    [else
     (define ranking (fitness-policy-ranking policy))
     (define left-primary
       (if (eq? ranking 'feasibility-first)
           (fitness-score-constraint-violation left)
           (fitness-score-penalty left)))
     (define right-primary
       (if (eq? ranking 'feasibility-first)
           (fitness-score-constraint-violation right)
           (fitness-score-penalty right)))
     (cond
       [(number-less? left-primary right-primary) #t]
       [(number-less? right-primary left-primary) #f]
       [(number-less? (fitness-score-soft-penalty left)
                      (fitness-score-soft-penalty right)) #t]
       [(number-less? (fitness-score-soft-penalty right)
                      (fitness-score-soft-penalty left)) #f]
       [else
        (objective-better?
         (fitness-policy-objective policy)
         (fitness-score-objective-value left)
         (fitness-score-objective-value right))])]))

(define (score-cohort cohort policy)
  (unless (cohort? cohort)
    (raise-argument-error 'score-cohort "cohort?" cohort))
  (for/list ([trial (in-list (cohort-trials cohort))])
    (cons trial (score-trial policy trial))))

(define (rank-cohort cohort policy #:name [name (cohort-name cohort)])
  (define scores
    (for/hash ([pair (in-list (score-cohort cohort policy))])
      (values (trial-id (car pair)) (cdr pair))))
  (cohort-sort
   cohort
   #:by values
   #:less-than?
   (lambda (left right)
     (fitness-score-better?
      policy
      (hash-ref scores (trial-id left))
      (hash-ref scores (trial-id right))))
   #:name name))

(define (cohort-best cohort policy)
  (define ranked (rank-cohort cohort policy))
  (and (pair? (cohort-trials ranked))
       (let ([trial (car (cohort-trials ranked))])
         (and (fitness-score-eligible? (score-trial policy trial)) trial))))

(define (component->hash component)
  (hasheq 'kind (criterion-score-kind component)
          'metric (criterion-score-metric component)
          'relation (criterion-score-relation component)
          'target (criterion-score-target component)
          'observed (criterion-score-observed component)
          'tolerance (criterion-score-tolerance component)
          'weight (criterion-score-weight component)
          'violation (criterion-score-violation component)
          'weighted-violation (criterion-score-weighted-violation component)
          'available? (criterion-score-available? component)
          'missing-policy (criterion-score-missing-policy component)))

(define (cohort-score-table cohort policy)
  (for/list ([pair (in-list (score-cohort (rank-cohort cohort policy) policy))])
    (define trial (car pair))
    (define score (cdr pair))
    (hasheq 'trial-id (trial-id trial)
            'candidate (candidate->alist (trial-candidate trial))
            'eligible? (fitness-score-eligible? score)
            'feasible? (fitness-score-feasible? score)
            'objective (fitness-score-objective-value score)
            'soft-penalty (fitness-score-soft-penalty score)
            'constraint-violation
            (fitness-score-constraint-violation score)
            'penalty (fitness-score-penalty score)
            'components (map component->hash
                             (fitness-score-components score))
            'explanation (fitness-score-explanation score))))
