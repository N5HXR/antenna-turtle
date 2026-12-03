#lang racket/base

(require racket/format
         racket/list
         racket/runtime-path
         plot/no-gui
         "optimization-experiment.rkt"
         "optimization-fitness.rkt"
         "optimization-stage.rkt"
         "plot-cursor.rkt")

(provide
 optimization-progress
 optimization-trial-table
 display-optimization-trial-table
 optimization-convergence-data
 optimization-tradeoff-data
 show-optimization-convergence
 show-optimization-tradeoff)

(define-runtime-path interactive-plot-path "interactive-plot.rkt")

(define (selected-trials who experiment cohort)
  (unless (optimization-experiment? experiment)
    (raise-argument-error who "optimization-experiment?" experiment))
  (cond
    [(not cohort) (experiment-trials experiment)]
    [(cohort? cohort)
     (unless (equal? (cohort-experiment-id cohort)
                     (optimization-experiment-id experiment))
       (raise-arguments-error
        who "cohort belongs to another experiment"
        "cohort-id" (cohort-id cohort)))
     (cohort-trials cohort)]
    [else (raise-argument-error who "cohort? or #f" cohort)]))

(define (optimization-progress experiment)
  (unless (optimization-experiment? experiment)
    (raise-argument-error
     'optimization-progress "optimization-experiment?" experiment))
  (for/list ([stage (in-list (experiment-stages experiment))])
    (stage-summary experiment stage)))

(define (successful-metric-names trials)
  (remove-duplicates
   (for*/list ([trial (in-list trials)]
               #:when (eq? (trial-status trial) 'succeeded)
               [entry (in-list
                       (measurements-metrics (trial-measurements trial)))])
     (metric-name entry))
   eq?))

(define (check-symbol-list who label value)
  (unless (and (list? value) (andmap symbol? value))
    (raise-argument-error who (format "(listof symbol?) for ~a" label) value)))

(define (optimization-trial-table experiment
                                  #:cohort [cohort #f]
                                  #:parameters [parameter-names #f]
                                  #:metrics [metric-names #f]
                                  #:fitness [fitness #f])
  (define trials (selected-trials 'optimization-trial-table experiment cohort))
  (define parameters
    (or parameter-names
        (map parameter-name
             (parameter-space-parameters
              (optimization-experiment-parameter-space experiment)))))
  (define metrics (or metric-names (successful-metric-names trials)))
  (check-symbol-list 'optimization-trial-table 'parameters parameters)
  (check-symbol-list 'optimization-trial-table 'metrics metrics)
  (when (and fitness (not (fitness-policy? fitness)))
    (raise-argument-error
     'optimization-trial-table "fitness-policy? or #f" fitness))
  (for/list ([trial (in-list trials)] [index (in-naturals 1)])
    (define succeeded? (eq? (trial-status trial) 'succeeded))
    (define result (and succeeded? (trial-measurements trial)))
    (define score (and fitness (score-trial fitness trial)))
    (hasheq
     'evaluation index
     'trial-id (trial-id trial)
     'stage-id (trial-stage-id trial)
     'status (trial-status trial)
     'parameters
     (for/list ([name (in-list parameters)])
       (cons name (candidate-ref (trial-candidate trial) name #f)))
     'metrics
     (for/list ([name (in-list metrics)])
       (define entry (and result (metric-ref result name #f)))
       (cons name
             (and entry (metric-available? entry) (metric-value entry))))
     'fitness
     (and score
          (hasheq 'eligible? (fitness-score-eligible? score)
                  'feasible? (fitness-score-feasible? score)
                  'objective (fitness-score-objective-value score)
                  'penalty (fitness-score-penalty score))))))

(define (cell-string value)
  (cond
    [(not value) "—"]
    [(exact-integer? value) (number->string value)]
    [(real? value) (~r value #:precision '(= 4))]
    [else (format "~a" value)]))

(define (display-optimization-trial-table experiment
                                          #:cohort [cohort #f]
                                          #:parameters [parameters #f]
                                          #:metrics [metrics #f]
                                          #:fitness [fitness #f]
                                          #:port [port (current-output-port)])
  (define rows
    (optimization-trial-table
     experiment #:cohort cohort #:parameters parameters #:metrics metrics
     #:fitness fitness))
  (define parameter-names
    (if (pair? rows) (map car (hash-ref (car rows) 'parameters)) '()))
  (define metric-names
    (if (pair? rows) (map car (hash-ref (car rows) 'metrics)) '()))
  (define headers (append '(evaluation status) parameter-names metric-names))
  (define raw-rows
    (for/list ([row (in-list rows)])
      (append
       (list (hash-ref row 'evaluation) (hash-ref row 'status))
       (map cdr (hash-ref row 'parameters))
       (map cdr (hash-ref row 'metrics)))))
  (define widths
    (for/list ([column (in-range (length headers))])
      (min 24
           (max (string-length (format "~a" (list-ref headers column)))
                (for/fold ([width 0]) ([row (in-list raw-rows)])
                  (max width
                       (string-length
                        (cell-string (list-ref row column)))))))))
  (define (print-row values)
    (for ([value (in-list values)] [width (in-list widths)])
      (fprintf port "~a " (~a (cell-string value) #:width width #:align 'right)))
    (newline port))
  (print-row headers)
  (for ([width (in-list widths)])
    (fprintf port "~a " (make-string width #\-)))
  (newline port)
  (for ([row (in-list raw-rows)]) (print-row row))
  (void))

(define (optimization-convergence-data experiment fitness
                                       #:cohort [cohort #f])
  (unless (fitness-policy? fitness)
    (raise-argument-error
     'optimization-convergence-data "fitness-policy?" fitness))
  (define trials
    (selected-trials 'optimization-convergence-data experiment cohort))
  (define incumbent #f)
  (for/fold ([points '()]) ([trial (in-list trials)] [index (in-naturals 1)])
    (define score (score-trial fitness trial))
    (when (and (fitness-score-eligible? score)
               (or (not incumbent)
                   (fitness-score-better?
                    fitness score (score-trial fitness incumbent))))
      (set! incumbent trial))
    (if incumbent
        (append
         points
         (list
          (hasheq
           'evaluation index
           'trial-id (trial-id incumbent)
           'candidate (candidate->alist (trial-candidate incumbent))
           'objective
           (fitness-score-objective-value
            (score-trial fitness incumbent))
           'penalty
           (fitness-score-penalty (score-trial fitness incumbent))
           'feasible?
           (fitness-score-feasible? (score-trial fitness incumbent)))))
        points)))

(define missing-value (gensym 'missing-value))

(define (trial-value trial name)
  (define parameter-value (candidate-ref (trial-candidate trial) name missing-value))
  (cond
    [(not (eq? parameter-value missing-value)) parameter-value]
    [(eq? (trial-status trial) 'succeeded)
     (define entry (metric-ref (trial-measurements trial) name #f))
     (and entry (metric-available? entry) (metric-value entry))]
    [else #f]))

(define (optimization-tradeoff-data experiment
                                    #:x x-name
                                    #:y y-name
                                    #:cohort [cohort #f])
  (unless (symbol? x-name)
    (raise-argument-error 'optimization-tradeoff-data "symbol? x" x-name))
  (unless (symbol? y-name)
    (raise-argument-error 'optimization-tradeoff-data "symbol? y" y-name))
  (filter-map
   (lambda (trial index)
     (define x (trial-value trial x-name))
     (define y (trial-value trial y-name))
     (and (real? x) (real? y)
          (hasheq 'evaluation index
                  'trial-id (trial-id trial)
                  'candidate (candidate->alist (trial-candidate trial))
                  'x x 'y y)))
   (selected-trials 'optimization-tradeoff-data experiment cohort)
   (range 1 (add1 (length
                   (selected-trials
                    'optimization-tradeoff-data experiment cohort))))))

(define (interactive-plot-procedure)
  (dynamic-require interactive-plot-path 'show-interactive-plot))

(define (show-optimization-convergence experiment fitness
                                       #:cohort [cohort #f]
                                       #:title [title "Optimization convergence"])
  (define data
    (optimization-convergence-data experiment fitness #:cohort cohort))
  (unless (pair? data)
    (raise-user-error 'show-optimization-convergence
                      "there are no eligible trials to plot"))
  (define series
    (cursor-series
     "incumbent"
     (for/list ([row (in-list data)])
       (vector (hash-ref row 'evaluation)
               (hash-ref row 'objective)))
     "steelblue"))
  ((interactive-plot-procedure)
   (list (lines (cursor-series-points series)
                #:color (cursor-series-color series)
                #:width 2))
   (list series)
   (lambda (_series point)
     (format "evaluation ~a | incumbent objective ~a"
             (vector-ref point 0) (vector-ref point 1)))
   #:title title #:x-label "authoritative evaluation"
   #:y-label "incumbent objective" #:legend? #f))

(define (show-optimization-tradeoff experiment
                                    #:x x-name
                                    #:y y-name
                                    #:cohort [cohort #f]
                                    #:title [title "Optimization tradeoff"])
  (define data
    (optimization-tradeoff-data
     experiment #:x x-name #:y y-name #:cohort cohort))
  (unless (pair? data)
    (raise-user-error 'show-optimization-tradeoff
                      "there are no numeric trial values to plot"))
  (define series
    (cursor-series
     "trials"
     (for/list ([row (in-list data)])
       (vector (hash-ref row 'x) (hash-ref row 'y)
               (hash-ref row 'evaluation)))
     "firebrick"))
  ((interactive-plot-procedure)
   (list (points (for/list ([point (in-list (cursor-series-points series))])
                   (vector (vector-ref point 0) (vector-ref point 1)))
                 #:color (cursor-series-color series)
                 #:fill-color (cursor-series-color series)
                 #:sym 'fullcircle5 #:size 7))
   (list series)
   (lambda (_series point)
     (format "~a ~a | ~a ~a | evaluation ~a"
             x-name (vector-ref point 0)
             y-name (vector-ref point 1)
             (vector-ref point 2)))
   #:title title #:x-label (symbol->string x-name)
   #:y-label (symbol->string y-name) #:legend? #f #:cursor-rule? #f))
