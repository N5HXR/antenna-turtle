#lang racket/base

(require racket/format
         racket/list
         racket/math
         racket/runtime-path
         racket/string
         plot/no-gui
         "core.rkt"
         "model-shake-failure.rkt"
         "model-shake.rkt"
         "optimization-experiment.rkt"
         "plot-cursor.rkt")

(provide
 (struct-out model-shake-metric-summary)
 (struct-out model-shake-summary)
 summarize-model-shake
 model-shake-report
 show-model-shake-report
 model-shake-metric-data
 show-model-shake)

(struct model-shake-metric-summary
  (name units baseline median minimum maximum maximum-baseline-deviation
        valid-count unavailable-count)
  #:transparent)

(struct model-shake-summary
  (engine seed requested-successes successful-variants variant-attempts
          total-attempts failed-attempts failure-counts options
          maximum-realized-excursion segmentation-factor-range metrics)
  #:transparent)

(define-runtime-path interactive-plot-path "interactive-plot.rkt")

;; Known audit metrics use stable, physically meaningful viewports so a small
;; spread looks small and separate audits remain visually comparable.  The
;; quantum controls how the viewport grows when an observation lies outside
;; the conventional range.
(struct metric-axis-policy (minimum maximum quantum) #:transparent)

(define metric-axis-policies
  (hasheq
   'gain                 (metric-axis-policy 0.0 30.0 5.0)
   'realized-gain        (metric-axis-policy 0.0 30.0 5.0)
   'front-to-back        (metric-axis-policy 0.0 40.0 5.0)
   'front-to-side        (metric-axis-policy 0.0 40.0 5.0)
   'return-loss          (metric-axis-policy 0.0 40.0 5.0)
   'vswr                 (metric-axis-policy 1.0 10.0 1.0)
   'resistance           (metric-axis-policy 0.0 100.0 10.0)
   'reactance            (metric-axis-policy -100.0 100.0 20.0)
   'impedance-magnitude  (metric-axis-policy 0.0 100.0 10.0)
   'conductance          (metric-axis-policy 0.0 0.1 0.01)
   'susceptance          (metric-axis-policy -0.1 0.1 0.02)
   'admittance-magnitude (metric-axis-policy 0.0 0.1 0.01)
   'average-gain-test    (metric-axis-policy 0.0 2.0 0.25)
   'input-power          (metric-axis-policy 0.0 2.0 0.25)
   'radiated-power       (metric-axis-policy 0.0 2.0 0.25)
   'structure-loss       (metric-axis-policy 0.0 1.0 0.1)
   'network-loss         (metric-axis-policy 0.0 1.0 0.1)
   'power-closure-error  (metric-axis-policy -0.05 0.05 0.01)))

(define (expanded-semantic-range policy values)
  (define low (metric-axis-policy-minimum policy))
  (define high (metric-axis-policy-maximum policy))
  (define quantum (metric-axis-policy-quantum policy))
  (define observed-low (apply min values))
  (define observed-high (apply max values))
  ;; Half a quantum keeps an exceptional point away from the frame, while the
  ;; floor/ceiling retain stable, readable tick domains.
  (list
   (if (< observed-low low)
       (* quantum (floor (/ (- observed-low (/ quantum 2.0)) quantum)))
       low)
   (if (> observed-high high)
       (* quantum (ceiling (/ (+ observed-high (/ quantum 2.0)) quantum)))
       high)))

(define (automatic-y-range metric-name values)
  (define policy (hash-ref metric-axis-policies metric-name #f))
  (and policy (expanded-semantic-range policy values)))

(define (resolve-y-range who requested metric-name values)
  (cond
    [(eq? requested 'auto) (automatic-y-range metric-name values)]
    [(eq? requested 'tight) #f]
    [(and (list? requested)
          (= (length requested) 2)
          (andmap finite-real? requested)
          (< (first requested) (second requested)))
     requested]
    [else
     (raise-argument-error
      who
      "(or/c 'auto 'tight (list/c finite-real? finite-real?)) with increasing bounds"
      requested)]))

(define (finite-real? value)
  (and (real? value) (rational? value)))

(define (numeric-metric-value trial name)
  (and (eq? (trial-status trial) 'succeeded)
       (let ([entry (metric-ref (trial-measurements trial) name #f)])
         (and entry
              (metric-available? entry)
              (finite-real? (metric-value entry))
              (metric-value entry)))))

(define (metric-names trials)
  (remove-duplicates
   (for*/list ([trial (in-list trials)]
               #:when (eq? (trial-status trial) 'succeeded)
               [entry (in-list
                       (measurements-metrics (trial-measurements trial)))]
               #:when (and (metric-available? entry)
                           (finite-real? (metric-value entry))))
     (metric-name entry))
   eq?))

(define (metric-units-from trials name)
  (for*/first ([trial (in-list trials)]
               #:when (eq? (trial-status trial) 'succeeded)
               [entry (in-list
                       (measurements-metrics (trial-measurements trial)))]
               #:when (eq? name (metric-name entry)))
    (metric-units entry)))

(define (median values)
  (define ordered (sort values <))
  (define count (length ordered))
  (cond
    [(odd? count) (list-ref ordered (quotient count 2))]
    [else
     (/ (+ (list-ref ordered (sub1 (quotient count 2)))
           (list-ref ordered (quotient count 2)))
        2)]))

(define (failure-class trial)
  (define failure (trial-failure trial))
  (define details (and failure (trial-failure-details failure)))
  (if (exn:fail:model-shake? details)
      (exn:fail:model-shake-category details)
      'unclassified-failure))

(define (failure-counts trials)
  (for/fold ([counts (hash)]) ([trial (in-list trials)])
    (define class (failure-class trial))
    (hash-update counts class add1 0)))

(define (offset-magnitude offset)
  (sqrt (+ (sqr (point3-x offset))
           (sqr (point3-y offset))
           (sqr (point3-z offset)))))

(define (maximum-realized-excursion variants)
  (define magnitudes
    (append
     (for*/list ([variant (in-list variants)]
                 [entry
                  (in-list
                   (model-shake-physical-plan-vertex-offsets
                    (model-shake-variant-physical-plan variant)))])
       (offset-magnitude (model-shake-vertex-offset-offset entry)))
     (for*/list ([variant (in-list variants)]
                 [entry
                  (in-list
                   (model-shake-physical-plan-edge-bows
                    (model-shake-variant-physical-plan variant)))])
       (offset-magnitude (model-shake-edge-bow-offset entry)))))
  (and (pair? magnitudes) (apply max magnitudes)))

(define (segmentation-factor-range variants)
  (define factors
    (for/list ([variant (in-list variants)]
               #:when
               (model-shake-nec2c-plan?
                (model-shake-variant-engine-plan variant)))
      (model-shake-nec2c-plan-factor
       (model-shake-variant-engine-plan variant))))
  (and (pair? factors) (list (apply min factors) (apply max factors))))

(define (summarize-model-shake audit)
  (unless (model-shake-audit? audit)
    (raise-argument-error 'summarize-model-shake "model-shake-audit?" audit))
  (define baseline (model-shake-audit-baseline-trial audit))
  (define attempts (model-shake-audit-variant-trials audit))
  (define successes
    (filter (lambda (trial) (eq? (trial-status trial) 'succeeded)) attempts))
  (define failures (model-shake-audit-failed-attempts audit))
  (define successful-variants
    (model-shake-audit-successful-variants audit))
  (define all-successes
    (if (eq? (trial-status baseline) 'succeeded)
        (cons baseline successes)
        successes))
  (define summaries
    (for/list ([name (in-list (metric-names all-successes))])
      (define baseline-value (numeric-metric-value baseline name))
      (define metric-values
        (filter values
                (map (lambda (trial) (numeric-metric-value trial name))
                     successes)))
      (model-shake-metric-summary
       name
       (metric-units-from all-successes name)
       baseline-value
       (and (pair? metric-values) (median metric-values))
       (and (pair? metric-values) (apply min metric-values))
       (and (pair? metric-values) (apply max metric-values))
       (and baseline-value (pair? metric-values)
            (apply max
                   (map (lambda (value) (abs (- value baseline-value)))
                        metric-values)))
       (length metric-values)
       (- (length successes) (length metric-values)))))
  (model-shake-summary
   (model-shake-audit-engine audit)
   (model-shake-audit-seed audit)
   (model-shake-audit-requested-success-count audit)
   (length successes)
   (length attempts)
   (length (model-shake-audit-attempts audit))
   (length failures)
   (failure-counts failures)
   (model-shake-audit-options audit)
   (maximum-realized-excursion successful-variants)
   (segmentation-factor-range successful-variants)
   summaries))

(define (summary-metrics-selected summary requested)
  (define metrics (model-shake-summary-metrics summary))
  (cond
    [(not requested) metrics]
    [else
     (unless (and (list? requested) (andmap symbol? requested))
       (raise-argument-error 'model-shake-report "(listof symbol?) or #f"
                             requested))
     (for/list ([name (in-list requested)])
       (or (findf (lambda (entry)
                    (eq? name (model-shake-metric-summary-name entry)))
                  metrics)
           (raise-arguments-error
            'model-shake-report "audit has no numeric metric with this name"
            "metric" name)))]))

(define (cell value)
  (cond
    [(not value) "—"]
    [(exact-integer? value) (number->string value)]
    [(real? value) (~r value #:precision '(= 5))]
    [else (format "~a" value)]))

(define (model-shake-report audit
                            #:metrics [requested-metrics #f]
                            #:port [port (current-output-port)])
  (define summary (summarize-model-shake audit))
  (fprintf port "Model Shaker audit: ~a (seed ~a)\n"
           (model-shake-summary-engine summary)
           (model-shake-summary-seed summary))
  (fprintf port
           "Variants: ~a/~a succeeded in ~a variant attempts; ~a total attempts; ~a failed.\n"
           (model-shake-summary-successful-variants summary)
           (model-shake-summary-requested-successes summary)
           (model-shake-summary-variant-attempts summary)
           (model-shake-summary-total-attempts summary)
           (model-shake-summary-failed-attempts summary))
  (define options (model-shake-summary-options summary))
  (fprintf port "Requested perturbations: degree=~a; maximum-excursion=~a; segment-count-range=~a.\n"
           (hash-ref options 'degree 0)
           (or (hash-ref options 'maximum-excursion #f) 'none)
           (hash-ref options 'segment-count-range 'none))
  (fprintf port "Realized maxima: physical-excursion=~a m; segmentation-factor=~a.\n"
           (cell (model-shake-summary-maximum-realized-excursion summary))
           (let ([range (model-shake-summary-segmentation-factor-range summary)])
             (if range
                 (format "~a–~a" (cell (first range)) (cell (second range)))
                 "—")))
  (when (positive? (model-shake-summary-failed-attempts summary))
    (fprintf port "Failures: ~a\n"
             (string-join
              (for/list ([entry
                          (in-list
                           (sort
                            (hash->list
                             (model-shake-summary-failure-counts summary))
                            symbol<? #:key car))])
                (format "~a=~a" (car entry) (cdr entry)))
              ", ")))
  (define metrics (summary-metrics-selected summary requested-metrics))
  (define headers
    '(metric units baseline median minimum maximum max-deviation valid))
  (define rows
    (for/list ([entry (in-list metrics)])
      (list (model-shake-metric-summary-name entry)
            (or (model-shake-metric-summary-units entry) "—")
            (model-shake-metric-summary-baseline entry)
            (model-shake-metric-summary-median entry)
            (model-shake-metric-summary-minimum entry)
            (model-shake-metric-summary-maximum entry)
            (model-shake-metric-summary-maximum-baseline-deviation entry)
            (format "~a/~a"
                    (model-shake-metric-summary-valid-count entry)
                    (model-shake-summary-successful-variants summary)))))
  (define widths
    (for/list ([column (in-range (length headers))])
      (max (string-length (symbol->string (list-ref headers column)))
           (for/fold ([width 0]) ([row (in-list rows)])
             (max width (string-length (cell (list-ref row column))))))))
  (define (print-row values)
    (for ([value (in-list values)] [width (in-list widths)])
      (fprintf port "~a " (~a (cell value) #:width width #:align 'right)))
    (newline port))
  (newline port)
  (print-row headers)
  (for ([width (in-list widths)])
    (fprintf port "~a " (make-string width #\-)))
  (newline port)
  (for ([row (in-list rows)]) (print-row row))
  summary)

(define show-model-shake-report model-shake-report)

(define (model-shake-metric-data audit metric-name)
  (unless (model-shake-audit? audit)
    (raise-argument-error 'model-shake-metric-data "model-shake-audit?" audit))
  (unless (symbol? metric-name)
    (raise-argument-error 'model-shake-metric-data "symbol?" metric-name))
  (define baseline (model-shake-audit-baseline-trial audit))
  (define baseline-value (numeric-metric-value baseline metric-name))
  (unless baseline-value
    (raise-arguments-error
     'model-shake-metric-data "baseline has no numeric metric with this name"
     "metric" metric-name))
  (cons
   (hasheq 'kind 'baseline 'index 0 'trial-id (trial-id baseline)
           'value baseline-value)
   (filter-map
    (lambda (trial)
      (define value (numeric-metric-value trial metric-name))
      (and value
           (hasheq 'kind 'variant
                   'index (candidate-ref (trial-candidate trial) 'variant-index)
                   'trial-id (trial-id trial)
                   'value value)))
    (model-shake-audit-variant-trials audit))))

(define (interactive-plot-procedure)
  (dynamic-require interactive-plot-path 'show-interactive-plot))

(define (show-model-shake audit
                          #:metric [requested-metric #f]
                          #:title [requested-title #f]
                          #:y-range [requested-y-range 'auto])
  (define summary (summarize-model-shake audit))
  (define available (map model-shake-metric-summary-name
                         (model-shake-summary-metrics summary)))
  (define metric-name
    (or requested-metric
        (and (member 'gain available) 'gain)
        (and (pair? available) (first available))
        (raise-user-error 'show-model-shake
                          "the audit has no numeric metrics to plot")))
  (define data (model-shake-metric-data audit metric-name))
  (define baseline (hash-ref (first data) 'value))
  (define variants (rest data))
  (unless (pair? variants)
    (raise-user-error 'show-model-shake
                      "the audit has no successful variants to plot"))
  (define points*
    (for/list ([entry (in-list variants)])
      (vector (hash-ref entry 'index) (hash-ref entry 'value))))
  (define y-range
    (resolve-y-range
     'show-model-shake requested-y-range metric-name
     (cons baseline (map (lambda (entry) (hash-ref entry 'value)) variants))))
  (define series (cursor-series "variants" points* "steelblue"))
  (define metric-summary
    (findf (lambda (entry)
             (eq? metric-name (model-shake-metric-summary-name entry)))
           (model-shake-summary-metrics summary)))
  (define units (model-shake-metric-summary-units metric-summary))
  ((interactive-plot-procedure)
   (list (points points* #:color "steelblue" #:size 8 #:label "variants")
         (hrule baseline #:color "firebrick" #:style 'long-dash #:width 2
                #:label "baseline")
         (hrule (model-shake-metric-summary-median metric-summary)
                #:color "darkgreen" #:style 'dot #:width 2 #:label "median"))
   (list series)
   (lambda (_series point)
     (format "variant ~a | ~a ~a~a"
             (vector-ref point 0) metric-name (vector-ref point 1)
             (if units (format " ~a" units) "")))
   #:title (or requested-title
               (format "Model Shaker: ~a" metric-name))
   #:x-label "variant index"
   #:y-label (if units (format "~a (~a)" metric-name units)
                 (format "~a" metric-name))
   #:y-min (and y-range (first y-range))
   #:y-max (and y-range (second y-range))
   #:legend? #t))

(module+ test
  (require rackunit)

  (check-equal? (automatic-y-range 'gain '(8.2 8.6)) '(0.0 30.0))
  (check-equal? (automatic-y-range 'realized-gain '(-1.0 31.0))
                '(-5.0 35.0))
  (check-equal? (automatic-y-range 'return-loss '(6.0 42.0))
                '(0.0 45.0))
  (check-equal? (automatic-y-range 'reactance '(-121.0 101.0))
                '(-140.0 120.0))
  (check-false (automatic-y-range 'custom-quality '(99.0 101.0)))
  (check-equal? (resolve-y-range 'test '(0 12) 'gain '(8.0)) '(0 12))
  (check-false (resolve-y-range 'test 'tight 'gain '(8.0))))
