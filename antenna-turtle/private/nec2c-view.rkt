#lang racket/base

(require racket/list
         racket/math
         racket/runtime-path
         plot/no-gui
         "amateur-bands.rkt"
         "plot-cursor.rkt"
         "radiation-case.rkt"
         "visualization-handle.rkt"
         "nec2c.rkt"
         "measurement-network.rkt"
         "measurement-radiation.rkt"
         "network.rkt"
         "touchstone.rkt"
         (submod "touchstone.rkt" conversion))

(provide
 vswr-sweep-renderers
 return-loss-sweep-renderers
 gain-sweep-renderers
 impedance-sweep-renderers
 smith-chart-renderers
 s-parameter-magnitude-renderers
 s-parameter-phase-renderers
 radiation-cut-renderers
 radiation-cut-comparison-renderers
 radiation-grid-renderers
 show-vswr-sweep
 show-return-loss-sweep
 show-gain-sweep
 show-gain-and-match-sweep
 show-impedance-sweep
 show-smith-chart
 show-s-parameter-magnitude
 show-s-parameter-comparison
 (struct-out sweep-case)
 show-s-parameter-phase
 show-radiation-cut
 show-radiation-cut-comparison
 show-radiation-pattern-3d
 show-radiation-pattern-opengl
 show-near-field
 show-polarization-surface-poc
 show-near-field-polarization-point-poc
 show-near-field-poynting-particles
 show-radiation-palette-lab
 show-radiation-comparison
 surface-current-profile-renderers
 show-surface-current-profile
 show-surface-current-comparison
 (struct-out surface-current-case)
 visualization-handle?
 visualization-update!
 visualization-restage!
 visualization-show!
 visualization-close!
 visualization-open?
 (struct-out radiation-case))

(define colors
  '("steelblue" "firebrick" "darkgreen" "darkorange" "purple" "teal"))

;; OpenEMS is built on the optional Manifold dependency, but the NEC2C
;; renderers in this module are useful on their own.  Loading OpenEMS here
;; used to make all of the viewer bindings disappear from the language when
;; Manifold was absent.  Resolve only the OpenEMS-specific operations lazily,
;; so wire/NEC2C models keep their plotting support in a minimal install.
(define optional-openems-bindings (make-hasheq))
(define-runtime-path openems-path "openems.rkt")
(define-runtime-path current-profile-path "current-profile.rkt")

(define (optional-openems-binding name)
  (hash-ref!
   optional-openems-bindings
   name
   (lambda ()
     (with-handlers ([exn:fail? (lambda (_) #f)])
       (dynamic-require openems-path name)))))

(define (openems-predicate? name value)
  (define predicate (optional-openems-binding name))
  (and predicate (predicate value)))

(define (require-openems-binding who name)
  (or (optional-openems-binding name)
      (raise-user-error
       who
       "OpenEMS visualization requires the optional Manifold dependency")))

(define (openems-accessor who name value)
  ((require-openems-binding who name) value))

(define optional-surface-current-bindings (make-hasheq))
(define (surface-current-binding name)
  (hash-ref!
   optional-surface-current-bindings name
   (lambda ()
     (with-handlers ([exn:fail? (lambda (_) #f)])
       (dynamic-require current-profile-path name)))))
(define (require-surface-current-binding who name)
  (or (surface-current-binding name)
      (raise-user-error
       who "current-profile support is unavailable")))
(define (surface-current-accessor who name value)
  ((require-surface-current-binding who name) value))

(struct surface-current-case (label profile) #:transparent)

(define-runtime-path proportional-plot3d-path "proportional-plot3d.rkt")
(define-runtime-path opengl-view-path "nec2c-opengl-view.rkt")
(define-runtime-path polarization-poc-path "polarization-poc.rkt")
(define-runtime-path near-field-polarization-poc-path
  "near-field-polarization-poc.rkt")
(define-runtime-path interactive-plot-path "interactive-plot.rkt")

(define (color-at index)
  (list-ref colors (modulo index (length colors))))

(define (series-legend-items series-list [styles #f])
  (for/list ([series (in-list series-list)] [index (in-naturals)])
    (plot-legend-item
     (cursor-series-label series)
     (cursor-series-color series)
     (if styles (list-ref styles (modulo index (length styles))) 'solid)
     'line)))


(struct sweep-case (label result) #:transparent)

(define (check-sweep-cases who cases)
  (unless (and (list? cases) (pair? cases) (andmap sweep-case? cases))
    (raise-argument-error who "nonempty list of sweep-case values" cases))
  (define labels (map sweep-case-label cases))
  (unless (andmap (lambda (label) (or (string? label) (symbol? label))) labels)
    (raise-arguments-error who "case labels must be strings or symbols" "labels" labels))
  (when (check-duplicates (map (lambda (label) (format "~a" label)) labels))
    (raise-arguments-error who "case labels must be unique" "labels" labels)))

(define (check-common-reference who references)
  (unless (andmap (lambda (value) (= value (car references))) references)
    (raise-arguments-error who "sweeps must have the same reference impedance"
                           "reference impedances" references)))

(define (coefficient-db value)
  (define amplitude (magnitude value))
  (if (zero? amplitude) -inf.0 (* 20 (/ (log amplitude) (log 10)))))

(define (touchstone-network-sweep result)
  (define reference (s2p-sweep-reference-impedance result))
  (network-sweep
   'Touchstone #f reference
   (for/list ([sample (in-list (s2p-sweep-samples result))])
     (define gamma (s2p-sample-s11 sample))
     (define impedance
       (if (= gamma 1) +inf.0 (* reference (/ (+ 1 gamma) (- 1 gamma)))))
     (network-sample "S11" (s2p-sample-frequency-mhz sample) gamma impedance
                     (coefficient-db gamma)
                     (reflection-magnitude->vswr (magnitude gamma))))))

(define (comparison-network-sweep who cases combine)
  (check-sweep-cases who cases)
  (define sweeps
    (for/list ([item (in-list cases)])
      (define result (sweep-case-result item))
      (when (list? result)
        (raise-argument-error who "single network sweep per case" result))
      (normalize-network-sweep who result combine)))
  (define references (map network-sweep-reference-impedance sweeps))
  (check-common-reference who references)
  (network-sweep
   'Comparison #f (car references)
   (append*
    (for/list ([item (in-list cases)] [sweep (in-list sweeps)])
      (for/list ([sample (in-list (network-sweep-samples sweep))])
        (struct-copy network-sample sample
                     [port-name (format "~a / ~a" (sweep-case-label item)
                                        (network-sample-port-name sample))]))))))

(define (styled-sweep-renderers series styles)
  (for/list ([trace (in-list series)] [style (in-list styles)])
    (lines (cursor-series-points trace)
           #:color (cursor-series-color trace) #:style style #:width 2
           #:label (cursor-series-label trace))))

(define (normalize-network-sweep who result [combine #f])
  (if (list? result)
      (comparison-network-sweep who result combine)
      (normalize-single-network-sweep who result combine)))

(define (normalize-single-network-sweep who result combine)
  (define normalized
    (cond
      [(network-sweep? result) result]
      [(s2p-sweep? result) (touchstone-network-sweep result)]
      [(nec2c-sweep-result? result) (nec2c-sweep->network-sweep result)]
      [(nec2c-gain-sweep-result? result)
       (nec2c-gain-sweep->network-sweep result)]
      [(or (openems-predicate? 'openems-sweep-result? result)
           (openems-predicate? 'openems-multiport-result? result))
       ((require-openems-binding who 'openems-sweep->network-sweep) result)]
      [else
       (raise-argument-error
        who
        (string-append
         "(or/c nec2c-sweep-result? nec2c-gain-sweep-result? "
         "openems-sweep-result? openems-multiport-result? network-sweep? s2p-sweep?)")
        result)]))
  (if combine
      (let* ([reference (network-sweep-reference-impedance normalized)]
             [frequencies
              (sort
               (remove-duplicates
                (map network-sample-frequency-mhz
                     (network-sweep-samples normalized))
                =)
               <)])
        (network-sweep
         (network-sweep-backend normalized)
         (network-sweep-run normalized)
         reference
         (for/list ([frequency (in-list frequencies)])
           (define impedance
             (impedance-at result frequency
                           #:combine combine #:interpolate? #f))
           (define reflection
             (impedance->reflection-coefficient impedance reference))
           (define reflection-magnitude (magnitude reflection))
           (network-sample
            "parallel" frequency reflection impedance
            (if (zero? reflection-magnitude)
                -inf.0
                (* 20.0 (/ (log reflection-magnitude) (log 10.0))))
            (reflection-coefficient->vswr reflection)))))
      normalized))

(define (backend-title result)
  (case (network-sweep-backend result)
    [(openems) "OpenEMS"]
    [(nec2c) "NEC2C"]
    [else (format "~a" (network-sweep-backend result))]))

(define (sweep-feed-names result)
  (remove-duplicates
   (map network-sample-port-name (network-sweep-samples result))))

(define (samples-for-feed result name)
  (for/list ([sample (in-list (network-sweep-samples result))]
             #:when (string=? name (network-sample-port-name sample)))
    sample))

(define (vswr-points result name max-vswr)
  (for/list ([sample (in-list (samples-for-feed result name))])
    (define vswr (network-sample-vswr sample))
    (vector (network-sample-frequency-mhz sample)
            (cond [max-vswr (min max-vswr vswr)]
                  ;; Plot treats a NaN point as a break in the line. An
                  ;; infinite VSWR therefore remains present in the data
                  ;; result without forcing an impossible finite axis.
                  [(rational? vswr) vswr]
                  [else +nan.0]))))

(define (vswr-cursor-series result max-vswr)
  (for/list ([name (in-list (sweep-feed-names result))]
             [index (in-naturals)])
    (cursor-series name
                   (vswr-points result name max-vswr)
                   (color-at index))))

(define (vswr-sweep-renderers result #:max-vswr [max-vswr #f]
                              #:combine [combine #f])
  (define normalized
    (normalize-network-sweep 'vswr-sweep-renderers result combine))
  (unless (or (not max-vswr)
              (and (rational? max-vswr) (> max-vswr 1)))
    (raise-argument-error
     'vswr-sweep-renderers "(or/c #f (and/c rational? (>/c 1)))" max-vswr))
  (append
   (for/list ([series (in-list (vswr-cursor-series normalized max-vswr))])
     (lines (cursor-series-points series)
      #:color (cursor-series-color series)
      #:width 2
      #:label (cursor-series-label series)))
   (list (hrule 2 #:style 'short-dash #:color "gray" #:label "2:1")
         (hrule 3 #:style 'dot #:color "darkgray" #:label "3:1")
         (hrule 10 #:style 'long-dash #:color "gray" #:label "10:1"))))

(define (return-loss-points result name floor-db)
  (for/list ([sample (in-list (samples-for-feed result name))])
    (vector
     (network-sample-frequency-mhz sample)
     (cond [floor-db (max floor-db (network-sample-s11-db sample))]
           [(rational? (network-sample-s11-db sample))
            (network-sample-s11-db sample)]
           [else +nan.0]))))

(define (return-loss-cursor-series result floor-db)
  (for/list ([name (in-list (sweep-feed-names result))]
             [index (in-naturals)])
    (cursor-series name
                   (return-loss-points result name floor-db)
                   (color-at index))))

(define (return-loss-sweep-renderers
         result
         #:floor-db [floor-db #f]
         #:combine [combine #f])
  (define normalized
    (normalize-network-sweep 'return-loss-sweep-renderers result combine))
  (unless (or (not floor-db)
              (and (rational? floor-db) (negative? floor-db)))
    (raise-argument-error
     'return-loss-sweep-renderers
     "(or/c #f negative-rational?)"
     floor-db))
  (append
   (for/list ([series (in-list
                       (return-loss-cursor-series normalized floor-db))])
     (lines (cursor-series-points series)
      #:color (cursor-series-color series)
      #:width 2
      #:label (cursor-series-label series)))
   (list (hrule -10
                #:style 'short-dash
                #:color "gray"
                #:label "-10 dB"))))

(define gain-sweep-series-specs
  (list
   (list "maximum gain"
         nec2c-gain-sweep-sample-maximum-gain-db
         "steelblue" 'solid)
   (list "realized maximum gain"
         nec2c-gain-sweep-sample-realized-maximum-gain-db
         "darkgreen" 'short-dash)
   (list "realized horizon gain"
         nec2c-gain-sweep-sample-realized-horizon-gain-db
         "darkorange" 'long-dash)
   (list "worst active S"
         (lambda (sample)
           (- (nec2c-gain-sweep-sample-return-loss-db sample)))
         "firebrick" 'dot)))

(define (gain-sweep-point sample selected-value)
  (define feedpoint (nec2c-gain-sweep-sample-feedpoint sample))
  (define direction (nec2c-gain-sweep-sample-maximum-gain-direction sample))
  (vector
   (nec2c-gain-sweep-sample-frequency-mhz sample)
   (if (rational? selected-value) selected-value +nan.0)
   (nec2c-gain-sweep-sample-maximum-gain-db sample)
   (nec2c-gain-sweep-sample-realized-maximum-gain-db sample)
   (nec2c-gain-sweep-sample-horizon-gain-db sample)
   (nec2c-gain-sweep-sample-realized-horizon-gain-db sample)
   (- (nec2c-gain-sweep-sample-return-loss-db sample))
   (first direction)
   (second direction)
   (real-part (nec2c-feedpoint-sample-impedance feedpoint))
   (imag-part (nec2c-feedpoint-sample-impedance feedpoint))
   (nec2c-gain-sweep-sample-vswr sample)))

(define (gain-sweep-cursor-series result)
  (unless (nec2c-gain-sweep-result? result)
    (raise-argument-error
     'gain-sweep-renderers "nec2c-gain-sweep-result?" result))
  (for/list ([spec (in-list gain-sweep-series-specs)])
    (define accessor (second spec))
    (cursor-series
     (first spec)
     (for/list ([sample (in-list (nec2c-gain-sweep-result-samples result))])
       (gain-sweep-point sample (accessor sample)))
     (third spec))))

(define (gain-sweep-renderers result)
  (define series-list (gain-sweep-cursor-series result))
  (for/list ([series (in-list series-list)]
             [spec (in-list gain-sweep-series-specs)])
    (lines (cursor-series-points series)
           #:color (cursor-series-color series)
           #:style (fourth spec)
           #:width 2
           #:label (cursor-series-label series))))

(define (impedance-cursor-series result)
  (append*
   (for/list ([name (in-list (sweep-feed-names result))]
              [index (in-naturals)])
     (define samples (samples-for-feed result name))
     (define color (color-at index))
     (define (points part)
       (for/list ([sample (in-list samples)])
         (vector (network-sample-frequency-mhz sample)
                 (part (network-sample-impedance sample)))))
     (list (cursor-series (format "~a R" name) (points real-part) color)
           (cursor-series (format "~a X" name) (points imag-part) color)))))

(define (impedance-sweep-renderers result)
  (define normalized (normalize-network-sweep 'impedance-sweep-renderers result))
  (append*
   (for/list ([series (in-list (impedance-cursor-series normalized))]
              [index (in-naturals)])
     (list
      (lines (cursor-series-points series)
             #:color (cursor-series-color series)
             #:style (if (odd? index) 'short-dash 'solid)
             #:width 2
             #:label (cursor-series-label series))))))

;; Smith charts use normalized impedance z = Z/Z0 and plot the reflection
;; coefficient Gamma = (z - 1)/(z + 1). Passive impedances lie on or inside
;; the unit circle; active or otherwise impossible values are deliberately
;; broken out of the trace rather than changing the familiar chart geometry.
(define smith-major-resistances '(0 0.2 0.5 1 2 5))
(define smith-minor-resistances '(0.1 0.3 0.4 0.6 0.8 1.5 3 4 10))
(define smith-major-reactances '(0.2 0.5 1 2 5))
(define smith-minor-reactances '(0.1 0.3 0.4 0.6 0.8 1.5 3 4 10))

(define (validate-smith-options who markers? theme)
  (unless (boolean? markers?)
    (raise-argument-error who "boolean?" markers?))
  (unless (memq theme '(light dark))
    (raise-argument-error who "(or/c 'light 'dark)" theme)))

(define (smith-theme theme)
  (if (eq? theme 'dark)
      (hash 'background "black"
            'foreground "white"
            'boundary '(150 150 150)
            'major '(92 92 92)
            'minor '(48 48 48)
            'vswr-15 '(190 190 190)
            'vswr-20 '(130 130 130))
      (hash 'background "white"
            'foreground "black"
            'boundary '(70 70 70)
            'major '(150 150 150)
            'minor '(215 215 215)
            'vswr-15 '(85 85 85)
            'vswr-20 '(130 130 130))))

(define (normalized-impedance->gamma resistance reactance)
  (/ (- (make-rectangular resistance reactance) 1)
     (+ (make-rectangular resistance reactance) 1)))

(define (complex->point value)
  (vector (real-part value) (imag-part value)))

(define (smith-circle-points center radius [samples 240])
  (for/list ([index (in-range (add1 samples))])
    (define angle (* 2 pi (/ index samples)))
    (vector (+ center (* radius (cos angle)))
            (* radius (sin angle)))))

(define (smith-resistance-points resistance)
  (define denominator (+ resistance 1))
  (smith-circle-points (/ resistance denominator) (/ 1 denominator)))

(define (smith-reactance-points reactance [samples 180])
  (for/list ([index (in-range (add1 samples))])
    (if (= index samples)
        (vector 1 0)
        (let* ([parameter (/ index samples)]
               [resistance (/ parameter (- 1 parameter))])
          (complex->point
           (normalized-impedance->gamma resistance reactance))))))

(define (smith-grid-renderers theme)
  (define colors (smith-theme theme))
  (define minor-color (hash-ref colors 'minor))
  (define major-color (hash-ref colors 'major))
  (define foreground (hash-ref colors 'foreground))
  (define (resistance-lines values color width)
    (for/list ([resistance (in-list values)])
      (lines (smith-resistance-points resistance)
             #:color color #:width width)))
  (define (reactance-lines values color width)
    (append*
     (for/list ([reactance (in-list values)])
       (list (lines (smith-reactance-points reactance)
                    #:color color #:width width)
             (lines (smith-reactance-points (- reactance))
                    #:color color #:width width)))))
  (define resistance-labels
    (for/list ([resistance (in-list smith-major-resistances)])
      (define gamma (normalized-impedance->gamma resistance 0))
      (point-label (complex->point gamma)
                   (format "~a" resistance)
                   #:color foreground
                   #:size 9
                   #:anchor 'bottom
                   #:point-size 0)))
  (define reactance-labels
    (append*
     (for/list ([reactance (in-list smith-major-reactances)])
       (define positive
         (normalized-impedance->gamma 0 reactance))
       (define negative
         (normalized-impedance->gamma 0 (- reactance)))
       (list
        (point-label (complex->point positive)
                     (format "+j~a" reactance)
                     #:color foreground #:size 8 #:anchor 'auto #:point-size 0)
        (point-label (complex->point negative)
                     (format "-j~a" reactance)
                     #:color foreground #:size 8 #:anchor 'auto #:point-size 0)))))
  (append
   (resistance-lines smith-minor-resistances minor-color 0.35)
   (reactance-lines smith-minor-reactances minor-color 0.35)
   (resistance-lines smith-major-resistances major-color 0.7)
   (reactance-lines smith-major-reactances major-color 0.7)
   (list
    (lines (list (vector -1 0) (vector 1 0))
           #:color major-color #:width 0.7)
    (lines (smith-circle-points 0 1)
           #:color (hash-ref colors 'boundary) #:width 1.2)
    (lines (smith-circle-points 0 (/ (- 1.5 1) (+ 1.5 1)))
           #:color (hash-ref colors 'vswr-15)
           #:width 0.8 #:style 'short-dash #:label "1.5:1 VSWR")
    (lines (smith-circle-points 0 (/ (- 2 1) (+ 2 1)))
           #:color (hash-ref colors 'vswr-20)
           #:width 0.8 #:style 'long-dash #:label "2.0:1 VSWR"))
   resistance-labels
   reactance-labels))

(define (passive-gamma? gamma)
  (and (number? gamma)
       (rational? (real-part gamma))
       (rational? (imag-part gamma))
       (<= (magnitude gamma) (+ 1 1e-9))))

(define (smith-sample-point sample)
  (define gamma (network-sample-reflection-coefficient sample))
  (if (passive-gamma? gamma)
      (let ([impedance (network-sample-impedance sample)])
        (vector (real-part gamma)
                (imag-part gamma)
                (network-sample-frequency-mhz sample)
                (real-part impedance)
                (imag-part impedance)
                (network-sample-s11-db sample)
                (network-sample-vswr sample)))
      ;; NaN causes Plot to break the line and is ignored by the data cursor.
      (vector +nan.0 +nan.0 0 0 0 0 0)))

(define (smith-cursor-series result)
  (for/list ([name (in-list (sweep-feed-names result))]
             [index (in-naturals)])
    (cursor-series
     name
     (for/list ([sample (in-list (samples-for-feed result name))])
       (smith-sample-point sample))
     (color-at index))))

(define (finite-smith-point? point)
  (and (rational? (vector-ref point 0))
       (rational? (vector-ref point 1))))

(define (smith-marker-renderers series theme)
  (define points* (filter finite-smith-point? (cursor-series-points series)))
  (if (null? points*)
      '()
      (let* ([color (cursor-series-color series)]
             [background (hash-ref (smith-theme theme) 'background)]
             [start (first points*)]
             [end (last points*)]
             [best (argmin (lambda (point) (vector-ref point 6)) points*)])
        (list
         (points (list start) #:sym 'fulltriangleright
                 #:color color #:size 10 #:line-width 1.2)
         (points (list end) #:sym 'fullcircle
                 #:color color #:size 8 #:line-width 1.2)
         (points (list best) #:sym 'circle5
                 #:color color #:fill-color background
                 #:size 10 #:line-width 1.8)))))

(define (smith-chart-renderers result
                               #:markers? [markers? #t]
                               #:theme [theme 'light]
                               #:combine [combine #f])
  (define normalized
    (normalize-network-sweep 'smith-chart-renderers result combine))
  (validate-smith-options 'smith-chart-renderers markers? theme)
  (define series-list (smith-cursor-series normalized))
  (append
   (smith-grid-renderers theme)
   (for/list ([series (in-list series-list)])
     (lines (cursor-series-points series)
            #:color (cursor-series-color series)
            #:width 2
            #:label (cursor-series-label series)))
   (if markers?
       (append*
        (for/list ([series (in-list series-list)])
          (smith-marker-renderers series theme)))
       '())))

(define (sample-gain sample component)
  (case component
    [(total) (nec2c-pattern-sample-total-gain-db sample)]
    [(vertical) (nec2c-pattern-sample-vertical-gain-db sample)]
    [(horizontal) (nec2c-pattern-sample-horizontal-gain-db sample)]
    [else
     (raise-argument-error
      'radiation-pattern "(or/c 'total 'vertical 'horizontal)" component)]))

(define (pattern-angle pattern sample)
  (case (nec2c-pattern-kind pattern)
    [(azimuth) (nec2c-pattern-sample-azimuth-deg sample)]
    [(elevation)
     (define fixed (nec2c-pattern-fixed-angle pattern))
     (define sample-azimuth (nec2c-pattern-sample-azimuth-deg sample))
     (if (< (abs (- sample-azimuth fixed)) 1e-6)
         (nec2c-pattern-sample-elevation-deg sample)
         (- 180 (nec2c-pattern-sample-elevation-deg sample)))]
    [else (error 'radiation-cut-renderers "unknown pattern kind")]))

(define (gain-transform gains floor-db normalize?)
  (define available (filter real? gains))
  (when (null? available)
    (error 'radiation-pattern "selected gain component has no samples"))
  (define peak (apply max available))
  (lambda (gain)
    (and (real? gain)
         (- (max floor-db (if normalize? (- gain peak) gain)) floor-db))))

(define (pattern-radiation-cut-cursor-points pattern component floor-db normalize?)
  (define samples (nec2c-pattern-samples pattern))
  (define transform
    (gain-transform (map (lambda (sample) (sample-gain sample component)) samples)
                    floor-db normalize?))
  (filter
   values
   (for/list ([sample (in-list samples)])
     (define gain (sample-gain sample component))
     (define radius (transform gain))
     (and radius
          (let* ([angle-degrees (pattern-angle pattern sample)]
                 [angle (degrees->radians angle-degrees)])
            ;; The extra elements are retained for precise data-tip labels;
            ;; Plot renderers consume only the first two coordinates below.
            (vector (* radius (cos angle)) (* radius (sin angle))
                    angle-degrees gain))))))

(define (radiation-cut-renderers pattern
                                 #:cut [cut 'azimuth]
                                 #:azimuth [azimuth 0]
                                 #:elevation [elevation 0]
                                 #:component [component 'total]
                                 #:floor-db [floor-db -40]
                                 #:normalize? [normalize? #t])
  (unless (and (real? floor-db) (< floor-db 0))
    (raise-argument-error 'radiation-cut-renderers "negative-real?" floor-db))
  (define points
    (radiation-cut-cursor-points
     'radiation-cut-renderers pattern cut azimuth elevation
     component floor-db normalize?))
  (list (polar-axes)
        (lines (for/list ([point (in-list points)])
                 (vector (vector-ref point 0) (vector-ref point 1)))
               #:color "steelblue" #:width 2
               #:label (symbol->string component))))

(define (validate-radiation-cut-cases who cases)
  (unless (and (list? cases) (pair? cases))
    (raise-argument-error who "nonempty-list?" cases))
  (for ([case (in-list cases)])
    (unless (radiation-case? case)
      (raise-argument-error who "(listof radiation-case?)" cases))
    (unless (nec2c-pattern-grid? (radiation-case-grid case))
      (raise-arguments-error
       who
       "each radiation case must contain a radiation-pattern grid"
       "case" (radiation-case-title case)
       "value" (radiation-case-grid case)))))

(define (validate-radiation-cut-options who cut scale component floor-db
                                        azimuth elevation)
  (unless (memq cut '(azimuth elevation))
    (raise-argument-error who "(or/c 'azimuth 'elevation)" cut))
  (unless (memq scale '(relative absolute))
    (raise-argument-error who "(or/c 'relative 'absolute)" scale))
  ;; Validate the component even before looking at the first sample, so an
  ;; empty or solver-deficient grid does not obscure a spelling error.
  (unless (memq component '(total vertical horizontal))
    (raise-argument-error
     who "(or/c 'total 'vertical 'horizontal)" component))
  (unless (and (real? floor-db) (< floor-db 0))
    (raise-argument-error who "negative-real?" floor-db))
  (unless (real? azimuth)
    (raise-argument-error who "real?" azimuth))
  (unless (and (real? elevation) (<= -90 elevation 90))
    (raise-argument-error who "real in [-90,90]" elevation)))

(define (grid-component-peak who grid component)
  (define gains
    (filter real?
            (for/list ([sample (in-list (nec2c-pattern-grid-samples grid))])
              (sample-gain sample component))))
  (when (null? gains)
    (raise-arguments-error
     who "a radiation-pattern grid has no gain samples"
     "component" component))
  (apply max gains))

(define (grid-cut-directions grid cut azimuth elevation
                             [who 'radiation-cut-comparison-renderers])
  (case cut
    [(azimuth)
     (define phis (nec2c-pattern-grid-phi-values grid))
     (when (null? phis)
       (raise-arguments-error
        who
        "a radiation-pattern grid has no azimuth samples"))
     ;; Repeat the first direction at +360 degrees so the plotted horizontal
     ;; cut is visibly closed without requiring a duplicate solver sample.
     (append
      (for/list ([phi (in-list phis)])
        (vector phi phi elevation))
      (list (vector (+ 360 (first phis)) (first phis) elevation)))]
    [(elevation)
     (define thetas (nec2c-pattern-grid-theta-values grid))
     (when (null? thetas)
       (raise-arguments-error
        who
        "a radiation-pattern grid has no elevation samples"))
     ;; One meridian supplies the first half of the vertical great circle;
     ;; its reciprocal bearing supplies the second.  A grounded grid ends at
     ;; the horizon and therefore naturally yields a 0--180 degree plot.
     (append
      (for/list ([theta (in-list (reverse thetas))])
        (define sample-elevation (- 90 theta))
        (vector sample-elevation azimuth sample-elevation))
     (for/list ([theta (in-list (rest thetas))])
        (vector (+ 90 theta) (+ azimuth 180) (- 90 theta))))]))

(define (grid-radiation-cut-cursor-points who grid cut azimuth elevation
                                          component floor-db normalize?)
  (validate-radiation-cut-options
   who cut 'relative component floor-db azimuth elevation)
  (define reference-peak
    (if normalize? (grid-component-peak who grid component) 0))
  (for/list ([direction
              (in-list
               (grid-cut-directions grid cut azimuth elevation who))])
    (define plot-angle (vector-ref direction 0))
    (define sampled-gain
      (gain-at grid
               #:azimuth (vector-ref direction 1)
               #:elevation (vector-ref direction 2)
               #:component component))
    ;; NEC represents an exact field null with unavailable logarithmic gain.
    ;; Display such a direction at the floor, as the comparison viewer does.
    (define gain (if (real? sampled-gain) sampled-gain -inf.0))
    (define displayed-gain
      (if (real? sampled-gain) (- sampled-gain reference-peak) -inf.0))
    (define radius (- (max floor-db displayed-gain) floor-db))
    (define angle (degrees->radians plot-angle))
    (vector (* radius (cos angle)) (* radius (sin angle))
            plot-angle gain)))

(define (radiation-cut-cursor-points who pattern cut azimuth elevation
                                     component floor-db normalize?)
  (cond
    [(nec2c-pattern? pattern)
     (pattern-radiation-cut-cursor-points
      pattern component floor-db normalize?)]
    [(nec2c-pattern-grid? pattern)
     (grid-radiation-cut-cursor-points
      who pattern cut azimuth elevation component floor-db normalize?)]
    [else
     (raise-argument-error
      who "(or/c nec2c-pattern? nec2c-pattern-grid?)" pattern)]))

(define (radiation-cut-case-points case cut azimuth elevation component
                                   shared-peak floor-db)
  (define grid (radiation-case-grid case))
  (for/list ([direction (in-list
                         (grid-cut-directions grid cut azimuth elevation))])
    (define plot-angle (vector-ref direction 0))
    (define sampled-gain
      (gain-at grid
               #:azimuth (vector-ref direction 1)
               #:elevation (vector-ref direction 2)
               #:component component))
    ;; NEC represents an exact field null with unavailable logarithmic gain.
    ;; Put that direction at the display floor instead of rejecting an
    ;; otherwise useful cut through the null.
    (define gain (if (real? sampled-gain) sampled-gain -inf.0))
    (define relative-gain
      (if (real? sampled-gain) (- sampled-gain shared-peak) -inf.0))
    (define radius (- (max floor-db relative-gain) floor-db))
    (define angle (degrees->radians plot-angle))
    ;; The final three values support precise hover text while the first two
    ;; remain ordinary Cartesian coordinates for Plot.
    (vector (* radius (cos angle)) (* radius (sin angle))
            plot-angle gain relative-gain)))

(define (radiation-cut-comparison-data who cases cut azimuth elevation
                                       component floor-db)
  (validate-radiation-cut-cases who cases)
  (define shared-peak
    (apply max
           (for/list ([case (in-list cases)])
             (grid-component-peak who (radiation-case-grid case) component))))
  (define series
    (for/list ([case (in-list cases)] [index (in-naturals)])
      (cursor-series
       (radiation-case-title case)
       (radiation-cut-case-points
        case cut azimuth elevation component shared-peak floor-db)
       (color-at index))))
  (values series shared-peak))

(define (radiation-cut-comparison-renderers
         cases
         #:cut [cut 'elevation]
         #:azimuth [azimuth 0]
         #:elevation [elevation 0]
         #:component [component 'total]
         #:floor-db [floor-db -40]
         #:scale [scale 'relative])
  (validate-radiation-cut-options
   'radiation-cut-comparison-renderers
   cut scale component floor-db azimuth elevation)
  (define-values (series _shared-peak)
    (radiation-cut-comparison-data
     'radiation-cut-comparison-renderers
     cases cut azimuth elevation component floor-db))
  (cons
   (polar-axes)
   (for/list ([item (in-list series)])
     (lines (for/list ([point (in-list (cursor-series-points item))])
              (vector (vector-ref point 0) (vector-ref point 1)))
            #:color (cursor-series-color item)
            #:width 2
            #:label (cursor-series-label item)))))

(define (angle-key theta phi)
  (cons (inexact->exact (round (* theta 1000000)))
        (inexact->exact (round (* phi 1000000)))))

(define (spherical-point theta-deg phi-deg radius)
  (define theta (degrees->radians theta-deg))
  (define phi (degrees->radians phi-deg))
  (define horizontal (* radius (sin theta)))
  (vector (* horizontal (cos phi))
          (* horizontal (sin phi))
          (* radius (cos theta))))

(define (radiation-backend-title grid)
  (define run (nec2c-pattern-grid-run grid))
  (if (and (hash? run) (eq? (hash-ref run 'backend #f) 'openems))
      "OpenEMS"
      "NEC2C"))

(define (sample-direction sample)
  (or (nec2c-pattern-sample-direction sample)
      (let* ([theta (degrees->radians
                     (nec2c-pattern-sample-theta-deg sample))]
             [phi (degrees->radians
                   (nec2c-pattern-sample-phi-deg sample))])
        (vector (* (sin theta) (cos phi))
                (* (sin theta) (sin phi))
                (cos theta)))))

(define (sample-point sample radius)
  (define direction (sample-direction sample))
  (vector (* radius (vector-ref direction 0))
          (* radius (vector-ref direction 1))
          (* radius (vector-ref direction 2))))

;; NEC2C can profitably calculate a much finer angular grid than Plot3D can
;; profitably draw as thousands of independently colored polygons. Keep the
;; analysis samples intact, but select an existing subset for display. The
;; open variant preserves both poles; the cyclic variant leaves the seam to
;; the renderer, which connects its last value back to its first value.
(define (sample-open-angle-values values minimum-step)
  (cond
    [(<= (length values) 2) values]
    [else
     (define first-value (first values))
     (define last-value (last values))
     (define selected-reversed (list first-value))
     (define previous first-value)
     (for ([value (in-list (drop-right (rest values) 1))])
       (when (>= (- value previous) minimum-step)
         (set! selected-reversed (cons value selected-reversed))
         (set! previous value)))
     (reverse (cons last-value selected-reversed))]))

(define (sample-cyclic-angle-values values minimum-step)
  (cond
    [(<= (length values) 1) values]
    [else
     (define first-value (first values))
     (define selected-reversed (list first-value))
     (define previous first-value)
     (for ([value (in-list (rest values))])
       (when (>= (- value previous) minimum-step)
         (set! selected-reversed (cons value selected-reversed))
         (set! previous value)))
     (reverse selected-reversed)]))

(define (radiation-grid-renderers grid
                                  #:component [component 'total]
                                  #:floor-db [floor-db -40]
                                  #:normalize? [normalize? #t]
                                  #:mesh-step [mesh-step 5])
  (unless (nec2c-pattern-grid? grid)
    (raise-argument-error
     'radiation-grid-renderers "nec2c-pattern-grid?" grid))
  (define samples (nec2c-pattern-grid-samples grid))
  (define available-gains
    (filter real?
            (map (lambda (sample) (sample-gain sample component)) samples)))
  (when (null? available-gains)
    (error 'radiation-grid-renderers
           "selected gain component has no samples"))
  (define transform
    (gain-transform (map (lambda (sample) (sample-gain sample component)) samples)
                    floor-db normalize?))
  (define table (make-hash))
  (for ([sample (in-list samples)])
    (hash-set! table
               (angle-key (nec2c-pattern-sample-theta-deg sample)
                          (nec2c-pattern-sample-phi-deg sample))
               sample))
  (unless (and (real? mesh-step) (positive? mesh-step))
    (raise-argument-error 'radiation-grid-renderers "positive-real?" mesh-step))
  (define theta-values
    (sample-open-angle-values
     (nec2c-pattern-grid-theta-values grid) mesh-step))
  (define phi-values
    (sample-cyclic-angle-values
     (nec2c-pattern-grid-phi-values grid) mesh-step))
  (define (grid-sample theta phi)
    (define normalized-phi
      (- phi (* 360 (floor (/ phi 360)))))
    (hash-ref table (angle-key theta normalized-phi)))
  (define (sample-radius sample)
    (or (transform (sample-gain sample component)) 0))
  ;; Precompute the Plot3D polygons once. The former colorized renderer did
  ;; hash lookups, trigonometry, color interpolation, and polygon allocation
  ;; during every repaint; that made mouse rotation take seconds per frame.
  ;; This deliberately simple renderer is the responsive Plot3D baseline.
  (define surface-polygons
    (for*/list ([theta-index (in-range (sub1 (length theta-values)))]
                [phi-index (in-range (length phi-values))])
      (define theta-a (list-ref theta-values theta-index))
      (define theta-b (list-ref theta-values (add1 theta-index)))
      (define phi-a (list-ref phi-values phi-index))
      (define phi-b
        (if (= phi-index (sub1 (length phi-values)))
            (+ 360 (first phi-values))
            (list-ref phi-values (add1 phi-index))))
      (define face-samples
        (list (grid-sample theta-a phi-a)
              (grid-sample theta-a phi-b)
              (grid-sample theta-b phi-b)
              (grid-sample theta-b phi-a)))
      (define radii (map sample-radius face-samples))
      (cond
          ;; At either pole, the first two or last two nominal vertices are
          ;; coincident. Sending those zero-area quads through Plot3D's BSP
          ;; sorter can cause pathological recursion on a fine grid. A single
          ;; shared pole and a triangle describe the same surface cleanly.
          [(zero? theta-a)
           (list (sample-point
                  (list-ref face-samples 0)
                  (/ (+ (list-ref radii 0) (list-ref radii 1)) 2))
                 (sample-point (list-ref face-samples 2) (list-ref radii 2))
                 (sample-point (list-ref face-samples 3) (list-ref radii 3)))]
          [(= theta-b 180)
           (list (sample-point (list-ref face-samples 0) (list-ref radii 0))
                 (sample-point (list-ref face-samples 1) (list-ref radii 1))
                 (sample-point
                  (list-ref face-samples 2)
                  (/ (+ (list-ref radii 2) (list-ref radii 3)) 2)))]
        [else
           (for/list ([sample (in-list face-samples)]
                      [radius (in-list radii)])
             (sample-point sample radius))])))
  (define cap-polygons
    (if (and (pair? theta-values)
             (< (abs (- (last theta-values) 90)) 1e-6))
        (let ([theta (last theta-values)])
          (for/list ([phi-index (in-range (length phi-values))])
            (define phi-a (list-ref phi-values phi-index))
            (define phi-b
              (if (= phi-index (sub1 (length phi-values)))
                  (+ 360 (first phi-values))
                  (list-ref phi-values (add1 phi-index))))
            (list (vector 0 0 0)
                  (spherical-point
                   theta phi-b (sample-radius (grid-sample theta phi-b)))
                  (spherical-point
                   theta phi-a (sample-radius (grid-sample theta phi-a))))))
        '()))
  (define polygons (append surface-polygons cap-polygons))
  (list
   (polygons3d polygons
               #:color "steelblue"
               #:line-color "midnightblue"
               #:line-width 0.35
               #:alpha 0.92
               #:label (symbol->string component))))

(define (interactive-plot-procedure)
  (with-handlers ([exn:fail?
                   (lambda (failure)
                     (raise-user-error
                      'show-plot "could not start the Plot viewer: ~a"
                      (exn-message failure)))])
    (dynamic-require interactive-plot-path 'show-interactive-plot)))

(define (show-plot renderers series label-proc
                   #:title title #:x-label x-label #:y-label y-label
                   #:x-min [x-min #f] #:x-max [x-max #f]
                   #:y-min [y-min #f] #:y-max [y-max #f]
                   #:aspect-ratio [aspect-ratio #f]
                   #:legend-anchor [legend-anchor 'bottom-right]
                   #:legend-items [legend-items (series-legend-items series)]
                   #:legend? [legend? #f]
                   #:axes? [axes? #t]
                   #:cursor-rule? [cursor-rule? #t]
                   #:r-ticks [r-ticks #f]
                   #:theme [theme 'light])
  ((interactive-plot-procedure)
   renderers series label-proc
   #:title title #:x-label x-label #:y-label y-label
   #:x-min x-min #:x-max x-max #:y-min y-min #:y-max y-max
   #:aspect-ratio aspect-ratio
   #:legend-anchor legend-anchor
   #:legend-items legend-items
   #:legend? legend?
   #:axes? axes?
   #:cursor-rule? cursor-rule?
   #:r-ticks r-ticks
   #:theme theme))

(define (frequency-plot-renderers renderers series)
  ;; Band rectangles deliberately precede the data renderers so their alpha
  ;; is composited into the background rather than washing out the traces.
  (append (amateur-band-renderers series) renderers))

(define (cursor-number value)
  (cond
    [(rational? value) (real->decimal-string (exact->inexact value) 4)]
    [(equal? value +inf.0) "+inf"]
    [(equal? value -inf.0) "-inf"]
    [else (format "~a" value)]))

(define (smith-impedance resistance reactance)
  (format "~a~aj~a"
          (cursor-number resistance)
          (if (negative? reactance) "-" "+")
          (cursor-number (abs reactance))))

(define (sweep-label-proc value-name value-unit)
  (lambda (series point)
    (list
     (format "~a  |  ~a MHz"
             (cursor-series-label series)
             (cursor-number (vector-ref point 0)))
     (format "~a: ~a~a"
             value-name
             (cursor-number (vector-ref point 1))
             value-unit))))

(define (unwrapped-degrees coefficients)
  ;; A zero coefficient has no phase. Break the plotted line at that sample.
  (define-values (angles _previous _offset)
    (for/fold ([angles '()] [previous #f] [offset 0])
              ([value (in-list coefficients)])
      (cond
        [(zero? value) (values (cons +nan.0 angles) #f 0)]
        [else
         (define raw (angle value))
         (define adjusted (+ raw offset))
         (define next-offset
           (cond [(and previous (> (- adjusted previous) pi)) (- offset (* 2 pi))]
                 [(and previous (< (- adjusted previous) (- pi))) (+ offset (* 2 pi))]
                 [else offset]))
         (define next (+ raw next-offset))
         (values (cons (* 180 (/ next pi)) angles) next next-offset)])))
  (reverse angles))

(define (s-parameter-series result part)
  (unless (openems-predicate? 'openems-multiport-result? result)
    (raise-argument-error
     's-parameter-series "openems-multiport-result?" result))
  (define ports
    (map (lambda (port)
           (openems-accessor 's-parameter-series 'openems-result-port-name port))
         (openems-accessor
          's-parameter-series 'openems-multiport-result-ports result)))
  (define samples
    (openems-accessor
     's-parameter-series 'openems-multiport-result-s-parameters result))
  (define by-pair (make-hash))
  (for ([sample (in-list samples)])
    (define pair
      (list (openems-accessor
             's-parameter-series 'openems-s-parameter-sample-input-port sample)
            (openems-accessor
             's-parameter-series 'openems-s-parameter-sample-output-port sample)))
    (hash-update! by-pair pair (lambda (previous) (cons sample previous)) '()))
  (define pairs
    (for*/list ([input (in-list ports)] [output (in-list ports)])
      (list input output)))
  (for/list ([pair (in-list pairs)] [series-index (in-naturals)]
             #:when (hash-has-key? by-pair pair))
    (define input (first pair))
    (define output (second pair))
    (define matching (reverse (hash-ref by-pair pair)))
    (define output-index (add1 (index-of ports output)))
    (define input-index (add1 (index-of ports input)))
    (define label
      (format "S~a~a (~a <- ~a)"
              output-index input-index output input))
    (define values
      (case part
        [(magnitude)
         (map (lambda (sample)
                (openems-accessor
                 's-parameter-series 'openems-s-parameter-sample-db sample))
              matching)]
        [(phase)
         ;; Unwrap in radians before converting to degrees so ordinary branch
         ;; crossings do not draw misleading full-height vertical segments.
         (let loop ([remaining matching] [previous #f] [offset 0] [result '()])
           (if (null? remaining)
               (reverse result)
               (let* ([raw (angle
                            (openems-accessor
                             's-parameter-series
                             'openems-s-parameter-sample-value
                             (first remaining)))]
                      [adjusted (+ raw offset)]
                      [new-offset
                       (cond [(and previous (> (- adjusted previous) pi))
                              (- offset (* 2 pi))]
                             [(and previous (< (- adjusted previous) (- pi)))
                              (+ offset (* 2 pi))]
                             [else offset])]
                      [value (+ raw new-offset)])
                 (loop (rest remaining) value new-offset
                       (cons (* 180 (/ value pi)) result)))))]))
    (cursor-series
     label
     (for/list ([sample (in-list matching)] [value (in-list values)])
       (vector
        (openems-accessor
         's-parameter-series 'openems-s-parameter-sample-frequency-mhz sample)
        value))
     (color-at series-index))))

(define (s-parameter-renderers result part)
  (for/list ([series (in-list (s-parameter-series result part))])
    (lines (cursor-series-points series)
           #:color (cursor-series-color series)
           #:width 1.5
           #:label (cursor-series-label series))))

(define (s-parameter-magnitude-renderers result)
  (s-parameter-renderers result 'magnitude))

(define (s-parameter-phase-renderers result)
  (s-parameter-renderers result 'phase))

(define (show-openems-s-parameter-magnitude result #:legend? [legend? #f])
  (define series (s-parameter-series result 'magnitude))
  (show-plot
   (frequency-plot-renderers
    (s-parameter-magnitude-renderers result)
    series)
   series
   (sweep-label-proc "magnitude" " dB")
   #:title "OpenEMS S-parameter magnitude"
   #:legend? legend?
   #:x-label "frequency (MHz)"
   #:y-label "S-parameter magnitude (dB)"))

(define (show-openems-s-parameter-phase result #:legend? [legend? #f])
  (define series (s-parameter-series result 'phase))
  (show-plot
   (frequency-plot-renderers
    (s-parameter-phase-renderers result)
    series)
   series
   (sweep-label-proc "phase" " degrees")
   #:title "OpenEMS S-parameter phase"
   #:legend? legend?
   #:x-label "frequency (MHz)"
   #:y-label "unwrapped phase (degrees)"))


(define (comparison-traces who cases part parameters floor-db)
  (check-sweep-cases who cases)
  (unless (and (list? parameters) (pair? parameters)
               (andmap (lambda (parameter) (memq parameter '(s11 s21 s12 s22)))
                       parameters)
               (not (check-duplicates parameters)))
    (raise-argument-error who "nonempty list of distinct s11, s21, s12, or s22 symbols"
                          parameters))
  (unless (and (rational? floor-db) (negative? floor-db))
    (raise-argument-error who "negative finite dB floor" floor-db))
  (define sweeps
    (for/list ([item (in-list cases)])
      (define result (sweep-case-result item))
      (if (s2p-sweep? result) result (openems-result->s2p who result))))
  (check-common-reference who (map s2p-sweep-reference-impedance sweeps))
  (for*/list ([(item sweep color-index)
               (in-parallel (in-list cases) (in-list sweeps) (in-naturals))]
              [parameter (in-list parameters)])
    (define-values (accessor style)
      (case parameter
        [(s11) (values s2p-sample-s11 'short-dash)]
        [(s21) (values s2p-sample-s21 'solid)]
        [(s12) (values s2p-sample-s12 'long-dash)]
        [(s22) (values s2p-sample-s22 'dot)]))
    (define samples (s2p-sweep-samples sweep))
    (define curve-values
      (case part
        [(magnitude)
         (map (lambda (sample) (max floor-db (coefficient-db (accessor sample)))) samples)]
        [(phase) (unwrapped-degrees (map accessor samples))]))
    (cons (cursor-series
           (format "~a ~a" (sweep-case-label item)
                   (string-upcase (symbol->string parameter)))
           (for/list ([sample (in-list samples)] [value (in-list curve-values)])
             (vector (s2p-sample-frequency-mhz sample) value))
           (color-at color-index))
          style)))

(define (show-s-parameter-comparison
         cases #:part [part 'magnitude] #:parameters [parameters '(s21 s11)]
         #:frequency-range [frequency-range #f] #:floor-db [floor-db -160]
         #:legend? [legend? #t])
  (define who 'show-s-parameter-comparison)
  (unless (memq part '(magnitude phase))
    (raise-argument-error who "(or/c 'magnitude 'phase)" part))
  (unless (or (not frequency-range)
              (and (list? frequency-range) (= (length frequency-range) 2)
                   (andmap rational? frequency-range)
                   (<= 0 (first frequency-range))
                   (< (first frequency-range) (second frequency-range))))
    (raise-argument-error who "#f or an increasing pair of MHz bounds" frequency-range))
  (define traces (comparison-traces who cases part parameters floor-db))
  (define series (map car traces))
  (define styles (map cdr traces))
  (define phase? (eq? part 'phase))
  (show-plot
   (frequency-plot-renderers (styled-sweep-renderers series styles) series)
   series
   (if phase? (sweep-label-proc "phase" " degrees") (sweep-label-proc "magnitude" " dB"))
   #:title (format "S-parameter ~a comparison" part)
   #:x-label "frequency (MHz)"
   #:y-label (if phase? "unwrapped phase (degrees)" "S-parameter magnitude (dB)")
   #:x-min (and frequency-range (first frequency-range))
   #:x-max (and frequency-range (second frequency-range))
   #:legend-items (series-legend-items series styles)
   #:legend? legend?))

(define (show-s-parameter-magnitude result #:legend? [legend? (list? result)])
  (cond
    [(list? result) (show-s-parameter-comparison result #:legend? legend?)]
    [(openems-predicate? 'openems-sweep-result? result)
     (show-return-loss-sweep result #:legend? legend?)]
    [(s2p-sweep? result)
     (show-s-parameter-comparison (list (sweep-case "Touchstone" result))
                                  #:legend? legend?)]
    [else (show-openems-s-parameter-magnitude result #:legend? legend?)]))

(define (show-s-parameter-phase result #:legend? [legend? (list? result)])
  (cond
    [(list? result) (show-s-parameter-comparison result #:part 'phase #:legend? legend?)]
    [(s2p-sweep? result)
     (show-s-parameter-comparison (list (sweep-case "Touchstone" result))
                                  #:part 'phase #:legend? legend?)]
    [else (show-openems-s-parameter-phase result #:legend? legend?)]))

(define (show-vswr-sweep result #:max-vswr [max-vswr #f]
                         #:combine [combine #f]
                         #:legend? [legend? (list? result)])
  (define normalized
    (normalize-network-sweep 'show-vswr-sweep result combine))
  (define backend (backend-title normalized))
  (define series (vswr-cursor-series normalized max-vswr))
  (show-plot
   (frequency-plot-renderers
    (vswr-sweep-renderers normalized #:max-vswr max-vswr)
    series)
   series
   (sweep-label-proc "VSWR" ":1")
   #:title (format "~a VSWR sweep" backend)
   #:legend-items
   (append (series-legend-items series)
           (list (plot-legend-item "2:1" "gray" 'short-dash 'line)
                 (plot-legend-item "3:1" "darkgray" 'dot 'line)
                 (plot-legend-item "10:1" "gray" 'long-dash 'line)))
   #:legend? legend?
   #:x-label "frequency (MHz)"
   #:y-label
   (format "VSWR (Z0 = ~a ohms)"
           (network-sweep-reference-impedance normalized))))

(define (show-return-loss-sweep
         result
         #:floor-db [floor-db #f]
         #:combine [combine #f]
         #:legend? [legend? (list? result)])
  (define normalized
    (normalize-network-sweep 'show-return-loss-sweep result combine))
  (define backend (backend-title normalized))
  (define series (return-loss-cursor-series normalized floor-db))
  (show-plot
   (frequency-plot-renderers
    (return-loss-sweep-renderers
     normalized
     #:floor-db floor-db)
    series)
   series
   (sweep-label-proc "S11" " dB")
   #:title (format "~a return-loss sweep" backend)
   #:legend-items
   (append (series-legend-items series)
           (list (plot-legend-item "-10 dB" "gray" 'short-dash 'line)))
   #:legend? legend?
   #:x-label "frequency (MHz)"
   ;; S11 cannot exceed 0 dB, but leaving the automatic upper bound at the
   ;; highest sample clips half of a near-0 dB line, especially in a short
   ;; plot window.  Keep a small amount of display-only headroom.
   #:y-max 0.5
   #:y-label
   (format "return loss / S11 (dB, Z0 = ~a ohms)"
           (network-sweep-reference-impedance normalized))))

(define (surface-current-measure who measure sample)
  (case measure
    [(net-axis-current)
     (magnitude
      (surface-current-accessor
       who 'surface-current-sample-net-axis-current sample))]
    [(mean-magnitude)
     (or (surface-current-accessor
          who 'surface-current-sample-mean-magnitude sample)
         (raise-user-error
          who "the selected backend does not provide surface-current density"))]
    [(rms-magnitude)
     (or (surface-current-accessor
          who 'surface-current-sample-rms-magnitude sample)
         (raise-user-error
          who "the selected backend does not provide surface-current density"))]
    [(maximum-magnitude)
     (or (surface-current-accessor
          who 'surface-current-sample-maximum-magnitude sample)
         (raise-user-error
          who "the selected backend does not provide surface-current density"))]
    [else
     (raise-argument-error
      who
      "(or/c 'net-axis-current 'mean-magnitude 'rms-magnitude 'maximum-magnitude)"
      measure)]))

(define (surface-current-unit measure)
  (if (eq? measure 'net-axis-current) "A" "A/m"))

(define (surface-current-measure-label measure)
  (case measure
    [(net-axis-current) "net axis current"]
    [(mean-magnitude) "mean surface-current magnitude"]
    [(rms-magnitude) "RMS surface-current magnitude"]
    [else "maximum surface-current magnitude"]))

(define (normalize-surface-current-cases who cases)
  (unless (and (list? cases) (pair? cases)
               (andmap surface-current-case? cases))
    (raise-argument-error who "non-empty (listof surface-current-case?)" cases))
  (for ([item (in-list cases)])
    (unless ((require-surface-current-binding
              who 'surface-current-profile-result?)
             (surface-current-case-profile item))
      (raise-argument-error
       who "surface-current-profile-result?"
       (surface-current-case-profile item))))
  (define axes
    (remove-duplicates
     (for/list ([item (in-list cases)])
       (surface-current-accessor
        who 'surface-current-profile-result-axis
        (surface-current-case-profile item)))))
  (unless (= (length axes) 1)
    (raise-arguments-error who "comparison profiles must use the same axis"
                           "axes" axes))
  cases)

(define (surface-current-reference who cases measure scale reference)
  (unless (memq scale '(linear db))
    (raise-argument-error who "(or/c 'linear 'db)" scale))
  (unless (or (eq? reference 'shared)
              (and (real? reference) (positive? reference)))
    (raise-argument-error who "(or/c 'shared positive-real?)" reference))
  (and (eq? scale 'db)
       (if (eq? reference 'shared)
           (let ([maximum
                  (for*/fold ([maximum 0])
                             ([item (in-list cases)]
                              [sample
                               (in-list
                                (surface-current-accessor
                                 who 'surface-current-profile-result-samples
                                 (surface-current-case-profile item)))])
                    (max maximum
                         (surface-current-measure who measure sample)))])
             (if (positive? maximum) maximum 1e-300))
           reference)))

(define (surface-current-case-name item)
  (format "~a" (surface-current-case-label item)))

(define (resolve-surface-current-relative-case who cases relative-to)
  (cond
    [(not relative-to) #f]
    [(surface-current-case? relative-to)
     (or (findf (lambda (item) (equal? item relative-to)) cases)
         (raise-arguments-error
          who "the relative reference case is not present in the comparison"
          "relative case" relative-to))]
    [(or (string? relative-to) (symbol? relative-to))
     (define requested (format "~a" relative-to))
     (define matches
       (filter (lambda (item)
                 (string=? requested (surface-current-case-name item)))
               cases))
     (cond
       [(null? matches)
        (raise-arguments-error
         who "no comparison case has the requested relative-reference label"
         "requested label" requested
         "available labels" (map surface-current-case-name cases))]
       [(pair? (cdr matches))
        (raise-arguments-error
         who "the relative-reference label is not unique"
         "requested label" requested)]
       [else (car matches)])]
    [else
     (raise-argument-error
      who "(or/c #f string? symbol? surface-current-case?)" relative-to)]))

(define (surface-current-coordinate=? a b)
  (<= (abs (- a b)) (* 1e-9 (max 1.0 (abs a) (abs b)))))

(define (surface-current-series
         who cases measure scale reference floor-db relative-case)
  (define relative-samples
    (and relative-case
         (surface-current-accessor
          who 'surface-current-profile-result-samples
          (surface-current-case-profile relative-case))))
  (for/list ([item (in-list cases)] [index (in-naturals)])
    (define samples
      (surface-current-accessor
       who 'surface-current-profile-result-samples
       (surface-current-case-profile item)))
    (when (and relative-samples
               (not (= (length samples) (length relative-samples))))
      (raise-arguments-error
       who "relative current profiles must have identical sample coordinates"
       "case" (surface-current-case-name item)
       "case sample count" (length samples)
       "reference case" (surface-current-case-name relative-case)
       "reference sample count" (length relative-samples)))
    (cursor-series
     (surface-current-case-name item)
     (for/list ([sample (in-list samples)]
                [relative-sample
                 (in-list (or relative-samples samples))])
       (define coordinate
         (surface-current-accessor
          who 'surface-current-sample-coordinate sample))
       (define relative-coordinate
         (surface-current-accessor
          who 'surface-current-sample-coordinate relative-sample))
       (when (and relative-samples
                  (not (surface-current-coordinate=?
                        coordinate relative-coordinate)))
         (raise-arguments-error
          who "relative current profiles must have identical sample coordinates"
          "case" (surface-current-case-name item)
          "case coordinate" coordinate
          "reference case" (surface-current-case-name relative-case)
          "reference coordinate" relative-coordinate))
       (define raw (surface-current-measure who measure sample))
       (define relative-raw
         (and relative-samples
              (surface-current-measure who measure relative-sample)))
       (define displayed
         (cond
           [relative-samples
            (define ratio (/ (max raw 1e-300)
                             (max relative-raw 1e-300)))
            (if (eq? scale 'db)
                (max floor-db (* 20 (/ (log ratio) (log 10))))
                ratio)]
           [(eq? scale 'db)
            (max floor-db
                 (* 20 (/ (log (/ (max raw 1e-300) reference)) (log 10))))]
           [else raw]))
       (vector coordinate displayed raw relative-raw))
     (color-at index))))

(define (surface-current-profile-renderers
         profiles
         #:measure [measure 'net-axis-current]
         #:scale [scale 'linear]
         #:reference [reference 'shared]
         #:relative-to [relative-to #f]
         #:floor-db [floor-db -60])
  (define who 'surface-current-profile-renderers)
  (define cases
    (normalize-surface-current-cases
     who
     (if (and (list? profiles)
              (or (null? profiles) (surface-current-case? (first profiles))))
         profiles
         (list (surface-current-case "surface current" profiles)))))
  (unless (and (real? floor-db) (negative? floor-db))
    (raise-argument-error who "negative-real?" floor-db))
  (define relative-case
    (resolve-surface-current-relative-case who cases relative-to))
  (define effective-reference
    (surface-current-reference who cases measure scale reference))
  (for/list ([series
              (in-list (surface-current-series
                        who cases measure scale effective-reference floor-db
                        relative-case))])
    (lines (cursor-series-points series)
           #:color (cursor-series-color series)
           #:width 1.8
           #:label (cursor-series-label series))))

(define (show-surface-current-cases
         who cases title
         #:measure measure #:scale scale #:reference reference
         #:relative-to relative-to
         #:floor-db floor-db #:legend? legend?)
  (normalize-surface-current-cases who cases)
  (unless (and (real? floor-db) (negative? floor-db))
    (raise-argument-error who "negative-real?" floor-db))
  (define effective-reference
    (surface-current-reference who cases measure scale reference))
  (define relative-case
    (resolve-surface-current-relative-case who cases relative-to))
  (define relative-label
    (and relative-case (surface-current-case-name relative-case)))
  (define series
    (surface-current-series
     who cases measure scale effective-reference floor-db relative-case))
  (define axis
    (surface-current-accessor
     who 'surface-current-profile-result-axis
     (surface-current-case-profile (first cases))))
  (define unit (surface-current-unit measure))
  (define measure-label (surface-current-measure-label measure))
  (show-plot
   (for/list ([item (in-list series)])
     (lines (cursor-series-points item)
            #:color (cursor-series-color item)
            #:width 1.8
            #:label (cursor-series-label item)))
   series
   (lambda (item point)
     (list
      (format "~a  |  ~a = ~a m"
              (cursor-series-label item) axis
              (cursor-number (vector-ref point 0)))
      (cond
        [relative-case
         (format "~a relative to ~a: ~a~a; ~a ~a versus ~a ~a"
                 measure-label relative-label
                 (cursor-number (vector-ref point 1))
                 (if (eq? scale 'db) " dB" "×")
                 (cursor-number (vector-ref point 2)) unit
                 (cursor-number (vector-ref point 3)) unit)]
        [(eq? scale 'db)
          (format "~a: ~a dB (shared 0 dB = ~a ~a); ~a ~a"
                  measure-label (cursor-number (vector-ref point 1))
                  (cursor-number effective-reference) unit
                  (cursor-number (vector-ref point 2)) unit)]
        [else
         (format "~a: ~a ~a"
                 measure-label (cursor-number (vector-ref point 1)) unit)])))
   #:title (if relative-case
               (format "Current suppression relative to ~a" relative-label)
               title)
   #:legend? legend?
   #:x-label (format "~a coordinate (m)" axis)
   #:y-label
   (cond
     [(and relative-case (eq? scale 'db))
      (if (eq? measure 'net-axis-current)
          "relative current (dB)"
          "relative surface current (dB)")]
     [relative-case
      (if (eq? measure 'net-axis-current)
          "current ratio"
          "surface-current ratio")]
     [(eq? scale 'db)
      (format "~a (dB, 20 log10 amplitude)" measure-label)]
     [else (format "~a (~a)" measure-label unit)])
   #:y-min (and (eq? scale 'db) floor-db)
   #:y-max (and (eq? scale 'db) (not relative-case) 0)))

(define (show-surface-current-profile
         profile
         #:measure [measure 'net-axis-current]
         #:scale [scale 'linear]
         #:reference [reference 'shared]
         #:floor-db [floor-db -60]
         #:legend? [legend? #f])
  (define who 'show-surface-current-profile)
  (show-surface-current-cases
   who (list (surface-current-case "surface current" profile))
   "OpenEMS surface-current profile"
   #:measure measure #:scale scale #:reference reference
   #:relative-to #f
   #:floor-db floor-db #:legend? legend?))

(define (show-surface-current-comparison
         cases
         #:measure [measure 'net-axis-current]
         #:scale [scale 'linear]
         #:reference [reference 'shared]
         #:relative-to [relative-to #f]
         #:floor-db [floor-db -60]
         #:legend? [legend? #t])
  (show-surface-current-cases
   'show-surface-current-comparison cases
   "Current-profile comparison"
   #:measure measure #:scale scale #:reference reference
   #:relative-to relative-to
   #:floor-db floor-db #:legend? legend?))

(define (gain-sweep-label-proc series point)
  (list
   (format "~a  |  ~a MHz  |  ~a dB"
           (cursor-series-label series)
           (cursor-number (vector-ref point 0))
           (cursor-number (vector-ref point 1)))
   (format "Gmax ~a dBi @ az ~a°, el ~a°  |  realized ~a dBi"
           (cursor-number (vector-ref point 2))
           (cursor-number (vector-ref point 7))
           (cursor-number (vector-ref point 8))
           (cursor-number (vector-ref point 3)))
   (format "horizon ~a dBi; realized ~a dBi  |  S11 ~a dB"
           (cursor-number (vector-ref point 4))
           (cursor-number (vector-ref point 5))
           (cursor-number (vector-ref point 6)))
   (format "Z ~a ohms  |  VSWR ~a:1"
           (smith-impedance (vector-ref point 9) (vector-ref point 10))
           (cursor-number (vector-ref point 11)))))


(define (gain-comparison-series cases)
  (define who 'show-gain-sweep)
  (check-sweep-cases who cases)
  (check-common-reference
   who
   (for/list ([item (in-list cases)])
     (define result (sweep-case-result item))
     (unless (nec2c-gain-sweep-result? result)
       (raise-argument-error who "nec2c-gain-sweep-result?" result))
     (nec2c-gain-sweep-result-reference-impedance result)))
  (append*
   (for/list ([item (in-list cases)] [index (in-naturals)])
     (for/list ([trace (in-list (gain-sweep-cursor-series (sweep-case-result item)))])
       (cursor-series (format "~a / ~a" (sweep-case-label item) (cursor-series-label trace))
                      (cursor-series-points trace)
                      (color-at index))))))

(define (show-gain-sweep result #:legend? [legend? (list? result)])
  (define comparison? (list? result))
  (define series
    (if comparison? (gain-comparison-series result) (gain-sweep-cursor-series result)))
  (define styles
    (for/list ([_ (in-list series)] [index (in-naturals)])
      (fourth (list-ref gain-sweep-series-specs
                        (modulo index (length gain-sweep-series-specs))))))
  (define reference-result (if comparison? (sweep-case-result (car result)) result))
  (show-plot
   (frequency-plot-renderers
    (if comparison? (styled-sweep-renderers series styles) (gain-sweep-renderers result))
    series)
   series
   gain-sweep-label-proc
   #:title (if comparison? "NEC2C gain and match comparison" "NEC2C gain and match over frequency")
   #:legend-items (series-legend-items series styles)
   #:legend? legend?
   #:x-label "frequency (MHz)"
   #:y-label
   (format "gain / S11 (dB, Z0 = ~a ohms)"
           (nec2c-gain-sweep-result-reference-impedance reference-result))))

;; Descriptive alias retained alongside the concise primary name.
(define show-gain-and-match-sweep show-gain-sweep)

(define (show-impedance-sweep result #:legend? [legend? (list? result)])
  (define normalized (normalize-network-sweep 'show-impedance-sweep result))
  (define backend (backend-title normalized))
  (define series (impedance-cursor-series normalized))
  (show-plot
   (frequency-plot-renderers
    (impedance-sweep-renderers normalized)
    series)
   series
   (sweep-label-proc "impedance" " ohms")
   #:title (format "~a input impedance" backend)
   #:legend-items (series-legend-items series '(solid short-dash))
   #:legend? legend?
   #:x-label "frequency (MHz)"
   #:y-label "ohms"))

(define (show-smith-chart result
                          #:markers? [markers? #t]
                          #:theme [theme 'light]
                          #:combine [combine #f]
                          #:legend? [legend? (list? result)])
  (define normalized
    (normalize-network-sweep 'show-smith-chart result combine))
  (define backend (backend-title normalized))
  (validate-smith-options 'show-smith-chart markers? theme)
  (define series (smith-cursor-series normalized))
  (show-plot
   (smith-chart-renderers normalized #:markers? markers? #:theme theme)
   series
   (lambda (series point)
     (list
      (format "~a  |  ~a MHz"
              (cursor-series-label series)
              (cursor-number (vector-ref point 2)))
      (format "Z ~a ohms  |  S11 ~a dB  |  VSWR ~a:1"
              (smith-impedance (vector-ref point 3) (vector-ref point 4))
              (cursor-number (vector-ref point 5))
              (cursor-number (vector-ref point 6)))))
   #:title
   (format "~a Smith chart (Z0 = ~a ohms)"
           backend
           (network-sweep-reference-impedance normalized))
   #:x-label #f
   #:y-label #f
   #:x-min -1.08 #:x-max 1.08
   #:y-min -1.08 #:y-max 1.08
   #:aspect-ratio 1
   #:legend-items
   (append
    (list
     (plot-legend-item "1.5:1 VSWR"
                       (hash-ref (smith-theme theme) 'vswr-15)
                       'short-dash 'line)
     (plot-legend-item "2.0:1 VSWR"
                       (hash-ref (smith-theme theme) 'vswr-20)
                       'long-dash 'line))
    (series-legend-items series))
   #:legend? legend?
   #:axes? #f
   #:cursor-rule? #f
   #:theme theme))

(define (show-radiation-cut pattern
                            #:cut [cut 'azimuth]
                            #:azimuth [azimuth 0]
                            #:elevation [elevation 0]
                            #:component [component 'total]
                            #:floor-db [floor-db -40]
                            #:normalize? [normalize? #t]
                            #:legend? [legend? #f])
  (define radius-limit (- floor-db))
  (define series
    (list
     (cursor-series
      (symbol->string component)
      (radiation-cut-cursor-points
       'show-radiation-cut pattern cut azimuth elevation
       component floor-db normalize?)
      "steelblue")))
  (show-plot
   (radiation-cut-renderers pattern
                            #:cut cut
                            #:azimuth azimuth
                            #:elevation elevation
                            #:component component
                            #:floor-db floor-db
                            #:normalize? normalize?)
   series
   (lambda (series point)
     (list
      (format "~a  |  angle ~a degrees"
              (cursor-series-label series)
              (cursor-number (vector-ref point 2)))
      (format "gain: ~a dBi" (cursor-number (vector-ref point 3)))))
   #:title
   (if (nec2c-pattern? pattern)
       (format "NEC2C ~a pattern" (nec2c-pattern-kind pattern))
       (format "NEC2C ~a cut at ~a ~a°"
               cut
               (if (eq? cut 'elevation) "azimuth" "elevation")
               (if (eq? cut 'elevation) azimuth elevation)))
   #:legend? legend?
   #:x-label #f
   #:y-label #f
   #:x-min (- radius-limit)
   #:x-max radius-limit
   #:y-min (- radius-limit)
   #:y-max radius-limit
   #:aspect-ratio 1
   #:axes? #f
   #:cursor-rule? #f))

(define (show-radiation-cut-comparison
         cases
         #:cut [cut 'elevation]
         #:azimuth [azimuth 0]
         #:elevation [elevation 0]
         #:component [component 'total]
         #:floor-db [floor-db -40]
         #:scale [scale 'relative]
         #:legend? [legend? #t])
  (validate-radiation-cut-options
   'show-radiation-cut-comparison
   cut scale component floor-db azimuth elevation)
  (define-values (series shared-peak)
    (radiation-cut-comparison-data
     'show-radiation-cut-comparison
     cases cut azimuth elevation component floor-db))
  (define renderers
    (cons
     (polar-axes)
     (for/list ([item (in-list series)])
       (lines (for/list ([point (in-list (cursor-series-points item))])
                (vector (vector-ref point 0) (vector-ref point 1)))
              #:color (cursor-series-color item)
              #:width 2
              #:label (cursor-series-label item)))))
  (define radius-limit (- floor-db))
  (define tick-origin
    (if (eq? scale 'relative)
        floor-db
        (+ shared-peak floor-db)))
  (define radial-ticks
    (ticks-scale
     (linear-ticks #:number 5 #:scientific? #f)
     (invertible-function
      (lambda (radius) (+ radius tick-origin))
      (lambda (gain) (- gain tick-origin)))))
  (define fixed-angle
    (if (eq? cut 'elevation) azimuth elevation))
  (define fixed-axis
    (if (eq? cut 'elevation) "azimuth" "elevation"))
  (define scale-label
    (if (eq? scale 'relative)
        "relative dB"
        "absolute dBi"))
  ;; The plotted radius remains shared-peak-relative in both modes, so
  ;; changing the radial labels never reshapes the comparison.
  (show-plot
   renderers
   series
   (lambda (item point)
     (list
      (format "~a  |  angle ~a degrees"
              (cursor-series-label item)
              (cursor-number (vector-ref point 2)))
      (format "gain: ~a dBi  |  shared peak: ~a dB"
              (cursor-number (vector-ref point 3))
              (cursor-number (vector-ref point 4)))))
   #:title
   (format "Radiation pattern comparison — ~a cut at ~a ~a° — ~a"
           cut fixed-axis fixed-angle scale-label)
   #:x-label #f
   #:y-label #f
   #:x-min (- radius-limit)
   #:x-max radius-limit
   #:y-min (- radius-limit)
   #:y-max radius-limit
   #:aspect-ratio 1
   #:legend? legend?
   #:axes? #f
   #:cursor-rule? #f
   #:r-ticks radial-ticks))

(define (show-radiation-pattern-3d grid
                                   #:component [component 'total]
                                   #:floor-db [floor-db -40]
                                   #:normalize? [normalize? #t]
                                   #:mesh-step [mesh-step 5]
                                   #:aspect-ratio [aspect-ratio 1]
                                   #:legend? [legend? #f])
  (unless (nec2c-pattern-grid? grid)
    (raise-argument-error
     'show-radiation-pattern-3d "nec2c-pattern-grid?" grid))
  (unless (and (rational? aspect-ratio) (positive? aspect-ratio))
    (raise-argument-error
     'show-radiation-pattern-3d "positive-real?" aspect-ratio))
  ;; Plot3D normally normalizes each coordinate axis independently. Equal,
  ;; symmetric bounds prevent that from reshaping a directional pattern. The
  ;; proportional viewer below also changes the plot-area shape during each
  ;; rotation so horizontal and vertical screen units remain equal.
  (define gains
    (filter real?
            (map (lambda (sample) (sample-gain sample component))
                 (nec2c-pattern-grid-samples grid))))
  (when (null? gains)
    (error 'show-radiation-pattern-3d
           "selected gain component has no samples"))
  (define peak (apply max gains))
  (define radius-limit
    (max 1e-9
         (if normalize?
             (- floor-db)
             (- (max floor-db peak) floor-db))))
  (define show-proportional
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-radiation-pattern-3d
                        "could not start the proportional Plot3D viewer: ~a"
                        (exn-message failure)))])
      (dynamic-require proportional-plot3d-path
                       'show-proportional-plot3d)))
  (define arguments
    (sort
     (list (cons '#:aspect-multiplier aspect-ratio)
           (cons '#:legend-items
                 (list (plot-legend-item (symbol->string component)
                                         "steelblue" 'solid 'box)))
           (cons '#:legend? legend?)
           (cons '#:title
                 (format "~a 3-D radiation pattern"
                         (radiation-backend-title grid)))
           (cons '#:x-label "x")
           (cons '#:x-min (- radius-limit))
           (cons '#:x-max radius-limit)
           (cons '#:y-label "y")
           (cons '#:y-min (- radius-limit))
           (cons '#:y-max radius-limit)
           (cons '#:z-label "z")
           (cons '#:z-min (- radius-limit))
           (cons '#:z-max radius-limit))
     keyword<? #:key car))
  (keyword-apply
   show-proportional
   (map car arguments)
   (map cdr arguments)
   (list (radiation-grid-renderers grid
                                    #:component component
                                    #:floor-db floor-db
                                    #:normalize? normalize?
                                    #:mesh-step mesh-step))))

(define (show-radiation-pattern-opengl grid
                                        #:view [view 'gain]
                                        #:component [component 'total]
                                        #:floor-db [floor-db -40]
                                        #:normalize? [normalize? #t]
                                        #:scale [radial-scale 'arrl]
                                        #:palette [palette 'magma]
                                        #:color-step [color-step #f]
                                        #:mesh-step [mesh-step 2]
                                        #:axes? [axes? #t]
                                        #:antenna? [antenna? #t]
                                        #:width [width 1000]
                                        #:height [height 760])
  (unless (memq view '(gain polarization))
    (raise-argument-error
     'show-radiation-pattern-opengl
     "(or/c 'gain 'polarization)" view))
  (case view
    [(gain)
     (define show-opengl
       (with-handlers ([exn:fail?
                        (lambda (failure)
                          (raise-user-error
                           'show-radiation-pattern-opengl
                           "could not start the OpenGL viewer: ~a"
                           (exn-message failure)))])
         (dynamic-require opengl-view-path
                          'show-radiation-pattern-opengl)))
     (show-opengl grid
                  #:component component
                  #:floor-db floor-db
                  #:normalize? normalize?
                  #:scale radial-scale
                  #:palette palette
                  #:color-step color-step
                  #:mesh-step mesh-step
                  #:axes? axes?
                  #:antenna? antenna?
                  #:width width
                  #:height height)]
    [(polarization)
     (define show-polarization
       (with-handlers ([exn:fail?
                        (lambda (failure)
                          (raise-user-error
                           'show-radiation-pattern-opengl
                           "could not start the polarization viewer: ~a"
                           (exn-message failure)))])
         (dynamic-require polarization-poc-path
                          'show-polarization-pattern)))
     (show-polarization grid
                        #:mesh-step mesh-step
                        #:width width
                        #:height height)]))

(define (show-polarization-surface-poc grid
                                       #:width [width 1180]
                                       #:height [height 780]
                                       #:mesh-step [mesh-step 2])
  (define show-polarization
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-polarization-surface-poc
                        "could not start the polarization viewer: ~a"
                        (exn-message failure)))])
      (dynamic-require polarization-poc-path
                       'show-polarization-pattern)))
  (show-polarization grid #:width width #:height height
                     #:mesh-step mesh-step))

(define (show-near-field result
                         #:view view
                         #:section [section 0]
                         #:antenna? [antenna? #t]
                         #:width [width 1180]
                         #:height [height 780])
  (unless (memq view '(polarization))
    (raise-argument-error 'show-near-field "'polarization" view))
  (define show-view
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-near-field
                        "could not start the ~a viewer: ~a"
                        view (exn-message failure)))])
      (dynamic-require near-field-polarization-poc-path
                       'show-near-field-polarization)))
  (show-view result #:section section #:antenna? antenna?
             #:width width #:height height))

(define (show-near-field-polarization-point-poc
         result
         #:section [section 0]
         #:antenna? [antenna? #t]
         #:width [width 1180]
         #:height [height 780])
  (define show-polarization
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-near-field-polarization-point-poc
                        "could not start the near-field polarization viewer: ~a"
                        (exn-message failure)))])
      (dynamic-require near-field-polarization-poc-path
                       'show-near-field-polarization)))
  (show-polarization result #:section section #:antenna? antenna?
                     #:width width #:height height))

(define (show-near-field-poynting-particles
         result
         #:section [section 0]
         #:mode [mode 'reactive]
         #:particles [particles 12000]
         #:spawn-rate [spawn-rate 1800.0]
         #:trail-length [trail-length 8]
         #:cycles-per-second [cycles-per-second 0.28]
         #:jitter [jitter 0.0006]
         #:particle-size [particle-size 1.0]
         #:antenna? [antenna? #t]
         #:width [width 1120]
         #:height [height 760])
  (define show-particles
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-near-field-poynting-particles
                        "could not start the OpenGL particle viewer: ~a"
                        (exn-message failure)))])
      (dynamic-require opengl-view-path
                       'show-near-field-poynting-particles)))
  (show-particles result
                  #:section section
                  #:mode mode
                  #:particles particles
                  #:spawn-rate spawn-rate
                  #:trail-length trail-length
                  #:cycles-per-second cycles-per-second
                  #:jitter jitter
                  #:particle-size particle-size
                  #:antenna? antenna?
                  #:width width
                  #:height height))

(define (show-radiation-palette-lab grid
                                    #:component [component 'total]
                                    #:floor-db [floor-db -40]
                                    #:normalize? [normalize? #t]
                                    #:scale [radial-scale 'arrl]
                                    #:palette [palette 'magma]
                                    #:mesh-step [mesh-step 2]
                                    #:axes? [axes? #t]
                                    #:antenna? [antenna? #t]
                                    #:spherical-grid? [spherical-grid? #f]
                                    #:width [width 1240]
                                    #:height [height 800])
  (define show-lab
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-radiation-palette-lab
                        "could not start the OpenGL palette laboratory: ~a"
                        (exn-message failure)))])
      (dynamic-require opengl-view-path 'show-radiation-palette-lab)))
  (show-lab grid
            #:component component
            #:floor-db floor-db
            #:normalize? normalize?
            #:scale radial-scale
            #:palette palette
            #:mesh-step mesh-step
            #:axes? axes?
            #:antenna? antenna?
            #:spherical-grid? spherical-grid?
            #:width width
            #:height height))

(define (show-radiation-comparison cases
                                   #:view [view 'gain]
                                   #:component [component 'total]
                                   #:floor-db [floor-db -40]
                                   #:scale [radial-scale 'arrl]
                                   #:palette [palette 'magma]
                                   #:color-step [color-step #f]
                                   #:difference? [difference? #f]
                                   #:difference-range-db [difference-range-db 'auto]
                                   #:mesh-step [mesh-step 2]
                                   #:aspect-ratio [aspect-ratio 16/9]
                                   #:width [width 1400])
  (unless (memq view '(gain polarization))
    (raise-argument-error
     'show-radiation-comparison
     "(or/c 'gain 'polarization)" view))
  (when (and (eq? view 'polarization) difference?)
    (raise-arguments-error
     'show-radiation-comparison
     "difference rendering is not defined for the polarization view"
     "view" view
     "difference mode" difference?))
  (define show-comparison
    (with-handlers ([exn:fail?
                     (lambda (failure)
                       (raise-user-error
                        'show-radiation-comparison
                        "could not start the OpenGL comparison viewer: ~a"
                        (exn-message failure)))])
      (dynamic-require opengl-view-path 'show-radiation-comparison)))
  (show-comparison cases
                   #:view view
                   #:component component
                   #:floor-db floor-db
                   #:scale radial-scale
                   #:palette palette
                   #:color-step color-step
                   #:difference? difference?
                   #:difference-range-db difference-range-db
                   #:mesh-step mesh-step
                   #:aspect-ratio aspect-ratio
                   #:width width))
