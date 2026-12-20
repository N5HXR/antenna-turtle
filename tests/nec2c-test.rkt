#lang racket

(require rackunit
         racket/file
         racket/path
         (only-in plot/no-gui plot-bitmap plot3d-bitmap)
         (only-in plot/utils plot-element-bounds-rect ivl-min ivl-max)
         (only-in "../antenna-turtle/private/visualization-handle.rkt"
                  make-visualization-handle
                  set-visualization-handle-restage!)
         (only-in "../antenna-turtle/private/plot-cursor.rkt"
                  cursor-series
                  cursor-selection-series
                  cursor-selection-point
                  plot-legend-item
                  plot-legend-item-label
                  plot-legend-item-color
                  plot-legend-item-style
                  plot-legend-item-kind
                  nearest-cursor-sample)
         "../antenna-turtle/main.rkt")

(define parser-fixture
  #<<REPORT
                               --------- FREQUENCY --------
                                FREQUENCY : 3.0000E+02 MHz

                        --------- ANTENNA INPUT PARAMETERS ---------
  TAG   SEG       VOLTAGE (VOLTS)         CURRENT (AMPS)         IMPEDANCE (OHMS)        ADMITTANCE (MHOS)     POWER
  No:   No:     REAL      IMAGINARY     REAL      IMAGINARY     REAL      IMAGINARY    REAL       IMAGINARY   (WATTS)
    1    11  1.0000E+00  0.0000E+00  1.0000E-02  0.0000E+00  1.0000E+02  0.0000E+00  1.0000E-02  0.0000E+00  5.0000E-03
    2    32  0.0000E+00  1.0000E+00  0.0000E+00  2.0000E-02  5.0000E+01  0.0000E+00  2.0000E-02  0.0000E+00  1.0000E-02

                           -------- CURRENTS AND LOCATION --------
   SEG  TAG    COORDINATES OF SEGM CENTER     SEGM    ------------- CURRENT (AMPS) -------------
   No:  No:       X         Y         Z      LENGTH     REAL      IMAGINARY    MAGN        PHASE
     1    1   -0.2500    0.0000    0.0000   0.01000  1.0000E-02 -2.0000E-03  1.0198E-02  -11.310

                           -------- CHARGE DENSITIES --------
   SEG  TAG    COORDINATES OF SEGM CENTER     SEGM    CHARGE DENSITY (COULOMBS/METER)
   No:  No:       X         Y         Z      LENGTH     REAL      IMAGINARY    MAGN        PHASE
     1    1   -0.2500    0.0000    0.0000   0.01000  3.0000E-12 -4.0000E-12  5.0000E-12  -53.130

                               --------- SURFACE PATCH CURRENTS ---------
                                                 DISTANCE IN WAVELENGTHS
                                                 CURRENT IN AMPS/METER

                                 --------- SURFACE COMPONENTS --------    ---------------- RECTANGULAR COMPONENTS ----------------
  PCH   --- PATCH CENTER ---     TANGENT VECTOR 1     TANGENT VECTOR 2    ------- X ------    ------- Y ------    ------- Z ------
  No:    X       Y       Z       MAG.       PHASE     MAG.       PHASE    REAL   IMAGINARY    REAL   IMAGINARY    REAL   IMAGINARY
    7   0.100   -0.200   0.300  1.1994E-03    72.83  5.6850E-04    63.63  3.54E-04  1.15E-03  2.53E-04  5.09E-04  0.00E+00  0.00E+00

                               ---------- POWER BUDGET ---------
                               INPUT POWER   =  5.0000E-03 Watts
                               RADIATED POWER=  4.0000E-03 Watts
                               STRUCTURE LOSS=  7.5000E-04 Watts
                               NETWORK LOSS  =  2.5000E-04 Watts
                               EFFICIENCY    =  80.00 Percent

                             -------- NEAR ELECTRIC FIELDS --------
     ------- LOCATION -------     ------- EX ------    ------- EY ------    ------- EZ ------
      X         Y         Z       MAGNITUDE   PHASE    MAGNITUDE   PHASE    MAGNITUDE   PHASE
    METERS    METERS    METERS     VOLTS/M  DEGREES    VOLTS/M   DEGREES     VOLTS/M  DEGREES
    0.0000    0.0000    1.0000   2.0000E+00   90.00   1.0000E+00    0.00   0.0000E+00    0.00

                             -------- NEAR MAGNETIC FIELDS ---------
     ------- LOCATION -------     ------- HX ------    ------- HY ------    ------- HZ ------
      X         Y         Z       MAGNITUDE   PHASE    MAGNITUDE   PHASE    MAGNITUDE   PHASE
    METERS    METERS    METERS      AMPS/M  DEGREES      AMPS/M  DEGREES      AMPS/M  DEGREES
    0.0000    0.0000    1.0000   0.0000E+00    0.00   5.0000E-03  -90.00   0.0000E+00    0.00

                             ---------- RADIATION PATTERNS -----------
 ---- ANGLES -----     ----- POWER GAINS -----       ---- POLARIZATION ----   ---- E(THETA) ----    ----- E(PHI) ------
    0.00      0.00     -0.83    -0.83     2.18      1.0000     45.00 LEFT    6.6483E-04   -90.00  6.6483E-04      0.00
   90.00      0.00   -999.99  -999.99  -999.99      0.0000      0.00         0.0000E+00     0.00  0.0000E+00      0.00
REPORT
  )

(test-case "radiation cases are transparent named grid containers"
  (define case (radiation-case "comparison title" 'grid-placeholder))
  (check-true (radiation-case? case))
  (check-equal? (radiation-case-title case) "comparison title")
  (check-equal? (radiation-case-grid case) 'grid-placeholder))

(test-case "marked NEC wire paths produce backend-neutral current profiles"
  (reset-model!)
  (model frequency 300 max-length 1)
  (wire-on)
  (mark-wire-path coax-exterior
    (move up 1 steps 2))
  (define edges (model-edges))
  (check-equal? (length edges) 2)
  (for ([edge (in-list edges)])
    (check-equal? (wire-edge-path-marks edge) '(coax-exterior)))
  (define diagnostics
    (nec2c-diagnostics
     300
     (list (nec2c-segment-sample 300 1 1 1+2i #f)
           (nec2c-segment-sample 300 2 1 3+4i #f))
     #f))
  (set-nec2c-diagnostics-wire-paths!
   diagnostics
   (list
    (nec2c-wire-path
     'coax-exterior
     (for/list ([edge (in-list edges)])
       (nec2c-wire-path-edge
        (wire-edge-id edge)
        (vertex-point (wire-edge-start edge))
        (vertex-point (wire-edge-end edge))
        (wire-edge-diameter edge)
        1)))))
  (define profile
    (wire-current-profile diagnostics #:path 'coax-exterior #:axis 'path))
  (check-equal? (surface-current-profile-result-axis profile) 'path)
  (check-equal?
   (map surface-current-sample-coordinate
        (surface-current-profile-result-samples profile))
   '(1/4 3/4))
  (check-equal?
   (map surface-current-sample-net-axis-current
        (surface-current-profile-result-samples profile))
   '(1+2i 3+4i))
  (check-equal?
   (length
    (surface-current-profile-renderers
     (list (surface-current-case "NEC" profile))
     #:measure 'net-axis-current))
   1)
  (check-exn
   #rx"does not provide surface-current density"
   (lambda ()
     (surface-current-profile-renderers profile #:measure 'rms-magnitude))))

(test-case "NEC2C execution-engine settings validate and parameterize"
  (check-eq? (nec2c-wire-engine) 'nec2)
  (check-eq? (nec2c-ground-engine) 'nec2)
  (check-eq? (nec2c-model-check) 'warn)
  (parameterize ([nec2c-wire-engine 'nec4ish]
                 [nec2c-ground-engine 'auto]
                 [nec2c-model-check 'strict])
    (check-eq? (nec2c-wire-engine) 'nec4ish)
    (check-eq? (nec2c-ground-engine) 'auto)
    (check-eq? (nec2c-model-check) 'strict))
  (check-eq? (nec2c-wire-engine) 'nec2)
  (check-exn #rx"nec2c-wire-engine"
             (lambda () (nec2c-wire-engine 'nec4)))
  (check-exn #rx"nec2c-ground-engine"
             (lambda () (nec2c-ground-engine 'sommerfeld)))
  (check-exn #rx"nec2c-model-check"
             (lambda () (nec2c-model-check 'maybe))))

(test-case "visualization handles forward update and window lifecycle actions"
  (define updated #f)
  (define visible? #t)
  (define handle
    (make-visualization-handle
     (lambda (data) (set! updated data))
     (lambda () (set! visible? #t))
     (lambda () (set! visible? #f))
     (lambda () visible?)))
  (check-true (visualization-handle? handle))
  (visualization-update! handle 'replacement)
  (check-eq? updated 'replacement)
  (check-true (visualization-open? handle))
  (visualization-close! handle)
  (check-false (visualization-open? handle))
  (visualization-show! handle)
  (check-true (visualization-open? handle))
  (check-exn #rx"does not support restaging"
             (lambda () (visualization-restage! handle)))
  (define replacement 'replacement-handle)
  (set-visualization-handle-restage! handle (lambda () replacement))
  (check-eq? (visualization-restage! handle) replacement))

(test-case "data cursor selects the nearest finite harvested sample"
  (define first-series
    (cursor-series "A"
                   (list (vector 100 2)
                         (vector 101 +nan.0)
                         (vector 102 4))
                   "steelblue"))
  (define second-series
    (cursor-series "B"
                   (list (vector 100 8) (vector 102 10))
                   "firebrick"))
  (define selection
    (nearest-cursor-sample
     (list first-series second-series)
     101.8 4.1 values))
  (check-eq? (cursor-selection-series selection) first-series)
  (check-equal? (cursor-selection-point selection) (vector 102 4)))

(test-case "headless plot legends preserve external panel presentation"
  (define item (plot-legend-item "S21 (output <- input)"
                                 "firebrick" 'short-dash 'line))
  (check-equal? (plot-legend-item-label item) "S21 (output <- input)")
  (check-equal? (plot-legend-item-color item) "firebrick")
  (check-eq? (plot-legend-item-style item) 'short-dash)
  (check-eq? (plot-legend-item-kind item) 'line))

(test-case "NEC2C report parser preserves multiple feeds and polarization"
  (define report (parse-nec2c-output parser-fixture))
  (check-equal? (length (parsed-nec2c-report-feeds report)) 2)
  (check-= (magnitude
            (- (parsed-nec2c-feed-voltage
                (second (parsed-nec2c-report-feeds report)))
               0+1i))
           0 1e-12)
  (check-= (magnitude
            (- (parsed-nec2c-feed-impedance
                (first (parsed-nec2c-report-feeds report)))
               100))
           0 1e-12)
  (check-equal? (length (parsed-nec2c-report-patterns report)) 2)
  (check-equal? (length (parsed-nec2c-report-currents report)) 1)
  (check-equal? (parsed-nec2c-segment-current-current
                 (first (parsed-nec2c-report-currents report)))
                0.01-0.002i)
  (check-equal? (length (parsed-nec2c-report-charges report)) 1)
  (check-equal? (parsed-nec2c-segment-charge-charge-density
                 (first (parsed-nec2c-report-charges report)))
                3e-12-4e-12i)
  (check-equal? (length (parsed-nec2c-report-surface-currents report)) 1)
  (define surface-current
    (first (parsed-nec2c-report-surface-currents report)))
  (check-equal? (parsed-nec2c-surface-current-patch surface-current) 7)
  (check-equal? (parsed-nec2c-surface-current-current-density surface-current)
                (list 3.54e-4+1.15e-3i 2.53e-4+5.09e-4i 0.0+0.0i))
  (define budget (first (parsed-nec2c-report-power-budgets report)))
  (check-equal? (parsed-nec2c-power-budget-radiated-power budget) 0.004)
  (check-equal? (parsed-nec2c-power-budget-efficiency-percent budget) 80.0)
  (check-equal? (length (parsed-nec2c-report-near-fields report)) 2)
  (check-= (magnitude
            (- (parsed-nec2c-near-field-x-component
                (first (parsed-nec2c-report-near-fields report)))
               0+2i))
           0 1e-12)
  (check-eq? (parsed-nec2c-pattern-polarization-sense
              (first (parsed-nec2c-report-patterns report)))
             'left)
  (check-false
   (parsed-nec2c-pattern-total-gain-db
   (second (parsed-nec2c-report-patterns report)))))

(test-case "VSWR plots auto-scale unless an explicit ceiling is requested"
  (define (frequency-sample frequency vswr)
    (define feedpoint
      (nec2c-feedpoint-sample
       "feed-1" frequency 1 1 1 1 50 1/50 1/2))
    (nec2c-sweep-frequency
     frequency
     (list (nec2c-sweep-sample feedpoint 0 +inf.0 vswr))))
  (define sweep
    (nec2c-sweep-result
     #f 50
     (list (frequency-sample 1 2)
           (frequency-sample 2 20)
           (frequency-sample 3 +inf.0))))
  (define auto-line (first (vswr-sweep-renderers sweep)))
  (define capped-line
    (first (vswr-sweep-renderers sweep #:max-vswr 10)))
  (check-equal?
   (ivl-max (vector-ref (plot-element-bounds-rect auto-line) 1))
   20)
  (check-equal?
   (ivl-max (vector-ref (plot-element-bounds-rect capped-line) 1))
   10)
  (check-equal? (length (vswr-sweep-renderers sweep)) 4))

(test-case "return-loss plots dip downward and ignore an exact-match infinity"
  (define (frequency-sample frequency return-loss)
    (define feedpoint
      (nec2c-feedpoint-sample
       "feed-1" frequency 1 1 1 1 50 1/50 1/2))
    (nec2c-sweep-frequency
     frequency
     (list (nec2c-sweep-sample feedpoint 0 return-loss 1))))
  (define sweep
    (nec2c-sweep-result
     #f 50
     (list (frequency-sample 1 3)
           (frequency-sample 2 20)
           (frequency-sample 3 +inf.0))))
  (define auto-line (first (return-loss-sweep-renderers sweep)))
  (define capped-line
    (first
     (return-loss-sweep-renderers sweep #:floor-db -12)))
  (check-equal?
   (ivl-min (vector-ref (plot-element-bounds-rect auto-line) 1))
   -20)
  (check-equal?
   (ivl-min (vector-ref (plot-element-bounds-rect capped-line) 1))
   -12))

(test-case "Smith chart renders dense light and dark normalized grids"
  (define (smith-frequency frequency impedance)
    (define gamma (/ (- impedance 50) (+ impedance 50)))
    (define magnitude* (magnitude gamma))
    (define return-loss
      (if (zero? magnitude*) +inf.0 (* -20 (/ (log magnitude*) (log 10)))))
    (define vswr
      (if (= magnitude* 1) +inf.0 (/ (+ 1 magnitude*) (- 1 magnitude*))))
    (define feedpoint
      (nec2c-feedpoint-sample
       "feed-1" frequency 1 1 1 1 impedance (/ impedance) 1/2))
    (nec2c-sweep-frequency
     frequency
     (list (nec2c-sweep-sample feedpoint gamma return-loss vswr))))
  (define sweep
    (nec2c-sweep-result
     #f 50
     (list (smith-frequency 100 25-10i)
           (smith-frequency 101 50+0i)
           (smith-frequency 102 100+25i))))
  (define light-renderers
    (smith-chart-renderers sweep #:markers? #t #:theme 'light))
  (define dark-renderers
    (smith-chart-renderers sweep #:markers? #f #:theme 'dark))
  (check-true (> (length light-renderers) 40))
  (check-true (> (length light-renderers) (length dark-renderers)))
  (define preview
    (plot-bitmap light-renderers
                 #:x-min -1.08 #:x-max 1.08
                 #:y-min -1.08 #:y-max 1.08
                 #:aspect-ratio 1
                 #:width 400 #:height 400))
  (check-equal? (send preview get-width) 400)
  (check-equal? (send preview get-height) 400)
  (check-exn #rx"light.*dark"
             (lambda () (smith-chart-renderers sweep #:theme 'sepia)))
  (check-exn #rx"boolean"
             (lambda () (smith-chart-renderers sweep #:markers? 'yes))))

(define integration-executable
  (or (getenv "NEC2C")
      (find-executable-path "nec2c")))

(when integration-executable
  (define capabilities
    (probe-nec2c-capabilities #:executable integration-executable))
  (when (and capabilities
             (nec2c-capability-supports?
              capabilities 'wire-engine 'nec4ish))
    (test-case "NEC2C-N5HXR NEC4ish wire engine executes through the common runner"
      (reset-model!)
      (model frequency 299.792458 max-length 0.024)
      (wire-on)
      (spread forward 0.5 feed center)
      (nec2c-executable integration-executable)
      (parameterize ([nec2c-wire-engine 'nec4ish])
        (define result (nec2c-measure-impedance))
        (check-equal? (length (nec2c-impedance-result-samples result)) 1)
        (check-true
         (complex?
          (nec2c-feedpoint-sample-impedance
           (first (nec2c-impedance-result-samples result)))))))))

(when integration-executable
  (test-case "NEC2C round trip supports named quadrature feeds and data renderers"
    (reset-model!)
    (model title "Crossed dipoles"
           frequency 299.792458
           impedance 50
           max-length 0.024)
    (wire-on)
    (spread forward 0.5 feed (center "X" 1 0))
    (spread left 0.5 feed (center "Y" 1 90))
    (nec2c-executable integration-executable)

    (define impedance (nec2c-measure-impedance))
    (check-equal? (map nec2c-feedpoint-sample-feed-name
                       (nec2c-impedance-result-samples impedance))
                  '("X" "Y"))
    (check-= (imag-part
              (nec2c-feedpoint-sample-voltage
               (second (nec2c-impedance-result-samples impedance))))
             1.0 1e-6)

    (define sweep (nec2c-vswr-sweep 295 305 #:steps 3))
    (check-equal? (length (nec2c-sweep-result-frequencies sweep)) 3)
    (check-true
     (andmap (lambda (frequency)
               (= (length (nec2c-sweep-frequency-feed-samples frequency)) 2))
             (nec2c-sweep-result-frequencies sweep)))
    (check-equal? (nec2c-sweep-result-reference-impedance sweep) 50)
    (check-not-false (pair? (vswr-sweep-renderers sweep)))
    (check-not-false (pair? (return-loss-sweep-renderers sweep)))
    (check-not-false (pair? (impedance-sweep-renderers sweep)))
    (check-not-false (pair? (smith-chart-renderers sweep)))

    (define targeted (nec2c-vswr-frequencies '(295 305 300 305)))
    (check-equal?
     (map nec2c-sweep-frequency-frequency-mhz
          (nec2c-sweep-result-frequencies targeted))
     '(295 305 300))
    (check-true
     (andmap
      (lambda (frequency)
        (= (length (nec2c-sweep-frequency-feed-samples frequency)) 2))
      (nec2c-sweep-result-frequencies targeted)))

    (define azimuth (nec2c-azimuth-pattern #:step 30))
    (check-equal? (length (nec2c-pattern-samples azimuth)) 13)
    (check-not-false (pair? (radiation-cut-renderers azimuth)))

    (define elevation (nec2c-elevation-pattern #:step 30))
    (check-equal? (length (nec2c-pattern-samples elevation)) 13)
    (check-not-false (pair? (radiation-cut-renderers elevation)))

    (define grid
      (nec2c-radiation-grid #:theta-step 90 #:phi-step 90))
    (check-equal? (length (nec2c-pattern-grid-samples grid)) 12)
    (define diagnostics (nec2c-pattern-grid-diagnostics grid))
    (check-true (nec2c-diagnostics? diagnostics))
    (check-true (pair? (nec2c-diagnostics-segments diagnostics)))
    (check-true (pair? (nec2c-diagnostics-feedpoints diagnostics)))
    (check-not-false
     (andmap nec2c-segment-sample-charge-density
             (nec2c-diagnostics-segments diagnostics)))
    (check-true (nec2c-power-budget?
                 (nec2c-diagnostics-power-budget diagnostics)))
    (check-= (nec2c-power-budget-efficiency-percent
              (nec2c-diagnostics-power-budget diagnostics))
             100 1e-6)
    (define standalone-diagnostics (nec2c-segment-diagnostics))
    (check-equal? (length (nec2c-diagnostics-segments standalone-diagnostics))
                  (length (nec2c-diagnostics-segments diagnostics)))
    (define near-fields
      (nec2c-near-field-planes
       #:planes (list (near-field-section #:plane 'xz #:samples '(5 7)))))
    (check-equal? (length (nec2c-near-field-result-sections near-fields)) 1)
    (define near-section (first (nec2c-near-field-result-sections near-fields)))
    (check-eq? (nec2c-near-field-section-normal-axis near-section) 'y)
    (check-equal? (length (nec2c-near-field-section-samples near-section)) 35)
    (check-not-false
     (nec2c-near-field-sample-electric
      (first (nec2c-near-field-section-samples near-section))))
    (check-not-false
     (nec2c-near-field-sample-magnetic
      (first (nec2c-near-field-section-samples near-section))))
    (define zenith
      (for/first ([sample (in-list (nec2c-pattern-grid-samples grid))]
                  #:when (and (= (nec2c-pattern-sample-theta-deg sample) 0)
                              (= (nec2c-pattern-sample-phi-deg sample) 0)))
        sample))
    (check-not-false zenith)
    (check-= (nec2c-pattern-sample-axial-ratio zenith) 1.0 1e-4)
    (check-not-false
     (memq (nec2c-pattern-sample-polarization-sense zenith) '(left right)))
    (check-not-false (pair? (radiation-grid-renderers grid)))
    (check-not-false
     (plot3d-bitmap (radiation-grid-renderers grid)
                    #:width 160 #:height 120))))

(when integration-executable
  (test-case "NEC2C gain sweep combines patterns, matching, and query APIs"
    (reset-model!)
    (model title "Gain-swept dipole"
           frequency 299.792458
           impedance 50
           max-length 0.024)
    (wire-on)
    (spread forward 0.5 feed center)
    (nec2c-executable integration-executable)

    (define result
      (nec2c-gain-sweep 295 305 #:steps 3
                        #:theta-step 90 #:phi-step 90))
    (check-equal? (length (nec2c-gain-sweep-result-samples result)) 3)
    (check-equal? (measurement-frequencies result) '(295.0 300.0 305.0))
    (check-equal? (measurement-ports result) '("feed-1"))
    (check-true (complex? (impedance-at result 300)))
    (check-true (real? (maximum-gain-at-frequency result 300)))
    (check-true (real? (realized-maximum-gain-at-frequency result 300)))
    (check-true (real? (horizon-gain-at-frequency result 300)))
    (check-true (real? (realized-horizon-gain-at-frequency result 300)))
    (check-equal? (length (maximum-gain-direction-at-frequency result 300)) 2)
    (check-true
     (nec2c-pattern-grid? (radiation-pattern-at-frequency result 300)))
    (check-equal? (length (gain-sweep-renderers result)) 4)
    (check-not-false
     (plot-bitmap (gain-sweep-renderers result)
                  #:width 240 #:height 160)))

  (test-case "NEC2C gain sweep combines phased multiple-feed excitation"
    (reset-model!)
    (model frequency 299.792458 max-length 0.024)
    (with-wire (spread forward 0.5 feed (center "X" 1 0)))
    (move up 0.05)
    (with-wire (spread left 0.5 feed (center "Y" 1 90)))
    (nec2c-executable integration-executable)
    (define result
      (nec2c-gain-sweep 300 300 #:steps 1
                        #:theta-step 90 #:phi-step 90))
    (define sample (first (nec2c-gain-sweep-result-samples result)))
    (define active-feeds (nec2c-gain-sweep-sample-active-feeds sample))
    (check-equal? (length active-feeds) 2)
    (check-equal? (measurement-frequencies result) '(300.0))
    (check-equal? (measurement-ports result) '("X" "Y"))
    (check-true (complex? (impedance-at result 300 #:port "X")))
    (check-true (complex? (impedance-at result 300 #:port "Y")))
    (check-= (nec2c-gain-sweep-sample-return-loss-db sample)
             (apply min (map nec2c-active-feed-return-loss-db active-feeds))
             1e-10)
    (check-true
     (<= 0.0 (nec2c-gain-sweep-sample-mismatch-efficiency sample) 1.0))
    (check-true
     (<= (nec2c-gain-sweep-sample-realized-maximum-gain-db sample)
         (nec2c-gain-sweep-sample-maximum-gain-db sample)))
    ;; This is the path used by the easy optimizer; it must not require any
    ;; array-specific measurement boilerplate.
    (define easy-measurements
      (nec2c-metrics 300 #:theta-step 90 #:phi-step 90 #:timeout 10))
    (check-true (real? (metric-value easy-measurements 'realized-gain)))
    (check-true
     (<= 0.0 (metric-value easy-measurements 'circularity) 1.0))
    (check-= (metric-value easy-measurements 'return-loss)
             (apply min (map nec2c-active-feed-return-loss-db active-feeds))
             1e-4)))

(when integration-executable
  (test-case "NEC2C analysis decorates but does not modify an explicit export"
    (reset-model!)
    (model frequency 299.792458 max-length 0.024)
    (wire-on)
    (spread forward 0.5 feed center)
    (nec2c-executable integration-executable)
    (define directory
      (make-temporary-file "antenna-turtle-explicit-nec~a" 'directory
                           (current-directory)))
    (define base-path (build-path directory "dipole.nec"))
    (export-nec2c base-path)
    (define original (file->bytes base-path))
    (define result (nec2c-measure-impedance #:keep-artifacts? #t))
    (define artifacts
      (nec2c-run-info-artifacts (nec2c-impedance-result-run result)))
    (check-equal? (simple-form-path (nec2c-artifacts-model-path artifacts))
                  (simple-form-path base-path))
    (check-true (file-exists? (nec2c-artifacts-input-path artifacts)))
    (check-equal? (file->bytes base-path) original)
    (delete-directory/files
     (path-only (nec2c-artifacts-input-path artifacts)))
    (delete-directory/files directory)))

(when integration-executable
  (test-case "NEC2C grounded analysis uses the upper hemisphere"
    (reset-model!)
    (model title "Elevated dipole over perfect ground"
           frequency 299.792458
           ground perfect
           height 1/4
           max-length 0.024)
    (wire-on)
    (spread forward 0.5 feed center)
    (nec2c-executable integration-executable)

    (check-equal?
     (length (nec2c-impedance-result-samples (nec2c-measure-impedance)))
     1)
    (model-ground 'real)
    (check-equal?
     (length (nec2c-impedance-result-samples (nec2c-measure-impedance)))
     1)
    (model-ground 'perfect)
    (define azimuth (nec2c-azimuth-pattern #:step 90))
    (check-equal? (length (nec2c-pattern-samples azimuth)) 5)
    (check-exn #rx"nonnegative elevation"
               (lambda ()
                 (nec2c-azimuth-pattern #:elevation -10 #:step 90)))

    (define elevation (nec2c-elevation-pattern #:step 30))
    (check-equal? (length (nec2c-pattern-samples elevation)) 7)
    (check-equal?
     (map nec2c-pattern-sample-elevation-deg
          (nec2c-pattern-samples elevation))
     '(0.0 30.0 60.0 90.0 60.0 30.0 0.0))
    (check-equal?
     (map nec2c-pattern-sample-azimuth-deg
          (nec2c-pattern-samples elevation))
     '(0.0 0.0 0.0 0.0 180.0 180.0 180.0))
    (check-not-false (pair? (radiation-cut-renderers elevation)))

    (define grid (nec2c-radiation-grid #:theta-step 90 #:phi-step 90))
    (check-equal? (nec2c-pattern-grid-theta-values grid) '(0 90))
    (check-equal? (length (nec2c-pattern-grid-samples grid)) 8)
    (check-not-false
     (plot3d-bitmap (radiation-grid-renderers grid)
                    #:width 160 #:height 120))))
