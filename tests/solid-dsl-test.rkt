#lang racket

(require rackunit
         (prefix-in m: manifold)
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/openems-material.rkt")

(define (m-point->list point)
  (list (m:point3-x point) (m:point3-y point) (m:point3-z point)))

(define (point->list point)
  (list (point3-x point) (point3-y point) (point3-z point)))

(define (body-bounds body)
  (define-values (minimum maximum) (m:solid-bounds (solid-body-solid body)))
  (values (m-point->list minimum) (m-point->list maximum)))

(define (check-point~= actual expected [epsilon 1e-12])
  (for ([actual-coordinate (in-list actual)]
        [expected-coordinate (in-list expected)])
    (check-= actual-coordinate expected-coordinate epsilon)))

(test-case "pcb-stack places a scaled substrate and ground and advances locally"
  (reset-model!)
  (define evaluations 0)
  (define substrate
    (with-scale millimeters
      (move forward 10 up 3)
      (turn-x 90)
      (pcb-stack copper matte-pla
                 size (begin
                        (set! evaluations (add1 evaluations))
                        (list 80 20 1.6)))))
  (check-equal? evaluations 1)
  (check-equal? (model-bodies) (list substrate))
  (check-equal? (solid-body-material substrate) matte-pla)
  (define-values (minimum maximum) (body-bounds substrate))
  (check-point~= minimum '(-0.030 -0.0016 -0.007))
  (check-point~= maximum '(0.050 0 0.013))
  (check-equal? (length (model-sheets)) 1)
  (define ground (first (model-sheets)))
  (check-equal? (planar-sheet-material ground) copper)
  (check-equal? (length (planar-sheet-points ground)) 4)
  (for ([point (in-list (planar-sheet-points ground))])
    (check-= (point3-y point) 0 1e-12)
    (check-= (abs (- (point3-x point) 0.010)) 0.040 1e-12)
    (check-= (abs (- (point3-z point) 0.003)) 0.010 1e-12))
  (check-point~= (point->list (current-position)) '(0.010 -0.0016 0.003))
  (clear-bodies))

(test-case "with-traces sweeps orthogonal and arbitrary planar paths"
  (reset-model!)
  (define orthogonal
    (with-material copper
      (with-traces 3
        thickness 0.035
        (move forward 10)
        (turn left 90)
        (move forward 10))))
  (check-true (regexp-match? #rx"^trace" (symbol->string (planar-sheet-name orthogonal))))
  (check-false (symbol-interned? (planar-sheet-name orthogonal)))
  (check-equal? (planar-sheet-mesh-edges orthogonal) 'metal)
  (check-= (planar-sheet-trace-width orthogonal) 3 1e-12)
  (check-equal? (length (planar-sheet-boundaries orthogonal)) 1)

  (move right 20)
  (define diagonal
    (with-traces 2
      name diagonal
      mesh-edges exact
      (move forward 5)
      (turn left 45)
      (move forward 5)))
  (check-equal? (planar-sheet-name diagonal) 'diagonal)
  (check-equal? (planar-sheet-mesh-edges diagonal) 'exact)
  (check-true (> (length (planar-sheet-points diagonal)) 4))
  (check-true (> (length (planar-sheet-polygons diagonal)) 1))
  (check-true
   (andmap (lambda (polygon) (= (length polygon) 3))
           (planar-sheet-polygons diagonal)))
  (clear-bodies))

(test-case "reflect mirrors trace outlines and keeps their material and settings"
  (reset-model!)
  (define calls 0)
  (define original
    (with-scale millimeters
      (move left 12 up 2)
      (reflect left
        (set! calls (add1 calls))
        (move left 5.5)
        (with-traces 10 name arm material copper thickness 0.05 mesh-edges exact
          (move forward 30)
          (move left 12)))))
  (check-equal? calls 1)
  (check-equal? (length (model-sheets)) 2)
  (define mirrored (second (model-sheets)))
  (check-eq? original (first (model-sheets)))
  (check-not-equal? (planar-sheet-name original) (planar-sheet-name mirrored))
  (check-equal? (planar-sheet-material mirrored) copper)
  (check-equal? (planar-sheet-thickness mirrored) (planar-sheet-thickness original))
  (check-equal? (planar-sheet-mesh-edges mirrored) 'exact)
  (check-equal? (planar-sheet-trace-width mirrored) (planar-sheet-trace-width original))
  (for ([point (in-list (reverse (planar-sheet-points original)))]
        [copy (in-list (planar-sheet-points mirrored))])
    (check-point~= (point->list copy)
                   (list (point3-x point) (- 0.024 (point3-y point)) (point3-z point))))
  (check-point~= (point->list (current-position)) '(0.030 0.0295 0.002))
  (clear-bodies))

(test-case "reflect registers a symmetric trace only once"
  (reset-model!)
  (reflect left (with-traces 2 (move forward 5)))
  (check-equal? (length (model-sheets)) 1)
  (clear-bodies))

(test-case "with-traces closes loops and rejects branching and off-plane motion"
  (reset-model!)
  (define loop-trace
    (with-traces 1
      (move forward 4)
      (turn left 90)
      (move forward 4)
      (turn left 90)
      (move forward 4)
      (turn left 90)
      (move forward 4)))
  (check-equal? (length (planar-sheet-boundaries loop-trace)) 2)
  (clear-bodies)
  (check-exn #rx"branch or discontinue"
             (lambda ()
               (with-traces 1
                 (from-here (move forward 1)))))
  (check-exn #rx"left the trace plane"
             (lambda ()
               (with-traces 1 (move up 1))))
  (clear-bodies))

(test-case "closed-trace fill matches the mitered or beveled outline"
  (define-syntax-rule (draw-ring style angle)
    (with-traces 1
      join style
      (move forward 4)
      (turn left angle)
      (move forward 4)
      (turn left angle)
      (move forward 4)
      (turn left angle)
      (move forward 4)))
  (define (area polygon)
    (/ (abs (for/sum ([a (in-list polygon)]
                     [b (in-list (append (rest polygon) (list (first polygon))))])
              (- (* (point3-x a) (point3-y b))
                 (* (point3-x b) (point3-y a)))))
       2))
  (for* ([join (in-list '(miter bevel))]
         [angle (in-list '(90 -90))])
    (reset-model!)
    (define ring (if (eq? join 'miter) (draw-ring miter angle) (draw-ring bevel angle)))
    (define polygons (planar-sheet-polygons ring))
    (define areas (sort (map area (planar-sheet-boundaries ring)) <))
    (define expected-area (if (eq? join 'miter) 16 15.5))
    (check-= (- (second areas) (first areas)) expected-area 1e-12)
    (check-= (apply + (map area polygons)) expected-area 1e-12)
    (check-equal? (sort (map length polygons) <)
                  (if (eq? join 'miter) '(4 4 4 4) '(3 3 3 3 4 4 4 4))))
  (clear-bodies))

(test-case "with-traces accepts every axial plane and rejects an oblique plane"
  (reset-model!)
  (turn up 90)
  (define vertical
    (with-traces 1
      (move forward 4)
      (turn left 90)
      (move forward 2)))
  (check-= (abs (point3-x (planar-sheet-normal vertical))) 1 1e-12)
  (clear-bodies)
  (reset-model!)
  (turn up 17)
  (check-exn #rx"align with the global XY, XZ, or YZ plane"
             (lambda ()
               (with-traces 1 (move forward 2))))
  (clear-bodies))

(test-case "solid model names are optional and allocated uniquely"
  (reset-model!)
  (define first-sheet (sheet rect size '(2 1)))
  (define second-sheet (sheet rect size '(2 1)))
  (define first-body (cuboid size '(1 1 1)))
  (define second-body
    (cuboid size '(1 1 1) material aluminum metal-thickness 0.1))
  (define explicitly-generated
    (cuboid name (gensym 'custom-body) size '(1 1 1)))
  (define element
    (lumped-element up resistance 50 gap 1 size '(1 1)))
  (check-not-equal? (planar-sheet-name first-sheet)
                    (planar-sheet-name second-sheet))
  (check-false (symbol-interned? (planar-sheet-name first-sheet)))
  (check-not-equal? (solid-body-name first-body)
                    (solid-body-name second-body))
  (check-false (symbol-interned? (solid-body-name first-body)))
  (check-equal? (solid-body-material second-body) aluminum)
  (check-= (solid-body-metal-thickness second-body) 0.1 1e-12)
  (check-false (symbol-interned? (solid-body-name explicitly-generated)))
  (check-true
   (regexp-match? #rx"^custom-body"
                  (symbol->string (solid-body-name explicitly-generated))))
  (check-false (symbol-interned? (lumped-component-name element)))
  (clear-bodies))

(test-case "electric dipole sources use the turtle frame without geometry"
  (reset-model!)
  (move forward 2)
  (turn left 90)
  (define source
    (electric-dipole-source forward
      name ideal-dipole length 0.2 amplitude 3 anchor start))
  (check-equal? (impressed-source-name source) 'ideal-dipole)
  (check-equal? (impressed-source-kind source) 'electric-dipole)
  (check-= (impressed-source-amplitude source) 3 1e-12)
  (check-point~= (point->list (impressed-source-start source)) '(2 0 0))
  (check-point~= (point->list (impressed-source-stop source)) '(2 0.2 0))
  (check-equal? (model-sources) (list source))
  (check-exn #rx"must be unique"
             (lambda ()
               (electric-dipole-source up name ideal-dipole length 0.1)))
  (clear-bodies)
  (check-equal? (model-sources) '()))

(test-case "legacy positional solid names report the named-pair migration"
  (check-exn #rx"positional names are not supported; use name VALUE"
             (lambda ()
               (expand #'(cuboid legacy size '(1 1 1)))))
  (check-exn #rx"positional names are not supported; use name VALUE"
             (lambda ()
               (expand #'(with-body legacy (cuboid size '(1 1 1)))))))

(test-case "with-traces cannot be mixed with active wire construction"
  (reset-model!)
  (check-exn #rx"wire construction is active"
             (lambda ()
               (with-wire
                 (with-traces 1 (move forward 2)))))
  (clear-wires)
  (clear-bodies))

(test-case "with-scale scales raw Manifold bodies around their selected anchor"
  (reset-model!)
  (define source (m:cube 2 4 6 #:center? #t))
  (define placed
    (with-scale 0.001
      (body name block geometry source anchor center precedence 12)))
  (define-values (minimum maximum) (body-bounds placed))
  (check-point~= minimum '(-0.001 -0.002 -0.003))
  (check-point~= maximum '(0.001 0.002 0.003))
  (check-equal? (solid-body-priority placed) 12)
  (m:solid-close! source)
  (clear-bodies))

(test-case "rectangle anchors place the chosen edge in the turtle frame"
  (reset-model!)
  (define (extents sheet)
    (define points (planar-sheet-points sheet))
    (append-map (lambda (coordinate)
                  (define values (map coordinate points))
                  (list (apply min values) (apply max values)))
                (list point3-x point3-y point3-z)))
  (with-scale millimeters
    (for ([entry (in-list '((center    -5  5 -2  2)
                            (forward -10  0 -2  2)
                            (forwards -10 0 -2  2)
                            (front   -10  0 -2  2)
                            (back      0 10 -2  2)
                            (backward  0 10 -2  2)
                            (backwards 0 10 -2  2)
                            (rear      0 10 -2  2)
                            (left     -5  5 -4  0)
                            (right    -5  5  0  4)))])
      (define anchor (first entry))
      (define rect (sheet rect size '(10 4) anchor (values anchor)))
      (check-point~= (extents rect) (map (lambda (n) (/ n 1000)) (append (rest entry) '(0 0)))))
    (move up 2)
    (turn left 90)
    (define rotated (sheet rect length 10 width 4 anchor back))
    (check-point~= (extents rotated) '(-0.002 0.002 0 0.01 0.002 0.002))
    (check-point~= (point->list (current-position)) '(0 0 0.002))
    (check-exn #rx"sheet: contract violation"
               (lambda () (sheet rect size '(10 4) anchor top))))
  (clear-bodies))

(test-case "cuboid anchors use turtle-relative bounding-box faces"
  (reset-model!)
  (define centered (cuboid name centered size '(4 2 6)))
  (define-values (center-min center-max) (body-bounds centered))
  (check-point~= center-min '(-2 -1 -3))
  (check-point~= center-max '(2 1 3))
  (check-equal? (solid-body-priority centered) 20)
  (clear-bodies)

  (define cornered
    (cuboid name cornered
      length 4 width 2 height 6
      anchor '(bottom left)))
  (define-values (corner-min corner-max) (body-bounds cornered))
  (check-point~= corner-min '(-2 -2 0))
  (check-point~= corner-max '(2 0 6))
  (clear-bodies))

(test-case "with-body builds one anchored Boolean difference"
  (reset-model!)
  (define shield
    (with-scale millimeters
      (with-body name shield
        material aluminum
        precedence 100
        metal-thickness 2
        anchor bottom
        (difference
          (cuboid size '(20 10 12) anchor bottom)
          (from-here
            (move up 2)
            (cuboid size '(16 6 10) anchor bottom))))))
  (check-equal? (length (model-bodies)) 1)
  (check-eq? shield (first (model-bodies)))
  (check-equal? (solid-body-material shield) aluminum)
  (check-equal? (solid-body-priority shield) 100)
  (check-= (solid-body-metal-thickness shield) 0.002 1e-15)
  (define-values (minimum maximum) (body-bounds shield))
  (check-point~= minimum '(-0.01 -0.005 0) 1e-10)
  (check-point~= maximum '(0.01 0.005 0.012) 1e-10)
  (check-= (m:solid-volume (solid-body-solid shield)) 1.44e-6 1e-12)
  (clear-bodies))

(test-case "with-body surface form is an explicit PEC boundary representation"
  (reset-model!)
  (define notice (open-output-string))
  (define boundary
    (parameterize ([current-output-port notice])
      (with-material copper
        (with-body name cavity form surface
          (difference
            (cuboid size '(20 10 12))
            (cuboid size '(16 6 10)))))))
  (check-equal? (em-material-kind (solid-body-material boundary)) 'pec)
  (check-equal? (solid-body-form boundary) 'surface)
  (check-equal? (solid-body-material-source boundary)
                'forced-by-surface-form)
  (check-regexp-match #rx"form surface; modeling its boundary as PEC"
                      (get-output-string notice))
  (clear-bodies)

  (define explicit-pec
    (with-body name explicit-pec form surface material pec
      (cuboid size '(2 2 2))))
  (check-equal? (solid-body-form explicit-pec) 'surface)
  (check-equal? (solid-body-material-source explicit-pec)
                'explicit-or-context)
  (clear-bodies)

  (check-exn #rx"surface-form bodies must use PEC"
             (lambda ()
               (with-body form surface material copper
                 (cuboid size '(2 2 2)))))
  (clear-bodies))

(test-case "with-body supports union, intersection, hull, and turtle placement"
  (reset-model!)
  (define start (here))
  (define joined
    (with-body name joined
      anchor origin
      ;; Top-level primitives are implicitly unioned.
      (cuboid size '(2 2 2))
      (from-here
        (move forward 2)
        (cuboid size '(2 2 2)))))
  (check-equal? (here) start)
  (define-values (joined-min joined-max) (body-bounds joined))
  (check-point~= joined-min '(-1 -1 -1))
  (check-point~= joined-max '(3 1 1))
  (check-= (m:solid-volume (solid-body-solid joined)) 16 1e-10)

  (move left 10)
  (define overlap
    (with-body name overlap
      anchor origin
      (intersect
        (cuboid size '(2 2 2))
        (from-here
          (move forward 1)
          (cuboid size '(2 2 2))))))
  (check-= (m:solid-volume (solid-body-solid overlap)) 4 1e-10)

  (move left 10)
  (define bridged
    (with-body name bridged
      anchor origin
      (hull
        (sphere diameter 2 segments 16)
        (from-here
          (move forward 4)
          (sphere diameter 2 segments 16)))))
  (define-values (bridged-min bridged-max) (body-bounds bridged))
  (check-= (first bridged-min) -1 1e-10)
  (check-= (first bridged-max) 5 1e-10)
  (clear-bodies))

(test-case "mark-surface retains authored CSG surfaces with body placement"
  (reset-model!)
  (move forward 7)
  (define shell
    (with-body name marked-shell form surface anchor center
      (difference
       (mark-surface exterior
         (cuboid size '(10 8 20)))
       (cuboid size '(8 6 20)))))
  (check-equal? (length (solid-body-surface-marks shell)) 1)
  (define mark (first (solid-body-surface-marks shell)))
  (check-equal? (solid-surface-mark-name mark) 'exterior)
  (define-values (minimum maximum)
    (m:solid-bounds (solid-surface-mark-solid mark)))
  (check-point~= (m-point->list minimum) '(2 -4 -10))
  (check-point~= (m-point->list maximum) '(12 4 10))
  (clear-bodies)
  (check-true (m:solid-closed? (solid-surface-mark-solid mark))))

(test-case "scale uniformly transforms a CSG expression around the turtle"
  (reset-model!)
  (define scaled
    (with-body name scaled
      anchor origin
      (scale 2
        (cuboid size '(2 4 6)))))
  (define-values (minimum maximum) (body-bounds scaled))
  (check-point~= minimum '(-2 -4 -6))
  (check-point~= maximum '(2 4 6))
  ;; The existing one-argument stateful scale remains available in a body.
  (move left 20)
  (define state-scaled
    (with-body name state-scaled
      anchor origin
      (scale 2)
      (cuboid size '(2 2 2))))
  (define-values (state-min state-max) (body-bounds state-scaled))
  (check-point~= state-min '(-2 18 -2))
  (check-point~= state-max '(2 22 2))
  (clear-bodies))

(test-case "material context and concise dielectric construction set precedence"
  (reset-model!)
  (define substrate (dielectric name foam er 1.15))
  (define placed
    (with-material substrate
      (cuboid name substrate size '(2 3 0.5) anchor bottom)))
  (check-equal? (solid-body-material placed) substrate)
  (check-equal? (solid-body-priority placed) 10)
  (define-values (minimum maximum) (body-bounds placed))
  (check-point~= minimum '(-1 -1.5 0))
  (check-point~= maximum '(1 1.5 0.5))
  (clear-bodies))

(test-case "lossy dielectrics and finite conductors preserve physical intent"
  (reset-model!)
  (define fr4
    (dielectric name fr4 er 4.4 loss-tangent 0.02 loss-frequency 435))
  (check-equal? (material-loss-value (em-material-loss-spec fr4)) 0.02)
  (check-equal? (material-loss-reference-frequency
                 (em-material-loss-spec fr4))
                435)
  (define custom-metal
    (conductor name plated-metal conductivity 2.4e7))
  (define placed
    (with-scale 0.001
      (cuboid name shield size '(20 10 2) material custom-metal
              metal-thickness 0.5)))
  (check-equal? (em-material-kind (solid-body-material placed)) 'conductor)
  (check-= (solid-body-metal-thickness placed) 0.0005 1e-15)
  (define trace
    (with-scale 0.001
      (sheet rect name trace size '(10 1) material copper thickness 0.035)))
  (check-= (planar-sheet-thickness trace) 0.000035 1e-15)
  (clear-bodies))

(test-case "compact dielectric loss models validate and remain inspectable"
  (define narrow-material
    (dielectric name narrow-board er 4.4 loss (narrow 0.015 1000)))
  (check-equal? (material-loss-kind (em-material-loss-spec narrow-material))
                'narrow)
  (check-equal? (material-loss-reference-frequency
                 (em-material-loss-spec narrow-material))
                1000)
  (define broad-material
    (dielectric name broad-board er 4.4 loss (broad 0.015 200 2000 at 1000)))
  (define broad-range
    (material-loss-reference-frequency (em-material-loss-spec broad-material)))
  (check-equal? (material-loss-kind (em-material-loss-spec broad-material))
                'broad)
  (check-equal? (broadband-loss-range-lower-frequency broad-range) 200)
  (check-equal? (broadband-loss-range-upper-frequency broad-range) 2000)
  (check-equal? (broadband-loss-range-reference-frequency broad-range) 1000)
  (define relaxed-material
    (dielectric name measured-board er 3.7
                loss (relax (0.42 8e-11) (0.18 1.7e-10))))
  (check-equal? (length (material-loss-value
                         (em-material-loss-spec relaxed-material)))
                2)
  (define derived (model-dielectric fr4))
  (define derived-range
    (material-loss-reference-frequency (em-material-loss-spec derived)))
  (check-equal? (broadband-loss-range-model-factor derived-range) 2)
  (define-values (derived-lower derived-upper)
    (dielectric-broadband-range-mhz derived 440))
  (check-equal? (list derived-lower derived-upper) '(220 880))
  (check-= (dielectric-effective-loss-tangent broad-material 1000 1000)
           0.015 1e-12)
  (check-true
   (> (dielectric-maximum-relative-permittivity broad-material 1000) 4.4))
  (check-exn #rx"greater than 1" (lambda () (model-dielectric fr4 1)))
  (check-exn #rx"lower frequency must be less"
             (lambda ()
               (dielectric name bad er 4 loss (broad 0.01 1000 100)))))

(test-case "catalog substrates and copper make ordinary PCB geometry concise"
  (reset-model!)
  (define-values (substrate ground trace)
    (with-scale millimeters
      (define substrate
        (with-material fr4
          (cuboid size '(80 50 1.6) anchor bottom)))
      (define ground
        (with-material copper
          (sheet rect size '(80 50))))
      (move up 1.6)
      (define trace
        (with-material copper
          (with-traces 3 (move forward 20))))
      (values substrate ground trace)))
  (check-equal? (solid-body-material substrate) fr4)
  (check-equal? (solid-body-priority substrate) 10)
  (for ([placed (in-list (list ground trace))])
    (check-equal? (planar-sheet-material placed) copper)
    (check-equal? (planar-sheet-priority placed) 20)
    (check-equal? (planar-sheet-mesh-edges placed) 'metal)
    (check-= (planar-sheet-thickness placed) 35e-6 1e-15))
  (check-equal? (em-material-relative-permittivity air) 1.0)
  (check-equal? teflon ptfe)
  (check-equal? (em-material-name rogers-4003c) 'rogers-4003c)

  ;; Catalog foil is an absolute material property, not a model-space length.
  (reset-model!)
  (define doubled
    (with-scale (* 2 millimeters)
      (sheet rect size '(10 2) material copper)))
  (check-= (planar-sheet-thickness doubled) 35e-6 1e-15)
  (define xs (map point3-x (planar-sheet-points doubled)))
  (check-= (- (apply max xs) (apply min xs)) 0.02 1e-15)

  ;; Explicit geometry still follows the active unit scale and overrides the
  ;; catalog default; exact meshing remains available when requested.
  (define explicit
    (with-scale millimeters
      (sheet rect size '(10 2) material copper
             thickness 0.070 mesh-edges exact)))
  (check-= (planar-sheet-thickness explicit) 70e-6 1e-15)
  (check-equal? (planar-sheet-mesh-edges explicit) 'exact)

  (define custom-foil
    (conductor name custom-foil conductivity 1e7 sheet-thickness 12e-6))
  (check-= (em-material-thickness custom-foil) 12e-6 1e-18)
  (clear-bodies))

(test-case "solid cylinders and spheres follow the turtle up axis"
  (reset-model!)
  (define cylinder-body
    (cylinder name mast length 4 diameter 2 anchor bottom segments 16))
  (define-values (cylinder-min cylinder-max) (body-bounds cylinder-body))
  (check-point~= cylinder-min '(-1 -1 0) 1e-10)
  (check-point~= cylinder-max '(1 1 4) 1e-10)
  (clear-bodies)

  (move forward 5)
  (define sphere-body (sphere name marker diameter 2))
  (define-values (sphere-min sphere-max) (body-bounds sphere-body))
  (check-point~= sphere-min '(4 -1 -1) 1e-10)
  (check-point~= sphere-max '(6 1 1) 1e-10)
  (clear-bodies))

(test-case "capsule start and end anchors are cylindrical endpoint centers"
  (reset-model!)
  (define first-capsule
    (capsule name first length 4 diameter 2 anchor start segments 16))
  (define-values (first-min first-max) (body-bounds first-capsule))
  (check-= (third first-min) -1 1e-10)
  (check-= (third first-max) 5 1e-10)

  (move up 4)
  (define second-capsule
    (capsule name second length 3 radius 1 anchor start segments 16))
  (define-values (second-min second-max) (body-bounds second-capsule))
  (check-= (third second-min) 3 1e-10)
  (check-= (third second-max) 8 1e-10)
  (clear-bodies))

(test-case "rect sheets and explicit ports scale while automatic ports do not"
  (reset-model!)
  ;; A sheet material's physical thickness is part of the scaled geometry.
  (define copper
    (conducting-sheet-material
     #:name 'copper #:conductivity 5.8e7 #:thickness 0.035))
  (define-values (placed-sheet explicit-port automatic-port)
    (with-scale 0.001
      (values
       (sheet rect name ground size '(20 10) material copper mesh-edges metal)
       (port up name explicit size '(4 6) gap 2 precedence 15)
       (port forward name automatic))))
  (define points (map point->list (planar-sheet-points placed-sheet)))
  (check-point~= (first points) '(-0.01 -0.005 0))
  (check-point~= (third points) '(0.01 0.005 0))
  (check-= (em-material-thickness (planar-sheet-material placed-sheet))
           0.000035 1e-15)
  (check-= (lumped-port-gap explicit-port) 0.002 1e-15)
  (check-= (lumped-port-width explicit-port) 0.004 1e-15)
  (check-= (lumped-port-depth explicit-port) 0.006 1e-15)
  (check-equal? (lumped-port-priority explicit-port) 15)
  (check-equal? (lumped-port-gap automatic-port) (/ (model-wavelength) 1000))
  (check-equal? (lumped-port-width automatic-port) (/ (model-wavelength) 1000))
  (check-equal? (lumped-port-depth automatic-port) (/ (model-wavelength) 1000))
  (clear-bodies))

(test-case "transmission-line ports fit the local conductors and preserve the turtle path"
  (reset-model!)
  (with-scale millimeters
    (with-tapered-pair 14 4.49 4.4 4.4 spacing 1.6
      (port name feed)
      (move forward 60))
    (with-broadside-pair 4.4 spacing 1.6
      (move forward 9.5)
      (port name near-end)
      (move forward 0.5)))
  (check-point~= (point->list (current-position)) '(0.07 0 0))
  (check-equal? (length (model-sheets)) 4)
  (define feed (first (model-ports)))
  (check-equal? (lumped-port-name feed) 'feed)
  (check-point~= (point->list (lumped-port-start feed)) '(0.0008 0 -0.0016))
  (check-point~= (point->list (lumped-port-stop feed)) '(0.0008 0 0))
  (check-= (lumped-port-width feed) 0.0016 1e-12)
  (check-= (lumped-port-depth feed) 0.0044876 1e-12)
  (define near-end (second (model-ports)))
  (check-= (point3-x (lumped-port-center near-end)) 0.0695 1e-12)
  (check-= (lumped-port-width near-end) 0.001 1e-12)
  (check-= (lumped-port-depth near-end) 0.0044 1e-12)
  (for ([taper (in-list (take (model-sheets) 2))]
        [lead (in-list (drop (model-sheets) 2))])
    (define (at-joint sheet)
      (sort (for/list ([p (in-list (planar-sheet-points sheet))]
                      #:when (< (abs (- (point3-x p) 0.06)) 1e-12))
              (point3-y p)) <))
    (check-equal? (length (at-joint taper)) 2)
    (check-point~= (at-joint taper) (at-joint lead)))
  (clear-bodies))

(test-case "PCB stack, coupled-line and edge-coupled ports connect the specified terminals"
  (reset-model!)
  (with-scale millimeters
    (pcb-stack copper matte-pla size (list 100 80 1.6))
    (with-microstrip 4.49
      (port name launch)
      (move forward 10))
    (with-coupled-lines 2 3 1
      (port name right-feed conductor right)
      (move forward 10)
      (port name left-feed conductor left))
    (with-differential-pair 2 1
      (move forward 5)
      (port name differential impedance 100)
      (move forward 5)))
  (define ports (model-ports))
  (check-equal? (map lumped-port-name ports)
                '(launch right-feed left-feed differential))
  (for ([p (in-list (take ports 3))]
        [y '(0 -0.002 0.0015)]
        [along '(0 0.0016 0.0016)]
        [across '(0.00449 0.003 0.002)])
    (check-= (lumped-port-width p) along 1e-12)
    (check-= (lumped-port-depth p) across 1e-12)
    (check-= (point3-y (lumped-port-center p)) y 1e-12)
    (check-= (point3-z (lumped-port-start p)) 0 1e-12)
    (check-= (point3-z (lumped-port-stop p)) 0.0016 1e-12))
  (define differential (last ports))
  (check-point~= (point->list (lumped-port-start differential)) '(0.025 -0.0005 0.0016))
  (check-point~= (point->list (lumped-port-stop differential)) '(0.025 0.0005 0.0016))
  (check-equal? (lumped-port-impedance differential) 100)
  (check-exn #rx"direction is required" (lambda () (port name outside)))
  (clear-bodies))

(test-case "microstrip port offsets point inward and must fit before a bend"
  (reset-model!)
  (with-scale millimeters
    (with-microstrip 4.5 spacing 1.6
      (port name input)
      (move forward 26)
      (port name output length 10)))
  (define input (first (model-ports)))
  (define output (second (model-ports)))
  (for ([port (in-list (list input output))]
        [distance '(0.005 0.010)]
        [reference-x '(0.005 0.016)]
        [feed-x '(0 0.026)])
    (check-true (microstrip-port? port))
    (check-= (microstrip-port-reference-offset port) distance 1e-12)
    (check-= (point3-x (lumped-port-center port)) reference-x 1e-12)
    (check-= (point3-x (port-feed-center port)) feed-x 1e-12))
  (reset-model!)
  ;; The default is 5 mm even when the model's drawing unit is meters.
  (with-scale meters
    (with-microstrip 0.0045 spacing 0.0016
      (port name feed)
      (move forward 0.026)))
  (check-= (microstrip-port-reference-offset (first (model-ports))) 0.005 1e-12)
  (reset-model!)
  (with-scale millimeters
    (check-exn #rx"straight section longer"
               (lambda ()
                 (with-microstrip 4.5 spacing 1.6
                   (port name feed)
                   (move forward 5)
                   (turn left 90)
                   (move forward 10))))
    (check-exn #rx"must be at a line endpoint"
               (lambda ()
                 (with-microstrip 4.5 spacing 1.6
                   (move forward 8)
                   (port name feed)
                   (move forward 8))))
    (check-exn #rx"positive finite length"
               (lambda ()
                 (with-microstrip 4.5 spacing 1.6
                   (port name feed length 0)
                   (move forward 26)))))
  (check-equal? (model-ports) '())
  (clear-bodies))

(test-case "broadside short spans the final section at the registered endpoint"
  (reset-model!)
  (with-scale millimeters
    (with-broadside-pair 3.66 spacing 1.6
      (port name feed)
      (move forward 12)
      (turn left 90)
      (move forward 5)
      (terminate-line short)))
  (check-equal? (length (model-ports)) 1)
  (check-equal? (length (model-sheets)) 3)
  (define bridge (last (model-sheets)))
  (check-equal? (planar-sheet-mesh-edges bridge) 'exact)
  (for ([point (in-list (planar-sheet-points bridge))]
        [expected (in-list '((0.01383 0.005 -0.0016) (0.01017 0.005 -0.0016)
                             (0.01017 0.005 0) (0.01383 0.005 0)))])
    (check-point~= (point->list point) expected))
  (validate-solid-scene!))

(test-case "microstrip short bridges the top trace to the existing ground"
  (reset-model!)
  (with-material copper
    (with-scale millimeters
      (pcb-stack copper matte-pla size '(60 25 1.6))
      (with-microstrip 4.5
        (port name feed)
        (move forward 24)
        (terminate-line short))))
  (check-equal? (length (model-sheets)) 3)
  (check-equal? (length (model-ports)) 1)
  (check-equal? (model-components) '())
  (define bridge (last (model-sheets)))
  (check-true (short-planar-sheet? bridge))
  (check-equal? (planar-sheet-material bridge) pec)
  (check-equal? (planar-sheet-mesh-edges bridge) 'exact)
  (for ([point (in-list (planar-sheet-points bridge))]
        [expected (in-list '((0.024 -0.00225 0) (0.024 0.00225 0)
                             (0.024 0.00225 0.0016) (0.024 -0.00225 0.0016)))])
    (check-point~= (point->list point) expected))
  (validate-solid-scene!))

(test-case "a z0 termination uses the endpoint port geometry and the model impedance"
  (reset-model!)
  (model impedance 75)
  (with-scale millimeters
    (pcb-stack copper matte-pla size '(30 20 1.6))
    (with-microstrip 4
      (port name feed)
      (move back 10)
      (terminate-line z0)))
  (check-equal? (map lumped-port-name (model-ports)) '(feed))
  (define load (first (model-components)))
  (check-true (line-termination? load))
  (check-equal? (lumped-component-resistance load) 75)
  (check-point~= (point->list (lumped-component-center load)) '(-0.0092 0 0.0008))
  (check-point~= (point->list (lumped-component-direction load)) '(0 0 1))
  (check-= (lumped-component-gap load) 0.0016 1e-12)
  (check-= (lumped-component-width load) 0.0016 1e-12)
  (check-= (lumped-component-depth load) 0.004 1e-12)
  (validate-solid-scene!)
  (reset-model!)
  (with-scale millimeters
    (with-differential-pair 2 1
      (move forward 10)
      (terminate-line z0)))
  (define differential-load (first (model-components)))
  (check-point~= (point->list (lumped-component-center differential-load)) '(0.009 0 0))
  (check-= (lumped-component-gap differential-load) 0.001 1e-12)
  (check-= (lumped-component-depth differential-load) 0 1e-12))

(test-case "a concave planar sheet fills the copper without bridging a slot"
  (reset-model!)
  (define outline '((-5 -3) (-1 -3) (-1 1) (1 1) (1 -3) (5 -3) (5 3) (-5 3)))
  (define (cross a b x y)
    (- (* (- (point3-x b) (point3-x a)) (- y (point3-y a)))
       (* (- (point3-y b) (point3-y a)) (- x (point3-x a)))))
  (for ([points (in-list (list outline (reverse outline)))])
    (define ground
      (with-scale millimeters
        (sheet name (gensym) material copper points points)))
    (define fill (planar-sheet-polygons ground))
    (check-equal? (map length fill) '(3 3 3 3 3 3))
    (check-equal? (map length (planar-sheet-boundaries ground)) '(8))
    (check-=
     (for/sum ([triangle (in-list fill)])
       (match-define (list a b c) triangle)
       (/ (abs (cross a b (point3-x c) (point3-y c))) 2))
     52e-6 1e-12)
    (define (covered? x y)
      (for/or ([triangle (in-list fill)])
        (match-define (list a b c) triangle)
        (define sides (list (cross a b x y) (cross b c x y) (cross c a x y)))
        (or (andmap (lambda (v) (>= v 0)) sides)
            (andmap (lambda (v) (<= v 0)) sides))))
    (check-false (covered? 0 -0.001))
    (check-true (covered? 0 0.002))))

(test-case "pixelize shares a fixed raster grid across sheets and retains openings"
  (reset-model!)
  (with-scale millimeters
    (move forward 1)
    (pixelize 2
      (with-material copper
        (from-here
          (turn left 45)
          (with-traces 6 name diagonal (move forward 12)))
        (from-here
          (move up 1.6)
          (sheet name triangle points '((0 0) (6 0) (0 6))))
        (with-traces 2 name loop
          (move forward 8)
          (move left 8)
          (move back 8)
          (move right 8))))
    (sheet rect name unsnapped size '(3 3)))
  (define sheets (model-sheets))
  (check-equal? (map planar-sheet-name sheets) '(diagonal triangle loop unsnapped))
  (for* ([sheet (in-list (take sheets 3))]
         [loop (in-list (append (planar-sheet-polygons sheet) (planar-sheet-boundaries sheet)))]
         [point (in-list loop)])
    (define x (/ (- (point3-x point) 0.001) 0.002))
    (define y (/ (point3-y point) 0.002))
    (check-= x (round x) 1e-10)
    (check-= y (round y) 1e-10)
    (check-= (point3-z point) (if (eq? (planar-sheet-name sheet) 'triangle) 0.0016 0) 1e-12))
  (check-equal? (length (planar-sheet-boundaries (third sheets))) 2)
  (check-equal? (planar-sheet-material (first sheets)) copper)
  (check-= (apply min (map point3-x (planar-sheet-points (last sheets)))) -0.0005 1e-12)
  (check-exn #rx"positive finite pitch" (lambda () (pixelize 0 (void)))))

(test-case "endpoint attachments use independent trace paths and the final turtle pose"
  (reset-model!)
  (with-scale millimeters
    (with-broadside-pair 4 spacing 1.6
      (move forward 12)
      (at-line-end
        (check-equal? (length (model-sheets)) 2)
        (from-here
          (move down 1.6)
          (with-traces 2 (move left 10))))))
  (check-equal? (length (model-sheets)) 3)
  (check-point~= (point->list (current-position)) '(0.012 0 0))
  (check-exn #rx"use inside a transmission-line form"
             (lambda () (terminate-line short)))
  (check-exn #rx"after the last move"
             (lambda ()
               (with-scale millimeters
                 (with-broadside-pair 4 spacing 1.6
                   (move forward 10)
                   (terminate-line short)
                   (move forward 1))))))
