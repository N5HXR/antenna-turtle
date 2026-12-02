#lang racket

(require rackunit
         racket/file
         (only-in plot/utils plot-element-bounds-rect ivl-min ivl-max)
         "../antenna-turtle/main.rkt")

(define (write-numbers path values)
  (call-with-output-file path #:exists 'truncate/replace
    (lambda (out) (displayln (string-join (map ~a values) ",") out))))

(define (write-f32 path values)
  (call-with-output-file path #:exists 'truncate/replace
    (lambda (out)
      (for ([value (in-list values)])
        (write-bytes (real->floating-point-bytes value 4 #f) out)))))

(test-case "surface-current profiles integrate the selected axis component"
  (define root (make-temporary-file "surface-current-profile~a" 'directory))
  (define simulation (build-path root "simulation"))
  (make-directory simulation)
  (define transverse-coordinates '(-1 0 1))
  (define longitudinal-coordinates '(0 0.5 1))
  (write-numbers (build-path simulation "h-x.csv") transverse-coordinates)
  (write-numbers (build-path simulation "h-y.csv") transverse-coordinates)
  (write-numbers (build-path simulation "h-z.csv") longitudinal-coordinates)
  (write-numbers (build-path simulation "h-shape.csv")
                 '(3 3 3 3 915000000))
  ;; H=(-2y, 2x, 0) gives n x (H_out-H_in) = +Z A/m on
  ;; all four sides of the unit-square marked surface.
  (define samples
    (for*/list ([z (in-list longitudinal-coordinates)]
                [y (in-list transverse-coordinates)]
                [x (in-list transverse-coordinates)])
      (list (* -2 y) (* 2 x) 0)))
  (write-f32
   (build-path simulation "h-real.f32")
   (append* (for/list ([component (in-range 3)])
              (map (lambda (sample) (list-ref sample component)) samples))))
  (write-f32 (build-path simulation "h-imag.f32")
             (make-list (* 3 (length samples)) 0))
  (define side-facets
    (list
     (hash 'normal_axis "x" 'normal_sign -1
           'points_solver_m '((-0.5 -0.5 0) (-0.5 0.5 0) (-0.5 0.5 1)))
     (hash 'normal_axis "x" 'normal_sign -1
           'points_solver_m '((-0.5 -0.5 0) (-0.5 0.5 1) (-0.5 -0.5 1)))
     (hash 'normal_axis "x" 'normal_sign 1
           'points_solver_m '((0.5 -0.5 0) (0.5 0.5 1) (0.5 0.5 0)))
     (hash 'normal_axis "x" 'normal_sign 1
           'points_solver_m '((0.5 -0.5 0) (0.5 -0.5 1) (0.5 0.5 1)))
     (hash 'normal_axis "y" 'normal_sign -1
           'points_solver_m '((-0.5 -0.5 0) (0.5 -0.5 1) (0.5 -0.5 0)))
     (hash 'normal_axis "y" 'normal_sign -1
           'points_solver_m '((-0.5 -0.5 0) (-0.5 -0.5 1) (0.5 -0.5 1)))
     (hash 'normal_axis "y" 'normal_sign 1
           'points_solver_m '((-0.5 0.5 0) (0.5 0.5 0) (0.5 0.5 1)))
     (hash 'normal_axis "y" 'normal_sign 1
           'points_solver_m '((-0.5 0.5 0) (0.5 0.5 1) (-0.5 0.5 1)))))
  (define dump
    (hash 'name "h" 'quantity "surface-magnetic"
          'real_f32 "h-real.f32" 'imag_f32 "h-imag.f32"
          'shape "h-shape.csv" 'axes '("h-x.csv" "h-y.csv" "h-z.csv")
          'surface_reconstruction
          (hash 'geometry_index 1 'sample_offset_m 0.1)))
  (define manifest
    (hash
     'port_count 1
     'user_to_solver_transform '((1 0 0 0) (0 1 0 0) (0 0 1 0))
     'solver_to_user_transform '((1 0 0 0) (0 1 0 0) (0 0 1 0))
     'geometry
     (list (hash 'surface_marks
                 (list (hash 'name "exterior" 'facets side-facets))))
     'field_capture
     (hash 'enabled #t 'frequency_mhz 915 'excitation_index 1
           'dumps (list dump))))
  (define artifacts
    (openems-artifacts root (build-path root "run-openems.m") simulation
                       (build-path root "simulation-manifest.rktd") #f #t))
  (define result
    (openems-source-result
     (openems-run-info #f 0 0 "" "" artifacts manifest) 'source))
  (define profile
    (surface-current-profile result #:surface 'exterior #:axis 'z))
  (check-equal? (surface-current-profile-result-axis profile) 'z)
  (check-equal? (length (surface-current-profile-result-samples profile)) 2)
  (for ([sample (in-list (surface-current-profile-result-samples profile))])
    (check-= (real-part (surface-current-sample-net-axis-current sample)) 4 1e-6)
    (check-= (imag-part (surface-current-sample-net-axis-current sample)) 0 1e-12)
    (check-= (surface-current-sample-mean-magnitude sample) 1 1e-6)
    (check-= (surface-current-sample-rms-magnitude sample) 1 1e-6)
    (check-= (surface-current-sample-maximum-magnitude sample) 1 1e-6))
  (check-equal?
   (length (surface-current-profile-renderers profile)) 1)
  (check-equal?
   (length
    (surface-current-profile-renderers
     (list (surface-current-case "first" profile)
           (surface-current-case "second" profile))
     #:measure 'rms-magnitude
     #:scale 'db
     #:reference 'shared))
   2)
  (define half-profile
    (struct-copy
     surface-current-profile-result profile
     [samples
      (for/list ([sample
                  (in-list (surface-current-profile-result-samples profile))])
        (struct-copy surface-current-sample sample
                     [net-axis-current 2+0i]))]))
  (define relative-renderers
    (surface-current-profile-renderers
     (list (surface-current-case "baseline" profile)
           (surface-current-case "half current" half-profile))
     #:measure 'net-axis-current
     #:scale 'db
     #:relative-to "baseline"))
  (define half-current-bounds
    (plot-element-bounds-rect (second relative-renderers)))
  (check-= (ivl-min (vector-ref half-current-bounds 1))
           (* 20 (/ (log 1/2) (log 10))) 1e-9)
  (check-= (ivl-max (vector-ref half-current-bounds 1))
           (* 20 (/ (log 1/2) (log 10))) 1e-9)
  (define shifted-profile
    (struct-copy
     surface-current-profile-result half-profile
     [samples
      (cons
       (struct-copy
        surface-current-sample
        (first (surface-current-profile-result-samples half-profile))
        [coordinate 0.123])
       (rest (surface-current-profile-result-samples half-profile)))]))
  (check-exn
   #rx"identical sample coordinates"
   (lambda ()
     (surface-current-profile-renderers
      (list (surface-current-case "baseline" profile)
            (surface-current-case "shifted" shifted-profile))
      #:scale 'db
      #:relative-to 'baseline)))
  (define csv (build-path root "profile.csv"))
  (write-surface-current-csv profile csv)
  (check-true (regexp-match? #rx"net_axis_current_real_A" (file->string csv)))
  ;; The requested name is a user axis, not an implicit solver Z or inferred
  ;; longest dimension.  Permute user X onto solver Z and obtain the same
  ;; physical integration with X coordinates in the returned profile.
  (define permuted-transform '((0 0 1 0) (0 1 0 0) (1 0 0 0)))
  (define permuted-manifest
    (hash-set
     (hash-set manifest 'user_to_solver_transform permuted-transform)
     'solver_to_user_transform permuted-transform))
  (define permuted-result
    (openems-source-result
     (openems-run-info #f 0 0 "" "" artifacts permuted-manifest) 'source))
  (define x-profile
    (surface-current-profile permuted-result #:surface 'exterior #:axis 'x))
  (check-equal? (surface-current-profile-result-axis x-profile) 'x)
  (for ([sample (in-list (surface-current-profile-result-samples x-profile))])
    (check-= (magnitude (surface-current-sample-net-axis-current sample)) 4 1e-6))
  (delete-directory/files root))
