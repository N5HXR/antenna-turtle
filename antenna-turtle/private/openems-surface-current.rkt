#lang racket/base

(require racket/file
         racket/format
         racket/list
         racket/math
         racket/path
         racket/string
         "current-profile.rkt"
         "openems.rkt")

(provide
 surface-current-profile
 surface-current-profile-result?
 surface-current-profile-result-surface
 surface-current-profile-result-axis
 surface-current-profile-result-frequency-mhz
 surface-current-profile-result-samples
 (struct-out surface-current-sample)
 write-surface-current-csv)

(struct loaded-capture
  (x y z nx ny nz sample-count real imaginary fallback-offset)
  #:transparent)
(struct marked-facet (capture normal-axis normal-sign points) #:transparent)

(define (result-run who result)
  (cond
    [(openems-sweep-result? result) (openems-sweep-result-run result)]
    [(openems-multiport-result? result) (openems-multiport-result-run result)]
    [(openems-source-result? result) (openems-source-result-run result)]
    [else
     (raise-argument-error
      who
      (string-append
       "(or/c openems-sweep-result? openems-multiport-result? "
       "openems-source-result?)") result)]))

(define (capture-directory root manifest capture)
  (if (> (hash-ref manifest 'port_count 1) 1)
      (build-path root "simulation"
                  (format "excitation-~a"
                          (hash-ref capture 'excitation_index)))
      (build-path root "simulation")))

(define (read-number-list path)
  (map string->number
       (filter (lambda (value) (not (string=? value "")))
               (regexp-split #px"[,[:space:]]+"
                             (string-trim (file->string path))))))

(define (read-f32-vector path)
  (define bytes (file->bytes path))
  (unless (zero? (modulo (bytes-length bytes) 4))
    (raise-user-error 'surface-current-profile
                      "invalid float32 capture file: ~a" path))
  (for/vector ([offset (in-range 0 (bytes-length bytes) 4)])
    (floating-point-bytes->real bytes #f offset (+ offset 4))))

(define (load-capture directory dump)
  (define shape
    (read-number-list (build-path directory (hash-ref dump 'shape))))
  (unless (and (= (length shape) 5) (andmap number? shape))
    (raise-user-error 'surface-current-profile
                      "invalid field shape for ~a" (hash-ref dump 'name)))
  (define dimensions (map (lambda (value) (inexact->exact (round value)))
                          (take shape 3)))
  (define sample-count (apply * dimensions))
  (define real
    (read-f32-vector (build-path directory (hash-ref dump 'real_f32))))
  (define imaginary
    (read-f32-vector (build-path directory (hash-ref dump 'imag_f32))))
  (unless (and (= (vector-length real) (* 3 sample-count))
               (= (vector-length imaginary) (* 3 sample-count)))
    (raise-user-error 'surface-current-profile
                      "field array size does not match its shape for ~a"
                      (hash-ref dump 'name)))
  (define axes (hash-ref dump 'axes))
  (define reconstruction (hash-ref dump 'surface_reconstruction (hash)))
  (apply loaded-capture
         (append
          (for/list ([axis-file (in-list axes)])
            (read-number-list (build-path directory axis-file)))
          dimensions
          (list sample-count real imaginary
                (hash-ref reconstruction 'sample_offset_m 1e-6)))))

(define (capture-axis capture axis)
  (case axis
    [(0) (loaded-capture-x capture)]
    [(1) (loaded-capture-y capture)]
    [else (loaded-capture-z capture)]))

(define (transform-point matrix point)
  (for/list ([row (in-list matrix)])
    (+ (for/sum ([coefficient (in-list (take row 3))]
                 [coordinate (in-list point)])
         (* coefficient coordinate))
       (fourth row))))

(define (transform-vector matrix vector)
  (for/list ([row (in-list matrix)])
    (for/sum ([coefficient (in-list (take row 3))]
              [coordinate (in-list vector)])
      (* coefficient coordinate))))

(define (axis-index who axis)
  (case (if (string? axis) (string->symbol axis) axis)
    [(x) 0] [(y) 1] [(z) 2]
    [else (raise-argument-error who "(or/c 'x 'y 'z)" axis)]))

(define (solver-axis-mapping matrix user-axis)
  (define vector
    (for/list ([axis (in-range 3)]) (if (= axis user-axis) 1 0)))
  (define transformed (transform-vector matrix vector))
  (define absolute (map abs transformed))
  (define solver-axis (index-of absolute (apply max absolute)))
  (unless (and (> (list-ref absolute solver-axis) (- 1 1e-9))
               (for/and ([value (in-list absolute)] [axis (in-naturals)])
                 (or (= axis solver-axis) (< value 1e-9))))
    (raise-user-error
     'surface-current-profile
     "profile axes require an axis-aligned OpenEMS solid model"))
  (values solver-axis (if (negative? (list-ref transformed solver-axis)) -1 1)))

(define (bracket coordinates value)
  (cond
    [(<= value (first coordinates)) (values 0 0 0)]
    [(>= value (last coordinates))
     (define index (sub1 (length coordinates)))
     (values index index 0)]
    [else
     (let loop ([low 0] [high (sub1 (length coordinates))])
       (if (= (- high low) 1)
           (values low high
                   (/ (- value (list-ref coordinates low))
                      (- (list-ref coordinates high)
                         (list-ref coordinates low))))
           (let ([middle (quotient (+ low high) 2)])
             (if (<= (list-ref coordinates middle) value)
                 (loop middle high)
                 (loop low middle)))))]))

(define (field-at capture point)
  (define brackets
    (for/list ([axis (in-range 3)])
      (call-with-values
       (lambda () (bracket (capture-axis capture axis) (list-ref point axis)))
       list)))
  (define result (make-vector 3 0+0i))
  (for* ([bx (in-range 2)] [by (in-range 2)] [bz (in-range 2)])
    (define choices (list bx by bz))
    (define indices (make-vector 3 0))
    (define weight
      (for/fold ([weight 1]) ([axis (in-range 3)])
        (define values (list-ref brackets axis))
        (define lower (first values))
        (define upper (second values))
        (define mix (third values))
        (vector-set! indices axis (if (zero? (list-ref choices axis)) lower upper))
        (* weight (if (zero? (list-ref choices axis)) (- 1 mix) mix))))
    (unless (zero? weight)
      (define sample
        (+ (vector-ref indices 0)
           (* (loaded-capture-nx capture)
              (+ (vector-ref indices 1)
                 (* (loaded-capture-ny capture) (vector-ref indices 2))))))
      (for ([component (in-range 3)])
        (define offset (+ sample (* (loaded-capture-sample-count capture)
                                    component)))
        (vector-set!
         result component
         (+ (vector-ref result component)
            (* weight
               (make-rectangular
                (vector-ref (loaded-capture-real capture) offset)
                (vector-ref (loaded-capture-imaginary capture) offset))))))))
  (vector->list result))

(define (adjacent-sample capture point normal-axis direction)
  (define coordinates (capture-axis capture normal-axis))
  (define surface (list-ref point normal-axis))
  (define neighbor
    (if (positive? direction)
        (for/first ([value (in-list coordinates)]
                    #:when (> value (+ surface 1e-12))) value)
        (for/first ([value (in-list (reverse coordinates))]
                    #:when (< value (- surface 1e-12))) value)))
  (define offset
    (if neighbor
        (/ (abs (- neighbor surface)) 2)
        (loaded-capture-fallback-offset capture)))
  (define sampled (list->vector point))
  (vector-set! sampled normal-axis (+ surface (* direction offset)))
  (values (vector->list sampled) offset))

(define (cross left right)
  (list (- (* (second left) (third right)) (* (third left) (second right)))
        (- (* (third left) (first right)) (* (first left) (third right)))
        (- (* (first left) (second right)) (* (second left) (first right)))))

(define (vector-magnitude values)
  (sqrt (for/sum ([value (in-list values)]) (sqr (magnitude value)))))

(define (surface-current-at facet point)
  (define capture (marked-facet-capture facet))
  (define normal-axis (marked-facet-normal-axis facet))
  (define normal-sign (marked-facet-normal-sign facet))
  (define-values (outside outside-offset)
    (adjacent-sample capture point normal-axis normal-sign))
  (define-values (inside inside-offset)
    (adjacent-sample capture point normal-axis (- normal-sign)))
  (define jump (map - (field-at capture outside) (field-at capture inside)))
  (define normal
    (for/list ([axis (in-range 3)])
      (if (= axis normal-axis) normal-sign 0)))
  (values (cross normal jump) outside-offset inside-offset))

(define (unique-sorted values [tolerance 1e-12])
  (reverse
   (for/fold ([result '()]) ([value (in-list (sort values <))])
     (if (or (null? result) (> (- value (first result)) tolerance))
         (cons value result)
         result))))

(define (clipped-breaks values low high)
  (unique-sorted
   (append (list low high)
           (filter (lambda (value) (and (> value (+ low 1e-12))
                                        (< value (- high 1e-12))))
                   values))))

(define (triangle-section-interval points axis coordinate tangent-axis)
  (define intersections '())
  (for ([first-point (in-list points)]
        [second-point (in-list (append (rest points) (list (first points))))])
    (define first-value (list-ref first-point axis))
    (define second-value (list-ref second-point axis))
    (when (and (not (= first-value second-value))
               (<= (min first-value second-value) coordinate)
               (<= coordinate (max first-value second-value)))
      (define amount (/ (- coordinate first-value)
                        (- second-value first-value)))
      (set! intersections
            (cons (+ (list-ref first-point tangent-axis)
                     (* amount (- (list-ref second-point tangent-axis)
                                  (list-ref first-point tangent-axis))))
                  intersections))))
  (define values (unique-sorted intersections))
  (and (>= (length values) 2)
       (> (- (last values) (first values)) 1e-12)
       (list (first values) (last values))))

(define (mark-matches value requested)
  (equal? (format "~a" value) (format "~a" requested)))

(define (surface-current-profile result #:surface surface #:axis axis)
  (unless (or (symbol? surface)
              (and (string? surface) (not (string=? surface ""))))
    (raise-argument-error
     'surface-current-profile "(or/c symbol? non-empty-string?)" surface))
  (define user-axis (axis-index 'surface-current-profile axis))
  (define run (result-run 'surface-current-profile result))
  (define artifacts (openems-run-info-artifacts run))
  (unless (openems-artifacts-available? artifacts)
    (raise-user-error 'surface-current-profile "the simulation artifacts are closed"))
  (define root (openems-artifacts-directory artifacts))
  (define manifest (openems-run-info-manifest run))
  (define capture-description
    (hash-ref manifest 'field_capture (hash 'enabled #f)))
  (unless (hash-ref capture-description 'enabled #f)
    (raise-user-error
     'surface-current-profile
     "the simulation did not record fields; request conductor currents and rerun it"))
  (define directory (capture-directory root manifest capture-description))
  (define-values (solver-axis axis-sign)
    (solver-axis-mapping (hash-ref manifest 'user_to_solver_transform) user-axis))
  (define dumps (hash-ref capture-description 'dumps '()))
  (define facets '())
  (for ([geometry (in-list (hash-ref manifest 'geometry '()))]
        [geometry-index (in-naturals 1)])
    (define matching-marks
      (filter (lambda (mark) (mark-matches (hash-ref mark 'name) surface))
              (hash-ref geometry 'surface_marks '())))
    (when (pair? matching-marks)
      (define dump
        (for/first ([candidate (in-list dumps)]
                    #:when
                    (let ([reconstruction
                           (hash-ref candidate 'surface_reconstruction (hash))])
                      (and (equal? (hash-ref candidate 'quantity #f)
                                   "surface-magnetic")
                           (= (hash-ref reconstruction 'geometry_index -1)
                              geometry-index))))
          candidate))
      (unless dump
        (raise-user-error
         'surface-current-profile
         "surface ~a belongs to geometry without a conductor-current capture"
         surface))
      (define loaded (load-capture directory dump))
      (for* ([mark (in-list matching-marks)]
             [facet (in-list (hash-ref mark 'facets '()))])
        (define normal-axis
          (axis-index 'surface-current-profile (hash-ref facet 'normal_axis)))
        (unless (= normal-axis solver-axis)
          (set! facets
                (cons (marked-facet loaded normal-axis
                                    (hash-ref facet 'normal_sign)
                                    (hash-ref facet 'points_solver_m))
                      facets))))))
  (when (null? facets)
    (raise-user-error
     'surface-current-profile
     "no marked surface named ~a has faces parallel to the requested ~a axis"
     surface axis))
  (define coordinate-values
    (append*
     (for/list ([facet (in-list facets)])
       (map (lambda (point) (list-ref point solver-axis))
            (marked-facet-points facet)))))
  (define low (apply min coordinate-values))
  (define high (apply max coordinate-values))
  (define section-breaks
    (unique-sorted
     (append (list low high)
             (append*
              (for/list ([capture (in-list
                                   (remove-duplicates
                                    (map marked-facet-capture facets) eq?))])
                (filter (lambda (value) (and (> value low) (< value high)))
                        (capture-axis capture solver-axis)))))))
  (define samples
    (filter
     values
     (for/list ([section-low (in-list section-breaks)]
                [section-high (in-list (rest section-breaks))])
       (define coordinate (/ (+ section-low section-high) 2))
       (define net 0+0i)
       (define magnitude-integral 0)
       (define magnitude-square-integral 0)
       (define maximum-magnitude 0)
       (define total-width 0)
       (define count 0)
       (define minimum-offset +inf.0)
       (define maximum-offset 0)
       (for ([facet (in-list facets)])
         (define normal-axis (marked-facet-normal-axis facet))
         (define tangent-axis
           (first (remove* (list solver-axis normal-axis) '(0 1 2))))
         (define interval
           (triangle-section-interval
            (marked-facet-points facet) solver-axis coordinate tangent-axis))
         (when interval
           (define capture (marked-facet-capture facet))
           (define breaks
             (clipped-breaks (capture-axis capture tangent-axis)
                             (first interval) (second interval)))
           (for ([segment-low (in-list breaks)]
                 [segment-high (in-list (rest breaks))])
             (define width (- segment-high segment-low))
             (when (> width 1e-12)
               (define point (make-vector 3 0))
               (vector-set! point solver-axis coordinate)
               (vector-set! point normal-axis
                            (list-ref (first (marked-facet-points facet))
                                      normal-axis))
               (vector-set! point tangent-axis (/ (+ segment-low segment-high) 2))
               (define-values (current outside-offset inside-offset)
                 (surface-current-at facet (vector->list point)))
               (define current-magnitude (vector-magnitude current))
               (set! net (+ net (* axis-sign width
                                   (list-ref current solver-axis))))
               (set! magnitude-integral
                     (+ magnitude-integral (* width current-magnitude)))
               (set! magnitude-square-integral
                     (+ magnitude-square-integral
                        (* width (sqr current-magnitude))))
               (set! maximum-magnitude
                     (max maximum-magnitude current-magnitude))
               (set! total-width (+ total-width width))
               (set! count (add1 count))
               (set! minimum-offset
                     (min minimum-offset outside-offset inside-offset))
               (set! maximum-offset
                     (max maximum-offset outside-offset inside-offset))))))
       (and (positive? total-width)
            (let* ([solver-point
                    (for/list ([candidate (in-range 3)])
                      (if (= candidate solver-axis) coordinate 0))]
                   [user-point
                    (transform-point
                     (hash-ref manifest 'solver_to_user_transform) solver-point)])
              (surface-current-sample
               (list-ref user-point user-axis)
               net
               (/ magnitude-integral total-width)
               (sqrt (/ magnitude-square-integral total-width))
               maximum-magnitude count minimum-offset maximum-offset))))))
  (surface-current-profile-result
   surface axis (hash-ref capture-description 'frequency_mhz) samples))

(define (write-surface-current-csv profile destination)
  (unless (surface-current-profile-result? profile)
    (raise-argument-error
     'write-surface-current-csv "surface-current-profile-result?" profile))
  (unless (path-string? destination)
    (raise-argument-error 'write-surface-current-csv "path-string?" destination))
  (make-parent-directory* (path->complete-path destination))
  (call-with-output-file destination
    #:exists 'truncate/replace
    (lambda (out)
      (fprintf out
               "~a_m,net_axis_current_real_A,net_axis_current_imaginary_A,net_axis_current_magnitude_A,mean_magnitude_A_per_m,rms_magnitude_A_per_m,maximum_magnitude_A_per_m,sample_count,minimum_sampling_offset_m,maximum_sampling_offset_m\n"
               (surface-current-profile-result-axis profile))
      (for ([sample (in-list (surface-current-profile-result-samples profile))])
        (define current (surface-current-sample-net-axis-current sample))
        (fprintf out "~a,~a,~a,~a,~a,~a,~a,~a,~a,~a\n"
                 (surface-current-sample-coordinate sample)
                 (real-part current) (imag-part current) (magnitude current)
                 (surface-current-sample-mean-magnitude sample)
                 (surface-current-sample-rms-magnitude sample)
                 (surface-current-sample-maximum-magnitude sample)
                 (surface-current-sample-sample-count sample)
                 (surface-current-sample-minimum-sampling-offset sample)
                 (surface-current-sample-maximum-sampling-offset sample)))))
  (void))
