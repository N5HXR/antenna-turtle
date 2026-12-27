#lang racket/base

(require file/sha1
         json
         racket/file
         racket/format
         racket/list
         racket/match
         racket/math
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         (prefix-in m: manifold)
         "core.rkt"
         "field-capture.rkt"
         "nec2c.rkt"
         "network.rkt"
         "openems-material.rkt"
         "openems-ssh.rkt"
         "polarization.rkt"
         "solid-core.rkt"
         "wire-solid.rkt")

(provide
 octave-executable
 openems-use-ssh-alias
 (struct-out openems-artifacts)
 (struct-out openems-run-info)
 (struct-out openems-port-sample)
 (struct-out openems-sweep-result)
 (struct-out openems-result-port)
 (struct-out openems-s-parameter-sample)
 (struct-out openems-multiport-result)
 (struct-out openems-source-result)
 (struct-out openems-dry-run)
 (struct-out exn:fail:openems)
 openems-sweep
 openems-load-artifacts
 openems-radiation-grid
 openems-sweep->network-sweep
 openems-close!
 parse-openems-port-results
 parse-openems-s-parameter-results
 parse-openems-nf2ff-results)

(struct openems-artifacts
  (directory driver-path simulation-directory manifest-path
             temporary? available?)
  #:mutable
  #:transparent)

(struct openems-run-info
  (octave-executable elapsed-ms exit-code stdout stderr artifacts manifest)
  #:transparent)

(struct openems-port-sample
  (frequency-mhz reflection-coefficient impedance s11-db)
  #:transparent)

(struct openems-sweep-result
  (run port-name reference-impedance samples)
  #:transparent)

(struct openems-result-port (name reference-impedance) #:transparent)

(struct openems-s-parameter-sample
  (frequency-mhz output-port input-port value db)
  #:transparent)

(struct openems-multiport-result
  (run ports s-parameters input-samples)
  #:transparent)

;; An impressed source has no reference impedance or incident/reflected wave,
;; so it deliberately cannot masquerade as a one-port network result.
(struct openems-source-result (run source-name) #:transparent)

;; Exact mesh construction without an FDTD solve. Memory figures are a
;; deliberately broad engineering range because OpenEMS storage depends on
;; PML, materials, probes, dumps, and operator compression.
(struct openems-dry-run
  (run line-counts cell-count minimum-spacing-m
       estimated-memory-low-bytes estimated-memory-high-bytes warnings)
  #:transparent)

(struct exn:fail:openems exn:fail (run-info) #:transparent)

(struct exported-body
  (name filename material priority minimum maximum sha1 triangles
        metal-thickness surface-facets form material-source surface-marks)
  #:transparent)

(struct exported-facet (points-2d transform plane-axis plane-coordinate normal-sign)
  #:transparent)

(struct exported-surface-mark (name facets)
  #:transparent)

(struct exported-sheet
  (name material priority points-2d transform minimum maximum mesh-edges thickness
        polygons-2d boundaries-2d trace-width taper-spacing short?)
  #:transparent)

(struct exported-mesh-constraint
  (kind plane user-point solver-point axes)
  #:transparent)

;; A solver-coordinate frequency-domain dump.  These records are deliberately
;; private to the openEMS adapter; the public field-capture request remains
;; solver-neutral.
(struct exported-field-dump
  (name quantity dump-type dump-mode minimum maximum units source max-samples
        metadata)
  #:transparent)

(define octave-executable
  (make-parameter
   #f
   (lambda (value)
     (unless (or (not value) (path-string? value))
       (raise-argument-error 'octave-executable "(or/c #f path-string?)" value))
     value)))

;; Distribution packages commonly register openEMS as Octave packages, while
;; upstream installs (including update_openEMS.sh) install ordinary .m files
;; below PREFIX/share. Support both layouts and prefer an explicit root.
(define (write-octave-openems-loader line)
  (line "if exist('InitFDTD', 'file') ~~= 2")
  (line "  openems_root = getenv('OPENEMS_ROOT');")
  (line "  if isempty(openems_root), openems_root = '/usr/local'; end")
  (line "  addpath([openems_root '/share/CSXCAD/matlab']);")
  (line "  addpath([openems_root '/share/openEMS/matlab']);")
  (line "  if exist([openems_root '/share/CTB/matlab'], 'dir'), addpath([openems_root '/share/CTB/matlab']); end")
  (line "end")
  (line "if exist('InitFDTD', 'file') ~~= 2")
  (line "  try, pkg load openems; pkg load csxcad; catch, end")
  (line "end")
  (line "if exist('InitFDTD', 'file') ~~= 2 || exist('InitCSX', 'file') ~~= 2")
  (line "  error('openEMS Octave interface not found; set OPENEMS_ROOT to its installation prefix');")
  (line "end"))

(define speed-of-light 299792458.0)
(define default-maximum-timesteps 100000)
(define default-end-criteria 1e-5)
(define default-minimum-dielectric-cells 4)
(define minimum-pec-solid-cells 2)
(define default-minimum-trace-cells 3)
(define identity-rigid-transform
  '((1 0 0 0) (0 1 0 0) (0 0 1 0)))
(define-runtime-path openems-progress-path "openems-progress.rkt")

(define openems-progress-line-rx
  #px"\\[@[[:space:]]+([^]]+)\\][[:space:]]+Timestep:[[:space:]]+([0-9]+).*Speed:[[:space:]]+([0-9.]+)[[:space:]]+MC/s.*Energy:.*\\([[:space:]]*([+-]?[[:space:]]*[0-9.]+)dB\\)")
(define openems-excitation-line-rx
  #px"Antenna Turtle excitation ([0-9]+) of ([0-9]+)")

(define (finite-real? value)
  (and (real? value) (rational? value)))

(define (positive-real who value description)
  (unless (and (finite-real? value) (> value 0))
    (raise-arguments-error who
                           (format "~a must be a positive finite real" description)
                           description value))
  value)

(define (resolve-octave requested)
  (define candidate
    (or requested
        (octave-executable)
        (getenv "OCTAVE")
        (find-executable-path "octave")))
  (unless candidate
    (raise-user-error
     'openems
     (string-append
      "could not find GNU Octave; set (octave-executable), the OCTAVE "
      "environment variable, or PATH")))
  (define complete (simplify-path (path->complete-path candidate)))
  (unless (file-exists? complete)
    (raise-user-error 'openems "Octave executable does not exist: ~a" complete))
  complete)

(define (resolve-job-octave destination requested [saved #f])
  (cond
    [destination
     (when requested
       (raise-arguments-error 'openems "#:octave is local-only with openems-use-ssh-alias"
                              "SSH destination" destination "#:octave" requested))
     (string->path "octave")]
    [else (resolve-octave (or requested saved))]))

(define (point->list point)
  (list (point3-x point) (point3-y point) (point3-z point)))

(define (m-point->list point)
  (list (m:point3-x point) (m:point3-y point) (m:point3-z point)))

(define (dot first second)
  (for/sum ([a (in-list first)] [b (in-list second)]) (* a b)))

(define (cross first second)
  (match-define (list ax ay az) first)
  (match-define (list bx by bz) second)
  (list (- (* ay bz) (* az by))
        (- (* az bx) (* ax bz))
        (- (* ax by) (* ay bx))))

(define (normalize who vector)
  (define magnitude (sqrt (dot vector vector)))
  (when (zero? magnitude) (error who "direction vector must be nonzero"))
  (map (lambda (value) (/ value magnitude)) vector))

;; Use the complete turtle-local port frame rather than merely aligning its
;; direction. This fixes the otherwise-underdetermined roll and maps width,
;; depth, and gap onto solver X, Y, and Z respectively without reflection.
(define (port-user->solver-transform port)
  (define direction
    (normalize 'openems (point->list (lumped-port-direction port))))
  (define transverse-u
    (normalize 'openems (point->list (lumped-port-transverse-u port))))
  (define transverse-v (normalize 'openems (cross direction transverse-u)))
  (define center (point->list (lumped-port-center port)))
  (for/list ([row (in-list (list transverse-u transverse-v direction))])
    (append row (list (- (dot row center))))))

(define (signed-axis? vector)
  (define values (point->list vector))
  (and (= (length (filter (lambda (value) (> (abs value) 1e-8)) values)) 1)
       (for/and ([value (in-list values)])
         (or (< (abs value) 1e-8)
             (< (abs (- (abs value) 1)) 1e-8)))))

(define (signed-axis-index values)
  (define nonzero
    (for/list ([value (in-list values)] [axis (in-naturals)]
               #:when (> (abs value) 1e-8))
      axis))
  (and (= (length nonzero) 1)
       (for/and ([value (in-list values)])
         (or (< (abs value) 1e-8)
             (< (abs (- (abs value) 1)) 1e-8)))
       (first nonzero)))

(define (validate-multiport-alignment! ports)
  (define reference-impedances
    (remove-duplicates (map lumped-port-impedance ports) =))
  (unless (= (length reference-impedances) 1)
    (raise-user-error
     'openems-sweep
     (string-append
      "the initial multiport backend requires every port to use the same "
      "reference impedance; mixed-impedance power-wave normalization is "
      "not implemented yet")))
  (for ([port (in-list ports)])
    (unless (and (signed-axis? (lumped-port-direction port))
                 (signed-axis? (lumped-port-transverse-u port))
                 (signed-axis? (lumped-port-transverse-v port)))
      (raise-user-error
       'openems-sweep
       (string-append
        "multiport models are not rotated automatically; port ~a must have "
        "its direction, width, and depth axes aligned with the model's "
        "global X/Y/Z axes")
       (lumped-port-name port)))))

(define (simulation-transform ports)
  (cond
    [(null? ports) identity-rigid-transform]
    [(= (length ports) 1) (port-user->solver-transform (first ports))]
    [else
     (validate-multiport-alignment! ports)
     identity-rigid-transform]))

(define (transform-port port transform)
  (define fields
    (list
     (lumped-port-name port)
     (lumped-port-impedance port)
     (apply point3 (transform-point transform (lumped-port-center port)))
     (apply point3 (transform-vector transform (lumped-port-direction port)))
     (apply point3 (transform-vector transform (lumped-port-transverse-u port)))
     (apply point3 (transform-vector transform (lumped-port-transverse-v port)))
     (lumped-port-gap port)
     (lumped-port-width port)
     (lumped-port-depth port)
     (lumped-port-priority port)
     (lumped-port-placement-transform port)))
  (if (microstrip-port? port)
      (apply microstrip-port
             (append fields (list (microstrip-port-reference-offset port)
                                  (microstrip-port-straight-length port)
                                  (microstrip-port-signal-sheet port))))
      (apply lumped-port fields)))

(define (transform-source source transform)
  (impressed-source
   (impressed-source-name source)
   (impressed-source-kind source)
   (apply point3 (transform-point transform (impressed-source-center source)))
   (apply point3 (transform-vector transform (impressed-source-direction source)))
   (impressed-source-length source)
   (impressed-source-amplitude source)
   (impressed-source-placement-transform source)))

(define (transform-component component transform)
  ((if (line-termination? component) line-termination lumped-component)
   (lumped-component-name component)
   (lumped-component-resistance component)
   (lumped-component-inductance component)
   (lumped-component-capacitance component)
   (lumped-component-topology component)
   (lumped-component-caps component)
   (apply point3 (transform-point transform (lumped-component-center component)))
   (apply point3 (transform-vector transform (lumped-component-direction component)))
   (apply point3 (transform-vector transform (lumped-component-transverse-u component)))
   (apply point3 (transform-vector transform (lumped-component-transverse-v component)))
   (lumped-component-gap component)
   (lumped-component-width component)
   (lumped-component-depth component)
   (lumped-component-priority component)
   (lumped-component-placement-transform component)))

(define (validate-component-alignment! components)
  (for ([component (in-list components)])
    (unless (and (signed-axis? (lumped-component-direction component))
                 (signed-axis? (lumped-component-transverse-u component))
                 (signed-axis? (lumped-component-transverse-v component)))
      (raise-user-error
       'openems-sweep
       (string-append
        "lumped element ~a is not aligned with the OpenEMS Yee grid after "
        "the model-to-solver transform; align its turtle frame with the grid")
       (lumped-component-name component)))))

(define (transform-mesh-constraint constraint transform)
  (define user-point (point->list (mesh-constraint-point constraint)))
  (define solver-point
    (transform-point transform (mesh-constraint-point constraint)))
  (case (mesh-constraint-kind constraint)
    [(point)
     (exported-mesh-constraint
      'point #f user-point solver-point '(0 1 2))]
    [(plane)
     (define solver-normal
       (transform-vector transform (mesh-constraint-normal constraint)))
     (define axis (signed-axis-index solver-normal))
     (unless axis
       (raise-user-error
        'openems-sweep
        (string-append
         "mesh plane ~a at ~a is not aligned with the OpenEMS Yee grid after "
         "the model-to-solver rotation; use mesh-point, align the port/model, "
         "or remove the plane constraint")
        (mesh-constraint-plane constraint)
        user-point))
     (exported-mesh-constraint
      'plane (mesh-constraint-plane constraint)
      user-point solver-point (list axis))]
    [else
     (error 'openems-sweep "unknown mesh constraint kind: ~e"
            (mesh-constraint-kind constraint))]))

(define (axis-unit-vector axis)
  (case axis
    [(x) (point3 1 0 0)]
    [(y) (point3 0 1 0)]
    [(z) (point3 0 0 1)]))

(define (axis-point axis position)
  (case axis
    [(x) (point3 position 0 0)]
    [(y) (point3 0 position 0)]
    [(z) (point3 0 0 position)]))

(define (capture-slice-constraint slice transform)
  (define user-point
    (point->list
     (axis-point (field-slice-axis slice) (field-slice-position slice))))
  (define solver-point
    (transform-point
     transform
     (axis-point (field-slice-axis slice) (field-slice-position slice))))
  (define solver-normal
    (transform-vector transform (axis-unit-vector (field-slice-axis slice))))
  (define solver-axis (signed-axis-index solver-normal))
  (unless solver-axis
    (raise-user-error
     'openems-sweep
     (string-append
      "field slices must remain aligned with an OpenEMS Yee-grid plane after "
      "the model-to-solver transform; the requested ~a=~a m plane does not")
     (field-slice-axis slice) (field-slice-position slice)))
  (exported-mesh-constraint
   'plane (field-slice-axis slice) user-point solver-point (list solver-axis)))

(define (source-mesh-constraints source transform)
  (for/list ([point (in-list (list (impressed-source-start source)
                                   (impressed-source-stop source)))])
    (exported-mesh-constraint
     'point #f (point->list point) (transform-point transform point) '(0 1 2))))

(define (capture-excitation-index capture excitation-names)
  (and capture
       (let ([requested (field-capture-excitation capture)])
         (if (not requested)
             1
             (let* ([requested-name (format "~a" requested)]
                    [matches
                     (for/list ([name (in-list excitation-names)]
                                [index (in-naturals 1)]
                                #:when
                                (string=? requested-name
                                          (format "~a" name)))
                       index)])
               (unless (= (length matches) 1)
                 (raise-arguments-error
                  'openems-sweep
                  "field-capture excitation must name exactly one model excitation"
                  "requested excitation" requested
                  "available excitations" excitation-names))
               (first matches))))))

(define (expanded-capture-bounds minimum maximum padding domain-minimum domain-maximum)
  (values
   (map (lambda (value limit) (max limit (- value padding)))
        minimum domain-minimum)
   (map (lambda (value limit) (min limit (+ value padding)))
        maximum domain-maximum)))

(define (minimum-distinct-separation values)
  (define sorted (sort values <))
  (define scale (max 1 (for/fold ([maximum 0]) ([value (in-list sorted)])
                         (max maximum (abs value)))))
  (define tolerance (* scale 1e-9))
  (for/fold ([minimum #f]) ([first (in-list sorted)]
                            [second (in-list (if (null? sorted) '() (rest sorted)))])
    (define separation (- second first))
    (if (> separation tolerance)
        (if minimum (min minimum separation) separation)
        minimum)))

(define (body-surface-plane-separation body)
  (define separations
    (filter
     values
     (for/list ([axis (in-range 3)])
       (minimum-distinct-separation
        (for/list ([facet (in-list (exported-body-surface-facets body))]
                   #:when (= axis (exported-facet-plane-axis facet)))
          (exported-facet-plane-coordinate facet))))))
  (and (pair? separations) (apply min separations)))

(define (capture-dumps capture capture-constraints geometry
                       domain-minimum domain-maximum shell-offset)
  (if (not capture)
      '()
      (append
       (if (field-capture-current capture)
           (let ([conductors
                  (for/list ([item (in-list geometry)]
                             [geometry-index (in-naturals 1)]
                             #:when
                             (memq (em-material-kind (geometry-material item))
                                   '(pec conductor conducting-sheet)))
                    (cons geometry-index item))])
             (append-map
              (lambda (indexed-item conductor-index)
                (define geometry-index (car indexed-item))
                (define item (cdr indexed-item))
                (define name
                  (format "~a" (if (exported-body? item)
                                    (exported-body-name item)
                                    (exported-sheet-name item))))
                (if (exported-body? item)
                    (let* ([positive-spans
                            (filter positive?
                                    (map - (geometry-maximum item)
                                         (geometry-minimum item)))]
                           [surface-plane-separation
                            (body-surface-plane-separation item)]
                           [body-offset
                            (apply min
                                   (filter values
                                           (list shell-offset
                                                 (and (pair? positive-spans)
                                                      (/ (apply min positive-spans) 3))
                                                 (and surface-plane-separation
                                                      (/ surface-plane-separation 3)))))])
                      (let-values ([(minimum maximum)
                                  (expanded-capture-bounds
                                   (geometry-minimum item)
                                   (geometry-maximum item)
                                   (* 2 body-offset)
                                   domain-minimum domain-maximum)])
                      (define two-sided?
                        (or (eq? (exported-body-form item) 'surface)
                            (eq? (em-material-kind (geometry-material item))
                                 'conductor)))
                      (define reconstruction
                        (hash 'method "yee-shell"
                              'geometry_index geometry-index
                              'sample_offset_m body-offset
                              'sampling "adjacent-yee-interval"
                              'two_sided two-sided?))
                      (list
                       (exported-field-dump
                        (format "at_surface_h_conductor_~a" conductor-index)
                        'surface-magnetic 11 2 minimum maximum "A/m"
                        (format "magnetic shell around conductor ~a" name)
                        (field-capture-max-samples capture) reconstruction)
                       (exported-field-dump
                        (format "at_surface_d_conductor_~a" conductor-index)
                        'surface-charge-flux 14 2 minimum maximum "C/m^2"
                        (format "electric-flux shell around conductor ~a" name)
                        (field-capture-max-samples capture) reconstruction))))
                    (list
                     (exported-field-dump
                      (format "at_current_conductor_~a" conductor-index)
                      'current 13 0
                      (geometry-minimum item) (geometry-maximum item) "A/m^2"
                      (format "surface current on conductor ~a" name)
                      (field-capture-max-samples capture)
                      (hash 'method "planar-direct"
                            'geometry_index geometry-index))
                     (exported-field-dump
                      (format "at_charge_flux_conductor_~a" conductor-index)
                      'charge-flux 14 2
                      (geometry-minimum item) (geometry-maximum item) "C/m^2"
                      (format "normal electric flux jump across conductor ~a" name)
                      (field-capture-max-samples capture)
                      (hash 'method "planar-d-jump"
                            'normal_axis (metal-sheet-plane-axis item)
                            'geometry_index geometry-index)))))
              conductors (range 1 (add1 (length conductors)))))
           '())
       (for/list ([slice (in-list (field-capture-slices capture))]
                  [constraint (in-list capture-constraints)]
                  [index (in-naturals 1)])
         (define solver-axis (first (exported-mesh-constraint-axes constraint)))
         (define coordinate
           (list-ref (exported-mesh-constraint-solver-point constraint)
                     solver-axis))
         (unless (<= (list-ref domain-minimum solver-axis)
                     coordinate
                     (list-ref domain-maximum solver-axis))
           (raise-arguments-error
            'openems-sweep
            "field slice lies outside the automatically padded simulation domain"
            "slice" slice
            "solver coordinate" coordinate))
         (define minimum
           (for/list ([value (in-list domain-minimum)] [axis (in-naturals)])
             (if (= axis solver-axis) coordinate value)))
         (define maximum
           (for/list ([value (in-list domain-maximum)] [axis (in-naturals)])
             (if (= axis solver-axis) coordinate value)))
         (define quantity (field-slice-quantity slice))
         (exported-field-dump
          (format "at_~a_slice_~a" quantity index)
          quantity
          (if (eq? quantity 'electric) 10 11)
          ;; Use one cell-interpolated Yee plane for both quantities so E/H
          ;; captures requested at the same user plane remain co-registered.
          ;; The normal-H caveat at permeability transitions is immaterial in
          ;; revision 1, which deliberately has no magnetic-material model.
          2
          minimum maximum
          (if (eq? quantity 'electric) "V/m" "A/m")
          (format "user ~a=~a m plane"
                  (field-slice-axis slice) (field-slice-position slice))
          (field-capture-max-samples capture) (hash)))
       ;; A volume retains one complex frequency-domain phasor at every
       ;; sampled voxel.  The browser derives all three axis-aligned slice
       ;; families and every animation phase from this one recording.
       (for/list ([quantity (in-list (field-capture-volume capture))])
         (exported-field-dump
          (format "at_~a_volume" quantity)
          quantity
          (if (eq? quantity 'electric) 10 11)
          2
          domain-minimum domain-maximum
          (if (eq? quantity 'electric) "V/m" "A/m")
          "full simulation volume"
          (field-capture-max-samples capture) (hash))))))

(define (mesh-constraint-manifest constraint)
  (hash 'kind (symbol->string (exported-mesh-constraint-kind constraint))
        'plane (or (and (exported-mesh-constraint-plane constraint)
                        (symbol->string
                         (exported-mesh-constraint-plane constraint)))
                   'null)
        'user_point_m
        (map exact->inexact (exported-mesh-constraint-user-point constraint))
        'solver_point_m
        (map exact->inexact (exported-mesh-constraint-solver-point constraint))
        'solver_axes (exported-mesh-constraint-axes constraint)))

(define (inverse-rigid-transform transform)
  (define rotation (map (lambda (row) (take row 3)) transform))
  (define inverse-rotation (apply map list rotation))
  (define translation (map fourth transform))
  (define inverse-translation
    (for/list ([row (in-list inverse-rotation)])
      (- (dot row translation))))
  (for/list ([row (in-list inverse-rotation)]
             [offset (in-list inverse-translation)])
    (append row (list offset))))

(define (number-string value)
  (~r (exact->inexact value) #:precision '(= 17)))

(define (octave-vector values)
  (format "[~a]" (string-join (map number-string values) " ")))

(define (octave-point-matrix points)
  (format "[~a; ~a]"
          (string-join (map (lambda (point) (number-string (first point))) points) " ")
          (string-join (map (lambda (point) (number-string (second point))) points) " ")))

(define (csx-matrix-string matrix)
  (define homogeneous
    (append (map (lambda (row) (append (take row 3) (list (fourth row)))) matrix)
            (list '(0 0 0 1))))
  ;; CSTransform::Transform indexes the serialized matrix as 4*row+column.
  (string-join
   (append* (map (lambda (row) (map number-string row)) homogeneous))
   ","))

(define (matrix->lists matrix)
  (for/list ([row (in-list matrix)])
    (map exact->inexact row)))

(define (transform-point transform point)
  (define coordinates (point->list point))
  (for/list ([row (in-list transform)])
    (+ (dot (take row 3) coordinates) (fourth row))))

(define (transform-vector transform point)
  (define coordinates (point->list point))
  (for/list ([row (in-list transform)])
    (dot (take row 3) coordinates)))

(define (sanitize-label value)
  (define source (if (symbol? value) (symbol->string value) value))
  (define cleaned (regexp-replace* #px"[^A-Za-z0-9_]+" source "_"))
  (if (regexp-match? #px"^[A-Za-z]" cleaned)
      cleaned
      (string-append "g_" cleaned)))

(define (file-sha1 path)
  (call-with-input-file path sha1))

(define (material-manifest material start-mhz stop-mhz)
  (define model-frequency-mhz (model-frequency))
  (define loss (em-material-loss-spec material))
  (define loss-kind (dielectric-loss-kind material))
  (define broad-range
    (and (eq? loss-kind 'broad)
         (call-with-values
          (lambda ()
            (dielectric-broadband-range-mhz material model-frequency-mhz))
          list)))
  (hash 'name (format "~a" (em-material-name material))
        'kind (format "~a" (em-material-kind material))
        'relative_permittivity (or (em-material-relative-permittivity material) 'null)
        'relative_permeability (or (em-material-relative-permeability material) 'null)
        'electric_conductivity_s_per_m
        (if (eq? (em-material-kind material) 'dielectric)
            (dielectric-effective-conductivity material model-frequency-mhz)
            (or (em-material-electric-conductivity material) 'null))
        'magnetic_conductivity (or (em-material-magnetic-conductivity material) 'null)
        'thickness_m (or (em-material-thickness material) 'null)
        'loss_model (if loss-kind (symbol->string loss-kind) 'null)
        'loss_tangent (or (material-loss-tangent loss) 'null)
        'loss_reference_frequency_mhz
        (or (dielectric-reference-frequency-mhz material model-frequency-mhz) 'null)
        'loss_range_mhz (or broad-range 'null)
        'loss_model_factor
        (if broad-range
            (or (broadband-loss-range-model-factor
                 (material-loss-reference-frequency loss))
                'null)
            'null)
        'relaxation_poles
        (if (eq? loss-kind 'relax)
            (for/list ([pole (in-list (material-loss-value loss))])
              (hash 'delta_epsilon (relaxation-pole-delta-epsilon pole)
                    'relaxation_time_s
                    (relaxation-pole-relaxation-time pole)))
            'null)
        'effective_loss_tangent_at_sweep_start
        (if loss
            (dielectric-effective-loss-tangent material start-mhz model-frequency-mhz)
            'null)
        'effective_loss_tangent_at_sweep_stop
        (if loss
            (dielectric-effective-loss-tangent material stop-mhz model-frequency-mhz)
            'null)))

(define (body-manifest body start-mhz stop-mhz)
  (hash 'representation
        (cond
          [(eq? (em-material-kind (exported-body-material body)) 'conductor)
           "rectilinear-conducting-boundary"]
          [(eq? (exported-body-form body) 'surface)
           "pec-boundary-surfaces"]
          [else "volume-stl"])
        'form (symbol->string (exported-body-form body))
        'material_source (symbol->string (exported-body-material-source body))
        'name (format "~a" (exported-body-name body))
        'file (or (exported-body-filename body) 'null)
        'sha1 (or (exported-body-sha1 body) 'null)
        'priority (exported-body-priority body)
        'material (material-manifest (exported-body-material body) start-mhz stop-mhz)
        'minimum (map exact->inexact (exported-body-minimum body))
        'maximum (map exact->inexact (exported-body-maximum body))
        'triangle_count (exported-body-triangles body)
        'metal_thickness_m (or (exported-body-metal-thickness body) 'null)
        'effective_metal_thickness_m
        (if (exported-body-metal-thickness body)
            (conductor-effective-sheet-thickness
             (exported-body-material body)
             (exported-body-metal-thickness body)
             (model-frequency))
            'null)
        'surface_facet_count (length (exported-body-surface-facets body))
        'surface_marks
        (for/list ([mark (in-list (exported-body-surface-marks body))])
          (hash
           'name (format "~a" (exported-surface-mark-name mark))
           'facets
           (for/list ([facet (in-list (exported-surface-mark-facets mark))])
             (hash
              'normal_axis
              (symbol->string
               (list-ref '(x y z) (exported-facet-plane-axis facet)))
              'normal_sign (exported-facet-normal-sign facet)
              'plane_coordinate_m (exported-facet-plane-coordinate facet)
              'points_solver_m (facet-points-3d facet)))))))

(define (axis-aligned-surface-facets who name solid)
  (define mesh (m:solid->mesh solid))
  (define vertices (m:mesh-vertices mesh))
  (for/list ([face (in-vector (m:mesh-triangles mesh))])
    (define points
      (for/list ([index (in-list (list (m:triangle-a face)
                                       (m:triangle-b face)
                                       (m:triangle-c face)))])
        (m-point->list (vector-ref vertices index))))
    (define scale
      (max 1 (for*/fold ([maximum 0]) ([point (in-list points)]
                                       [coordinate (in-list point)])
               (max maximum (abs coordinate)))))
    (define flat-axes
      (for/list ([axis (in-range 3)]
                 #:when
                 (<= (- (apply max (map (lambda (p) (list-ref p axis)) points))
                        (apply min (map (lambda (p) (list-ref p axis)) points)))
                     (* 1e-9 scale)))
        axis))
    (unless (= (length flat-axes) 1)
      (raise-arguments-error
       who
       "surface-exported bodies require every boundary facet to align with the Yee grid"
       "body" name "triangle" points))
    (define normal-axis (first flat-axes))
    (define in-plane-axes (remove normal-axis '(0 1 2)))
    (define origin (first points))
    (define u
      (for/list ([axis (in-range 3)])
        (if (= axis (first in-plane-axes)) 1 0)))
    (define v
      (for/list ([axis (in-range 3)])
        (if (= axis (second in-plane-axes)) 1 0)))
    (define n
      (for/list ([axis (in-range 3)])
        (if (= axis normal-axis) 1 0)))
    (define transform
      (for/list ([axis (in-range 3)])
        (list (list-ref u axis) (list-ref v axis) (list-ref n axis)
              (list-ref origin axis))))
    (define points-2d
      (for/list ([point (in-list points)])
        (list (- (list-ref point (first in-plane-axes))
                 (list-ref origin (first in-plane-axes)))
              (- (list-ref point (second in-plane-axes))
                 (list-ref origin (second in-plane-axes))))))
    (define ab (map - (second points) (first points)))
    (define ac (map - (third points) (first points)))
    (define cross-product
      (list (- (* (second ab) (third ac)) (* (third ab) (second ac)))
            (- (* (third ab) (first ac)) (* (first ab) (third ac)))
            (- (* (first ab) (second ac)) (* (second ab) (first ac)))))
    (exported-facet points-2d transform normal-axis
                    (list-ref origin normal-axis)
                    (if (negative? (list-ref cross-product normal-axis)) -1 1))))

(define (facet-points-3d facet)
  (for/list ([point (in-list (exported-facet-points-2d facet))])
    (for/list ([row (in-list (exported-facet-transform facet))])
      (+ (* (first row) (first point))
         (* (second row) (second point))
         (fourth row)))))

(define (point-in-triangle-2d? point triangle tolerance)
  (define (cross-2d a b c)
    (- (* (- (first b) (first a)) (- (second c) (second a)))
       (* (- (second b) (second a)) (- (first c) (first a)))))
  (define signs
    (for/list ([a (in-list triangle)]
               [b (in-list (append (rest triangle) (list (first triangle))))])
      (cross-2d a b point)))
  (or (andmap (lambda (value) (>= value (- tolerance))) signs)
      (andmap (lambda (value) (<= value tolerance)) signs)))

(define (facet-contained-in-mark? facet marked-facets)
  (define axis (exported-facet-plane-axis facet))
  (define in-plane-axes (remove axis '(0 1 2)))
  (define points (facet-points-3d facet))
  (define scale
    (max 1 (for*/fold ([maximum 0]) ([point (in-list points)]
                                     [coordinate (in-list point)])
             (max maximum (abs coordinate)))))
  (define tolerance (* scale 1e-8))
  (for/or ([marked (in-list marked-facets)]
           #:when (and (= axis (exported-facet-plane-axis marked))
                       (<= (abs (- (exported-facet-plane-coordinate facet)
                                   (exported-facet-plane-coordinate marked)))
                           tolerance)))
    (define marked-triangle
      (for/list ([point (in-list (facet-points-3d marked))])
        (map (lambda (coordinate-axis) (list-ref point coordinate-axis))
             in-plane-axes)))
    (for/and ([point (in-list points)])
      (point-in-triangle-2d?
       (map (lambda (coordinate-axis) (list-ref point coordinate-axis))
            in-plane-axes)
       marked-triangle tolerance))))

(define (export-surface-marks who body transform final-facets)
  (for/list ([mark (in-list (solid-body-surface-marks body))])
    (define transformed (m:transform (solid-surface-mark-solid mark) transform))
    (dynamic-wind
      void
      (lambda ()
        (define marked-facets
          (axis-aligned-surface-facets
           who (solid-surface-mark-name mark) transformed))
        (define surviving
          (filter (lambda (facet)
                    (facet-contained-in-mark? facet marked-facets))
                  final-facets))
        (when (null? surviving)
          (raise-arguments-error
           who
           "marked surface does not coincide with the completed body's boundary"
           "body" (solid-body-name body)
           "surface" (solid-surface-mark-name mark)))
        (exported-surface-mark (solid-surface-mark-name mark) surviving))
      (lambda () (m:solid-close! transformed)))))

(define (sheet-manifest sheet start-mhz stop-mhz)
  (hash 'representation "planar-polygon"
        'name (format "~a" (exported-sheet-name sheet))
        'priority (exported-sheet-priority sheet)
        'material (material-manifest (exported-sheet-material sheet) start-mhz stop-mhz)
        'thickness_m (or (exported-sheet-thickness sheet) 'null)
        'effective_thickness_m
        (if (and (exported-sheet-thickness sheet)
                 (memq (em-material-kind (exported-sheet-material sheet))
                        '(conductor conducting-sheet)))
            (conductor-effective-sheet-thickness
             (exported-sheet-material sheet)
             (exported-sheet-thickness sheet)
             (model-frequency))
            'null)
        'points_2d (map (lambda (point) (map exact->inexact point))
                        (exported-sheet-points-2d sheet))
        'polygons_2d
        (for/list ([polygon (in-list (exported-sheet-polygons-2d sheet))])
          (map (lambda (point) (map exact->inexact point)) polygon))
        'polygon_count (length (exported-sheet-polygons-2d sheet))
        'local_to_solver_transform (matrix->lists (exported-sheet-transform sheet))
        'minimum (map exact->inexact (exported-sheet-minimum sheet))
        'maximum (map exact->inexact (exported-sheet-maximum sheet))
        'mesh_edges (symbol->string (exported-sheet-mesh-edges sheet))))

(define (component-manifest component priority)
  (define-values (minimum maximum) (component-bounds component))
  (hash 'representation "lumped-element"
        'name (format "~a" (lumped-component-name component))
        'resistance_ohms (or (lumped-component-resistance component) 'null)
        'inductance_henries (or (lumped-component-inductance component) 'null)
        'capacitance_farads (or (lumped-component-capacitance component) 'null)
        'topology (symbol->string (lumped-component-topology component))
        'caps (lumped-component-caps component)
        'gap_m (lumped-component-gap component)
        'width_m (lumped-component-width component)
        'depth_m (lumped-component-depth component)
        'minimum_m (map exact->inexact minimum)
        'maximum_m (map exact->inexact maximum)
        'direction (map exact->inexact
                        (point->list (lumped-component-direction component)))
        'priority priority
        'priority_source
        (if (lumped-component-priority component) "explicit" "automatic")))

(define (json-safe value)
  (cond
    [(hash? value)
     (for/hash ([(key item) (in-hash value)])
       (values key (json-safe item)))]
    [(list? value) (map json-safe value)]
    [(and (number? value) (exact? value)) (exact->inexact value)]
    [else value]))

(define (write-manifest directory manifest)
  (define rktd-path (build-path directory "simulation-manifest.rktd"))
  (define json-path (build-path directory "simulation-manifest.json"))
  (call-with-output-file rktd-path
    #:exists 'truncate/replace
    (lambda (out) (write manifest out) (newline out)))
  (call-with-output-file json-path
    #:exists 'truncate/replace
    (lambda (out) (write-json (json-safe manifest) out) (newline out)))
  rktd-path)

(define (transform-and-export-bodies directory transform)
  (for/list ([body (in-list (model-bodies))]
             [index (in-naturals 1)])
    (unless (memq (em-material-kind (solid-body-material body))
                  '(pec dielectric conductor))
      (raise-arguments-error
       'openems-sweep
       "OpenEMS volume bodies must use PEC, dielectric, or conductor material"
       "body" (solid-body-name body)
       "material" (solid-body-material body)))
    (define transformed (m:transform (solid-body-solid body) transform))
    (dynamic-wind
      void
      (lambda ()
        (define conductor?
          (eq? (em-material-kind (solid-body-material body)) 'conductor))
        (define surface? (eq? (solid-body-form body) 'surface))
        (when (and surface?
                   (not (eq? (em-material-kind (solid-body-material body)) 'pec)))
          (raise-arguments-error
           'openems-sweep "surface-form bodies must use PEC"
           "body" (solid-body-name body)
           "material" (solid-body-material body)))
        (define boundary-export? (or conductor? surface?))
        ;; Keep a canonical triangle mesh for reports even when the solver
        ;; receives an axis-aligned polygon boundary instead of ImportSTL.
        (define filename (format "body-~a.stl" index))
        (define path (build-path directory filename))
        (m:write-stl transformed path #:name (sanitize-label (solid-body-name body)))
        (define-values (minimum maximum) (m:solid-bounds transformed))
        (define surface-facets
          (if (or boundary-export?
                  (pair? (solid-body-surface-marks body)))
              (axis-aligned-surface-facets
               'openems-sweep (solid-body-name body) transformed)
              '()))
        (exported-body
         (solid-body-name body)
         filename
         (solid-body-material body)
         (or (solid-body-priority body) 10)
         (m-point->list minimum)
         (m-point->list maximum)
         (file-sha1 path)
         (m:solid-num-triangles transformed)
         (solid-body-metal-thickness body)
         surface-facets
         (solid-body-form body)
         (solid-body-material-source body)
         (if (null? (solid-body-surface-marks body))
             '()
             (export-surface-marks
              'openems-sweep body transform surface-facets))))
      (lambda () (m:solid-close! transformed)))))

(define (list-subtract first second)
  (map - first second))

(define (transform-and-export-sheets transform)
  (for/list ([sheet (in-list (model-sheets))])
    (define polygons
      (for/list ([polygon (in-list (planar-sheet-polygons sheet))])
        (map (lambda (point) (transform-point transform point)) polygon)))
    (define boundaries
      (for/list ([boundary (in-list (planar-sheet-boundaries sheet))])
        (map (lambda (point) (transform-point transform point)) boundary)))
    ;; Use the sheet's authoritative outline to establish a stable local
    ;; frame. Its fill polygons may have been triangulated for concavity.
    (define points
      (map (lambda (point) (transform-point transform point))
           (planar-sheet-points sheet)))
    (define origin (first points))
    (define u (normalize 'openems-sweep (list-subtract (second points) origin)))
    (define transformed-normal
      (normalize 'openems-sweep
                 (transform-vector transform (planar-sheet-normal sheet))))
    ;; Recompute v from n and u to remove floating-point drift while retaining
    ;; the source polygon's orientation in its local XY plane.
    (define v (normalize 'openems-sweep (cross transformed-normal u)))
    (define points-2d
      (for/list ([point (in-list points)])
        (define offset (list-subtract point origin))
        (list (dot offset u) (dot offset v))))
    (define (project-polygon polygon)
      (for/list ([point (in-list polygon)])
        (define offset (list-subtract point origin))
        (list (dot offset u) (dot offset v))))
    (define polygons-2d (map project-polygon polygons))
    (define boundaries-2d (map project-polygon boundaries))
    ;; The polygon lives in local z=0, so the transform's basis columns are u,
    ;; v, and n; csx-matrix-string serializes the matrix row-major for CSXCAD.
    (define local-to-solver
      (list (list (first u) (first v) (first transformed-normal) (first origin))
            (list (second u) (second v) (second transformed-normal) (second origin))
            (list (third u) (third v) (third transformed-normal) (third origin))))
    (define all-points (append* polygons))
    (define minimum
      (for/list ([axis (in-range 3)]) (apply min (map (lambda (p) (list-ref p axis)) all-points))))
    (define maximum
      (for/list ([axis (in-range 3)]) (apply max (map (lambda (p) (list-ref p axis)) all-points))))
    (exported-sheet (planar-sheet-name sheet)
                    (planar-sheet-material sheet)
                    (or (planar-sheet-priority sheet) 10)
                    points-2d local-to-solver minimum maximum
                    (planar-sheet-mesh-edges sheet)
                    (planar-sheet-thickness sheet)
                    polygons-2d boundaries-2d
                    (planar-sheet-trace-width sheet)
                    (and (tapered-planar-sheet? sheet)
                         (tapered-planar-sheet-spacing sheet))
                    (short-planar-sheet? sheet))))

(define (geometry-minimum geometry)
  (if (exported-body? geometry)
      (exported-body-minimum geometry)
      (exported-sheet-minimum geometry)))

(define (geometry-maximum geometry)
  (if (exported-body? geometry)
      (exported-body-maximum geometry)
      (exported-sheet-maximum geometry)))

(define (geometry-material geometry)
  (if (exported-body? geometry)
      (exported-body-material geometry)
      (exported-sheet-material geometry)))

(define (geometry-priority geometry)
  (if (exported-body? geometry)
      (exported-body-priority geometry)
      (exported-sheet-priority geometry)))

(define (bounds-intersect? geometry minimum maximum [relative-tolerance 1e-12])
  (for/and ([low (in-list (geometry-minimum geometry))]
            [high (in-list (geometry-maximum geometry))]
            [other-low (in-list minimum)]
            [other-high (in-list maximum)])
    (define tolerance
      (* relative-tolerance
         (max 1 (abs low) (abs high) (abs other-low) (abs other-high))))
    (and (<= low (+ other-high tolerance))
         (<= other-low (+ high tolerance)))))

(define (oriented-box-bounds center-point direction-point u-point v-point
                             gap width depth)
  (define center (point->list center-point))
  (define axes
    (list (point->list u-point) (point->list v-point)
          (point->list direction-point)))
  (define half-extents
    (list (/ width 2) (/ depth 2) (/ gap 2)))
  (define corners
    (for*/list ([u-sign (in-list '(-1 1))]
                [v-sign (in-list '(-1 1))]
                [d-sign (in-list '(-1 1))])
      (for/list ([coordinate (in-list center)] [axis-index (in-naturals)])
        (+ coordinate
           (for/sum ([axis (in-list axes)]
                     [extent (in-list half-extents)]
                     [sign (in-list (list u-sign v-sign d-sign))])
             (* sign extent (list-ref axis axis-index)))))))
  (values (for/list ([axis (in-range 3)])
            (apply min (map (lambda (corner) (list-ref corner axis)) corners)))
          (for/list ([axis (in-range 3)])
            (apply max (map (lambda (corner) (list-ref corner axis)) corners)))))

(define (port-bounds port)
  (oriented-box-bounds
   (lumped-port-center port) (lumped-port-direction port)
   (lumped-port-transverse-u port) (lumped-port-transverse-v port)
   (lumped-port-gap port) (lumped-port-width port) (lumped-port-depth port)))

(define (component-bounds component)
  (oriented-box-bounds
   (lumped-component-center component) (lumped-component-direction component)
   (lumped-component-transverse-u component)
   (lumped-component-transverse-v component)
   (lumped-component-gap component) (lumped-component-width component)
   (lumped-component-depth component)))

(define (derive-port-priority geometry port)
  ;; A lumped port must replace dielectric inside its box, while the metal at
  ;; either terminal must remain authoritative.  Follow the ordering used by
  ;; the OpenEMS patch reference: dielectric < port < conductor.  Restrict the
  ;; calculation to geometry touching the port so unrelated scene priorities
  ;; do not constrain it.
  (or
   (lumped-port-priority port)
   (let ()
     (define-values (minimum maximum) (port-bounds port))
     (define touching
       (filter (lambda (item) (bounds-intersect? item minimum maximum)) geometry))
     (define dielectric-priorities
       (for/list ([item (in-list touching)]
                  #:when (eq? (em-material-kind (geometry-material item))
                              'dielectric))
         (geometry-priority item)))
     (define conductor-priorities
       (for/list ([item (in-list touching)]
                  #:when (memq (em-material-kind (geometry-material item))
                               '(pec conductor conducting-sheet)))
         (geometry-priority item)))
     (cond
       [(and (pair? dielectric-priorities) (pair? conductor-priorities))
        (define dielectric-priority (apply max dielectric-priorities))
        (define conductor-priority (apply min conductor-priorities))
        (unless (>= (- conductor-priority dielectric-priority) 2)
          (raise-user-error
           'openems-sweep
           (string-append
            "geometry touching the port must leave an integer priority between "
            "the dielectric and conductor priorities")
           "dielectric priority" dielectric-priority
           "conductor priority" conductor-priority))
        (quotient (+ dielectric-priority conductor-priority) 2)]
       [(pair? conductor-priorities) (sub1 (apply min conductor-priorities))]
       [(pair? dielectric-priorities) (add1 (apply max dielectric-priorities))]
       [else 10]))))

(define (derive-component-priority geometry component)
  (or
   (lumped-component-priority component)
   (let ()
     (define-values (minimum maximum) (component-bounds component))
     (define touching
       (filter (lambda (item) (bounds-intersect? item minimum maximum)) geometry))
     (define dielectric-priorities
       (for/list ([item (in-list touching)]
                  #:when (eq? (em-material-kind (geometry-material item))
                              'dielectric))
         (geometry-priority item)))
     (define conductor-priorities
       (for/list ([item (in-list touching)]
                  #:when (memq (em-material-kind (geometry-material item))
                               '(pec conductor conducting-sheet)))
         (geometry-priority item)))
     (cond
       [(and (pair? dielectric-priorities) (pair? conductor-priorities))
        (define dielectric-priority (apply max dielectric-priorities))
        (define conductor-priority (apply min conductor-priorities))
        (unless (>= (- conductor-priority dielectric-priority) 2)
          (raise-user-error
           'openems-sweep
           (string-append
            "geometry touching lumped element ~a must leave an integer "
            "priority between dielectric and conductor priorities")
           (lumped-component-name component)))
        (quotient (+ dielectric-priority conductor-priority) 2)]
       [(pair? conductor-priorities) (sub1 (apply min conductor-priorities))]
       [(pair? dielectric-priorities) (add1 (apply max dielectric-priorities))]
       [else 10]))))

(define (validate-component-contacts! geometry components)
  ;; Bounding boxes can prove that a terminal is disconnected. A positive
  ;; bounding-box match for an arbitrary STL is only a candidate, so OpenEMS
  ;; remains the final authority for more intricate contact geometry.
  (for ([component (in-list components)])
    (define axis
      (signed-axis-index (point->list (lumped-component-direction component))))
    (define-values (minimum maximum) (component-bounds component))
    (for ([face (in-list (list (list-ref minimum axis)
                               (list-ref maximum axis)))])
      (define terminal-min (list-set minimum axis (- face 1e-12)))
      (define terminal-max (list-set maximum axis (+ face 1e-12)))
      (define conductors
        (filter
         (lambda (item)
           (and (memq (em-material-kind (geometry-material item))
                      '(pec conductor conducting-sheet))
                (bounds-intersect? item terminal-min terminal-max)))
         geometry))
      (when (null? conductors)
        (raise-user-error
         'openems-sweep
         "lumped element ~a has a terminal that does not touch conductive geometry"
         (lumped-component-name component))))))

(define (axis-values geometry accessor axis)
  (for/list ([item (in-list geometry)])
    (list-ref (accessor item) axis)))

(define (exported-sheet-points-3d sheet)
  (for/list ([point (in-list (exported-sheet-points-2d sheet))])
    (transform-point (exported-sheet-transform sheet)
                     (point3 (first point) (second point) 0))))

(define (exported-sheet-boundaries-3d sheet)
  (for/list ([boundary (in-list (exported-sheet-boundaries-2d sheet))])
    (for/list ([point (in-list boundary)])
      (transform-point (exported-sheet-transform sheet)
                       (point3 (first point) (second point) 0)))))

(define (near? first second [scale 1])
  (<= (abs (- first second)) (* 1e-9 (max 1 scale))))

(define (metal-sheet-plane-axis sheet)
  (unless (memq (em-material-kind (exported-sheet-material sheet))
                '(pec conductor conducting-sheet))
    (raise-arguments-error
     'openems-sweep
     "metal edge treatment requires a PEC or conducting sheet"
     "sheet" (exported-sheet-name sheet)))
  (define minimum (exported-sheet-minimum sheet))
  (define maximum (exported-sheet-maximum sheet))
  (define extents (map - maximum minimum))
  (define scale (apply max extents))
  (define flat-axes
    (for/list ([extent (in-list extents)] [axis (in-naturals)]
               #:when (near? extent 0 scale))
      axis))
  (unless (= (length flat-axes) 1)
    (raise-arguments-error
     'openems-sweep
     "metal edge treatment requires an axis-aligned planar sheet"
     "sheet" (exported-sheet-name sheet)))
  (first flat-axes))

(define (boundary-segments-3d sheet)
  (append*
   (for/list ([boundary (in-list (exported-sheet-boundaries-3d sheet))])
     (map list boundary (append (rest boundary) (list (first boundary)))))))

(define (segment-varying-axes segment)
  (define first-point (first segment))
  (define second-point (second segment))
  (define scale
    (max 1 (apply max (map abs (append first-point second-point)))))
  (for/list ([axis (in-range 3)]
             #:unless (near? (list-ref first-point axis)
                             (list-ref second-point axis) scale))
    axis))

(define (sheet-has-oblique-edges? sheet)
  (for/or ([segment (in-list (boundary-segments-3d sheet))])
    (> (length (segment-varying-axes segment)) 1)))

(define (trace-mesh-treatment sheet)
  (define segments (boundary-segments-3d sheet))
  (define aligned-count
    (count (lambda (segment)
             (= (length (segment-varying-axes segment)) 1))
           segments))
  (cond [(= aligned-count (length segments)) 'ideal-orthogonal]
        [(zero? aligned-count) 'oblique]
        [else 'hybrid]))

(define (point-in-loop? point loop)
  (define x (first point))
  (define y (second point))
  (odd?
   (for/sum ([a (in-list loop)]
             [b (in-list (append (rest loop) (list (first loop))))])
     (if (and (not (eq? (> (second a) y) (> (second b) y)))
              (< x (+ (first a)
                      (* (- y (second a))
                         (/ (- (first b) (first a))
                            (- (second b) (second a)))))))
         1 0))))

(define (point-in-sheet-region? sheet point-3d)
  (define transform (exported-sheet-transform sheet))
  (define origin (map fourth transform))
  (define u (map first transform))
  (define v (map second transform))
  (define offset (map - point-3d origin))
  (define point-2d (list (dot offset u) (dot offset v)))
  (odd?
   (for/sum ([boundary (in-list (exported-sheet-boundaries-2d sheet))])
     (if (point-in-loop? point-2d boundary) 1 0))))

(define (covered-metal-seam? neighbors segment axis exterior-point)
  ;; Keep partially exposed boundaries. Neighboring copper may cover the
  ;; full segment with more than one collinear edge, as at a split T.
  (define varying-axis (first (segment-varying-axes segment)))
  (define (limits edge)
    (sort (map (lambda (point) (list-ref point varying-axis)) edge) <))
  (match-define (list low high) (limits segment))
  (define coordinate (list-ref (first segment) axis))
  (define coverage
    (for*/list ([neighbor (in-list neighbors)]
                [edge (in-list (boundary-segments-3d neighbor))]
                #:when (and (equal? (segment-varying-axes edge) (list varying-axis))
                            (near? (list-ref (first edge) axis) coordinate)))
      (match-define (list other-low other-high) (limits edge))
      (define start (max low other-low))
      (define end (min high other-high))
      (and (< start end)
           (point-in-sheet-region?
            neighbor (list-set exterior-point varying-axis (/ (+ start end) 2)))
           (cons start end))))
  (define reached
    (for/fold ([reached low]) ([interval (in-list (sort (filter values coverage) < #:key car))]
                              #:break (and (> (car interval) reached)
                                           (not (near? (car interval) reached))))
      (max reached (cdr interval))))
  (near? reached high))

(define (metal-boundary-edges-for-axis sheet axis resolution neighbors)
  (define plane-axis (metal-sheet-plane-axis sheet))
  (if (= axis plane-axis)
      '()
      (filter values
       (for/list ([segment (in-list (boundary-segments-3d sheet))]
                 #:when
                 (let ([varying (segment-varying-axes segment)])
                   (and (= (length varying) 1)
                        (not (= (first varying) axis)))))
        (define first-point (first segment))
        (define second-point (second segment))
        (define coordinate (list-ref first-point axis))
        (define midpoint (map (lambda (a b) (/ (+ a b) 2))
                              first-point second-point))
        (define probe-distance (/ resolution 20))
        (define plus (list-set midpoint axis (+ coordinate probe-distance)))
        (define minus (list-set midpoint axis (- coordinate probe-distance)))
        (define plus-inside? (point-in-sheet-region? sheet plus))
        (define minus-inside? (point-in-sheet-region? sheet minus))
        (define side
          (cond [(and plus-inside? (not minus-inside?)) 'low]
                [(and minus-inside? (not plus-inside?)) 'high]
                ;; Degenerate probes can occur at a nearby corner.
                [else 'exact]))
        (and (or (eq? side 'exact)
                 (not (covered-metal-seam?
                       neighbors segment axis (if (eq? side 'low) minus plus))))
             (list sheet side coordinate))))))

(define (metal-edge-sheets geometry)
  (filter (lambda (item)
            (and (exported-sheet? item)
                 (eq? (exported-sheet-mesh-edges item) 'metal)))
          geometry))

(define (ordinary-geometry-axis-values geometry axis)
  (append*
   (for/list ([item (in-list geometry)])
     (cond
       [(and (exported-sheet? item)
             (eq? (exported-sheet-mesh-edges item) 'metal))
        (define normal-axis (metal-sheet-plane-axis item))
        ;; The sheet elevation remains an exact material boundary. Its
        ;; in-plane edges are represented only by the shifted metal-edge pair.
        (if (= axis normal-axis)
            (list (list-ref (exported-sheet-minimum item) axis))
            '())]
       [(and (exported-sheet? item) (exported-sheet-trace-width item))
        ;; Exact traces retain inside corners and hole edges as well as bounds.
        (append (list (list-ref (exported-sheet-minimum item) axis)
                      (list-ref (exported-sheet-maximum item) axis))
                (metal-boundary-coordinates-for-axis item axis))]
       [(and (exported-body? item)
             (or (eq? (em-material-kind (exported-body-material item)) 'conductor)
                 (eq? (exported-body-form item) 'surface)))
        (remove-duplicates
         (for/list ([facet (in-list (exported-body-surface-facets item))]
                    #:when (= axis (exported-facet-plane-axis facet)))
           (exported-facet-plane-coordinate facet)))]
       [else
        (list (list-ref (geometry-minimum item) axis)
              (list-ref (geometry-maximum item) axis))]))))

(define (trace-metal-edge-resolution sheet resolution minimum-trace-cells)
  (define trace-width (exported-sheet-trace-width sheet))
  (if trace-width
      (min resolution (/ trace-width minimum-trace-cells))
      resolution))

(define (metal-edge-axis-values geometry axis resolution minimum-trace-cells
                                fixed-values)
  ;; DetectEdges/AddEdges2Grid place two grid lines around each 2-D metal
  ;; boundary: resolution/3 inside and 2*resolution/3 outside. If another
  ;; required line would make either shifted line excessively close, retain
  ;; the exact edge instead of creating a pathological sliver cell.
  (define sheets (metal-edge-sheets geometry))
  (define authored-edges
    (append*
     (for/list ([sheet (in-list sheets)]
                #:unless (= axis (metal-sheet-plane-axis sheet)))
       (define plane (metal-sheet-plane-axis sheet))
       (define neighbors
         (for/list ([other (in-list sheets)]
                    #:when (and (not (eq? sheet other))
                                (= plane (metal-sheet-plane-axis other))
                                (near? (list-ref (exported-sheet-minimum sheet) plane)
                                       (list-ref (exported-sheet-minimum other) plane))
                                (equal? (exported-sheet-material sheet)
                                        (exported-sheet-material other))
                                (equal? (exported-sheet-thickness sheet)
                                        (exported-sheet-thickness other))))
           other))
       (metal-boundary-edges-for-axis
        sheet axis
        (trace-metal-edge-resolution
         sheet resolution minimum-trace-cells)
        neighbors))))
  ;; Identical oriented edges, including the outside edge of a split trace,
  ;; should contribute one pair. Keep the finest requested resolution.
  (define (requested-resolution edge)
    (trace-metal-edge-resolution (first edge) resolution minimum-trace-cells))
  (define edges
    (remove-duplicates
     (sort authored-edges < #:key requested-resolution)
     (lambda (a b) (and (eq? (second a) (second b))
                        (near? (third a) (third b))))))
  (define-values (_existing added)
    (for/fold ([existing fixed-values] [added '()]) ([edge (in-list edges)])
      (match-define (list sheet side coordinate) edge)
      (define edge-resolution
        ;; Facing edges can each place a line 2/3 of a local step into the
        ;; gap. Leave at least one full step between those lines.
        (for/fold ([step (requested-resolution edge)]) ([other (in-list edges)]
                                                       #:unless (near? coordinate (third other)))
          (min step (* 3/7 (abs (- coordinate (third other)))))))
      (define minimum-separation (/ edge-resolution 4))
      (define candidates
        (case side
          [(low) (list (- coordinate (* 2/3 edge-resolution))
                       (+ coordinate (/ edge-resolution 3)))]
          [(high) (list (- coordinate (/ edge-resolution 3))
                        (+ coordinate (* 2/3 edge-resolution)))]
          [else (list coordinate)]))
      (define conflict?
        (for/or ([candidate (in-list candidates)])
          (for/or ([line (in-list existing)])
            (< (abs (- candidate line)) minimum-separation))))
      (if conflict?
          (let ([nearby-edge-line?
                 (for/or ([line (in-list existing)])
                   (< (abs (- coordinate line)) minimum-separation))])
            (eprintf
             (string-append
              "OpenEMS mesh warning: metal-edge lines for sheet ~a at ~a m "
              "would be too close to another required line; ~a on this axis\n")
             (exported-sheet-name sheet) coordinate
             (if nearby-edge-line?
                 "using the nearby existing line"
                 "using the exact edge"))
            (if nearby-edge-line?
                (values existing added)
                (values (cons coordinate existing) (cons coordinate added))))
          (values (append candidates existing) (append candidates added)))))
  added)

(define (metal-boundary-coordinates-for-axis sheet axis)
  (define plane-axis (metal-sheet-plane-axis sheet))
  (if (= axis plane-axis)
      '()
      (remove-duplicates
       (for/list ([segment (in-list (boundary-segments-3d sheet))]
                  #:when
                  (let ([varying (segment-varying-axes segment)])
                    (and (= (length varying) 1)
                         (not (= (first varying) axis)))))
         (list-ref (first segment) axis))
       =)))

(define (boundary-coincident-with-metal-edge?
         geometry minimum maximum axis coordinate)
  (for/or ([sheet (in-list (metal-edge-sheets geometry))]
           #:when (bounds-intersect? sheet minimum maximum))
    (for/or ([edge-coordinate
              (in-list (metal-boundary-coordinates-for-axis sheet axis))])
      (near? coordinate edge-coordinate
             (max 1 (abs coordinate) (abs edge-coordinate))))))

(define (terminal-mesh-axis-values geometry minimum maximum direction axis)
  (define direction-axis (signed-axis-index (point->list direction)))
  (for/list ([coordinate (in-list (list (list-ref minimum axis)
                                        (list-ref maximum axis)))]
             #:unless (and (not (= axis direction-axis))
                           (boundary-coincident-with-metal-edge?
                            geometry minimum maximum axis coordinate)))
    coordinate))

(define (microstrip-probe-spacing port)
  (define offset (microstrip-port-reference-offset port))
  (/ (min (lumped-port-gap port) offset
          (- (microstrip-port-straight-length port) offset))
     2))

(define (microstrip-mesh-axis-values ports axis)
  (append*
   (for/list ([port (in-list ports)] #:when (microstrip-port? port))
     (define along (point->list (lumped-port-transverse-u port)))
     (define reference (list-ref (point->list (lumped-port-center port)) axis))
     (cond
       [(= axis (signed-axis-index along))
        (define probe-step (microstrip-probe-spacing port))
        (list (list-ref (point->list (port-feed-center port)) axis)
              (- reference probe-step) reference (+ reference probe-step))]
       [(= axis (signed-axis-index (point->list (lumped-port-transverse-v port))))
        (list reference)]
       [else '()]))))

(define (port-mesh-axis-values geometry ports axis)
  (append
   (microstrip-mesh-axis-values ports axis)
   (append*
    (for/list ([port (in-list ports)])
      (define-values (minimum maximum) (port-bounds port))
      (terminal-mesh-axis-values geometry minimum maximum
                                 (lumped-port-direction port) axis)))))

(define (trace-refinement-axis-values geometry axis minimum-trace-cells)
  (append*
   (for/list ([sheet (in-list geometry)]
              #:when (and (exported-sheet? sheet)
                          (exported-sheet-trace-width sheet)
                          (not (exported-sheet-taper-spacing sheet))
                          (sheet-has-oblique-edges? sheet))
              #:unless (= axis (metal-sheet-plane-axis sheet)))
     (define low (list-ref (exported-sheet-minimum sheet) axis))
     (define high (list-ref (exported-sheet-maximum sheet) axis))
     (define target (/ (exported-sheet-trace-width sheet)
                       minimum-trace-cells))
     (define count (max 1 (ceiling (/ (- high low) target))))
     ;; These are width-resolution helpers, not geometric boundary locks.
     ;; Keeping the bounding endpoints out avoids putting an exact grid line
     ;; back on an orthogonal edge that already received a 1/3--2/3 pair.
     (for/list ([index (in-range 1 count)])
       (+ low (* (- high low) (/ index count)))))))

;; A wavelength-sized mesh is sufficient along a straight, grid-aligned PEC
;; wire, but it can make a thin bent or oblique capsule path disappear into a
;; few poorly connected staircase cells.  Refine only axes traversed by an
;; oblique wire edge, using the thinnest participating wire diameter as the
;; maximum spacing.  Axis-aligned paths instead contribute their transverse
;; capsule boundaries at each distinct centerline coordinate.  This keeps an
;; ordinary dipole inexpensive while giving loops and curved wire antennas a
;; continuous Cartesian current path.
(define (legacy-wire-refinement-axis-values edges transform axis)
  (define transformed
    (for/list ([edge (in-list edges)])
      (define start
        (transform-point transform (vertex-point (wire-edge-start edge))))
      (define stop
        (transform-point transform (vertex-point (wire-edge-end edge))))
      (list edge start stop)))
  (define (varying-axes item)
    (match-define (list _edge start stop) item)
    (define scale (max 1 (apply max (map abs (append start stop)))))
    (for/list ([coordinate (in-range 3)]
               #:unless (near? (list-ref start coordinate)
                               (list-ref stop coordinate) scale))
      coordinate))
  (define oblique
    (filter (lambda (item)
              (define varying (varying-axes item))
              (and (> (length varying) 1) (member axis varying)))
            transformed))
  (if (pair? oblique)
      (let* ([diameter
              (apply min
                     (map (lambda (item)
                            (wire-edge-diameter (first item)))
                          oblique))]
             [low
              (apply min
                     (for/list ([item (in-list transformed)])
                       (- (min (list-ref (second item) axis)
                               (list-ref (third item) axis))
                          (/ (wire-edge-diameter (first item)) 2))))]
             [high
              (apply max
                     (for/list ([item (in-list transformed)])
                       (+ (max (list-ref (second item) axis)
                               (list-ref (third item) axis))
                          (/ (wire-edge-diameter (first item)) 2))))]
             [first-index (add1 (floor (/ low diameter)))]
             [past-index (ceiling (/ high diameter))])
        ;; Align helpers to global diameter multiples.  Redistributing them
        ;; between tessellated capsule extrema can place a helper a few
        ;; micrometres from a port face or polygon facet.  SmoothMeshLines then
        ;; grades toward that accidental sliver and collapses the FDTD
        ;; timestep.  A stable global lattice has the same resolution without
        ;; inheriting tessellation roundoff.
        (for/list ([index (in-range first-index past-index)])
          (* index diameter)))
      (remove-duplicates
       (append*
        (for/list ([item (in-list transformed)]
                   #:when (not (member axis (varying-axes item))))
          (match-define (list edge start _stop) item)
          (define center (list-ref start axis))
          (define radius (/ (wire-edge-diameter edge) 2))
          (list (- center radius) (+ center radius))))
       =)))

(define (subdivide-span low high maximum-spacing)
  (define count (max 1 (ceiling (/ (- high low) maximum-spacing))))
  (for/list ([index (in-range (add1 count))])
    (+ low (* (- high low) (/ index count)))))

;; Reference-wire meshing resolves the finite capsule diameter and a uniform
;; air halo while avoiding needless fine cells along a straight wire run.
;; Every endpoint receives a longitudinal neighborhood so feed gaps, free ends,
;; junctions, and bends are resolved. An oblique edge varies on more than one
;; Cartesian axis; stair-stepping therefore requires its complete projection
;; on every varying axis to use the wire pitch. This can intentionally become
;; very expensive, which is why the profile is opt-in and supports dry runs.
(define (reference-wire-refinement-axis-values
         edges transform axis minimum-wire-cells wire-halo-radii)
  (define transformed
    (for/list ([edge (in-list edges)])
      (define start
        (transform-point transform (vertex-point (wire-edge-start edge))))
      (define stop
        (transform-point transform (vertex-point (wire-edge-end edge))))
      (list edge start stop)))
  (define (varying-axes item)
    (match-define (list _edge start stop) item)
    (define scale (max 1 (apply max (map abs (append start stop)))))
    (for/list ([coordinate (in-range 3)]
               #:unless (near? (list-ref start coordinate)
                               (list-ref stop coordinate) scale))
      coordinate))
  (define values
    (remove-duplicates
     (append*
      (for/list ([item (in-list transformed)])
        (match-define (list edge start stop) item)
        (define radius (/ (wire-edge-diameter edge) 2))
        (define pitch (/ (wire-edge-diameter edge) minimum-wire-cells))
        (define halo (* wire-halo-radii radius))
        (define varying (varying-axes item))
        (define feed-coordinate
          (and (wire-edge-feed? edge)
               (case (wire-edge-feed-location edge)
                 [(start) (list-ref start axis)]
                 [(center) (/ (+ (list-ref start axis)
                                  (list-ref stop axis))
                               2)]
                 [(end) (list-ref stop axis)])))
        (define feed-gap
          (and feed-coordinate
               (max (/ (model-wavelength) 1000) radius)))
        (cond
          ;; Transverse cross-section and air halo.
          [(not (member axis varying))
           (define center (list-ref start axis))
           (subdivide-span (- center halo) (+ center halo) pitch)]
          ;; Oblique stair-step path plus endpoint neighborhoods.
          [(> (length varying) 1)
           (subdivide-span
            (- (min (list-ref start axis) (list-ref stop axis)) halo)
            (+ (max (list-ref start axis) (list-ref stop axis)) halo)
            pitch)]
          ;; Straight run: only its two longitudinal endpoint neighborhoods.
          [else
           (append
            (subdivide-span (- (list-ref start axis) halo)
                            (+ (list-ref start axis) halo) pitch)
            (subdivide-span (- (list-ref stop axis) halo)
                            (+ (list-ref stop axis) halo) pitch)
            (if feed-coordinate
                ;; The port terminal planes are mandatory mesh coordinates.
                ;; Grow the fine lattice outward from those exact faces so a
                ;; center-anchored helper cannot create sub-pitch sliver cells
                ;; beside the feed gap.
                (let* ([half-gap (/ feed-gap 2)]
                       [extent (max halo half-gap)])
                  (append
                   (subdivide-span (- feed-coordinate extent)
                                   (- feed-coordinate half-gap) pitch)
                   (subdivide-span (+ feed-coordinate half-gap)
                                   (+ feed-coordinate extent) pitch)))
                '()))])))
     =))
  ;; Helpers from nearby endpoints can carry different sub-pitch offsets.
  ;; Passing both lattices to SmoothMeshLines creates accidental sliver cells
  ;; and can multiply the whole axis. These coordinates are numerical helpers,
  ;; not authored boundaries, so retain one representative whenever two are
  ;; closer than half the finest requested wire pitch.
  (define minimum-pitch
    (apply min
           (for/list ([edge (in-list edges)])
             (/ (wire-edge-diameter edge) minimum-wire-cells))))
  (reverse
   (for/fold ([kept '()]) ([value (in-list (sort values <))])
     (if (and (pair? kept)
              (< (- value (car kept)) (/ minimum-pitch 2)))
         kept
         (cons value kept)))))

(define (wire-refinement-axis-values
         edges transform axis minimum-wire-cells wire-halo-radii)
  (if minimum-wire-cells
      (reference-wire-refinement-axis-values
       edges transform axis minimum-wire-cells wire-halo-radii)
      (legacy-wire-refinement-axis-values edges transform axis)))

(define (dielectric-subdivision-values geometry axis max-resolution
                                       minimum-dielectric-cells)
  ;; SmoothMeshLines limits large cells but does not guarantee that an
  ;; electrically thin material gets enough cells between its interfaces.
  ;; Add interior critical coordinates only where the wavelength-based limit
  ;; would otherwise permit fewer than the minimum number of cells.  In the
  ;; port-aligned solver coordinates this gives an ordinary planar substrate
  ;; the requested number of cells through its thickness without imposing that
  ;; resolution on the entire simulation domain.
  (append*
   (for/list ([item (in-list geometry)]
              #:when
              (and (exported-body? item)
                   (eq? (em-material-kind (exported-body-material item))
                        'dielectric)))
     (define low (list-ref (exported-body-minimum item) axis))
     (define high (list-ref (exported-body-maximum item) axis))
     (define extent (- high low))
     (if (and (positive? extent)
              (< extent
                 (* minimum-dielectric-cells max-resolution)))
         (for/list ([index
                     (in-range 1 minimum-dielectric-cells)])
           (+ low (* extent
                     (/ index minimum-dielectric-cells))))
         '()))))

(define (pec-solid-subdivision-values geometry axis max-resolution)
  ;; A PEC volume represented by an STL must occupy at least one complete Yee
  ;; interval. SmoothMeshLines limits spacing, but a thin wall with only its
  ;; two boundary coordinates can otherwise be represented by one ambiguous
  ;; cell. Add the one interior coordinate needed for the revision-1 two-cell
  ;; guarantee. Hollow CSG differences should use `form surface` or separate
  ;; wall solids because their bounding box does not reveal wall thickness.
  (append*
   (for/list ([item (in-list geometry)]
              #:when
              (and (exported-body? item)
                   (eq? (em-material-kind (exported-body-material item)) 'pec)
                   (eq? (exported-body-form item) 'solid)))
     (define low (list-ref (exported-body-minimum item) axis))
     (define high (list-ref (exported-body-maximum item) axis))
     (define extent (- high low))
     (if (and (positive? extent)
              (< extent (* minimum-pec-solid-cells max-resolution)))
         (list (+ low (/ extent 2)))
         '()))))

(define (mesh-constraint-axis-values constraints axis)
  (for/list ([constraint (in-list constraints)]
             #:when (member axis (exported-mesh-constraint-axes constraint)))
    (list-ref (exported-mesh-constraint-solver-point constraint) axis)))

;; Turtle motion, rotations, and independently transformed geometry can arrive
;; at the same intended coordinate through different floating-point operation
;; sequences.  Passing both representations to SmoothMeshLines makes it grade
;; outward from an effectively zero-width cell, sometimes adding hundreds of
;; spurious lines.  Coalesce only differences consistent with accumulated
;; binary64 roundoff.  A wavelength-derived tolerance would be unsafe here:
;; electrically small gaps and metal thicknesses may be intentional.
(define binary64-epsilon (expt 2.0 -52))

(define (mesh-coordinate-roundoff-close? left right max-resolution)
  (define numerical-scale
    (max (abs left) (abs right) max-resolution))
  (<= (abs (- left right))
      (* 128 binary64-epsilon numerical-scale)))

(define (coalesce-nearby-mesh-values values max-resolution)
  (reverse
   (for/fold ([kept '()]) ([value (in-list (sort values <))])
     (if (and (pair? kept)
              (mesh-coordinate-roundoff-close?
               (car kept) value max-resolution))
         kept
         (cons value kept)))))

;; The first and last vertices share the input edge. Their direction
;; still identifies the transverse axis after rotation into solver coordinates.
(define (taper-axis-band sheet axis max-resolution minimum-trace-cells)
  (match-define (list (list a _ _ d)) (exported-sheet-boundaries-3d sheet))
  (define transverse (normalize 'openems-sweep (map - a d)))
  (define transversal (min 1 (abs (list-ref transverse axis))))
  (define spacing (exported-sheet-taper-spacing sheet))
  (define fringe (* spacing transversal))
  (define along-step
    (min max-resolution (/ (exported-sheet-trace-width sheet) minimum-trace-cells)))
  (define across-step (min along-step (/ spacing minimum-trace-cells)))
  (list (- (list-ref (exported-sheet-minimum sheet) axis) fringe)
        (+ (list-ref (exported-sheet-maximum sheet) axis) fringe)
        (+ (* (- 1 transversal) along-step) (* transversal across-step))))

(define (refine-taper-band existing lower upper step)
  ;; Prefer the nearest established coordinate when the requested edge of a
  ;; refinement band would create a short interval. Then subdivide established
  ;; intervals rather than superimposing another independent uniform grid.
  (define (snap value lines)
    (define nearest (argmin (lambda (line) (abs (- line value))) lines))
    (if (< (abs (- nearest value)) (/ step 2)) nearest value))
  (define start (snap lower existing))
  (define with-start (cons start existing))
  (define stop (snap upper with-start))
  (define cuts (sort (remove-duplicates (cons stop with-start) =) <))
  (append
   cuts
   (append*
    (for/list ([a (in-list cuts)] [b (in-list (rest cuts))]
               #:when (<= start a b stop))
      (define count (ceiling (/ (- b a) step)))
      (for/list ([i (in-range 1 count)])
        (+ a (* (- b a) (/ i count))))))))

(define (taper-refinement-axis-values geometry axis base domain-min domain-max
                                      max-resolution minimum-trace-cells)
  (define bands
    (for/list ([sheet (in-list geometry)]
               #:when (and (exported-sheet? sheet)
                           (exported-sheet-taper-spacing sheet)
                           (not (= axis (metal-sheet-plane-axis sheet)))))
      (taper-axis-band sheet axis max-resolution minimum-trace-cells)))
  ;; Refine the wider band first at a given resolution, so that the two
  ;; overlapping strips do not each lay down a separate longitudinal grid.
  (define (band-width band) (- (second band) (first band)))
  (for/fold ([lines base])
            ([band (in-list (sort (sort bands > #:key band-width) < #:key third))])
    (match-define (list lower upper step) band)
    (refine-taper-band lines (max domain-min lower) (min domain-max upper) step)))

;; Keep the model and manifest outlines analytic. A rectilinear taper uses
;; a separate set of axis-aligned copper boxes in the FDTD driver.
(define (taper-axes sheet)
  (and (exported-sheet-taper-spacing sheet)
       (match-let ([(list (list a b c d)) (exported-sheet-boundaries-3d sheet)])
         (define across (segment-varying-axes (list a d)))
         (define start (map (lambda (left right) (/ (+ left right) 2)) a d))
         (define end (map (lambda (left right) (/ (+ left right) 2)) b c))
         (define along (segment-varying-axes (list start end)))
         (and (= (length across) 1) (= (length along) 1)
              (not (= (first across) (first along)))
              (cons (first along) (first across))))))

(define (taper-width-changes? sheet)
  (match-define (list (list a b c d)) (exported-sheet-boundaries-3d sheet))
  (define input (map - a d))
  (define output (map - b c))
  (not (near? (sqrt (dot input input)) (sqrt (dot output output)))))

(define (taper-terminal-axis-values geometry axis)
  (append*
   (for/list ([sheet (in-list geometry)] #:when (exported-sheet? sheet))
     (define axes (taper-axes sheet))
     (if (and axes (= axis (car axes)))
         (list (list-ref (exported-sheet-minimum sheet) axis)
               (list-ref (exported-sheet-maximum sheet) axis))
         '()))))

;; A slab follows an existing longitudinal grid interval. Sample the two
;; sloping edges at its midpoint and snap to the transverse mesh. Keep the
;; terminal widths exact so adjacent copper can still meet at either end.
;; Merge consecutive intervals which snap to the same width.
(define (taper-solver-boxes sheet grid)
  (define axes (taper-axes sheet))
  (cond
    [(not axes) #f]
    [else
     (define along (car axes))
     (define across (cdr axes))
     (match-define (list (list a b c d)) (exported-sheet-boundaries-3d sheet))
     (define start (list-ref a along))
     (define stop (list-ref b along))
     (define first-width (sort (map (lambda (p) (list-ref p across)) (list a d)) <))
     (define last-width (sort (map (lambda (p) (list-ref p across)) (list b c)) <))
     (define lower (min start stop))
     (define upper (max start stop))
     (define input-width (if (< start stop) first-width last-width))
     (define output-width (if (< start stop) last-width first-width))
     (define (bounds-box low high edges)
       (list (list-set (list-set (exported-sheet-minimum sheet) along low)
                       across (first edges))
             (list-set (list-set (exported-sheet-maximum sheet) along high)
                       across (second edges))))
     (cond
       [(andmap near? input-width output-width)
        (list (bounds-box lower upper input-width))]
       [else
        (define axis-grid (list-ref grid along))
        (define cross-grid (list-ref grid across))
        (define interior
          (filter (lambda (x) (and (< lower x upper)
                                   (not (or (near? x lower) (near? x upper)))))
                  axis-grid))
        (define stations
          (append (list lower)
                  (if (null? interior) (list (/ (+ lower upper) 2)) interior)
                  (list upper)))
        (define (width-at x)
          (define fraction (/ (- x lower) (- upper lower)))
          (define edges
            (map (lambda (left right) (+ left (* fraction (- right left))))
                 input-width output-width))
          (define snapped
            (for/list ([edge (in-list edges)] [first (in-list input-width)]
                       [last (in-list output-width)])
              (define line (argmin (lambda (line) (abs (- line edge))) cross-grid))
              (min (max first last) (max (min first last) line))))
          (if (< (first snapped) (second snapped)) snapped edges))
        (define merged
          (for/fold ([slabs '()]) ([low (in-list stations)] [high (in-list (rest stations))])
            (define edges
              (cond [(= low lower) input-width]
                    [(= high upper) output-width]
                    [else (width-at (/ (+ low high) 2))]))
            (match slabs
              [(cons (list previous-low _ previous-edges) rest)
               #:when (equal? edges previous-edges)
               (cons (list previous-low high edges) rest)]
              [_ (cons (list low high edges) slabs)])))
        (for/list ([slab (in-list (reverse merged))])
          (apply bounds-box slab))])]))

(define (critical-axis-values geometry ports components constraints wire-values
                              axis domain-min domain-max
                              max-resolution minimum-dielectric-cells
                              minimum-trace-cells metal-edge-resolution)
  ;; Port terminal planes in the excitation direction are mandatory. A
  ;; transverse port face that exactly follows a selected metal boundary is
  ;; not: retaining it would put an exact grid line on the conductor edge and
  ;; suppress the requested 1/3--2/3 treatment.
  (define port-values (port-mesh-axis-values geometry ports axis))
  (define component-values
    (append*
     (for/list ([component (in-list components)])
       (define-values (minimum maximum) (component-bounds component))
       (if (line-termination? component)
           (terminal-mesh-axis-values geometry minimum maximum
                                      (lumped-component-direction component) axis)
           (list (list-ref minimum axis) (list-ref maximum axis))))))
  (define user-values (mesh-constraint-axis-values constraints axis))
  (define fixed-values
    (append (list domain-min domain-max 0)
            user-values
            port-values
            component-values
            wire-values
            (taper-terminal-axis-values geometry axis)
            (ordinary-geometry-axis-values geometry axis)
            (dielectric-subdivision-values
             geometry axis max-resolution minimum-dielectric-cells)
            (pec-solid-subdivision-values
             geometry axis max-resolution)))
  (define base
    (coalesce-nearby-mesh-values
     (append fixed-values
             (trace-refinement-axis-values geometry axis minimum-trace-cells)
             (metal-edge-axis-values geometry axis metal-edge-resolution
                                     minimum-trace-cells fixed-values))
     max-resolution))
  (define refined
    (taper-refinement-axis-values geometry axis base domain-min domain-max
                                  max-resolution minimum-trace-cells))
  ;; Even a taper shorter than the target mesh resolution needs one
  ;; internal cut to represent its two distinct terminal widths.
  (for/fold ([lines refined]) ([sheet (in-list geometry)] #:when (exported-sheet? sheet))
    (define axes (taper-axes sheet))
    (define low (list-ref (exported-sheet-minimum sheet) axis))
    (define high (list-ref (exported-sheet-maximum sheet) axis))
    (if (and axes (= axis (car axes)) (not (near? low high))
             (taper-width-changes? sheet)
             (not (for/or ([line (in-list lines)])
                    (and (< low line high) (not (or (near? line low) (near? line high)))))))
        (sort (cons (/ (+ low high) 2) lines) <)
        lines)))

(define (validate-mesh-constraint-domain! constraints domain-min domain-max)
  (for ([constraint (in-list constraints)])
    (define point (exported-mesh-constraint-solver-point constraint))
    (for ([axis (in-list (exported-mesh-constraint-axes constraint))])
      (define coordinate (list-ref point axis))
      (unless (<= (list-ref domain-min axis) coordinate
                  (list-ref domain-max axis))
        (raise-arguments-error
         'openems-sweep
         "mesh constraint lies outside the automatically padded simulation domain"
         "kind" (exported-mesh-constraint-kind constraint)
         "plane" (or (exported-mesh-constraint-plane constraint) 'none)
         "user point" (exported-mesh-constraint-user-point constraint)
         "solver coordinate" coordinate
         "solver axis" axis)))))

(define (scene-bounds geometry)
  (values
   (for/list ([axis (in-range 3)])
     (apply min (axis-values geometry geometry-minimum axis)))
   (for/list ([axis (in-range 3)])
     (apply max (axis-values geometry geometry-maximum axis)))))

(define (write-octave-driver directory bodies sheets sheet-boxes ports port-priorities sources
                             excitation-indices components component-priorities
                             start-mhz stop-mhz steps
                             critical-x critical-y critical-z max-resolution
                             required-x required-y required-z
                             mesh-grading maximum-timesteps end-criteria
                             geometry-minimum geometry-maximum wavelength-min
                             record-radiation?
                             field-dumps capture-frequency-hz
                             capture-excitation-index dry-run?)
  (define path (build-path directory "run-openems.m"))
  (define port-count (length ports))
  (define excitation-count (length excitation-indices))
  (define budget-frequency-hz (* (model-frequency) 1e6))
  (define lossy-dielectric?
    (for/or ([body (in-list bodies)])
      (and (eq? (em-material-kind (exported-body-material body)) 'dielectric)
           (not (dielectric-dispersive? (exported-body-material body)))
           (> (dielectric-effective-conductivity
               (exported-body-material body) (model-frequency))
              0))))
  (call-with-output-file path
    #:exists 'truncate/replace
    (lambda (out)
      (define (line format-string . values)
        (apply fprintf out (string-append format-string "\n") values))
      (write-octave-openems-loader line)
      (when (ormap microstrip-port? ports)
        (line "if exist('AddMSLPort', 'file') ~~= 2, error('OpenEMS AddMSLPort is required for contextual microstrip ports'); end"))
      (when (pair? components)
        (line "lumped_source = fileread(which('AddLumpedElement'));")
        (line "if isempty(regexp(lumped_source, 'LEtype', 'once')), error('Antenna Turtle lumped elements require openEMS 0.37/CSXCAD 0.7 or newer'); end"))
      (when (for/or ([body (in-list bodies)])
              (eq? (dielectric-loss-kind (exported-body-material body)) 'broad))
        (line "if exist('AddDjordjevicSarkarMaterial', 'file') ~~= 2, error('Antenna Turtle broadband dielectrics require AddDjordjevicSarkarMaterial (CSXCAD 0.7 or newer)'); end"))
      (line "physical_constants;")
      (line "unit = 1.0;")
      (line "dry_run = ~a;" (if dry-run? 1 0))
      (line "f_start = ~a;" (number-string (* start-mhz 1e6)))
      (line "f_stop = ~a;" (number-string (* stop-mhz 1e6)))
      (line "budget_frequency = ~a;" (number-string budget-frequency-hz))
      ;; Exciting continuously from DC through f_stop avoids pathologically
      ;; long pulses for narrow sweeps while still recording every requested
      ;; postprocessing frequency in a single solver run.
      (line "f0 = 0;")
      (line "fc = f_stop;")
      (line "max_timesteps = ~a;" maximum-timesteps)
      (line "end_criteria = ~a;" (number-string end-criteria))
      (line "fprintf('Antenna Turtle: at most %d timesteps; residual-energy stop threshold %.1e (%.1f dB)\\n', max_timesteps, end_criteria, 10*log10(end_criteria));")
      (line "mesh.x = SmoothMeshLines(~a, ~a, ~a);"
            (octave-vector critical-x) (number-string max-resolution)
            (number-string mesh-grading))
      (line "mesh.y = SmoothMeshLines(~a, ~a, ~a);"
            (octave-vector critical-y) (number-string max-resolution)
            (number-string mesh-grading))
      (line "mesh.z = SmoothMeshLines(~a, ~a, ~a);"
            (octave-vector critical-z) (number-string max-resolution)
            (number-string mesh-grading))
      ;; SmoothMeshLines should retain every supplied coordinate. Verify the
      ;; user-authored hard constraints before spending time in FDTD.
      (for ([axis-name (in-list '(x y z))]
            [required (in-list (list required-x required-y required-z))])
        (line "required_~a = ~a;" axis-name (octave-vector required))
        (line "for required = required_~a" axis-name)
        (line "  if min(abs(mesh.~a - required)) > 1e-9 * max(1, abs(required))" axis-name)
        (line "    error('SmoothMeshLines did not retain a required ~a-axis mesh coordinate');" axis-name)
        (line "  end")
        (line "end"))
      ;; Match the dimensions and total reported by OpenEMS itself. Its FDTD
      ;; operator count uses the number of mesh lines on each Yee axis.
      (line "mesh_cells = numel(mesh.x) * numel(mesh.y) * numel(mesh.z);")
      (line "mesh_min_spacing = min([diff(mesh.x), diff(mesh.y), diff(mesh.z)]);")
      (line "fprintf('Antenna Turtle mesh: %d x %d x %d lines; %d cells; minimum spacing %.6g m; max resolution %.6g m\\n', numel(mesh.x), numel(mesh.y), numel(mesh.z), mesh_cells, mesh_min_spacing, ~a);"
            (number-string max-resolution))
      (line "if exist('simulation', 'dir'), rmdir('simulation', 's'); end")
      (line "mkdir('simulation');")
      (line "dlmwrite('simulation/mesh-x.csv', mesh.x(:)', 'precision', '%.17g');")
      (line "dlmwrite('simulation/mesh-y.csv', mesh.y(:)', 'precision', '%.17g');")
      (line "dlmwrite('simulation/mesh-z.csv', mesh.z(:)', 'precision', '%.17g');")
      (line "fid = fopen('simulation/versions.txt', 'w');")
      (line "fprintf(fid, 'octave=%s\\n', version);")
      (line "packages = pkg('list');")
      (line "for k = 1:numel(packages), fprintf(fid, '%s=%s\\n', packages{k}.name, packages{k}.version); end")
      (line "fclose(fid);")
      (line "if dry_run")
      (line "  fprintf('Antenna Turtle dry run: mesh construction complete; FDTD skipped.\\n');")
      (line "  return;")
      (line "end")
      (line "freq = linspace(f_start, f_stop, ~a);" steps)
      (line "all_s = [];")
      (for ([active-index (in-list excitation-indices)]
            [ordinal (in-naturals 1)])
        (define simulation-name
          (if (> port-count 1)
              (format "simulation/excitation-~a" active-index)
              "simulation"))
        (line "fprintf('Antenna Turtle excitation ~a of ~a\\n');"
              ordinal excitation-count)
        (line "FDTD = InitFDTD('NrTS', max_timesteps, 'EndCriteria', end_criteria);")
        (line "FDTD = SetGaussExcite(FDTD, f0, fc);")
        (line "FDTD = SetBoundaryCond(FDTD, {'PML_8' 'PML_8' 'PML_8' 'PML_8' 'PML_8' 'PML_8'});")
        (line "CSX = InitCSX();")
        (line "CSX = DefineRectGrid(CSX, unit, mesh);")
        (line "Sim_Path = '~a';" simulation-name)
        (line "Sim_XML = 'model.xml';")
        (when (> port-count 1) (line "mkdir(Sim_Path);"))
        (for ([body (in-list bodies)] [index (in-naturals 1)])
          (define property (format "body_~a" index))
          (define material (exported-body-material body))
          (case (em-material-kind material)
            [(pec)
             (line "CSX = AddMetal(CSX, '~a');" property)
             (if (eq? (exported-body-form body) 'surface)
                 (for ([facet (in-list (exported-body-surface-facets body))]
                       [facet-index (in-naturals 1)])
                   (line "body_~a_facet_~a = ~a;" index facet-index
                         (octave-point-matrix (exported-facet-points-2d facet)))
                   (line "CSX = AddPolygon(CSX, '~a', ~a, 2, 0, body_~a_facet_~a, 'Transform', {'Matrix', '~a'});"
                         property (exported-body-priority body) index facet-index
                         (csx-matrix-string (exported-facet-transform facet))))
                 (begin
                   (line "copyfile('~a', [Sim_Path '/~a']);"
                         (exported-body-filename body) (exported-body-filename body))
                   (line "CSX = ImportSTL(CSX, '~a', ~a, '~a');"
                         property (exported-body-priority body)
                         (exported-body-filename body))))]
            [(dielectric)
             (line "copyfile('~a', [Sim_Path '/~a']);"
                   (exported-body-filename body) (exported-body-filename body))
             (case (dielectric-loss-kind material)
               [(broad)
                (define-values (lower-mhz upper-mhz)
                  (dielectric-broadband-range-mhz material (model-frequency)))
                (line (string-append
                       "CSX = AddDjordjevicSarkarMaterial(CSX, '~a', "
                       "'fMeas', ~a, 'epsRMeas', ~a, 'tandMeas', ~a, "
                       "'f1', ~a, 'f2', ~a, 'sigmaDC', ~a);")
                      property
                      (number-string
                       (* 1e6 (dielectric-reference-frequency-mhz
                               material (model-frequency))))
                      (number-string (em-material-relative-permittivity material))
                      (number-string
                       (material-loss-tangent (em-material-loss-spec material)))
                      (number-string (* 1e6 lower-mhz))
                      (number-string (* 1e6 upper-mhz))
                      (number-string
                       (or (em-material-electric-conductivity material) 0)))
                (line "CSX = SetMaterialProperty(CSX, '~a', 'Mue', ~a, 'Density', 1);"
                      property
                      (number-string (em-material-relative-permeability material)))]
               [(relax)
                (line "CSX = AddDebyeMaterial(CSX, '~a');" property)
                (line "CSX = SetMaterialProperty(CSX, '~a', 'Epsilon', ~a, 'Mue', ~a, 'Kappa', ~a, 'Density', 1);"
                      property
                      (number-string (em-material-relative-permittivity material))
                      (number-string (em-material-relative-permeability material))
                      (number-string
                       (or (em-material-electric-conductivity material) 0)))
                (for ([pole (in-list
                             (material-loss-value
                              (em-material-loss-spec material)))]
                      [pole-index (in-naturals 1)])
                  (line "CSX = SetMaterialProperty(CSX, '~a', 'EpsilonDelta_~a', ~a, 'EpsilonRelaxTime_~a', ~a);"
                        property pole-index
                        (number-string (relaxation-pole-delta-epsilon pole))
                        pole-index
                        (number-string (relaxation-pole-relaxation-time pole))))]
               [else
                (line "CSX = AddMaterial(CSX, '~a');" property)
                ;; Density does not affect the electromagnetic solve. A unit
                ;; density permits narrowband conductivity/SAR accounting.
                (line "CSX = SetMaterialProperty(CSX, '~a', 'Epsilon', ~a, 'Mue', ~a, 'Kappa', ~a, 'Density', 1);"
                      property
                      (number-string (em-material-relative-permittivity material))
                      (number-string (em-material-relative-permeability material))
                      (number-string
                       (dielectric-effective-conductivity
                        material (model-frequency))))])
             (line "CSX = ImportSTL(CSX, '~a', ~a, '~a');"
                   property (exported-body-priority body)
                   (exported-body-filename body))]
            [(conductor)
             (line "CSX = AddConductingSheet(CSX, '~a', ~a, ~a);"
                   property
                   (number-string (em-material-electric-conductivity material))
                   (number-string
                    (conductor-effective-sheet-thickness
                     material (exported-body-metal-thickness body)
                     (model-frequency))))
             (for ([facet (in-list (exported-body-surface-facets body))]
                   [facet-index (in-naturals 1)])
               (line "body_~a_facet_~a = ~a;" index facet-index
                     (octave-point-matrix (exported-facet-points-2d facet)))
               (line "CSX = AddPolygon(CSX, '~a', ~a, 2, 0, body_~a_facet_~a, 'Transform', {'Matrix', '~a'});"
                     property (exported-body-priority body) index facet-index
                     (csx-matrix-string (exported-facet-transform facet))))]))
        (for ([sheet (in-list sheets)] [boxes (in-list sheet-boxes)] [index (in-naturals 1)])
          (define property (format "sheet_~a" index))
          (define material (exported-sheet-material sheet))
          (case (em-material-kind material)
            [(pec) (line "CSX = AddMetal(CSX, '~a');" property)]
            [(conductor conducting-sheet)
             (line "CSX = AddConductingSheet(CSX, '~a', ~a, ~a);"
                   property
                   (number-string (em-material-electric-conductivity material))
                   (number-string
                    (conductor-effective-sheet-thickness
                     material (exported-sheet-thickness sheet)
                     (model-frequency))))])
          (cond
            [(exported-sheet-short? sheet)
             ;; An exact PEC face must reach the Yee grid as a native box.
             ;; openEMS can ignore a transformed zero-thickness polygon here.
             (define minimum (exported-sheet-minimum sheet))
             (define maximum (exported-sheet-maximum sheet))
             (define plane (metal-sheet-plane-axis sheet))
             (line "CSX = AddBox(CSX, '~a', ~a, ~a, ~a);"
                   property (exported-sheet-priority sheet)
                   (octave-vector minimum)
                   (octave-vector (list-set maximum plane (list-ref minimum plane))))]
            [boxes
             (for ([box (in-list boxes)])
               (line "CSX = AddBox(CSX, '~a', ~a, ~a, ~a);"
                     property (exported-sheet-priority sheet)
                     (octave-vector (first box)) (octave-vector (second box))))]
            [else
             (for ([polygon (in-list (exported-sheet-polygons-2d sheet))]
                   [polygon-index (in-naturals 1)])
               (line "sheet_points_~a_~a = ~a;" index polygon-index
                     (octave-point-matrix polygon))
               (line "CSX = AddPolygon(CSX, '~a', ~a, 2, 0, sheet_points_~a_~a, 'Transform', {'Matrix', '~a'});"
                     property (exported-sheet-priority sheet) index polygon-index
                     (csx-matrix-string (exported-sheet-transform sheet))))]))
        (for ([component (in-list components)]
              [priority (in-list component-priorities)]
              [component-index (in-naturals 1)])
          (define property (format "lumped_~a" component-index))
          (define axis
            (signed-axis-index
             (point->list (lumped-component-direction component))))
          (define-values (component-start component-stop)
            (component-bounds component))
          (define options
            (string-append
             (format ", 'Caps', ~a"
                     (if (lumped-component-caps component) 1 0))
             (if (lumped-component-resistance component)
                 (format ", 'R', ~a"
                         (number-string
                          (lumped-component-resistance component))) "")
             (if (lumped-component-inductance component)
                 (format ", 'L', ~a"
                         (number-string
                          (lumped-component-inductance component))) "")
             (if (lumped-component-capacitance component)
                 (format ", 'C', ~a"
                         (number-string
                          (lumped-component-capacitance component))) "")
             (format ", 'LEtype', ~a"
                     (if (eq? (lumped-component-topology component) 'series)
                         1 0))))
          (line "CSX = AddLumpedElement(CSX, '~a', ~a~a);"
                property axis options)
          (line "CSX = AddBox(CSX, '~a', ~a, ~a, ~a);"
                property priority (octave-vector component-start)
                (octave-vector component-stop))
          ;; Add non-material voltage/current probes around every component
          ;; that contains a resistor.  Their aggregate real power is the
          ;; lumped-element heat category; ideal L/C elements need no probe.
          (when (lumped-component-resistance component)
            (define direction-values
              (point->list (lumped-component-direction component)))
            (define direction-sign
              (if (negative? (list-ref direction-values axis)) -1 1))
            (line "component_u_start = 0.5*(~a + ~a);"
                  (octave-vector component-start)
                  (octave-vector component-stop))
            (line "component_u_stop = component_u_start;")
            (line "component_u_start(~a) = ~a;"
                  (add1 axis) (number-string (list-ref component-start axis)))
            (line "component_u_stop(~a) = ~a;"
                  (add1 axis) (number-string (list-ref component-stop axis)))
            (line "CSX = AddProbe(CSX, 'lumped_ut~a', 0, 'weight', -1);"
                  component-index)
            (line "CSX = AddBox(CSX, 'lumped_ut~a', ~a, component_u_start, component_u_stop);"
                  component-index priority)
            (line "component_i_start = ~a;"
                  (octave-vector component-start))
            (line "component_i_stop = ~a;"
                  (octave-vector component-stop))
            (line "component_i_start(~a) = 0.5*(~a + ~a);"
                  (add1 axis)
                  (number-string (list-ref component-start axis))
                  (number-string (list-ref component-stop axis)))
            (line "component_i_stop(~a) = component_i_start(~a);"
                  (add1 axis) (add1 axis))
            (line "CSX = AddProbe(CSX, 'lumped_it~a', 1, 'weight', ~a, 'NormDir', ~a);"
                  component-index direction-sign axis)
            (line "CSX = AddBox(CSX, 'lumped_it~a', ~a, component_i_start, component_i_stop);"
                  component-index priority)))
        (line "port = {};")
        (for ([port (in-list ports)]
              [priority (in-list port-priorities)]
              [port-index (in-naturals 1)])
          (define-values (minimum maximum) (port-bounds port))
          (define excite (if (= port-index active-index) "true" "false"))
          (cond
            [(microstrip-port? port)
             (define signal-index
               (for/first ([sheet (in-list sheets)] [index (in-naturals 1)]
                           #:when (equal? (exported-sheet-name sheet)
                                          (microstrip-port-signal-sheet port)))
                 index))
             (unless signal-index
               (raise-user-error 'openems-sweep "microstrip port ~a has no signal sheet"
                                 (lumped-port-name port)))
             (define along (point->list (lumped-port-transverse-u port)))
             (define normal (point->list (lumped-port-direction port)))
             (define axis (signed-axis-index along))
             (define vertical (signed-axis-index normal))
             (define reference (list-ref (point->list (lumped-port-center port)) axis))
             (define offset (microstrip-port-reference-offset port))
             (define sign (list-ref along axis))
             (define start (list-set
                            (if (positive? (list-ref normal vertical))
                                (list-set minimum vertical (list-ref maximum vertical))
                                minimum)
                            axis (list-ref (point->list (port-feed-center port)) axis)))
             (define stop (list-set
                           (if (positive? (list-ref normal vertical))
                               (list-set maximum vertical (list-ref minimum vertical))
                               maximum)
                           axis (+ reference (* sign (microstrip-probe-spacing port)))))
             (line "port_start = ~a;" (octave-vector start))
             (line "port_stop = ~a;" (octave-vector stop))
             (line (string-append
                    "[CSX, port{~a}] = AddMSLPort(CSX, ~a, ~a, 'sheet_~a', "
                    "port_start, port_stop, ~a, ~a, 'ExcitePort', ~a, "
                    "'FeedShift', 0, 'MeasPlaneShift', ~a, 'Feed_R', ~a);")
                   port-index priority port-index signal-index axis
                   (octave-vector (map - normal)) excite (number-string offset)
                   (number-string (lumped-port-impedance port)))]
            [else
             (line "port_start = ~a;" (octave-vector minimum))
             (line "port_stop = ~a;" (octave-vector maximum))
             (line "[CSX, port{~a}] = AddLumpedPort(CSX, ~a, ~a, ~a, port_start, port_stop, ~a, ~a);"
                   port-index priority port-index
                   (number-string (lumped-port-impedance port))
                   (octave-vector (point->list (lumped-port-direction port))) excite)]))
        (for ([source (in-list sources)]
              [source-index (in-naturals 1)])
          (define property (format "source_~a" source-index))
          ;; Match openEMS's canonical infinitesimal-dipole example: a hard
          ;; electric-field excitation over a slightly enlarged box.  The
          ;; padding makes sure the box covers the Yee edge(s) selected by the
          ;; authored source line even when the transverse extents coincide
          ;; with mesh lines.
          (define excitation
            (map (lambda (value)
                   (* value (impressed-source-amplitude source)))
                 (point->list (impressed-source-direction source))))
          (define padding (* 0.05 (impressed-source-length source)))
          (define padded-start
            (map (lambda (value) (- value padding))
                 (point->list (impressed-source-start source))))
          (define padded-stop
            (map (lambda (value) (+ value padding))
                 (point->list (impressed-source-stop source))))
          (line "CSX = AddExcitation(CSX, '~a', 1, ~a, 'Delay', 0);"
                property (octave-vector excitation))
          (line "CSX = AddBox(CSX, '~a', 1, ~a, ~a);"
                property
                (octave-vector padded-start)
                (octave-vector padded-stop)))
        (line "geometry_min = ~a;" (octave-vector geometry-minimum))
        (line "geometry_max = ~a;" (octave-vector geometry-maximum))
        ;; Keep a separate NF2FF recording for each independent excitation
        ;; only when later radiation postprocessing was requested.
        (when record-radiation?
          (line "pml_cells = 8;")
          (line "if min([numel(mesh.x), numel(mesh.y), numel(mesh.z)]) <= 2*pml_cells, error('mesh too small for NF2FF box and PML'); end")
          (line "nf2ff_start = [mesh.x(pml_cells+1), mesh.y(pml_cells+1), mesh.z(pml_cells+1)];")
          (line "nf2ff_stop = [mesh.x(end-pml_cells), mesh.y(end-pml_cells), mesh.z(end-pml_cells)];")
          (line "if any(nf2ff_start >= geometry_min) || any(nf2ff_stop <= geometry_max), error('NF2FF box does not enclose all radiating geometry'); end")
          (line "nf2ff_resolution = ~a;" (number-string (/ wavelength-min 15)))
          (line "[CSX, nf2ff] = CreateNF2FFBox(CSX, 'nf2ff', nf2ff_start, nf2ff_stop, 'OptResolution', nf2ff_resolution);")
          (line "save([Sim_Path '/nf2ff-box.mat'], 'nf2ff', 'nf2ff_start', 'nf2ff_stop', 'nf2ff_resolution');"))
        (when lossy-dielectric?
          (line "CSX = AddDump(CSX, 'dielectric_loss', 'DumpType', 29, 'Frequency', budget_frequency, 'FileType', 1, 'DumpMode', 2);")
          (line "CSX = AddBox(CSX, 'dielectric_loss', 0, geometry_min, geometry_max);"))
        (when (and capture-excitation-index
                   (= active-index capture-excitation-index))
          (for ([dump (in-list field-dumps)])
            (define name (exported-field-dump-name dump))
            (define minimum (exported-field-dump-minimum dump))
            (define maximum (exported-field-dump-maximum dump))
            (define normal-axis (hash-ref (exported-field-dump-metadata dump) 'normal_axis #f))
            (line "capture_min = ~a;" (octave-vector minimum))
            (line "capture_max = ~a;" (octave-vector maximum))
            (when normal-axis
              ;; Cell-interpolated D at a zero-thickness box retains only one
              ;; side. Request the neighboring Yee cells on both sides.
              (define axis-name (list-ref '(x y z) normal-axis))
              (define axis (add1 normal-axis))
              (line "[capture_plane_error, capture_plane_index] = min(abs(mesh.~a - capture_min(~a)));" axis-name axis)
              (line "if capture_plane_error > 1e-9 || capture_plane_index == 1 || capture_plane_index == numel(mesh.~a), error('~a: conductor charge needs a mesh cell on both sides'); end" axis-name name)
              (line "capture_min(~a) = mesh.~a(capture_plane_index - 1);" axis axis-name)
              (line "capture_max(~a) = mesh.~a(capture_plane_index + 1);" axis axis-name))
            (line "capture_counts = [sum(mesh.x >= capture_min(1) & mesh.x <= capture_max(1)), sum(mesh.y >= capture_min(2) & mesh.y <= capture_max(2)), sum(mesh.z >= capture_min(3) & mesh.z <= capture_max(3))];")
            ;; Reduce the longest retained axis first, one stride step at a
            ;; time.  A proportional jump here is tempting, but it can spend
            ;; nearly the whole voxel reduction on the first axis (for
            ;; example, turning a roughly cubic capture into 4 x 158 x 212
            ;; samples).  Incremental balancing keeps every varying axis
            ;; useful for arbitrary report slices while still favoring a
            ;; genuinely longer axis.
            (line "capture_stride = [1, 1, 1];")
            (line "while prod(ceil(capture_counts ./ capture_stride)) > ~a"
                  (exported-field-dump-max-samples dump))
            (line "  capture_retained = ceil(capture_counts ./ capture_stride);")
            (line "  capture_candidates = capture_retained; capture_candidates(capture_counts <= 2) = 0;")
            (when normal-axis
              (line "  capture_candidates(~a) = 0;" (add1 normal-axis)))
            (line "  [capture_longest, capture_axis] = max(capture_candidates);")
            (line "  if capture_longest <= 2, break; end")
            (line "  capture_stride(capture_axis) = min(capture_counts(capture_axis)-1, capture_stride(capture_axis)+1);")
            (line "end")
            (line "capture_subsampling = sprintf('%d,%d,%d', capture_stride(1), capture_stride(2), capture_stride(3));")
            (line "CSX = AddDump(CSX, '~a', 'DumpType', ~a, 'Frequency', ~a, 'FileType', 1, 'DumpMode', ~a, 'SubSampling', capture_subsampling);"
                  name (exported-field-dump-dump-type dump)
                  (number-string capture-frequency-hz)
                  (exported-field-dump-dump-mode dump))
            (line "CSX = AddBox(CSX, '~a', 0, capture_min, capture_max);" name)))
        (line "WriteOpenEMS([Sim_Path '/' Sim_XML], FDTD, CSX);")
        (line "settings.LogFile = 'openems.log'; settings.Silent = 0;")
        (line "RunOpenEMS(Sim_Path, Sim_XML, '--dump-statistics', settings);")
        (for ([port (in-list ports)] [port-index (in-naturals 1)])
          (line "port{~a} = calcPort(port{~a}, Sim_Path, freq, 'RefImpedance', ~a);"
                port-index port-index (number-string (lumped-port-impedance port))))
        (when (and capture-excitation-index
                   (= active-index capture-excitation-index))
          (if (pair? sources)
              ;; There is no incident power wave for an impressed field
              ;; source. Preserve its authored amplitude and phase.
              (line "capture_scale = 1;")
              (begin
                ;; Normalize port-driven phasors to one watt incident power.
                (line "capture_port = calcPort(port{~a}, Sim_Path, ~a, 'RefImpedance', ~a);"
                      active-index (number-string capture-frequency-hz)
                      (number-string (lumped-port-impedance (list-ref ports (sub1 active-index)))))
                (line "if capture_port.P_inc(1) <= 0, error('field-capture incident power is not positive'); end")
                (line "capture_scale = 1 / sqrt(capture_port.P_inc(1));")))
          ;; Normalize openEMS's HDF5 dialect through its supported Octave
          ;; reader.  The binary sidecars give the report exporter a stable,
          ;; documented array order independent of HDF5 library details.
          (for ([dump (in-list field-dumps)])
            (define name (exported-field-dump-name dump))
            (define normal-axis (hash-ref (exported-field-dump-metadata dump) 'normal_axis #f))
            (line "[capture_field, capture_mesh] = ReadHDF5Dump([Sim_Path '/~a.h5']);" name)
            (line "capture_values = capture_field.FD.values{1} .* capture_scale;")
            (when normal-axis
              ;; D is in solver coordinates. The jump is positive-axis side
              ;; minus negative-axis side, even when the sheet faces down.
              (define axis (add1 normal-axis))
              (define plane (number-string (list-ref (exported-field-dump-minimum dump) normal-axis)))
              (line "capture_plane = ~a;" plane)
              (line "capture_axis_values = capture_mesh.lines{~a};" axis)
              (line "capture_minus = find(capture_axis_values < capture_plane, 1, 'last');")
              (line "capture_plus = find(capture_axis_values > capture_plane, 1, 'first');")
              (line "if isempty(capture_minus) || isempty(capture_plus), error('~a: expected electric flux on both sides of sheet'); end" name)
              (define (slice side)
                (string-join
                 (for/list ([candidate (in-range 3)])
                   (if (= candidate normal-axis) side ":"))
                 ","))
              (line "capture_values = capture_values(~a,:) - capture_values(~a,:);"
                    (slice "capture_plus") (slice "capture_minus"))
              (line "capture_mesh.lines{~a} = capture_plane;" axis))
            (line "capture_shape = size(capture_values); capture_shape(end+1:4) = 1;")
            (line "fid = fopen([Sim_Path '/~a-real.f32'], 'wb'); fwrite(fid, real(capture_values(:)), 'float32'); fclose(fid);" name)
            (line "fid = fopen([Sim_Path '/~a-imag.f32'], 'wb'); fwrite(fid, imag(capture_values(:)), 'float32'); fclose(fid);" name)
            (line "dlmwrite([Sim_Path '/~a-x.csv'], capture_mesh.lines{1}(:)', 'precision', '%.17g');" name)
            (line "dlmwrite([Sim_Path '/~a-y.csv'], capture_mesh.lines{2}(:)', 'precision', '%.17g');" name)
            (line "dlmwrite([Sim_Path '/~a-z.csv'], capture_mesh.lines{3}(:)', 'precision', '%.17g');" name)
            (line "dlmwrite([Sim_Path '/~a-shape.csv'], [capture_shape(1:4), capture_field.FD.frequency(1)], 'precision', '%.17g');" name)))
        ;; Preserve absolute port powers at the exact model frequency.  These
        ;; are safer than deriving power solely from S-parameters and remain
        ;; valid for passive output ports, whose accepted power is negative.
        (line "all_port_power = [];")
        (for ([port (in-list ports)] [port-index (in-naturals 1)])
          (line "budget_port = calcPort(port{~a}, Sim_Path, budget_frequency, 'RefImpedance', ~a);"
                port-index (number-string (lumped-port-impedance port)))
          (line "all_port_power = [all_port_power; budget_frequency, ~a, ~a, budget_port.P_inc(1), budget_port.P_ref(1), budget_port.P_acc(1)];"
                port-index active-index))
        (line "dlmwrite([Sim_Path '/port-power.csv'], all_port_power, 'precision', '%.17g');")
        (line "all_lumped_power = [];")
        (for ([component (in-list components)]
              [component-index (in-naturals 1)]
              #:when (lumped-component-resistance component))
          (line "lumped_u = ReadUI('lumped_ut~a', Sim_Path, budget_frequency);"
                component-index)
          (line "lumped_i = ReadUI('lumped_it~a', Sim_Path, budget_frequency);"
                component-index)
          (line "lumped_power = 0.5*abs(real(lumped_u.FD{1}.val(1)*conj(lumped_i.FD{1}.val(1))));")
          (line "all_lumped_power = [all_lumped_power; budget_frequency, ~a, ~a, lumped_power];"
                component-index active-index))
        (line "dlmwrite([Sim_Path '/lumped-power.csv'], all_lumped_power, 'precision', '%.17g');")
        (if lossy-dielectric?
            (begin
              (line "CalcSAR([Sim_Path '/dielectric_loss.h5'], [Sim_Path '/dielectric_loss_local.h5'], 'mass', 0);")
              (line "dielectric_power = ReadHDF5Attribute([Sim_Path '/dielectric_loss_local.h5'], '/FieldData/FD/f0', 'power');")
              (line "dlmwrite([Sim_Path '/dielectric-power.csv'], [budget_frequency, ~a, dielectric_power], 'precision', '%.17g');"
                    active-index))
            (line "dlmwrite([Sim_Path '/dielectric-power.csv'], [budget_frequency, ~a, 0], 'precision', '%.17g');"
                  active-index))
        (for ([output-index (in-range 1 (add1 port-count))])
          (line "s = port{~a}.uf.ref ./ port{~a}.uf.inc;"
                output-index active-index)
          (line "all_s = [all_s; freq(:), repmat(~a, numel(freq), 1), repmat(~a, numel(freq), 1), real(s(:)), imag(s(:)), 20*log10(abs(s(:)))];"
                output-index active-index))
        (when (positive? port-count)
          (line "sii = port{~a}.uf.ref ./ port{~a}.uf.inc;"
                active-index active-index)
          (line "zin = port{~a}.uf.tot ./ port{~a}.if.tot;"
                active-index active-index)
          (line "results = [freq(:), real(sii(:)), imag(sii(:)), real(zin(:)), imag(zin(:)), 20*log10(abs(sii(:)))];")
          (line "dlmwrite([Sim_Path '/port-results.csv'], results, 'precision', '%.17g');")))
      (line "dlmwrite('simulation/s-parameters.csv', all_s, 'precision', '%.17g');")))
  path)

(define (read-number-list path)
  (map string->number
       (filter (lambda (value) (not (string=? value "")))
               (regexp-split #px"[,[:space:]]+" (string-trim (file->string path))))))

(define (read-version-file path)
  (if (file-exists? path)
      (for/hash ([line (in-list (file->lines path))]
                 #:when (regexp-match? #px"=" line))
        (match-define (list key value) (string-split line "=" #:trim? #f))
        (values (string->symbol key) value))
      (hash)))

(define (read-openems-statistics path maximum-timesteps)
  (define values
    (and (file-exists? path)
         (for/list ([line (in-list (file->lines path))])
           (string->number (first (string-split line))))))
  (if (and values (= (length values) 6) (andmap number? values))
      (match-let ([(list reported-cells timestep iterations numerical-time
                          simulation-seconds cells-per-second)
                   values])
        (hash 'reported_cells reported-cells
              'timestep_seconds timestep
              'actual_timesteps iterations
              'numerical_time_seconds numerical-time
              'simulation_seconds simulation-seconds
              'cells_per_second cells-per-second
              'termination
              (if (< iterations maximum-timesteps)
                  "end-criteria"
                  "maximum-timesteps")))
      (hash)))

(define (parse-openems-port-results path)
  (unless (file-exists? path)
    (raise-user-error 'parse-openems-port-results
                      "OpenEMS result file does not exist: ~a" path))
  (for/list ([line (in-list (file->lines path))]
             #:unless (string=? (string-trim line) ""))
    (define fields (map string->number (string-split line ",")))
    (unless (and (= (length fields) 6) (andmap number? fields))
      (error 'parse-openems-port-results "invalid result row: ~e" line))
    (match-define (list frequency-hz s11-real s11-imaginary
                        impedance-real impedance-imaginary s11-db)
      fields)
    (openems-port-sample
     (/ frequency-hz 1e6)
     (make-rectangular s11-real s11-imaginary)
     (make-rectangular impedance-real impedance-imaginary)
     s11-db)))

(define (parse-openems-s-parameter-results path port-names)
  (unless (file-exists? path)
    (raise-user-error 'parse-openems-s-parameter-results
                      "OpenEMS S-parameter result file does not exist: ~a"
                      path))
  (for/list ([line (in-list (file->lines path))]
             #:unless (string=? (string-trim line) ""))
    (define fields (map string->number (string-split line ",")))
    (unless (and (= (length fields) 6) (andmap number? fields))
      (error 'parse-openems-s-parameter-results
             "invalid result row: ~e" line))
    (match-define
      (list frequency-hz output-index input-index real-value imaginary-value db)
      fields)
    (unless (and (exact-integer? output-index)
                 (exact-integer? input-index)
                 (<= 1 output-index (length port-names))
                 (<= 1 input-index (length port-names)))
      (error 'parse-openems-s-parameter-results
             "invalid port indexes in row: ~e" line))
    (openems-s-parameter-sample
     (/ frequency-hz 1e6)
     (list-ref port-names (sub1 output-index))
     (list-ref port-names (sub1 input-index))
     (make-rectangular real-value imaginary-value)
     db)))

(define (recorded-port-indices manifest port-count)
  (hash-ref manifest 'excitation_port_indices
            (lambda () (range 1 (add1 port-count)))))

(define (openems-load-artifacts directory)
  (unless (path-string? directory)
    (raise-argument-error 'openems-load-artifacts "path-string?" directory))
  (define root (simplify-path (path->complete-path directory)))
  (unless (directory-exists? root)
    (raise-user-error 'openems-load-artifacts
                      "artifact directory does not exist: ~a" root))
  (define manifest-path (build-path root "simulation-manifest.rktd"))
  (define simulation-directory (build-path root "simulation"))
  (unless (file-exists? manifest-path)
    (raise-user-error 'openems-load-artifacts
                      "artifact manifest does not exist: ~a" manifest-path))
  (define manifest
    (call-with-input-file manifest-path
      (lambda (in)
        (define value (read in))
        (unless (hash? value)
          (raise-user-error 'openems-load-artifacts
                            "artifact manifest is not a hash: ~a"
                            manifest-path))
        value)))
  (define saved-ports
    (let ([ports (hash-ref manifest 'ports #f)])
      (if (and (list? ports) (pair? ports))
          ports
          (let ([port (hash-ref manifest 'port #f)])
            (if (hash? port) (list port) '())))))
  (define saved-sources
    (let ([sources (hash-ref manifest 'sources '())])
      (if (list? sources) sources '())))
  (define format-version (hash-ref manifest 'format_version #f))
  (unless (equal? format-version 1)
    (raise-user-error 'openems-load-artifacts
                      "unsupported artifact manifest format: ~e"
                      format-version))
  (when (and (null? saved-ports) (null? saved-sources))
    (raise-user-error 'openems-load-artifacts
                      "artifact manifest has no excitation description"))
  (define result-ports
    (for/list ([port-data (in-list saved-ports)])
      (define port-name (hash-ref port-data 'name #f))
      (define reference-impedance
        (hash-ref port-data 'impedance_ohms #f))
      (unless (and port-name (finite-real? reference-impedance)
                   (> reference-impedance 0))
        (raise-user-error 'openems-load-artifacts
                          "artifact manifest has an invalid port description"))
      (openems-result-port port-name reference-impedance)))
  (define solver (hash-ref manifest 'solver (hash)))
  (define saved-octave
    (let ([value (and (hash? solver)
                      (hash-ref solver 'octave_executable #f))])
      (and (path-string? value) value)))
  (define (saved-text name)
    (define path (build-path root name))
    (if (file-exists? path) (file->string path) ""))
  ;; A loaded directory is caller-owned. openems-close! invalidates this
  ;; handle but deliberately does not delete it from disk.
  (define artifacts
    (openems-artifacts root
                       (build-path root "run-openems.m")
                       simulation-directory manifest-path
                       #f #t))
  (define run
    (openems-run-info
     saved-octave
     (hash-ref manifest 'elapsed_ms 0)
     (hash-ref manifest 'exit_code 0)
     (saved-text "octave.stdout")
     (saved-text "octave.stderr")
     artifacts manifest))
  (cond
    [(pair? saved-sources)
     (define source-name (hash-ref (first saved-sources) 'name #f))
     (unless source-name
       (raise-user-error 'openems-load-artifacts
                         "artifact manifest has an invalid source description"))
     (openems-source-result run source-name)]
    [(= (length result-ports) 1)
      (let* ([port (first result-ports)]
             [result-path
              (build-path simulation-directory "port-results.csv")])
        (openems-sweep-result
         run
         (openems-result-port-name port)
         (openems-result-port-reference-impedance port)
         (parse-openems-port-results result-path)))]
    [else
     (let ([names (map openems-result-port-name result-ports)])
        (openems-multiport-result
         run result-ports
         (parse-openems-s-parameter-results
          (build-path simulation-directory "s-parameters.csv") names)
         (for/hash ([index (in-list (recorded-port-indices manifest (length names)))])
           (values
            (list-ref names (sub1 index))
            (parse-openems-port-results
             (build-path simulation-directory
                         (format "excitation-~a" index)
                         "port-results.csv"))))))]))

;; Keep the solver's detailed result available while presenting the plotting
;; layer with a backend-independent one-port network sweep.
(define (openems-sweep->network-sweep result)
  (unless (or (openems-sweep-result? result)
              (openems-multiport-result? result))
    (raise-argument-error
     'openems-sweep->network-sweep
     "(or/c openems-sweep-result? openems-multiport-result?)"
     result))
  (define (convert name sample)
    (define gamma (openems-port-sample-reflection-coefficient sample))
    (network-sample
     name
     (openems-port-sample-frequency-mhz sample)
     gamma
     (openems-port-sample-impedance sample)
     (openems-port-sample-s11-db sample)
     (reflection-magnitude->vswr (magnitude gamma))))
  (cond
    [(openems-sweep-result? result)
     (define name (format "~a" (openems-sweep-result-port-name result)))
     (network-sweep
      'openems
      (openems-sweep-result-run result)
      (openems-sweep-result-reference-impedance result)
      (map (lambda (sample) (convert name sample))
           (openems-sweep-result-samples result)))]
    [else
     (define ports (openems-multiport-result-ports result))
     (define references
       (remove-duplicates
        (map openems-result-port-reference-impedance ports) =))
     (unless (= (length references) 1)
       (error 'openems-sweep->network-sweep
              (string-append
               "the legacy impedance, return-loss, and Smith-chart views "
               "require every port to use the same reference impedance; "
               "use the S-parameter views for mixed-impedance ports")))
     (network-sweep
      'openems
      (openems-multiport-result-run result)
      (first references)
      (append*
       (for/list ([port (in-list ports)])
         (define name (format "~a" (openems-result-port-name port)))
         (map (lambda (sample) (convert name sample))
              (hash-ref (openems-multiport-result-input-samples result)
                        (openems-result-port-name port) '())))))]))

(define (matrix-rotate transform vector)
  (for/vector ([row (in-list transform)])
    (for/sum ([coefficient (in-list (take row 3))]
              [value (in-vector vector)])
      (* coefficient value))))

(define (unit-vector vector)
  (define length
    (sqrt (for/sum ([value (in-vector vector)]) (sqr value))))
  (for/vector ([value (in-vector vector)]) (/ value length)))

(define (complex-dot left right)
  (for/sum ([a (in-vector left)] [b (in-vector right)]) (* a b)))

(define (spherical-direction theta phi)
  (vector (* (sin theta) (cos phi))
          (* (sin theta) (sin phi))
          (cos theta)))

(define (spherical-theta-basis theta phi)
  (vector (* (cos theta) (cos phi))
          (* (cos theta) (sin phi))
          (- (sin theta))))

(define (spherical-phi-basis _theta phi)
  (vector (- (sin phi)) (cos phi) 0))

(define (db-from-field amplitude reference directivity-db)
  (and (> amplitude 0)
       (+ directivity-db (* 20 (/ (log (/ amplitude reference)) (log 10))))))

;; The CSV deliberately retains the solver spherical basis. Racket performs
;; the rigid inverse transform on both the direction and complex E vector so
;; the resulting pattern shares the user's Antenna Turtle coordinate frame.
(define (parse-openems-nf2ff-results path frequency-mhz directivity-linear
                                      radiated-power transform run)
  (unless (file-exists? path)
    (raise-user-error 'parse-openems-nf2ff-results
                      "OpenEMS NF2FF result file does not exist: ~a" path))
  (define rows
    (for/list ([line (in-list (file->lines path))]
               #:unless (string=? (string-trim line) ""))
      (define fields (map string->number (string-split line ",")))
      (unless (and (= (length fields) 6) (andmap number? fields))
        (error 'parse-openems-nf2ff-results "invalid NF2FF row: ~e" line))
      fields))
  (when (null? rows)
    (error 'parse-openems-nf2ff-results "NF2FF result contains no samples"))
  (define field-norms
    (for/list ([row (in-list rows)])
      (match-define (list _theta _phi et-real et-imag ep-real ep-imag) row)
      (sqrt (+ (sqr (magnitude (make-rectangular et-real et-imag)))
               (sqr (magnitude (make-rectangular ep-real ep-imag)))))))
  (define maximum-field (apply max field-norms))
  (unless (> maximum-field 0)
    (error 'parse-openems-nf2ff-results "NF2FF result has zero field everywhere"))
  (define directivity-db (* 10 (/ (log directivity-linear) (log 10))))
  (define samples
    (for/list ([row (in-list rows)] [field-norm (in-list field-norms)])
      (match-define (list theta-deg phi-deg et-real et-imag ep-real ep-imag) row)
      (define theta (degrees->radians theta-deg))
      (define phi (degrees->radians phi-deg))
      (define solver-direction (spherical-direction theta phi))
      (define user-direction
        (unit-vector (matrix-rotate transform solver-direction)))
      (define solver-e-theta (make-rectangular et-real et-imag))
      (define solver-e-phi (make-rectangular ep-real ep-imag))
      (define solver-field
        (for/vector ([theta-component
                      (in-vector (spherical-theta-basis theta phi))]
                     [phi-component
                      (in-vector (spherical-phi-basis theta phi))])
          (+ (* solver-e-theta theta-component)
             (* solver-e-phi phi-component))))
      (define user-field (matrix-rotate transform solver-field))
      (define user-theta
        (acos (max -1.0 (min 1.0 (vector-ref user-direction 2)))))
      (define user-phi
        (let ([angle (atan (vector-ref user-direction 1)
                           (vector-ref user-direction 0))])
          (if (negative? angle) (+ angle (* 2 pi)) angle)))
      (define user-e-theta
        (complex-dot user-field (spherical-theta-basis user-theta user-phi)))
      (define user-e-phi
        (complex-dot user-field (spherical-phi-basis user-theta user-phi)))
      (define polarization
        (analyze-polarization user-e-theta user-e-phi))
      (define sample
        (nec2c-pattern-sample
         frequency-mhz theta-deg phi-deg
         (- 90 (radians->degrees user-theta))
         (radians->degrees user-phi)
         (db-from-field (magnitude user-e-theta) maximum-field directivity-db)
         (db-from-field (magnitude user-e-phi) maximum-field directivity-db)
         (db-from-field field-norm maximum-field directivity-db)
         (polarization-state-axial-ratio polarization)
         (polarization-state-tilt-deg polarization)
         (case (polarization-state-sense polarization)
           [(rhcp) 'right]
           [(lhcp) 'left]
           [else #f])
         user-e-theta user-e-phi))
      (set-nec2c-pattern-sample-direction! sample user-direction)
      sample))
  (define theta-values (remove-duplicates (map first rows)))
  (define phi-values (remove-duplicates (map second rows)))
  (nec2c-pattern-grid
   (hash 'backend 'openems
         'run run
         'frequency_mhz frequency-mhz
         'maximum_directivity_db directivity-db
         'radiated_power_w radiated-power)
   theta-values phi-values samples))

(define (angular-values who stop step #:include-stop? [include-stop? #t])
  (positive-real who step "angular step in degrees")
  (define quotient (/ stop step))
  (define count (inexact->exact (round quotient)))
  (unless (< (abs (- quotient count)) 1e-8)
    (raise-arguments-error who
                           "angular step must divide the angular range exactly"
                           "range" stop "step" step))
  (for/list ([index (in-range (if include-stop? (add1 count) count))])
    (* index step)))

(define (nf2ff-grid-matches? path theta-values phi-values)
  (and
   (file-exists? path)
   (with-handlers ([exn:fail? (lambda (_failure) #f)])
     (define actual
       (for/list ([line (in-list (file->lines path))]
                  #:unless (string=? (string-trim line) ""))
         (define fields (map string->number (string-split line ",")))
         (unless (and (= (length fields) 6) (andmap number? fields))
           (error 'nf2ff-grid-matches? "invalid NF2FF row"))
         (take fields 2)))
     (define expected
       (for*/list ([theta (in-list theta-values)]
                   [phi (in-list phi-values)])
         (list theta phi)))
     (and (= (length actual) (length expected))
          (for/and ([got (in-list actual)] [wanted (in-list expected)])
            (for/and ([a (in-list got)] [b (in-list wanted)])
              (< (abs (- a b)) 1e-8)))))))

(define (write-nf2ff-driver directory simulation-path frequency-hz
                            theta-values phi-values suffix)
  (define path (build-path directory (format "postprocess-nf2ff-~a.m" suffix)))
  (call-with-output-file path
    #:exists 'truncate/replace
    (lambda (out)
      (define (line format-string . values)
        (apply fprintf out (string-append format-string "\n") values))
      (write-octave-openems-loader line)
      (line "load('~a/nf2ff-box.mat');" simulation-path)
      (line "frequency = ~a;" (number-string frequency-hz))
      (line "theta = (~a) * pi / 180;" (octave-vector theta-values))
      (line "phi = (~a) * pi / 180;" (octave-vector phi-values))
      (line "nf2ff = CalcNF2FF(nf2ff, '~a', frequency, theta, phi, 'Center', [0 0 0], 'Mode', 1, 'Outfile', 'nf2ff-~a.h5');"
            simulation-path suffix)
      (line "fid = fopen('~a/nf2ff-~a.csv', 'w');" simulation-path suffix)
      (line "Etheta = nf2ff.E_theta{1}; Ephi = nf2ff.E_phi{1};")
      (line "for ti = 1:numel(theta)")
      (line "  for pi_idx = 1:numel(phi)")
      (line "    fprintf(fid, '%.17g,%.17g,%.17g,%.17g,%.17g,%.17g\\n', theta(ti)*180/pi, phi(pi_idx)*180/pi, real(Etheta(ti,pi_idx)), imag(Etheta(ti,pi_idx)), real(Ephi(ti,pi_idx)), imag(Ephi(ti,pi_idx)));")
      (line "  end")
      (line "end")
      (line "fclose(fid);")
      (line "fid = fopen('~a/nf2ff-~a-metadata.csv', 'w');"
            simulation-path suffix)
      (line "fprintf(fid, '%.17g,%.17g,%.17g\\n', frequency, nf2ff.Dmax(1), nf2ff.Prad(1));")
      (line "fclose(fid);")))
  path)

(define (best-match-frequency result)
  (openems-port-sample-frequency-mhz
   (argmin (lambda (sample)
             (magnitude
              (openems-port-sample-reflection-coefficient sample)))
           (openems-sweep-result-samples result))))

(define (openems-radiation-grid result
                                 #:frequency [requested-frequency #f]
                                 #:excitation [requested-excitation #f]
                                 #:theta-step [theta-step 2]
                                 #:phi-step [phi-step 2]
                                 #:octave [requested-octave #f]
                                 #:reuse? [reuse? #t]
                                 #:timeout [timeout #f])
  (unless (or (openems-sweep-result? result)
              (openems-multiport-result? result)
              (openems-source-result? result))
    (raise-argument-error
     'openems-radiation-grid
     (string-append
      "(or/c openems-sweep-result? openems-multiport-result? "
      "openems-source-result?)") result))
  (unless (or (not timeout) (and (finite-real? timeout) (> timeout 0)))
    (raise-argument-error 'openems-radiation-grid
                          "(or/c #f positive-real?)" timeout))
  (unless (boolean? reuse?)
    (raise-argument-error 'openems-radiation-grid "boolean?" reuse?))
  (define multiport? (openems-multiport-result? result))
  (define source-driven? (openems-source-result? result))
  (define run
    (cond [multiport? (openems-multiport-result-run result)]
          [source-driven? (openems-source-result-run result)]
          [else (openems-sweep-result-run result)]))
  (define result-ports
    (cond
      [source-driven? '()]
      [multiport?
        (openems-multiport-result-ports result)
       ]
      [else (list
         (openems-result-port
          (openems-sweep-result-port-name result)
          (openems-sweep-result-reference-impedance result)))]))
  (define source-name
    (and source-driven? (openems-source-result-source-name result)))
  (define manifest (openems-run-info-manifest run))
  (define driven-ports
    (for/list ([index (in-list (recorded-port-indices manifest (length result-ports)))])
      (list-ref result-ports (sub1 index))))
  (define excitation-port
    (cond
      [source-driven?
       (when (and requested-excitation
                  (not (equal? (format "~a" requested-excitation)
                               (format "~a" source-name))))
         (raise-arguments-error
          'openems-radiation-grid "unknown impressed source"
          "excitation" requested-excitation
          "available source" source-name))
       #f]
      [requested-excitation
        (or (for/first ([port (in-list driven-ports)]
                        #:when
                        (equal? (format "~a" (openems-result-port-name port))
                                (format "~a" requested-excitation)))
              port)
            (raise-arguments-error
             'openems-radiation-grid
             "unknown excitation port"
             "excitation" requested-excitation
             "available ports" (map openems-result-port-name driven-ports)))
       ]
      [else (first driven-ports)]))
  (define excitation-index
    (if source-driven? 1 (add1 (index-of result-ports excitation-port))))
  (define artifacts (openems-run-info-artifacts run))
  (unless (and (openems-artifacts-available? artifacts)
               (directory-exists? (openems-artifacts-directory artifacts)))
    (raise-user-error 'openems-radiation-grid
                      "the OpenEMS field artifacts have been released"))
  (define nf2ff-capability (hash-ref manifest 'nf2ff #f))
  (when (and (hash? nf2ff-capability)
             (not (hash-ref nf2ff-capability 'enabled #t)))
    (raise-user-error
     'openems-radiation-grid
     (string-append
      "radiation fields were not recorded for this simulation; "
      "rerun with record-radiation #t (or #:record-radiation? #t for "
      "openems-sweep)")))
  (define sweep (hash-ref manifest 'sweep))
  (define frequency
    (cond
      [(not requested-frequency) (hash-ref manifest 'model_frequency_mhz)]
      [(eq? requested-frequency 'best-match)
       (cond
         [source-driven?
          (raise-arguments-error
           'openems-radiation-grid
           "best-match frequency is undefined for an impressed source"
           "frequency" requested-frequency)]
         [multiport?
           (best-match-frequency
            (openems-sweep-result
             run
             (openems-result-port-name excitation-port)
             (openems-result-port-reference-impedance excitation-port)
             (hash-ref (openems-multiport-result-input-samples result)
                       (openems-result-port-name excitation-port))))]
         [else (best-match-frequency result)])]
      [(finite-real? requested-frequency) requested-frequency]
      [else
       (raise-argument-error 'openems-radiation-grid
                             "(or/c #f 'best-match positive-real?)"
                             requested-frequency)]))
  (unless (<= (hash-ref sweep 'start_mhz) frequency
              (hash-ref sweep 'stop_mhz))
    (raise-arguments-error
     'openems-radiation-grid
     "requested frequency is outside the recorded excitation sweep"
     "frequency" frequency
     "sweep" (list (hash-ref sweep 'start_mhz) (hash-ref sweep 'stop_mhz))))
  (define theta-values
    (angular-values 'openems-radiation-grid 180 theta-step))
  (define phi-values
    (angular-values 'openems-radiation-grid 360 phi-step #:include-stop? #f))
  (define suffix
    (regexp-replace*
     #px"[^0-9A-Za-z]+"
     (cond
       [source-driven? (format "~a-~aMHz" source-name frequency)]
       [multiport?
         (format "~a-~aMHz"
                 (openems-result-port-name excitation-port) frequency)
        ]
       [else (format "~aMHz" frequency)])
     "_"))
  (define directory (openems-artifacts-directory artifacts))
  (define simulation-relative-path
    (if multiport?
        (format "simulation/excitation-~a" excitation-index)
        "simulation"))
  (define excitation-simulation-directory
    (build-path directory simulation-relative-path))
  (define stdout-path (build-path directory (format "nf2ff-~a.stdout" suffix)))
  (define stderr-path (build-path directory (format "nf2ff-~a.stderr" suffix)))
  (define result-path
    (build-path excitation-simulation-directory
                (format "nf2ff-~a.csv" suffix)))
  (define metadata-path
    (build-path excitation-simulation-directory
                (format "nf2ff-~a-metadata.csv" suffix)))
  (define reused?
    (and reuse?
         (file-exists? metadata-path)
         (nf2ff-grid-matches? result-path theta-values phi-values)))
  (define elapsed
    (if reused?
        0
        (let ()
          (define driver
            (write-nf2ff-driver directory simulation-relative-path
                                (* frequency 1e6)
                                theta-values phi-values suffix))
          (define destination (openems-use-ssh-alias))
          (define octave
            (resolve-job-octave
             destination requested-octave
             (and (not (hash-ref (hash-ref manifest 'solver (hash)) 'ssh_destination #f))
                  (openems-run-info-octave-executable run))))
          (define-values (status timed-out? cancelled? elapsed)
            (run-octave-command
             destination octave
             (list "--quiet" "--no-gui"
                   (path->string (file-name-from-path driver)))
             directory stdout-path stderr-path timeout))
          (when (or timed-out? cancelled? (not (zero? status)))
            (raise-user-error
             'openems-radiation-grid
             "NF2FF postprocessing ~a; artifacts retained in ~a\n~a"
             (cond
               [timed-out? "timed out"]
               [cancelled? "was cancelled"]
               [else (format "exited with status ~a" status)])
             directory
             (if (file-exists? stderr-path) (file->string stderr-path) "")))
          elapsed)))
  (define metadata (read-number-list metadata-path))
  (unless (= (length metadata) 3)
    (error 'openems-radiation-grid "invalid NF2FF metadata: ~e" metadata))
  (match-define (list _frequency-hz directivity radiated-power) metadata)
  (define updated-manifest
    (hash-set*
     manifest
     'nf2ff_last_postprocess
     (hash 'frequency_mhz (exact->inexact frequency)
           'excitation_port
           (format "~a" (if source-driven?
                             source-name
                             (openems-result-port-name excitation-port)))
           'theta_step_deg (exact->inexact theta-step)
           'phi_step_deg (exact->inexact phi-step)
           'elapsed_ms elapsed
           'reused_existing reused?
           'maximum_directivity_linear directivity
           'radiated_power_w radiated-power)
     'artifacts (artifact-sizes directory)))
  ;; Loaded artifact directories are caller-owned and may be read-only. Keep
  ;; postprocessing metadata in the returned run without mutating them.
  (when (openems-artifacts-temporary? artifacts)
    (write-manifest directory updated-manifest))
  (define updated-run
    (struct-copy openems-run-info run [manifest updated-manifest]))
  (parse-openems-nf2ff-results
   result-path frequency directivity radiated-power
   (hash-ref manifest 'solver_to_user_transform)
   updated-run))

(define (make-progress-window title maximum-timesteps end-criteria directory)
  (with-handlers ([exn:fail?
                   (lambda (failure)
                     (fprintf (current-error-port)
                              "OpenEMS progress window unavailable: ~a\n"
                              (exn-message failure))
                     #f)])
    ((dynamic-require openems-progress-path 'make-openems-progress-window)
     title maximum-timesteps
     (* 10 (/ (log end-criteria) (log 10)))
     (path->string directory))))

(define (latest-progress-values path)
  (and (file-exists? path)
       (let-values
           ([(latest _excitation)
             (for/fold ([latest #f] [excitation #f])
                       ([line (in-list (file->lines path))])
               (define excitation-match
                 (regexp-match openems-excitation-line-rx line))
               (define next-excitation
                 (if excitation-match
                     (list (string->number (list-ref excitation-match 1))
                           (string->number (list-ref excitation-match 2)))
                     excitation))
               (define match (regexp-match openems-progress-line-rx line))
               (values
                (if match
                    (list line
                          (list-ref match 1)
                          (string->number (list-ref match 2))
                          (string->number (list-ref match 3))
                          (string->number
                           (regexp-replace*
                            #px"[[:space:]]"
                            (list-ref match 4)
                            ""))
                          next-excitation)
                    latest)
                next-excitation))])
         latest)))

(define (solver-finished? path)
  (and (file-exists? path)
       (for/or ([line (in-list (file->lines path))])
         (regexp-match? #px"^Time for [0-9]+ iterations" line))))

(define (run-command executable arguments directory stdout-path stderr-path timeout
                     [progress #f] #:stdin-path [stdin-path #f]
                     #:monitor? [monitor? #t] #:close-progress? [close-progress? #t])
  (define started (current-inexact-milliseconds))
  (define environment
    (environment-variables-copy (current-environment-variables)))
  (environment-variables-set! environment #"LC_ALL" #"C")
  (define-values (process timed-out? cancelled?)
    (parameterize ([current-environment-variables environment]
                   [current-directory directory])
      (call-with-output-file stdout-path
        #:exists 'truncate/replace
        (lambda (stdout)
          (call-with-output-file stderr-path
            #:exists 'truncate/replace
            (lambda (stderr)
              ;; Octave launches OpenEMS as a child. A dedicated process group
              ;; lets cancellation, timeout, and Ctrl-C terminate the complete
              ;; solver tree instead of merely killing the Octave parent.
              (define (launch input)
                (apply subprocess stdout input stderr 'new executable arguments))
              (define-values (process _stdout stdin _stderr)
                (if stdin-path
                    (call-with-input-file stdin-path launch #:mode 'binary)
                    (launch #f)))
              (when stdin (close-output-port stdin))
              (define stop-monitor? (box #f))
              (define monitor
                (and progress monitor?
                     (thread
                      (lambda ()
                        (let loop ([previous-line #f] [finishing? #f])
                          (unless (unbox stop-monitor?)
                            (define values
                              (with-handlers ([exn:fail? (lambda (_failure) #f)])
                                (latest-progress-values stdout-path)))
                            (define next-line
                              (if values (first values) previous-line))
                            (when (and values
                                       (not (equal? next-line previous-line)))
                              (apply (hash-ref progress 'update) (rest values)))
                            (define next-finishing?
                              (or finishing?
                                  (with-handlers
                                      ([exn:fail? (lambda (_failure) #f)])
                                    (solver-finished? stdout-path))))
                            (when (and next-finishing? (not finishing?))
                              ((hash-ref progress 'phase)
                               "FDTD complete; extracting port results…"))
                            (sleep 0.25)
                            (loop next-line next-finishing?)))))))
              (define (finish-progress!)
                (set-box! stop-monitor? #t)
                (when monitor (thread-wait monitor))
                (when (and progress close-progress?) ((hash-ref progress 'close))))
              (define process-event
                (handle-evt process (lambda (_process) 'completed)))
              (define cancel-event
                (and progress (hash-ref progress 'cancel-evt #f)))
              (define wait-events
                (if cancel-event
                    (list process-event
                          (handle-evt cancel-event
                                      (lambda (_event) 'cancelled)))
                    (list process-event)))
              (define outcome
                (with-handlers
                    ([exn:break?
                      (lambda (failure)
                        (subprocess-kill process #t)
                        (sync process)
                        (finish-progress!)
                        (raise failure))])
                  (if timeout
                      (apply sync/timeout timeout wait-events)
                      (apply sync wait-events))))
              (define timed-out? (not outcome))
              (define cancelled? (eq? outcome 'cancelled))
              (when (or timed-out? cancelled?)
                (subprocess-kill process #t)
                (sync process))
              (finish-progress!)
              (values process timed-out? cancelled?)))))))
  (values (subprocess-status process)
          timed-out?
          cancelled?
          (- (current-inexact-milliseconds) started)))

(define (run-octave-command destination octave arguments directory stdout-path stderr-path
                            timeout [progress #f])
  (if destination
      (run-openems-over-ssh destination arguments directory stdout-path stderr-path
                            timeout progress run-command)
      (run-command octave arguments directory stdout-path stderr-path timeout progress)))

(define (artifact-sizes directory)
  (for/list ([path (in-directory directory)] #:when (file-exists? path))
    (hash 'path (path->string (find-relative-path directory path))
          'bytes (file-size path))))

(define (git-revision)
  (define git (find-executable-path "git"))
  (and git
       (let ([output (open-output-string)])
         (define success?
           (parameterize ([current-output-port output]
                          [current-error-port (open-output-nowhere)])
             (system* git "rev-parse" "HEAD")))
         (and success? (string-trim (get-output-string output))))))

(define (openems-sweep start-mhz stop-mhz
                       #:steps [steps 101]
                       #:cells-per-wavelength [cells-per-wavelength 20]
                       #:minimum-dielectric-cells
                       [minimum-dielectric-cells
                        default-minimum-dielectric-cells]
                       #:minimum-trace-cells
                       [minimum-trace-cells default-minimum-trace-cells]
                       #:metal-edge-resolution
                       [requested-metal-edge-resolution #f]
                       #:mesh-grading [mesh-grading 1.4]
                       #:padding-wavelengths [padding-wavelengths 0.5]
                       #:max-timesteps [maximum-timesteps
                                        default-maximum-timesteps]
                       #:end-criteria [end-criteria default-end-criteria]
                       #:wire-segments [wire-segments 24]
                       #:minimum-wire-cells [minimum-wire-cells #f]
                       #:wire-halo-radii [wire-halo-radii 2]
                       #:octave [requested-octave #f]
                       #:keep-artifacts? [keep? #t]
                       #:excite [requested-port #f]
                       #:progress? [progress? #t]
                       #:quiet? [quiet? #f]
                       #:record-radiation? [record-radiation? #t]
                       #:field-capture [capture #f]
                       #:dry-run? [dry-run? #f]
                       #:timeout [timeout #f])
  (unless (boolean? quiet?)
    (raise-argument-error 'openems-sweep "boolean?" quiet?))
  (when (model-has-wire-coatings?)
    (raise-user-error
     'openems-sweep
     "coated wires are currently supported only by the NEC2C backend"))
  (define (run)
    (call-with-derived-wire-scene
     (lambda (derivation)
       (openems-sweep/prepared
        start-mhz stop-mhz
        #:steps steps
        #:cells-per-wavelength cells-per-wavelength
        #:minimum-dielectric-cells minimum-dielectric-cells
        #:minimum-trace-cells minimum-trace-cells
        #:metal-edge-resolution requested-metal-edge-resolution
        #:mesh-grading mesh-grading
        #:padding-wavelengths padding-wavelengths
        #:max-timesteps maximum-timesteps
        #:end-criteria end-criteria
        #:minimum-wire-cells minimum-wire-cells
        #:wire-halo-radii wire-halo-radii
        #:octave requested-octave
        #:keep-artifacts? keep?
        #:excite requested-port
        #:progress? progress?
        #:record-radiation? record-radiation?
        #:field-capture capture
        #:dry-run? dry-run?
        #:timeout timeout
        #:wire-derivation derivation))
     #:segments wire-segments
     #:derive-port? (null? (model-sources))))
  (if quiet?
      (parameterize ([current-output-port (open-output-nowhere)]
                     [current-error-port (open-output-nowhere)])
        (run))
      (run)))

(define (openems-sweep/prepared start-mhz stop-mhz
                       #:steps [steps 101]
                       #:cells-per-wavelength [cells-per-wavelength 20]
                       #:minimum-dielectric-cells
                       [minimum-dielectric-cells
                        default-minimum-dielectric-cells]
                       #:minimum-trace-cells
                       [minimum-trace-cells default-minimum-trace-cells]
                       #:metal-edge-resolution
                       [requested-metal-edge-resolution #f]
                       #:mesh-grading [mesh-grading 1.4]
                       #:padding-wavelengths [padding-wavelengths 0.5]
                       #:max-timesteps [maximum-timesteps
                                        default-maximum-timesteps]
                       #:end-criteria [end-criteria default-end-criteria]
                       #:minimum-wire-cells [minimum-wire-cells #f]
                       #:wire-halo-radii [wire-halo-radii 2]
                       #:octave [requested-octave #f]
                       #:keep-artifacts? [keep? #t]
                       #:excite [requested-port #f]
                       #:progress? [progress? #t]
                       #:record-radiation? [record-radiation? #t]
                       #:field-capture [capture #f]
                       #:dry-run? [dry-run? #f]
                       #:timeout [timeout #f]
                       #:wire-derivation [wire-derivation #f])
  (positive-real 'openems-sweep start-mhz "start frequency in MHz")
  (positive-real 'openems-sweep stop-mhz "stop frequency in MHz")
  (unless (> stop-mhz start-mhz)
    (raise-arguments-error 'openems-sweep
                           "stop frequency must be greater than start frequency"
                           "start" start-mhz "stop" stop-mhz))
  (unless (and (exact-integer? steps) (>= steps 2))
    (raise-argument-error 'openems-sweep "exact integer >= 2" steps))
  (positive-real 'openems-sweep cells-per-wavelength "cells per wavelength")
  (unless (exact-positive-integer? minimum-dielectric-cells)
    (raise-argument-error
     'openems-sweep "exact-positive-integer?" minimum-dielectric-cells))
  (unless (exact-positive-integer? minimum-trace-cells)
    (raise-argument-error
     'openems-sweep "exact-positive-integer?" minimum-trace-cells))
  (unless (or (not requested-metal-edge-resolution)
              (and (finite-real? requested-metal-edge-resolution)
                   (positive? requested-metal-edge-resolution)))
    (raise-argument-error
     'openems-sweep "(or/c #f positive-real?)"
     requested-metal-edge-resolution))
  (unless (and (finite-real? mesh-grading) (> mesh-grading 1))
    (raise-argument-error 'openems-sweep "real > 1" mesh-grading))
  (positive-real 'openems-sweep padding-wavelengths "padding wavelengths")
  (unless (exact-positive-integer? maximum-timesteps)
    (raise-argument-error 'openems-sweep "exact-positive-integer?" maximum-timesteps))
  (unless (and (finite-real? end-criteria) (> end-criteria 0) (< end-criteria 1))
    (raise-argument-error 'openems-sweep "real strictly between 0 and 1" end-criteria))
  (unless (or (not minimum-wire-cells)
              (and (exact-integer? minimum-wire-cells)
                   (>= minimum-wire-cells 2)))
    (raise-argument-error
     'openems-sweep "#f or exact integer >= 2" minimum-wire-cells))
  (unless (and (finite-real? wire-halo-radii) (>= wire-halo-radii 1))
    (raise-argument-error 'openems-sweep "real >= 1" wire-halo-radii))
  (unless (boolean? keep?)
    (raise-argument-error 'openems-sweep "boolean?" keep?))
  (unless (boolean? progress?)
    (raise-argument-error 'openems-sweep "boolean?" progress?))
  (unless (boolean? record-radiation?)
    (raise-argument-error 'openems-sweep "boolean?" record-radiation?))
  (unless (boolean? dry-run?)
    (raise-argument-error 'openems-sweep "boolean?" dry-run?))
  (unless (or (not capture) (field-capture? capture))
    (raise-argument-error 'openems-sweep "(or/c #f field-capture?)" capture))
  (when (and capture
             (not (<= start-mhz (field-capture-frequency capture) stop-mhz)))
    (raise-arguments-error
     'openems-sweep
     "field-capture frequency must be inside the simulation sweep"
     "capture frequency (MHz)" (field-capture-frequency capture)
     "sweep start (MHz)" start-mhz
     "sweep stop (MHz)" stop-mhz))
  (unless (or (not timeout) (and (finite-real? timeout) (> timeout 0)))
    (raise-argument-error 'openems-sweep "(or/c #f positive-real?)" timeout))
  (validate-model!)
  (validate-solid-scene!)
  (define user-sources (model-sources))
  (define user-ports (model-ports))
  (when (and (null? (model-bodies)) (null? (model-sheets))
             (null? user-sources))
    (raise-user-error 'openems-sweep
                      "the scene has no volume bodies, sheets, or impressed source"))
  (when (and (null? user-ports) (null? user-sources))
    (raise-user-error
     'openems-sweep
     "OpenEMS requires a lumped port or an impressed source"))
  (when (and (pair? user-ports) (pair? user-sources))
    (raise-user-error
     'openems-sweep
     "impressed sources and lumped ports cannot be active in the same run"))
  (unless (<= (length user-sources) 1)
    (raise-user-error
     'openems-sweep
     "the experimental backend currently supports exactly one impressed source"))
  (unless (or (not requested-port) (symbol? requested-port) (string? requested-port))
    (raise-argument-error 'openems-sweep "(or/c #f symbol? string?)" requested-port))
  (define port-names (map lumped-port-name user-ports))
  (define driven-port-indices
    (cond
      [requested-port
       (define matches
         (indexes-of (map (lambda (name) (format "~a" name)) port-names)
                     (format "~a" requested-port)))
       (unless (= (length matches) 1)
         (raise-arguments-error 'openems-sweep
                                "#:excite must name exactly one model port"
                                "requested port" requested-port
                                "available ports" port-names))
       (list (add1 (first matches)))]
      [else (range 1 (add1 (length user-ports)))]))
  (define excitation-indices
    (if (pair? user-sources) '(1) driven-port-indices))
  (define excitation-names
    (if (pair? user-sources)
        (map impressed-source-name user-sources)
        (for/list ([index (in-list driven-port-indices)])
          (list-ref port-names (sub1 index)))))
  ;; One-port models retain automatic convenience alignment. Multiport models
  ;; deliberately preserve user coordinates and must already be grid-aligned.
  (define transform (simulation-transform user-ports))
  (define capture-ordinal (capture-excitation-index capture excitation-names))
  (define capture-excitation
    (and capture-ordinal (list-ref excitation-indices (sub1 capture-ordinal))))
  (define capture-constraints
    (if capture
        (map (lambda (slice)
               (capture-slice-constraint slice transform))
             (field-capture-slices capture))
        '()))
  (define mesh-constraints
    (append
     (map (lambda (constraint)
            (transform-mesh-constraint constraint transform))
          (model-mesh-constraints))
     (append-map
      (lambda (source) (source-mesh-constraints source transform))
      user-sources)
     capture-constraints))
  (define destination (openems-use-ssh-alias))
  (define octave (resolve-job-octave destination requested-octave))
  (define directory
    (make-temporary-file "antenna-turtle-openems~a" 'directory))
  (printf "OpenEMS artifacts: ~a\n" directory)
  (flush-output)
  (define simulation-directory (build-path directory "simulation"))
  (define driver-path (build-path directory "run-openems.m"))
  (define manifest-path (build-path directory "simulation-manifest.rktd"))
  (define artifacts
    (openems-artifacts directory driver-path simulation-directory
                       manifest-path #t #t))
  (define stdout-path (build-path directory "octave.stdout"))
  (define stderr-path (build-path directory "octave.stderr"))
  (define inverse-transform (inverse-rigid-transform transform))
  (define ports
    (map (lambda (port) (transform-port port transform)) user-ports))
  (define sources
    (map (lambda (source) (transform-source source transform)) user-sources))
  (for ([source (in-list sources)]
        #:when (> (impressed-source-length source)
                  (/ (model-wavelength) 10)))
    (printf
     (string-append
      "OpenEMS source warning: impressed source ~a is ~a m long "
      "(more than wavelength/10); its field need not resemble a point "
      "electric dipole.\n")
     (impressed-source-name source) (impressed-source-length source)))
  (define components
    (map (lambda (component) (transform-component component transform))
         (model-components)))
  (validate-component-alignment! components)
  (define bodies (transform-and-export-bodies directory transform))
  (define sheets (transform-and-export-sheets transform))
  (for ([sheet (in-list sheets)]
        #:when (exported-sheet-trace-width sheet))
    (define treatment (trace-mesh-treatment sheet))
    (printf "OpenEMS trace mesh: ~a -- ~a~a\n"
            (exported-sheet-name sheet)
            (if (eq? (exported-sheet-mesh-edges sheet) 'exact)
                "exact boundary mesh lines"
                (case treatment
                  [(ideal-orthogonal) "ideal orthogonal metal-edge treatment"]
                  [(hybrid) "hybrid orthogonal/oblique treatment"]
                  [else "oblique width-based Cartesian refinement"]))
            (if (eq? treatment 'ideal-orthogonal)
                ""
                (format "; target ~a cells across width"
                        minimum-trace-cells))))
  (for ([body (in-list bodies)]
        #:when (em-material-loss-spec (exported-body-material body)))
    (define material (exported-body-material body))
    (case (dielectric-loss-kind material)
      [(broad)
       (define-values (lower-mhz upper-mhz)
         (dielectric-broadband-range-mhz material (model-frequency)))
       (printf
        (string-append
         "OpenEMS material notice: dielectric ~a uses a broadband causal fit "
         "from ~a to ~a MHz (tan(delta) ~a at ~a MHz); dispersive dielectric "
         "heat is not included in power accounting.\n")
        (em-material-name material) lower-mhz upper-mhz
        (material-loss-tangent (em-material-loss-spec material))
        (dielectric-reference-frequency-mhz material (model-frequency)))
       (unless (<= lower-mhz start-mhz stop-mhz upper-mhz)
         (printf
          (string-append
           "OpenEMS material warning: sweep ~a--~a MHz exceeds dielectric ~a's "
           "broadband fit range ~a--~a MHz; enlarge its loss range or "
           "model-dielectric factor.\n")
          start-mhz stop-mhz (em-material-name material)
          lower-mhz upper-mhz))]
      [(relax)
       (printf
        (string-append
         "OpenEMS material notice: dielectric ~a uses ~a explicit relaxation "
         "pole(s); dispersive dielectric heat is not included in power accounting.\n")
        (em-material-name material)
        (length (material-loss-value (em-material-loss-spec material))))]
      [else
       (printf
        (string-append
         "OpenEMS material notice: dielectric ~a uses loss tangent ~a at ~a MHz; "
         "the backend models it as constant conductivity, so loss is a narrowband approximation.\n")
        (em-material-name material)
        (material-loss-tangent (em-material-loss-spec material))
        (dielectric-reference-frequency-mhz material (model-frequency)))]))
  (for ([item (in-list (append bodies sheets))])
    (define material (geometry-material item))
    (define physical-thickness
      (cond [(exported-body? item) (exported-body-metal-thickness item)]
            [else (exported-sheet-thickness item)]))
    (when (and physical-thickness
               (memq (em-material-kind material) '(conductor conducting-sheet)))
      (define effective-thickness
        (conductor-effective-sheet-thickness
         material physical-thickness (model-frequency)))
      (when (< effective-thickness physical-thickness)
        (printf
         (string-append
          "OpenEMS material notice: conductor ~a is ~a m thick; using ~a m "
          "(ten skin depths at ~a MHz) for the narrowband sheet model.\n")
         (em-material-name material) physical-thickness effective-thickness
         (model-frequency)))))
  (flush-output)
  (define geometry (append bodies sheets))
  (when (and capture (field-capture-current capture)
             (not (for/or ([item (in-list geometry)])
                    (memq (em-material-kind (geometry-material item))
                          '(pec conductor conducting-sheet)))))
    (raise-user-error
     'openems-sweep
     (string-append
      "field-capture requested conductor currents, but the exported scene "
      "contains no PEC or finite-conductivity conductor geometry")))
  ;; The derived capsule union contains many axis-aligned facets very close to
  ;; the mathematical radius because its circular cross-section is polygonal.
  ;; Those facets are OpenEMS geometry, not independently required mesh
  ;; planes.  Diameter-aware wire helpers below replace their generic
  ;; conductor-boundary locks and avoid near-coincident sliver cells.
  (define wire-body-name
    (and wire-derivation
         (solid-body-name (wire-solid-derivation-body wire-derivation))))
  (define mesh-geometry
    (if wire-body-name
        (filter (lambda (item)
                  (not (and (exported-body? item)
                            (equal? (exported-body-name item)
                                    wire-body-name))))
                geometry)
        geometry))
  (define dielectric-loss-accounting?
    (for/or ([body (in-list bodies)])
      (and (eq? (em-material-kind (exported-body-material body)) 'dielectric)
           (not (dielectric-dispersive? (exported-body-material body)))
           (> (dielectric-effective-conductivity
               (exported-body-material body) (model-frequency))
              0))))
  (define dispersive-dielectric?
    (for/or ([body (in-list bodies)])
      (and (eq? (em-material-kind (exported-body-material body)) 'dielectric)
           (dielectric-dispersive? (exported-body-material body)))))
  (validate-component-contacts! geometry components)
  (define geometry-minima
    (for/list ([item (in-list geometry)]) (geometry-minimum item)))
  (define geometry-maxima
    (for/list ([item (in-list geometry)]) (geometry-maximum item)))
  (define component-minima
    (for/list ([component (in-list components)])
      (define-values (minimum _maximum) (component-bounds component)) minimum))
  (define component-maxima
    (for/list ([component (in-list components)])
      (define-values (_minimum maximum) (component-bounds component)) maximum))
  (define source-minima
    (for/list ([source (in-list sources)])
      (map min (point->list (impressed-source-start source))
           (point->list (impressed-source-stop source)))))
  (define source-maxima
    (for/list ([source (in-list sources)])
      (map max (point->list (impressed-source-start source))
           (point->list (impressed-source-stop source)))))
  (define all-minima (append geometry-minima component-minima source-minima))
  (define all-maxima (append geometry-maxima component-maxima source-maxima))
  (define minimum
    (for/list ([axis (in-range 3)])
      (apply min (map (lambda (bounds) (list-ref bounds axis)) all-minima))))
  (define maximum
    (for/list ([axis (in-range 3)])
      (apply max (map (lambda (bounds) (list-ref bounds axis)) all-maxima))))
  (define wavelength-min (/ speed-of-light (* stop-mhz 1e6)))
  (define maximum-index
    (sqrt
     (for/fold ([maximum 1]) ([body (in-list bodies)])
       (define material (exported-body-material body))
       (if (eq? (em-material-kind material) 'dielectric)
           (max maximum
                (* (dielectric-maximum-relative-permittivity
                    material (model-frequency))
                   (em-material-relative-permeability material)))
           maximum))))
  (define material-wavelength-min (/ wavelength-min maximum-index))
  (define max-resolution (/ material-wavelength-min cells-per-wavelength))
  (define metal-edge-resolution
    (or requested-metal-edge-resolution (/ max-resolution 2)))
  ;; Eight PML cells plus two ordinary cells must fit between every radiator
  ;; and the domain wall. Honor larger user padding, but silently enlarge a
  ;; too-small request rather than allowing conductors into the absorber.
  (define padding
    (max (* wavelength-min padding-wavelengths)
         (* 10 max-resolution)))
  (define domain-min (map (lambda (value) (- value padding)) minimum))
  (define domain-max (map (lambda (value) (+ value padding)) maximum))
  (define field-dumps
    (capture-dumps capture capture-constraints geometry
                   domain-min domain-max metal-edge-resolution))
  (validate-mesh-constraint-domain! mesh-constraints domain-min domain-max)
  (define wire-mesh-values
    (if wire-derivation
        (for/list ([axis (in-range 3)])
          (wire-refinement-axis-values
           (model-edges) transform axis
           minimum-wire-cells wire-halo-radii))
        '(() () ())))
  (when (and wire-derivation (ormap pair? wire-mesh-values))
    (printf
     (string-append
      "OpenEMS wire mesh: ~a refinement adds ~a/~a/~a "
      "X/Y/Z helper lines for capsule geometry\n")
     (if minimum-wire-cells
         (format "reference (~a cells/diameter, ~a-radius halo)"
                 minimum-wire-cells wire-halo-radii)
         "diameter-aware")
     (length (first wire-mesh-values))
     (length (second wire-mesh-values))
     (length (third wire-mesh-values))))
  (define critical-x
    (critical-axis-values mesh-geometry ports components mesh-constraints
                          (first wire-mesh-values) 0
                          (first domain-min) (first domain-max) max-resolution
                          minimum-dielectric-cells minimum-trace-cells
                          metal-edge-resolution))
  (define critical-y
    (critical-axis-values mesh-geometry ports components mesh-constraints
                          (second wire-mesh-values) 1
                          (second domain-min) (second domain-max) max-resolution
                          minimum-dielectric-cells minimum-trace-cells
                          metal-edge-resolution))
  (define critical-z
    (critical-axis-values mesh-geometry ports components mesh-constraints
                          (third wire-mesh-values) 2
                          (third domain-min) (third domain-max) max-resolution
                          minimum-dielectric-cells minimum-trace-cells
                          metal-edge-resolution))
  (define port-priorities
    (map (lambda (port) (derive-port-priority geometry port)) ports))
  (define component-priorities
    (map (lambda (component) (derive-component-priority geometry component))
         components))
  (define critical-grid (list critical-x critical-y critical-z))
  (define sheet-boxes
    (for/list ([sheet (in-list sheets)]) (taper-solver-boxes sheet critical-grid)))
  (define (required-axis-values axis)
    (append (mesh-constraint-axis-values mesh-constraints axis)
            (microstrip-mesh-axis-values ports axis)))
  (write-octave-driver directory bodies sheets sheet-boxes ports port-priorities sources
                       excitation-indices components component-priorities
                       start-mhz stop-mhz steps
                       critical-x critical-y critical-z max-resolution
                       (required-axis-values 0)
                       (required-axis-values 1)
                       (required-axis-values 2)
                       mesh-grading maximum-timesteps end-criteria
                       minimum maximum wavelength-min record-radiation?
                       field-dumps
                       (and capture (* 1e6 (field-capture-frequency capture)))
                       capture-excitation dry-run?)
  (define initial-manifest
    (hash
     'format_version 1
     'status "prepared"
     'antenna_turtle_version "0.5.0"
     'antenna_turtle_git_revision (or (git-revision) 'null)
     'manifold_version (format "~a" (m:manifold-version))
     'model_title (model-title)
     'model_frequency_mhz (exact->inexact (model-frequency))
     'sweep (hash 'start_mhz (exact->inexact start-mhz)
                  'stop_mhz (exact->inexact stop-mhz)
                  'steps steps)
     'user_to_solver_transform (matrix->lists transform)
     'solver_to_user_transform (matrix->lists inverse-transform)
     'geometry
     (append (map (lambda (body) (body-manifest body start-mhz stop-mhz)) bodies)
             (map (lambda (sheet) (sheet-manifest sheet start-mhz stop-mhz)) sheets))
     'solver_tapers
     (for/list ([sheet (in-list sheets)] [boxes (in-list sheet-boxes)] #:when boxes)
       (hash 'name (format "~a" (exported-sheet-name sheet))
             'boxes_m (for/list ([box (in-list boxes)])
                        (map (lambda (corner) (map exact->inexact corner)) box))))
     'lumped_elements
     (for/list ([component (in-list components)]
                [priority (in-list component-priorities)])
       (component-manifest component priority))
     'mesh_constraints (map mesh-constraint-manifest mesh-constraints)
     'wire_conversion
     (if wire-derivation
         (hash 'representation "capsule-union"
               'body_name
               (format "~a"
                       (solid-body-name
                        (wire-solid-derivation-body wire-derivation)))
               'edge_count (wire-solid-derivation-edge-count wire-derivation)
               'circular_segments (wire-solid-derivation-segments wire-derivation)
               'mesh_refinement
               (if minimum-wire-cells "reference-resolved" "diameter-aware")
               'minimum_wire_cells_across_diameter
               (or minimum-wire-cells 'null)
               'wire_halo_radii
               (if minimum-wire-cells
                   (exact->inexact wire-halo-radii)
                   'null)
               'mesh_helper_lines_by_axis
               (map length wire-mesh-values)
               'feed_edge_id
               (or (wire-solid-derivation-feed-edge-id wire-derivation) 'null)
               'derived_feed_gap_m
               (or (wire-solid-derivation-feed-gap wire-derivation) 'null)
               'feed_wire_radius_m
               (or (wire-solid-derivation-radius wire-derivation) 'null))
         'null)
     'port_count (length ports)
     'excitation_port_indices driven-port-indices
     'source_count (length sources)
     'sources
     (for/list ([source (in-list sources)] [index (in-naturals 1)])
       (hash 'index index
             'name (format "~a" (impressed-source-name source))
             'kind (symbol->string (impressed-source-kind source))
             'center_m (map exact->inexact
                            (point->list (impressed-source-center source)))
             'direction (map exact->inexact
                             (point->list (impressed-source-direction source)))
             'length_m (exact->inexact (impressed-source-length source))
             'amplitude (exact->inexact (impressed-source-amplitude source))
             'excitation_type 1
             'hard #t))
     'ports
     (for/list ([port (in-list ports)]
                [priority (in-list port-priorities)]
                [index (in-naturals 1)])
       (define-values (port-minimum port-maximum) (port-bounds port))
       (hash 'index index
             'name (format "~a" (lumped-port-name port))
             'impedance_ohms (exact->inexact (lumped-port-impedance port))
             'kind (if (microstrip-port? port) "microstrip" "lumped")
             'reference_offset_m
             (if (microstrip-port? port)
                 (exact->inexact (microstrip-port-reference-offset port))
                 'null)
             'reference_center_m (map exact->inexact (point->list (lumped-port-center port)))
             'feed_center_m (map exact->inexact (point->list (port-feed-center port)))
             'gap_m (exact->inexact (lumped-port-gap port))
             'width_m (exact->inexact (lumped-port-width port))
             'depth_m (exact->inexact (lumped-port-depth port))
             'minimum_m (map exact->inexact port-minimum)
             'maximum_m (map exact->inexact port-maximum)
             'direction (map exact->inexact
                             (point->list (lumped-port-direction port)))
             'priority priority
             'priority_source
             (if (lumped-port-priority port) "explicit" "automatic")))
     ;; Retain the original one-port key for artifact compatibility.
     'port
     (if (= (length ports) 1)
         (first
          (for/list ([port (in-list ports)]
                     [priority (in-list port-priorities)])
            (hash 'name (format "~a" (lumped-port-name port))
                  'impedance_ohms
                  (exact->inexact (lumped-port-impedance port))
                  'gap_m (exact->inexact (lumped-port-gap port))
                  'width_m (exact->inexact (lumped-port-width port))
                  'depth_m (exact->inexact (lumped-port-depth port))
                  'priority priority
                  'priority_source
                  (if (lumped-port-priority port)
                      "explicit" "automatic"))))
         'null)
     'mesh (hash 'policy "fixed-critical-coordinate-poc"
                 'minimum_dielectric_cells_per_extent
                 minimum-dielectric-cells
                 'minimum_pec_solid_cells_per_extent minimum-pec-solid-cells
                 'minimum_trace_cells_across minimum-trace-cells
                 'metal_edge_resolution_m metal-edge-resolution
                 'critical_x (map exact->inexact critical-x)
                 'critical_y (map exact->inexact critical-y)
                 'critical_z (map exact->inexact critical-z)
                 'maximum_resolution_m max-resolution
                 'shortest_material_wavelength_m material-wavelength-min
                 'maximum_refractive_index maximum-index
                 'cells_per_wavelength (exact->inexact cells-per-wavelength)
                 'requested_padding_wavelengths
                 (exact->inexact padding-wavelengths)
                 'effective_padding_m padding
                 'grading (exact->inexact mesh-grading)
                 'boundary_conditions (make-list 6 "PML_8"))
     'nf2ff
     (if record-radiation?
         (hash 'enabled #t
               'recording "time-domain"
               'name "nf2ff"
               'box_policy "inner-PML-boundary"
               'optimum_resolution_m (/ wavelength-min 15)
               'postprocess_default_frequency_mhz
               (exact->inexact (model-frequency)))
         (hash 'enabled #f 'recording "disabled"))
     'field_capture
     (if capture
         (hash
          'enabled #t
          'frequency_mhz (exact->inexact (field-capture-frequency capture))
         'excitation_index capture-excitation
          'excitation_kind (if (pair? user-sources) "impressed-source" "port")
          'excitation_port
          (format "~a"
                  (if (pair? user-sources)
                      (impressed-source-name
                       (list-ref user-sources (sub1 capture-excitation)))
                      (lumped-port-name
                       (list-ref user-ports (sub1 capture-excitation)))))
          'phasor_convention "instantaneous = real(phasor * exp(+j*phase))"
          'normalization
          (if (pair? user-sources)
              "raw impressed-source amplitude"
              "one watt incident power at the selected excitation")
          'coordinate_space "solver; use solver_to_user_transform for reports"
          'dumps
          (for/list ([dump (in-list field-dumps)])
            (hash
             'name (exported-field-dump-name dump)
             'quantity (symbol->string (exported-field-dump-quantity dump))
             'units (exported-field-dump-units dump)
             'source (exported-field-dump-source dump)
             'hdf5 (format "~a.h5" (exported-field-dump-name dump))
             'real_f32 (format "~a-real.f32" (exported-field-dump-name dump))
             'imag_f32 (format "~a-imag.f32" (exported-field-dump-name dump))
             'shape (format "~a-shape.csv" (exported-field-dump-name dump))
             'axes
             (for/list ([axis (in-list '(x y z))])
               (format "~a-~a.csv" (exported-field-dump-name dump) axis))
             'array_order "x-fastest, then y, z, component"
             'components '("x" "y" "z")
             'dump_mode (exported-field-dump-dump-mode dump)
             'max_samples (exported-field-dump-max-samples dump)
             'surface_reconstruction
             (if (hash-empty? (exported-field-dump-metadata dump))
                 'null
                 (exported-field-dump-metadata dump)))))
         (hash 'enabled #f))
     'power_accounting
     (hash 'available (null? sources)
           'frequency_mhz (exact->inexact (model-frequency))
           'port_power "port-power.csv"
           'dielectric_power "dielectric-power.csv"
           'lumped_power "lumped-power.csv"
           'conductor_power "conservation remainder"
           'dielectric_method
           (cond
             [dielectric-loss-accounting? "openEMS raw SAR / CalcSAR"]
             [dispersive-dielectric?
              "unavailable for dispersive dielectric; included in remainder"]
             [else "zero"]))
     'solver (hash 'octave_executable (path->string octave)
                   'ssh_destination destination
                   'driver "run-openems.m"
                   'excitation_center_hz 0.0
                   'excitation_bandwidth_hz (* (exact->inexact stop-mhz) 1e6)
                   'max_timesteps maximum-timesteps
                   'end_criteria end-criteria)))
  (write-manifest directory initial-manifest)
  (define progress
    (and progress? (not dry-run?)
         (make-progress-window (model-title) maximum-timesteps end-criteria
                               directory)))
  (define-values (status timed-out? cancelled? elapsed)
    (run-octave-command destination octave '("--quiet" "--no-gui" "run-openems.m")
                        directory stdout-path stderr-path timeout progress))
  (define stdout (file->string stdout-path))
  (define stderr (file->string stderr-path))
  (define source-driven? (pair? sources))
  (define multiport? (> (length ports) 1))
  (define primary-simulation-directory
    (if multiport?
        (build-path simulation-directory (format "excitation-~a" (first excitation-indices)))
        simulation-directory))
  (define mesh-available?
    (and (file-exists? (build-path simulation-directory "mesh-x.csv"))
         (file-exists? (build-path simulation-directory "mesh-y.csv"))
         (file-exists? (build-path simulation-directory "mesh-z.csv"))))
  (define solver-statistics
    (read-openems-statistics
     (build-path primary-simulation-directory "openEMS_stats.txt")
     maximum-timesteps))
  (define excitation-statistics
    (for/list ([name (in-list excitation-names)] [index (in-list excitation-indices)])
      (define excitation-directory
        (if multiport?
            (build-path simulation-directory (format "excitation-~a" index))
            simulation-directory))
      (hash 'index index
            (if source-driven? 'source 'port) (format "~a" name)
            'statistics
            (read-openems-statistics
             (build-path excitation-directory "openEMS_stats.txt")
             maximum-timesteps))))
  (define versions
    (read-version-file (build-path simulation-directory "versions.txt")))
  (define mesh-values
    (and mesh-available?
         (list (read-number-list (build-path simulation-directory "mesh-x.csv"))
               (read-number-list (build-path simulation-directory "mesh-y.csv"))
               (read-number-list (build-path simulation-directory "mesh-z.csv")))))
  (define final-mesh
    (if mesh-values
        (match-let ([(list x y z) mesh-values])
          (define minimum-spacing
            (apply min
                   (append
                    (for/list ([first (in-list x)] [second (in-list (rest x))])
                      (- second first))
                    (for/list ([first (in-list y)] [second (in-list (rest y))])
                      (- second first))
                    (for/list ([first (in-list z)] [second (in-list (rest z))])
                      (- second first)))))
          (hash-set*
           (hash-ref initial-manifest 'mesh)
           'x x 'y y 'z z
           'minimum_cell_spacing_m minimum-spacing
           'cell_count (* (length x) (length y) (length z))))
        (hash-ref initial-manifest 'mesh)))
  (define final-nf2ff
    (if (and record-radiation? mesh-values
             (andmap (lambda (axis) (>= (length axis) 17)) mesh-values))
        (hash-set*
         (hash-ref initial-manifest 'nf2ff)
         'start_m
         (for/list ([axis (in-list mesh-values)]) (list-ref axis 8))
         'stop_m
         (for/list ([axis (in-list mesh-values)])
           (list-ref axis (- (length axis) 9))))
        (hash-ref initial-manifest 'nf2ff)))
  (define final-manifest
    (hash-set*
     initial-manifest
     'status (cond [dry-run? "estimated"]
                   [cancelled? "cancelled"]
                   [timed-out? "timed-out"]
                   [(zero? status) "complete"]
                   [else "failed"])
     'elapsed_ms elapsed
     'exit_code status
     'software_versions versions
     'excitation_count (length excitation-names)
     'solver_statistics solver-statistics
     'excitation_statistics excitation-statistics
     'mesh final-mesh
     'nf2ff final-nf2ff
     'artifacts (artifact-sizes directory)))
  (write-manifest directory final-manifest)
  (define run
    (openems-run-info octave elapsed status stdout stderr artifacts final-manifest))
  (cond
    [dry-run?
     (unless (zero? status)
       (raise
        (exn:fail:openems
         (format
          "OpenEMS mesh dry run exited with status ~a; artifacts retained in ~a"
          status directory)
         (current-continuation-marks)
         run)))
     (unless mesh-values
       (raise
        (exn:fail:openems
         (format
          "OpenEMS mesh dry run did not produce mesh coordinates; artifacts retained in ~a"
          directory)
         (current-continuation-marks)
         run)))
     (define line-counts (map length mesh-values))
     (define cell-count (apply * line-counts))
     (define minimum-spacing
       (hash-ref final-mesh 'minimum_cell_spacing_m))
     ;; A useful preflight range, not a promise: a basic compressed operator
     ;; may fit near the lower bound, while PML, material state, probes, and
     ;; field dumps can push a run above the upper bound.
     (define memory-low (* cell-count 96))
     (define memory-high (* cell-count 256))
     (define wavelength-to-minimum-spacing
       (/ wavelength-min minimum-spacing))
     (define warnings
       (append
        (if (> cell-count 25000000)
            (list "extreme mesh: expect a long solve and substantial memory pressure")
            '())
        (if (and (> cell-count 8000000) (<= cell-count 25000000))
            (list "large mesh: review memory and runtime before starting FDTD")
            '())
        (if (> wavelength-to-minimum-spacing 1500)
            (list
             (format
              (string-append
               "fine spatial timestep: shortest free-space wavelength is "
               "~a minimum cells; low-frequency FDTD may run much longer "
               "than the cell count suggests")
              (exact-round wavelength-to-minimum-spacing)))
            '())
        (if (and minimum-wire-cells (not wire-derivation))
            (list "wire-reference refinement requested, but the model has no derived Turtle wire graph")
            '())))
     (printf
      (string-append
       "OpenEMS dry-run estimate: ~a x ~a x ~a lines; ~a cells; "
       "heuristic solver memory ~a--~a MiB.\n")
      (first line-counts) (second line-counts) (third line-counts)
      cell-count
      (exact-round (/ memory-low (* 1024 1024)))
      (exact-round (/ memory-high (* 1024 1024))))
     (for ([warning (in-list warnings)])
       (printf "OpenEMS dry-run warning: ~a\n" warning))
     (define estimate
       (openems-dry-run
        run line-counts cell-count minimum-spacing
        memory-low memory-high warnings))
     (unless keep? (openems-close! estimate))
     estimate]
    [cancelled?
     (printf "OpenEMS simulation cancelled; ~a: ~a\n"
             (if keep? "artifacts retained" "removing artifacts")
             directory)
     (flush-output)
     (define result
       (cond
         [source-driven?
          (openems-source-result run (impressed-source-name (first sources)))]
         [multiport?
           (openems-multiport-result
            run
            (map (lambda (port)
                   (openems-result-port
                    (lumped-port-name port) (lumped-port-impedance port)))
                 ports)
            '() (hash))]
         [else
          (openems-sweep-result
            run (lumped-port-name (first ports))
            (lumped-port-impedance (first ports)) '())]))
     (unless keep? (openems-close! result))
     result]
    [timed-out?
     (raise
      (exn:fail:openems
       (format "OpenEMS timed out after ~a seconds; artifacts retained in ~a"
               timeout directory)
       (current-continuation-marks)
       run))]
    [(not (zero? status))
     (raise
      (exn:fail:openems
       (format "OpenEMS/Octave exited with status ~a; artifacts retained in ~a"
               status directory)
       (current-continuation-marks)
       run))]
    [else
     (if source-driven?
         (let ([result
                (openems-source-result
                 run (impressed-source-name (first sources)))])
           (unless keep? (openems-close! result))
           result)
         (let ()
           (define s-parameter-path
             (build-path simulation-directory "s-parameters.csv"))
           (define input-result-paths
             (for/list ([index (in-list driven-port-indices)])
               (build-path
                (if multiport?
                    (build-path simulation-directory
                                (format "excitation-~a" index))
                    simulation-directory)
                "port-results.csv")))
           (unless (and (file-exists? s-parameter-path)
                        (andmap file-exists? input-result-paths))
             (raise
              (exn:fail:openems
               (format
                "OpenEMS did not create network results; artifacts retained in ~a"
                directory)
               (current-continuation-marks)
               run)))
           (define result
             (if multiport?
                 (let ([names (map lumped-port-name ports)])
                   (openems-multiport-result
                    run
                    (map (lambda (port)
                           (openems-result-port
                            (lumped-port-name port)
                            (lumped-port-impedance port)))
                         ports)
                    (parse-openems-s-parameter-results s-parameter-path names)
                    (for/hash ([name (in-list excitation-names)]
                               [path (in-list input-result-paths)])
                      (values name (parse-openems-port-results path)))))
                 (openems-sweep-result
                  run (lumped-port-name (first ports))
                  (lumped-port-impedance (first ports))
                  (parse-openems-port-results (first input-result-paths)))))
           (unless keep? (openems-close! result))
           result))]))

(define (openems-close! value)
  (define artifacts
    (cond
      [(openems-sweep-result? value)
       (openems-run-info-artifacts (openems-sweep-result-run value))]
      [(openems-multiport-result? value)
       (openems-run-info-artifacts (openems-multiport-result-run value))]
      [(openems-source-result? value)
       (openems-run-info-artifacts (openems-source-result-run value))]
      [(openems-dry-run? value)
       (openems-run-info-artifacts (openems-dry-run-run value))]
      [(openems-run-info? value) (openems-run-info-artifacts value)]
      [(openems-artifacts? value) value]
      [else
       (raise-argument-error
        'openems-close!
        (string-append
         "(or/c openems-sweep-result? openems-multiport-result? openems-source-result? "
         "openems-dry-run? openems-run-info? openems-artifacts?)")
        value)]))
  (when (openems-artifacts-available? artifacts)
    (define directory (openems-artifacts-directory artifacts))
    (when (and (openems-artifacts-temporary? artifacts)
               (directory-exists? directory))
      (delete-directory/files directory))
    (set-openems-artifacts-available?! artifacts #f))
  (void))
