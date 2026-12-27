#lang racket

(require rackunit
         racket/file
         (prefix-in m: manifold)
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/network.rkt"
         "../antenna-turtle/private/nec2c-view.rkt")

(test-case "OpenEMS port CSV parsing retains complex network values"
  (define path (make-temporary-file "antenna-turtle-openems-results~a.csv"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file path
        #:exists 'truncate/replace
        (lambda (out)
          (displayln "900000000,0.1,-0.2,45.0,3.5,-13.0102999566398" out)
          (displayln "910000000,0.05,0,50.0,0,-26.0205999132796" out))))
    (lambda ()
      (define samples (parse-openems-port-results path))
      (check-equal? (length samples) 2)
      (define first-sample (first samples))
      (check-= (openems-port-sample-frequency-mhz first-sample) 900 1e-12)
      (check-equal? (openems-port-sample-reflection-coefficient first-sample)
                    0.1-0.2i)
      (check-equal? (openems-port-sample-impedance first-sample) 45.0+3.5i)
      (check-equal? (openems-port-sample-s11-db first-sample)
                    -13.0102999566398))
    (lambda () (when (file-exists? path) (delete-file path)))))

(test-case "OpenEMS parses and plots a complete two-port S matrix"
  (define path (make-temporary-file "antenna-turtle-openems-sparams~a.csv"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file path
        #:exists 'truncate/replace
        (lambda (out)
          (displayln "900000000,1,1,0.1,0,-20" out)
          (displayln "900000000,2,1,0.8,-0.1,-1.8708664336" out)
          (displayln "900000000,1,2,0.79,-0.09,-2.006" out)
          (displayln "900000000,2,2,0.12,0.01,-18.387" out))))
    (lambda ()
      (define samples
        (parse-openems-s-parameter-results path '(input output)))
      (check-equal? (length samples) 4)
      (check-equal? (openems-s-parameter-sample-output-port (second samples))
                    'output)
      (check-equal? (openems-s-parameter-sample-input-port (second samples))
                    'input)
      (define run (openems-run-info #f 0 0 "" "" #f (hash)))
      (define result
        (openems-multiport-result
         run
         (list (openems-result-port 'input 50)
               (openems-result-port 'output 50))
         samples
         (hash
          'input (list (openems-port-sample 900 0.1 61.111  -20))
          'output (list (openems-port-sample 900 0.12+0.01i 63.5 -18.387)))))
      (check-equal? (length (s-parameter-magnitude-renderers result)) 4)
      (check-equal? (length (s-parameter-phase-renderers result)) 4)
      (check-equal?
       (length (network-sweep-samples (openems-sweep->network-sweep result)))
       2)
      (define exported (make-temporary-file "antenna-turtle-openems~a.s2p"))
      (dynamic-wind
        void
        (lambda ()
          (write-s2p exported result)
          (define imported (first (s2p-sweep-samples (import-s2p exported))))
          (check-= (s2p-sample-frequency-mhz imported) 900 1e-12)
          (check-equal? (s2p-sample-s21 imported) 0.8-0.1i)
          (check-equal? (s2p-sample-s12 imported) 0.79-0.09i))
        (lambda () (delete-file exported)))
      (define mixed-reference-result
        (struct-copy openems-multiport-result result
          [ports (list (openems-result-port 'input 50)
                       (openems-result-port 'output 75))]))
      (check-exn #rx"require every port to use the same reference impedance"
                 (lambda ()
                   (openems-sweep->network-sweep mixed-reference-result))))
    (lambda () (when (file-exists? path) (delete-file path)))))

(test-case "OpenEMS NF2FF parsing restores user coordinates and field gain"
  (define path (make-temporary-file "antenna-turtle-openems-nf2ff~a.csv"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file path
        #:exists 'truncate/replace
        (lambda (out)
          ;; A solver +Z sample with a unit theta-polarized field.
          (displayln "0,0,1,0,0,0" out))))
    (lambda ()
      ;; Rotate solver +Z onto user +X.
      (define transform
        '((0 0 1 0)
          (0 1 0 0)
          (-1 0 0 0)))
      (define grid
        (parse-openems-nf2ff-results path 915 2.0 0.5 transform #f))
      (define sample (first (nec2c-pattern-grid-samples grid)))
      (check-= (nec2c-pattern-sample-total-gain-db sample)
               (* 10 (/ (log 2) (log 10)))
               1e-10)
      (define direction (nec2c-pattern-sample-direction sample))
      (check-= (vector-ref direction 0) 1.0 1e-12)
      (check-= (vector-ref direction 1) 0.0 1e-12)
      (check-= (vector-ref direction 2) 0.0 1e-12)
      (check-= (nec2c-pattern-sample-elevation-deg sample) 0.0 1e-12)
      (check-= (nec2c-pattern-sample-azimuth-deg sample) 0.0 1e-12)
      (check-true
       (infinite? (nec2c-pattern-sample-axial-ratio sample)))
      (check-= (nec2c-pattern-sample-tilt-deg sample) 0.0 1e-12)
      (check-false (nec2c-pattern-sample-polarization-sense sample))
      (check-not-false (pair? (radiation-grid-renderers grid #:mesh-step 30))))
    (lambda () (when (file-exists? path) (delete-file path)))))

(test-case "OpenEMS NF2FF postprocessing accepts the command runner result"
  ;; This exercises the subprocess boundary without launching OpenEMS.  It
  ;; guards the four-value run-command protocol used by cancellation support.
  (define directory
    (make-temporary-file "antenna-turtle-openems-nf2ff-run~a" 'directory))
  (define simulation-directory (build-path directory "simulation"))
  (make-directory simulation-directory)
  (define mock-octave (build-path directory "mock-octave"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out)
      (displayln "#!/bin/sh" out)
      (displayln "printf '0,0,1,0,0,0\\n180,0,1,0,0,0\\n' > simulation/nf2ff-900MHz.csv" out)
      (displayln "printf '900000000,2,0.5\\n' > simulation/nf2ff-900MHz-metadata.csv" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define artifacts
    (openems-artifacts
     directory
     (build-path directory "run-openems.m")
     simulation-directory
     (build-path directory "simulation-manifest.rktd")
     #t #t))
  (define manifest
    (hash 'format_version 1
          'status "complete"
          'elapsed_ms 1234
          'exit_code 0
          'sweep (hash 'start_mhz 800 'stop_mhz 1000)
          'model_frequency_mhz 900
          'port (hash 'name "feed" 'impedance_ohms 50)
          'solver (hash 'octave_executable "/missing/saved/octave")
          'solver_to_user_transform
          '((0 0 1 0) (0 1 0 0) (-1 0 0 0))))
  (call-with-output-file (openems-artifacts-manifest-path artifacts)
    #:exists 'truncate/replace
    (lambda (out) (write manifest out) (newline out)))
  (call-with-output-file (build-path simulation-directory "port-results.csv")
    #:exists 'truncate/replace
    (lambda (out) (displayln "900000000,0,0,50,0,-inf.0" out)))
  (call-with-output-file (build-path simulation-directory "port-power.csv")
    #:exists 'truncate/replace
    (lambda (out) (displayln "900000000,1,1,1,0.1,0.9" out)))
  (call-with-output-file (build-path simulation-directory "dielectric-power.csv")
    #:exists 'truncate/replace
    (lambda (out) (displayln "900000000,1,0.1" out)))
  (call-with-output-file (build-path simulation-directory "lumped-power.csv")
    #:exists 'truncate/replace
    (lambda (out) (displayln "900000000,1,1,0.05" out)))
  (define run
    (openems-run-info mock-octave 0 0 "" "" artifacts manifest))
  (define result
    (openems-sweep-result
     run "feed" 50
     (list (openems-port-sample 900 0 50 -inf.0))))
  (dynamic-wind
    void
    (lambda ()
      (define grid
        (openems-radiation-grid result
                                #:frequency 900
                                #:theta-step 180
                                #:phi-step 360
                                #:octave mock-octave))
      (check-equal? (length (nec2c-pattern-grid-samples grid)) 2)
      (check-= (nec2c-pattern-sample-total-gain-db
                (first (nec2c-pattern-grid-samples grid)))
               (* 10 (/ (log 2) (log 10)))
               1e-10)
      (define loaded (openems-load-artifacts directory))
      (check-equal? (length (openems-sweep-result-samples loaded)) 1)
      ;; A matching saved NF2FF grid is reused without resolving or launching
      ;; the deliberately nonexistent saved Octave executable.
      (define loaded-grid
        (openems-radiation-grid loaded
                                #:frequency 900
                                #:theta-step 180
                                #:phi-step 360))
      (check-equal? (length (nec2c-pattern-grid-samples loaded-grid)) 2)
      (define budget
        (power-budget result
                      #:frequency 900
                      #:theta-step 180
                      #:phi-step 360
                      #:octave mock-octave))
      (check-= (openems-power-budget-incident-power-w budget) 1 1e-12)
      (check-= (openems-power-budget-radiated-power-w budget) 0.5 1e-12)
      (check-= (openems-power-budget-dielectric-power-w budget) 0.1 1e-12)
      (check-= (openems-power-budget-lumped-power-w budget) 0.05 1e-12)
      (check-=
       (openems-power-budget-conductor-and-unaccounted-power-w budget)
       0.25 1e-12)
      (check-regexp-match #rx"Conductors / numerical remainder"
                          (format-power-budget budget))
      (openems-close! loaded)
      (check-true (directory-exists? directory)))
    (lambda () (openems-close! artifacts))))

(test-case "OpenEMS rejects incomplete proof-of-concept scenes before launch"
  (reset-model!)
  (check-exn exn:fail:contract?
             (lambda ()
               (openems-sweep 800 1000 #:cells-per-wavelength 0)))
  (check-exn exn:fail:contract?
             (lambda ()
               (openems-sweep 800 1000 #:minimum-dielectric-cells 0)))
  (check-exn exn:fail:contract?
             (lambda ()
               (openems-sweep 800 1000 #:mesh-grading 1)))
  (check-exn exn:fail:contract?
             (lambda ()
               (openems-sweep 800 1000 #:end-criteria 1)))
  (check-exn exn:fail:contract?
             (lambda ()
               (openems-sweep 800 1000 #:progress? 'sometimes)))
  (check-exn #rx"no volume bodies"
             (lambda () (openems-sweep 800 1000)))
  (reset-model!)
  (port up)
  (check-exn #rx"no volume bodies"
             (lambda () (openems-sweep 800 1000))))

(test-case "OpenEMS exports a source-only electric dipole without network data"
  (define directory
    (make-temporary-file "antenna-turtle-openems-source~a" 'directory))
  (define mock-octave (build-path directory "mock-octave"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out)
      (displayln "#!/bin/sh" out)
      (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (dynamic-wind
    void
    (lambda ()
      (reset-model!)
      (model title "Ideal source" frequency 900)
      (electric-dipole-source up
        name ideal-dipole length (/ wavelength 100) amplitude 2)
      (define sweep-output (open-output-string))
      (define sweep-errors (open-output-string))
      (define result
        (parameterize ([current-output-port sweep-output]
                       [current-error-port sweep-errors])
          (begin0
            (openems-sweep 850 950
                           #:octave mock-octave
                           #:progress? #f
                           #:quiet? #t
                           #:keep-artifacts? #t)
            (displayln "caller output"))))
      (check-equal? (get-output-string sweep-output) "caller output\n")
      (check-equal? (get-output-string sweep-errors) "")
      (check-true (openems-source-result? result))
      (check-equal? (openems-source-result-source-name result) 'ideal-dipole)
      (define run (openems-source-result-run result))
      (define artifacts (openems-run-info-artifacts run))
      (define driver (file->string (openems-artifacts-driver-path artifacts)))
      (check-regexp-match #rx"AddExcitation\\(CSX, 'source_1', 1" driver)
      (check-regexp-match #rx"AddBox\\(CSX, 'source_1', 1" driver)
      (check-false (regexp-match? #rx"AddLumpedPort" driver))
      (define manifest (openems-run-info-manifest run))
      (check-equal? (hash-ref manifest 'port_count) 0)
      (check-equal? (hash-ref manifest 'source_count) 1)
      (check-equal? (hash-ref manifest 'excitation_count) 1)
      (define source-record (first (hash-ref manifest 'sources)))
      (check-equal? (hash-ref source-record 'excitation_type) 1)
      (check-true (hash-ref source-record 'hard))
      (define simulation-directory
        (openems-artifacts-simulation-directory artifacts))
      (make-directory* simulation-directory)
      (call-with-output-file
          (build-path simulation-directory
                      "nf2ff-ideal_dipole_900MHz.csv")
        #:exists 'truncate/replace
        (lambda (out)
          (displayln "0,0,1,0,0,0" out)
          (displayln "180,0,1,0,0,0" out)))
      (call-with-output-file
          (build-path simulation-directory
                      "nf2ff-ideal_dipole_900MHz-metadata.csv")
        #:exists 'truncate/replace
        (lambda (out) (displayln "900000000,1.5,0.25" out)))
      (define pattern
        (openems-radiation-grid result
                                #:frequency 900
                                #:theta-step 180
                                #:phi-step 360))
      (check-equal? (length (nec2c-pattern-grid-samples pattern)) 2)
      (check-exn #rx"best-match frequency is undefined"
                 (lambda ()
                   (openems-radiation-grid result #:frequency 'best-match)))
      (define loaded
        (openems-load-artifacts (openems-artifacts-directory artifacts)))
      (check-true (openems-source-result? loaded))
      (check-equal? (openems-source-result-source-name loaded) "ideal-dipole")
      (openems-close! loaded)
      (openems-close! result))
    (lambda ()
      (reset-model!)
      (when (directory-exists? directory)
        (delete-directory/files directory)))))

(test-case "OpenEMS network-only runs omit NF2FF recording"
  (reset-model!)
  (model frequency 900)
  (sheet name ground
    points '((-0.01 -0.01) (0.01 -0.01) (0.01 0.01) (-0.01 0.01))
    material pec)
  (port up name feed gap 0.001 width 0.001 depth 0.001)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define routine-output (open-output-string))
  (define routine-errors (open-output-string))
  (define failure
    (parameterize ([current-output-port routine-output]
                   [current-error-port routine-errors])
      (with-handlers ([exn:fail:openems? values])
        (simulate engine openems
                  sweep '(850 950)
                  profile draft
                  octave mock-octave
                  progress #f
                  quiet #t
                  record-radiation #f)
        #f)))
  (check-equal? (get-output-string routine-output) "")
  (check-equal? (get-output-string routine-errors) "")
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-false (regexp-match? #rx"CreateNF2FFBox" driver))
  (check-false (regexp-match? #rx"nf2ff-box[.]mat" driver))
  (define nf2ff (hash-ref (openems-run-info-manifest run) 'nf2ff))
  (check-false (hash-ref nf2ff 'enabled))
  (check-equal? (hash-ref nf2ff 'recording) "disabled")
  (define result (openems-sweep-result run 'feed 50 '()))
  (check-exn #rx"radiation fields were not recorded"
             (lambda () (radiation-pattern result)))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (reset-model!))

(test-case "OpenEMS prepares dielectric bodies and transformed conducting sheets"
  (reset-model!)
  (model frequency 915)
  (define substrate-material
    (dielectric #:name 'substrate #:relative-permittivity 4.4
                #:loss-tangent 0.02 #:loss-frequency 'model))
  (define copper
    (conducting-sheet-material #:name 'copper
                               #:conductivity 5.8e7
                               #:thickness 35e-6))
  (define substrate (m:cube 0.1 0.1 0.002))
  (body name substrate geometry substrate material substrate-material priority 10)
  (turn left 30)
  (sheet name ground
    points '((0 0) (0.1 0) (0.1 0.1) (0 0.1))
    material copper
    priority 20)
  (turn right 30)
  (move up 0.001)
  (port up gap 0.002 width 0.001 depth 0.001)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 850 950
                     #:octave mock-octave
                     #:minimum-dielectric-cells 8
                     #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-regexp-match #rx"AddMaterial" driver)
  (check-regexp-match #rx"SetMaterialProperty" driver)
  (check-regexp-match #rx"'Density', 1" driver)
  (check-regexp-match #rx"'Kappa', 0\\.00[1-9]" driver)
  (check-regexp-match #rx"AddDump\\(CSX, 'dielectric_loss'.*'DumpType', 29"
                      driver)
  (check-regexp-match #rx"CalcSAR" driver)
  (check-regexp-match #rx"port-power[.]csv" driver)
  (check-regexp-match #rx"AddConductingSheet" driver)
  (check-regexp-match #rx"AddPolygon" driver)
  (check-regexp-match #rx"'Matrix'" driver)
  (check-regexp-match #rx"AddLumpedPort\\(CSX, 15, 1," driver)
  (define manifest (openems-run-info-manifest run))
  (check-equal? (length (hash-ref manifest 'geometry)) 2)
  (define dielectric-manifest
    (hash-ref (first (hash-ref manifest 'geometry)) 'material))
  (check-equal? (hash-ref dielectric-manifest 'loss_tangent) 0.02)
  (check-equal? (hash-ref dielectric-manifest 'loss_reference_frequency_mhz) 915)
  (check-true
   (> (hash-ref dielectric-manifest 'electric_conductivity_s_per_m) 0))
  (check-= (hash-ref dielectric-manifest 'electric_conductivity_s_per_m)
           (* 2 pi 915e6 8.8541878128e-12 4.4 0.02)
           1e-14)
  (check-= (hash-ref dielectric-manifest
                     'effective_loss_tangent_at_sweep_start)
           (* 0.02 (/ 915 850))
           1e-12)
  (check-= (hash-ref dielectric-manifest
                     'effective_loss_tangent_at_sweep_stop)
           (* 0.02 (/ 915 950))
           1e-12)
  (check-equal? (hash-ref (hash-ref manifest 'port) 'priority) 15)
  (check-equal? (hash-ref (hash-ref manifest 'port) 'priority_source)
                "automatic")
  (define mesh (hash-ref manifest 'mesh))
  (check-= (hash-ref mesh 'maximum_refractive_index)
           (sqrt 4.4) 1e-12)
  (check-equal? (hash-ref mesh 'minimum_dielectric_cells_per_extent) 8)
  ;; The port transform centers the 2 mm substrate on solver Z. Its two
  ;; interfaces plus seven derived interior coordinates make eight cells
  ;; through the dielectric without changing global cells-per-wavelength.
  (define substrate-z-lines
    (filter (lambda (value) (<= -0.0010000001 value 0.0010000001))
            (hash-ref mesh 'critical_z)))
  (check-equal? (length substrate-z-lines) 9)
  (for ([actual (in-list substrate-z-lines)]
        [expected (in-list '(-0.001 -0.00075 -0.0005 -0.00025 0
                            0.00025 0.0005 0.00075 0.001))])
    (check-= actual expected 1e-12))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (m:solid-close! substrate)
  (clear-bodies))

(test-case "OpenEMS exports broadband and explicit relaxation dielectrics"
  (reset-model!)
  (model frequency 1000)
  (define broad-source (m:cube 0.01 0.01 0.001))
  (define relax-source (m:cube 0.005 0.005 0.001))
  (body name broad-substrate geometry broad-source
        material (model-dielectric fr4) priority 10)
  (move right 0.02)
  (body name measured-block geometry relax-source
        material (dielectric name measured er 3.7
                             loss (relax (0.42 8e-11) (0.18 1.7e-10)))
        priority 10)
  (move left 0.02)
  (sheet name ground points '((0 0) (0.01 0) (0.01 0.01) (0 0.01))
         material pec priority 20)
  (port up gap 0.001 width 0.001 depth 0.001)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 600 1400 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-regexp-match #rx"AddDjordjevicSarkarMaterial" driver)
  (check-regexp-match #rx"'fMeas', 1000000000" driver)
  (check-regexp-match #rx"'f1', 500000000" driver)
  (check-regexp-match #rx"'f2', 2000000000" driver)
  (check-regexp-match #rx"AddDebyeMaterial" driver)
  (check-regexp-match #rx"'EpsilonDelta_1', 0[.]42" driver)
  (check-regexp-match #rx"'EpsilonRelaxTime_2', 0[.]000000000170" driver)
  (check-false (regexp-match? #rx"CalcSAR" driver))
  (define materials
    (map (lambda (geometry) (hash-ref geometry 'material))
         (hash-ref (openems-run-info-manifest run) 'geometry)))
  (check-equal? (hash-ref (first materials) 'loss_model) "broad")
  (check-equal? (hash-ref (first materials) 'loss_range_mhz) '(500 2000))
  (check-equal? (hash-ref (first materials) 'loss_model_factor) 2)
  (check-equal? (hash-ref (second materials) 'loss_model) "relax")
  (check-equal? (length (hash-ref (second materials) 'relaxation_poles)) 2)
  (check-equal?
   (hash-ref (hash-ref (openems-run-info-manifest run) 'power_accounting)
             'dielectric_method)
   "unavailable for dispersive dielectric; included in remainder")
  (openems-close! artifacts)
  (delete-file mock-octave)
  (m:solid-close! broad-source)
  (m:solid-close! relax-source)
  (clear-bodies))

(test-case "OpenEMS exports rectilinear conductor bodies as aligned boundary sheets"
  (reset-model!)
  (model frequency 435)
  (define block (m:cube 0.04 0.03 0.01 #:center? #t))
  (body name shield geometry block material aluminum
        metal-thickness 0.001 precedence 20 coordinates world)
  (port up name feed gap 0.002 width 0.002 depth 0.002)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 400 470 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define artifacts
    (openems-run-info-artifacts (exn:fail:openems-run-info failure)))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-regexp-match #rx"AddConductingSheet\\(CSX, 'body_1', 35000000" driver)
  (check-equal? (length (regexp-match* #rx"body_1_facet_[0-9]+ =" driver)) 12)
  (check-false (regexp-match? #rx"ImportSTL\\(CSX, 'body_1'" driver))
  (define body-description
    (first (hash-ref (openems-run-info-manifest
                      (exn:fail:openems-run-info failure))
                     'geometry)))
  (check-equal? (hash-ref body-description 'representation)
                "rectilinear-conducting-boundary")
  (check-equal? (hash-ref body-description 'surface_facet_count) 12)
  (check-equal? (hash-ref body-description 'metal_thickness_m) 0.001)
  (check-true (< (hash-ref body-description 'effective_metal_thickness_m)
                 0.001))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS exports surface-form PEC CSG as native boundary polygons"
  (reset-model!)
  (model frequency 1000)
  (with-scale millimeters
    (with-body name cavity form surface
      (difference
        (mark-surface exterior
          (cuboid size '(40 30 20)))
        (cuboid size '(36 26 16))))
    ;; Cross one wall so ordinary port validation sees conductive geometry.
    (move forward 19)
    (port up name feed gap 4 size '(2 2)))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep
       900 1100 #:octave mock-octave #:progress? #f
       #:field-capture
       (field-capture #:frequency 1000 #:current 'conductors))
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-regexp-match #rx"CSX = AddMetal\\(CSX, 'body_1'\\)" driver)
  (check-true (positive? (length (regexp-match* #rx"body_1_facet_[0-9]+ =" driver))))
  (check-false (regexp-match? #rx"ImportSTL\\(CSX, 'body_1'" driver))
  (check-false (regexp-match? #rx"copyfile\\('body-1.stl'" driver))
  (check-regexp-match #rx"AddDump\\(CSX, 'at_surface_h_conductor_1'.*'DumpType', 11"
                      driver)
  (check-regexp-match #rx"AddDump\\(CSX, 'at_surface_d_conductor_1'.*'DumpType', 14"
                      driver)
  (define manifest (openems-run-info-manifest run))
  (define body-description (first (hash-ref manifest 'geometry)))
  (check-equal? (hash-ref body-description 'representation)
                "pec-boundary-surfaces")
  (check-equal? (hash-ref body-description 'form) "surface")
  (check-equal? (hash-ref body-description 'material_source)
                "forced-by-surface-form")
  (check-equal? (hash-ref body-description 'file) "body-1.stl")
  (check-true
   (file-exists?
    (build-path (openems-artifacts-directory artifacts) "body-1.stl")))
  (check-true (positive? (hash-ref body-description 'surface_facet_count)))
  (define surface-marks (hash-ref body-description 'surface_marks))
  (check-equal? (length surface-marks) 1)
  (check-equal? (hash-ref (first surface-marks) 'name) "exterior")
  ;; A cuboid's marked outer boundary is six rectangles / twelve triangles;
  ;; the cavity's unmarked inner boundary is excluded.
  (check-equal? (length (hash-ref (first surface-marks) 'facets)) 12)
  (define capture-description (hash-ref manifest 'field_capture))
  (define surface-dumps (hash-ref capture-description 'dumps))
  (check-equal? (length surface-dumps) 2)
  (for ([dump (in-list surface-dumps)])
    (define reconstruction (hash-ref dump 'surface_reconstruction))
    (check-equal? (hash-ref reconstruction 'method) "yee-shell")
    (check-equal? (hash-ref reconstruction 'geometry_index) 1)
    (check-true (hash-ref reconstruction 'two_sided))
    (check-equal? (hash-ref reconstruction 'sampling) "adjacent-yee-interval")
    (define offset (hash-ref reconstruction 'sample_offset_m))
    (check-true (positive? offset))
    ;; The hollow cuboid has 2 mm walls.  The fallback must be constrained by
    ;; that local parallel-face separation, not by its 20 mm smallest extent.
    (check-true (<= offset (/ 0.002 3))))
  ;; Both outer and subtracted inner boundaries contribute required mesh
  ;; planes, even though the latter no longer exists as a source primitive.
  (define all-critical
    (append (hash-ref (hash-ref manifest 'mesh) 'critical_x)
            (hash-ref (hash-ref manifest 'mesh) 'critical_y)
            (hash-ref (hash-ref manifest 'mesh) 'critical_z)))
  ;; The one-port solver transform translates the feed center to zero, so the
  ;; user's +18 mm inner face appears at -1 mm in solver coordinates.
  (check-not-false (member -0.001 all-critical))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS field capture balances volume dimensions and retains both sides of sheets"
  (reset-model!)
  (model frequency 900)
  (sheet name ground
    points '((-0.01 -0.01) (0.01 -0.01) (0.01 0.01) (-0.01 0.01))
    material pec)
  (port up name feed gap 0.001 width 0.001 depth 0.001)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep
       850 950 #:octave mock-octave #:progress? #f #:record-radiation? #f
       #:field-capture
       (field-capture #:frequency 900 #:volume '(electric) #:current 'conductors
                      #:max-samples 250000))
      #f))
  (check-true (exn:fail:openems? failure))
  (define artifacts
    (openems-run-info-artifacts (exn:fail:openems-run-info failure)))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (define manifest (openems-run-info-manifest (exn:fail:openems-run-info failure)))
  (define charge-dump
    (findf (lambda (dump) (equal? (hash-ref dump 'quantity) "charge-flux"))
           (hash-ref (hash-ref manifest 'field_capture) 'dumps)))
  (define reconstruction (hash-ref charge-dump 'surface_reconstruction))
  (check-equal? (hash-ref reconstruction 'method) "planar-d-jump")
  (check-equal? (hash-ref reconstruction 'normal_axis) 2)
  (check-true (string-contains? driver "capture_min(3) = mesh.z(capture_plane_index - 1);"))
  (check-true (string-contains? driver "capture_max(3) = mesh.z(capture_plane_index + 1);"))
  (check-true (string-contains? driver "capture_candidates(3) = 0;"))
  (check-true (string-contains? driver
    "capture_values(:,:,capture_plus,:) - capture_values(:,:,capture_minus,:);"))
  (check-regexp-match
   #rx"capture_stride\\(capture_axis\\) = min\\(capture_counts\\(capture_axis\\)-1, capture_stride\\(capture_axis\\)\\+1\\)"
   driver)
  (check-false (regexp-match? #rx"capture_ratio" driver))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS gives thin solid PEC bodies an interior mesh coordinate"
  (reset-model!)
  (model frequency 1000)
  (define block (m:cube 0.04 0.03 0.002 #:center? #t))
  (move up 0.01)
  (body name wall geometry block material pec)
  (move down 0.01)
  (port up name feed gap 0.022 width 0.002 depth 0.002)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 900 1100 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define mesh (hash-ref (openems-run-info-manifest run) 'mesh))
  (check-equal? (hash-ref mesh 'minimum_pec_solid_cells_per_extent) 2)
  ;; The 2 mm wall is bounded at 9 and 11 mm and must receive a plane at its
  ;; 10 mm midpoint so that the PEC occupies two Yee cells rather than one.
  ;; Unlike zero, this midpoint is not an unconditional domain coordinate.
  (for ([expected (in-list '(0.009 0.01 0.011))])
    (check-true
     (for/or ([actual (in-list (hash-ref mesh 'critical_z))])
       (< (abs (- actual expected)) 1e-12))))
  (openems-close! artifacts)
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS rejects oblique finite-conductivity body facets"
  (reset-model!)
  (model frequency 435)
  (define block (m:cube 0.04 0.03 0.01 #:center? #t))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  ;; Rotate the geometry itself to produce a genuinely oblique boundary.
  (define rotated (m:rotate block 0 0 30))
  (body name shield geometry rotated material steel
        metal-thickness 0.001 precedence 20 coordinates world)
  (port up name feed gap 0.002 width 0.002 depth 0.002)
  (check-exn
   #rx"boundary facet to align with the Yee grid"
   (lambda ()
     (openems-sweep 400 470 #:octave mock-octave #:progress? #f)))
  (delete-file mock-octave)
  (m:solid-close! rotated)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS exports an axis-aligned lumped RLC element"
  (reset-model!)
  (model frequency 435 impedance 50)
  ;; Two conductor sheets meet the component's opposite Z terminal faces.
  (sheet name lower
    points '((-0.01 -0.01) (0.01 -0.01) (0.01 0.01) (-0.01 0.01))
    material pec priority 20)
  (move up 0.002)
  (sheet name upper
    points '((-0.01 -0.01) (0.01 -0.01) (0.01 0.01) (-0.01 0.01))
    material pec priority 20)
  (move down 0.001)
  (lumped-element up
    name matching-part
    resistance (* 2 ohms)
    inductance (* 4.7 nanohenries)
    capacitance (* 8.2 picofarads)
    topology series
    caps #f
    gap 0.002
    size '(0.001 0.001))
  (port up name feed gap 0.002 size '(0.0005 0.0005) priority 15)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 400 470 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define driver
    (file->string
     (openems-artifacts-driver-path (openems-run-info-artifacts run))))
  (check-regexp-match #rx"AddLumpedElement" driver)
  (check-regexp-match #rx"'Caps', 0" driver)
  (check-regexp-match #rx"'R', 2" driver)
  (check-regexp-match #rx"'L', 0[.]0000000047" driver)
  (check-regexp-match #rx"'C', 0[.]0000000000082" driver)
  (check-regexp-match #rx"'LEtype', 1" driver)
  (check-regexp-match #rx"AddBox" driver)
  (check-regexp-match #rx"AddProbe\\(CSX, 'lumped_ut1'" driver)
  (check-regexp-match #rx"AddProbe\\(CSX, 'lumped_it1'" driver)
  (check-regexp-match #rx"lumped-power[.]csv" driver)
  (define manifest (openems-run-info-manifest run))
  (check-equal? (length (hash-ref manifest 'lumped_elements)) 1)
  (check-equal? (hash-ref (first (hash-ref manifest 'lumped_elements))
                          'topology)
                "series")
  (define element-manifest (first (hash-ref manifest 'lumped_elements)))
  (check-false (hash-ref element-manifest 'caps))
  (define mesh (hash-ref manifest 'mesh))
  (for ([boundary (in-list (append (hash-ref element-manifest 'minimum_m)
                                   (hash-ref element-manifest 'maximum_m)))]
        [axis (in-list '(x y z x y z))])
    (check-not-false
     (member boundary (hash-ref mesh (string->symbol (format "critical_~a" axis))))))
  (openems-close! (openems-run-info-artifacts run))
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS accepts a lumped element flush with conductor sheets"
  (reset-model!)
  (model frequency 435 impedance 50)
  (with-scale millimeters
    (move up 1.6)
    (sheet name left-terminal
      points '((-10 -5) (-0.5 -5) (-0.5 5) (-10 5))
      material pec priority 20)
    (sheet name right-terminal
      points '((0.5 -5) (10 -5) (10 5) (0.5 5))
      material pec priority 20)
    ;; The one-millimeter-high component has its bottom face exactly on the
    ;; z=1.6 mm sheets. Inexact scaling must not require artificial overlap.
    (move up 0.5)
    (lumped-element forward
      name flush-capacitor
      capacitance (* 2.2 picofarads)
      gap 1
      size '(3 1))
    (port up name feed gap 1 size '(1 1) priority 15))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 350 520 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (openems-close!
   (openems-run-info-artifacts (exn:fail:openems-run-info failure)))
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS multiport export preserves coordinates and excites each port"
  (reset-model!)
  (model frequency 915 impedance 50)
  (define block (m:cube 0.1 0.02 0.002 #:center? #t))
  (body name substrate geometry block
        material (dielectric #:relative-permittivity 2.2)
        priority 10)
  (port up name 'input gap 0.002 width 0.002 depth 0.002 priority 15)
  (move forward 0.04)
  (port up name 'output gap 0.002 width 0.002 depth 0.002 priority 15)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out)
      (displayln "#!/bin/sh" out)
      (displayln "mkdir -p simulation/excitation-1 simulation/excitation-2" out)
      (displayln "printf '900000000,0.1,0,55,0,-20\\n' > simulation/excitation-1/port-results.csv" out)
      (displayln "printf '900000000,0.2,0,60,0,-13.9794\\n' > simulation/excitation-2/port-results.csv" out)
      (displayln "printf '900000000,1,1,0.1,0,-20\\n900000000,2,1,0.8,0,-1.9382\\n900000000,1,2,0.79,0,-2.0475\\n900000000,2,2,0.2,0,-13.9794\\n' > simulation/s-parameters.csv" out)
      (displayln "printf '0,0,1,0,0,0\\n180,0,1,0,0,0\\n' > simulation/excitation-2/nf2ff-output_915_0MHz.csv" out)
      (displayln "printf '915000000,2,0.5\\n' > simulation/excitation-2/nf2ff-output_915_0MHz-metadata.csv" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define result
    (openems-sweep 850 950 #:octave mock-octave #:progress? #f))
  (check-true (openems-multiport-result? result))
  (check-equal? (length (openems-multiport-result-s-parameters result)) 4)
  (define run (openems-multiport-result-run result))
  (define manifest (openems-run-info-manifest run))
  (check-equal? (hash-ref manifest 'port_count) 2)
  (check-equal? (hash-ref manifest 'user_to_solver_transform)
                '((1.0 0.0 0.0 0.0)
                  (0.0 1.0 0.0 0.0)
                  (0.0 0.0 1.0 0.0)))
  (define driver
    (file->string
     (openems-artifacts-driver-path (openems-run-info-artifacts run))))
  (check-equal? (length (regexp-match* #rx"RunOpenEMS" driver)) 2)
  (check-regexp-match #rx"excitation 1 of 2" driver)
  (check-regexp-match #rx"excitation 2 of 2" driver)
  (check-regexp-match #rx"port[{]1[}].*true" driver)
  (check-regexp-match #rx"port[{]2[}].*true" driver)
  (check-regexp-match #rx"simulation/s-parameters.csv" driver)
  (define output-pattern
    (openems-radiation-grid result
                            #:excitation 'output
                            #:theta-step 180
                            #:phi-step 360))
  (check-equal? (length (nec2c-pattern-grid-samples output-pattern)) 2)
  (define loaded
    (openems-load-artifacts
     (openems-artifacts-directory (openems-run-info-artifacts run))))
  (check-true (openems-multiport-result? loaded))
  (check-equal? (length (openems-multiport-result-s-parameters loaded)) 4)
  (openems-close! loaded)
  (openems-close! result)
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS one-drive sweep keeps both ports and reloads only the measured column"
  (reset-model!)
  (model frequency 915 impedance 50)
  (with-scale millimeters
    (pcb-stack copper matte-pla size '(60 25 1.6))
    (with-microstrip 4.6 spacing 1.6
      (port name p1)
      (move forward 60)
      (port name p2)))
  (define mock-octave (make-temporary-file "mock-octave-one-drive~a"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file mock-octave
        #:exists 'truncate/replace
        (lambda (out)
          (displayln "#!/bin/sh" out)
          (displayln "set -eu" out)
          (displayln "if grep -q \"Sim_Path = 'simulation/excitation-2'\" run-openems.m; then index=2; else index=1; fi" out)
          (displayln "mkdir -p \"simulation/excitation-$index\"" out)
          (displayln "printf '900000000,0.1,0,55,0,-20\\n' > \"simulation/excitation-$index/port-results.csv\"" out)
          (displayln "printf '900000000,1,%s,0.1,0,-20\\n900000000,2,%s,0.8,0,-1.9382\\n' \"$index\" \"$index\" > simulation/s-parameters.csv" out)))
      (file-or-directory-permissions mock-octave #o755))
    (lambda ()
      (for ([name '(p1 p2)] [index '(1 2)])
        (define result
          (simulate engine openems sweep '(850 950) excite name
                    octave mock-octave progress #f quiet #t))
        (dynamic-wind
          void
          (lambda ()
            (define run (openems-multiport-result-run result))
            (define artifacts (openems-run-info-artifacts run))
            (define driver (file->string (openems-artifacts-driver-path artifacts)))
            (define manifest (openems-run-info-manifest run))
            (check-equal? (hash-ref manifest 'excitation_port_indices) (list index))
            (check-equal? (hash-ref manifest 'excitation_count) 1)
            (check-equal? (length (regexp-match* #rx"RunOpenEMS" driver)) 1)
            (check-regexp-match #rx"excitation 1 of 1" driver)
            (for ([port-index '(1 2)])
              (check-regexp-match
               (regexp (format "port[{]~a[}].*'ExcitePort', ~a"
                               port-index (if (= index port-index) "true" "false")))
               driver))
            (check-equal? (map openems-result-port-name
                               (openems-multiport-result-ports result))
                          '(p1 p2))
            (define samples (openems-multiport-result-s-parameters result))
            (check-equal? (map openems-s-parameter-sample-input-port samples)
                          (list name name))
            (check-equal? (map openems-s-parameter-sample-output-port samples)
                          '(p1 p2))
            (check-equal? (hash-keys (openems-multiport-result-input-samples result))
                          (list name))
            (check-equal? (length (s-parameter-magnitude-renderers result)) 2)
            (check-equal? (length (s-parameter-phase-renderers result)) 2)
            (check-equal? (length (network-sweep-samples
                                   (openems-sweep->network-sweep result)))
                          1)
            (check-exn #rx"incomplete two-port matrix"
                       (lambda () (write-s2p (open-output-string) result)))
            (define loaded
              (openems-load-artifacts (openems-artifacts-directory artifacts)))
            (check-equal? (map openems-s-parameter-sample-input-port
                               (openems-multiport-result-s-parameters loaded))
                          (make-list 2 (symbol->string name)))
            (check-equal? (hash-keys (openems-multiport-result-input-samples loaded))
                          (list (symbol->string name)))
            (openems-close! loaded))
          (lambda () (openems-close! result)))))
    (lambda ()
      (delete-file mock-octave)
      (clear-bodies))))

(test-case "OpenEMS applies 1/3--2/3 refinement to selected metal sheet edges"
  (reset-model!)
  (model frequency 915 impedance 50)
  (define substrate-material
    (dielectric #:name 'substrate #:relative-permittivity 4.4))
  (define substrate (m:cube 0.1 0.1 0.002 #:center? #t))
  (body name substrate geometry substrate material substrate-material priority 10)
  (from-here
    (move down 0.001)
    (sheet name ground
      points '((-0.05 -0.05) (0.05 -0.05) (0.05 0.05) (-0.05 0.05))
      material pec priority 20 mesh-edges exact))
  (from-here
    (move up 0.001)
    (sheet name patch
      points '((-0.02 -0.015) (0.02 -0.015) (0.02 0.015) (-0.02 0.015))
      material pec priority 20 mesh-edges metal))
  (port up name 'feed gap 0.002 width 0.002 depth 0.002)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 850 950 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define manifest (openems-run-info-manifest run))
  (define mesh (hash-ref manifest 'mesh))
  (define resolution (hash-ref mesh 'metal_edge_resolution_m))
  (define x-lines (hash-ref mesh 'critical_x))
  (define y-lines (hash-ref mesh 'critical_y))
  (define (contains-near? values wanted)
    (for/or ([value (in-list values)]) (< (abs (- value wanted)) 1e-10)))
  ;; Exact patch edges are replaced by the official pair: R/3 inward and
  ;; 2R/3 outward. Ground and dielectric boundaries remain exact.
  (for ([edge (in-list '(-0.02 0.02))])
    (check-false (contains-near? x-lines edge)))
  (for ([wanted (in-list
                 (list (- -0.02 (* 2/3 resolution))
                       (+ -0.02 (/ resolution 3))
                       (- 0.02 (/ resolution 3))
                       (+ 0.02 (* 2/3 resolution))))])
    (check-true (contains-near? x-lines wanted)))
  (for ([edge (in-list '(-0.015 0.015))])
    (check-false (contains-near? y-lines edge)))
  (for ([wanted (in-list
                 (list (- -0.015 (* 2/3 resolution))
                       (+ -0.015 (/ resolution 3))
                       (- 0.015 (/ resolution 3))
                       (+ 0.015 (* 2/3 resolution))))])
    (check-true (contains-near? y-lines wanted)))
  (for ([boundary (in-list '(-0.05 0.05))])
    (check-true (contains-near? x-lines boundary))
    (check-true (contains-near? y-lines boundary)))
  (define patch-manifest
    (findf (lambda (item) (equal? (hash-ref item 'name) "patch"))
           (hash-ref manifest 'geometry)))
  (check-equal? (hash-ref patch-manifest 'mesh_edges) "metal")
  (openems-close! (openems-run-info-artifacts run))
  (delete-file mock-octave)
  (m:solid-close! substrate)
  (clear-bodies))

(test-case "OpenEMS refines oblique turtle traces by profile width"
  (reset-model!)
  (model frequency 915 impedance 50)
  (with-scale millimeters
    (with-traces 3
      name curved-trace
      (move forward 20)
      (turn left 45)
      (move forward 10))
    (port up name feed gap 1 size '(3 3)))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 850 950 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define mesh
    (hash-ref (openems-run-info-manifest
               (exn:fail:openems-run-info failure))
              'mesh))
  (check-equal? (hash-ref mesh 'minimum_trace_cells_across) 3)
  (define x-lines (sort (hash-ref mesh 'critical_x) <))
  (check-true
   (for/or ([left (in-list x-lines)] [right (in-list (rest x-lines))])
     (and (positive? (- right left))
          (<= (- right left) 0.0010000001))))
  (openems-close!
   (openems-run-info-artifacts (exn:fail:openems-run-info failure)))
  (delete-file mock-octave)
  (clear-bodies))

(test-case "matching port faces preserve turtle-trace metal-edge meshing"
  (reset-model!)
  (model frequency 1000 impedance 50)
  (define substrate-material
    (dielectric #:name 'substrate #:relative-permittivity 4.4))
  (with-scale millimeters
    (with-material substrate-material
      (cuboid name board size '(80 50 1.6) anchor bottom))
    (sheet rect name ground size '(80 50)
           material pec mesh-edges metal precedence 20)
    (move back 20 up 0.8)
    (port up name 'input gap 1.6 size '(1.5 1.5))
    (move up 0.8 back 0.75)
    (with-traces 1.5
      name test-trace
      material pec
      precedence 20
      (move forward 40))
    (move back 0.75 down 0.8)
    (port up name 'output gap 1.6 size '(1.5 1.5)))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 900 1100 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define manifest
    (openems-run-info-manifest (exn:fail:openems-run-info failure)))
  (define mesh (hash-ref manifest 'mesh))
  (define y-lines (hash-ref mesh 'critical_y))
  (define z-lines (hash-ref mesh 'critical_z))
  (define (contains-near? values wanted)
    (for/or ([value (in-list values)]) (< (abs (- value wanted)) 1e-10)))
  (define trace-width 0.0015)
  (define half-width (/ trace-width 2))
  (define edge-resolution
    (min (hash-ref mesh 'metal_edge_resolution_m)
         (/ trace-width (hash-ref mesh 'minimum_trace_cells_across))))
  ;; The port is exactly as wide as the trace, but its transverse faces must
  ;; not restore exact grid lines on the conductor boundaries.
  (check-false (contains-near? y-lines (- half-width)))
  (check-false (contains-near? y-lines half-width))
  (for ([wanted
         (in-list
          (list (- (- half-width) (* 2/3 edge-resolution))
                (+ (- half-width) (/ edge-resolution 3))
                (- half-width (/ edge-resolution 3))
                (+ half-width (* 2/3 edge-resolution))))])
    (check-true (contains-near? y-lines wanted)))
  ;; The port's two terminal planes remain locked to ground and trace.
  (check-true (contains-near? z-lines 0))
  (check-true (contains-near? z-lines 0.0016))
  (openems-close!
   (openems-run-info-artifacts (exn:fail:openems-run-info failure)))
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS meshes joined and split T crossbars identically"
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (display-to-file "#!/bin/sh\nexit 0\n" mock-octave #:exists 'truncate)
  (file-or-directory-permissions mock-octave #o755)
  (define (critical-lines split?)
    (reset-model!)
    (model frequency 2450 impedance 50)
    (with-scale millimeters
      (sheet rect size '(60 40) material pec)
      (move up 1.6)
      (with-traces 3 material pec (move forward 15))
      (move forward 1.5)
      (if split?
          (begin
            (from-here (with-traces 3 material pec (move left 10)))
            (from-here (with-traces 3 material pec (move right 10))))
          (from-here
            (move left 10)
            (with-traces 3 material pec (move right 20))))
      (move forward 4)
      (from-here
        (move left 10)
        (with-traces 3 material pec (move right 20)))
      (move back 12 down 0.8)
      (port up name 'input gap 1.6 size '(3 3)))
    (define failure
      (with-handlers ([exn:fail:openems? values])
        (openems-sweep 2000 3000 #:octave mock-octave #:progress? #f)
        #f))
    (check-true (exn:fail:openems? failure))
    (define info (exn:fail:openems-run-info failure))
    (define mesh (hash-ref (openems-run-info-manifest info) 'mesh))
    (openems-close! (openems-run-info-artifacts info))
    (for/list ([axis (in-list '(critical_x critical_y critical_z))])
      (sort (hash-ref mesh axis) <)))
  (dynamic-wind
    void
    (lambda ()
      (for ([joined (in-list (critical-lines #f))]
            [split (in-list (critical-lines #t))])
        (check-equal? (length joined) (length split))
        (for ([a (in-list joined)] [b (in-list split)])
          (check-= a b 1e-12))))
    (lambda () (delete-file mock-octave) (clear-bodies))))

(test-case "OpenEMS emits native microstrip ports with inward reference planes"
  (reset-model!)
  (with-scale millimeters
    (pcb-stack copper matte-pla size '(60 25 1.6))
    (with-microstrip 4.5
      (port name input)
      (move forward 26)
      (port name output length 10)))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (display-to-file "#!/bin/sh\nexit 7\n" mock-octave #:exists 'truncate)
  (file-or-directory-permissions mock-octave #o755)
  (dynamic-wind
    void
    (lambda ()
      (define failure
        (with-handlers ([exn:fail:openems? values])
          (openems-sweep 2300 2500 #:octave mock-octave #:quiet? #t #:progress? #f)
          #f))
      (check-true (exn:fail:openems? failure))
      (define run (exn:fail:openems-run-info failure))
      (define artifacts (openems-run-info-artifacts run))
      (dynamic-wind
        void
        (lambda ()
          (define driver (file->string (openems-artifacts-driver-path artifacts)))
          (check-equal? (length (regexp-match* #rx"AddMSLPort[(]" driver)) 4)
          (check-false (regexp-match? #rx"AddLumpedPort[(]" driver))
          (check-regexp-match #rx"'MeasPlaneShift', 0[.]0050" driver)
          (check-regexp-match #rx"'MeasPlaneShift', 0[.]0100" driver)
          (check-regexp-match #rx"'RefImpedance', 50[.]0" driver)
          (define manifest (openems-run-info-manifest run))
          (define ports (hash-ref manifest 'ports))
          (for ([port (in-list ports)] [ref '(0.005 0.016)] [feed '(0 0.026)])
            (check-equal? (hash-ref port 'kind) "microstrip")
            (check-= (first (hash-ref port 'reference_center_m)) ref 1e-12)
            (check-= (first (hash-ref port 'feed_center_m)) feed 1e-12))
          (define critical-x (hash-ref (hash-ref manifest 'mesh) 'critical_x))
          (for ([x (in-list '(0.0042 0.005 0.0058 0.0152 0.016 0.0168))])
            (check-true (ormap (lambda (value) (< (abs (- x value)) 1e-12))
                               critical-x))))
        (lambda () (openems-close! artifacts))))
    (lambda () (delete-file mock-octave) (clear-bodies))))

(test-case "OpenEMS rejects a rotated frame in a multiport model"
  (reset-model!)
  (model frequency 915)
  (define block (m:cube 0.1 0.02 0.002 #:center? #t))
  (body name substrate geometry block)
  (port up name 'aligned)
  (turn left 17)
  (port up name 'rotated)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (check-exn #rx"rotated.*global X/Y/Z axes"
             (lambda ()
               (openems-sweep 850 950
                              #:octave mock-octave #:progress? #f)))
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS locks user mesh points and planes into critical coordinates"
  (reset-model!)
  (model frequency 915)
  (define block (m:cube 0.1 0.1 0.01 #:center? #t))
  (body name radiator geometry block)
  (port up name 'feed gap 0.002 width 0.002 depth 0.002)
  (move forward 0.012 left 0.013 up 0.014)
  (mesh-point)
  (mesh-plane xy)
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 850 950 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define manifest (openems-run-info-manifest run))
  (define driver
    (file->string
     (openems-artifacts-driver-path (openems-run-info-artifacts run))))
  (check-regexp-match #rx"required_x = \\[0\\.012" driver)
  (check-regexp-match #rx"did not retain a required x-axis" driver)
  (define constraints (hash-ref manifest 'mesh_constraints))
  (check-equal? (length constraints) 2)
  (check-equal? (hash-ref (first constraints) 'kind) "point")
  (check-equal? (hash-ref (first constraints) 'solver_axes) '(0 1 2))
  (check-equal? (hash-ref (second constraints) 'kind) "plane")
  (check-equal? (hash-ref (second constraints) 'plane) "xy")
  (check-equal? (hash-ref (second constraints) 'solver_axes) '(2))
  (define mesh (hash-ref manifest 'mesh))
  (define (contains-near? values wanted)
    (for/or ([value (in-list values)]) (< (abs (- value wanted)) 1e-10)))
  (check-true (contains-near? (hash-ref mesh 'critical_x) 0.012))
  (check-true (contains-near? (hash-ref mesh 'critical_y) 0.013))
  (check-true (contains-near? (hash-ref mesh 'critical_z) 0.014))
  (openems-close! (openems-run-info-artifacts run))
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS coalesces roundoff-equivalent critical mesh coordinates"
  (reset-model!)
  (model frequency 915)
  (define block (m:cube 0.1 0.1 0.01 #:center? #t))
  (body name radiator geometry block)
  (port up name 'feed gap 0.002 width 0.002 depth 0.002)
  ;; The first pair differs only by accumulated floating-point noise.  The
  ;; second pair is one nanometre apart and must remain distinct; this guards
  ;; against accidentally adopting a wavelength-sized merge tolerance.
  (from-here (move forward 0.012) (mesh-plane yz))
  (from-here (move forward (+ 0.012 1e-17)) (mesh-plane yz))
  (from-here (move forward 0.02) (mesh-plane yz))
  (from-here (move forward (+ 0.02 1e-9)) (mesh-plane yz))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 850 950 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define x-lines
    (hash-ref (hash-ref (openems-run-info-manifest run) 'mesh) 'critical_x))
  (define (lines-near wanted radius)
    (filter (lambda (value) (< (abs (- value wanted)) radius)) x-lines))
  (check-equal? (length (lines-near 0.012 1e-12)) 1)
  (check-equal? (length (lines-near 0.02 2e-9)) 2)
  (openems-close! (openems-run-info-artifacts run))
  (delete-file mock-octave)
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS refines oblique capsule wires to their diameter"
  (reset-model!)
  (model frequency 300 wire-diameter 0.001)
  ;; The first edge establishes the derived port axis.  The remaining edges
  ;; become oblique after one-port alignment and must not inherit the much
  ;; coarser wavelength-only mesh used by an ordinary straight dipole.
  (with-wire
    (move forward 0.01 feed center)
    (turn left 120)
    (move forward 0.01)
    (turn left 120)
    (move-nearest))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 250 350 #:octave mock-octave #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define manifest (openems-run-info-manifest run))
  (define wire-conversion (hash-ref manifest 'wire_conversion))
  (check-equal? (hash-ref wire-conversion 'mesh_refinement)
                "diameter-aware")
  (check-equal? (length (hash-ref wire-conversion
                                  'mesh_helper_lines_by_axis))
                3)
  (define mesh (hash-ref manifest 'mesh))
  (define geometry (first (hash-ref manifest 'geometry)))
  (define minimum (hash-ref geometry 'minimum))
  (define maximum (hash-ref geometry 'maximum))
  (define refined-axes 0)
  (for ([key (in-list '(x y z))]
        [axis (in-naturals)])
    (define low (list-ref minimum axis))
    (define high (list-ref maximum axis))
    (when (> (- high low) 0.002)
      (set! refined-axes (add1 refined-axes))
      (define inside
        (filter (lambda (value) (<= low value high))
                (hash-ref mesh (string->symbol (format "critical_~a" key)))))
      (check-true (>= (length inside) 2))
      (for ([left (in-list inside)] [right (in-list (rest inside))])
        (check-true (<= (- right left) 0.0010000001))
        ;; Refinement must not create the near-coincident slivers that make
        ;; SmoothMeshLines collapse the FDTD timestep.
        (check-true (>= (- right left) 0.0001)))))
  (check-true (>= refined-axes 2))
  (openems-close! (openems-run-info-artifacts run))
  (delete-file mock-octave)
  (clear-bodies))

(test-case "OpenEMS rejects a mesh plane made oblique by one-port rotation"
  (reset-model!)
  (model frequency 915)
  (define block (m:cube 0.1 0.1 0.01 #:center? #t))
  (body name radiator geometry block)
  (mesh-plane xy)
  (turn down 17)
  (port up name 'feed gap 0.002 width 0.002 depth 0.002)
  (check-exn
   #rx"mesh plane xy.*not aligned with the OpenEMS Yee grid"
   (lambda () (openems-sweep 850 950 #:progress? #f)))
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS rejects mixed multiport reference impedances"
  (reset-model!)
  (model frequency 915)
  (define block (m:cube 0.1 0.02 0.002 #:center? #t))
  (body name substrate geometry block)
  (port up name 'input impedance 50)
  (move forward 0.04)
  (port up name 'output impedance 75)
  ;; Validation happens before Octave is resolved or artifacts are created.
  (check-exn #rx"requires every port to use the same reference impedance"
             (lambda () (openems-sweep 850 950 #:progress? #f)))
  (m:solid-close! block)
  (clear-bodies))

(test-case "OpenEMS derives ordinary turtle wires as a gapped capsule body"
  (reset-model!)
  (model frequency 915 impedance 50)
  (with-wire
    (spread up (* 0.47 wavelength) feed center))
  (define mock-octave (make-temporary-file "mock-octave~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out) (displayln "#!/bin/sh" out) (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define failure
    (with-handlers ([exn:fail:openems? values])
      (openems-sweep 800 1050
                     #:wire-segments 16
                     #:octave mock-octave
                     #:progress? #f)
      #f))
  (check-true (exn:fail:openems? failure))
  (define run (exn:fail:openems-run-info failure))
  (define artifacts (openems-run-info-artifacts run))
  (define driver (file->string (openems-artifacts-driver-path artifacts)))
  (check-regexp-match #rx"ImportSTL" driver)
  (define manifest (openems-run-info-manifest run))
  (define conversion (hash-ref manifest 'wire_conversion))
  (check-equal? (hash-ref conversion 'representation) "capsule-union")
  (check-equal? (hash-ref conversion 'edge_count) 1)
  (check-equal? (hash-ref conversion 'circular_segments) 16)
  (check-equal? (hash-ref conversion 'feed_edge_id) 1)
  (check-true (positive? (hash-ref conversion 'derived_feed_gap_m)))
  ;; Conversion is a snapshot, not a mutation of the physical scene.
  (check-equal? (model-bodies) '())
  (check-equal? (model-ports) '())
  (openems-close! artifacts)
  (delete-file mock-octave)
  (clear-wires))

(test-case "OpenEMS artifacts can be explicitly released"
  (define directory
    (make-temporary-file "antenna-turtle-openems-close~a" 'directory))
  (define artifacts
    (openems-artifacts directory
                       (build-path directory "run-openems.m")
                       (build-path directory "simulation")
                       (build-path directory "simulation-manifest.rktd")
                       #t #t))
  (openems-close! artifacts)
  (check-false (directory-exists? directory))
  (check-false (openems-artifacts-available? artifacts))
  (check-not-exn (lambda () (openems-close! artifacts))))

(test-case "OpenEMS sweeps feed the existing network plot layer"
  (define run
    (openems-run-info #f 1 0 "" "" #f (hash)))
  (define result
    (openems-sweep-result
     run "feed" 50
     (list
      (openems-port-sample 900 0.1-0.2i 45+3.5i
                           (* 20 (log (magnitude 0.1-0.2i) 10)))
      (openems-port-sample 910 0.05 50
                           (* 20 (log 0.05 10))))))
  (define normalized (openems-sweep->network-sweep result))
  (check-equal? (network-sweep-reference-impedance normalized) 50)
  (check-equal? (length (network-sweep-samples normalized)) 2)
  (check-not-false (pair? (vswr-sweep-renderers result)))
  (check-not-false (pair? (return-loss-sweep-renderers result)))
  (check-not-false (pair? (impedance-sweep-renderers result)))
  (check-not-false (pair? (smith-chart-renderers result))))

(test-case "OpenEMS dry run returns the generated mesh without FDTD results"
  (reset-model!)
  (model frequency 432 wire-diameter (* 3 millimeter)
         max-length (/ wavelength 100))
  (with-wire (spread up (* 0.47 wavelength) feed center))
  (define mock-octave (make-temporary-file "mock-octave-dry-run~a"))
  (call-with-output-file mock-octave
    #:exists 'truncate/replace
    (lambda (out)
      (displayln "#!/bin/sh" out)
      (displayln "mkdir -p simulation" out)
      (displayln "printf '%s\\n' '0,0.0001,0.0002' > simulation/mesh-x.csv" out)
      (displayln "printf '%s\\n' '0,0.0001,0.0002' > simulation/mesh-y.csv" out)
      (displayln "printf '%s\\n' '0,0.0001,0.0002,0.0003' > simulation/mesh-z.csv" out)
      (displayln "printf '%s\\n' 'octave=mock' > simulation/versions.txt" out)
      (displayln "exit 0" out)))
  (file-or-directory-permissions mock-octave #o755)
  (define estimate
    (simulate engine openems
              sweep '(400 470)
              profile wire-reference
              octave mock-octave
              progress #f
              record-radiation #f
              dry-run #t))
  (check-true (openems-dry-run? estimate))
  (check-equal? (openems-dry-run-line-counts estimate) '(3 3 4))
  (check-equal? (openems-dry-run-cell-count estimate) 36)
  (check-= (openems-dry-run-minimum-spacing-m estimate) 0.0001 1e-12)
  (check-true
   (for/or ([warning (in-list (openems-dry-run-warnings estimate))])
     (regexp-match? #rx"fine spatial timestep" warning)))
  (define run (openems-dry-run-run estimate))
  (define driver
    (file->string
     (openems-artifacts-driver-path (openems-run-info-artifacts run))))
  (check-regexp-match #rx"dry_run = 1" driver)
  (check-regexp-match #rx"FDTD skipped" driver)
  (define conversion
    (hash-ref (openems-run-info-manifest run) 'wire_conversion))
  (check-equal? (hash-ref conversion 'mesh_refinement) "reference-resolved")
  (check-equal? (hash-ref conversion 'minimum_wire_cells_across_diameter) 6)
  (openems-close! estimate)
  (delete-file mock-octave)
  (clear-wires))

(test-case "taper refinement spans the return and fringe without crowding a fixed plane"
  (reset-model!)
  (model frequency 2420)
  (with-scale millimeters
    (cuboid material matte-pla size '(90 60 1.6) anchor bottom)
    (move back 45 up 1.6)
    (from-here
      (move left 8.32)
      (mesh-plane xz))
    (with-tapered-pair 13.47 4.49 4.4 4.4 spacing 1.6
      (port name feed)
      (move forward 60))
    (with-broadside-pair 4.4 spacing 1.6 (move forward 10)))
  (define mock (make-temporary-file "mock-octave-taper~a"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file mock #:exists 'truncate
        (lambda (out) (display "#!/bin/sh\nexit 0\n" out)))
      (file-or-directory-permissions mock #o755))
    (lambda ()
      (define failure
        (with-handlers ([exn:fail:openems? values])
          (openems-sweep 2000 3000 #:octave mock #:progress? #f)
          #f))
      (check-true (exn:fail:openems? failure))
      (define run (exn:fail:openems-run-info failure))
      (dynamic-wind
        void
        (lambda ()
          (define manifest (openems-run-info-manifest run))
          (define mesh (hash-ref manifest 'mesh))
          (define staircases (hash-ref manifest 'solver_tapers))
          (check-equal? (length staircases) 2)
          (define top-boxes (hash-ref (first staircases) 'boxes_m))
          (define bottom-boxes (hash-ref (second staircases) 'boxes_m))
          (check-true (> (length bottom-boxes) (length top-boxes)))
          (define (box-width box) (- (second (second box)) (second (first box))))
          (check-= (box-width (first bottom-boxes)) 0.01347 1e-10)
          (check-= (box-width (last bottom-boxes)) 0.0044 1e-10)
          (for ([a (in-list bottom-boxes)] [b (in-list (rest bottom-boxes))])
            (check-= (first (second a)) (first (first b)) 1e-12)
            (check-true (>= (box-width a) (box-width b))))
          (check-equal? (length (planar-sheet-points (second (model-sheets)))) 4)
          (define driver (file->string (openems-artifacts-driver-path
                                        (openems-run-info-artifacts run))))
          (check-regexp-match #rx"AddBox\\(CSX, 'sheet_2'" driver)
          (check-false (regexp-match? #rx"AddPolygon\\(CSX, 'sheet_2'" driver))
          (define lines (hash-ref mesh 'critical_y))
          (define band (filter (lambda (y) (<= -0.008336 y 0.008336)) lines))
          (check-= (first band) -0.008335 1e-10)
          (check-= (last band) 0.00832 1e-10)
          (for ([a (in-list band)] [b (in-list (rest band))])
            (check-true (<= 0.00006 (- b a) (+ (/ 0.0016 3) 1e-10)))))
        (lambda () (openems-close! (openems-run-info-artifacts run)))))
    (lambda ()
      (delete-file mock)
      (clear-bodies))))

(test-case "OpenEMS writes a broadside endpoint short as a native PEC face"
  (reset-model!)
  (model frequency 2420)
  (with-scale millimeters
    (with-broadside-pair 3.66 spacing 1.6
      (port name feed)
      (move forward 44.13)
      (terminate-line short)))
  (define mock (make-temporary-file "mock-octave-line-short~a"))
  (dynamic-wind
    (lambda ()
      (call-with-output-file mock #:exists 'truncate
        (lambda (out) (display "#!/bin/sh\nexit 0\n" out)))
      (file-or-directory-permissions mock #o755))
    (lambda ()
      (define failure
        (with-handlers ([exn:fail:openems? values])
          (openems-sweep 2200 2700 #:octave mock #:progress? #f)
          #f))
      (check-true (exn:fail:openems? failure))
      (define run (exn:fail:openems-run-info failure))
      (dynamic-wind
        void
        (lambda ()
          (define driver
            (file->string (openems-artifacts-driver-path (openems-run-info-artifacts run))))
          (check-regexp-match #rx"AddMetal\\(CSX, 'sheet_3'\\)" driver)
          (check-regexp-match #rx"AddBox\\(CSX, 'sheet_3'" driver)
          (check-equal? (hash-ref (openems-run-info-manifest run) 'solver_tapers) '()))
        (lambda () (openems-close! (openems-run-info-artifacts run)))))
    (lambda ()
      (delete-file mock)
      (clear-bodies))))
