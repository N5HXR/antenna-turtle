#lang racket/base

(require file/tar
         file/untar
         rackunit
         racket/file
         racket/list
         racket/string
         "../antenna-turtle/private/openems-ssh.rkt")

(module+ test
  ;; Exercise real tar files with an in-process stand-in for the SSH endpoint.
  ;; The host acceptance procedure covers OpenSSH and Linux process groups.
  (test-case "OpenEMS transfers inputs and nested results and preserves live logs"
    (check-exn exn:fail:contract? (lambda () (openems-use-ssh-alias "-oProxyCommand=x")))
    (when (find-executable-path "ssh")
      (define scratch (make-temporary-file "openems-ssh-test~a" 'directory))
      (dynamic-wind
        void
        (lambda ()
          (define job (build-path scratch "job"))
          (define remote (build-path scratch "remote"))
          (make-directory job)
          (make-directory remote)
          (define stdout (build-path job "octave.stdout"))
          (define stderr (build-path job "octave.stderr"))
          (display-to-file "driver" (build-path job "run-openems.m"))
          (display-to-file "input" (build-path job "body-1.stl"))
          (define calls '())
          (define phases '())
          (define closed 0)
          (define stop? #f)
          (define progress (hash 'phase (lambda (phase) (set! phases (cons phase phases)))
                                 'close (lambda () (set! closed (add1 closed)))))
          (define (fake-run _ssh args _directory out err _timeout _progress
                            #:stdin-path input #:monitor? monitor? #:close-progress? close?)
            (define command (last args))
            (set! calls (cons command calls))
            (check-false close?)
            (display-to-file "" err #:exists 'truncate)
            (cond
              [(string-contains? command "mktemp")
               (display-to-file "/tmp/antenna-turtle-openems.Ab12345123\n" out #:exists 'truncate)]
              [input
               (untar input #:dest remote)
               (check-equal? (file->string (build-path remote "body-1.stl")) "input")
               (check-false (file-exists? (build-path remote "octave.stdout")))]
              [monitor?
               (check-true (string-contains? command "setsid --wait"))
               (display-to-file "solver progress" out #:exists 'truncate)
               (make-directory* (build-path remote "simulation" "excitation-1"))
               (display-to-file "results"
                                (build-path remote "simulation" "excitation-1" "port.csv")
                                #:exists 'truncate)]
              [(string-contains? command "tar -cf")
               (parameterize ([current-directory remote])
                 (tar out #:exists-ok? #t "simulation"))])
            (values (if (and stop? monitor?) 1 0) #f (and stop? monitor?) 0))
          (define (run)
            (run-openems-over-ssh "testhost" '("--quiet" "run-openems.m")
                                  job stdout stderr 5 progress fake-run))
          (define-values (status timed-out? cancelled? _elapsed) (run))
          (check-equal? (list status timed-out? cancelled?) '(0 #f #f))
          (check-equal? (file->string (build-path job "simulation" "excitation-1" "port.csv"))
                        "results")
          (check-equal? (file->string stdout) "solver progress")
          (check-true (string-contains? (first phases) "Downloading"))
          (check-true (string-contains? (first calls) "rm -rf"))
          (check-equal? closed 1)
          (set! stop? #t)
          (set! calls '())
          (delete-directory/files remote)
          (make-directory remote)
          (define-values (_status _timeout cancelled-again? _elapsed-again) (run))
          (check-true cancelled-again?)
          (check-true (string-contains? (first calls) "/bin/kill"))
          (check-false (ormap (lambda (command) (string-contains? command "tar -cf")) calls))
          (check-equal? closed 2))
        (lambda () (delete-directory/files scratch))))))
