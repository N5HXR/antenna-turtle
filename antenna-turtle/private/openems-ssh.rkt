#lang racket/base

(require file/tar
         file/untar
         racket/file
         racket/list
         racket/path
         racket/string)

(provide openems-use-ssh-alias run-openems-over-ssh)

(define openems-use-ssh-alias
  (make-parameter
   #f
   (lambda (value)
     (unless (or (not value)
                 (and (string? value) (not (string=? value ""))
                      (not (regexp-match? #px"^[-]|[[:space:][:cntrl:]]" value))))
       (raise-argument-error 'openems-use-ssh-alias
                             "(or/c #f SSH-destination-string?)" value))
     value)))

(define (quote-shell value)
  (string-append "'" (string-replace value "'" "'\"'\"'") "'"))

(define remote-create
  "umask 077; mktemp -d /tmp/antenna-turtle-openems.XXXXXXXXXX")

(define (remote-solver root arguments)
  ;; Register the new process group under the same lock used by cancellation.
  ;; If cleanup arrives first, the launcher cannot enter the removed workspace.
  (define launch
    (string-append
     "exec 9>../lock || exit 1; flock -x 9 || exit 1; "
     "test ! -e ../cancelled || exit 1; "
     "printf '%s\\n' \"$$\" >../pid || exit 1; exec 9>&-; "
     "export LC_ALL=C; exec octave " (string-join (map quote-shell arguments) " ")))
  (string-append
   "cd " (quote-shell (string-append root "/work"))
   " || exit 1; setsid --wait sh -c " (quote-shell launch)
   "; status=$?; rm -f -- ../pid; "
   "if [ \"$status\" = 255 ]; then exit 254; fi; exit \"$status\""))

(define (remote-cleanup root stop?)
  (string-append
   "cd " (quote-shell root) " || exit 1; "
   (if stop?
       (string-append
        "exec 9>lock || exit 1; flock -x 9 || exit 1; "
        "touch cancelled || exit 1; "
        "if [ -s pid ] && IFS= read -r pid <pid; then "
        "case \"$pid\" in ''|*[!0-9]*) exit 1;; esac; "
        "if [ \"$pid\" -gt 1 ]; then /bin/kill -KILL -- \"-$pid\" 2>/dev/null || "
        "{ /bin/kill -0 -- \"-$pid\" 2>/dev/null && exit 1; }; fi; fi; ")
       "")
   "cd /tmp && rm -rf -- " (quote-shell root)))

(define (merge-artifacts! source destination [skip '()])
  (for ([entry (in-list (directory-list source))]
        #:unless (member entry skip))
    (define from (build-path source entry))
    (define to (build-path destination entry))
    (when (link-exists? to)
      (error 'openems "refusing to replace a local artifact symlink: ~a" to))
    (if (directory-exists? from)
        (begin (make-directory* to) (merge-artifacts! from to))
        (copy-file from to #t))))

(define (run-openems-over-ssh destination arguments directory stdout-path stderr-path
                              timeout progress run-command)
  (define started (current-inexact-milliseconds))
  (define ssh
    (or (find-executable-path "ssh")
        (begin
          (when progress ((hash-ref progress 'close)))
          (raise-user-error 'openems "could not find OpenSSH (ssh) on PATH"))))
  (define transfer #f)
  (define root #f)
  (define solver-pending? #f)
  (define preserve-remote? #f)
  (define (phase message)
    (when progress ((hash-ref progress 'phase) message)))
  (define (ssh-run command out err limit
                   #:input [input #f] #:solver? [solver? #f]
                   #:cancellable? [cancellable? #t])
    (run-command ssh
                 (list "-T" "-o" "BatchMode=yes" "-o" "ConnectTimeout=15"
                       "-o" "ServerAliveInterval=15"
                       "-o" "ServerAliveCountMax=3" "--" destination command)
                 directory out err limit (and cancellable? progress)
                 #:stdin-path input #:monitor? solver? #:close-progress? #f))
  (define (cleanup!)
    (when (and root (not preserve-remote?))
      (with-handlers ([exn:fail?
                       (lambda (failure)
                         (fprintf (current-error-port)
                                  "OpenEMS remote cleanup failed for ~a:~a: ~a\n"
                                  destination root (exn-message failure)))])
        (define-values (status _timed-out? _cancelled? _elapsed)
          (ssh-run (remote-cleanup root solver-pending?)
                   (build-path transfer "control.stdout")
                   (build-path transfer "control.stderr") 15 #:cancellable? #f))
        (unless (zero? status)
          (error 'openems "~a" (string-trim
                                (file->string (build-path transfer "control.stderr")))))))
    (when transfer (delete-directory/files transfer))
    (when progress ((hash-ref progress 'close))))
  (dynamic-wind
    void
    (lambda ()
      (set! transfer (make-temporary-file "antenna-turtle-openems-transfer~a" 'directory))
      (define archive (build-path transfer "job.tar"))
      (define control-out (build-path transfer "control.stdout"))
      (define control-err (build-path transfer "control.stderr"))
      (define (check-transfer status timed-out? operation)
        (unless (and (not timed-out?) (zero? status))
          (raise-user-error 'openems "SSH ~a ~a on ~a~a; local artifacts at ~a\n~a"
                            operation (if timed-out? "timed out" "failed")
                            destination (if root (format ":~a" root) "") directory
                            (string-trim (file->string control-err)))))
      ;; Keep solver logs available even if cancelled during preparation.
      (for ([path (in-list (list stdout-path stderr-path))])
        (call-with-output-file path void #:exists 'truncate/replace))
      (let/ec done
        (define (finish status timed-out? cancelled?)
          (done status timed-out? cancelled? (- (current-inexact-milliseconds) started)))
        (phase "Packing OpenEMS input…")
        (define log-names (map file-name-from-path (list stdout-path stderr-path)))
        (parameterize ([current-directory directory])
          (apply tar archive
                 #:path-filter (lambda (path) (not (link-exists? path)))
                 (remove* log-names (directory-list directory))))
        (phase "Uploading OpenEMS input…")
        (define-values (setup-status setup-timeout? setup-cancelled? _setup-ms)
          (ssh-run remote-create control-out control-err 45))
        (define remote-output (string-trim (file->string control-out)))
        (when (regexp-match? #px"^/tmp/antenna-turtle-openems[.][a-zA-Z0-9]{10}$"
                             remote-output)
          (set! root remote-output))
        (when setup-cancelled? (finish setup-status #f #t))
        (check-transfer setup-status setup-timeout? "setup")
        (unless root (raise-user-error 'openems "unexpected SSH setup response on ~a: ~a"
                                       destination remote-output))
        (define-values (upload-status upload-timeout? upload-cancelled? _upload-ms)
          (ssh-run (string-append "cd " (quote-shell root)
                                  " && mkdir work && tar -xf - -C work")
                   control-out control-err #f #:input archive))
        (when upload-cancelled? (finish upload-status #f #t))
        (check-transfer upload-status upload-timeout? "upload")
        (phase (format "Running OpenEMS on ~a…" destination))
        (set! solver-pending? #t)
        (define-values (status timed-out? cancelled? _solver-ms)
          (ssh-run (remote-solver root arguments) stdout-path stderr-path timeout #:solver? #t))
        (when (or timed-out? cancelled?) (finish status timed-out? cancelled?))
        (when (= status 255)
          (raise-user-error 'openems "SSH connection lost running OpenEMS on ~a:~a; logs at ~a"
                            destination root directory))
        (set! solver-pending? #f)
        (set! preserve-remote? #t)
        (phase "Downloading OpenEMS artifacts…")
        (define-values (download-status download-timeout? download-cancelled? _download-ms)
          (ssh-run (string-append "cd " (quote-shell (string-append root "/work"))
                                  " && tar -cf - .")
                   archive control-err #f))
        (when download-cancelled?
          (set! preserve-remote? #f)
          (finish download-status #f #t))
        (check-transfer download-status download-timeout? "download")
        (define staged (build-path transfer "results"))
        (make-directory staged)
        (with-handlers ([exn:fail?
                         (lambda (failure)
                           (raise-user-error
                            'openems "could not restore OpenEMS artifacts from ~a:~a into ~a: ~a"
                            destination root directory (exn-message failure)))])
          (untar archive #:dest staged
                 #:filter (lambda (_path _dest type _size _link _mtime _mode)
                            (memq type '(file dir))))
          (merge-artifacts! staged directory log-names))
        (set! preserve-remote? #f)
        (finish status #f #f)))
    cleanup!))
