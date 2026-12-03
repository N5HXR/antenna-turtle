#lang racket/base

(require racket/file
         racket/match
         racket/port
         racket/string)

(provide optimization-color-output?
         colorize-optimization-output)

(define ansi-reset "\u001b[0m")
(define ansi-dim "\u001b[2m")
(define ansi-name "\u001b[36m")
(define ansi-number "\u001b[97m")

(define number-token-rx
  #px"^[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?(?:/[0-9]+)?$")
(define name-token-rx #px"^[[:alpha:]_][-[:alnum:]_?!]*$")
(define output-token-rx
  #px"[-+]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?(?:/[0-9]+)?|[[:alpha:]_][-[:alnum:]_?!]*|.")

(define (racket-mode-repl-port? port)
  (member (format "~a" (object-name port))
          '("repl-output-port" "repl-error-port"
            "racket-mode-repl-stdout" "racket-mode-repl-stderr")))

(define (obviously-redirected-port? port)
  (define name (object-name port))
  (or (path? name)
      (member (format "~a" name) '("string" "pipe"))))

(define (inside-emacs-environment?)
  (define value (getenv "INSIDE_EMACS"))
  (and value (not (string=? value ""))))

(define (proc-file-string pid leaf)
  (with-handlers ([exn:fail? (lambda (_error) #f)])
    (file->string (build-path "/proc" (format "~a" pid) leaf))))

(define (proc-parent-pid pid)
  (define status (proc-file-string pid "status"))
  (and status
       (match (regexp-match #px"(?m:^PPid:[[:space:]]+([0-9]+))" status)
         [(list _ digits) (string->number digits)]
         [_ #f])))

(define (proc-command-name pid)
  (define command (proc-file-string pid "comm"))
  (and command (string-trim command)))

(define (emacs-command-name? command)
  (and command (regexp-match? #px"(?i:^emacs(?:[-.].*)?$)" command)))

(define (emacs-ancestor-process?)
  (let loop ([pid (proc-parent-pid "self")] [remaining 8])
    (cond
      [(or (not pid) (<= pid 1) (zero? remaining)) #f]
      [(emacs-command-name? (proc-command-name pid)) #t]
      [else (loop (proc-parent-pid pid) (sub1 remaining))])))

(define (emacs-output-context? port)
  (or (racket-mode-repl-port? port)
      (and (not (obviously-redirected-port? port))
           (or (inside-emacs-environment?)
               (emacs-ancestor-process?)))))

(define (automatic-color-output? port)
  (and (not (getenv "NO_COLOR"))
       (or (emacs-output-context? port)
           (and (not (equal? (getenv "TERM") "dumb"))
                (terminal-port? port)))))

(define (optimization-color-output? mode [port (current-output-port)])
  (case mode
    [(#t) #t]
    [(#f) #f]
    [(auto) (automatic-color-output? port)]
    [else
     (raise-argument-error
      'optimization-color-output? "(or/c 'auto #t #f)" mode)]))

(define (colorize-optimization-output text)
  (apply
   string-append
   (for/list ([token (in-list (regexp-match* output-token-rx text))])
     (define style
       (cond
         [(regexp-match? number-token-rx token) ansi-number]
         [(regexp-match? name-token-rx token) ansi-name]
         [else ansi-dim]))
     (string-append style token ansi-reset))))
