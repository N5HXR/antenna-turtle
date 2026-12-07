#lang racket/base

(require racket/cmdline
         racket/tcp
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

(define host default-geometry-stream-host)
(define port default-geometry-stream-port)

(command-line
 #:program "geometry-stream-demo"
 #:once-each
 [("--host") value "Receiver address (default 127.0.0.1)"
  (set! host value)]
 [("--port") value "Receiver TCP port (default 47177)"
  (define parsed (string->number value))
  (unless (and (exact-integer? parsed) (<= 1 parsed 65535))
    (raise-user-error 'geometry-stream-demo "invalid TCP port: ~a" value))
  (set! port parsed)])

(define-values (input output) (tcp-connect host port))
(write-geometry-stream-message
 (make-geometry-stream-hello "geometry-stream-demo" 0
                             #:producer "antenna-turtle-demo")
 output)
(write-geometry-stream-message
 (make-model-context-message "geometry-stream-demo" 1)
 output)
(close-output-port output)
(close-input-port input)
