#lang racket/base

(require json
         rackunit
         racket/list
         racket/runtime-path
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

(define-runtime-path fixture-directory
  "../protocol-fixtures/geometry-stream-v1")

(define (read-fixture path)
  (call-with-input-file path
    (lambda (input)
      (let loop ([messages '()])
        (define message (read-geometry-stream-message input))
        (if (eof-object? message)
            (reverse messages)
            (loop (cons message messages)))))))

(define manifest
  (call-with-input-file (build-path fixture-directory "manifest.json")
    read-json))

(define required-context-keys
  '(title frequency_mhz wavelength_m reference_impedance_ohms height_m
          ground wire_defaults discretization))

(define required-wire-keys
  '(id start end diameter_m material coating feed maximum_segment_length_m
       path_marks shake_protected provenance))

(test-case "version 1 viewer fixtures match their manifest"
  (check-equal? (hash-ref manifest 'protocol) geometry-stream-protocol-name)
  (check-equal? (hash-ref manifest 'version) geometry-stream-protocol-version)
  (for ([entry (in-list (hash-ref manifest 'fixtures))])
    (define messages
      (read-fixture (build-path fixture-directory (hash-ref entry 'file))))
    (check-equal?
     (map (lambda (message)
            (symbol->string (geometry-stream-message-type message)))
          messages)
     (hash-ref entry 'types))
    (check-equal?
     (map geometry-stream-message-sequence messages)
     (range (length messages)))
    (for ([message (in-list messages)]
          #:when (eq? 'model.context
                      (geometry-stream-message-type message)))
      (define context (geometry-stream-message-payload message))
      (for ([key (in-list required-context-keys)])
        (check-true (hash-has-key? context key)
                    (format "~a lacks model context key ~a"
                            (hash-ref entry 'file) key))))
    (for ([message (in-list messages)]
          #:when (eq? 'wire.add
                      (geometry-stream-message-type message)))
      (define wire (geometry-stream-message-payload message))
      (for ([key (in-list required-wire-keys)])
        (check-true (hash-has-key? wire key)
                    (format "~a lacks wire key ~a"
                            (hash-ref entry 'file) key))))
    (define ending
      (findf (lambda (message)
               (eq? 'snapshot.end (geometry-stream-message-type message)))
             messages))
    (check-not-false ending)
    (check-equal? (hash-ref (geometry-stream-message-payload ending) 'complete)
                  (hash-ref entry 'complete))))
