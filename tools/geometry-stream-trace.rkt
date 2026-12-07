#lang racket/base

(require json
         racket/cmdline
         racket/format
         racket/tcp
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

(provide serve-geometry-stream-trace)

(define (display-message message)
  (printf "[~a] ~a\n"
          (~a (geometry-stream-message-sequence message) #:min-width 6)
          (geometry-stream-message-type message))
  (when (eq? (geometry-stream-message-type message) 'hello)
    (printf "         session ~a\n"
            (geometry-stream-message-session message)))
  (when (eq? (geometry-stream-message-type message) 'model.context)
    (define context (geometry-stream-message-payload message))
    (printf "         ~a | ~a MHz | wavelength ~a m | Z0 ~a ohms\n"
            (hash-ref context 'title)
            (hash-ref context 'frequency_mhz)
            (hash-ref context 'wavelength_m)
            (hash-ref context 'reference_impedance_ohms)))
  (case (geometry-stream-message-type message)
    [(wire.add)
     (define wire (geometry-stream-message-payload message))
     (define material (hash-ref wire 'material))
     (define feed (hash-ref wire 'feed))
     (printf "         ~a | diameter ~a m | ~a | marks ~a~a | gen ~a rev ~a\n"
             (hash-ref wire 'id)
             (hash-ref wire 'diameter_m)
             (hash-ref material 'name)
             (hash-ref wire 'path_marks)
             (if (eq? feed 'null)
                 ""
                 (format " | feed ~a" (hash-ref feed 'location)))
             (hash-ref wire 'generation "snapshot")
             (hash-ref wire 'revision "snapshot"))]
    [(scene.clear)
     (define payload (geometry-stream-message-payload message))
     (printf "         scope ~a | gen ~a rev ~a\n"
             (hash-ref payload 'scope)
             (hash-ref payload 'generation)
             (hash-ref payload 'revision))]
    [(scene.reset)
     (define payload (geometry-stream-message-payload message))
     (printf "         generation ~a | revision ~a\n"
             (hash-ref payload 'generation)
             (hash-ref payload 'revision))]
    [(solid.add)
     (define payload (geometry-stream-message-payload message))
     (define mesh (hash-ref payload 'mesh))
     (printf "         ~a | ~a vertices | ~a triangles | ~a surface marks\n"
             (hash-ref payload 'id)
             (length (hash-ref mesh 'vertices_m))
             (length (hash-ref mesh 'triangles))
             (length (hash-ref payload 'surface_marks '())))]
    [(sheet.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a polygons | thickness ~a m\n"
             (hash-ref payload 'id)
             (length (hash-ref payload 'polygons_m))
             (hash-ref payload 'thickness_m))]
    [(port.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | gap ~a m | Z0 ~a ohms\n"
             (hash-ref payload 'id)
             (hash-ref payload 'gap_m)
             (hash-ref payload 'impedance_ohms))]
    [(lumped.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a | R ~a | L ~a | C ~a\n"
             (hash-ref payload 'id)
             (hash-ref payload 'topology)
             (hash-ref payload 'resistance_ohms)
             (hash-ref payload 'inductance_h)
             (hash-ref payload 'capacitance_f))]
    [(source.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a | length ~a m | amplitude ~a\n"
             (hash-ref payload 'id)
             (hash-ref payload 'kind)
             (hash-ref payload 'length_m)
             (hash-ref payload 'amplitude))]
    [(mesh-constraint.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a~a | point ~a m\n"
             (hash-ref payload 'id)
             (hash-ref payload 'kind)
             (if (eq? (hash-ref payload 'plane) 'null)
                 ""
                 (format " ~a" (hash-ref payload 'plane)))
             (hash-ref payload 'point_m))]
    [(network.add)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a~a\n"
             (hash-ref payload 'id)
             (hash-ref payload 'kind)
             (if (hash-has-key? payload 'physical_length_m)
                 (format " | length ~a m"
                         (hash-ref payload 'physical_length_m))
                 ""))]
    [(protocol.diagnostic)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a: ~a (~a)\n"
             (hash-ref payload 'severity)
             (hash-ref payload 'message)
             (hash-ref payload 'provider "no provider"))]
    [(snapshot.end)
     (define payload (geometry-stream-message-payload message))
     (unless (hash-ref payload 'complete)
       (printf "         INCOMPLETE: one or more objects were diagnosed\n"))]
    [(operation.begin operation.end)
     (define payload (geometry-stream-message-payload message))
     (printf "         ~a | ~a\n"
             (hash-ref payload 'id)
             (hash-ref payload 'kind))]
    [else (void)]))

(define (trace-connection input output sessions)
  (let loop ()
    (define message (read-geometry-stream-message input))
    (cond
      [(eof-object? message) (void)]
      [else
       (define session (geometry-stream-message-session message))
       (define sequence (geometry-stream-message-sequence message))
       (define prior (hash-ref sessions session #f))
       (when (and prior (<= sequence prior))
         (eprintf
          "protocol warning: session ~a sequence moved from ~a to ~a\n"
          session prior sequence))
       (hash-set! sessions session sequence)
       (parameterize ([current-output-port output])
         (display-message message))
       (loop)])))

(define (serve-geometry-stream-trace
         #:host [host default-geometry-stream-host]
         #:port [port default-geometry-stream-port]
         #:output [output (current-output-port)])
  (define listener (tcp-listen port 4 #t host))
  (define sessions (make-hash))
  (fprintf output
           "Antenna Turtle geometry trace receiver listening on ~a:~a\n"
           host port)
  (flush-output output)
  (dynamic-wind
    void
    (lambda ()
      (let accept-loop ()
        (define-values (input connection-output) (tcp-accept listener))
        (fprintf output "[connect]\n")
        (flush-output output)
        (with-handlers
            ([exn:fail?
              (lambda (error)
                (fprintf output "[protocol error] ~a\n" (exn-message error)))])
          (trace-connection input output sessions))
        (close-input-port input)
        (close-output-port connection-output)
        (fprintf output "[disconnect]\n")
        (flush-output output)
        (accept-loop)))
    (lambda () (tcp-close listener))))

(module+ main
  (define host default-geometry-stream-host)
  (define port default-geometry-stream-port)
  (command-line
   #:program "geometry-stream-trace"
   #:once-each
   [("--host") value "Listening address (default 127.0.0.1)"
    (set! host value)]
   [("--port") value "Listening TCP port (default 47177)"
    (define parsed (string->number value))
    (unless (and (exact-integer? parsed) (<= 1 parsed 65535))
      (raise-user-error 'geometry-stream-trace "invalid TCP port: ~a" value))
    (set! port parsed)])
  (serve-geometry-stream-trace #:host host #:port port))
