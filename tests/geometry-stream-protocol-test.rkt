#lang racket/base

(require rackunit
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

(test-case "protocol messages make a newline-delimited JSON round trip"
  (define original
    (make-geometry-stream-hello "test-session" 17 #:producer "test-suite"))
  (define output (open-output-bytes))
  (write-geometry-stream-message original output)
  (define encoded (get-output-bytes output))
  (check-equal? (bytes-ref encoded (sub1 (bytes-length encoded))) 10)
  (check-equal?
   (read-geometry-stream-message (open-input-bytes encoded))
   original))

(test-case "model context reports every model declaration and derived value"
  (reset-model!)
  (model title "Protocol test"
         frequency 146
         max-length 1/50
         snaplen 0
         nec2-patch-length 1/10
         wire-diameter 3/1000
         wire-material copper
         impedance 75
         ground (real 10 1/100)
         height 2)
  (define context (current-model-context-jsexpr))
  (check-equal? (hash-ref context 'title) "Protocol test")
  (check-equal? (hash-ref context 'frequency_mhz) 146)
  (check-= (hash-ref context 'wavelength_m) (/ 299792458.0 146000000.0) 1e-12)
  (check-equal? (hash-ref context 'reference_impedance_ohms) 75)
  (check-equal? (hash-ref context 'height_m) 2)
  (define ground (hash-ref context 'ground))
  (check-equal? (hash-ref ground 'kind) "real")
  (check-equal? (hash-ref ground 'relative_permittivity) 10)
  (check-equal? (hash-ref ground 'conductivity_s_per_m) 0.01)
  (define wire (hash-ref context 'wire_defaults))
  (check-equal? (hash-ref wire 'diameter_m) 0.003)
  (check-equal? (hash-ref (hash-ref wire 'material) 'name) "copper")
  (define discretization (hash-ref context 'discretization))
  (define segment (hash-ref discretization 'maximum_segment_length))
  (check-equal? (hash-ref segment 'mode) "explicit")
  (check-equal? (hash-ref segment 'configured_m) 0.02)
  (check-equal? (hash-ref segment 'effective_m) 0.02)
  (define snap (hash-ref discretization 'snap_length))
  (check-equal? (hash-ref snap 'mode) "explicit")
  (check-equal? (hash-ref snap 'configured_m) 0)
  (check-equal? (hash-ref snap 'effective_m) 0))

(test-case "automatic model settings retain configured/effective distinction"
  (reset-model!)
  (define context (current-model-context-jsexpr))
  (define discretization (hash-ref context 'discretization))
  (for ([name (in-list '(maximum_segment_length
                         maximum_nec2_patch_length
                         snap_length))])
    (define setting (hash-ref discretization name))
    (check-equal? (hash-ref setting 'mode) "automatic")
    (check-equal? (hash-ref setting 'configured_m) 'null)
    (check-true (positive? (hash-ref setting 'effective_m)))))

(test-case "decoder rejects another protocol version"
  (define object
    (geometry-stream-message->jsexpr
     (make-geometry-stream-message "test" 0 'hello)))
  (check-exn
   #rx"unsupported protocol version"
   (lambda ()
     (jsexpr->geometry-stream-message
      (hash-set object 'version (add1 geometry-stream-protocol-version))))))
