#lang racket/base

(require json
         racket/list
         "core.rkt"
         "material.rkt")

(provide
 geometry-stream-protocol-name
 geometry-stream-protocol-version
 default-geometry-stream-host
 default-geometry-stream-port
 (struct-out geometry-stream-message)
 make-geometry-stream-message
 make-geometry-stream-hello
 make-model-context-message
 current-model-context-jsexpr
 geometry-stream-material->jsexpr
 geometry-stream-message->jsexpr
 jsexpr->geometry-stream-message
 write-geometry-stream-message
 read-geometry-stream-message)

(define geometry-stream-protocol-name "antenna-turtle.geometry")
(define geometry-stream-protocol-version 1)
(define default-geometry-stream-host "127.0.0.1")
(define default-geometry-stream-port 47177)

;; A session identifies one Antenna Turtle process. Sequence numbers are
;; monotonically increasing within that session and continue across reconnects.
(struct geometry-stream-message (session sequence type payload) #:transparent)

(define (finite-real? value)
  (and (real? value) (rational? value)))

(define (json-number value)
  (cond
    [(exact-integer? value) value]
    [(finite-real? value) (exact->inexact value)]
    [else
     (raise-argument-error 'geometry-stream "finite-real?" value)]))

(define (json-nullable value convert)
  (if (eq? value #f) 'null (convert value)))

(define (json-name value)
  (cond
    [(symbol? value) (symbol->string value)]
    [(string? value) value]
    [else (format "~a" value)]))

(define (reference-frequency->jsexpr value)
  (cond
    [(eq? value #f) 'null]
    [(broadband-loss-range? value) (broadband-loss-range->jsexpr value)]
    [(symbol? value) (symbol->string value)]
    [else (json-number value)]))

(define (broadband-loss-range->jsexpr range)
  (hasheq
   'lower_frequency_mhz
   (json-nullable (broadband-loss-range-lower-frequency range) json-number)
   'upper_frequency_mhz
   (json-nullable (broadband-loss-range-upper-frequency range) json-number)
   'reference_frequency_mhz
   (reference-frequency->jsexpr
    (broadband-loss-range-reference-frequency range))
   'model_factor
   (json-nullable (broadband-loss-range-model-factor range) json-number)))

(define (loss-value->jsexpr value)
  (cond
    [(broadband-loss-range? value)
     (broadband-loss-range->jsexpr value)]
    [(and (list? value) (andmap relaxation-pole? value))
     (for/list ([pole (in-list value)])
       (hasheq
        'delta_epsilon (json-number (relaxation-pole-delta-epsilon pole))
        'relaxation_time_s
        (json-number (relaxation-pole-relaxation-time pole))))]
    [(finite-real? value) (json-number value)]
    [else (json-name value)]))

(define (material-loss->jsexpr loss)
  (if loss
      (hasheq
       'kind (json-name (material-loss-kind loss))
       'value (loss-value->jsexpr (material-loss-value loss))
       'reference_frequency_mhz
       (reference-frequency->jsexpr
        (material-loss-reference-frequency loss)))
      'null))

(define (geometry-stream-material->jsexpr material)
  (hasheq
   'name (json-name (em-material-name material))
   'kind (json-name (em-material-kind material))
   'relative_permittivity
   (json-nullable (em-material-relative-permittivity material) json-number)
   'relative_permeability
   (json-nullable (em-material-relative-permeability material) json-number)
   'electric_conductivity_s_per_m
   (json-nullable (em-material-electric-conductivity material) json-number)
   'magnetic_conductivity_s_per_m
   (json-nullable (em-material-magnetic-conductivity material) json-number)
   'thickness_m
   (json-nullable (em-material-thickness material) json-number)
   'loss (material-loss->jsexpr (em-material-loss-spec material))))

(define (setting->jsexpr configured effective)
  (hasheq
   'mode (if (eq? configured #f) "automatic" "explicit")
   'configured_m (json-nullable configured json-number)
   'effective_m (json-number effective)))

(define (ground->jsexpr ground)
  (hasheq
   'kind (json-name (ground-spec-kind ground))
   'relative_permittivity
   (json-nullable (ground-spec-relative-permittivity ground) json-number)
   'conductivity_s_per_m
   (json-nullable (ground-spec-conductivity ground) json-number)))

;; This is a full replacement document, not a patch. A receiver can discard
;; its previous model context whenever one of these documents arrives.
(define (current-model-context-jsexpr)
  (hasheq
   'title (json-name (model-title))
   'frequency_mhz (json-number (model-frequency))
   'wavelength_m (json-number (model-wavelength))
   'reference_impedance_ohms (json-number (model-impedance))
   'height_m (json-number (model-height))
   'ground (ground->jsexpr (model-ground))
   'wire_defaults
   (hasheq
    'diameter_m (json-number (model-wire-diameter))
    'material (geometry-stream-material->jsexpr (wire-material)))
   'discretization
   (hasheq
    'maximum_segment_length
    (setting->jsexpr (maximum-segment-length-setting)
                     (maximum-segment-length))
    'maximum_nec2_patch_length
    (setting->jsexpr (maximum-nec2c-patch-length-setting)
                     (maximum-nec2c-patch-length))
    'snap_length
    (setting->jsexpr (snap-length-setting) (snap-length)))))

(define (check-session who session)
  (unless (and (string? session) (positive? (string-length session)))
    (raise-argument-error who "non-empty-string?" session)))

(define (check-sequence who sequence)
  (unless (exact-nonnegative-integer? sequence)
    (raise-argument-error who "exact-nonnegative-integer?" sequence)))

(define (check-type who type)
  (unless (symbol? type)
    (raise-argument-error who "symbol?" type)))

(define (check-payload who payload)
  (unless (hash? payload)
    (raise-argument-error who "hash?" payload)))

(define (make-geometry-stream-message session sequence type [payload (hasheq)])
  (check-session 'make-geometry-stream-message session)
  (check-sequence 'make-geometry-stream-message sequence)
  (check-type 'make-geometry-stream-message type)
  (check-payload 'make-geometry-stream-message payload)
  (geometry-stream-message session sequence type payload))

(define (make-geometry-stream-hello session sequence
                                    #:producer [producer "antenna-turtle"])
  (make-geometry-stream-message
   session sequence 'hello
   (hasheq
    'producer producer
    'coordinate_system "right-handed-xyz"
    'length_unit "metre"
    'angle_unit "degree"
    'capabilities
    (list "model-context" "full-snapshot" "incremental-scene"))))

(define (make-model-context-message session sequence)
  (make-geometry-stream-message
   session sequence 'model.context (current-model-context-jsexpr)))

(define (geometry-stream-message->jsexpr message)
  (unless (geometry-stream-message? message)
    (raise-argument-error
     'geometry-stream-message->jsexpr "geometry-stream-message?" message))
  (hasheq
   'protocol geometry-stream-protocol-name
   'version geometry-stream-protocol-version
   'session (geometry-stream-message-session message)
   'sequence (geometry-stream-message-sequence message)
   'type (symbol->string (geometry-stream-message-type message))
   'payload (geometry-stream-message-payload message)))

(define (required-field who object key predicate description)
  (unless (hash-has-key? object key)
    (raise-arguments-error who "missing required protocol field" "field" key))
  (define value (hash-ref object key))
  (unless (predicate value)
    (raise-arguments-error who "invalid protocol field"
                           "field" key "expected" description "value" value))
  value)

(define (jsexpr->geometry-stream-message object)
  (define who 'jsexpr->geometry-stream-message)
  (unless (hash? object)
    (raise-argument-error who "hash?" object))
  (define protocol
    (required-field who object 'protocol string? "string?"))
  (unless (string=? protocol geometry-stream-protocol-name)
    (raise-arguments-error who "unsupported protocol" "protocol" protocol))
  (define version
    (required-field who object 'version exact-integer? "exact-integer?"))
  (unless (= version geometry-stream-protocol-version)
    (raise-arguments-error who "unsupported protocol version"
                           "version" version
                           "supported" geometry-stream-protocol-version))
  (define session
    (required-field who object 'session
                    (lambda (value)
                      (and (string? value) (positive? (string-length value))))
                    "non-empty-string?"))
  (define sequence
    (required-field who object 'sequence exact-nonnegative-integer?
                    "exact-nonnegative-integer?"))
  (define type
    (required-field who object 'type string? "string?"))
  (define payload
    (required-field who object 'payload hash? "hash?"))
  (make-geometry-stream-message session sequence (string->symbol type) payload))

(define (write-geometry-stream-message message [output (current-output-port)])
  (write-json (geometry-stream-message->jsexpr message) output)
  (newline output)
  (flush-output output)
  (void))

(define (read-geometry-stream-message [input (current-input-port)])
  (define value (read-json input))
  (if (eof-object? value)
      value
      (jsexpr->geometry-stream-message value)))
