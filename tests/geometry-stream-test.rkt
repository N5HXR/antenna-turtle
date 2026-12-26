#lang racket/base

(require rackunit
         racket/list
         racket/tcp
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/geometry-stream-protocol.rkt"
         "../antenna-turtle/private/model-scene-snapshot.rkt")

(define unsupported-provider-active? (box #f))
(register-model-scene-provider!
 (model-scene-provider
  'geometry-stream-test-unsupported
  (lambda () (unbox unsupported-provider-active?))
  (lambda () 'opaque-test-state)
  (lambda (_state thunk) (thunk))
  #t))

(define (listener-port listener)
  (define-values (_local-host local-port _remote-host _remote-port)
    (tcp-addresses listener #t))
  local-port)

(define (accept/timeout listener [seconds 4])
  (define result (make-channel))
  (define worker
    (thread
     (lambda ()
       (define-values (input output) (tcp-accept listener))
       (channel-put result (cons input output)))))
  (define accepted (sync/timeout seconds result))
  (unless accepted
    (kill-thread worker)
    (fail-check "timed out waiting for geometry-stream connection"))
  accepted)

(define (read-through-snapshot input)
  (let loop ([messages '()])
    (define message (read-geometry-stream-message input))
    (when (eof-object? message)
      (fail-check "geometry stream disconnected before snapshot.end"))
    (define updated (cons message messages))
    (if (eq? (geometry-stream-message-type message) 'snapshot.end)
        (reverse updated)
        (loop updated))))

(define (message-of-type messages type)
  (findf (lambda (message)
           (eq? type (geometry-stream-message-type message)))
         messages))

(define (messages-of-type messages type)
  (filter (lambda (message)
            (eq? type (geometry-stream-message-type message)))
          messages))

(define (read-message/timeout input [seconds 4])
  (define result (make-channel))
  (define worker
    (thread
     (lambda ()
       (channel-put result (read-geometry-stream-message input)))))
  (define message (sync/timeout seconds result))
  (unless message
    (kill-thread worker)
    (fail-check "timed out waiting for geometry-stream message"))
  message)

(define (read-through-type input type)
  (let loop ([messages '()])
    (define message (read-message/timeout input))
    (define updated (cons message messages))
    (if (eq? type (geometry-stream-message-type message))
        (reverse updated)
        (loop updated))))

(test-case "start is nonblocking when no viewer is available"
  (reset-model!)
  (define started (current-inexact-milliseconds))
  (geometry-stream-start! "127.0.0.1" 1 #:retry-seconds 0.05)
  (check-true (geometry-stream-enabled?))
  (check-true (< (- (current-inexact-milliseconds) started) 250))
  (check-true (hash-ref (geometry-stream-status) 'enabled))
  (geometry-stream-stop!)
  (check-false (geometry-stream-enabled?))
  (check-equal? (hash-ref (geometry-stream-status) 'state) 'stopped))

(test-case "automatic startup is configurable and may be disabled"
  (geometry-stream-stop!)
  (parameterize
      ([current-environment-variables
        (environment-variables-copy (current-environment-variables))])
    (define environment (current-environment-variables))
    (environment-variables-set!
     environment #"ANTENNA_TURTLE_GEOMETRY_STREAM" #f)
    (environment-variables-set!
     environment #"ANTENNA_TURTLE_GEOMETRY_HOST" #f)
    (environment-variables-set!
     environment #"ANTENNA_TURTLE_GEOMETRY_PORT" #f)
    (check-true (geometry-stream-start-from-environment!))
    (check-equal? (hash-ref (geometry-stream-status) 'host) "127.0.0.1")
    (check-equal? (hash-ref (geometry-stream-status) 'port) 47177)
    (geometry-stream-stop!)
    (putenv "ANTENNA_TURTLE_GEOMETRY_STREAM" "0")
    (check-false (geometry-stream-start-from-environment!))
    (check-false (geometry-stream-enabled?))
    (putenv "ANTENNA_TURTLE_GEOMETRY_STREAM" "yes")
    (putenv "ANTENNA_TURTLE_GEOMETRY_HOST" "127.0.0.1")
    (putenv "ANTENNA_TURTLE_GEOMETRY_PORT" "1")
    (check-true (geometry-stream-start-from-environment!))
    (check-equal? (hash-ref (geometry-stream-status) 'host) "127.0.0.1")
    (check-equal? (hash-ref (geometry-stream-status) 'port) 1)
    (geometry-stream-stop!)))

(test-case "connection and reconnect receive authoritative wire snapshots"
  (reset-model!)
  (model title "M2 wire snapshot" frequency 146 wire-diameter 2/1000)
  (with-wire (move forward 1 feed center))
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (dynamic-wind
    (lambda ()
      (geometry-stream-start!
       "127.0.0.1" (listener-port listener) #:retry-seconds 0.05))
    (lambda ()
      (define first-connection (accept/timeout listener))
      (define first-input (car first-connection))
      (define first-output (cdr first-connection))
      (define first-messages (read-through-snapshot first-input))
      (check-equal? (map geometry-stream-message-type first-messages)
                    '(hello snapshot.begin model.context wire.add snapshot.end))
      (define first-hello (first first-messages))
      (define first-session (geometry-stream-message-session first-hello))
      (define first-last-sequence
        (geometry-stream-message-sequence (last first-messages)))
      (define context
        (geometry-stream-message-payload
         (message-of-type first-messages 'model.context)))
      (check-equal? (hash-ref context 'title) "M2 wire snapshot")
      (define wire
        (geometry-stream-message-payload
         (message-of-type first-messages 'wire.add)))
      (check-equal? (hash-ref wire 'id) "wire:1")
      (check-equal? (hash-ref wire 'diameter_m) 0.002)
      (check-equal? (hash-ref (hash-ref wire 'feed) 'location) "center")
      (close-input-port first-input)
      (close-output-port first-output)

      ;; The heartbeat detects the closed viewer. Reconnection must retain the
      ;; producer session and continue sequence numbering, then send a complete
      ;; replacement snapshot without any modeling-thread intervention.
      (define second-connection (accept/timeout listener))
      (define second-input (car second-connection))
      (define second-output (cdr second-connection))
      (define second-messages (read-through-snapshot second-input))
      (check-equal? (geometry-stream-message-session (first second-messages))
                    first-session)
      (check-true
       (> (geometry-stream-message-sequence (first second-messages))
          first-last-sequence))
      (check-not-false (message-of-type second-messages 'wire.add))
      (close-input-port second-input)
      (close-output-port second-output))
    (lambda ()
      (geometry-stream-stop!)
      (tcp-close listener))))

(test-case "live wire lifecycle carries metadata, narrative, and generations"
  (reset-model!)
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (dynamic-wind
    (lambda ()
      (geometry-stream-start!
       "127.0.0.1" (listener-port listener) #:retry-seconds 0.05))
    (lambda ()
      (define connection (accept/timeout listener))
      (define input (car connection))
      (define output (cdr connection))
      (read-through-snapshot input)

      (wire-material copper)
      (wire-diameter (* 2 millimeters))
      (with-wire-coating material ptfe diameter (* 4 millimeters)
        (mark-wire-path feedline
          (with-wire
            (move forward 1 feed center)
            (turn-z 35)
            (move forward 1/2))))
      (define live-messages (read-through-type input 'wire.add))
      (check-not-false (message-of-type live-messages 'operation.begin))
      (check-not-false (message-of-type live-messages 'turtle.move))
      (check-not-false (message-of-type live-messages 'operation.end))
      (define wire-message (message-of-type live-messages 'wire.add))
      (define wire (geometry-stream-message-payload wire-message))
      (check-equal? (hash-ref wire 'diameter_m) 0.002)
      (check-equal? (hash-ref (hash-ref wire 'material) 'name) "copper")
      (check-equal? (hash-ref (hash-ref wire 'coating) 'outside_diameter_m)
                    0.004)
      (check-equal? (hash-ref (hash-ref wire 'feed) 'location) "center")
      (check-equal? (hash-ref wire 'path_marks) '("feedline"))
      (check-equal? (hash-ref wire 'generation) 0)
      (check-equal? (hash-ref wire 'revision) 1)

      (clear-wires)
      (define clear-message
        (last (read-through-type input 'scene.clear)))
      (check-equal? (hash-ref (geometry-stream-message-payload clear-message)
                              'scope)
                    "wires")

      (reset-model!)
      (define reset-messages (read-through-type input 'model.context))
      (define reset-message (message-of-type reset-messages 'scene.reset))
      (check-not-false reset-message)
      (check-equal?
       (hash-ref (geometry-stream-message-payload reset-message) 'generation)
       1)

      ;; An optimizer-style next candidate rebuild continues in the new
      ;; generation without restarting the producer session.
      (with-wire (move forward 1/4))
      (define rebuilt (last (read-through-type input 'wire.add)))
      (check-equal?
       (hash-ref (geometry-stream-message-payload rebuilt) 'generation)
       1)
      (close-input-port input)
      (close-output-port output))
    (lambda ()
      (geometry-stream-stop!)
      (tcp-close listener))))

(test-case "solid geometry, annotations, and mesh constraints stream live"
  (reset-model!)
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (dynamic-wind
    (lambda ()
      (geometry-stream-start!
       "127.0.0.1" (listener-port listener) #:retry-seconds 0.05))
    (lambda ()
      (define connection (accept/timeout listener))
      (define input (car connection))
      (define output (cdr connection))
      (read-through-snapshot input)

      (with-body name block form surface anchor center
        (mark-surface exterior
          (cuboid size '(1 2 3))))
      (define solid-message (last (read-through-type input 'solid.add)))
      (define solid (geometry-stream-message-payload solid-message))
      (check-equal? (hash-ref solid 'id) "solid:block")
      (check-equal? (hash-ref (hash-ref solid 'material) 'kind) "pec")
      (check-true (pair? (hash-ref (hash-ref solid 'mesh) 'vertices_m)))
      (check-true (pair? (hash-ref (hash-ref solid 'mesh) 'triangles)))
      (check-equal? (hash-ref (first (hash-ref solid 'surface_marks)) 'name)
                    "exterior")

      (sheet rect name ground-plane size '(2 2))
      (define sheet-message (last (read-through-type input 'sheet.add)))
      (define sheet-payload
        (geometry-stream-message-payload sheet-message))
      (check-equal? (hash-ref sheet-payload 'id) "sheet:ground-plane")
      (check-equal? (length (hash-ref sheet-payload 'points_m)) 4)

      (port up name input gap 0.1 size '(0.2 0.3))
      (define port-payload
        (geometry-stream-message-payload
         (last (read-through-type input 'port.add))))
      (check-equal? (hash-ref port-payload 'gap_m) 0.1)
      (check-equal? (hash-ref port-payload 'direction) '(0 0 1))

      (check-false (hash-has-key? port-payload 'kind))
      (from-here
        (with-scale millimeters
          (move up 1.6)
          (with-microstrip 4.5 spacing 1.6
            (move forward 20)
            (port name launch length 7))))
      (define microstrip-messages (read-through-type input 'port.add))
      (define microstrip-payload
        (geometry-stream-message-payload (last microstrip-messages)))
      (check-equal? (hash-ref microstrip-payload 'kind) "microstrip")
      (check-= (first (hash-ref microstrip-payload 'feed_center_m)) 0.020 1e-12)
      (check-= (first (hash-ref microstrip-payload 'center_m)) 0.013 1e-12)
      (check-= (hash-ref microstrip-payload 'reference_offset_m) 0.007 1e-12)
      (check-= (first (hash-ref microstrip-payload 'transverse_u)) -1 1e-12)
      (check-equal? (hash-ref microstrip-payload 'signal_sheet_id)
                    (hash-ref (geometry-stream-message-payload
                               (message-of-type microstrip-messages 'sheet.add))
                              'id))

      (lumped-element forward name load resistance 50
                      gap 0.1 size '(0.2 0.3))
      (define lumped-payload
        (geometry-stream-message-payload
         (last (read-through-type input 'lumped.add))))
      (check-equal? (hash-ref lumped-payload 'resistance_ohms) 50)
      (check-equal? (hash-ref lumped-payload 'topology) "parallel")

      (electric-dipole-source left name field-source
                              length 0.25 amplitude 2)
      (define source-payload
        (geometry-stream-message-payload
         (last (read-through-type input 'source.add))))
      (check-equal? (hash-ref source-payload 'kind) "electric-dipole")
      (check-equal? (hash-ref source-payload 'length_m) 0.25)

      (mesh-point)
      (define point-constraint
        (geometry-stream-message-payload
         (last (read-through-type input 'mesh-constraint.add))))
      (check-equal? (hash-ref point-constraint 'kind) "point")
      (mesh-plane xy)
      (define plane-constraint
        (geometry-stream-message-payload
         (last (read-through-type input 'mesh-constraint.add))))
      (check-equal? (hash-ref plane-constraint 'plane) "xy")
      (check-equal? (hash-ref plane-constraint 'normal) '(0 0 1))

      ;; Reconnection proves that the immutable recovery image includes the
      ;; physical scene, not merely the live incremental path.
      (close-input-port input)
      (close-output-port output)
      (define reconnected (accept/timeout listener))
      (define second-input (car reconnected))
      (define second-output (cdr reconnected))
      (define replacement (read-through-snapshot second-input))
      (for ([type '(solid.add sheet.add port.add lumped.add source.add)])
        (check-not-false (message-of-type replacement type)))
      (define reconnected-microstrip
        (for/first ([message (in-list (messages-of-type replacement 'port.add))]
                    #:when (equal? (hash-ref (geometry-stream-message-payload message)
                                             'kind #f)
                                   "microstrip"))
          (geometry-stream-message-payload message)))
      (check-not-false reconnected-microstrip)
      (for ([key '(feed_center_m center_m reference_offset_m signal_sheet_id)])
        (check-equal? (hash-ref reconnected-microstrip key)
                      (hash-ref microstrip-payload key)))
      (check-equal?
       (length (filter (lambda (message)
                         (eq? 'mesh-constraint.add
                              (geometry-stream-message-type message)))
                       replacement))
       2)

      (clear-bodies)
      (define solid-clear
        (geometry-stream-message-payload
         (last (read-through-type second-input 'scene.clear))))
      (check-equal? (hash-ref solid-clear 'scope) "solids")
      (define mesh-clear
        (geometry-stream-message-payload
         (last (read-through-type second-input 'scene.clear))))
      (check-equal? (hash-ref mesh-clear 'scope) "mesh-constraints")
      (close-input-port second-input)
      (close-output-port second-output))
    (lambda ()
      (geometry-stream-stop!)
      (tcp-close listener))))

(test-case "remaining model objects are represented or diagnosed"
  (reset-model!)
  (define first-port
    (add-wire-port-declaration 'forward #:name 'first #:gap 0.01))
  (move forward 0.1)
  (define second-port
    (add-wire-port-declaration 'forward #:name 'second #:gap 0.01))
  (move forward 0.1)
  (define coax-output
    (add-wire-port-declaration 'forward #:name 'coax-output #:gap 0.01))
  (add-transmission-line-declaration
   #:name 'feedline #:input first-port #:output second-port
   #:impedance 75 #:physical-length 0.4 #:velocity-factor 0.8)
  (add-y-network-declaration
   #:name 'matching-network #:input first-port #:output second-port
   #:y11 1+2i #:y12 -1/10 #:y22 3-4i)
  (call-with-coax-declaration
   (lambda () (move left 0.2))
   #:name 'test-coax #:output coax-output
   #:impedance 50 #:velocity-factor 0.66 #:diameter 0.004
   #:input-gap 0.01)
  (add-lumped-element-declaration
   'forward #:name 'wire-load #:resistance 50 #:gap 0.01)
  (define foam (dielectric name stream-foam er 2.5))
  (add-model-cuboid 'nec-volume foam '(0.2 0.3 0.4))
  (set-box! unsupported-provider-active? #t)
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (dynamic-wind
    (lambda ()
      (geometry-stream-start!
       "127.0.0.1" (listener-port listener) #:retry-seconds 0.05))
    (lambda ()
      (define connection (accept/timeout listener))
      (define input (car connection))
      (define output (cdr connection))
      (define snapshot (read-through-snapshot input))
      (define networks (messages-of-type snapshot 'network.add))
      (check-equal? (length networks) 9)
      (check-equal?
       (sort (map (lambda (message)
                    (hash-ref (geometry-stream-message-payload message) 'kind))
                  networks)
             string<?)
       '("coax" "transmission-line" "transmission-line"
         "wire-lumped-element" "wire-port" "wire-port" "wire-port"
         "wire-port" "y-network"))
      (define cuboid
        (findf (lambda (message)
                 (equal? "nec2c-analytic-cuboid"
                         (hash-ref (geometry-stream-message-payload message)
                                   'representation #f)))
               (messages-of-type snapshot 'solid.add)))
      (check-not-false cuboid)
      (check-equal?
       (length (hash-ref (hash-ref (geometry-stream-message-payload cuboid)
                                  'mesh)
                         'triangles))
       12)
      (define diagnostic (message-of-type snapshot 'protocol.diagnostic))
      (check-equal?
       (hash-ref (geometry-stream-message-payload diagnostic) 'provider)
       "geometry-stream-test-unsupported")
      (check-false
       (hash-ref (geometry-stream-message-payload
                  (message-of-type snapshot 'snapshot.end))
                 'complete))

      ;; The same object families also arrive incrementally after connection.
      (move forward 0.1)
      (add-wire-port-declaration 'forward #:name 'live-port #:gap 0.01)
      (define live-network
        (geometry-stream-message-payload
         (last (read-through-type input 'network.add))))
      (check-equal? (hash-ref live-network 'kind) "wire-port")
      (add-model-cuboid 'live-nec-volume foam '(0.1 0.1 0.1))
      (define live-cuboid
        (geometry-stream-message-payload
         (last (read-through-type input 'solid.add))))
      (check-equal? (hash-ref live-cuboid 'representation)
                    "nec2c-analytic-cuboid")
      (clear-model-cuboids)
      (define cuboid-clear
        (geometry-stream-message-payload
         (last (read-through-type input 'scene.clear))))
      (check-equal? (hash-ref cuboid-clear 'scope) "nec2c-cuboids")
      (close-input-port input)
      (close-output-port output))
    (lambda ()
      (set-box! unsupported-provider-active? #f)
      (geometry-stream-stop!)
      (tcp-close listener))))
