#lang racket/base

(require rackunit
         racket/list
         racket/tcp
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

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
