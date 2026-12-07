#lang antenna-turtle

;; M3 acceptance exercise: keep tools/geometry-stream-trace.rkt visible in a
;; second terminal while this file constructs, clears, and rebuilds models.

(define requested-port (getenv "ANTENNA_TURTLE_GEOMETRY_PORT"))
(define stream-port
  (if requested-port
      (or (string->number requested-port)
          (error 'geometry-stream-live-demo
                 "ANTENNA_TURTLE_GEOMETRY_PORT must be numeric"))
      47177))
(geometry-stream-start! "127.0.0.1" stream-port)

(define (pause label)
  (displayln label)
  (displayln "Press Enter to continue.")
  (read-line))

(model title "Live dipole" frequency 146 wire-diameter 2/1000
       wire-material copper)
(mark-wire-path feedline
  (with-wire
    (spread left quarter-wave feed center)))
(pause "A marked, center-fed dipole was streamed incrementally.")

(clear-wires)
(with-wire-coating material ptfe diameter 4/1000
  (mark-wire-path bent-element
    (with-wire
      (move forward 1/4)
      (turn right 55)
      (move forward 1/5))))
(pause "The wire scope was cleared and a coated bent wire was streamed.")

;; Stand in for successive optimizer candidates. Each reset creates a new
;; generation while the producer session and sequence continue.
(for ([candidate '(0.20 0.24 0.28)])
  (reset-model!)
  (model title (format "Candidate ~a m" candidate)
         frequency 146 wire-diameter 1/1000)
  (with-wire (spread left candidate feed center))
  (sleep 0.35))

(pause "Three reset/rebuild candidates were streamed as new generations.")
(geometry-stream-stop!)
