#lang antenna-turtle

;; M4 acceptance exercise: representative physical geometry and annotations.

(define requested-port (getenv "ANTENNA_TURTLE_GEOMETRY_PORT"))
(define stream-port
  (if requested-port
      (or (string->number requested-port)
          (error 'geometry-stream-physical-demo
                 "ANTENNA_TURTLE_GEOMETRY_PORT must be numeric"))
      47177))
(geometry-stream-start! "127.0.0.1" stream-port)

(model title "Physical geometry stream demo"
       frequency 915
       impedance 50)

(define substrate
  (dielectric name demo-substrate er 3.2 loss-tangent 0.004))

(with-scale millimeters
  (with-material substrate
    (cuboid name substrate size '(60 32 1.6) anchor bottom))

  (sheet rect name ground-plane size '(60 32) precedence 20)

  (from-here
    (move up 1.6)
    (with-material copper
      (sheet rect name signal-trace size '(42 3)
             thickness 0.035 mesh-edges metal)))

  (from-here
    (move backward 21 up 0.8)
    (port up name input gap 1.6 size '(3 3)))

  (from-here
    (move forward 21 up 0.8)
    (lumped-element up name termination resistance {50 * ohms}
                    gap 1.6 size '(3 3)))

  (from-here
    (move left 10 up 8)
    (electric-dipole-source up name field-probe
                            length 5 amplitude 1))

  (mesh-point)
  (mesh-plane xy))

(displayln "Physical scene streamed. Press Enter to clear it.")
(read-line)
(clear-bodies)
(displayln "Solid scene and mesh constraints cleared. Press Enter to stop.")
(read-line)
(geometry-stream-stop!)
