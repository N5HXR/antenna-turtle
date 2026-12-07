#lang antenna-turtle

;; M5 acceptance exercise: network declarations and NEC-specific geometry.

(define requested-port (getenv "ANTENNA_TURTLE_GEOMETRY_PORT"))
(define stream-port
  (if requested-port
      (or (string->number requested-port)
          (error 'geometry-stream-network-demo
                 "ANTENNA_TURTLE_GEOMETRY_PORT must be numeric"))
      47177))
(geometry-stream-start! "127.0.0.1" stream-port)

(model title "Network geometry stream demo" frequency 14.2 impedance 50)

(define primary (wire-port up name primary gap centimeter))
(move forward meter)
(define secondary (wire-port up name secondary gap centimeter))

(two-port-y name matching-network
            input primary output secondary
            y11 1+0.1i y12 -0.25 y22 0.5-0.1i)

(coax name feedline
      output primary
      impedance 50
      velocity-factor 0.66
      diameter centimeter
      color "dark orange"
      input-gap centimeter
      input-direction up
      feed input
      (move down meter))

(lumped-element forward name wire-load resistance 50 gap centimeter)

(define foam (dielectric name demo-foam er 2.5))
(from-here
  (move right 0.5)
  (cuboid name nec-volume size '(0.3 0.2 0.1)
          material foam anchor bottom))

(displayln "Network and NEC geometry streamed. Press Enter to clear the cuboid.")
(read-line)
(clear-model-cuboids)
(displayln "NEC cuboid scope cleared. Press Enter to stop.")
(read-line)
(geometry-stream-stop!)
