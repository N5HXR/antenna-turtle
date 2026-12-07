#lang antenna-turtle

(model title "Live geometry protocol demo"
       frequency 146
       wire-diameter 2/1000
       wire-material copper
       impedance 50)

(with-wire
  (spread left quarter-wave feed center))

(geometry-stream-start!)
(displayln "Geometry snapshot sent. Press Enter to stop streaming.")
(read-line)
(geometry-stream-stop!)
