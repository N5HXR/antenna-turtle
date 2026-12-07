#lang antenna-turtle

;; M6 external-viewer handoff exercise. Streaming starts automatically; this
;; model deliberately contains no stream API calls or required environment.

(model title "Environment-enabled live geometry"
       frequency 146
       impedance 50
       wire-diameter 2/1000
       wire-material copper)

(with-wire
  (spread left quarter-wave feed center))

(move backward 1/8)
(turn left 90)
(with-wire
  (spread left 1/10))

(displayln "Model complete. Press Enter to let a reconnected viewer recover it.")
(read-line)
