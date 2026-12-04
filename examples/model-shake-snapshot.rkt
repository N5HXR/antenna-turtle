#lang antenna-turtle

(require antenna-turtle/private/model-scene-snapshot)

;; Milestone 2 acceptance exercise. Build a small fed Yagi, capture it, and
;; create a conspicuously translated copy without rebuilding the antenna.
(model title "Model Shaker snapshot acceptance"
       frequency 915
       wire-diameter {3 * millimeters})

(with-scale wavelength
  (with-wire (spread left 0.52))
  (move forward 0.18)
  (with-wire (spread left 0.47 feed center))
  (move forward 0.16)
  (with-wire (spread left 0.43)))

(define authored-model (current-antenna-model))
(define snapshot (capture-model-scene))
(define frozen-model
  (wire-scene-snapshot->antenna-model
   (model-scene-snapshot-ref snapshot 'wires)))

(define displaced-snapshot
  (model-scene-snapshot-update
   snapshot
   'wires
   (lambda (wires)
     (transform-wire-scene-snapshot
      wires
      (lambda (point)
        (point3 (point3-x point)
                (+ (point3-y point) 0.12)
                (+ (point3-z point) 0.04)))))))

(displayln
 (format "Captured ~a vertices and ~a edges."
         (length (antenna-model-vertices frozen-model))
         (length (antenna-model-edges frozen-model))))

;; The first window is the installed displaced clone. The second is the
;; authored model after dynamic restoration.
(call-with-model-scene-snapshot displaced-snapshot show-model)
(show-model)

(displayln
 (format "Exact authored model restored: ~a"
         (eq? authored-model (current-antenna-model))))
