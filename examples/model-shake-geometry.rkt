#lang antenna-turtle

(require antenna-turtle/private/model-scene-snapshot
         antenna-turtle/private/model-shake-geometry)

;; Milestone 3 acceptance exercise. The driven element is treated as a rigid,
;; protected assembly while the reflector and director may move.
(model title "Model Shaker physical-geometry acceptance"
       frequency 915
       wire-diameter {3 * millimeters})

(with-scale wavelength
  (with-wire (spread left 0.52))
  (move forward 0.18)
  (without-shaking
    (with-wire (spread left 0.47 feed center)))
  (move forward 0.16)
  (with-wire (spread left 0.43)))

(define authored-model (current-antenna-model))
(define snapshot (capture-model-scene))
(define wires (model-scene-snapshot-ref snapshot 'wires))

(define exaggerated-plan
  (make-physical-shake-plan wires 314159 1 0.15 #f))
(define realistic-plan
  (make-physical-shake-plan wires 314159 1 0.01 #f))

(define (scene-for plan)
  (model-scene-snapshot-update
   snapshot 'wires
   (lambda (_wires) (apply-physical-shake-plan wires plan))))

(define (fixed-vertex-ids plan)
  (for/list ([entry (in-list
                     (model-shake-physical-plan-vertex-offsets plan))]
             #:when (model-shake-vertex-offset-fixed-reason entry))
    (model-shake-vertex-offset-vertex-id entry)))

(displayln
 (format "Protected/fixed vertex IDs: ~a"
         (fixed-vertex-ids exaggerated-plan)))
(displayln "Opening exaggerated 15% realization...")
(call-with-model-scene-snapshot (scene-for exaggerated-plan) show-model)
(displayln "Opening realistic 1% realization...")
(call-with-model-scene-snapshot (scene-for realistic-plan) show-model)
(displayln "Opening restored authored model...")
(show-model)
(displayln
 (format "Exact authored model restored: ~a"
         (eq? authored-model (current-antenna-model))))
