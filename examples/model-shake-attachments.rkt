#lang antenna-turtle

;; Milestone 6 acceptance exercise: an intentionally bent, loaded wire. The
;; inline component remains attached to its authored junction while endpoint
;; displacement and midpoint bowing make each realization non-straight.
(model title "Model Shaker attachment acceptance"
       frequency 145
       max-length {wavelength / 30}
       wire-diameter {2 * millimeters})

(with-scale wavelength
  (with-wire
    (move forward 0.22 feed center)
    (lumped-element forward resistance 5 gap 0.005)
    (turn left 8)
    (move forward 0.22)))
(show-model)
(define audit
  (run-model-shake
   'nec2c
   #:frequency 145
   #:degree 0.01
   #:variants 4
   #:seed 314159))

(model-shake-report
 audit #:metrics '(gain realized-gain return-loss resistance reactance))

(define (trial-nec-path trial)
  (define run
    (attachment-value (attachment-ref (trial-measurements trial) 'run)))
  (nec2c-artifacts-input-path (nec2c-run-info-artifacts run)))

(displayln
 (format "Baseline NEC deck: ~a"
         (trial-nec-path (model-shake-audit-baseline-trial audit))))
(displayln
 (format "First shaken NEC deck: ~a"
         (trial-nec-path (first (model-shake-audit-variant-trials audit)))))

;; Each successful trial retains its pattern, run information, diagnostics,
;; power analysis, and generated NEC artifacts as ordinary attachments. The
;; two paths above make the unshaken and bowed GW/LD cards easy to compare.
;; For visual inspection:
;;
;; (show-model-shake audit #:metric 'return-loss)
;; (show-model)
