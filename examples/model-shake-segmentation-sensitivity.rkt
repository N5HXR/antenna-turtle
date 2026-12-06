#lang antenna-turtle

;; Compare a comfortably segmented half-wave dipole with the same geometry
;; represented by only a few NEC segments.  Physical movement is disabled so
;; the reports isolate segmentation sensitivity.  Both audits use the same
;; explicit seed, giving them the same sequence of refinement factors.
(model title "Model Shaker segmentation sensitivity"
       frequency 915
       wire-diameter {2 * millimeters})

(define (build-dipole max-length)
  (clear-wires)
  (with-max-length max-length
    (with-wire (spread left half-wave feed center))))

(define (audit-dipole max-length)
  (build-dipole max-length)
  (model-shake
   'nec2c
   #:frequency 915
   #:degree 0
   #:segment-count-range '(1.0 2.0)
   #:variants 12
   #:seed 314159))

(displayln "\nWell-segmented reference")
(define reference (audit-dipole {wavelength / 25}))
(model-shake-report
 reference
 #:metrics '(gain return-loss resistance reactance conductance susceptance))

(displayln "\nDeliberately coarse comparison")
(define coarse (audit-dipole {wavelength / 9}))
(model-shake-report
 coarse
 #:metrics '(gain return-loss resistance reactance conductance susceptance))

;; The report is intentionally the verdict: compare median/range/deviation
;; rather than reducing numerical sensitivity to a pass/fail label.  For a
;; closer interactive look, evaluate either of these after the run:
;;
;; (show-model-shake-comparison reference)
;; (show-model-shake-comparison coarse)
