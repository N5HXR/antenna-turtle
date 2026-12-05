#lang antenna-turtle

;; Milestone 4 acceptance exercise: a small 915 MHz three-element Yagi. The
;; standard NEC2C measurement is selected by omitting #:measure.
(model title "Model Shaker NEC2C acceptance"
       frequency 915
       max-length {wavelength / 24}
       wire-diameter {3 * millimeters})

(with-scale wavelength
  (with-wire (spread left 0.52))
  (move forward 0.18)
  (with-wire (spread left 0.47 feed center))
  (move forward 0.16)
  (with-wire (spread left 0.43)))

(define audit
  (model-shake
   'nec2c
   #:frequency 915
   #:degree 0.01
   #:segment-count-range '(1.0 2.0)
   #:variants 32
   #:seed 314159))

(model-shake-report
 audit #:metrics '(gain realized-gain return-loss front-to-back front-to-side))

;; Open the gain distribution interactively after running the file. Change
;; the metric to any numeric metric retained by the audit:
;;
;; (show-model-shake audit #:metric 'gain)

(displayln
 (format "\nExact authored model restored: ~a"
         (= (length (model-edges)) 3)))

;; To verify complete repeatability, evaluate this expression after the first
;; run and compare trial measurements and each variant's physical/engine plan:
;;
;; (define repeated
;;   (model-shake 'nec2c #:frequency 915 #:degree 0.01
;;                    #:segment-count-range '(1.0 2.0)
;;                    #:variants 6 #:seed 314159))


(show-model-shake-comparison audit)

;; Individual metric views remain useful when measurements with very different
;; scales share the overview:
;; (show-model-shake audit #:metric 'gain)
