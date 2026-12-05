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
  (run-model-shake
   'nec2c
   #:frequency 915
   #:degree 0.01
   #:segment-count-range '(1.0 2.0)
   #:variants 6
   #:seed 314159))

(define trials
  (cons (model-shake-audit-baseline-trial audit)
        (model-shake-audit-variant-trials audit)))

(displayln "\ntrial        gain     return loss     F/B       F/S")
(for ([trial (in-list trials)] [index (in-naturals)])
  (define result (trial-measurements trial))
  (when result
    (printf "~a~a~a~a~a\n"
            (~a (if (zero? index) "baseline" (format "variant ~a" index))
                #:min-width 12)
            (~r (metric-value result 'gain) #:min-width 9 #:precision 4)
            (~r (metric-value result 'return-loss) #:min-width 16 #:precision 4)
            (~r (metric-value result 'front-to-back) #:min-width 10 #:precision 4)
            (~r (metric-value result 'front-to-side) #:min-width 10 #:precision 4))))

(displayln
 (format "\nExact authored model restored: ~a"
         (= (length (model-edges)) 3)))

;; To verify complete repeatability, evaluate this expression after the first
;; run and compare trial measurements and each variant's physical/engine plan:
;;
;; (define repeated
;;   (run-model-shake 'nec2c #:frequency 915 #:degree 0.01
;;                    #:segment-count-range '(1.0 2.0)
;;                    #:variants 6 #:seed 314159))
