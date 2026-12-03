#lang antenna-turtle

;; Easy-mode optimizer example: put the search description first, then draw
;; one ordinary candidate with the parameter names bound as local variables.
(model title "Empirical Moxon optimization"
       frequency 146
       wire-diameter {6 * millimeters}
       max-length {wavelength / 50})

(define search
  (optimize
    (#:measure  (nec2c-metrics 146)
     #:optimize front-to-back
     #:require  ([return-loss 12]
                 [gain 5])
     #:effort   standard)

    ([scale      1.0  1.3]
     [wide-share 0.55 0.75]
     [split      0.45 0.75]
     [gap-mm     20   50 #:units 'mm])

    (define wide (* wide-share half-wave))
    (define long (half (- half-wave wide)))
    (define reflector-jog (* split long))
    (define driven-jog (- long reflector-jog))
    (define gap (* gap-mm millimeter))

    (with-scale scale
      (from-here
        (reflect left
          (with-wire
            (move right (half wide))
            (move forward reflector-jog))
          (move forward gap)
          (with-wire
            (move forward driven-jog))))
      (move forward long forward gap)
      (with-wire
        (spread left wide feed center)))))

;; `search` is the complete expert-compatible experiment.  The current model
;; has already been rebuilt with its selected parameter values.
