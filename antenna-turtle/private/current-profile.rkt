#lang racket/base

;; Backend-neutral longitudinal current profiles.  OpenEMS reconstructs these
;; samples by integrating surface-current density around a marked conductor;
;; NEC supplies the total axial current of each marked wire segment directly.

(provide
 (struct-out surface-current-sample)
 (struct-out surface-current-profile-result))

;; NET-AXIS-CURRENT is a complex phasor in amperes.  Density statistics are
;; amplitudes in A/m when a backend can provide them; #f means that the solver
;; reports only total wire current.
(struct surface-current-sample
  (coordinate net-axis-current mean-magnitude rms-magnitude maximum-magnitude
              sample-count minimum-sampling-offset maximum-sampling-offset)
  #:transparent)

;; SURFACE retains the historical field name, but may identify either a
;; marked solid surface or a marked NEC wire path.
(struct surface-current-profile-result
  (surface axis frequency-mhz samples)
  #:transparent)
