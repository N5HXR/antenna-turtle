#lang antenna-turtle

(define antenna-style 'monopole)
(define slot-fed? (eq? antenna-style 'slot))
(unless (memq antenna-style '(slot monopole))
  (error 'antenna-style "expected 'slot or 'monopole"))

(model title (if slot-fed?
                 "13cm Filtered Slot-Coupled Antenna"
                 "13cm Filtered Side-Exit Monopole")
       frequency 2420)

(define compact? #t)
(define include-harmonic-stub? #f)

(define thickness 1.6)
(define twid 4.6)
(define qlen 21.1)
(define board-width 50)

(define tap-width 0.8)
(define tap-length 2)
(define tap-offset 17.5)
(define res-gap twid)
(define res-space (* 0.7 twid))
(define filter-output-length (+ qlen 5))

(define antenna-feed-length (if compact? qlen (* 2 qlen)))
(define tuning-stub-length qlen)
(define compact-end-clearance 10)
(define slot-width 1.5)
(define slot-short (+ qlen 1))
(define arm-feed-length (- (* 2 qlen) 2))
(define arm-length (* 0.73 qlen))
(define monopole-length (* 1.04 31))
(define monopole-support-margin 3)

;; Measure forward from the SMA edge, with the input line at left = 0.
;; The board step is at the former filter output connector.
(define filter-length
  (+ (* 2 qlen) (* 2 tap-length) (* 5 (half twid))
     (* 2 res-gap) res-space filter-output-length))
(define output-turn (+ (- filter-length filter-output-length) qlen))
(define slot-center (+ filter-length antenna-feed-length))
(define antenna-board-length
  (if compact? (+ antenna-feed-length tuning-stub-length compact-end-clearance) 120))
(define antenna-end (+ filter-length antenna-board-length))
(define filter-left qlen)
(define filter-right (- filter-left board-width))
(define filter-center (half (+ filter-left filter-right)))
;; The alternating hairpins move the output to the right of the input.
(define filter-output-center (- (+ qlen (half twid)) (* 2 tap-offset)))
(define antenna-center (if compact? filter-center filter-output-center))
(define jog-distance (- antenna-center filter-output-center))
(define antenna-left (+ antenna-center (half board-width)))
(define antenna-right (- antenna-center (half board-width)))

(define (draw-substrate)
  (with-body name substrate material hips anchor origin
    (cond
      [compact?
       (from-here
         (move forward (half antenna-end) left filter-center)
         (cuboid size (list antenna-end board-width thickness) anchor bottom))]
      [else
       (from-here
         (move forward (half filter-length) left filter-center)
         (cuboid size (list filter-length board-width thickness) anchor bottom))
       (from-here
         (move forward (+ filter-length (half antenna-board-length)) left antenna-center)
         (cuboid size (list antenna-board-length board-width thickness) anchor bottom))
       ;; Join the two footprints through their common width for one printable solid.
       (from-here
         (move forward filter-length left (half (+ antenna-left filter-right)))
         (cuboid size (list 2 (- antenna-left filter-right) thickness) anchor bottom))])
    (if slot-fed?
        (from-here
          (move forward slot-center left (- antenna-right (* 1.5 qlen)))
          ;; The underside carries both the ground plane and the dipole arms.
          (cuboid size (list (* 2.5 qlen) (* 3 qlen) thickness) anchor bottom))
        (from-here
          (define extension (+ monopole-length monopole-support-margin))
          (define overlap 1)
          (move forward output-turn left (- filter-right (half (- extension overlap))))
          (cuboid size (list (+ twid (* 2 monopole-support-margin))
                             (+ extension overlap)
                             thickness)
                  anchor bottom)))))

(define (draw-ground)
  (define slot-back (- slot-center (half slot-width)))
  (define slot-front (+ slot-center (half slot-width)))
  (define slot-end (+ antenna-center slot-short))
  (sheet name ground material copper precedence 20 points
         (append
          (list (list 0 filter-right))
          (if compact? '() (list (list filter-length filter-right)
                                 (list filter-length antenna-right)))
          (if slot-fed?
              (list (list slot-back antenna-right)
                    (list slot-back slot-end)
                    (list slot-front slot-end)
                    (list slot-front antenna-right))
              '())
          (list (list antenna-end antenna-right)
                (list antenna-end antenna-left))
          (if compact? '() (list (list filter-length antenna-left)
                                 (list filter-length filter-left)))
          (list (list 0 filter-left)))))

(define (draw-filter)
  ;; port 1 ramp
  (with-microstrip twid spacing thickness
    (port name p1)
    (move forward (* 2 qlen)))
  (when include-harmonic-stub?
    (from-here
      (move back qlen)
      (move left (half twid))
      (with-microstrip (half twid) spacing thickness
        (move left (- qlen twid 0.6))
        (terminate-line short))))
  (with-microstrip tap-width spacing thickness (move forward tap-length))

  (move right tap-offset forward (half twid))
  (with-microstrip twid spacing thickness
    (move left qlen)
    (move forward res-gap forward (half twid))
    (move right qlen))
  (move forward res-space forward (half twid) left qlen left (half twid))
  (with-microstrip twid spacing thickness
    (move right qlen)
    (move forward res-gap forward (half twid))
    (move left qlen))

  (move forward (half twid) right tap-offset)
  (with-microstrip tap-width spacing thickness (move forward tap-length)))

(define (draw-dipole)
  (move right (half board-width))
  (from-here
    (move forward (+ (half slot-width) (half twid)))
    (with-microstrip twid spacing thickness
      (move right arm-feed-length)
      (move forward arm-length)))
  (from-here
    (move back (+ (half slot-width) (half twid)))
    (with-microstrip twid spacing thickness
      (move right arm-feed-length)
      (move back arm-length))))

(with-scale millimeters
  (draw-substrate)
  (draw-ground)
  (with-material copper
    (when slot-fed?
      (from-here
        (move forward slot-center left antenna-center)
        (draw-dipole)))
    (move up thickness)
    (draw-filter)
    (with-microstrip twid spacing thickness
      (cond
        [slot-fed?
         ;; Continuous copper through the former p2 and antenna p1 launches.
         (when compact?
           (move forward qlen)
           (move left jog-distance))
         (move forward (+ (if compact? (- filter-output-length qlen) filter-output-length)
                          antenna-feed-length tuning-stub-length))]
        [else
         (move forward qlen)
         ;; The radiating length begins where the ground ends.
         (move right (+ (- filter-output-center filter-right) monopole-length))]))))

(stanza run-sim! #:run? #f
  (define sweep
    (simulate engine openems sweep '(2000 3000) profile draft excite 'p1))
  (show-return-loss-sweep sweep)
  (show-smith-chart sweep))
