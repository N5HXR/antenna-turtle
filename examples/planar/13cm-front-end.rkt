#lang antenna-turtle

(model title "13cm Front End" frequency 2420)

(define option 'highpass)

(define twid 4.6)
(define qlen 21.1) ;;; was 21.1
(define offset 17.5)  ;;; was 17.0

(define res-len (* 1 qlen))
(define res-gap twid)
;(define res-space (* 0.8 twid))
(define res-space (* 0.7 twid))

(define port-gap 0.8)

(define board-length 120)
(define board-width 50)

;; Measured from the back edge to the slot center and from the right edge
;; to the copper short, in the active geometry units.
(define (slotted-ground-plane slot-offset slot-width slot-depth)
  (define back-edge (- (half board-length)))
  (define front-edge (half board-length))
  (define right-edge (- (half board-width)))
  (define left-edge (half board-width))
  (define slot-center (+ back-edge slot-offset))
  (define slot-back (- slot-center (half slot-width)))
  (define slot-front (+ slot-center (half slot-width)))
  (define short-edge (+ right-edge slot-depth))
  (unless (and (positive? slot-width)
               (< back-edge slot-back slot-front front-edge)
               (< 0 slot-depth board-width))
    (error 'slotted-ground-plane "slot must fit inside the board and open only at the right edge"))
  (sheet name ground precedence 20 points
         (list (list back-edge right-edge)
               (list slot-back right-edge)
               (list slot-back short-edge)
               (list slot-front short-edge)
               (list slot-front right-edge)
               (list front-edge right-edge)
               (list front-edge left-edge)
               (list back-edge left-edge))))

(with-scale millimeters
  (with-material copper
    (cuboid material hips size (list board-length board-width 1.6) anchor bottom)

    ;; rectangular ground plane
    (sheet rect size (list board-length board-width))

    ;; ground plane with parallel feed slot.
    ;; (slotted-ground-plane 59 2 47)

    (cond
      [(eq? option 'highpass)
       (move back (half board-length) left (- (half board-width) qlen))]
      [#t
       (move back (half board-length))])

    (move up 1.6)

    ;; feed ramp
    (with-microstrip twid spacing 1.6
      (port name p1)
      (move forward 5)
      (move forward (- qlen 5)))
    (cond
      [(eq? option 'harmonic)
       (from-here
         (move left 12.5)
         (with-microstrip (half twid) spacing 1.6
           (move right 12.5)))]

      [(eq? option 'highpass)
       (from-here
         (with-microstrip (half twid) spacing 1.6
           (move left qlen)
           (terminate-line short)))])

    (with-microstrip twid spacing 1.6
      (move forward qlen))

    ;; tap 1
    (with-microstrip port-gap spacing 1.6 (move forward 2))

    ;; resonator 1
    (move right offset forward (half twid))
    (with-microstrip twid spacing 1.6
      (move left res-len)
      (move forward res-gap forward (half twid))
      (move right res-len))

    ;; resonator 2
    (move forward res-space forward (half twid) left res-len left (half twid))
    (with-microstrip twid spacing 1.6
      (move right res-len)
      (move forward res-gap forward (half twid))
      (move left res-len))

    ;; output ramp
    (move forward (half twid) right  offset)
    (with-microstrip port-gap spacing 1.6 (move forward 2))
    (with-microstrip twid spacing 1.6
      (move forward qlen)
      (move forward 5)
      (port name p2))))

(stanza run-sim! #:run? #f
        (define sweep (simulate engine openems sweep '(1200 4800) profile draft
                                excite 'p1))
        (show-s-parameter-magnitude sweep))
