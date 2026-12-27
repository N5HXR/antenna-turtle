#lang antenna-turtle

(model title "13cm Front End" frequency 2420)

(define option 'highpass)

(define twid 4.6)
(define qlen 21.1) ;;; was 21.1
(define dlen (* 0.73 qlen))
(define offset 17.5)  ;;; was 17.0

(define res-len (* 1 qlen))
(define res-gap twid)
;(define res-space (* 0.8 twid))
(define res-space (* 0.7 twid))

(define port-gap 0.8)

(define board-length 120)
(define board-width 50)

(define slot-width 1.5)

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
    (from-here
      (move right (half board-width) right (* 1.5 qlen))
      (move back (half board-length) forward (* 2 qlen))
      (cuboid material hips size (list (* 2.5 qlen) (* 3 qlen) 1.6)))

    ;; ground plane with parallel feed slot.
    (slotted-ground-plane (* 2 qlen) slot-width (+ (half board-width) qlen 1))
    (move up 1.6)
    (move back (half board-length))

    ;; feed ramp
    (with-microstrip twid spacing 1.6
      (port name p1)
      (move forward 5)
      (move forward (- qlen 5))
      (move forward qlen))

    ;; slot tuning stub
    (from-here
      (with-microstrip twid spacing 1.6
        (move forward (+ qlen 0))))

    ;; dipole arm 1
    (from-here
      (move forward (half slot-width) forward (half twid))
      (move right (half board-width))
      (move down 1.6)
      (with-microstrip twid spacing 1.6
        (move right (- (* 2 qlen) 2))
        (move forward dlen)))

    ;; dipole arm 1
    (from-here
      (move back (half slot-width) back (half twid))
      (move right (half board-width))
      (move down 1.6)
      (with-microstrip twid spacing 1.6
        (move right (- (* 2 qlen) 2))
        (move back dlen)))

))

(stanza run-sim! #:run? #f
        (define sweep (simulate engine openems sweep '(2000 3000) profile draft
                                excite 'p1))
        (show-s-parameter-magnitude sweep)
        (show-smith-chart sweep))
