#lang antenna-turtle

(model title "33cm Yagi - Optimized"
       frequency 915
       wire-diameter {3 * millimeters}
       max-length {wavelength / 50})

(define search
  (optimize
   (#:measure (nec2c-metrics 915)
    #:optimize realized-gain
    #:require ([return-loss 6]
               [front-to-back 15]
               [front-to-side 15]))

   ([refw 0.4 0.7]
    [dips 0.1 0.5]
    [dipw 0.8 1.0]
    [dr1s 0.1 0.4]
    [dr1w 0.8 1.0]
    [dr2s 0.1 0.4]
    [dr2w 0.8 1.0]
    [dr3s 0.1 0.4]
    [dr3w 0.8 1.0])

   (let ((drw refw))
     (with-scale wavelength
       (with-wire (spread left refw))
       (move forward dips)
       (with-wire (spread left {dipw * refw} feed center))
       (move forward dr1s)
       (set! drw (* drw dr1w))
       (with-wire (spread left drw))
       (move forward dr2s)
       (set! drw (* drw dr2w))
       (with-wire (spread left drw))
       (move forward dr3s)
       (set! drw (* drw dr3w))
       (with-wire (spread left drw))))))

(define p (nec2c-radiation-grid))
(define s (nec2c-vswr-sweep 800 1000))

(show-model)
(show-return-loss-sweep s)
(show-radiation-pattern-opengl p)
