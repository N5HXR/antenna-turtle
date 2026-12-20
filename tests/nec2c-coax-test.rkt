#lang racket

(require rackunit
         racket/string
         (only-in plot/no-gui plot3d-bitmap)
         "../antenna-turtle/main.rkt"
         (only-in "../antenna-turtle/private/export-nec2c.rkt"
                  write-nec2c-deck)
         "../antenna-turtle/private/model-scene-snapshot.rkt"
         "../antenna-turtle/private/model-shake-geometry.rkt"
         (only-in "../antenna-turtle/private/view.rkt"
                  model->plot-renderers))

(define (deck-text #:dielectric-resource [resource #f])
  (define output (open-output-string))
  (write-nec2c-deck output #:dielectric-resource resource)
  (get-output-string output))

(define (deck-lines prefix text)
  (filter (lambda (line) (string-prefix? line prefix))
          (string-split text "\n")))

(define (build-coax-fed-dipole)
  (reset-model!)
  (model title "Coax-fed test dipole"
         frequency 14.2
         max-length 0.2
         wire-diameter 0.002
         ground perfect)
  (move up 5)
  (from-here
    (move forward 0.025)
    (with-wire (move forward 1)))
  (from-here
    (move back 0.025)
    (with-wire (move back 1)))
  (define antenna-port
    (wire-port forward name antenna-feed gap 0.05 diameter 0.002))
  (coax name feedline
        output antenna-port
        impedance 50
        velocity-factor 0.66
        diameter 0.0103
        color "dark orange"
        input-gap 0.0254
        input-direction forward
        feed input
    (move down 1)))

(define (build-catalog-coax-fed-dipole)
  (reset-model!)
  (model title "Catalog coax-fed test dipole"
         frequency 14.2
         max-length 0.2
         wire-diameter 0.002
         ground perfect)
  (move up 5)
  (from-here
    (move forward 0.025)
    (with-wire (move forward 1)))
  (from-here
    (move back 0.025)
    (with-wire (move back 1)))
  ;; With exactly one port at the turtle, `coax` can infer its output.
  (wire-port forward name antenna-feed gap 0.05 diameter 0.002)
  (coax type RG58
    (move down 1)))

(define (build-cascaded-coax-fed-dipole)
  (reset-model!)
  (model title "Cascaded coax-fed test dipole"
         frequency 14.2
         max-length 0.2
         wire-diameter 0.002
         ground perfect)
  (move up 5)
  (from-here
    (move forward 0.025)
    (with-wire (move forward 1)))
  (from-here
    (move back 0.025)
    (with-wire (move back 1)))
  (wire-port antenna-feed forward gap 0.05 diameter 0.002)
  ;; The coax name itself resolves to its generated input terminal, so the
  ;; outer 50-ohm feedline can end at `matching-stub`.
  (coax name matching-stub type rg6 output antenna-feed feed none
    (move down 1))
  (coax name feedline type rg58 output matching-stub
    (move down 1)))

(define (build-shieldless-coax-fed-dipole)
  (reset-model!)
  (model title "Shieldless coax-fed test dipole"
         frequency 14.2
         max-length 0.2
         wire-diameter 0.002
         ground perfect)
  (move up 5)
  (from-here
    (move forward 0.025)
    (with-wire (move forward 1)))
  (from-here
    (move back 0.025)
    (with-wire (move back 1)))
  (wire-port antenna-feed forward gap 0.05 diameter 0.002)
  (coax name ideal-rg6 type rg6 output antenna-feed shield none
    (move down 1)
    (move left 1)))

;; The shield exterior starts at the negative terminal of the output port.
;; It is intentionally the cold radiating element here; no separate wire is
;; attached to that terminal.
(define (build-vertical-coax-dipole)
  (reset-model!)
  (model title "Vertical coaxial dipole"
         frequency 14.2
         max-length 0.2
         wire-diameter 0.002
         ground perfect)
  (move up 5)
  (wire-port up name feedpoint gap 0.05 diameter 0.002)
  (from-here
    (move up 0.025)
    (with-wire (move up 1)))
  (coax type rg58 output feedpoint
    (move down 1)))

(test-case "coax creates a visible shield, two one-segment ports, and a TL card"
  (build-coax-fed-dipole)
  (check-equal? (length (model-wire-ports)) 2)
  (check-equal? (length (model-wire-transmission-lines)) 1)
  (check-equal? (length (model-wire-coaxes)) 1)
  (check-equal?
   (wire-coax-declaration-color (first (model-wire-coaxes)))
   "dark orange")
  (check-equal? (length (model-edges)) 5)
  (define text (deck-text))
  (check-true (string-contains? text "GW 3 1 "))
  (check-true (string-contains? text "GW 5 1 "))
  (check-equal?
   (deck-lines "TL " text)
   '("TL 5 1 3 1 50.000000000000 1.515151515152 0 0 0 0"))
  (check-true (string-contains? text "EX 0 5 1 0 1.000000000000 0.000000000000")))

(test-case "coax shield may be the cold element of a coaxial dipole"
  (build-vertical-coax-dipole)
  ;; Export succeeds: the shield route is a legitimate output-negative
  ;; conductor even though no separate wire continues from that terminal.
  (define text (deck-text))
  (check-equal? (length (deck-lines "TL " text)) 1)
  (check-equal? (length (deck-lines "EX " text)) 1))

(test-case "show-model renderers include port polarity markers"
  (build-coax-fed-dipole)
  (define renderers (model->plot-renderers))
  ;; Five conductor edges, one feed marker, and two polarity renderers that
  ;; each contain both port terminals.
  (check-equal? (length renderers) 8)
  (check-not-false (plot3d-bitmap renderers #:width 240 #:height 180)))

(test-case "coax feed is measured at the generated input port"
  (build-coax-fed-dipole)
  (define feeds (filter wire-edge-feed? (model-edges)))
  (check-equal? (length feeds) 1)
  (check-equal? (wire-edge-feed-name (car feeds)) "feedline")
  (check-equal? (wire-edge-feed-location (car feeds)) 'center))

(test-case "programmatic port names and phased coax inputs support arrays"
  (reset-model!)
  (model title "Programmatic phased coax array"
         frequency 146
         max-length 0.1
         wire-diameter 0.002)
  (for ([index (in-range 2)])
    (define port-name (format "antenna-~a" index))
    (define antenna-port
      (with-wire
        (spread left 1 port (port-name gap 0.05 anchor center))))
    (coax name (format "coax-~a" index)
          type rg58
          output antenna-port
          feed (input 1.0 (* index 90))
      (move down (+ 1 index)))
    (move forward 2))
  (check-equal?
   (map wire-port-declaration-name (model-wire-ports))
   '("antenna-0" coax-0-input "antenna-1" coax-1-input))
  (define feeds (filter wire-edge-feed? (model-edges)))
  (check-equal? (map wire-edge-feed-name feeds) '("coax-0" "coax-1"))
  (check-equal? (map wire-edge-feed-amplitude feeds) '(1.0 1.0))
  (check-equal? (map wire-edge-feed-phase feeds) '(0 90)))

(test-case "catalog coax supplies RG-58 defaults and finds the local output port"
  (build-catalog-coax-fed-dipole)
  (define coax (first (model-wire-coaxes)))
  (define line (wire-coax-declaration-line coax))
  (check-equal? (wire-transmission-line-impedance line) 50)
  (check-equal? (wire-transmission-line-velocity-factor line) .66)
  (check-equal? (wire-coax-declaration-color coax) "purple")
  (check-equal? (wire-coax-declaration-diameter coax) (* .195 inch)))

(test-case "coax sections cascade through a passive generated input port"
  (build-cascaded-coax-fed-dipole)
  (check-equal? (length (model-wire-transmission-lines)) 2)
  (define lines (model-wire-transmission-lines))
  (check-equal? (wire-transmission-line-impedance (first lines)) 75)
  (check-equal? (wire-transmission-line-velocity-factor (first lines)) .82)
  (define feeds (filter wire-edge-feed? (model-edges)))
  (check-equal? (length feeds) 1)
  (check-equal? (wire-edge-feed-name (car feeds)) "feedline")
  (define text (deck-text))
  (check-equal? (length (deck-lines "TL " text)) 2)
  (check-equal? (length (deck-lines "EX " text)) 1))

(test-case "shield none traces a TL route without a radiating shield wire"
  (build-shieldless-coax-fed-dipole)
  (define coax (first (model-wire-coaxes)))
  (check-equal? (wire-coax-declaration-shield-edges coax) '())
  (check-=
   (wire-transmission-line-physical-length (wire-coax-declaration-line coax))
   2
   1e-12)
  ;; Two dipole arms, the output port, and the generated input port only.
  (check-equal? (length (model-edges)) 4)
  (check-equal? (length (deck-lines "TL " (deck-text))) 1))

(test-case "spread inserts a named wire port without overlapping the conductor"
  (reset-model!)
  (model frequency 14.2 wire-diameter 0.002)
  (with-wire
    (spread forward 10 port (feedpoint gap 2)))
  (define port (first (model-wire-ports)))
  (check-equal? (wire-port-declaration-name port) 'feedpoint)
  (check-equal? (length (model-edges)) 3)
  (check-equal? (edge-length (wire-port-declaration-edge port)) 2)
  (check-equal?
   (sort (map edge-length
              (filter (lambda (edge) (not (wire-port-edge? edge)))
                      (model-edges)))
         <)
   '(4 4)))

(test-case "spread port anchor selects a segment endpoint"
  (reset-model!)
  (model frequency 14.2 wire-diameter 0.002)
  (with-wire
    (spread forward 10 port (input-port gap 2 anchor start)))
  (define port (first (model-wire-ports)))
  (check-equal? (wire-port-declaration-anchor port) 'start)
  (check-equal? (length (model-edges)) 2)
  (check-equal?
   (sort (map edge-length (model-edges)) <)
   '(2 8)))

(test-case "network declarations clear with wire geometry"
  (build-coax-fed-dipole)
  (clear-wires)
  (check-equal? (model-wire-ports) '())
  (check-equal? (model-wire-transmission-lines) '())
  (check-equal? (model-wire-coaxes) '()))

(test-case "NEC2C dielectric resources reject TL networks clearly"
  (build-coax-fed-dipole)
  (check-exn #rx"does not support transmission lines with dielectric volumes"
             (lambda () (deck-text #:dielectric-resource "mesh.json"))))

(test-case "coax scene attachments survive bowed shaker variants"
  (build-coax-fed-dipole)
  (define frozen-scene (capture-model-scene))
  (define frozen-wires (model-scene-snapshot-ref frozen-scene 'wires))
  (apply-physical-shake-plan
   frozen-wires (make-physical-shake-plan frozen-wires 314159 1 0.01 #f)
   #:grounded? #t #:height (model-height))
  (define saw-variant? #f)
  (define baseline-length #f)
  (define variant-length #f)
  (run-model-shake
   'nec2c #:variants 1 #:degree 0.01 #:seed 314159 #:silent? #t
   #:measure
   (lambda (variant)
     (define coax (first (model-wire-coaxes)))
     (define routed-length
       (wire-transmission-line-physical-length
        (wire-coax-declaration-line coax)))
     (if (model-shake-variant-baseline? variant)
         (set! baseline-length routed-length)
         (set! variant-length routed-length))
     (define ports (model-wire-ports))
     (check-not-false (memq (wire-coax-declaration-input-port coax) ports))
     (check-not-false (memq (wire-coax-declaration-output-port coax) ports))
     (for ([edge (in-list (wire-coax-declaration-shield-edges coax))])
       (check-not-false (memq edge (model-edges))))
     (check-regexp-match #rx"(?m:^TL )" (deck-text))
     (unless (model-shake-variant-baseline? variant) (set! saw-variant? #t))
     (measurements (metric 'quality 1))))
  (check-true saw-variant?)
  (check-not-equal? baseline-length variant-length))

(define integration-executable
  (or (getenv "NEC2C") (find-executable-path "nec2c")))

(when integration-executable
  (test-case "installed NEC2C accepts and solves the coax network"
    (build-coax-fed-dipole)
    (nec2c-executable integration-executable)
    (define result (nec2c-measure-impedance))
    (check-equal? (length (nec2c-impedance-result-samples result)) 1)
    (define impedance
      (nec2c-feedpoint-sample-impedance
       (first (nec2c-impedance-result-samples result))))
    (check-true (complex? impedance))
    (check-true (positive? (real-part impedance)))))
