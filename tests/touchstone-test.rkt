#lang racket

(require rackunit
         racket/string
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/network.rkt")

(define fixture
  (network-sweep
   'fixture #f 50
   (list (network-sample "feedpoint" 3.5 0 75 0 1)
         (network-sample "feedpoint" 3.6 0 25 0 3))))

(test-case "write-s1p defaults its reference to the model impedance"
  (reset-model!)
  (model impedance 75)
  (define output (open-output-string))
  (write-s1p output fixture)
  (define text (get-output-string output))
  (check-true (string-contains? text "# MHz S RI R 75.000000000000"))
  (check-true
   (string-contains? text
                     "3.500000000000 0.000000000000 0.000000000000"))
  (check-true
   (string-contains? text
                     "3.600000000000 -0.500000000000 0.000000000000")))

(test-case "write-s1p permits an explicit reference-impedance override"
  (define output (open-output-string))
  (write-s1p output fixture #:reference-impedance 50)
  (define text (get-output-string output))
  (check-true (string-contains? text "# MHz S RI R 50.000000000000"))
  (check-true
   (string-contains? text
                     "3.500000000000 0.200000000000 0.000000000000")))

(test-case "S2P import preserves order, units, phase, and continued records"
  (define path (make-temporary-file "antenna-turtle~a.s2p"))
  (dynamic-wind
    void
    (lambda ()
      (for ([format (in-list '("RI" "MA" "DB"))]
            [record (in-list '("0.1 0   0 -0.5\n0 0.25   -0.1 0"
                               "0.1 0   0.5 -90\n0.25 90   0.1 180"
                               "-20 0   -6.020599913279624 -90\n-12.041199826559248 90   -20 180"))])
        (call-with-output-file path #:exists 'truncate/replace
          (lambda (out)
            (fprintf out "! test file\n# GHz S ~a R 50\n2.42 ~a ! matrix\n" format record)))
        (define sweep (import-s2p path))
        (check-= (s2p-sweep-reference-impedance sweep) 50 1e-12)
        (define sample (first (s2p-sweep-samples sweep)))
        (check-= (s2p-sample-frequency-mhz sample) 2420 1e-9)
        (check-= (magnitude (- (s2p-sample-s11 sample) 0.1)) 0 1e-12)
        (check-= (magnitude (- (s2p-sample-s21 sample) 0-0.5i)) 0 1e-12)
        (check-= (magnitude (- (s2p-sample-s12 sample) 0+0.25i)) 0 1e-12)
        (check-= (magnitude (- (s2p-sample-s22 sample) -0.1)) 0 1e-12))
      (call-with-output-file path #:exists 'truncate/replace
        (lambda (out) (displayln "# GHz S RI R 50\n2.42 0 0 0 0" out)))
      (check-exn #rx"complete two-port records" (lambda () (import-s2p path))))
    (lambda () (delete-file path))))

(test-case "Imported S2P cases use the regular network sweep renderers"
  (define measured (s2p-sweep 50 (list (s2p-sample 2410 0.1 0.8 0 0)
                                      (s2p-sample 2420 0.2 0.7 0 0))))
  (define calculated (s2p-sweep 50 (list (s2p-sample 2400 0.3 0.6 0 0)
                                        (s2p-sample 2430 0.4 0.5 0 0))))
  (define cases (list (sweep-case "Measured" measured)
                      (sweep-case "Calculated" calculated)))
  (check-equal? (length (return-loss-sweep-renderers cases)) 3)
  (check-equal? (length (vswr-sweep-renderers cases)) 5)
  (check-equal? (length (impedance-sweep-renderers cases)) 4)
  (check-exn #rx"same reference impedance"
             (lambda ()
               (return-loss-sweep-renderers
                (list (first cases)
                      (sweep-case "75 ohms"
                                  (struct-copy s2p-sweep calculated [reference-impedance 75])))))))
