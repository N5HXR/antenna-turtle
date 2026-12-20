#lang racket/base

(require racket/list
         racket/match
         racket/math
         racket/string
         racket/port
         racket/runtime-path
         "core.rkt"
         "network.rkt"
         "nec2c.rkt")

(provide write-s1p write-s2p import-s2p
         (struct-out s2p-sweep)
         (struct-out s2p-sample))

(define (positive-finite-real? value)
  (and (real? value) (rational? value) (positive? value)))

(define (finite-complex? value)
  (and (number? value)
       (rational? (real-part value))
       (rational? (imag-part value))))

(define (feed-name->string value)
  (cond [(string? value) value]
        [(symbol? value) (symbol->string value)]
        [else value]))

(define (sweep->network-sweep who sweep)
  (cond [(network-sweep? sweep) sweep]
        [(nec2c-sweep-result? sweep) (nec2c-sweep->network-sweep sweep)]
        [else
         (raise-argument-error who
                               "(or/c network-sweep? nec2c-sweep-result?)"
                               sweep)]))

(define (select-feed-samples who samples requested-feed)
  (define names (remove-duplicates (map network-sample-port-name samples)))
  (define selected-name
    (cond [requested-feed
           (define normalized (feed-name->string requested-feed))
           (unless (member normalized names)
             (raise-arguments-error who "requested feed is absent from the sweep"
                                    "feed" requested-feed
                                    "available feeds" names))
           normalized]
          [(null? names)
           (raise-arguments-error who "sweep contains no network samples")]
          [(null? (cdr names)) (car names)]
          [else
           (raise-arguments-error
            who "sweep contains multiple feeds; supply #:feed"
            "available feeds" names)]))
  (values selected-name
          (sort (filter (lambda (sample)
                          (equal? (network-sample-port-name sample) selected-name))
                        samples)
                < #:key network-sample-frequency-mhz)))

(define (touchstone-number value)
  ;; A decimal datum is accepted by the broadly compatible Touchstone 1.x
  ;; readers; exact Racket rationals (such as 7/2) are not.
  (real->decimal-string (exact->inexact value) 12))

(define (write-s1p destination sweep
                   #:reference-impedance [reference-impedance (model-impedance)]
                   #:feed [feed #f])
  "Write a one-port Touchstone S-parameter file from a network sweep.

DESTINATION is an output port, path, or path string.  SWEEP may be a generic
network-sweep or the result of nec2c-vswr-sweep.  The selected feed defaults
to the only feed in the sweep; use #:feed for a multi-feed sweep."
  (define who 'write-s1p)
  (unless (positive-finite-real? reference-impedance)
    (raise-argument-error who "positive finite real reference impedance"
                          reference-impedance))
  (define network (sweep->network-sweep who sweep))
  (define-values (feed-name samples)
    (select-feed-samples who (network-sweep-samples network) feed))
  (for ([sample (in-list samples)])
    (unless (positive-finite-real? (network-sample-frequency-mhz sample))
      (raise-arguments-error who "positive finite sample frequency in MHz"
                             "sample" sample))
    (unless (finite-complex? (network-sample-impedance sample))
      (raise-arguments-error who "finite complex sample impedance"
                             "sample" sample)))
  (define (write output)
    (fprintf output "! Antenna Turtle one-port network\n")
    (fprintf output "! Model: ~a\n" (model-title))
    (fprintf output "! Feed: ~a\n" feed-name)
    (fprintf output "# MHz S RI R ~a\n" (touchstone-number reference-impedance))
    (for ([sample (in-list samples)])
      (define impedance (network-sample-impedance sample))
      (define gamma
        (/ (- impedance reference-impedance)
           (+ impedance reference-impedance)))
      (fprintf output "~a ~a ~a\n"
               (touchstone-number (network-sample-frequency-mhz sample))
               (touchstone-number (real-part gamma))
               (touchstone-number (imag-part gamma)))))
  (cond [(output-port? destination) (write destination)]
        [(or (path? destination) (string? destination))
         (call-with-output-file destination write #:exists 'replace)]
        [else
         (raise-argument-error who "(or/c output-port? path? path-string?)"
                               destination)]))

;; Samples use the two-port Touchstone order, with complex values.
(struct s2p-sweep (reference-impedance samples) #:transparent)
(struct s2p-sample (frequency-mhz s11 s21 s12 s22) #:transparent)

(define (import-s2p path)
  (define (malformed message)
    (raise-arguments-error 'import-s2p message "file" path))
  (define (real-token token)
    (define number (string->number token))
    (unless (rational? number)
      (raise-arguments-error 'import-s2p "expected a finite real number"
                             "token" token "file" path))
    number)
  (define (read-option text)
    (define fields (string-split (string-upcase (substring text 1))))
    (when (> (length fields) 5)
      (malformed "expected a Touchstone option line"))
    (match-define (list unit parameter form reference-key reference-token)
      (append fields (drop '("GHZ" "S" "MA" "R" "50") (length fields))))
    (define scale (hash-ref (hash "HZ" 1/1000000 "KHZ" 1/1000
                                  "MHZ" 1 "GHZ" 1000)
                            unit #f))
    (unless (and scale (equal? parameter "S")
                 (member form '("RI" "MA" "DB")) (equal? reference-key "R"))
      (malformed "expected two-port S data in RI, MA, or DB format"))
    (define reference (real-token reference-token))
    (unless (positive? reference)
      (malformed "reference impedance must be positive"))
    (values scale form reference))
  (define content
    (call-with-input-file path
      (lambda (input)
        (filter (lambda (text) (not (string=? text "")))
                (for/list ([line (in-lines input)])
                  (string-trim (regexp-replace #rx"!.*" line "")))))))
  (unless (and (pair? content) (string-prefix? (car content) "#"))
    (malformed "expected a Touchstone 1.x option line beginning with #"))
  (define-values (scale form reference) (read-option (car content)))
  (define fields (append-map string-split (cdr content)))
  (unless (and (pair? fields) (zero? (remainder (length fields) 9)))
    (malformed "expected complete two-port records of nine numbers"))
  (define (complex-value first second)
    (define value
      (cond
        [(equal? form "RI") (make-rectangular first second)]
        [else
         (define amplitude (if (equal? form "DB") (expt 10.0 (/ first 20)) first))
         (unless (and (rational? amplitude) (>= amplitude 0))
           (malformed "expected a finite nonnegative linear magnitude"))
         (make-polar amplitude (* (/ second 180) pi))]))
    (unless (finite-complex? value)
      (malformed "S-parameter is outside the supported numeric range"))
    value)
  (define samples
    (let loop ([remaining (map real-token fields)] [previous -1] [samples '()])
      (match remaining
        ['() (reverse samples)]
        [(list* frequency a b c d e f g h rest)
         (define mhz (* frequency scale))
         (unless (and (rational? mhz) (>= mhz 0) (> mhz previous))
           (malformed "network frequencies must be nonnegative and strictly increasing"))
         (loop rest mhz
               (cons (s2p-sample mhz (complex-value a b) (complex-value c d)
                                 (complex-value e f) (complex-value g h))
                     samples))])))
  (s2p-sweep reference samples))

(define-runtime-path openems-module "openems.rkt")

(define (openems-result->s2p who result)
  (define result?
    (with-handlers ([exn:fail? (lambda (_) #f)])
      (dynamic-require openems-module 'openems-multiport-result?)))
  (unless (and result? (result? result))
    (raise-argument-error who "openems-multiport-result?" result))
  (define ports ((dynamic-require openems-module 'openems-multiport-result-ports) result))
  (unless (= (length ports) 2)
    (raise-arguments-error who "expected exactly two OpenEMS ports" "ports" ports))
  (define name (dynamic-require openems-module 'openems-result-port-name))
  (define reference (dynamic-require openems-module 'openems-result-port-reference-impedance))
  (define first-port (name (first ports)))
  (define second-port (name (second ports)))
  (define impedance (reference (first ports)))
  (unless (and (positive-finite-real? impedance)
               (positive-finite-real? (reference (second ports)))
               (= impedance (reference (second ports))))
    (raise-arguments-error who "Touchstone 1.x requires a common real port impedance"
                           "port impedances" (map reference ports)))
  (define frequency (dynamic-require openems-module 'openems-s-parameter-sample-frequency-mhz))
  (define input (dynamic-require openems-module 'openems-s-parameter-sample-input-port))
  (define output (dynamic-require openems-module 'openems-s-parameter-sample-output-port))
  (define value (dynamic-require openems-module 'openems-s-parameter-sample-value))
  (define raw ((dynamic-require openems-module 'openems-multiport-result-s-parameters) result))
  (define matrices (make-hash))
  (for ([sample (in-list raw)])
    (define mhz (frequency sample))
    (define pair (cons (output sample) (input sample)))
    (define coefficient (value sample))
    (unless (and (rational? mhz) (>= mhz 0) (finite-complex? coefficient)
                 (member (car pair) (list first-port second-port))
                 (member (cdr pair) (list first-port second-port)))
      (raise-arguments-error who "invalid two-port S-parameter sample" "sample" sample))
    (define matrix (hash-ref! matrices mhz make-hash))
    (when (hash-has-key? matrix pair)
      (raise-arguments-error who "duplicate S-parameter sample" "sample" sample))
    (hash-set! matrix pair coefficient))
  (define samples
    (for/list ([mhz (in-list (sort (hash-keys matrices) <))])
      (define matrix (hash-ref matrices mhz))
      (unless (= (hash-count matrix) 4)
        (raise-arguments-error who "incomplete two-port matrix" "frequency (MHz)" mhz))
      (s2p-sample mhz
                  (hash-ref matrix (cons first-port first-port))
                  (hash-ref matrix (cons second-port first-port))
                  (hash-ref matrix (cons first-port second-port))
                  (hash-ref matrix (cons second-port second-port)))))
  (when (null? samples)
    (raise-arguments-error who "expected at least one frequency sample" "result" result))
  (s2p-sweep impedance samples))

(define (write-s2p destination result)
  (define sweep
    (if (s2p-sweep? result) result (openems-result->s2p 'write-s2p result)))
  (define reference (s2p-sweep-reference-impedance sweep))
  (define samples (s2p-sweep-samples sweep))
  (unless (and (positive-finite-real? (exact->inexact reference)) (pair? samples))
    (raise-arguments-error 'write-s2p "expected a positive reference and nonempty sweep"
                           "sweep" sweep))
  (define previous -1)
  (define rows
    (for/list ([sample (in-list samples)])
      (define mhz (exact->inexact (s2p-sample-frequency-mhz sample)))
      (define values
        (list (s2p-sample-s11 sample) (s2p-sample-s21 sample)
              (s2p-sample-s12 sample) (s2p-sample-s22 sample)))
      (unless (and (rational? mhz) (>= mhz 0) (> mhz previous)
                   (andmap finite-complex? values))
        (raise-arguments-error 'write-s2p "invalid or unordered two-port sample"
                               "sample" sample))
      (set! previous mhz)
      (define fields
        (cons mhz (append-map (lambda (value) (list (real-part value) (imag-part value)))
                               values)))
      (unless (andmap (lambda (field) (rational? (exact->inexact field))) fields)
        (raise-arguments-error 'write-s2p "sample is outside the supported numeric range"
                               "sample" sample))
      (string-join (map (lambda (field) (number->string (exact->inexact field))) fields))))
  (define (write output)
    (fprintf output "! Antenna Turtle two-port network\n# MHz S RI R ~a\n"
             (exact->inexact reference))
    (for ([row (in-list rows)]) (displayln row output)))
  (cond
    [(output-port? destination) (write destination)]
    [(path-string? destination)
     (call-with-output-file destination write #:exists 'replace)]
    [else (raise-argument-error 'write-s2p "(or/c output-port? path-string?)" destination)]))

(module* conversion #f
  (provide openems-result->s2p))
