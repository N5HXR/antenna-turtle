#lang racket/base

(require racket/list
         racket/math
         "core.rkt"
         "current-profile.rkt"
         "nec2c.rkt")

(provide
 wire-current-profile
 (all-from-out "current-profile.rkt"))

(define (axis-index who axis)
  (case axis
    [(x) 0] [(y) 1] [(z) 2]
    [else
     (raise-argument-error who "(or/c 'path 'x 'y 'z)" axis)]))

(define (point-coordinate point axis)
  (case axis
    [(x) (point3-x point)]
    [(y) (point3-y point)]
    [else (point3-z point)]))

(define (point-between start end fraction)
  (point3 (+ (point3-x start)
             (* fraction (- (point3-x end) (point3-x start))))
          (+ (point3-y start)
             (* fraction (- (point3-y end) (point3-y start))))
          (+ (point3-z start)
             (* fraction (- (point3-z end) (point3-z start))))))

(define (point-distance first second)
  (sqrt (+ (sqr (- (point3-x second) (point3-x first)))
           (sqr (- (point3-y second) (point3-y first)))
           (sqr (- (point3-z second) (point3-z first))))))

(define (mark-matches value requested)
  (equal? (format "~a" value) (format "~a" requested)))

(define (result-diagnostics who result)
  (cond
    [(nec2c-diagnostics? result) result]
    [(nec2c-pattern-grid? result)
     (or (nec2c-pattern-grid-diagnostics result)
         (raise-user-error who "the NEC pattern has no segment diagnostics"))]
    [(nec2c-near-field-result? result)
     (nec2c-near-field-result-diagnostics result)]
    [else
     (raise-argument-error
      who
      "(or/c nec2c-diagnostics? nec2c-pattern-grid? nec2c-near-field-result?)"
      result)]))

(define (wire-current-profile result #:path path #:axis [axis 'path])
  (define who 'wire-current-profile)
  (unless (or (symbol? path)
              (and (string? path) (not (string=? path ""))))
    (raise-argument-error who "(or/c symbol? non-empty-string?)" path))
  (unless (memq axis '(path x y z))
    (raise-argument-error who "(or/c 'path 'x 'y 'z)" axis))
  (define diagnostics (result-diagnostics who result))
  (define matching-paths
    (filter (lambda (candidate)
              (mark-matches (nec2c-wire-path-name candidate) path))
            (nec2c-diagnostics-wire-paths diagnostics)))
  (when (null? matching-paths)
    (raise-user-error who "no marked NEC wire path named ~a" path))
  (define edges (append* (map nec2c-wire-path-edges matching-paths)))
  (when (null? edges)
    (raise-user-error who "marked NEC wire path ~a contains no wire edges" path))
  (when (eq? axis 'path)
    (for ([previous (in-list edges)]
          [next (in-list (rest edges))])
      (unless (< (point-distance (nec2c-wire-path-edge-end previous)
                                 (nec2c-wire-path-edge-start next))
                 1e-9)
        (raise-user-error
         who
         (string-append
          "marked wire path ~a is disconnected; use #:axis 'x, 'y, or 'z, "
          "or give each continuous trace a separate mark")
         path))))
  (define currents
    (for/hash ([sample (in-list (nec2c-diagnostics-segments diagnostics))])
      (values (cons (nec2c-segment-sample-wire-id sample)
                    (nec2c-segment-sample-segment sample))
              sample)))
  (define cumulative 0)
  (define samples
    (append*
     (for/list ([edge (in-list edges)])
       (define start (nec2c-wire-path-edge-start edge))
       (define end (nec2c-wire-path-edge-end edge))
       (define length (point-distance start end))
       (define count (nec2c-wire-path-edge-segment-count edge))
       (define tangent-component
         (if (eq? axis 'path)
             1
             (/ (- (point-coordinate end axis)
                   (point-coordinate start axis))
                length)))
       (define edge-samples
         (for/list ([segment (in-range 1 (add1 count))])
           (define source
             (hash-ref
              currents
              (cons (nec2c-wire-path-edge-wire-id edge) segment)
              (lambda ()
                (raise-user-error
                 who
                 "NEC returned no current for marked wire tag ~a segment ~a"
                 (nec2c-wire-path-edge-wire-id edge) segment))))
           (define fraction (/ (- segment 1/2) count))
           (define center (point-between start end fraction))
           (define coordinate
             (if (eq? axis 'path)
                 (+ cumulative (* fraction length))
                 (point-coordinate center axis)))
           (surface-current-sample
            coordinate
            (* tangent-component (nec2c-segment-sample-current source))
            #f #f #f 1 0 0)))
       (set! cumulative (+ cumulative length))
       edge-samples)))
  (define ordered
    (if (eq? axis 'path)
        samples
        (sort samples < #:key surface-current-sample-coordinate)))
  (surface-current-profile-result
   path axis (nec2c-diagnostics-frequency-mhz diagnostics) ordered))
