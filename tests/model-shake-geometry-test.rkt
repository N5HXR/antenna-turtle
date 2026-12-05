#lang racket/base

(require rackunit
         racket/list
         racket/math
         "../antenna-turtle/private/core.rkt"
         "../antenna-turtle/private/model-scene-snapshot.rkt"
         "../antenna-turtle/private/model-shake-geometry.rkt")

(define (point-magnitude point)
  (sqrt (+ (sqr (point3-x point))
           (sqr (point3-y point))
           (sqr (point3-z point)))))

(define (current-wire-snapshot)
  (model-scene-snapshot-ref (capture-model-scene) 'wires))

(define (simple-model points edge-indices [diameter 0.001])
  (define vertices
    (for/list ([point (in-list points)] [id (in-naturals 1)])
      (vertex id point)))
  (define edges
    (for/list ([indices (in-list edge-indices)] [id (in-naturals 1)])
      (wire-edge id
                 (list-ref vertices (first indices))
                 (list-ref vertices (second indices))
                 diameter
                 #f)))
  (antenna-model vertices edges))

(test-case "seeded vertex offsets are reproducible and bounded"
  (reset-model!)
  (current-antenna-model
   (simple-model (list (point3 0 0 0) (point3 10 0 0)) '((0 1))))
  (define snapshot (current-wire-snapshot))
  (define first
    (make-physical-shake-plan snapshot 314159 7 0.1 0.25))
  (define repeated
    (make-physical-shake-plan snapshot 314159 7 0.1 0.25))
  (define another
    (make-physical-shake-plan snapshot 314159 8 0.1 0.25))
  (check-equal? first repeated)
  (check-not-equal? first another)
  (for ([entry (in-list
                (model-shake-physical-plan-vertex-offsets first))])
    (check-equal? (model-shake-vertex-offset-limit entry) 0.25)
    (check-true
     (<= (point-magnitude (model-shake-vertex-offset-offset entry))
         0.25))))

(test-case "protected edges fix every incident junction"
  (reset-model!)
  (call-without-shaking
   (lambda () (call-with-wire (lambda () (forward 1)))))
  (call-with-wire (lambda () (forward 1)))
  (define plan
    (make-physical-shake-plan (current-wire-snapshot) 9 1 0.1 #f))
  (define entries (model-shake-physical-plan-vertex-offsets plan))
  (check-equal? (map model-shake-vertex-offset-fixed-reason entries)
                '(protected-edge protected-edge #f))
  (check-equal? (map model-shake-vertex-offset-offset (take entries 2))
                (list (point3 0 0 0) (point3 0 0 0)))
  (check-true
   (positive? (point-magnitude
               (model-shake-vertex-offset-offset (third entries))))))

(test-case "edge bow inserts one provenance-linked degree-two midpoint"
  (reset-model!)
  (call-with-wire
   (lambda ()
     (mark-feed (make-feed-spec 'center "driven"))
     (forward 1)))
  (define snapshot (current-wire-snapshot))
  (define plan (make-physical-shake-plan snapshot 1729 1 0.05 #f))
  (define installed (apply-physical-shake-plan snapshot plan))
  (define model (wire-scene-snapshot->antenna-model installed))
  (define edges (antenna-model-edges model))
  (check-equal? (length edges) 2)
  (check-eq? (wire-edge-end (first edges)) (wire-edge-start (second edges)))
  (check-equal?
   (map (lambda (edge)
          (wire-edge-provenance-authored-id
           (wire-edge-provenance-of edge)))
        edges)
   '(1 1))
  (check-equal?
   (map (lambda (edge)
          (wire-edge-provenance-part-index
           (wire-edge-provenance-of edge)))
        edges)
   '(0 1))
  (check-equal? (count wire-edge-feed? edges) 1)
  (check-equal? (wire-edge-feed-location (first edges)) 'end)
  (define middle (vertex-point (wire-edge-end (first edges))))
  (check-true
   (or (not (zero? (point3-y middle)))
       (not (zero? (point3-z middle))))))

(test-case "ground contacts stay fixed and crossings are rejected"
  (reset-model!)
  (model-ground 'perfect)
  (current-antenna-model
   (simple-model (list (point3 0 0 0) (point3 0 0 1)) '((0 1))))
  (define snapshot (current-wire-snapshot))
  (define generated
    (make-physical-shake-plan
     snapshot 11 1 0.1 #f
     #:grounded? #t #:height 0 #:ground-tolerance 1e-12))
  (check-equal?
   (model-shake-vertex-offset-fixed-reason
    (first (model-shake-physical-plan-vertex-offsets generated)))
   'ground-contact)
  (define crossing
    (model-shake-physical-plan
     'vertex-displacement 11 99 1 #f
     (list
     (model-shake-vertex-offset 1 (point3 0 0 0) (point3 0 0 0)
                                 0 'ground-contact)
      (model-shake-vertex-offset 2 (point3 0 0 1) (point3 0 0 -2)
                                 2 #f))
     '()))
  (check-exn
   #rx"reached or crossed the ground plane"
   (lambda ()
     (apply-physical-shake-plan
      snapshot crossing #:grounded? #t #:height 0))))

(test-case "new conductor contacts are rejected"
  (reset-model!)
  (current-antenna-model
   (simple-model
    (list (point3 0 0 0) (point3 1 0 0)
          (point3 0 1 0) (point3 1 1 0))
    '((0 1) (2 3))))
  (define snapshot (current-wire-snapshot))
  (define plan
    (model-shake-physical-plan
     'vertex-displacement 1 1 1 #f
     (list
      (model-shake-vertex-offset 1 (point3 0 0 0) (point3 0 0 0) 0 #f)
      (model-shake-vertex-offset 2 (point3 1 0 0) (point3 0 0 0) 0 #f)
      (model-shake-vertex-offset 3 (point3 0 1 0) (point3 0 -1 0) 1 #f)
      (model-shake-vertex-offset 4 (point3 1 1 0) (point3 0 -1 0) 1 #f))
     '()))
  (check-exn
   #rx"introduced a new conductor contact"
   (lambda () (apply-physical-shake-plan snapshot plan))))
