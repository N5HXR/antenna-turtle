#lang racket/base

(require racket/list)

(provide polygon-fills)

(define (turn a b c)
  (define ax (vector-ref a 0))
  (define ay (vector-ref a 1))
  (- (* (- (vector-ref b 0) ax) (- (vector-ref c 1) ay))
     (* (- (vector-ref b 1) ay) (- (vector-ref c 0) ax))))

;; Convex outlines can be rendered directly. Concave ones need an ear-clipped
;; fill so renderers and solvers agree on where the metal ends.
(define (polygon-fills who points #:tolerance [tolerance 0]
                       #:triangulate? [triangulate? #f])
  (define ring
    (if (and (pair? points) (equal? (first points) (last points)))
        (drop-right points 1)
        points))
  (when (< (length ring) 3)
    (error who "polygon outline has fewer than three vertices"))
  (define area2
    (for/sum ([b (in-list (rest ring))] [c (in-list (cddr ring))])
      (turn (first ring) b c)))
  (when (<= (abs area2) tolerance)
    (error who "polygon outline has zero signed area"))
  (define winding (if (positive? area2) 1 -1))
  (define (oriented-turn a b c) (* winding (turn a b c)))
  (define (in-triangle? p a b c)
    ;; A vertex lying on an ear's edge also prevents clipping that ear.
    (and (>= (oriented-turn a b p) (- tolerance))
         (>= (oriented-turn b c p) (- tolerance))
         (>= (oriented-turn c a p) (- tolerance))))
  (define convex?
    (and (not triangulate?)
         (let ([wrapped (append ring (take ring 2))])
           (for/and ([a (in-list wrapped)]
                     [b (in-list (rest wrapped))]
                     [c (in-list (cddr wrapped))])
             (>= (oriented-turn a b c) (- tolerance))))))
  (if convex?
      (list ring)
      (let loop ([remaining ring] [triangles '()])
        (define n (length remaining))
        (cond
          [(= n 3) (reverse (cons remaining triangles))]
          [else
           (define vertices (list->vector remaining))
           (define (at index) (vector-ref vertices (modulo index n)))
           (define ear
             (for/first ([i (in-range n)]
                         #:when
                         (let ([a (at (sub1 i))] [b (at i)] [c (at (add1 i))])
                           (and (> (oriented-turn a b c) tolerance)
                                (for/and ([p (in-vector vertices)]
                                          #:unless (or (eq? p a) (eq? p b) (eq? p c)))
                                  (not (in-triangle? p a b c))))))
               i))
           (unless ear
             (error who "could not triangulate the polygon outline; check for self-intersections"))
           (loop (for/list ([p (in-list remaining)] [i (in-naturals)]
                            #:unless (= i ear))
                   p)
                 (cons (list (at (sub1 ear)) (at ear) (at (add1 ear)))
                       triangles))]))))
