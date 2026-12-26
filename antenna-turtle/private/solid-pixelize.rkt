#lang racket/base

(require racket/list
         racket/sequence
         (prefix-in m: manifold)
         "core.rkt")

(provide pixelize
         current-pixel-grid
         rasterize-sheet)

(define-syntax-rule (pixelize pitch body body-rest ...)
  (call-with-pixelize pitch (lambda () body body-rest ...)))

(struct pixel-grid (pitch origin) #:transparent)
(define current-pixel-grid (make-parameter #f))
(define grid-tolerance 1e-9)

(define (point-coordinates point)
  (list (point3-x point) (point3-y point) (point3-z point)))

(define (call-with-pixelize pitch thunk)
  (unless (and (real? pitch) (rational? pitch) (positive? pitch))
    (raise-argument-error 'pixelize "positive finite pitch" pitch))
  (parameterize ([current-pixel-grid
                  (pixel-grid (* pitch (current-geometry-scale))
                              (point-coordinates (current-position)))])
    (thunk)))

(define (rectangle x0 x1 y0 y1)
  (list (list x0 y0) (list x1 y0) (list x1 y1) (list x0 y1)))

(define (scan-row edges row)
  (define y (+ row 1/2))
  ;; Half-open crossings count a vertex only once. Pairing sorted
  ;; crossings gives the fill intervals, including the holes in a trace.
  (define crossings
    (sort
     (for/list ([edge (in-list edges)]
                #:when (<= (second (car edge)) y)
                #:when (< y (second (cdr edge))))
       (define x0 (first (car edge)))
       (define y0 (second (car edge)))
       (define x1 (first (cdr edge)))
       (define y1 (second (cdr edge)))
       (+ x0 (* (- x1 x0) (/ (- y y0) (- y1 y0)))))
     <))
  (filter
   values
   (for/list ([pair (in-slice 2 (in-list crossings))])
     (define first-column (ceiling (- (first pair) 1/2 grid-tolerance)))
     (define last-column (floor (+ (- (second pair) 1/2) grid-tolerance)))
     (and (<= first-column last-column)
          (rectangle first-column (add1 last-column) row (add1 row))))))

(define (rasterize-sheet grid normal boundaries name)
  (define direction (point-coordinates normal))
  (define axis
    (for/first ([value (in-list direction)] [i (in-naturals)]
                #:when (< (abs (- (abs value) 1)) grid-tolerance))
      i))
  (unless (and axis
               (for/and ([value (in-list direction)] [i (in-naturals)])
                 (or (= i axis) (< (abs value) grid-tolerance))))
    (raise-user-error 'pixelize "sheet ~a must lie in an XY, XZ, or YZ plane" name))
  (define axes (list (modulo (add1 axis) 3) (modulo (+ axis 2) 3)))
  (define pitch (pixel-grid-pitch grid))
  (define origin (pixel-grid-origin grid))
  (define plane (list-ref (point-coordinates (caar boundaries)) axis))
  (define loops
    (for/list ([boundary (in-list boundaries)])
      (for/list ([vertex (in-list boundary)])
        (define point (point-coordinates vertex))
        (for/list ([i (in-list axes)])
          (/ (- (list-ref point i) (list-ref origin i)) pitch)))))
  (define edges
    (for*/list ([loop (in-list loops)]
                [(a b) (in-parallel (in-list loop)
                                    (in-list (append (cdr loop) (list (car loop)))))])
      (if (< (second a) (second b)) (cons a b) (cons b a))))
  (define rows (map second (append* loops)))
  (define rectangles
    (append*
     (for/list ([row (in-range (floor (apply min rows)) (ceiling (apply max rows)))])
       (scan-row edges row))))
  (when (null? rectangles)
    (raise-user-error 'pixelize "no grid cell centers fall inside sheet ~a; try a finer pitch" name))
  ;; Work in grid units so adjacent scan runs share exact integer edges.
  (define section (m:polygons rectangles))
  (define contours
    (dynamic-wind void
                  (lambda () (m:cross-section->polygons section))
                  (lambda () (m:cross-section-close! section))))
  (define (to-world point)
    (apply point3
           (for/list ([i (in-range 3)])
             (if (= i axis)
                 plane
                 (+ (list-ref origin i) (* pitch (list-ref point (index-of axes i))))))))
  (define (world-loop loop)
    (map to-world (if (negative? (list-ref direction axis)) (reverse loop) loop)))
  (values (map world-loop rectangles) (map world-loop contours)))
