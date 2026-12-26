#lang racket

(require rackunit
         racket/file
         (prefix-in m: manifold)
         "../antenna-turtle/main.rkt")

(define (m-point->list point)
  (list (m:point3-x point) (m:point3-y point) (m:point3-z point)))

(define (solid-bounds solid)
  (define-values (minimum maximum) (m:solid-bounds solid))
  (values (m-point->list minimum) (m-point->list maximum)))

(define (body-bounds body)
  (solid-bounds (solid-body-solid body)))

(define (check-point~= actual expected)
  (for ([actual-coordinate (in-list actual)]
        [expected-coordinate (in-list expected)])
    (check-= actual-coordinate expected-coordinate 1e-10)))

(for ([stl-format '(ascii binary)])
  (test-case (format "~a STL imports as a Manifold solid" stl-format)
    (define path (make-temporary-file "antenna-turtle-~a.stl"))
    (define source (m:cube 2 4 6 #:center? #t))
    (dynamic-wind
      (lambda () (m:write-stl source path #:format stl-format))
      (lambda ()
        (define imported (read-stl-solid path))
        (define-values (minimum maximum) (solid-bounds imported))
        (check-point~= minimum '(-1 -2 -3))
        (check-point~= maximum '(1 2 3))
        (m:solid-close! imported))
      (lambda ()
        (m:solid-close! source)
        (delete-file path)))))

(test-case "STL DSL placement follows with-scale and turtle anchoring"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-~a.stl"))
  (define source (m:cube 2 4 6 #:center? #t))
  (dynamic-wind
    (lambda () (m:write-stl source path))
    (lambda ()
      (move forward 10)
      (define placed
        (with-scale millimeter
          (stl name imported path path anchor bottom)))
      (define-values (minimum maximum) (body-bounds placed))
      (check-point~= minimum '(9.999 -0.002 0))
      (check-point~= maximum '(10.001 0.002 0.006))
      (clear-bodies))
    (lambda ()
      (m:solid-close! source)
      (delete-file path))))

(test-case "STL export writes the selected placed solid in millimeters"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-export~a.stl"))
  (dynamic-wind
    void
    (lambda ()
      (with-scale millimeters
        (move forward 10)
        (cuboid name board size '(8 6 2) anchor bottom)
        (sheet rect name foil size '(8 6)))
      (check-equal? (export-stl path) path)
      (cuboid name other size '(1 1 1))
      (check-exn #rx"select a solid" (lambda () (export-stl path)))
      (check-equal? (export-stl path #:body 'board) path)
      (define imported (read-stl-solid path))
      (define-values (minimum maximum) (solid-bounds imported))
      (check-point~= minimum '(6 -3 0))
      (check-point~= maximum '(14 3 2))
      (m:solid-close! imported))
    (lambda ()
      (clear-bodies)
      (delete-file path))))

(test-case "STL export keeps multiple placed boards and their own foil guides"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-boards~a.stl"))
  (dynamic-wind
    void
    (lambda ()
      (with-scale millimeters
        (from-here
          (cuboid name short size '(8 6 2) anchor bottom)
          (move up 2)
          (sheet rect name short-foil size '(8 2) material copper))
        (move forward 20)
        (cuboid name long size '(10 6 3) anchor bottom)
        (move up 3)
        (sheet rect name long-foil size '(10 2) material copper))
      (for ([selection (in-list '(auto (short-foil long-foil)))]
            [bodies (in-list '(all (short long)))])
        (check-equal? (export-stl path #:bodies bodies #:trough-sheets selection) path)
        (define imported (read-stl-solid path))
        (dynamic-wind
          void
          (lambda ()
            (define-values (minimum maximum) (solid-bounds imported))
            (check-point~= minimum '(-4 -3 0))
            (check-point~= maximum '(25 3 3))
            (for ([x '(0 20)] [z '(1.9 2.9)])
              (check-= (m:solid-winding-number imported (list x 0 z)) 1 1e-6)
              (check-= (m:solid-winding-number imported (list x 1.2 z)) 0 1e-6))
            (check-= (m:solid-winding-number imported '(10 0 1)) 0 1e-6))
          (lambda () (m:solid-close! imported)))))
    (lambda ()
      (clear-bodies)
      (delete-file path))))

(test-case "STL port tapers guide a centered cut at both launch edges"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-port-tapers~a.stl"))
  (dynamic-wind
    void
    (lambda ()
      (with-scale millimeters
        (cuboid name board size '(8 6 2) anchor bottom)
        (from-here
          (move up 2)
          (sheet rect name trace size '(9 2) material copper))
        (from-here
          (move back 3)
          (port up name input gap 2 size 2 anchor start))
        (from-here
          (move forward 3)
          (port up name output gap 2 size 2 anchor start))
        (port up name interior gap 2 size 2 anchor start))
      (check-equal? (export-stl path #:trough-sheets 'auto
                                #:port-taper-width 1 #:port-taper-length 2)
                    path)
      (define imported (read-stl-solid path))
      (dynamic-wind
        void
        (lambda ()
          (for* ([side (in-list '(-1 1))]
                 [edge (in-list '(-1 1))])
            (for ([sample (in-list '((3.99 0.7) (3 0.95) (0 1.2)))])
              (define x (* edge (first sample)))
              (define y (* side (second sample)))
              (check-= (m:solid-winding-number imported (list x y 1.9)) 0 1e-6)
              (check-= (m:solid-winding-number imported (list x y 1.7)) 1 1e-6))
            (check-= (m:solid-winding-number imported (list (* edge 3.99) (* side 1.2) 1.9))
                     1 1e-6))
          (check-= (m:solid-winding-number imported '(3.99 0 1.9)) 1 1e-6))
        (lambda () (m:solid-close! imported))))
    (lambda ()
      (clear-bodies)
      (delete-file path))))

(test-case "STL troughs follow the joined foil edges and open at the board ends"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-troughs~a.stl"))
  (dynamic-wind
    void
    (lambda ()
      (with-scale millimeters
        (cuboid name board size '(8 6 2) anchor bottom)
        (sheet rect name ground size '(8 6) material copper)
        (check-exn #rx"trough outlines must remove some material"
                   (lambda () (export-stl path #:trough-sheets 'auto)))
        (move up 2)
        (from-here
          (move back 1.75)
          (sheet rect name left size '(4.5 2) material copper))
        (move forward 1.75)
        (sheet rect name right size '(4.5 2) material copper)
        (from-here
          (move forward 2.4)
          (sheet rect name off-board size '(0.2 2) material copper)))
      (check-exn #rx"trough outlines must remove some material"
                 (lambda () (export-stl path #:trough-sheets '(ground))))
      (check-equal? (export-stl path #:body 'board #:trough-sheets '(left right)) path)
      (define named-export (file->bytes path))
      (check-equal? (export-stl path #:body 'board #:trough-sheets 'auto) path)
      (check-equal? (file->bytes path) named-export)
      (define imported (read-stl-solid path))
      (dynamic-wind
        void
        (lambda ()
          (check-= (m:solid-volume imported) 94.4 1e-5)
          (for* ([x (in-list '(-3.999 0 3.999))]
                 [y (in-list '(-1.2 1.2))])
            (check-= (m:solid-winding-number imported (list x y 1.9)) 0 1e-6)
            (check-= (m:solid-winding-number imported (list x y 1.7)) 1 1e-6))
          (check-= (m:solid-winding-number imported '(0 0 1.9)) 1 1e-6)
          (check-= (m:solid-volume (solid-body-solid (car (model-bodies))))
                   96e-9 1e-14))
        (lambda () (m:solid-close! imported))))
    (lambda ()
      (clear-bodies)
      (delete-file path))))

(test-case "STL export cuts inward from top, bottom, and vertical faces"
  (reset-model!)
  (define path (make-temporary-file "antenna-turtle-multiface-troughs~a.stl"))
  (dynamic-wind
    void
    (lambda ()
      (with-scale millimeters
        (cuboid name board size '(8 6 2) anchor bottom)
        (sheet rect name bottom-trace size '(4 3) material copper)
        (from-here
          (move up 2)
          (sheet rect name top-trace size '(4 2) material copper))
        (from-here
          (move forward 4 up 1)
          (turn up 90)
          (sheet rect name side-trace size '(0.8 1.5) material copper)))
      (check-equal? (export-stl path #:trough-sheets '(bottom-trace)) path)
      (define bottom-only (read-stl-solid path))
      (dynamic-wind
        void
        (lambda ()
          (check-= (m:solid-winding-number bottom-only '(0 1.7 0.1)) 0 1e-6)
          (check-= (m:solid-winding-number bottom-only '(0 1.2 1.9)) 1 1e-6))
        (lambda () (m:solid-close! bottom-only)))
      (check-equal? (export-stl path #:trough-sheets 'auto) path)
      (define imported (read-stl-solid path))
      (dynamic-wind
        void
        (lambda ()
          (for ([opening (in-list '((0 1.2 1.9) (0 1.7 0.1) (3.9 0.95 1)))])
            (check-= (m:solid-winding-number imported opening) 0 1e-6))
          (for ([below-floor (in-list '((0 1.2 1.7) (0 1.7 0.3) (3.7 0.95 1)))])
            (check-= (m:solid-winding-number imported below-floor) 1 1e-6))
          (for ([under-foil (in-list '((0 0 1.9) (0 0 0.1) (3.9 0 1)))])
            (check-= (m:solid-winding-number imported under-foil) 1 1e-6)))
        (lambda () (m:solid-close! imported))))
    (lambda ()
      (clear-bodies)
      (delete-file path))))
