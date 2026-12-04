#lang racket/base

(require racket/list
         racket/math
         "core.rkt"
         "model-scene-snapshot.rkt")

(provide
 (struct-out model-shake-vertex-offset)
 (struct-out model-shake-physical-plan)
 make-baseline-physical-plan
 make-physical-shake-plan
 apply-physical-shake-plan)

(struct model-shake-vertex-offset
  (vertex-id baseline-point offset limit fixed-reason)
  #:transparent)

(struct model-shake-physical-plan
  (kind seed variant-index degree maximum-excursion vertex-offsets)
  #:transparent)

(define hash-mask #xFFFFFFFFFFFFFFFF)

(define (deterministic-hash text)
  (for/fold ([value #xCBF29CE484222325])
            ([byte (in-bytes (string->bytes/utf-8 text))])
    (bitwise-and
     hash-mask
     (* (bitwise-xor value byte) #x100000001B3))))

(define (unit-sample seed index family entity component)
  ;; Use the high 53 bits, exactly the precision carried by an IEEE double's
  ;; significand. Separate hashes make every vertex and coordinate its own
  ;; deterministic substream.
  (/ (arithmetic-shift
      (deterministic-hash
       (format "model-shake-v1|~a|~a|~a|~a|~a"
               seed index family entity component))
      -11)
     (expt 2.0 53)))

(define (point+ first second)
  (point3 (+ (point3-x first) (point3-x second))
          (+ (point3-y first) (point3-y second))
          (+ (point3-z first) (point3-z second))))

(define (point- first second)
  (point3 (- (point3-x first) (point3-x second))
          (- (point3-y first) (point3-y second))
          (- (point3-z first) (point3-z second))))

(define (point* point scalar)
  (point3 (* (point3-x point) scalar)
          (* (point3-y point) scalar)
          (* (point3-z point) scalar)))

(define (dot first second)
  (+ (* (point3-x first) (point3-x second))
     (* (point3-y first) (point3-y second))
     (* (point3-z first) (point3-z second))))

(define (squared-length point) (dot point point))

(define (vertex-incidents model vertex)
  (filter (lambda (edge)
            (or (eq? vertex (wire-edge-start edge))
                (eq? vertex (wire-edge-end edge))))
          (antenna-model-edges model)))

(define (uniform-ball-offset seed index vertex-id limit)
  (cond
    [(zero? limit) (point3 0 0 0)]
    [else
     (define z (- (* 2.0 (unit-sample seed index 'vertex vertex-id 'z)) 1.0))
     (define phi (* 2.0 pi (unit-sample seed index 'vertex vertex-id 'phi)))
     (define radial
       (* limit
          (expt (unit-sample seed index 'vertex vertex-id 'radius) 1/3)))
     (define xy (sqrt (max 0.0 (- 1.0 (* z z)))))
     (point3 (* radial xy (cos phi))
             (* radial xy (sin phi))
             (* radial z))]))

(define (make-baseline-physical-plan seed)
  (model-shake-physical-plan 'baseline seed 0 0 #f '()))

(define (make-physical-shake-plan wire-snapshot seed index degree
                                  maximum-excursion
                                  #:grounded? [grounded? #f]
                                  #:height [height 0]
                                  #:ground-tolerance [ground-tolerance 0])
  (unless (wire-scene-snapshot? wire-snapshot)
    (raise-argument-error
     'make-physical-shake-plan "wire-scene-snapshot?" wire-snapshot))
  (unless (and (real? degree) (rational? degree) (>= degree 0))
    (raise-argument-error
     'make-physical-shake-plan "nonnegative finite real degree" degree))
  (unless (or (not maximum-excursion)
              (and (real? maximum-excursion)
                   (rational? maximum-excursion)
                   (positive? maximum-excursion)))
    (raise-argument-error
     'make-physical-shake-plan
     "positive finite real maximum excursion or #f"
     maximum-excursion))
  (define model (wire-scene-snapshot->antenna-model wire-snapshot))
  (define offsets
    (for/list ([vertex (in-list (antenna-model-vertices model))])
      (define incidents (vertex-incidents model vertex))
      (define ground-contact?
        (and grounded?
             (<= (abs (+ (point3-z (vertex-point vertex)) height))
                 ground-tolerance)))
      (define protected?
        (ormap wire-edge-shake-protected? incidents))
      (define reason
        (cond [ground-contact? 'ground-contact]
              [protected? 'protected-edge]
              [(null? incidents) 'isolated-vertex]
              [else #f]))
      (define local-limit
        (if (null? incidents)
            0
            (* degree (apply min (map edge-length incidents)))))
      (define limit
        (if maximum-excursion
            (min local-limit maximum-excursion)
            local-limit))
      (model-shake-vertex-offset
       (vertex-id vertex)
       (vertex-point vertex)
       (if reason
           (point3 0 0 0)
           (uniform-ball-offset seed index (vertex-id vertex) limit))
       limit
       reason)))
  (model-shake-physical-plan
   'vertex-displacement seed index degree maximum-excursion offsets))

(define (offset-by-id plan)
  (for/hash ([entry (in-list
                     (model-shake-physical-plan-vertex-offsets plan))])
    (values (model-shake-vertex-offset-vertex-id entry) entry)))

(define (edge-points edge)
  (values (vertex-point (wire-edge-start edge))
          (vertex-point (wire-edge-end edge))))

(define (clamp value low high) (min high (max low value)))

(define (segment-distance-squared p1 q1 p2 q2)
  ;; Closest points on two finite 3-D segments, including degenerate cases.
  (define d1 (point- q1 p1))
  (define d2 (point- q2 p2))
  (define r (point- p1 p2))
  (define a (squared-length d1))
  (define e (squared-length d2))
  (define epsilon 1e-24)
  (define-values (s t)
    (cond
      [(and (<= a epsilon) (<= e epsilon)) (values 0.0 0.0)]
      [(<= a epsilon) (values 0.0 (clamp (/ (dot d2 r) e) 0.0 1.0))]
      [else
       (define c (dot d1 r))
       (cond
         [(<= e epsilon) (values (clamp (/ (- c) a) 0.0 1.0) 0.0)]
         [else
          (define b (dot d1 d2))
          (define f (dot d2 r))
          (define denominator (- (* a e) (* b b)))
          (define initial-s
            (if (> (abs denominator) epsilon)
                (clamp (/ (- (* b f) (* c e)) denominator) 0.0 1.0)
                0.0))
          (define initial-t (/ (+ (* b initial-s) f) e))
          (cond
            [(< initial-t 0.0)
             (values (clamp (/ (- c) a) 0.0 1.0) 0.0)]
            [(> initial-t 1.0)
             (values (clamp (/ (- b c) a) 0.0 1.0) 1.0)]
            [else (values initial-s initial-t)])])]))
  (squared-length
   (point- (point+ p1 (point* d1 s))
           (point+ p2 (point* d2 t)))))

(define (edges-share-vertex? first second)
  (or (eq? (wire-edge-start first) (wire-edge-start second))
      (eq? (wire-edge-start first) (wire-edge-end second))
      (eq? (wire-edge-end first) (wire-edge-start second))
      (eq? (wire-edge-end first) (wire-edge-end second))))

(define (edges-contact? first second)
  (define-values (p1 q1) (edge-points first))
  (define-values (p2 q2) (edge-points second))
  (define distance-squared (segment-distance-squared p1 q1 p2 q2))
  (define radius-sum
    (+ (/ (wire-edge-diameter first) 2)
       (/ (wire-edge-diameter second) 2)))
  (<= distance-squared (* radius-sum radius-sum)))

(define (edge-map model)
  (for/hash ([edge (in-list (antenna-model-edges model))])
    (values (wire-edge-id edge) edge)))

(define (validate-topology! baseline variant)
  (define baseline-edges (edge-map baseline))
  (define variant-edges (edge-map variant))
  (unless (equal? (sort (hash-keys baseline-edges) <)
                  (sort (hash-keys variant-edges) <))
    (error 'model-shake "wire edge identity changed during perturbation"))
  (for ([(id baseline-edge) (in-hash baseline-edges)])
    (define variant-edge (hash-ref variant-edges id))
    (unless (and (= (vertex-id (wire-edge-start baseline-edge))
                    (vertex-id (wire-edge-start variant-edge)))
                 (= (vertex-id (wire-edge-end baseline-edge))
                    (vertex-id (wire-edge-end variant-edge))))
      (error 'model-shake "wire ~a changed its logical endpoints" id)))
  (define ids (sort (hash-keys baseline-edges) <))
  (for* ([first-id (in-list ids)]
         [second-id (in-list ids)]
         #:when (< first-id second-id))
    (define first-base (hash-ref baseline-edges first-id))
    (define second-base (hash-ref baseline-edges second-id))
    (unless (edges-share-vertex? first-base second-base)
      (define baseline-contact? (edges-contact? first-base second-base))
      (define variant-contact?
        (edges-contact? (hash-ref variant-edges first-id)
                        (hash-ref variant-edges second-id)))
      (unless (eq? baseline-contact? variant-contact?)
        (raise-arguments-error
         'model-shake
         (if variant-contact?
             "physical perturbation introduced a new conductor contact"
             "physical perturbation removed an existing conductor contact")
         "first wire" first-id
         "second wire" second-id)))))

(define (validate-geometry! baseline model grounded? height)
  (for ([edge (in-list (antenna-model-edges model))])
    (define length (edge-length edge))
    (unless (> length 0)
      (raise-arguments-error
       'model-shake "physical perturbation produced a zero-length wire"
       "wire" (wire-edge-id edge)))
    (unless (> length (wire-edge-diameter edge))
      (raise-arguments-error
       'model-shake "physical perturbation violates the thin-wire length limit"
       "wire" (wire-edge-id edge)
       "length" length
       "diameter" (wire-edge-diameter edge))))
  (when grounded?
    (define baseline-vertices
      (for/hash ([vertex (in-list (antenna-model-vertices baseline))])
        (values (vertex-id vertex) vertex)))
    (for ([vertex (in-list (antenna-model-vertices model))])
      (define effective-z (+ (point3-z (vertex-point vertex)) height))
      (define baseline-z
        (+ (point3-z
            (vertex-point (hash-ref baseline-vertices (vertex-id vertex))))
           height))
      (when (or (< effective-z 0)
                (and (> baseline-z 0) (<= effective-z 0)))
        (raise-arguments-error
         'model-shake
         "physical perturbation reached or crossed the ground plane"
         "vertex" (vertex-id vertex)
         "baseline Z after model height" baseline-z
         "variant Z after model height" effective-z)))))

(define (apply-physical-shake-plan wire-snapshot plan
                                   #:grounded? [grounded? #f]
                                   #:height [height 0])
  (unless (wire-scene-snapshot? wire-snapshot)
    (raise-argument-error
     'apply-physical-shake-plan "wire-scene-snapshot?" wire-snapshot))
  (unless (model-shake-physical-plan? plan)
    (raise-argument-error
     'apply-physical-shake-plan "model-shake-physical-plan?" plan))
  (cond
    [(eq? (model-shake-physical-plan-kind plan) 'baseline) wire-snapshot]
    [else
     (define baseline (wire-scene-snapshot->antenna-model wire-snapshot))
     (define offsets (offset-by-id plan))
     (define transformed
       (transform-wire-scene-snapshot
        wire-snapshot
        (lambda (point)
          ;; This path is not used: vertex IDs, rather than coincident point
          ;; values, define the perturbation. Kept to satisfy the generic
          ;; point-transform contract.
          point)
        #:vertex-transform
        (lambda (vertex)
          (define entry (hash-ref offsets (vertex-id vertex)))
          (point+ (vertex-point vertex)
                  (model-shake-vertex-offset-offset entry)))))
     (define variant (wire-scene-snapshot->antenna-model transformed))
     (validate-geometry! baseline variant grounded? height)
     (validate-topology! baseline variant)
     transformed]))
