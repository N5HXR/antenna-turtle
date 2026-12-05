#lang racket/base

(require racket/list
         racket/math
         "core.rkt"
         "model-scene-snapshot.rkt")

(provide
 (struct-out model-shake-vertex-offset)
 (struct-out model-shake-edge-bow)
 (struct-out model-shake-physical-plan)
 make-baseline-physical-plan
 make-physical-shake-plan
 apply-physical-shake-plan)

(struct model-shake-vertex-offset
  (vertex-id baseline-point offset limit fixed-reason)
  #:transparent)

(struct model-shake-edge-bow
  (edge-id baseline-midpoint offset limit fixed-reason)
  #:transparent)

(struct model-shake-physical-plan
  (kind seed variant-index degree maximum-excursion vertex-offsets edge-bows)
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

(define (point-length point)
  (sqrt (squared-length point)))

(define (point-normalize point)
  (define length (point-length point))
  (and (positive? length) (point* point (/ 1.0 length))))

(define (edge-midpoint edge)
  (point* (point+ (vertex-point (wire-edge-start edge))
                  (vertex-point (wire-edge-end edge)))
          0.5))

(define (perpendicular-bow-offset seed index edge limit)
  (cond
    [(zero? limit) (point3 0 0 0)]
    [else
     (define axis
       (point-normalize
        (point- (vertex-point (wire-edge-end edge))
                (vertex-point (wire-edge-start edge)))))
     (define theta
       (* 2.0 pi (unit-sample seed index 'bow (wire-edge-id edge) 'theta)))
     ;; Choose a stable perpendicular basis without favoring a model axis.
     (define helper
       (if (< (abs (point3-z axis)) 0.9)
           (point3 0 0 1)
           (point3 0 1 0)))
     (define first
       (point-normalize
        (point3 (- (* (point3-y axis) (point3-z helper))
                   (* (point3-z axis) (point3-y helper)))
                (- (* (point3-z axis) (point3-x helper))
                   (* (point3-x axis) (point3-z helper)))
                (- (* (point3-x axis) (point3-y helper))
                   (* (point3-y axis) (point3-x helper))))))
     (define second
       (point3 (- (* (point3-y axis) (point3-z first))
                  (* (point3-z axis) (point3-y first)))
               (- (* (point3-z axis) (point3-x first))
                  (* (point3-x axis) (point3-z first)))
               (- (* (point3-x axis) (point3-y first))
                  (* (point3-y axis) (point3-x first)))))
     (define radius
       (* limit
          (sqrt (unit-sample seed index 'bow (wire-edge-id edge) 'radius))))
     (point* (point+ (point* first (cos theta))
                     (point* second (sin theta)))
             radius)]))

(define (make-baseline-physical-plan seed)
  (model-shake-physical-plan 'baseline seed 0 0 #f '() '()))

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
  (define bows
    (for/list ([edge (in-list (antenna-model-edges model))])
      (define protected? (wire-edge-shake-protected? edge))
      (define local-limit (* degree (edge-length edge)))
      (define limit
        (if maximum-excursion
            (min local-limit maximum-excursion)
            local-limit))
      (model-shake-edge-bow
       (wire-edge-id edge)
       (edge-midpoint edge)
       (if protected?
           (point3 0 0 0)
           (perpendicular-bow-offset seed index edge limit))
       limit
       (and protected? 'protected-edge))))
  (model-shake-physical-plan
   'vertex-displacement-and-bow seed index degree maximum-excursion
   offsets bows))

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

(define (authored-edge-id edge)
  (wire-edge-provenance-authored-id (wire-edge-provenance-of edge)))

(define (edges-by-authored-id model)
  (for/fold ([groups (hash)]) ([edge (in-list (antenna-model-edges model))])
    (hash-update groups (authored-edge-id edge)
                 (lambda (existing) (append existing (list edge))) '())))

(define (group-vertex-degrees edges)
  (for/fold ([degrees (hash)]) ([edge (in-list edges)])
    (hash-update
     (hash-update degrees (vertex-id (wire-edge-start edge)) add1 0)
     (vertex-id (wire-edge-end edge)) add1 0)))

(define (validate-topology! baseline variant)
  (define baseline-groups (edges-by-authored-id baseline))
  (define variant-groups (edges-by-authored-id variant))
  (unless (equal? (sort (hash-keys baseline-groups) <)
                  (sort (hash-keys variant-groups) <))
    (error 'model-shake "authored wire identity changed during perturbation"))
  (for ([(id baseline-list) (in-hash baseline-groups)])
    (define baseline-edge (first baseline-list))
    (define variant-edges (hash-ref variant-groups id))
    (define degrees (group-vertex-degrees variant-edges))
    (define start-id (vertex-id (wire-edge-start baseline-edge)))
    (define end-id (vertex-id (wire-edge-end baseline-edge)))
    (unless (and (= (hash-ref degrees start-id 0) 1)
                 (= (hash-ref degrees end-id 0) 1)
                 (for/and ([(vertex-id degree) (in-hash degrees)])
                   (or (and (or (= vertex-id start-id) (= vertex-id end-id))
                            (= degree 1))
                       (and (not (or (= vertex-id start-id) (= vertex-id end-id)))
                            (= degree 2))))
                 (= (hash-count degrees) (add1 (length variant-edges))))
      (error 'model-shake
             "wire ~a no longer forms one provenance-linked path" id)))
  (define ids (sort (hash-keys baseline-groups) <))
  (for* ([first-id (in-list ids)]
         [second-id (in-list ids)]
         #:when (< first-id second-id))
    (define first-base (first (hash-ref baseline-groups first-id)))
    (define second-base (first (hash-ref baseline-groups second-id)))
    (unless (edges-share-vertex? first-base second-base)
      (define baseline-contact? (edges-contact? first-base second-base))
      (define variant-contact?
        (for*/or ([first (in-list (hash-ref variant-groups first-id))]
                  [second (in-list (hash-ref variant-groups second-id))])
          (edges-contact? first second)))
      (unless (eq? baseline-contact? variant-contact?)
        (raise-arguments-error
         'model-shake
         (if variant-contact?
             "physical perturbation introduced a new conductor contact"
             "physical perturbation removed an existing conductor contact")
         "first wire" first-id
         "second wire" second-id)))))

(define (zero-point? point)
  (and (zero? (point3-x point))
       (zero? (point3-y point))
       (zero? (point3-z point))))

(define (feed-for-part feed part-index)
  (cond
    [(not feed) #f]
    [(eq? (feed-spec-location feed) 'start)
     (and (zero? part-index) feed)]
    [(eq? (feed-spec-location feed) 'end)
     (and (= part-index 1) feed)]
    [else
     (and (zero? part-index)
          (feed-spec 'end (feed-spec-name feed)
                     (feed-spec-amplitude feed) (feed-spec-phase feed)))]))

(define (split-bowed-edges model bows)
  (define bows-by-id
    (for/hash ([bow (in-list bows)])
      (values (model-shake-edge-bow-edge-id bow) bow)))
  (define next-vertex-id
    (add1 (for/fold ([largest 0]) ([vertex (in-list (antenna-model-vertices model))])
            (max largest (vertex-id vertex)))))
  (define next-edge-id
    (add1 (for/fold ([largest 0]) ([edge (in-list (antenna-model-edges model))])
            (max largest (wire-edge-id edge)))))
  (define added-vertices '())
  (define result-edges '())
  (for ([edge (in-list (antenna-model-edges model))])
    (define bow (hash-ref bows-by-id (authored-edge-id edge) #f))
    (define offset (and bow (model-shake-edge-bow-offset bow)))
    (cond
      [(or (not offset) (zero-point? offset))
       (set! result-edges (append result-edges (list edge)))]
      [else
       (define midpoint (point+ (edge-midpoint edge) offset))
       (define middle (vertex next-vertex-id midpoint))
       (set! next-vertex-id (add1 next-vertex-id))
       (set! added-vertices (append added-vertices (list middle)))
       (define first-edge
         (wire-edge (wire-edge-id edge) (wire-edge-start edge) middle
                    (wire-edge-diameter edge)
                    (feed-for-part (wire-edge-feed-info edge) 0)))
       (define second-edge
         (wire-edge next-edge-id middle (wire-edge-end edge)
                    (wire-edge-diameter edge)
                    (feed-for-part (wire-edge-feed-info edge) 1)))
       (set! next-edge-id (add1 next-edge-id))
       (copy-wire-edge-metadata! edge first-edge)
       (copy-wire-edge-metadata! edge second-edge)
       (define authored-id (authored-edge-id edge))
       (set-wire-edge-provenance!
        first-edge (wire-edge-provenance authored-id 0 2))
       (set-wire-edge-provenance!
        second-edge (wire-edge-provenance authored-id 1 2))
       (set! result-edges
             (append result-edges (list first-edge second-edge)))]))
  (antenna-model
   (append (antenna-model-vertices model) added-vertices)
   result-edges))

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
      (define baseline-vertex
        (hash-ref baseline-vertices (vertex-id vertex) #f))
      (define baseline-z
        (and baseline-vertex
             (+ (point3-z (vertex-point baseline-vertex)) height)))
      (when (or (< effective-z 0)
                (and baseline-z (> baseline-z 0) (<= effective-z 0)))
        (raise-arguments-error
         'model-shake
         "physical perturbation reached or crossed the ground plane"
         "vertex" (vertex-id vertex)
         "baseline Z after model height" (or baseline-z 'inserted-midpoint)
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
     (define variant
       (split-bowed-edges
        (wire-scene-snapshot->antenna-model transformed)
        (model-shake-physical-plan-edge-bows plan)))
     (validate-geometry! baseline variant grounded? height)
     (validate-topology! baseline variant)
     (wire-scene-snapshot
      (antenna-model-vertices variant)
      (antenna-model-edges variant))]))
