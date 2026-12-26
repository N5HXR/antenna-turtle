#lang racket/base

(require racket/list
         racket/math
         "core.rkt"
         "solid-core.rkt"
         "solid-primitives.rkt")

(provide call-with-traces call-with-transmission-line add-transmission-line-port
         record-line-end!)

(define current-trace-active? (make-parameter #f))
(define tolerance 1e-10)

(define (p2 x y) (vector x y))
(define (px p) (vector-ref p 0))
(define (py p) (vector-ref p 1))
(define (p+ a b) (p2 (+ (px a) (px b)) (+ (py a) (py b))))
(define (p- a b) (p2 (- (px a) (px b)) (- (py a) (py b))))
(define (p* a n) (p2 (* (px a) n) (* (py a) n)))
(define (cross2 a b) (- (* (px a) (py b)) (* (py a) (px b))))
(define (length2 a) (sqrt (+ (sqr (px a)) (sqr (py a)))))
(define (unit a)
  (define magnitude (length2 a))
  (when (<= magnitude tolerance)
    (error 'with-traces "trace contains a zero-length segment"))
  (p* a (/ magnitude)))
(define (left-normal direction) (p2 (- (py direction)) (px direction)))
(define (near-number? a b [scale 1])
  (<= (abs (- a b)) (* tolerance (max 1 scale))))
(define (near-p2? a b)
  (and (near-number? (px a) (px b)) (near-number? (py a) (py b))))

(define (point3-list point)
  (list (point3-x point) (point3-y point) (point3-z point)))
(define (dot3 a b) (for/sum ([x (in-list a)] [y (in-list b)]) (* x y)))
(define (minus3 a b) (map - a b))
(define (plus-scaled3 origin u x v y)
  (apply point3
         (for/list ([o (in-list origin)] [a (in-list u)] [b (in-list v)])
           (+ o (* x a) (* y b)))))
(define (column matrix index) (map (lambda (row) (list-ref row index)) matrix))
(define (normalize3 vector)
  (define magnitude (sqrt (dot3 vector vector)))
  (map (lambda (value) (/ value magnitude)) vector))

(define (axis-aligned-normal? normal)
  (= 1 (count (lambda (value) (near-number? (abs value) 1)) normal)))

(define (remove-consecutive-duplicates points)
  (reverse
   (for/fold ([result '()]) ([point (in-list points)])
     (if (and (pair? result) (near-p2? point (car result)))
         result
         (cons point result)))))

(define (simplify-collinear points closed?)
  (define clean (remove-consecutive-duplicates points))
  (define base
    (if (and closed? (near-p2? (first clean) (last clean)))
        (drop-right clean 1)
        clean))
  (if (< (length base) 3)
      base
      (let loop ([remaining base] [result '()])
        (cond
          [(null? remaining) (reverse result)]
          [else
           (define previous (and (pair? result) (car result)))
           (define current (car remaining))
           (define following (and (pair? (cdr remaining)) (cadr remaining)))
           (if (and previous following
                    (near-number? (cross2 (p- current previous)
                                          (p- following current)) 0))
               (loop (cdr remaining) result)
               (loop (cdr remaining) (cons current result)))]))))

(define (orientation a b c) (cross2 (p- b a) (p- c a)))
(define (between? a b c)
  (and (<= (- (min a c) tolerance) b (+ (max a c) tolerance))))
(define (on-segment? a b c)
  (and (near-number? (orientation a b c) 0)
       (between? (px a) (px b) (px c))
       (between? (py a) (py b) (py c))))
(define (segments-intersect? a b c d)
  (define ab-c (orientation a b c))
  (define ab-d (orientation a b d))
  (define cd-a (orientation c d a))
  (define cd-b (orientation c d b))
  (or (and (< (* ab-c ab-d) 0) (< (* cd-a cd-b) 0))
      (on-segment? a c b) (on-segment? a d b)
      (on-segment? c a d) (on-segment? c b d)))

(define (validate-simple-path! points closed?)
  (define segments
    (if closed?
        (for/list ([index (in-range (length points))])
          (list (list-ref points index)
                (list-ref points (modulo (add1 index) (length points)))))
        (for/list ([a (in-list points)] [b (in-list (rest points))])
          (list a b))))
  (for* ([first-index (in-range (length segments))]
         [second-index (in-range (add1 first-index) (length segments))]
         #:unless (or (= second-index (add1 first-index))
                      (and closed? (= first-index 0)
                           (= second-index (sub1 (length segments))))))
    (define first-segment (list-ref segments first-index))
    (define second-segment (list-ref segments second-index))
    (when (segments-intersect? (first first-segment) (second first-segment)
                               (first second-segment) (second second-segment))
      (raise-arguments-error
       'with-traces "self-intersecting traces are not supported"
       "first segment" (add1 first-index)
       "second segment" (add1 second-index)))))

(define (line-intersection p first-direction first-offset
                           second-direction second-offset)
  (define denominator (cross2 first-direction second-direction))
  (when (near-number? denominator 0)
    (if (positive? (for/sum ([a (in-vector first-direction)]
                             [b (in-vector second-direction)]) (* a b)))
        (error 'with-traces "internal collinear trace vertex was not simplified")
        (error 'with-traces "a trace may not reverse direction by 180 degrees")))
  (define first-point
    (p+ p (p* (left-normal first-direction) first-offset)))
  (define second-point
    (p+ p (p* (left-normal second-direction) second-offset)))
  (p+ first-point
      (p* first-direction
          (/ (cross2 (p- second-point first-point) second-direction)
             denominator))))

(define (join-points point previous-direction next-direction side half-width
                     join miter-limit)
  (define first-offset (* side half-width))
  (define first-point
    (p+ point (p* (left-normal previous-direction) first-offset)))
  (define second-point
    (p+ point (p* (left-normal next-direction) first-offset)))
  (define intersection
    (line-intersection point previous-direction first-offset
                       next-direction first-offset))
  (define turn (cross2 previous-direction next-direction))
  (define outer? (< (* side turn) 0))
  (define excessive? (> (/ (length2 (p- intersection point)) half-width)
                         miter-limit))
  (if (and outer? (or (eq? join 'bevel) excessive?))
      (list first-point second-point)
      (list intersection)))

(define (directions points closed?)
  (define pairs
    (if closed?
        (for/list ([index (in-range (length points))])
          (list (list-ref points index)
                (list-ref points (modulo (add1 index) (length points)))))
        (for/list ([a (in-list points)] [b (in-list (rest points))])
          (list a b))))
  (map (lambda (pair) (unit (p- (second pair) (first pair)))) pairs))

(define (open-outline points directions half-width join miter-limit)
  (define first-direction (first directions))
  (define last-direction (last directions))
  (define left-joins
    (append*
     (for/list ([point (in-list (drop-right (rest points) 1))]
                [previous-direction (in-list directions)]
                [next-direction (in-list (rest directions))])
       (join-points point previous-direction next-direction 1 half-width
                    join miter-limit))))
  (define right-joins
    (for/list ([point (in-list (drop-right (rest points) 1))]
               [previous-direction (in-list directions)]
               [next-direction (in-list (rest directions))])
      (join-points point previous-direction next-direction -1 half-width
                   join miter-limit)))
  (append
   (list (p+ (first points) (p* (left-normal first-direction) half-width)))
   left-joins
   (list (p+ (last points) (p* (left-normal last-direction) half-width))
         (p+ (last points) (p* (left-normal last-direction) (- half-width))))
   (append* (map reverse (reverse right-joins)))
   (list (p+ (first points) (p* (left-normal first-direction) (- half-width))))))

;; Triangulate a simple (possibly concave) filled polygon for consumers that
;; cannot directly fill concave faces.  The boundary remains ONE polygon.
;; This is ear clipping, not a convex hull or a triangle fan.
(define (signed-area2 points)
  (for/sum ([a (in-list points)]
            [b (in-list (append (rest points) (list (first points))))])
    (cross2 a b)))

(define (point-in-triangle? p a b c winding)
  ;; Include edges: a candidate ear is invalid if another polygon vertex
  ;; lies inside or on the ear (except the ear's own three vertices).
  (and (>= (* winding (orientation a b p)) (- tolerance))
       (>= (* winding (orientation b c p)) (- tolerance))
       (>= (* winding (orientation c a p)) (- tolerance))))

(define (triangulate-outline outline)
  (define points (remove-consecutive-duplicates outline))
  (define ring
    (if (and (> (length points) 1)
             (near-p2? (first points) (last points)))
        (drop-right points 1)
        points))
  (when (< (length ring) 3)
    (error 'with-traces "trace outline has fewer than three vertices"))
  (define area2 (signed-area2 ring))
  (when (near-number? area2 0)
    (error 'with-traces "trace outline has zero signed area"))
  (define winding (if (positive? area2) 1 -1))
  (let loop ([remaining ring] [triangles '()] [attempts 0])
    (define n (length remaining))
    (cond
      [(= n 3) (reverse (cons remaining triangles))]
      [(> attempts (* (length ring) (length ring)))
       (error 'with-traces
              "could not triangulate the trace outline; check for self-intersecting offsets or overly wide traces")]
      [else
       (define vertices (list->vector remaining))
       (define ear-index
         (for/first ([i (in-range n)]
                     #:when
                     (let* ([a (vector-ref vertices (modulo (sub1 i) n))]
                            [b (vector-ref vertices i)]
                            [c (vector-ref vertices (modulo (add1 i) n))])
                       (and (> (* winding (orientation a b c)) tolerance)
                            (for/and ([j (in-range n)]
                                      #:unless (or (= j i)
                                                   (= j (modulo (sub1 i) n))
                                                   (= j (modulo (add1 i) n))))
                              (not (point-in-triangle?
                                    (vector-ref vertices j) a b c winding))))))
           i))
       (unless ear-index
         (error 'with-traces
                "could not find an ear; trace outline may self-intersect"))
       (define a (vector-ref vertices (modulo (sub1 ear-index) n)))
       (define b (vector-ref vertices ear-index))
       (define c (vector-ref vertices (modulo (add1 ear-index) n)))
       (loop (for/list ([v (in-list remaining)] [i (in-naturals)]
                        #:unless (= i ear-index))
               v)
             (cons (list a b c) triangles)
             (add1 attempts))])))

(define (closed-geometry points directions half-width join miter-limit)
  (define count (length points))
  (define left-joins
    (for/list ([index (in-range count)])
      (join-points (list-ref points index)
                   (list-ref directions (modulo (sub1 index) count))
                   (list-ref directions index)
                   1 half-width join miter-limit)))
  (define right-joins
    (for/list ([index (in-range count)])
      (join-points (list-ref points index)
                   (list-ref directions (modulo (sub1 index) count))
                   (list-ref directions index)
                   -1 half-width join miter-limit)))
  (define polygons
    (append
     ;; Adjacent strips meet along the line from the inner to the outer
     ;; miter. At a bevel, each strip meets a different end of the bevel.
     (for/list ([left (in-list left-joins)]
                [right (in-list right-joins)]
                [next-left (in-list (append (rest left-joins) (list (first left-joins))))]
                [next-right (in-list (append (rest right-joins) (list (first right-joins))))])
       (list (last left) (first next-left) (first next-right) (last right)))
     (for/list ([left (in-list left-joins)]
                [right (in-list right-joins)]
                #:when (or (pair? (rest left)) (pair? (rest right))))
       ;; Only the outside of a turn can bevel. The inside vertex is shared.
       (if (pair? (rest left))
           (list (first left) (last left) (first right))
           (list (first left) (last right) (first right))))))
  (values polygons
          (list (append* left-joins)
                (reverse (append* right-joins)))))

(define (call-with-traces width thunk
                          #:name [name #f]
                          #:material [material (current-solid-material)]
                          #:thickness [thickness #f]
                          #:precedence [precedence #f]
                          #:mesh-edges [mesh-edges 'metal]
                          #:join [join 'miter]
                          #:miter-limit [miter-limit 4])
  (unless (and (real? width) (rational? width) (positive? width))
    (raise-argument-error 'with-traces "positive finite real width" width))
  (unless (and (procedure? thunk) (procedure-arity-includes? thunk 0))
    (raise-argument-error 'with-traces "zero-argument procedure" thunk))
  (when (current-trace-active?)
    (error 'with-traces "with-traces contexts may not be nested"))
  (when (current-wire-active?)
    (error 'with-traces
           "with-traces may not begin while wire construction is active"))
  (unless (memq join '(miter bevel))
    (raise-argument-error 'with-traces "(or/c 'miter 'bevel)" join))
  (unless (and (real? miter-limit) (rational? miter-limit) (> miter-limit 1))
    (raise-argument-error 'with-traces "finite real greater than 1" miter-limit))
  (define transform (current-turtle-affine-transform 'with-traces))
  (define origin (map last transform))
  (define basis-u (normalize3 (column transform 0)))
  (define basis-v (normalize3 (column transform 1)))
  (define normal (normalize3 (column transform 2)))
  (unless (axis-aligned-normal? normal)
    (error 'with-traces
           "the trace plane must align with the global XY, XZ, or YZ plane"))
  (define effective-width (* width (current-geometry-scale)))
  (define world-points (list (current-position)))
  (define (project point)
    (define offset (minus3 (point3-list point) origin))
    (define distance (dot3 offset normal))
    (when (> (abs distance) (* tolerance (max 1 effective-width)))
      (raise-arguments-error
       'with-traces "movement left the trace plane"
       "off-plane distance" distance "point" point))
    (p2 (dot3 offset basis-u) (dot3 offset basis-v)))
  (define (event-handler event . arguments)
    (case event
      [(move)
       (define destination (second arguments))
       (project destination)
       (unless (equal? destination (last world-points))
         (set! world-points (append world-points (list destination))))]
      [(from-here push pop)
       (error 'with-traces
              "from-here and turtle stack operations would branch or discontinue the trace; use a separate with-traces block")]
      [(with-wire)
       (error 'with-traces
              "wire construction may not be nested inside with-traces")]
      [else (void)]))
  (parameterize ([current-trace-active? #t]
                 [current-turtle-event-handler event-handler])
    (thunk))
  (define projected (remove-consecutive-duplicates (map project world-points)))
  (when (< (length projected) 2)
    (error 'with-traces "at least one nonzero movement is required"))
  (define closed? (and (>= (length projected) 4)
                       (near-p2? (first projected) (last projected))))
  (define points (simplify-collinear projected closed?))
  (when (< (length points) (if closed? 3 2))
    (error 'with-traces "trace path has too few distinct vertices"))
  (validate-simple-path! points closed?)
  (define path-directions (directions points closed?))
  (define half-width (/ effective-width 2))
  (define-values (polygons-2d boundaries-2d)
    (if closed?
        (closed-geometry points path-directions half-width join miter-limit)
        (let ([outline
               (open-outline points path-directions half-width join miter-limit)])
          ;; One authoritative concave outline; triangulation is merely
          ;; the fill representation supplied to add-sheet/world-polygons.
          (values (triangulate-outline outline) (list outline)))))
  (define (world point)
    (plus-scaled3 origin basis-u (px point) basis-v (py point)))
  (define polygons (map (lambda (polygon) (map world polygon)) polygons-2d))
  (define boundaries (map (lambda (boundary) (map world boundary)) boundaries-2d))
  (define sheet-normal (apply point3 normal))
  (define (register-trace trace-name trace-polygons trace-boundaries trace-normal)
    (add-sheet/world-polygons
     trace-name material trace-polygons trace-boundaries trace-normal
     #:precedence precedence #:thickness thickness
     #:mesh-edges mesh-edges #:trace-width effective-width))
  (define trace (register-trace name polygons boundaries sheet-normal))
  (define reflection (current-reflection-context))
  (when reflection
    (define anchor (reflection-context-anchor reflection))
    (define plane-normal (reflection-context-normal reflection))
    (define (mirror point)
      (reflect-point-across-plane point anchor plane-normal))
    (define (mirror-loop points)
      ;; Reflection reverses winding relative to the reflected normal.
      (reverse (map mirror points)))
    (define (same-point? a b)
      (andmap (lambda (delta) (<= (abs delta) tolerance))
              (minus3 (point3-list a) (point3-list b))))
    (define (same-loop? original mirrored)
      (for/or ([start (in-list original)] [offset (in-naturals)]
               #:when (same-point? start (first mirrored)))
        (define-values (prefix suffix) (split-at original offset))
        (define rotated (append suffix prefix))
        (or (andmap same-point? rotated mirrored)
            (andmap same-point? rotated
                    (cons (first mirrored) (reverse (rest mirrored)))))))
    (define mirrored-boundaries (map mirror-loop boundaries))
    (unless (andmap same-loop? boundaries mirrored-boundaries)
      (register-trace #f (map mirror-loop polygons) mirrored-boundaries
                      (reflect-point-across-plane sheet-normal (point3 0 0 0)
                                                  plane-normal))))
  trace)

(struct line-trace (start-width end-width offset height) #:transparent)
(struct line-port-request (name impedance conductor position length) #:transparent)
(define current-line-port-recorder (make-parameter #f))
(define current-line-end-recorder (make-parameter #f))

(define (record-line-end! who action)
  (define record (current-line-end-recorder))
  (unless record
    (raise-user-error who "use inside a transmission-line form"))
  (record who action)
  (void))

(define (add-transmission-line-port name #:impedance [impedance (model-impedance)]
                                    #:conductor [conductor #f]
                                    #:length [length #f])
  (define record (current-line-port-recorder))
  (unless record
    (raise-user-error 'port "a direction is required outside a transmission-line form"))
  (when length
    (unless (and (real? length) (rational? length) (positive? length))
      (raise-argument-error 'port "positive finite length" length)))
  (record (line-port-request name impedance conductor (current-position)
                             (and length (* length (current-geometry-scale)))))
  (void))

(define (stack-spacing origin normal)
  (for/or ([sheet (in-list (reverse (model-sheets)))])
    (define spacing (pcb-stack-ground-spacing sheet))
    (and spacing
         (let* ([corners (map point3-list (planar-sheet-points sheet))]
                [base (first corners)]
                [delta (minus3 origin base)])
           (and (near-number? (dot3 delta normal) spacing)
                ;; A pcb-stack ground is a rectangle. Test its two edge axes.
                (for/and ([corner (in-list (list (second corners) (last corners)))])
                  (define edge (minus3 corner base))
                  (define along (dot3 delta edge))
                  (<= (- tolerance) along (+ (dot3 edge edge) tolerance)))
                spacing)))))

(define (shift-line-path points path-directions offset)
  (define (shift point direction)
    (p+ point (p* (left-normal direction) offset)))
  (if (zero? offset)
      points
      (append
       (list (shift (first points) (first path-directions)))
       (for/list ([p (in-list (drop-right (rest points) 1))]
                  [before (in-list path-directions)]
                  [after (in-list (rest path-directions))])
         (line-intersection p before offset after offset))
       (list (shift (last points) (last path-directions))))))

(define (line-outline trace points path-directions taper?)
  (define start (/ (line-trace-start-width trace) 2))
  (define end (/ (line-trace-end-width trace) 2))
  (define shifted (shift-line-path points path-directions (line-trace-offset trace)))
  (if (not taper?)
      (open-outline shifted path-directions start 'miter 4)
      (let ([side (left-normal (first path-directions))])
        (list (p+ (first shifted) (p* side start))
              (p+ (last shifted) (p* side end))
              (p- (last shifted) (p* side end))
              (p- (first shifted) (p* side start))))))

(define (call-with-transmission-line kind widths separation thunk #:spacing [spacing #f])
  (define who
    (case kind
      [(microstrip) 'with-microstrip]
      [(tapered) 'with-tapered-pair]
      [(broadside) 'with-broadside-pair]
      [(differential) 'with-differential-pair]
      [(coupled) 'with-coupled-lines]))
  (when (or (current-trace-active?) (current-wire-active?) (current-reflection-context))
    (raise-user-error who "a transmission line requires its own unreflected trace path"))
  (for ([width (in-list widths)])
    (unless (and (real? width) (rational? width) (positive? width))
      (raise-argument-error who "positive finite trace width" width)))
  (for ([distance (in-list (filter values (list separation spacing)))])
    (unless (and (real? distance) (rational? distance) (positive? distance))
      (raise-argument-error who "positive finite spacing or gap" distance)))
  (define scale (current-geometry-scale))
  (define transform (current-turtle-affine-transform who))
  (define origin (map last transform))
  (define basis-u (normalize3 (column transform 0)))
  (define basis-v (normalize3 (column transform 1)))
  (define normal (normalize3 (column transform 2)))
  (unless (axis-aligned-normal? normal)
    (raise-user-error who "the line plane must align with XY, XZ, or YZ"))
  (define scaled-widths (map (lambda (width) (* width scale)) widths))
  (define gap (and (memq kind '(differential coupled)) (* separation scale)))
  (define height
    (case kind
      [(differential) 0]
      [else
       (or (and spacing (* spacing scale))
           (stack-spacing origin normal)
           (raise-user-error who "supply spacing or start on a pcb-stack (use spacing for a separate ground plane)"))]))
  (define traces
    (case kind
      [(microstrip)
       (list (line-trace (first scaled-widths) (first scaled-widths) 0 0))]
      [(broadside)
       (list (line-trace (first scaled-widths) (first scaled-widths) 0 0)
             (line-trace (first scaled-widths) (first scaled-widths) 0 (- height)))]
      [(tapered)
       (list (line-trace (second scaled-widths) (fourth scaled-widths) 0 0)
             (line-trace (first scaled-widths) (third scaled-widths) 0 (- height)))]
      [else
       (for/list ([width (in-list scaled-widths)] [sign '(1 -1)])
         (line-trace width width (* sign (/ (+ width gap) 2)) 0))]))
  (define (world point [z 0])
    (apply point3
           (for/list ([o (in-list origin)] [u (in-list basis-u)]
                      [v (in-list basis-v)] [n (in-list normal)])
             (+ o (* (px point) u) (* (py point) v) (* z n)))))
  (define (project point)
    (define offset (minus3 (point3-list point) origin))
    (unless (near-number? (dot3 offset normal) 0)
      (raise-user-error who "movement left the transmission-line plane"))
    (p2 (dot3 offset basis-u) (dot3 offset basis-v)))
  (define path (list (p2 0 0)))
  (define requests '())
  (define terminal #f)
  (define (record-end who action)
    (when terminal
      (raise-user-error who "the line already has an endpoint action"))
    (when (and (eq? action 'short) (not (memq kind '(microstrip broadside tapered))))
      (raise-user-error who "short requires microstrip, a broadside pair, or a tapered pair"))
    (when (and (eq? action 'z0) (eq? kind 'coupled))
      (raise-user-error who "z0 requires a line with a single port geometry"))
    (set! terminal (cons who action)))
  (define (record-event event . args)
    (when (and terminal (memq event '(move turn)))
      (raise-user-error (car terminal) "place the endpoint action after the last move and turn"))
    (case event
      [(move) (set! path (cons (project (second args)) path))]
      [(from-here push pop with-wire)
       (raise-user-error who "branching or wire construction is not supported inside a line")]
      [else (void)]))
  (parameterize ([current-trace-active? #t]
                 [current-turtle-event-handler record-event]
                 [current-line-end-recorder record-end]
                 [current-line-port-recorder
                  (lambda (request) (set! requests (cons request requests)))])
    (thunk))
  (define points (simplify-collinear
                  (remove-consecutive-duplicates (reverse path)) #f))
  (unless (and (>= (length points) 2)
               (not (near-p2? (first points) (last points))))
    (raise-user-error who "an open path with nonzero length is required"))
  (when (and (eq? kind 'tapered) (not (= (length points) 2)))
    (raise-user-error who "a taper requires a straight path"))
  (validate-simple-path! points #f)
  (define path-directions (directions points #f))
  (define (world-vector direction)
    (map - (point3-list (world direction)) origin))
  (define short-normal
    (and terminal (eq? (cdr terminal) 'short)
         (world-vector (last path-directions))))
  (when (and short-normal (not (axis-aligned-normal? short-normal)))
    (raise-user-error 'terminate-line "the last segment must follow an axis for the short sheet"))
  (define (prepare-port request [termination? #f])
    (define feature (if termination? 'terminate-line 'port))
    (define p (project (line-port-request-position request)))
    (define segments
      (for/list ([a (in-list points)] [b (in-list (rest points))]
                 #:when (on-segment? a p b))
        (cons a b)))
    (unless (= (length segments) 1)
      (raise-user-error feature
                        (if termination?
                            "place the termination on a straight section, away from a bend"
                            "place a line port on a straight section, away from a bend")))
    (define segment (first segments))
    (define a (car segment))
    (define b (cdr segment))
    (define segment-length (length2 (p- b a)))
    (define tangent (unit (p- b a)))
    (define side (left-normal tangent))
    (define conductor (line-port-request-conductor request))
    (when (and conductor (not (eq? kind 'coupled)))
      (raise-user-error 'port "conductor is only used within with-coupled-lines"))
    (when (and (eq? kind 'coupled) (not conductor))
      (raise-user-error 'port "specify conductor left or right for a coupled-line port"))
    (define selected
      (case conductor
        [(left) (list (first traces))]
        [(right) (list (second traces))]
        [else traces]))
    (define station (length2 (p- p a)))
    (define (width-at trace position)
      (+ (line-trace-start-width trace)
         (* (/ position segment-length)
            (- (line-trace-end-width trace) (line-trace-start-width trace)))))
    (define nominal
      (apply min (map (lambda (trace) (width-at trace station)) selected)))
    (define at-start? (near-number? station 0))
    (define at-end? (near-number? station segment-length))
    (define native? (and (eq? kind 'microstrip) (not termination?)))
    (define requested-length (line-port-request-length request))
    (when (and requested-length (not native?))
      (raise-user-error 'port "length applies only to ports in with-microstrip"))
    (define reference-offset (and native? (or requested-length 0.005)))
    (when native?
      (unless (or (near-p2? p (first points)) (near-p2? p (last points)))
        (raise-user-error 'port "microstrip port ~a must be at a line endpoint"
                          (line-port-request-name request)))
      (unless (> (- segment-length reference-offset) tolerance)
        (raise-user-error
         'port "microstrip port ~a needs a straight section longer than its ~a mm reference offset; available ~a mm"
         (line-port-request-name request) (* reference-offset 1000) (* segment-length 1000))))
    (define edge-coupled? (eq? kind 'differential))
    (define axial-length
      (if native?
          0
          (min (if edge-coupled? nominal height)
               (if (or at-start? at-end?) segment-length
                   (* 2 (min station (- segment-length station)))))))
    (define half-length (/ axial-length 2))
    (define center-station
      (cond [at-start? (or reference-offset half-length)]
            [at-end? (- segment-length (or reference-offset half-length))]
            [else station]))
    (define width
      (for/fold ([w nominal]) ([trace (in-list selected)])
        (min w (width-at trace (- center-station half-length))
             (width-at trace (+ center-station half-length)))))
    (define center
      (world (p+ (p+ a (p* tangent center-station))
                 (p* side (if conductor (line-trace-offset (first selected)) 0)))
             (if edge-coupled? 0 (- (/ height 2)))))
    (define inward-sign (if (and native? at-end?) -1 1))
    (define placement
      (map list (world-vector (p* tangent inward-sign))
           (world-vector (p* side inward-sign)) normal (point3-list center)))
    (define direction (if edge-coupled? 'left 'up))
    (define terminal-gap (/ (if edge-coupled? gap height) scale))
    (define terminal-width (/ axial-length scale))
    (define terminal-depth (if edge-coupled? 0 (/ width scale)))
    (lambda (signal-sheet)
      (if termination?
          (add-lumped-element direction
                              #:resistance (line-port-request-impedance request)
                              #:placement placement
                              #:gap terminal-gap
                              #:width terminal-width
                              #:depth terminal-depth
                              #:line-termination? #t)
          (add-lumped-port direction
                           #:name (line-port-request-name request)
                           #:impedance (line-port-request-impedance request)
                           #:placement placement
                           #:gap terminal-gap
                           #:width terminal-width
                           #:depth terminal-depth
                           #:microstrip (and native? (list reference-offset segment-length
                                                           (planar-sheet-name signal-sheet)))))))
  (define ports (map prepare-port (reverse requests)))
  (define termination
    (and terminal (eq? (cdr terminal) 'z0)
         (prepare-port (line-port-request #f (model-impedance) #f (world (last points)) #f)
                       #t)))
  (define sheets
    (for/list ([trace (in-list traces)])
      (define outline (line-outline trace points path-directions (eq? kind 'tapered)))
      (define (on-layer p) (world p (line-trace-height trace)))
      (add-sheet/world-polygons
       #f (current-solid-material)
       (map (lambda (polygon) (map on-layer polygon)) (triangulate-outline outline))
       (list (map on-layer outline)) (apply point3 normal)
       #:trace-width (min (line-trace-start-width trace) (line-trace-end-width trace))
       #:taper-spacing (and (eq? kind 'tapered) height))))
  (for ([register (in-list ports)]) (register (first sheets)))
  (when terminal
    (cond
      [termination (termination (first sheets))]
      [short-normal
       (define endpoint (last points))
       (define side
         (p* (left-normal (last path-directions))
             (/ (apply min (map line-trace-end-width traces)) 2)))
       (define right (p- endpoint side))
       (define left (p+ endpoint side))
       (define bridge
         (list (world right (- height)) (world left (- height))
               (world left) (world right)))
       (add-sheet/world-polygons #f pec
                                 (list bridge) (list bridge)
                                 (apply point3 short-normal)
                                 #:precedence (add1 (or (planar-sheet-priority (first sheets)) 10))
                                 #:mesh-edges 'exact
                                 #:line-short? #t)]
      [else ((cdr terminal))]))
  sheets)
