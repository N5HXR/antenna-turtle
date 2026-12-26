#lang racket/base

(require racket/file
         racket/list
         (prefix-in m: manifold)
         (only-in "core.rkt" point3-x point3-y point3-z)
         "solid-core.rkt")

(provide export-stl)

(define meters->millimeters 1000)
(define plane-tolerance-mm 1e-6)

(struct trough-face (axes position span) #:transparent)

(define point-coordinates (vector point3-x point3-y point3-z))
(define bound-coordinates (vector m:point3-x m:point3-y m:point3-z))

(define (sheet-coordinate point axis)
  (* meters->millimeters ((vector-ref point-coordinates axis) point)))

;; Planar sheet fill polygons can have either winding. Normalize each one
;; before combining them so overlaps fill instead of canceling.
(define (sheet-polygon/face polygon axes)
  (counterclockwise
   (for/list ([point (in-list polygon)])
     (list (sheet-coordinate point (first axes))
           (sheet-coordinate point (second axes))))))

(define (counterclockwise points)
  (define twice-area
    (for/sum ([a (in-list points)]
              [b (in-list (append (cdr points) (list (car points))))])
      (- (* (car a) (cadr b)) (* (cadr a) (car b)))))
  (if (negative? twice-area) (reverse points) points))

(define (conductive-sheet? sheet)
  (memq (em-material-kind (planar-sheet-material sheet))
        '(pec conductor conducting-sheet)))

(define (sheet-on-face? sheet face)
  (define axis (third (trough-face-axes face)))
  (for*/and ([polygon (in-list (planar-sheet-polygons sheet))]
             [point (in-list polygon)])
    (<= (abs (- (sheet-coordinate point axis) (trough-face-position face)))
        plane-tolerance-mm)))

(define (sheet-overlaps-face-bounds? sheet face minimum maximum)
  (define axes (trough-face-axes face))
  (define u (vector-ref bound-coordinates (first axes)))
  (define v (vector-ref bound-coordinates (second axes)))
  (for/or ([polygon (in-list (planar-sheet-polygons sheet))])
    (define points (sheet-polygon/face polygon axes))
    (define xs (map car points))
    (define ys (map cadr points))
    (and (< (apply min xs) (u maximum))
         (> (apply max xs) (u minimum))
         (< (apply min ys) (v maximum))
         (> (apply max ys) (v minimum)))))

(define (board-faces minimum maximum)
  ;; The cyclic axis order maps (u, v, normal) back to world coordinates
  ;; without changing winding. The first face is the top, used for SMA tapers.
  (for*/list ([axes (in-list '((0 1 2) (1 2 0) (2 0 1)))]
              [upper? (in-list '(#t #f))])
    (define n (vector-ref bound-coordinates (third axes)))
    (trough-face axes (n (if upper? maximum minimum))
                 (- (n maximum) (n minimum)))))

(define (trough-transform face depth)
  (define axes (trough-face-axes face))
  (define normal (third axes))
  (define start (- (trough-face-position face) depth))
  (for/list ([world-axis (in-range 3)])
    (append (for/list ([local-axis (in-list axes)])
              (if (= local-axis world-axis) 1 0))
            (list (if (= world-axis normal) start 0)))))

(define (port-extent port coordinate)
  (define center (* meters->millimeters (coordinate (port-feed-center port))))
  (define radius
    (* (/ meters->millimeters 2)
       (+ (* (abs (coordinate (lumped-port-transverse-u port))) (lumped-port-width port))
          (* (abs (coordinate (lumped-port-transverse-v port))) (lumped-port-depth port)))))
  (values center radius))

(define (edge-port-placement port minimum maximum)
  (define direction (lumped-port-direction port))
  (define terminal-z
    (* meters->millimeters
       (+ (point3-z (lumped-port-center port)) (/ (lumped-port-gap port) 2))))
  (and
   (<= (abs (- (abs (point3-z direction)) 1)) plane-tolerance-mm)
   (<= (abs (- terminal-z (m:point3-z maximum))) plane-tolerance-mm)
   (let-values ([(x rx) (port-extent port point3-x)]
                [(y ry) (port-extent port point3-y)])
     (define edges
       (filter
        values
        (for*/list ([along-x? (in-list '(#t #f))] [sign (in-list '(1 -1))])
          (define axis (if along-x? m:point3-x m:point3-y))
          (define cross-axis (if along-x? m:point3-y m:point3-x))
          (define normal (if along-x? x y))
          (define normal-radius (if along-x? rx ry))
          (define tangent (if along-x? y x))
          (define tangent-radius (if along-x? ry rx))
          (define edge (axis (if (= sign 1) minimum maximum)))
          (and (<= (abs (- (- normal (* sign normal-radius)) edge)) plane-tolerance-mm)
               (< (cross-axis minimum) (- tangent tangent-radius))
               (< (+ tangent tangent-radius) (cross-axis maximum))
               (list (lambda (inward lateral)
                       (define n (+ edge (* sign inward)))
                       (define t (+ tangent lateral))
                       (if along-x? (list n t) (list t n)))
                     tangent-radius
                     (- (axis maximum) (axis minimum)))))))
     (and (= (length edges) 1) (car edges)))))

(define (port-taper-wedges port foil placement end-width run guide-width own-section)
  (define half-end (/ end-width 2))
  (define extension 0.001)
  (define past-edge (- (+ guide-width extension)))
  (define point (first placement))
  (define half-feed (second placement))
  (unless (and (< half-end half-feed) (< run (third placement)))
    (raise-user-error 'export-stl
                      "port ~a needs a taper narrower than the port and shorter than the board"
                      (lumped-port-name port)))
  (define (rect low high)
    (own-section (m:polygon (list (point 0 low) (point run low)
                                  (point run high) (point 0 high)))))
  (define required (rect (- half-feed) half-feed))
  (define missing (own-section (m:cross-section-difference required foil)))
  (define guard
    (own-section (m:cross-section-difference
                  (rect (- (+ half-feed extension)) (+ half-feed extension))
                  required)))
  (define excess (own-section (m:cross-section-intersection guard foil)))
  (unless (and (< (m:cross-section-area missing) (* plane-tolerance-mm run))
               (< (m:cross-section-area excess) (* plane-tolerance-mm run)))
    (raise-user-error 'export-stl "port ~a needs a straight top trace matching its width across the taper"
                      (lumped-port-name port)))
  ;; Continue each wedge past the board edge so the guides open at the edge.
  (own-section
   (m:polygons
    (for/list ([side (in-list '(-1 1))])
      (counterclockwise
       (list (point past-edge (* side half-end))
             (point 0 (* side half-end))
             (point run (* side half-feed))
             (point run (* side (+ half-feed extension)))
             (point past-edge (* side (+ half-feed extension)))))))))

(define (taper-port-foil foil minimum maximum end-width run guide-width own-section)
  (define tapered
    (for/fold ([outline foil]) ([port (in-list (model-ports))])
      (define placement (edge-port-placement port minimum maximum))
      (if placement
          (own-section
           (m:cross-section-difference
            outline (port-taper-wedges port foil placement end-width run guide-width own-section)))
          outline)))
  (when (eq? tapered foil)
    (raise-user-error 'export-stl "no top-facing ports abut a single board edge"))
  tapered)

(define (select-trough-sheets selection)
  (define sheets (model-sheets))
  (if (eq? selection 'auto)
      (filter conductive-sheet? sheets)
      (for/list ([name (in-list selection)])
        (define sheet
          (or (findf (lambda (sheet) (equal? name (planar-sheet-name sheet))) sheets)
              (raise-user-error 'export-stl "no planar sheet named ~a" name)))
        (unless (conductive-sheet? sheet)
          (raise-user-error 'export-stl "sheet ~a must be conductive" name))
        sheet)))

(define (cut-foil-troughs board faces face-sheets width depth port-taper-width port-taper-length)
  (define-values (minimum maximum) (m:solid-bounds board))
  (define top (first faces))
  (when (and port-taper-width (null? (first face-sheets)))
    (raise-user-error 'export-stl "port tapers require conductive sheets on the top face"))
  (define sections '())
  (define cutters '())
  (define (own-section section)
    (set! sections (cons section sections))
    section)
  (define (own-cutter cutter)
    (set! cutters (cons cutter cutters))
    cutter)
  (dynamic-wind
    void
    (lambda ()
      (define grooved
        (for/fold ([solid board]) ([face (in-list faces)] [on-face (in-list face-sheets)]
                                   #:unless (null? on-face))
          (unless (< depth (trough-face-span face))
            (raise-user-error 'export-stl "trough depth must be less than the body thickness normal to the face"))
          (define original-foil
            (own-section
             (m:polygons
              (for/list ([polygon (in-list (append-map planar-sheet-polygons on-face))])
                (sheet-polygon/face polygon (trough-face-axes face))))))
          (define foil
            (if (and port-taper-width (eq? face top))
                (taper-port-foil original-foil minimum maximum
                                 port-taper-width port-taper-length width own-section)
                original-foil))
          (define expanded (own-section (m:cross-section-offset foil width #:join 'miter)))
          (define profile (own-section (m:cross-section-difference expanded foil)))
          (cond
            [(m:cross-section-empty? profile) solid]
            [else
             ;; The prism extends one depth on each side of the sheet plane,
             ;; so the boolean opens the groove from either side of the board.
             (define prism (own-cutter (m:extrude profile (* 2 depth))))
             (define cutter (own-cutter (m:transform prism (trough-transform face depth))))
             (define cut (own-cutter (m:difference solid cutter)))
             (if (< (m:solid-volume cut) (- (m:solid-volume solid) 1e-8)) cut solid)])))
      (unless (and (not (eq? grooved board)) (positive? (m:solid-volume grooved)))
        (raise-user-error 'export-stl "trough outlines must remove some material from the body"))
      (set! cutters (remq grooved cutters))
      grooved)
    (lambda ()
      (for-each m:solid-close! cutters)
      (for-each m:cross-section-close! sections))))

(define (export-stl path #:body [name #f]
                    #:bodies [body-names #f]
                    #:trough-sheets [trough-sheets '()]
                    #:trough-width [trough-width 0.4]
                    #:trough-depth [trough-depth 0.25]
                    #:port-taper-width [port-taper-width #f]
                    #:port-taper-length [port-taper-length 3])
  (unless (path-string? path)
    (raise-argument-error 'export-stl "path-string?" path))
  (unless (or (not name) (symbol? name))
    (raise-argument-error 'export-stl "(or/c symbol? #f)" name))
  (unless (or (not body-names) (eq? body-names 'all)
              (and (list? body-names) (pair? body-names) (andmap symbol? body-names)))
    (raise-argument-error 'export-stl "(or/c #f 'all (non-empty-listof symbol?))" body-names))
  (when (and name body-names)
    (raise-user-error 'export-stl "use either #:body or #:bodies"))
  (unless (or (eq? trough-sheets 'auto)
              (and (list? trough-sheets)
                   (andmap (lambda (name) (or (symbol? name) (string? name))) trough-sheets)))
    (raise-argument-error 'export-stl "(or/c 'auto (listof (or/c symbol? string?)))" trough-sheets))
  (when (and port-taper-width (null? trough-sheets))
    (raise-user-error 'export-stl "port tapers require #:trough-sheets"))
  (for ([dimension (in-list (list trough-width trough-depth
                                  (or port-taper-width 1) port-taper-length))]
        [keyword (in-list '("trough width" "trough depth" "port taper width" "port taper length"))])
    (unless (and (real? dimension) (rational? dimension) (positive? dimension))
      (raise-arguments-error 'export-stl "expected a positive finite dimension in millimeters"
                             keyword dimension)))
  (define bodies (model-bodies))
  (define (find-body name)
    (or (findf (lambda (body) (eq? (solid-body-name body) name)) bodies)
        (raise-user-error 'export-stl "no solid body named ~a" name)))
  (define selected-bodies
    (cond
      [name (list (find-body name))]
      [(list? body-names) (map find-body (remove-duplicates body-names))]
      [(null? bodies) (raise-user-error 'export-stl "the model has no solid bodies")]
      [(or (eq? body-names 'all) (null? (cdr bodies))) bodies]
      [else (raise-user-error 'export-stl
                             "use #:body to select a solid or #:bodies 'all to export every solid")]))
  (define owned '())
  (define (own solid)
    (unless (memq solid owned) (set! owned (cons solid owned)))
    solid)
  (dynamic-wind
    void
    (lambda ()
      ;; Model solids use meters. Slicers normally read unitless STL as millimeters.
      (define scaled
        (for/list ([body (in-list selected-bodies)])
          (own (m:scale (solid-body-solid body) meters->millimeters))))
      (define printable
        (cond
          [(null? trough-sheets) scaled]
          [else
           (define selected (select-trough-sheets trough-sheets))
           (define matched (make-hasheq))
           (define cut-boards
             (for/list ([board (in-list scaled)])
               (define-values (minimum maximum) (m:solid-bounds board))
               (define faces (board-faces minimum maximum))
               (define face-sheets
                 (for/list ([face (in-list faces)])
                   (for/list ([sheet (in-list selected)]
                              #:when (and (sheet-on-face? sheet face)
                                          (sheet-overlaps-face-bounds? sheet face minimum maximum)))
                     (hash-set! matched sheet #t)
                     sheet)))
               (if (andmap null? face-sheets)
                   board
                   (own (cut-foil-troughs board faces face-sheets trough-width trough-depth
                                          port-taper-width port-taper-length)))))
           (unless (eq? trough-sheets 'auto)
             (for ([sheet (in-list selected)] #:unless (hash-has-key? matched sheet))
               (raise-user-error 'export-stl
                                 "sheet ~a must overlap an exterior face of a selected body"
                                 (planar-sheet-name sheet))))
           (when (zero? (hash-count matched))
             (raise-user-error 'export-stl "no conductive sheets found on the body's exterior faces"))
           cut-boards]))
      (define combined
        (if (null? (cdr printable)) (car printable) (own (apply m:union printable))))
      (call-with-atomic-output-file path
        (lambda (out _temporary-path)
          (m:write-stl combined out))))
    (lambda () (for-each m:solid-close! owned)))
  path)
