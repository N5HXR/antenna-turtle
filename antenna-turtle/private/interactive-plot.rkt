#lang racket/base

;; Racket Plot's public mouse callback replaces its built-in zoom handler.
;; The containing canvas handles the data cursor and filters idle pointer
;; motion. The plot snip still handles left-button zoom gestures.

(require racket/class
         racket/format
         racket/gui/base
         racket/list
         mrlib/snip-canvas
         plot
         plot/snip
         "plot-cursor.rkt"
         "plot-window-controls.rkt")

(provide show-interactive-plot)

(define data-cursor-canvas%
  (class snip-canvas%
    (init parent make-snip)
    (init-field series label-proc status-canvas
                cursor-rule? cursor-fill-color)

    (define/private (update-data-cursor event)
      (define snip (send this get-snip))
      (when snip
        (define editor (send this get-editor))
        (define-values (editor-x editor-y)
          (send editor dc-location-to-editor-location
                (send event get-x)
                (send event get-y)))
        (define snip-x (box 0))
        (define snip-y (box 0))
        (when (send editor get-snip-location snip snip-x snip-y)
          (define local-x (- editor-x (unbox snip-x)))
          (define local-y (- editor-y (unbox snip-y)))
          (define selection
            (nearest-cursor-sample
             series local-x local-y
             (lambda (point) (send snip plot->dc point))))
          (when selection
            (define selected-series
              (cursor-selection-series selection))
            (define selected-point
              (cursor-selection-point selection))
            (define plot-point
              (vector (vector-ref selected-point 0)
                      (vector-ref selected-point 1)))
            (send status-canvas set-content
                  (label-proc selected-series selected-point))
            (send snip set-overlay-renderers
                  (append
                   (if cursor-rule?
                       (list
                        (vrule (vector-ref selected-point 0)
                               #:color (cursor-series-color selected-series)
                               #:style 'dot))
                       '())
                   (list
                    (points (list plot-point)
                            #:sym 'circle5
                            #:color (cursor-series-color selected-series)
                            #:fill-color cursor-fill-color
                            #:size 9
                            #:line-width 2))))))))

    (define/override (on-event event)
      (define event-type (send event get-event-type))
      (cond
        [(eq? event-type 'right-down)
         (update-data-cursor event)]
        [(and (eq? event-type 'motion)
              (send event get-right-down))
         (update-data-cursor event)]
        ;; Leave the most recent label pinned when the button is released.
        [(eq? event-type 'right-up) (void)]
        ;; Plot shows its centered zoom instructions on mouse motion with
        ;; no left button held. Forward the motion only during a zoom drag.
        [(and (eq? event-type 'motion)
              (not (send event get-left-down)))
         (void)]
        [else (super on-event event)]))

    (super-new [parent parent]
               [make-snip make-snip]
               [horiz-margin 5]
               [vert-margin 5]
               [horizontal-inset 5]
               [vertical-inset 5])))

(define (show-interactive-plot renderer-tree series label-proc
                               #:title [title #f]
                               #:x-label [x-label #f]
                               #:y-label [y-label #f]
                               #:x-min [x-min #f]
                               #:x-max [x-max #f]
                               #:y-min [y-min #f]
                               #:y-max [y-max #f]
                               #:aspect-ratio [aspect-ratio #f]
                               #:legend-anchor [legend-anchor 'bottom-right]
                               #:legend-items [legend-items '()]
                               #:legend? [legend? #f]
                               #:groups [groups #f]
                               #:group-y-range [group-y-range #f]
                               #:y-bounds-control? [y-bounds-control? #f]
                               #:axes? [axes? #t]
                               #:cursor-rule? [cursor-rule? #t]
                               #:r-ticks [r-ticks #f]
                               #:theme [theme 'light])
  (unless (memq theme '(light dark))
    (raise-argument-error
     'show-interactive-plot "(or/c 'light 'dark)" theme))
  (unless (boolean? legend?)
    (raise-argument-error 'show-interactive-plot "boolean?" legend?))
  (unless (boolean? y-bounds-control?)
    (raise-argument-error
     'show-interactive-plot "boolean?" y-bounds-control?))
  (when (and y-bounds-control? (not (and groups group-y-range)))
    (raise-arguments-error
     'show-interactive-plot
     "Y-bound controls require selectable groups and a range procedure"))
  (define dark? (eq? theme 'dark))
  (define background (if dark? "black" "white"))
  (define foreground (if dark? "white" "black"))
  (define width (plot-width))
  (define height (plot-height))
  (define frame
    (new frame%
         [label (if title (format "Plot: ~a" title) "Plot")]
         [width (+ width 20)]
         [height (+ height 92)]))
  (define root (new vertical-panel% [parent frame] [spacing 0]))
  (define main
    (new horizontal-panel%
         [parent root]
         [spacing 3]
         [stretchable-width #t]
         [stretchable-height #t]))
  (define status
    (new status-canvas%
         [parent root]
         [background background]
         [foreground foreground]))
  (define group-enabled (make-hash))
  (when groups
    (for ([group (in-list groups)])
      (hash-set! group-enabled (hash-ref group 'key) #t)))
  (define (enabled-groups)
    (if groups
        (filter (lambda (group)
                  (hash-ref group-enabled (hash-ref group 'key) #f))
                groups)
        '()))
  (define (active-renderers)
    (if groups
        (append-map (lambda (group) (hash-ref group 'renderers))
                    (enabled-groups))
        renderer-tree))
  (define (active-series)
    (if groups
        (filter-map (lambda (group) (hash-ref group 'series #f))
                    (enabled-groups))
        series))
  (define fixed-group-y-range
    (and y-bounds-control? (group-y-range (enabled-groups))))
  (define (active-y-range)
    (cond
      [y-bounds-control? fixed-group-y-range]
      [(and groups group-y-range) (group-y-range (enabled-groups))]
      [else #f]))
  (define (make-snip requested-width requested-height)
    (define dynamic-range (active-y-range))
    (parameterize ([plot-background background]
                   [plot-foreground foreground]
                   [plot-legend-font-size (* 0.6 (plot-font-size))]
                   [plot-x-axis? axes?]
                   [plot-y-axis? axes?]
                   [plot-x-far-axis? axes?]
                   [plot-y-far-axis? axes?]
                   [plot-r-ticks (or r-ticks (plot-r-ticks))])
      (plot-snip (active-renderers)
                 #:width requested-width
                 #:height requested-height
                 #:title title
                 #:x-label x-label
                 #:y-label y-label
                 #:x-min x-min
                 #:x-max x-max
                 #:y-min (if (and groups group-y-range)
                             (and dynamic-range (first dynamic-range))
                             y-min)
                 #:y-max (if (and groups group-y-range)
                             (and dynamic-range (second dynamic-range))
                             y-max)
                 #:aspect-ratio aspect-ratio
                 ;; Legends live in a separate collapsible panel so neither
                 ;; their size nor their visibility can cover plotted data.
                 #:legend-anchor 'no-legend)))
  (define plot-canvas #f)
  (define (new-plot-canvas!)
    (set! plot-canvas
          (new data-cursor-canvas%
               [parent main]
               [make-snip make-snip]
               [series (active-series)]
               [label-proc label-proc]
               [status-canvas status]
               [cursor-rule? cursor-rule?]
               [cursor-fill-color background])))
  (define (refresh-plot!)
    (when plot-canvas
      (define previous plot-canvas)
      (send main change-children
            (lambda (children) (remq previous children))))
    (new-plot-canvas!)
    ;; A newly created child is appended after the legend. Keep the plot at the
    ;; left so toggling a series does not rearrange the window.
    (send main change-children
          (lambda (children)
            (cons plot-canvas (remq plot-canvas children)))))
  (new-plot-canvas!)
  (define legend-panel
    (and (pair? legend-items)
         (make-legend-panel main legend-items
                            #:background background
                            #:foreground foreground
                            #:selectable? (and groups #t)
                            #:selected?
                            (lambda (item)
                              (if groups
                                  (hash-ref group-enabled
                                            (plot-legend-item-label item) #t)
                                  #t))
                            #:on-toggle
                            (lambda (item enabled?)
                              (when groups
                                (hash-set! group-enabled
                                           (plot-legend-item-label item)
                                           enabled?)
                                (refresh-plot!))))))
  (when legend-panel
    (set-container-child-visible! main legend-panel legend?))
  (define controls
    (new horizontal-panel%
         [parent root]
         [alignment '(left center)]
         [border 4]
         [stretchable-height #f]))
  (new message% [parent controls] [label "Antenna Turtle"])
  (new horizontal-pane%
       [parent controls]
       [stretchable-width #t]
       [stretchable-height #f])
  (define y-min-field #f)
  (define y-max-field #f)
  (define (bound-text value)
    (~r value #:precision 6))
  (define (update-bound-fields!)
    (when (and y-min-field y-max-field fixed-group-y-range)
      (send y-min-field set-value (bound-text (first fixed-group-y-range)))
      (send y-max-field set-value (bound-text (second fixed-group-y-range)))))
  (define (valid-bound-value value)
    (and (real? value) (rational? value)))
  (when y-bounds-control?
    (set! y-min-field
          (new text-field%
               [parent controls]
               [label "Y min"]
               [init-value (bound-text (first fixed-group-y-range))]
               [min-width 120]
               [stretchable-width #f]))
    (set! y-max-field
          (new text-field%
               [parent controls]
               [label "Y max"]
               [init-value (bound-text (second fixed-group-y-range))]
               [min-width 120]
               [stretchable-width #f]))
    (new button%
         [parent controls]
         [label "Apply"]
         [callback
          (lambda (_control _event)
            (define low (string->number (send y-min-field get-value)))
            (define high (string->number (send y-max-field get-value)))
            (if (and (valid-bound-value low)
                     (valid-bound-value high)
                     (< low high))
                (begin
                  (set! fixed-group-y-range (list low high))
                  (refresh-plot!))
                (send status set-content
                      (list "Y bounds must be finite numbers with minimum < maximum."
                            "The current plot range was not changed."))))])
    (new button%
         [parent controls]
         [label "Fit visible"]
         [callback
          (lambda (_control _event)
            (define fitted (group-y-range (enabled-groups)))
            (when fitted
              (set! fixed-group-y-range fitted)
              (update-bound-fields!)
              (refresh-plot!)))]))
  (when legend-panel
    (new check-box%
         [parent controls]
         [label "Show legend"]
         [value legend?]
         [callback
          (lambda (control _event)
            (set-container-child-visible!
             main legend-panel (send control get-value)))]))
  (send frame show #t)
  (void))
