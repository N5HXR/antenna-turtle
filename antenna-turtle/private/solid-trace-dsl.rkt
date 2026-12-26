#lang racket

(require "solid-primitives.rkt"
         "solid-trace.rkt"
         (for-syntax racket/base syntax/parse))

(provide with-traces with-microstrip with-broadside-pair with-tapered-pair
         with-differential-pair with-coupled-lines
         terminate-line at-line-end)

(begin-for-syntax
  (define (name-expression value)
    (if (identifier? value) #`'#,(syntax-e value) value))
  (define (optional-keyword settings key keyword [convert values])
    (if (hash-has-key? settings key)
        (list keyword (convert (hash-ref settings key)))
        '())))

(define-syntax (with-traces stx)
  (syntax-parse stx
    [(_ width:expr item ...)
     (define items (syntax->list #'(item ...)))
     (define allowed '(name material thickness priority precedence join miter-limit mesh-edges))
     (define settings (make-hasheq))
     (define body
       (let loop ([remaining items])
         (cond
           [(and (pair? remaining)
                 (identifier? (car remaining))
                 (memq (syntax-e (car remaining)) allowed))
            (when (null? (cdr remaining))
              (raise-syntax-error 'with-traces
                                  "setting is missing its value" stx
                                  (car remaining)))
            (define key (syntax-e (car remaining)))
            (when (hash-has-key? settings key)
              (raise-syntax-error 'with-traces
                                  "setting may be specified only once" stx
                                  (car remaining)))
            (hash-set! settings key (cadr remaining))
            (loop (cddr remaining))]
           [else remaining])))
     (when (null? body)
       (raise-syntax-error 'with-traces
                           "at least one turtle expression is required" stx))
     (when (and (hash-has-key? settings 'priority)
                (hash-has-key? settings 'precedence))
       (raise-syntax-error 'with-traces
                           "use either priority or precedence, not both" stx))
     (define join
       (if (hash-has-key? settings 'join)
           (let ([value (hash-ref settings 'join)])
             (unless (and (identifier? value)
                          (memq (syntax-e value) '(miter bevel)))
               (raise-syntax-error 'with-traces
                                   "join must be miter or bevel" stx value))
             #`'#,(syntax-e value))
           #''miter))
     (define mesh-edges
       (hash-ref settings 'mesh-edges (lambda () #'metal)))
     (unless (memq (syntax-e mesh-edges) '(exact metal))
       (raise-syntax-error 'with-traces "mesh-edges must be exact or metal"
                           stx mesh-edges))
     (with-syntax ([(body-form ...) body])
       #`(call-with-traces
          width (lambda () body-form ...)
          #,@(optional-keyword settings 'name #'#:name name-expression)
          #:material #,(hash-ref settings 'material #'(current-solid-material))
          #,@(optional-keyword settings 'thickness #'#:thickness)
          #,@(append (optional-keyword settings 'priority #'#:precedence)
                     (optional-keyword settings 'precedence #'#:precedence))
          #:join #,join
          #:mesh-edges '#,(syntax-e mesh-edges)
          #,@(optional-keyword settings 'miter-limit #'#:miter-limit)))]
    [(_ . _)
     (raise-syntax-error
      'with-traces
      "expected (with-traces WIDTH setting value ... body ...)" stx)]))

(define-syntax (with-microstrip stx)
  (syntax-parse stx
    [(_ width:expr (~optional (~seq (~datum spacing) height:expr)
                              #:defaults ([height #'#f])) body ...+)
     #'(call-with-transmission-line 'microstrip (list width) #f
                                    (lambda () body ...) #:spacing height)]))

(define-syntax (with-broadside-pair stx)
  (syntax-parse stx
    [(_ width:expr (~optional (~seq (~datum spacing) height:expr)
                              #:defaults ([height #'#f])) body ...+)
     #'(call-with-transmission-line 'broadside (list width) #f
                                    (lambda () body ...) #:spacing height)]))

(define-syntax (with-tapered-pair stx)
  (syntax-parse stx
    [(_ bottom-start:expr top-start:expr bottom-end:expr top-end:expr
        (~optional (~seq (~datum spacing) height:expr) #:defaults ([height #'#f]))
        body ...+)
     #'(call-with-transmission-line 'tapered
                                    (list bottom-start top-start bottom-end top-end)
                                    #f (lambda () body ...) #:spacing height)]))

(define-syntax-rule (with-differential-pair width gap body ...)
  (call-with-transmission-line 'differential (list width width) gap
                               (lambda () body ...)))

(define-syntax (with-coupled-lines stx)
  (syntax-parse stx
    [(_ left-width:expr right-width:expr gap:expr
        (~optional (~seq (~datum spacing) height:expr) #:defaults ([height #'#f]))
        body ...+)
     #'(call-with-transmission-line 'coupled (list left-width right-width) gap
                                    (lambda () body ...) #:spacing height)]))

(define-syntax (terminate-line stx)
  (syntax-parse stx
    [(_ (~datum short)) #'(record-line-end! 'terminate-line 'short)]
    [(_ (~datum z0)) #'(record-line-end! 'terminate-line 'z0)]
    [(_ . _) (raise-syntax-error 'terminate-line "expected (terminate-line short) or (terminate-line z0)" stx)]))

(define-syntax-rule (at-line-end body first-rest ...)
  (record-line-end! 'at-line-end (lambda () body first-rest ...)))
