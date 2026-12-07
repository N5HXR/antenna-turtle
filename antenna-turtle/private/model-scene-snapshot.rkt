#lang racket/base

(require racket/list
         "core.rkt")

(provide
 (struct-out model-scene-provider)
 (struct-out model-scene-capture)
 (struct-out model-scene-snapshot)
 (struct-out wire-scene-snapshot)
 wire-scene-snapshot->antenna-model
 transform-wire-scene-snapshot
 register-model-scene-provider!
 model-scene-providers
 capture-model-scene
 call-with-model-scene-snapshot
 model-scene-snapshot-ref
 model-scene-snapshot-update)

;; A provider owns one dynamically scoped part of a constructed model.
;; `install` receives captured state and a thunk, and must restore the prior
;; state even when that thunk escapes or raises. Unsupported providers still
;; register an active? predicate so capture fails before any solver work.
(struct model-scene-provider (name active? capture install supported?)
  #:transparent)
(struct model-scene-capture (provider value) #:transparent)
(struct model-scene-snapshot (captures) #:transparent)
(struct wire-scene-snapshot (vertices edges) #:transparent)

(define (freeze-wire-model model)
  (define clone (clone-antenna-model model))
  (wire-scene-snapshot
   (antenna-model-vertices clone)
   (antenna-model-edges clone)))

(define (wire-scene-snapshot->antenna-model snapshot)
  (unless (wire-scene-snapshot? snapshot)
    (raise-argument-error
     'wire-scene-snapshot->antenna-model "wire-scene-snapshot?" snapshot))
  (antenna-model (wire-scene-snapshot-vertices snapshot)
                 (wire-scene-snapshot-edges snapshot)))

(define (transform-wire-scene-snapshot snapshot [transform values]
                                       #:vertex-transform
                                       [vertex-transform #f])
  (unless (wire-scene-snapshot? snapshot)
    (raise-argument-error
     'transform-wire-scene-snapshot "wire-scene-snapshot?" snapshot))
  (freeze-wire-model
   (clone-antenna-model
    (wire-scene-snapshot->antenna-model snapshot)
    #:point-transform transform
    #:vertex-transform vertex-transform)))

(define providers '())

;; Introspection is deliberately read-only.  Geometry-stream consumers use
;; this inventory to prove that an active provider is either serialized or
;; diagnosed instead of silently disappearing from a snapshot.
(define (model-scene-providers) providers)

(define (provider-procedure who value arity description)
  (unless (and (procedure? value) (procedure-arity-includes? value arity))
    (raise-argument-error who description value)))

(define (register-model-scene-provider! provider)
  (unless (model-scene-provider? provider)
    (raise-argument-error
     'register-model-scene-provider! "model-scene-provider?" provider))
  (unless (symbol? (model-scene-provider-name provider))
    (raise-argument-error
     'register-model-scene-provider! "provider with a symbol name" provider))
  (provider-procedure 'register-model-scene-provider!
                      (model-scene-provider-active? provider) 0
                      "provider with a zero-argument active? procedure")
  (provider-procedure 'register-model-scene-provider!
                      (model-scene-provider-capture provider) 0
                      "provider with a zero-argument capture procedure")
  (provider-procedure 'register-model-scene-provider!
                      (model-scene-provider-install provider) 2
                      "provider with a two-argument install procedure")
  (unless (boolean? (model-scene-provider-supported? provider))
    (raise-argument-error
     'register-model-scene-provider! "provider with a boolean supported? field"
     provider))
  ;; Re-registering a name intentionally replaces its implementation. This is
  ;; how a later milestone can promote an unsupported sentinel to a provider.
  (set! providers
        (append
         (filter (lambda (existing)
                   (not (eq? (model-scene-provider-name existing)
                             (model-scene-provider-name provider))))
                 providers)
         (list provider)))
  (void))

(define (capture-model-scene)
  (define active-providers
    (filter (lambda (provider)
              ((model-scene-provider-active? provider)))
            providers))
  (define unsupported
    (filter (lambda (provider)
              (not (model-scene-provider-supported? provider)))
            active-providers))
  (when (pair? unsupported)
    (raise-arguments-error
     'capture-model-scene
     "the current model contains scene state that Model Shaker cannot yet preserve"
     "unsupported scene features"
     (map model-scene-provider-name unsupported)))
  (model-scene-snapshot
   (for/list ([provider (in-list active-providers)])
     (model-scene-capture
      provider ((model-scene-provider-capture provider))))))

(define (model-scene-snapshot-ref snapshot name [failure-result #f])
  (unless (model-scene-snapshot? snapshot)
    (raise-argument-error
     'model-scene-snapshot-ref "model-scene-snapshot?" snapshot))
  (define found
    (findf (lambda (capture)
             (eq? name
                  (model-scene-provider-name
                   (model-scene-capture-provider capture))))
           (model-scene-snapshot-captures snapshot)))
  (if found (model-scene-capture-value found) failure-result))

(define (model-scene-snapshot-update snapshot name transform)
  (unless (model-scene-snapshot? snapshot)
    (raise-argument-error
     'model-scene-snapshot-update "model-scene-snapshot?" snapshot))
  (unless (and (procedure? transform) (procedure-arity-includes? transform 1))
    (raise-argument-error
     'model-scene-snapshot-update "one-argument procedure" transform))
  (define found? #f)
  (define captures
    (for/list ([capture (in-list (model-scene-snapshot-captures snapshot))])
      (if (eq? name
               (model-scene-provider-name
                (model-scene-capture-provider capture)))
          (begin
            (set! found? #t)
            (model-scene-capture
             (model-scene-capture-provider capture)
             (transform (model-scene-capture-value capture))))
          capture)))
  (unless found?
    (raise-arguments-error
     'model-scene-snapshot-update "snapshot has no provider with that name"
     "name" name))
  (model-scene-snapshot captures))

(define (call-with-model-scene-snapshot snapshot thunk)
  (unless (model-scene-snapshot? snapshot)
    (raise-argument-error
     'call-with-model-scene-snapshot "model-scene-snapshot?" snapshot))
  (unless (and (procedure? thunk) (procedure-arity-includes? thunk 0))
    (raise-argument-error
     'call-with-model-scene-snapshot "zero-argument procedure" thunk))
  (let install-next ([captures (model-scene-snapshot-captures snapshot)])
    (if (null? captures)
        (thunk)
        (let* ([capture (car captures)]
               [provider (model-scene-capture-provider capture)])
          ((model-scene-provider-install provider)
           (model-scene-capture-value capture)
           (lambda () (install-next (cdr captures))))))))

;; The first provider is always the core wire graph, including an empty graph.
(register-model-scene-provider!
 (model-scene-provider
  'wires
  (lambda () #t)
  (lambda () (freeze-wire-model (current-antenna-model)))
  (lambda (snapshot thunk)
    ;; Each installation gets a fresh clone. A callback may use ordinary model
    ;; construction operations without mutating the frozen baseline or the
    ;; scene seen by a later attempt.
    (parameterize
        ([current-antenna-model
          (clone-antenna-model
           (wire-scene-snapshot->antenna-model snapshot))])
      (thunk)))
  #t))
