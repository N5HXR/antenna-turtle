#lang racket/base

(provide
 (struct-out exn:fail:model-shake)
 raise-model-shake-failure
 call-with-model-shake-failure-category)

;; Preserve a machine-readable failure class while retaining the original
;; exception for interactive inspection and future persistent stores.
(struct exn:fail:model-shake exn:fail (category cause) #:transparent)

(define (raise-model-shake-failure category cause)
  (unless (symbol? category)
    (raise-argument-error 'raise-model-shake-failure "symbol?" category))
  (unless (exn:fail? cause)
    (raise-argument-error 'raise-model-shake-failure "exn:fail?" cause))
  (raise
   (exn:fail:model-shake
    (exn-message cause)
    (exn-continuation-marks cause)
    category cause)))

(define (call-with-model-shake-failure-category category thunk)
  (with-handlers ([exn:fail:model-shake? raise]
                  [exn:fail?
                   (lambda (error)
                     (raise-model-shake-failure category error))])
    (thunk)))
