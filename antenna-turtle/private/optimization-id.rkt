#lang racket/base

(require racket/format
         racket/random)

(provide fresh-optimization-id)

;; Record identity must not depend on a storage backend or consume the pseudo-
;; random stream used by reproducible optimization strategies.
(define (fresh-optimization-id prefix)
  (define suffix
    (apply string-append
           (for/list ([byte (in-bytes (crypto-random-bytes 16))])
             (~r byte
                 #:base 16
                 #:min-width 2
                 #:pad-string "0"))))
  (string-append prefix "-" suffix))
