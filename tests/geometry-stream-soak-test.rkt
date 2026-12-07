#lang racket/base

(require rackunit
         racket/list
         racket/tcp
         "../antenna-turtle/main.rkt"
         "../antenna-turtle/private/geometry-stream-protocol.rkt")

(define (listener-port listener)
  (define-values (_local-host local-port _remote-host _remote-port)
    (tcp-addresses listener #t))
  local-port)

(define (accept/timeout listener [seconds 5])
  (define result (make-channel))
  (define worker
    (thread
     (lambda ()
       (define-values (input output) (tcp-accept listener))
       (channel-put result (cons input output)))))
  (define accepted (sync/timeout seconds result))
  (unless accepted
    (kill-thread worker)
    (fail-check "timed out waiting for geometry-stream recovery"))
  accepted)

(define (read-snapshot/timeout input [seconds 5])
  (define result (make-channel))
  (define worker
    (thread
     (lambda ()
       (channel-put
        result
        (let loop ([messages '()])
          (define message (read-geometry-stream-message input))
          (when (eof-object? message)
            (error 'geometry-stream-soak-test
                   "connection ended before snapshot.end"))
          (define updated (cons message messages))
          (if (eq? 'snapshot.end (geometry-stream-message-type message))
              (reverse updated)
              (loop updated)))))))
  (define messages (sync/timeout seconds result))
  (unless messages
    (kill-thread worker)
    (fail-check "timed out reading recovered geometry snapshot"))
  messages)

(test-case "large disconnected rebuild campaign stays responsive and recovers"
  ;; Reserve an unused loopback port, then deliberately leave it without a
  ;; listener while an optimization-sized sequence of models is constructed.
  (define reservation (tcp-listen 0 4 #t "127.0.0.1"))
  (define port (listener-port reservation))
  (tcp-close reservation)
  (dynamic-wind
    (lambda ()
      (geometry-stream-start! "127.0.0.1" port
                              #:queue-limit 4
                              #:retry-seconds 0.01))
    (lambda ()
      (define started (current-inexact-milliseconds))
      (for ([candidate (in-range 180)])
        (reset-model!)
        (model title (format "Soak candidate ~a" candidate)
               frequency 915
               wire-diameter 1/1000)
        (with-wire
          (for ([edge (in-range 10)])
            (move forward (+ 1/1000 (/ candidate 1000000))))))
      ;; Leave a small, unmistakable final scene for recovery verification.
      (reset-model!)
      (model title "Soak final candidate" frequency 915 wire-diameter 1/1000)
      (with-wire
        (for ([edge (in-range 7)])
          (move forward 1/100)))
      (define elapsed (- (current-inexact-milliseconds) started))
      (define expected-status (geometry-stream-status))
      (check-true (< elapsed 5000)
                  (format "model production blocked for ~a ms" elapsed))
      (check-true (positive? (hash-ref expected-status 'dropped)))

      ;; A viewer arriving after congestion must receive the current complete
      ;; scene, not a partial replay of the dropped candidate stream.
      (define listener (tcp-listen port 4 #t "127.0.0.1"))
      (dynamic-wind
        void
        (lambda ()
          (define connection (accept/timeout listener))
          (define input (car connection))
          (define output (cdr connection))
          (define messages (read-snapshot/timeout input))
          (define beginning
            (findf (lambda (message)
                     (eq? 'snapshot.begin
                          (geometry-stream-message-type message)))
                   messages))
          (define ending
            (findf (lambda (message)
                     (eq? 'snapshot.end
                          (geometry-stream-message-type message)))
                   messages))
          (check-not-false beginning)
          (check-not-false ending)
          (check-equal?
           (hash-ref (geometry-stream-message-payload beginning) 'generation)
           (hash-ref expected-status 'generation))
          (check-equal?
           (hash-ref (geometry-stream-message-payload beginning) 'revision)
           (hash-ref expected-status 'revision))
          (check-equal?
           (length
            (filter (lambda (message)
                      (eq? 'wire.add
                           (geometry-stream-message-type message)))
                    messages))
           7)
          (check-true
           (hash-ref (geometry-stream-message-payload ending) 'complete))
          (close-input-port input)
          (close-output-port output))
        (lambda () (tcp-close listener))))
    (lambda () (geometry-stream-stop!))))
