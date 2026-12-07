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

(define (accept/timeout listener [seconds 4])
  (define result (make-channel))
  (define worker
    (thread
     (lambda ()
       (define-values (input output) (tcp-accept listener))
       (channel-put result (cons input output)))))
  (define accepted (sync/timeout seconds result))
  (unless accepted
    (kill-thread worker)
    (fail-check "timed out waiting for geometry-stream connection"))
  accepted)

(define (read-through-snapshot input)
  (let loop ([messages '()])
    (define message (read-geometry-stream-message input))
    (when (eof-object? message)
      (fail-check "geometry stream disconnected before snapshot.end"))
    (define updated (cons message messages))
    (if (eq? (geometry-stream-message-type message) 'snapshot.end)
        (reverse updated)
        (loop updated))))

(define (message-of-type messages type)
  (findf (lambda (message)
           (eq? type (geometry-stream-message-type message)))
         messages))

(test-case "start is nonblocking when no viewer is available"
  (reset-model!)
  (define started (current-inexact-milliseconds))
  (geometry-stream-start! "127.0.0.1" 1 #:retry-seconds 0.05)
  (check-true (geometry-stream-enabled?))
  (check-true (< (- (current-inexact-milliseconds) started) 250))
  (check-true (hash-ref (geometry-stream-status) 'enabled))
  (geometry-stream-stop!)
  (check-false (geometry-stream-enabled?))
  (check-equal? (hash-ref (geometry-stream-status) 'state) 'stopped))

(test-case "connection and reconnect receive authoritative wire snapshots"
  (reset-model!)
  (model title "M2 wire snapshot" frequency 146 wire-diameter 2/1000)
  (with-wire (move forward 1 feed center))
  (define listener (tcp-listen 0 4 #t "127.0.0.1"))
  (dynamic-wind
    (lambda ()
      (geometry-stream-start!
       "127.0.0.1" (listener-port listener) #:retry-seconds 0.05))
    (lambda ()
      (define first-connection (accept/timeout listener))
      (define first-input (car first-connection))
      (define first-output (cdr first-connection))
      (define first-messages (read-through-snapshot first-input))
      (check-equal? (map geometry-stream-message-type first-messages)
                    '(hello snapshot.begin model.context wire.add snapshot.end))
      (define first-hello (first first-messages))
      (define first-session (geometry-stream-message-session first-hello))
      (define first-last-sequence
        (geometry-stream-message-sequence (last first-messages)))
      (define context
        (geometry-stream-message-payload
         (message-of-type first-messages 'model.context)))
      (check-equal? (hash-ref context 'title) "M2 wire snapshot")
      (define wire
        (geometry-stream-message-payload
         (message-of-type first-messages 'wire.add)))
      (check-equal? (hash-ref wire 'id) "wire:1")
      (check-equal? (hash-ref wire 'diameter_m) 0.002)
      (check-equal? (hash-ref (hash-ref wire 'feed) 'location) "center")
      (close-input-port first-input)
      (close-output-port first-output)

      ;; The heartbeat detects the closed viewer. Reconnection must retain the
      ;; producer session and continue sequence numbering, then send a complete
      ;; replacement snapshot without any modeling-thread intervention.
      (define second-connection (accept/timeout listener))
      (define second-input (car second-connection))
      (define second-output (cdr second-connection))
      (define second-messages (read-through-snapshot second-input))
      (check-equal? (geometry-stream-message-session (first second-messages))
                    first-session)
      (check-true
       (> (geometry-stream-message-sequence (first second-messages))
          first-last-sequence))
      (check-not-false (message-of-type second-messages 'wire.add))
      (close-input-port second-input)
      (close-output-port second-output))
    (lambda ()
      (geometry-stream-stop!)
      (tcp-close listener))))
