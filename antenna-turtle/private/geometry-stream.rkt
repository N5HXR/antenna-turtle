#lang racket/base

(require racket/async-channel
         racket/list
         racket/tcp
         "core.rkt"
         "geometry-stream-protocol.rkt")

(provide
 geometry-stream-start!
 geometry-stream-stop!
 geometry-stream-enabled?
 geometry-stream-status
 geometry-stream-send-snapshot!)

(struct stream-record (type payload) #:transparent)
(struct captured-snapshot (generation revision records) #:transparent)
(struct incremental-command (generation revision records) #:transparent)
(struct narrative-command (generation revision records) #:transparent)
(struct stream-runtime
  (host port session retry-seconds commands custodian worker
        sequence generation revision snapshot state dropped last-error
        previous-handler installed-handler operation)
  #:mutable
  #:transparent)

(define runtime-lock (make-semaphore 1))
(define active-runtime #f)

(define (with-runtime-lock thunk)
  (call-with-semaphore runtime-lock thunk))

(define (finite-json-number value)
  (if (exact-integer? value) value (exact->inexact value)))

(define (nullable-number value)
  (if value (finite-json-number value) 'null))

(define (name->json value)
  (cond
    [(not value) 'null]
    [(symbol? value) (symbol->string value)]
    [(string? value) value]
    [else (format "~a" value)]))

(define (point->jsexpr point)
  (list (finite-json-number (point3-x point))
        (finite-json-number (point3-y point))
        (finite-json-number (point3-z point))))

(define (vertex->jsexpr value)
  (hasheq
   'id (format "vertex:~a" (vertex-id value))
   'position_m (point->jsexpr (vertex-point value))))

(define (feed->jsexpr edge)
  (if (wire-edge-feed? edge)
      (hasheq
       'location (name->json (wire-edge-feed-location edge))
       'name (name->json (wire-edge-feed-name edge))
       'amplitude (finite-json-number (wire-edge-feed-amplitude edge))
       'phase_degrees (finite-json-number (wire-edge-feed-phase edge)))
      'null))

(define (coating->jsexpr edge)
  (define coating (wire-edge-coating edge))
  (if coating
      (hasheq
       'outside_diameter_m
       (finite-json-number (wire-coating-spec-outside-diameter coating))
       'material
       (geometry-stream-material->jsexpr
        (wire-coating-spec-material coating)))
      'null))

(define (provenance->jsexpr edge)
  (define provenance (wire-edge-provenance-of edge))
  (hasheq
   'authored_id (format "wire:~a"
                        (wire-edge-provenance-authored-id provenance))
   'part_index (wire-edge-provenance-part-index provenance)
   'part_count (wire-edge-provenance-part-count provenance)))

(define (wire-edge->jsexpr edge)
  (hasheq
   'id (format "wire:~a" (wire-edge-id edge))
   'start (vertex->jsexpr (wire-edge-start edge))
   'end (vertex->jsexpr (wire-edge-end edge))
   'diameter_m (finite-json-number (wire-edge-diameter edge))
   'material (geometry-stream-material->jsexpr (wire-edge-material edge))
   'coating (coating->jsexpr edge)
   'feed (feed->jsexpr edge)
   'maximum_segment_length_m
   (nullable-number (wire-edge-maximum-segment-length edge))
   'path_marks (map name->json (wire-edge-path-marks edge))
   'shake_protected (wire-edge-shake-protected? edge)
   'provenance (provenance->jsexpr edge)))

(define (capture-snapshot generation revision)
  ;; Convert the live mutable graph completely on the caller's thread. The
  ;; network worker receives only immutable JSON-compatible values.
  (define wire-payloads
    (for/list ([edge (in-list (model-edges))])
      (wire-edge->jsexpr edge)))
  (captured-snapshot
   generation revision
   (append
    (list
     (stream-record
      'snapshot.begin
      (hasheq 'generation generation
              'revision revision
              'object_counts (hasheq 'wires (length wire-payloads))))
     (stream-record 'model.context (current-model-context-jsexpr)))
    (for/list ([payload (in-list wire-payloads)])
      (stream-record 'wire.add payload))
    (list
     (stream-record
      'snapshot.end
      (hasheq 'generation generation
              'revision revision
              'complete #t))))))

(define (fresh-session-id)
  (symbol->string (gensym 'geometry-session-)))

(define (runtime-update! runtime updater)
  (with-runtime-lock (lambda () (updater runtime))))

(define (runtime-snapshot-copy runtime)
  (with-runtime-lock (lambda () (stream-runtime-snapshot runtime))))

(define (next-sequence! runtime)
  (with-runtime-lock
   (lambda ()
     (define value (stream-runtime-sequence runtime))
     (set-stream-runtime-sequence! runtime (add1 value))
     value)))

(define (write-record! runtime output type payload)
  (write-geometry-stream-message
   (make-geometry-stream-message
    (stream-runtime-session runtime)
    (next-sequence! runtime)
    type payload)
   output))

(define (write-snapshot! runtime output snapshot)
  (for ([record (in-list (captured-snapshot-records snapshot))])
    (write-record! runtime output
                   (stream-record-type record)
                   (stream-record-payload record))))

(define (write-records! runtime output records)
  (for ([record (in-list records)])
    (write-record! runtime output
                   (stream-record-type record)
                   (stream-record-payload record))))

(define (record-runtime-error! runtime error)
  (runtime-update!
   runtime
   (lambda (current)
     (set-stream-runtime-state! current 'retrying)
     (set-stream-runtime-last-error! current (exn-message error)))))

(define (record-publish-error! runtime error)
  (when runtime
    (runtime-update!
     runtime
     (lambda (current)
       (set-stream-runtime-dropped!
        current (add1 (stream-runtime-dropped current)))
       (set-stream-runtime-last-error! current (exn-message error))))))

(define (set-runtime-state! runtime state [error #f])
  (runtime-update!
   runtime
   (lambda (current)
     (set-stream-runtime-state! current state)
     (set-stream-runtime-last-error! current error))))

(define (connected-loop runtime input output sent-generation sent-revision)
  (let loop ([sent-generation sent-generation]
             [sent-revision sent-revision])
    (define command
      (sync/timeout
       (stream-runtime-retry-seconds runtime)
       (stream-runtime-commands runtime)))
    (define latest (runtime-snapshot-copy runtime))
    (define latest-generation (captured-snapshot-generation latest))
    (define latest-revision (captured-snapshot-revision latest))
    (cond
      [(eq? command 'stop) (void)]
      [(incremental-command? command)
       (define generation (incremental-command-generation command))
       (define revision (incremental-command-revision command))
       (cond
         ;; Stale queue entries are already represented by the snapshot sent
         ;; at connection time or by a later authoritative mutation.
         [(or (< generation sent-generation)
              (and (= generation sent-generation)
                   (<= revision sent-revision)))
          (loop sent-generation sent-revision)]
         [(or (and (= generation sent-generation)
                   (= revision (add1 sent-revision)))
              (and (= generation (add1 sent-generation))
                   (= revision 0)))
          (write-records! runtime output
                          (incremental-command-records command))
          (loop generation revision)]
         [else
          ;; A bounded-queue drop or generation gap is repaired with a full
          ;; replacement snapshot before any further incremental work.
          (write-snapshot! runtime output latest)
          (loop latest-generation latest-revision)])]
      [(narrative-command? command)
       ;; Gesture narration describes the scene revision that was current
       ;; when the gesture happened. Do not replay stale animation after a
       ;; reconnecting viewer has already received a newer full snapshot.
       (when (and (= (narrative-command-generation command) sent-generation)
                  (= (narrative-command-revision command) sent-revision))
         (write-records! runtime output (narrative-command-records command)))
       (loop sent-generation sent-revision)]
      [(or (> latest-generation sent-generation)
           (and (= latest-generation sent-generation)
                (> latest-revision sent-revision)))
       (write-snapshot! runtime output latest)
       (loop latest-generation latest-revision)]
      [else
       ;; Heartbeats make a passive connection failure observable even while
       ;; the model is idle. A failed write transfers control to reconnect.
       (write-record!
        runtime output 'heartbeat
        (hasheq 'generation latest-generation
                'revision latest-revision))
       (loop sent-generation sent-revision)])))

(define (run-worker runtime)
  (let reconnect ()
    (set-runtime-state! runtime 'connecting)
    (with-handlers
        ([exn:break? void]
         [exn:fail?
          (lambda (error)
            (record-runtime-error! runtime error)
            (define command
              (sync/timeout
               (stream-runtime-retry-seconds runtime)
               (stream-runtime-commands runtime)))
            (unless (eq? command 'stop) (reconnect)))])
      (define-values (input output)
        (tcp-connect (stream-runtime-host runtime)
                     (stream-runtime-port runtime)))
      (dynamic-wind
        (lambda () (set-runtime-state! runtime 'connected))
        (lambda ()
          (define hello-sequence (next-sequence! runtime))
          (write-geometry-stream-message
           (make-geometry-stream-hello
            (stream-runtime-session runtime) hello-sequence)
           output)
          (define snapshot (runtime-snapshot-copy runtime))
          (write-snapshot! runtime output snapshot)
          (connected-loop runtime input output
                          (captured-snapshot-generation snapshot)
                          (captured-snapshot-revision snapshot)))
        (lambda ()
          (close-input-port input)
          (close-output-port output)))
      (reconnect))))

(define (valid-port? value)
  (and (exact-integer? value) (<= 1 value 65535)))

(define (enqueue-command! runtime command)
  (unless
      (sync/timeout 0
                    (async-channel-put-evt
                     (stream-runtime-commands runtime) command))
    (runtime-update!
     runtime
     (lambda (current)
       (set-stream-runtime-dropped!
        current (add1 (stream-runtime-dropped current))))))
  (void))

(define (active-runtime-copy)
  (with-runtime-lock (lambda () active-runtime)))

(define (next-operation-id! runtime)
  (with-runtime-lock
   (lambda ()
     (define next (add1 (stream-runtime-operation runtime)))
     (set-stream-runtime-operation! runtime next)
     (format "operation:~a" next))))

(define (publish-narrative! event arguments)
  (define runtime (active-runtime-copy))
  (when runtime
    (define operation (next-operation-id! runtime))
    (define kind (symbol->string event))
    (define detail
      (case event
        [(move)
         (hasheq 'operation operation
                 'from_m (point->jsexpr (first arguments))
                 'to_m (point->jsexpr (second arguments))
                 'wire_active (current-wire-active?))]
        [(turn)
         (hasheq 'operation operation
                 'degrees (finite-json-number (first arguments))
                 'axis (map finite-json-number (rest arguments)))]
        [else
         (hasheq 'operation operation
                 'position_m (point->jsexpr (current-position)))]))
    (define narrative-type
      (case event
        [(move) 'turtle.move]
        [(turn) 'turtle.turn]
        [(push) 'turtle.push]
        [(pop) 'turtle.pop]
        [else 'turtle.state]))
    (enqueue-command!
     runtime
     (narrative-command
      (stream-runtime-generation runtime)
      (stream-runtime-revision runtime)
      (list
       (stream-record 'operation.begin
                      (hasheq 'id operation 'kind kind))
       (stream-record narrative-type detail)
       (stream-record 'operation.end
                      (hasheq 'id operation 'kind kind)))))))

(define (make-stream-handler previous)
  (lambda (event . arguments)
    (when previous (apply previous event arguments))
    ;; A disconnected or malformed stream must never affect geometry.
    (with-handlers ([exn:fail?
                     (lambda (error)
                       (record-publish-error! (active-runtime-copy) error))])
      (publish-narrative! event arguments))))

(define (authoritative-payload payload generation revision)
  (hash-set (hash-set payload 'generation generation)
            'revision revision))

(define (publish-model-event/unsafe! event value)
  (define runtime (active-runtime-copy))
  (when runtime
    (define old-generation (stream-runtime-generation runtime))
    (define old-revision (stream-runtime-revision runtime))
    (define generation
      (if (eq? event 'model-reset) (add1 old-generation) old-generation))
    (define revision
      (if (eq? event 'model-reset) 0 (add1 old-revision)))
    ;; Capture a complete recovery image on the modeling thread before the
    ;; worker can observe the new revision.
    (define snapshot (capture-snapshot generation revision))
    (define records
      (case event
        [(wire-added)
         (list
          (stream-record
           'wire.add
           (authoritative-payload
            (wire-edge->jsexpr value) generation revision)))]
        [(wires-cleared)
         (list
          (stream-record
           'scene.clear
           (hasheq 'scope "wires"
                   'generation generation
                   'revision revision)))]
        [(model-reset)
         (list
          (stream-record
           'scene.reset
           (hasheq 'generation generation 'revision revision))
          (stream-record 'model.context (current-model-context-jsexpr)))]
        [(model-context-changed)
         (list (stream-record 'model.context
                              (current-model-context-jsexpr)))]
        [else '()]))
    (unless (null? records)
      (runtime-update!
       runtime
       (lambda (current)
         (set-stream-runtime-generation! current generation)
         (set-stream-runtime-revision! current revision)
         (set-stream-runtime-snapshot! current snapshot)))
      (enqueue-command!
       runtime (incremental-command generation revision records)))))

(define (publish-model-event! event value)
  ;; Model event hooks run inside the authoritative mutation. Streaming is an
  ;; observer, so its serialization and queueing failures are status only.
  (with-handlers ([exn:fail?
                   (lambda (error)
                     (record-publish-error! (active-runtime-copy) error))])
    (publish-model-event/unsafe! event value)))

;; Register once at module load. The hook is inert until streaming is enabled.
(register-model-event-hook! publish-model-event!)

(define (geometry-stream-start!
         [host default-geometry-stream-host]
         [port default-geometry-stream-port]
         #:queue-limit [queue-limit 64]
         #:retry-seconds [retry-seconds 1.0])
  (unless (and (string? host) (positive? (string-length host)))
    (raise-argument-error 'geometry-stream-start! "non-empty-string?" host))
  (unless (valid-port? port)
    (raise-argument-error 'geometry-stream-start!
                          "integer in [1, 65535]" port))
  (unless (and (exact-integer? queue-limit) (positive? queue-limit))
    (raise-argument-error 'geometry-stream-start!
                          "exact-positive-integer?" queue-limit))
  (unless (and (real? retry-seconds) (positive? retry-seconds))
    (raise-argument-error 'geometry-stream-start! "positive-real?"
                          retry-seconds))
  (geometry-stream-stop!)
  (define generation 0)
  (define revision 0)
  (define commands (make-async-channel queue-limit))
  (define custodian (make-custodian))
  (define previous-handler (current-turtle-event-handler))
  (define installed-handler (make-stream-handler previous-handler))
  (define runtime
    (stream-runtime
     host port (fresh-session-id) retry-seconds commands custodian #f
     0 generation revision (capture-snapshot generation revision)
     'starting 0 #f previous-handler installed-handler 0))
  (with-runtime-lock (lambda () (set! active-runtime runtime)))
  (current-turtle-event-handler installed-handler)
  (parameterize ([current-custodian custodian])
    (set-stream-runtime-worker!
     runtime (thread (lambda () (run-worker runtime)))))
  (void))

(define (geometry-stream-stop!)
  (define runtime
    (with-runtime-lock
     (lambda ()
       (define found active-runtime)
       (set! active-runtime #f)
       found)))
  (when runtime
    (when (eq? (current-turtle-event-handler)
               (stream-runtime-installed-handler runtime))
      (current-turtle-event-handler
       (stream-runtime-previous-handler runtime)))
    (set-stream-runtime-state! runtime 'stopped)
    (custodian-shutdown-all (stream-runtime-custodian runtime)))
  (void))

(define (geometry-stream-enabled?)
  (with-runtime-lock (lambda () (and active-runtime #t))))

(define (geometry-stream-status)
  (with-runtime-lock
   (lambda ()
     (if active-runtime
         (hasheq
          'enabled #t
          'state (stream-runtime-state active-runtime)
          'host (stream-runtime-host active-runtime)
          'port (stream-runtime-port active-runtime)
          'session (stream-runtime-session active-runtime)
          'sequence (stream-runtime-sequence active-runtime)
          'generation (stream-runtime-generation active-runtime)
          'revision (stream-runtime-revision active-runtime)
          'dropped (stream-runtime-dropped active-runtime)
          'last_error (or (stream-runtime-last-error active-runtime) 'null))
         (hasheq 'enabled #f 'state 'stopped)))))

(define (geometry-stream-send-snapshot!)
  (define runtime
    (with-runtime-lock (lambda () active-runtime)))
  (unless runtime
    (raise-arguments-error
     'geometry-stream-send-snapshot! "geometry streaming is not enabled"))
  (define generation (stream-runtime-generation runtime))
  (define revision (add1 (stream-runtime-revision runtime)))
  (define snapshot (capture-snapshot generation revision))
  (runtime-update!
   runtime
   (lambda (current)
     (set-stream-runtime-revision! current revision)
     (set-stream-runtime-snapshot! current snapshot)))
  ;; Never wait for a full command queue. The worker also compares snapshot
  ;; revisions on every heartbeat, so dropping this wakeup cannot lose state.
  (enqueue-command! runtime 'snapshot)
  (void))
