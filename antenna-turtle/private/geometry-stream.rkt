#lang racket/base

(require racket/async-channel
         racket/list
         racket/tcp
         (prefix-in m: manifold)
         "core.rkt"
         "geometry-stream-protocol.rkt"
         "solid-core.rkt"
         "model-scene-snapshot.rkt"
         "nec2c-dielectric.rkt"
         "wire-lumped.rkt"
         "wire-network.rkt")

(provide
 geometry-stream-start!
 geometry-stream-start-from-environment!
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

(define (environment-disabled? value)
  (and value
       (member (string-downcase value)
               '("" "0" "false" "no" "off"))))

(define (environment-port who value)
  (define parsed (and value (string->number value)))
  (unless (and (exact-integer? parsed) (<= 1 parsed 65535))
    (raise-arguments-error
     who "environment port must be an integer in [1, 65535]"
     "ANTENNA_TURTLE_GEOMETRY_PORT" value))
  parsed)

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

(define (transform->jsexpr transform)
  (for/list ([row (in-list transform)])
    (map finite-json-number row)))

(define (manifold-point->jsexpr point)
  (list (finite-json-number (m:point3-x point))
        (finite-json-number (m:point3-y point))
        (finite-json-number (m:point3-z point))))

(define (solid-mesh->jsexpr solid)
  (define mesh (m:solid->mesh solid))
  (hasheq
   'vertices_m
   (for/list ([point (in-vector (m:mesh-vertices mesh))])
     (manifold-point->jsexpr point))
   'triangles
   (for/list ([triangle (in-vector (m:mesh-triangles mesh))])
     (list (m:triangle-a triangle)
           (m:triangle-b triangle)
           (m:triangle-c triangle)))))

(define (surface-mark->jsexpr mark)
  (hasheq 'name (name->json (solid-surface-mark-name mark))
          'mesh (solid-mesh->jsexpr (solid-surface-mark-solid mark))))

(define (solid-body->jsexpr body)
  (hasheq
   'id (format "solid:~a" (solid-body-name body))
   'name (name->json (solid-body-name body))
   'material (geometry-stream-material->jsexpr (solid-body-material body))
   'priority (or (solid-body-priority body) 'null)
   'coordinates (name->json (solid-body-coordinates body))
   'placement_transform (transform->jsexpr
                         (solid-body-placement-transform body))
   'metal_thickness_m (nullable-number (solid-body-metal-thickness body))
   'form (name->json (solid-body-form body))
   'material_source (name->json (solid-body-material-source body))
   'mesh (solid-mesh->jsexpr (solid-body-solid body))
   'surface_marks (map surface-mark->jsexpr
                       (solid-body-surface-marks body))))

(define (points->jsexpr points)
  (map point->jsexpr points))

(define (polygons->jsexpr polygons)
  (map points->jsexpr polygons))

(define (planar-sheet->jsexpr sheet)
  (hasheq
   'id (format "sheet:~a" (planar-sheet-name sheet))
   'name (name->json (planar-sheet-name sheet))
   'material (geometry-stream-material->jsexpr
              (planar-sheet-material sheet))
   'points_m (points->jsexpr (planar-sheet-points sheet))
   'normal (point->jsexpr (planar-sheet-normal sheet))
   'priority (or (planar-sheet-priority sheet) 'null)
   'placement_transform (transform->jsexpr
                         (planar-sheet-placement-transform sheet))
   'mesh_edges (name->json (planar-sheet-mesh-edges sheet))
   'thickness_m (nullable-number (planar-sheet-thickness sheet))
   'polygons_m (polygons->jsexpr (planar-sheet-polygons sheet))
   'boundaries_m (polygons->jsexpr (planar-sheet-boundaries sheet))
   'trace_width_m (nullable-number (planar-sheet-trace-width sheet))))

(define (lumped-port->jsexpr port)
  (define payload
    (hasheq
     'id (format "port:~a" (lumped-port-name port))
     'name (name->json (lumped-port-name port))
     'impedance_ohms (finite-json-number (lumped-port-impedance port))
     'center_m (point->jsexpr (lumped-port-center port))
     'direction (point->jsexpr (lumped-port-direction port))
     'transverse_u (point->jsexpr (lumped-port-transverse-u port))
     'transverse_v (point->jsexpr (lumped-port-transverse-v port))
     'gap_m (finite-json-number (lumped-port-gap port))
     'width_m (finite-json-number (lumped-port-width port))
     'depth_m (finite-json-number (lumped-port-depth port))
     'priority (or (lumped-port-priority port) 'null)
     'placement_transform (transform->jsexpr
                           (lumped-port-placement-transform port))))
  (if (microstrip-port? port)
      (hash-set*
       payload
       'kind "microstrip"
       'feed_center_m (point->jsexpr (port-feed-center port))
       'reference_offset_m (finite-json-number (microstrip-port-reference-offset port))
       'signal_sheet_id (format "sheet:~a" (microstrip-port-signal-sheet port)))
      payload))

(define (lumped-component->jsexpr component)
  (hasheq
   'id (format "lumped:~a" (lumped-component-name component))
   'name (name->json (lumped-component-name component))
   'resistance_ohms (nullable-number
                     (lumped-component-resistance component))
   'inductance_h (nullable-number (lumped-component-inductance component))
   'capacitance_f (nullable-number (lumped-component-capacitance component))
   'topology (name->json (lumped-component-topology component))
   'caps (lumped-component-caps component)
   'center_m (point->jsexpr (lumped-component-center component))
   'direction (point->jsexpr (lumped-component-direction component))
   'transverse_u (point->jsexpr (lumped-component-transverse-u component))
   'transverse_v (point->jsexpr (lumped-component-transverse-v component))
   'gap_m (finite-json-number (lumped-component-gap component))
   'width_m (finite-json-number (lumped-component-width component))
   'depth_m (finite-json-number (lumped-component-depth component))
   'priority (or (lumped-component-priority component) 'null)
   'placement_transform (transform->jsexpr
                         (lumped-component-placement-transform component))))

(define (impressed-source->jsexpr source)
  (hasheq
   'id (format "source:~a" (impressed-source-name source))
   'name (name->json (impressed-source-name source))
   'kind (name->json (impressed-source-kind source))
   'center_m (point->jsexpr (impressed-source-center source))
   'direction (point->jsexpr (impressed-source-direction source))
   'start_m (point->jsexpr (impressed-source-start source))
   'stop_m (point->jsexpr (impressed-source-stop source))
   'length_m (finite-json-number (impressed-source-length source))
   'amplitude (finite-json-number (impressed-source-amplitude source))
   'placement_transform (transform->jsexpr
                         (impressed-source-placement-transform source))))

(define (mesh-constraint->jsexpr constraint index)
  (hasheq
   'id (format "mesh-constraint:~a" index)
   'kind (name->json (mesh-constraint-kind constraint))
   'point_m (point->jsexpr (mesh-constraint-point constraint))
   'plane (name->json (mesh-constraint-plane constraint))
   'normal (if (mesh-constraint-normal constraint)
               (point->jsexpr (mesh-constraint-normal constraint))
               'null)))

(define (complex->jsexpr value)
  (hasheq 'real (finite-json-number (real-part value))
          'imaginary (finite-json-number (imag-part value))))

(define (wire-port-reference->jsexpr port)
  (hasheq 'name (name->json (wire-port-declaration-name port))
          'wire_id (format "wire:~a"
                           (wire-edge-id (wire-port-declaration-edge port)))
          'negative_m (point->jsexpr (wire-port-negative-point port))
          'positive_m (point->jsexpr (wire-port-positive-point port))))

(define (wire-network->jsexpr declaration)
  (cond
    [(wire-port-declaration? declaration)
     (hasheq 'id (format "network:port:~a"
                         (wire-port-declaration-name declaration))
             'kind "wire-port"
             'name (name->json (wire-port-declaration-name declaration))
             'terminal (wire-port-reference->jsexpr declaration)
             'direction (point->jsexpr
                         (wire-port-declaration-direction declaration))
             'gap_m (finite-json-number
                     (wire-port-declaration-gap declaration))
             'diameter_m (finite-json-number
                          (wire-port-declaration-diameter declaration))
             'anchor (name->json (wire-port-declaration-anchor declaration))
             'generated (wire-port-declaration-generated? declaration))]
    [(wire-transmission-line? declaration)
     (hasheq 'id (format "network:transmission-line:~a"
                         (wire-transmission-line-name declaration))
             'kind "transmission-line"
             'name (name->json (wire-transmission-line-name declaration))
             'input (wire-port-reference->jsexpr
                     (wire-transmission-line-input-port declaration))
             'output (wire-port-reference->jsexpr
                      (wire-transmission-line-output-port declaration))
             'impedance_ohms (finite-json-number
                              (wire-transmission-line-impedance declaration))
             'physical_length_m
             (finite-json-number
              (wire-transmission-line-physical-length declaration))
             'velocity_factor
             (finite-json-number
              (wire-transmission-line-velocity-factor declaration)))]
    [(wire-y-network? declaration)
     (hasheq 'id (format "network:y:~a" (wire-y-network-name declaration))
             'kind "y-network"
             'name (name->json (wire-y-network-name declaration))
             'input (wire-port-reference->jsexpr
                     (wire-y-network-input-port declaration))
             'output (wire-port-reference->jsexpr
                      (wire-y-network-output-port declaration))
             'y11_siemens (complex->jsexpr (wire-y-network-y11 declaration))
             'y12_siemens (complex->jsexpr (wire-y-network-y12 declaration))
             'y22_siemens (complex->jsexpr (wire-y-network-y22 declaration)))]
    [(wire-coax-declaration? declaration)
     (hasheq 'id (format "network:coax:~a"
                         (wire-coax-declaration-name declaration))
             'kind "coax"
             'name (name->json (wire-coax-declaration-name declaration))
             'input (wire-port-reference->jsexpr
                     (wire-coax-declaration-input-port declaration))
             'output (wire-port-reference->jsexpr
                      (wire-coax-declaration-output-port declaration))
             'line_id (format "network:transmission-line:~a"
                              (wire-transmission-line-name
                               (wire-coax-declaration-line declaration)))
             'shield_wire_ids
             (for/list ([edge (in-list
                               (wire-coax-declaration-shield-edges declaration))])
               (format "wire:~a" (wire-edge-id edge)))
             'diameter_m
             (finite-json-number (wire-coax-declaration-diameter declaration))
             'color (name->json (wire-coax-declaration-color declaration)))]
    [(wire-lumped-element? declaration)
     (hasheq 'id (format "network:lumped:~a"
                         (wire-lumped-element-name declaration))
             'kind "wire-lumped-element"
             'name (name->json (wire-lumped-element-name declaration))
             'resistance_ohms
             (nullable-number (wire-lumped-element-resistance declaration))
             'inductance_h
             (nullable-number (wire-lumped-element-inductance declaration))
             'capacitance_f
             (nullable-number (wire-lumped-element-capacitance declaration))
             'topology (name->json (wire-lumped-element-topology declaration))
             'center_m (point->jsexpr (wire-lumped-element-center declaration))
             'direction (point->jsexpr
                         (wire-lumped-element-direction declaration))
             'gap_m (finite-json-number (wire-lumped-element-gap declaration)))]
    [else
     (raise-argument-error 'wire-network->jsexpr
                           "wire network declaration" declaration)]))

(define cuboid-triangles
  '((0 4 6) (0 6 2) (1 3 7) (1 7 5)
    (0 1 5) (0 5 4) (2 6 7) (2 7 3)
    (0 2 3) (0 3 1) (4 5 7) (4 7 6)))

(define (nec2c-cuboid->jsexpr cuboid)
  (define-values (minimum maximum) (model-cuboid-bounds cuboid))
  (define vertices
    (for*/list ([x (in-list (list (first minimum) (first maximum)))]
                [y (in-list (list (second minimum) (second maximum)))]
                [z (in-list (list (third minimum) (third maximum)))])
      (map finite-json-number (list x y z))))
  (hasheq
   'id (format "cuboid:~a" (model-cuboid-name cuboid))
   'name (name->json (model-cuboid-name cuboid))
   'representation "nec2c-analytic-cuboid"
   'material (geometry-stream-material->jsexpr (model-cuboid-material cuboid))
   'size_m (map finite-json-number (model-cuboid-size cuboid))
   'anchor (name->json (model-cuboid-anchor cuboid))
   'placement_transform (transform->jsexpr (model-cuboid-placement cuboid))
   'mesh (hasheq 'vertices_m vertices 'triangles cuboid-triangles)))

(define (cuboid-has-solid-representation? cuboid)
  ;; The full solid backend records a cuboid twice under one effective name:
  ;; once as its Manifold body and once as the backend-neutral analytic NEC
  ;; primitive.  The body is the richer representation, so do not draw both.
  (for/or ([body (in-list (model-bodies))])
    (equal? (model-cuboid-name cuboid) (solid-body-name body))))

(define (streamed-nec2c-cuboids)
  (filter (lambda (cuboid)
            (not (cuboid-has-solid-representation? cuboid)))
          (model-cuboids)))

(define (streamed-wire-lumped-elements)
  (filter
   (lambda (element)
     (not (for/or ([component (in-list (model-components))])
            (equal? (wire-lumped-element-name element)
                    (lumped-component-name component)))))
   (model-wire-lumped-elements)))

(define represented-provider-names
  '(wires wire-networks wire-lumped-elements solid-geometry mesh-constraints
          nec2c-dielectric-cuboids))

(define (provider-diagnostic-records)
  (for/list ([provider (in-list (model-scene-providers))]
             #:when (and ((model-scene-provider-active? provider))
                         (not (memq (model-scene-provider-name provider)
                                    represented-provider-names))))
    (stream-record
     'protocol.diagnostic
     (hasheq 'severity "warning"
             'code "unsupported-scene-provider"
             'provider (name->json (model-scene-provider-name provider))
             'message "active scene provider has no geometry-stream representation"))))

(define (capture-snapshot generation revision)
  ;; Convert the live mutable graph completely on the caller's thread. The
  ;; network worker receives only immutable JSON-compatible values.
  (define wire-payloads
    (for/list ([edge (in-list (model-edges))])
      (wire-edge->jsexpr edge)))
  (define body-payloads (map solid-body->jsexpr (model-bodies)))
  (define sheet-payloads (map planar-sheet->jsexpr (model-sheets)))
  (define port-payloads (map lumped-port->jsexpr (model-ports)))
  (define component-payloads
    (map lumped-component->jsexpr (model-components)))
  (define source-payloads
    (map impressed-source->jsexpr (model-sources)))
  (define constraint-payloads
    (for/list ([constraint (in-list (model-mesh-constraints))]
               [index (in-naturals 1)])
      (mesh-constraint->jsexpr constraint index)))
  (define network-payloads
    (map wire-network->jsexpr
         (append (model-wire-ports)
                 (model-wire-transmission-lines)
                 (model-wire-y-networks)
                 (model-wire-coaxes)
                 (streamed-wire-lumped-elements))))
  (define cuboid-payloads
    (map nec2c-cuboid->jsexpr (streamed-nec2c-cuboids)))
  (define diagnostics (provider-diagnostic-records))
  (define object-counts
    (hasheq 'wires (length wire-payloads)
            'solids (length body-payloads)
            'sheets (length sheet-payloads)
            'ports (length port-payloads)
            'lumped (length component-payloads)
            'sources (length source-payloads)
            'mesh_constraints (length constraint-payloads)
            'networks (length network-payloads)
            'nec2c_cuboids (length cuboid-payloads)
            'diagnostics (length diagnostics)))
  (define (payload-records type payloads)
    (for/list ([payload (in-list payloads)])
      (stream-record type payload)))
  (captured-snapshot
   generation revision
   (append
    (list
     (stream-record
      'snapshot.begin
      (hasheq 'generation generation
              'revision revision
              'object_counts object-counts))
     (stream-record 'model.context (current-model-context-jsexpr)))
    (payload-records 'wire.add wire-payloads)
    (payload-records 'solid.add body-payloads)
    (payload-records 'sheet.add sheet-payloads)
    (payload-records 'port.add port-payloads)
    (payload-records 'lumped.add component-payloads)
    (payload-records 'source.add source-payloads)
    (payload-records 'mesh-constraint.add constraint-payloads)
    (payload-records 'network.add network-payloads)
    (payload-records 'solid.add cuboid-payloads)
    diagnostics
    (list
     (stream-record
      'snapshot.end
      (hasheq 'generation generation
              'revision revision
              'complete (null? diagnostics)))))))

(define authoritative-object-types
  '(wire.add solid.add sheet.add port.add lumped.add source.add
             mesh-constraint.add network.add protocol.diagnostic))

(define (snapshot-content snapshot)
  (filter (lambda (record)
            (not (memq (stream-record-type record)
                       '(snapshot.begin snapshot.end))))
          (captured-snapshot-records snapshot)))

(define (content-object-counts content)
  (define (count type)
    (for/sum ([record (in-list content)]
              #:when (eq? type (stream-record-type record)))
      1))
  (hasheq 'wires (count 'wire.add)
          'solids (count 'solid.add)
          'sheets (count 'sheet.add)
          'ports (count 'port.add)
          'lumped (count 'lumped.add)
          'sources (count 'source.add)
          'mesh_constraints (count 'mesh-constraint.add)
          'networks (count 'network.add)
          'diagnostics (count 'protocol.diagnostic)))

(define (record-representation=? record representation)
  (and (hash? (stream-record-payload record))
       (equal? representation
               (hash-ref (stream-record-payload record)
                         'representation #f))))

(define (content->snapshot generation revision content)
  (captured-snapshot
   generation revision
   (append
    (list
     (stream-record
      'snapshot.begin
      (hasheq 'generation generation
              'revision revision
              'object_counts (content-object-counts content))))
    content
    (list
     (stream-record
      'snapshot.end
      (hasheq 'generation generation
              'revision revision
              'complete
              (not (for/or ([record (in-list content)])
                     (eq? 'protocol.diagnostic
                          (stream-record-type record))))))))))

(define (updated-snapshot previous event generation revision records)
  (cond
    [(eq? event 'model-reset) (capture-snapshot generation revision)]
    [else
     (define content (snapshot-content previous))
     (define filtered
       (case event
        [(wires-cleared)
          (filter (lambda (record)
                    (not (memq (stream-record-type record)
                               '(wire.add network.add))))
                  content)]
         [(solids-cleared)
          (filter
           (lambda (record)
             (not
              (or (memq (stream-record-type record)
                        '(sheet.add port.add lumped.add source.add))
                  (and (eq? 'solid.add (stream-record-type record))
                       ;; NEC analytic cuboids have an independent lifecycle.
                       (not (record-representation=?
                             record "nec2c-analytic-cuboid"))))))
           content)]
         [(nec2c-cuboids-cleared)
          (filter (lambda (record)
                    (not (record-representation=?
                          record "nec2c-analytic-cuboid")))
                  content)]
         [(mesh-constraints-cleared)
          (filter (lambda (record)
                    (not (eq? 'mesh-constraint.add
                              (stream-record-type record))))
                  content)]
         [(model-context-changed)
          (filter (lambda (record)
                    (not (eq? 'model.context (stream-record-type record))))
                  content)]
         [else content]))
     (define replacement
       (if (eq? event 'model-context-changed)
           (cons (first records) filtered)
           (append filtered
                   (filter (lambda (record)
                             (memq (stream-record-type record)
                                   authoritative-object-types))
                           records))))
     (content->snapshot generation revision replacement)]))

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
        [(solid-added)
         (list
          (stream-record
           'solid.add
           (authoritative-payload
            (solid-body->jsexpr value) generation revision)))]
        [(sheet-added)
         (list
          (stream-record
           'sheet.add
           (authoritative-payload
            (planar-sheet->jsexpr value) generation revision)))]
        [(port-added)
         (list
          (stream-record
           'port.add
           (authoritative-payload
            (lumped-port->jsexpr value) generation revision)))]
        [(lumped-added)
         (list
          (stream-record
           'lumped.add
           (authoritative-payload
            (lumped-component->jsexpr value) generation revision)))]
        [(source-added)
         (list
          (stream-record
           'source.add
           (authoritative-payload
            (impressed-source->jsexpr value) generation revision)))]
        [(mesh-constraint-added)
         (list
          (stream-record
           'mesh-constraint.add
           (authoritative-payload
            (mesh-constraint->jsexpr
             value (length (model-mesh-constraints)))
            generation revision)))]
        [(wire-network-added wire-lumped-added)
         (list
          (stream-record
           'network.add
           (authoritative-payload
            (wire-network->jsexpr value) generation revision)))]
        [(nec2c-cuboid-added)
         (if (cuboid-has-solid-representation? value)
             '()
             (list
              (stream-record
               'solid.add
               (authoritative-payload
                (nec2c-cuboid->jsexpr value) generation revision))))]
        [(solids-cleared)
         (list
          (stream-record
           'scene.clear
           (hasheq 'scope "solids"
                   'generation generation
                   'revision revision)))]
        [(mesh-constraints-cleared)
         (list
          (stream-record
           'scene.clear
           (hasheq 'scope "mesh-constraints"
                   'generation generation
                   'revision revision)))]
        [(nec2c-cuboids-cleared)
         (list
          (stream-record
           'scene.clear
           (hasheq 'scope "nec2c-cuboids"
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
      ;; Extend the immutable recovery image with only this mutation. Large
      ;; triangle meshes are serialized once rather than re-triangulating all
      ;; earlier bodies after every addition.
      (define snapshot
        (updated-snapshot (runtime-snapshot-copy runtime)
                          event generation revision records))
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

(define (geometry-stream-start-from-environment!)
  (define setting (getenv "ANTENNA_TURTLE_GEOMETRY_STREAM"))
  (cond
    [(not (environment-disabled? setting))
     (define host
       (or (getenv "ANTENNA_TURTLE_GEOMETRY_HOST")
           default-geometry-stream-host))
     (define port-value (getenv "ANTENNA_TURTLE_GEOMETRY_PORT"))
     (define port
       (if port-value
           (environment-port 'geometry-stream-start-from-environment!
                             port-value)
           default-geometry-stream-port))
     (geometry-stream-start! host port)
     #t]
    [else #f]))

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
