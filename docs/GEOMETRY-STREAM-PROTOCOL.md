# Antenna Turtle Live Geometry Protocol

Status: implemented viewer handoff, protocol version 1

## Purpose and boundary

The live geometry protocol lets a separate process animate and inspect an
Antenna Turtle model while it is being constructed. Antenna Turtle owns the
producer and wire format. A renderer (Godot, a custom OpenGL application, or
another implementation) is an independent, passive consumer.

The protocol carries physical model context, authoritative scene state, and
the ordered construction narrative. It does not carry solver fields or permit
the viewer to mutate the model. Simulation must remain correct and responsive
when no viewer is installed, when a viewer disconnects, or when it consumes
messages too slowly.

## Settled design decisions

- Version 1 uses TCP on `127.0.0.1:47177` by default. The viewer listens and
  Antenna Turtle connects.
- Each message is one UTF-8 JSON value followed by a newline. Coordinates and
  physical dimensions use SI units. Angles use degrees.
- `#lang antenna-turtle` starts streaming automatically. Connecting,
  disconnecting, and reconnecting never block or fail model construction, and
  an environment switch provides an explicit opt-out.
- A bounded producer queue protects the modeling process. Queue overflow marks
  the connection out of sync; the producer discards incremental work and sends
  a full snapshot after reconnecting.
- The consumer is read-only. Bidirectional camera or editing controls are out
  of scope for version 1.
- Viewer animation duration, easing, lighting, and camera behavior are viewer
  policy. Antenna Turtle supplies ordering and operation boundaries.
- Authoritative scene messages are sufficient to reconstruct the model.
  Turtle gestures are supplementary narrative events for animation and
  debugging; correctness never depends on replaying gestures.
- A reconnect begins with `hello`, `snapshot.begin`, a complete
  `model.context`, complete scene objects, and `snapshot.end`.
- Object identifiers are opaque strings, stable within one producer session.
  Consumers must not infer geometry or ordering from an identifier.

## Envelope and sequencing

Every line has this envelope:

```json
{
  "protocol": "antenna-turtle.geometry",
  "version": 1,
  "session": "opaque producer-session id",
  "sequence": 42,
  "type": "wire.add",
  "payload": {}
}
```

`session` identifies one Antenna Turtle process. `sequence` starts at zero,
increases monotonically, and continues across reconnects. A consumer that sees
a sequence gap must consider incremental state unreliable and wait for a full
snapshot. `hello` declares the right-handed XYZ coordinate system, metre length
unit, degree angle unit, producer name, and capabilities.

`reset-model!` starts a new scene generation and clears all object scopes.
Partial operations retain the generation and use explicit scope clears:

- `scene.clear` with scope `wires`
- `scene.clear` with scope `solids`
- `scene.clear` with scope `mesh-constraints`
- `scene.clear` with scope `nec2c-cuboids`

The `solids` scope owns bodies, sheets/traces, ports, lumped components, and
impressed sources, matching `clear-bodies`. Mesh constraints have their own
scope because they may also be cleared independently.

The producer assigns a monotonically increasing scene revision to authoritative
mutations. Incremental scene payloads carry their generation and revision;
snapshot objects inherit both from `snapshot.begin`. The envelope itself is
unchanged.

## Model context

`model.context` is a full replacement document. It is sent in every full
snapshot, after a model reset, and whenever any model setting changes. A whole
`(model ...)` declaration is published atomically so a consumer never observes
its intermediate application order.

It contains every setting accepted by `(model ...)`:

- title
- frequency and the wavelength derived by Antenna Turtle
- reference impedance
- ground kind, relative permittivity, and conductivity
- height above ground
- default wire diameter
- the complete normalized wire material descriptor
- maximum wire-segment length
- maximum NEC2 surface-patch edge length
- snap length

Frequency is expressed in MHz because that is Antenna Turtle's public frequency
unit. Wavelength and every geometry dimension are expressed in metres. A
discretization setting contains `mode`, `configured_m`, and `effective_m`.
`configured_m` is JSON `null` when the value is automatic. This preserves the
difference between an authored override and a wavelength-derived result.

```json
{
  "title": "915 MHz Yagi",
  "frequency_mhz": 915.0,
  "wavelength_m": 0.32764,
  "reference_impedance_ohms": 50.0,
  "height_m": 0.0,
  "ground": {
    "kind": "none",
    "relative_permittivity": null,
    "conductivity_s_per_m": null
  },
  "wire_defaults": {
    "diameter_m": 0.001,
    "material": {
      "name": "pec",
      "kind": "pec",
      "relative_permittivity": null,
      "relative_permeability": null,
      "electric_conductivity_s_per_m": null,
      "magnetic_conductivity_s_per_m": null,
      "thickness_m": 0.0,
      "loss": null
    }
  },
  "discretization": {
    "maximum_segment_length": {
      "mode": "automatic",
      "configured_m": null,
      "effective_m": 0.016382
    },
    "maximum_nec2_patch_length": {
      "mode": "automatic",
      "configured_m": null,
      "effective_m": 0.065529
    },
    "snap_length": {
      "mode": "automatic",
      "configured_m": null,
      "effective_m": 3.2764e-7
    }
  }
}
```

Optimizer parameter names and values are not model context. A later optional
`activity.optimization.candidate` message may explain why a scene is being
built, while `model.context` continues to describe the resulting physical
model.

## Scene vocabulary

The durable version-1 vocabulary is intentionally semantic rather than tied to
Manifold, NEC2C, OpenEMS, or a particular renderer:

- `snapshot.begin`, `snapshot.end`
- `scene.reset`, `scene.clear`
- `model.context`
- `wire.add`: endpoints, diameter, material, coating, feed, path marks
- `solid.add`: indexed triangle mesh, material, form, priority, surface marks
- `sheet.add`: polygons/boundaries, normal, thickness, material, priority
- `port.add`: center, direction, transverse axes, gap and dimensions
- `lumped.add`: terminals, circuit kind and electrical values
- `source.add`: kind, endpoints/direction, length and amplitude
- `mesh-constraint.add`: point or axial plane
- `network.add`: solver-neutral wire-network declarations such as transmission
  lines, coaxial paths, and ports
- `object.remove` for an individual authoritative object

Materials are embedded normalized descriptors rather than source-language
expressions. Solid meshes are sent after world placement, so an independent
viewer need not reproduce Antenna Turtle's CSG or turtle transforms.
Triangle indices are zero-based offsets into the accompanying `vertices_m`
array. Surface marks carry their own world-space indexed meshes.

### Physical-geometry payloads

All points, meshes, polygons, centers, lengths, gaps, widths, depths, and
thicknesses below are in world-space metres. Direction and normal vectors are
dimensionless. A `placement_transform` is the captured row-major 3-by-4
local-to-world affine transform; it is descriptive because transmitted
geometry has already been placed.

- `solid.add` carries `id`, `name`, normalized `material`, `priority`,
  `coordinates`, `placement_transform`, `metal_thickness_m`, `form`,
  `material_source`, and `mesh`. The mesh has `vertices_m` and zero-based
  `triangles`. Each `surface_marks` entry has a `name` and an independently
  indexed world-space `mesh`.
- `sheet.add` carries `id`, `name`, normalized `material`, compatibility
  `points_m`, `normal`, `priority`, `placement_transform`, `mesh_edges`,
  `thickness_m`, fill `polygons_m`, authored `boundaries_m`, and optional
  `trace_width_m`. Fill polygons may be triangles produced while tessellating
  a concave trace; boundaries preserve the meaningful authored outlines.
- `port.add` carries `id`, `name`, `impedance_ohms`, `center_m`, `direction`,
  `transverse_u`, `transverse_v`, `gap_m`, `width_m`, `depth_m`, `priority`,
  and `placement_transform`. A contextual microstrip port also carries
  `kind: "microstrip"`, `feed_center_m`, `reference_offset_m`, and
  `signal_sheet_id` (the `id` of its signal sheet). Its `center_m` locates
  the measurement plane, and `feed_center_m` locates the excitation plane.
  The `transverse_u` vector points inward along the line, `transverse_v`
  spans the trace, and `direction` points from return to signal.
  Use `depth_m` across the trace and `gap_m` between layers to draw both planes.
  The longitudinal `width_m` is zero for this port. Lumped ports omit these
  additional fields.
- `lumped.add` carries the same center, frame, dimensions, priority, and
  placement data as a port, plus nullable `resistance_ohms`, `inductance_h`,
  and `capacitance_f`, its `topology`, and whether terminal `caps` are enabled.
- `source.add` carries `id`, `name`, `kind`, `center_m`, `direction`, explicit
  `start_m` and `stop_m`, `length_m`, `amplitude`, and `placement_transform`.
- `mesh-constraint.add` carries `id`, `kind`, and `point_m`. A plane constraint
  also carries its axial `plane` and global `normal`; those fields are JSON
  `null` for a point constraint.
- `network.add` carries an `id`, `kind`, and `name`. A `wire-port` includes its
  terminal wire id, endpoints, direction, gap, diameter, anchor, and generated
  flag. A `transmission-line` includes input/output port references, impedance,
  physical length, and velocity factor. A reciprocal `y-network` includes its
  port references and complex `y11_siemens`, `y12_siemens`, and `y22_siemens`
  values as explicit real/imaginary pairs. A `coax` refers to its underlying
  transmission line and shield wire ids and includes diameter and display
  color. A `wire-lumped-element` includes its center, direction, gap, topology,
  and nullable R/L/C values.
- NEC2C analytic dielectric cuboids use `solid.add` with representation
  `nec2c-analytic-cuboid`. They include the analytic size, anchor, placement,
  normalized material, and a world-space twelve-triangle box mesh so a viewer
  need not implement the NEC cuboid primitive.
- `protocol.diagnostic` carries `severity`, `code`, `provider`, and `message`.
  An active registered provider without a version-1 serializer produces this
  record and makes `snapshot.end.complete` false. This is the conformance
  guarantee that model objects cannot silently vanish.

Incremental authoritative payloads additionally carry `generation` and
`revision`. Snapshot objects inherit those values from `snapshot.begin` and
need not repeat them.

The supplementary narrative vocabulary includes `operation.begin`,
`operation.end`, `turtle.move`, `turtle.turn`, `turtle.push`, `turtle.pop`, and
`turtle.state`. An operation may emit zero or more durable scene changes.

## Connection and recovery

The producer maintains at most one active viewer connection in version 1. It
may retry connection establishment on a slow timer while streaming is enabled.
No application data flows from viewer to producer.

On initial connection or recovery:

1. Send `hello`.
2. Send `snapshot.begin`.
3. Send the complete `model.context`.
4. Send every authoritative scene object in deterministic scope/order.
5. Send `snapshot.end`.
6. Resume incremental operation and scene messages.

If an object cannot be represented, the producer emits a protocol diagnostic,
marks the snapshot incomplete, and keeps model construction running. The trace
receiver treats malformed JSON, unsupported versions, nonmonotonic sequence
numbers, and incomplete snapshots as conformance failures or warnings.

## Public Antenna Turtle controls

The intended public surface is small:

```racket
(geometry-stream-start! [host] [port])
(geometry-stream-start-from-environment!)
(geometry-stream-stop!)
(geometry-stream-enabled?)
(geometry-stream-status)
(geometry-stream-send-snapshot!)
```

For a `#lang antenna-turtle` model, streaming starts before the first user form
without editing the model or setting an environment variable.
`ANTENNA_TURTLE_GEOMETRY_HOST` and `ANTENNA_TURTLE_GEOMETRY_PORT` optionally
override `127.0.0.1:47177`. Set `ANTENNA_TURTLE_GEOMETRY_STREAM=0` to opt out;
`false`, `no`, `off`, and the empty string also disable automatic streaming.
Merely requiring the API from an ordinary Racket module never opens a
connection.

The checked-in `protocol-fixtures/geometry-stream-v1` directory is the external
consumer contract in executable-data form. Its manifest names a complete
scene, an incremental reset/rebuild, and an intentionally incomplete-provider
snapshot. Consumers should parse these newline-delimited JSON files without
importing Antenna Turtle or any Racket module.

## Development milestones and acceptance

### M1: protocol foundation and model context

- Versioned message codec and validation
- Complete, truthful model-context capture
- TCP trace receiver for connection and message sanity checking
- Unit tests for JSON round trips, defaults, explicit settings, and rejection
  of incompatible protocol versions

Acceptance: the trace receiver can validate a synthetic hello/context session,
and the context exposes every `(model ...)` attribute without source parsing.
For the development acceptance exercise, run
`racket tools/geometry-stream-trace.rkt` and then
`racket tools/geometry-stream-demo.rkt` in another terminal.

### M2: resilient producer and full snapshots

- Public lifecycle API with automatic language startup and explicit opt-out
- Background connection and bounded queue
- Silent disconnect/reconnect behavior
- Full wire-scene snapshot on connect
- Deterministic session, sequence, generation, and revision behavior

Acceptance: model construction is unchanged with no receiver, and restarting
the trace receiver reconstructs the current wire model without rerunning it.
For the hands-on exercise, start `racket tools/geometry-stream-trace.rkt`, then
run `racket examples/geometry-stream-demo.rkt` in another terminal. While the
demo waits for Enter, stop and restart the receiver; the same session must
reconnect with increasing sequence numbers and another complete wire snapshot.

### M3: live wire construction

- Wire additions and partial clears
- Feed, coating, material, diameter, and path-mark metadata
- Operation boundaries and turtle gesture narrative
- Optimization-loop reset/rebuild exercise

Acceptance: a dipole, bent wire, and optimizer-like rebuild produce ordered,
recoverable traces suitable for animated drawing.

For the hands-on exercise, start
`racket tools/geometry-stream-trace.rkt --port 47179`, then run
`ANTENNA_TURTLE_GEOMETRY_PORT=47179 racket
examples/geometry-stream-live-demo.rkt` in another terminal. The trace should
show operation-delimited turtle gestures followed by authoritative `wire.add`
records, an explicit wire-scope clear, and three successive scene generations
for the optimizer-like rebuild.

### M4: physical geometry and annotations

- Solid bodies and surface meshes
- Planar sheets and traces
- Ports, lumped components, impressed sources
- Mesh constraints and lifecycle clears

Acceptance: representative OpenEMS geometry is reproduced from the protocol
with dimensions, placement, materials, and annotations intact.

For the hands-on exercise, start
`racket tools/geometry-stream-trace.rkt --port 47179`, then run
`ANTENNA_TURTLE_GEOMETRY_PORT=47179 racket
examples/geometry-stream-physical-demo.rkt` in another terminal. The trace
should report a dielectric body mesh, two sheets, a port, a lumped resistor,
an impressed source, two mesh constraints, then explicit clears for the solid
and mesh-constraint scopes.

### M5: remaining simulation objects

- Wire-network/coax/transmission-line declarations
- NEC surface representations and other registered scene providers
- Unsupported-object diagnostics and conformance fixtures

Acceptance: every currently supported model object is either represented or
reported explicitly; none disappears silently.

For the hands-on exercise, start
`racket tools/geometry-stream-trace.rkt --port 47179`, then run
`ANTENNA_TURTLE_GEOMETRY_PORT=47179 racket
examples/geometry-stream-network-demo.rkt` in another terminal. The trace
should show wire ports, reciprocal Y and transmission-line declarations, a
coax declaration with its shield route, a wire lumped load, and an NEC2C
dielectric cuboid. The final clear removes the cuboid scope explicitly.

### M6: usability and external-viewer handoff

- Public documentation and examples
- Optional environment startup after explicit API soak testing
- Protocol fixtures for the separate viewer project
- Performance/backpressure soak during a large optimization campaign

Acceptance: the external project can implement a viewer from this document and
fixtures without importing Antenna Turtle internals.

For the hands-on exercise, start
`racket tools/geometry-stream-trace.rkt --port 47179`, then run
`ANTENNA_TURTLE_GEOMETRY_PORT=47179 racket
examples/geometry-stream-environment-demo.rkt`. No streaming call or enable
switch appears in the example. Stop and restart the trace receiver while the
example waits; the new connection must receive the current complete snapshot.

Automated handoff checks are split by responsibility:

- `tests/geometry-stream-fixture-test.rkt` validates the manifest, envelopes,
  sequence numbers, and completion declarations in the external fixtures.
- `tests/geometry-stream-soak-test.rkt` builds 180 ten-edge candidates with no
  receiver and a four-record queue, verifies that construction remains
  responsive under deliberate overflow, then connects a receiver and verifies
  recovery to the exact seven-edge final scene.
- `tests/geometry-stream-test.rkt` exercises normal connection, reconnection,
  live mutation, every supported object family, and explicit diagnostics.
