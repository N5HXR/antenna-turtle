# Antenna Turtle API Guide

## 1. Importing the API

For an antenna source file:

```racket
#lang antenna-turtle
```

For a Racket program that manages models explicitly:

```racket
#lang racket
(require antenna-turtle)
```

`#lang antenna-turtle` resets the model before evaluating the module and calls
`validate-model!` afterward. When using `require` from ordinary Racket, call
`reset-model!` before constructing each new model.

The wire DSL, electromagnetic material declarations and catalog, and file
exporters are always present. Solid-modeling, OpenEMS, solid measurement, and
combined NEC/OpenEMS plotting bindings are exported only when the optional
Manifold package and native library loaded successfully when Antenna Turtle
was compiled. A minimal installation prints the capability warning and leaves
those identifiers unbound. After installing Manifold, run
`raco setup antenna-turtle` to enable the full API.

The language includes normal `#lang racket` bindings and implicitly re-exports
version 1.25 of `jphelps/loop`, including `loop`, `return`, `return-from`, and
the package's generator sentinels.

## 2. Numeric and Unit Model

Coordinates are metres. Unit constants are exact Racket numbers:

```racket
meter meters
centimeter centimeters
millimeter millimeters
inch inches
foot feet

ohm ohms kiloohm kiloohms megaohm megaohms
henry henries millihenry millihenries microhenry microhenries
nanohenry nanohenries
farad farads millifarad millifarads microfarad microfarads
nanofarad nanofarads picofarad picofarads
```

Examples:

```racket
(* 3 meter)
(* 12 inch)
(/ (* 300 meter) 438)
```

Translations, rational scaling, and exact quarter turns preserve exact
numbers. General rotations use Racket's inexact trigonometric functions.
Floating-point conversion otherwise occurs during export.

### Antenna arithmetic

`(frequency->wavelength frequency-megahertz)` converts a positive frequency in
MHz to a wavelength in metres. `(wavelength->frequency wavelength-metres)`
performs the inverse conversion and returns MHz. Both use the exact SI speed of
light, 299,792,458 metres per second, so exact inputs produce exact results.

Three read-only identifiers are always available and resolve against the
current `model-frequency` whenever they are used:

```racket
(model-frequency 446)
wavelength
half-wave
quarter-wave
```

They therefore remain correct across `reset-model!` and iterative generators;
they are identifier macros rather than values captured when a module starts.
Normal evaluation order still applies if their value is saved in another
variable. `(model-wavelength)` remains the equivalent procedural API and is
useful to libraries and tooling.

`(span length unit)` expresses a physical length as a unitless count of the
chosen positive unit. The length may be signed, which also makes `span` useful
for offsets:

```racket
(span wavelength millimeter)         ; objective millimetres
(span {2 * foot} inch)               ; 24
```

`(rescale length)` converts a signed length in metres into the current
turtle units. It divides by the accumulated movement scale, including
enclosing `with-scale` forms, so a scaled move covers the supplied physical
distance.

```racket
(with-scale millimeters
  (move forward (rescale quarter-wave)))
```

`(frequency-retuning-scale observed-megahertz target-megahertz)` returns the
linear scale factor `observed / target`. It is intended for the common first
retuning step where resonant frequency varies inversely with antenna size:

```racket
(with-scale (frequency-retuning-scale 28.5 29.0)
  (construct-antenna))
```

`(half value)` is the small exact helper `(/ value 2)` used throughout model
source:

```racket
(move forward (half board-length))
```

### Curly infix expressions

The `#lang antenna-turtle` reader assigns infix meaning to curly braces:

```racket
{1 + 2 * 3}                    ; 7
{360 / 7}                      ; exact 360/7
{{a + b} * c}                  ; explicit grouping
{2 * millimeter}               ; exact 1/500 metre
```

The operators supplied by the underlying `k-infix` parser are:

```text
or and bior bxor band
= != >= <= > < <=>
<< >> + - * / % ^
not bnot
```

`^` denotes exponentiation and `%` denotes modulo. Standard precedence and
associativity apply. Identifiers refer hygienically to the surrounding lexical
scope. Prefix Racket expressions can be protected from infix parsing with `~`:

```racket
{radius * ~(sin angle)}
```

Operators must be separated by whitespace: `{a + b}` is valid, while `{a+b}`
is read as one Racket identifier. Curly braces no longer act as interchangeable
parentheses in this language. Ordinary parentheses and square brackets retain
their standard Racket meanings.

This reader behavior applies only to modules beginning with
`#lang antenna-turtle`. A `#lang racket` module that uses
`(require antenna-turtle)` retains the ordinary Racket reader, where `{...}`
is equivalent to `(...)`.

## 3. Model Settings

Every setting has a useful default, so a module may begin tracing wire without
any model declaration. The defaults are title `"Turtle Antenna"`, frequency
`14.1` MHz, maximum segment length of one-twentieth wavelength, maximum NEC2
surface-patch edge of one-fifth wavelength, snap length of one-millionth
wavelength, wire diameter of one millimetre, reference impedance of 50 ohms,
perfectly conducting wire, no ground, and zero height offset.

### `(model [setting value] ...)`

Sets any desired subset using contextual `title`, `frequency`, `max-length`,
`snaplen`, `nec2-patch-length`, `wire-diameter`, `wire-material`,
`wire-conductivity`, `impedance`, `ground`, and `height` pairs. Each setting
may appear at most once. `wire-material` and `wire-conductivity` are
alternative ways to set the same property and may not appear together:

```racket
(model title "Three-element Yagi"
       frequency 14.1
       max-length {wavelength / 40}
       snaplen {wavelength / 1000000}
       nec2-patch-length {wavelength / 5}
       wire-diameter {2 * millimeter}
       wire-material copper
       impedance 50
       ground real
       height half-wave)
```

Pair order is not significant. Frequency is applied before derived lengths, so
`max-length`, `snaplen`, `nec2-patch-length`, and `height` expressions may
safely use wavelength values in any source order.

The individual setting operations below remain available for calculated or
dynamically scoped programs.

### `(model-title [title])`

- Default: `"Turtle Antenna"`.
- Supplies the human-readable title written by exporters.

### `(model-frequency [megahertz])`

- Default: `14.1`.
- Units: MHz.
- Written into MMANA output and used to initialize MATLAB analysis and its
  wavelength-based mesh bound.
- `mmana-frequency` is a compatibility alias to the same parameter.

### `(model-impedance [ohms])`

- Default: `50` ohms.
- Requires a positive real number.
- Supplies the common reference impedance used to derive reflection
  coefficient, return loss, and VSWR from every NEC2C feed's active impedance.
- It does not alter geometry or the raw complex impedance returned by NEC2C.

### `(model-ground [ground])`

- Default: `'none` (free space).
- The direct setter accepts `'none`, `'perfect`, `'real`, or a value produced
  by `(real-ground relative-permittivity conductivity)`.
- The getter returns a transparent `ground-spec` value.
- `'real` is the average-ground preset: relative permittivity 13 and
  conductivity 0.005 S/m.

The contextual model syntax does not require quotes and additionally accepts
an explicit real-ground descriptor:

```racket
(model ground none)
(model ground perfect)
(model ground real)
(model ground (real 5 0.001))
```

Real ground uses NEC2C's Sommerfeld/Norton solution. Relative permittivity must
be positive; conductivity is expressed in siemens per metre and may be zero.

### `(model-height [metres])`

- Default: `0`.
- Requires a nonnegative real number.
- Adds a global Z offset to every NEC2C-exported coordinate. Intrinsic turtle
  geometry remains centered where the program generated it.
- In a grounded model, the resulting ground plane is Z=0.

`(model-grounded?)` returns `#t` for perfect or real ground and `#f` for free
space. This is useful when choosing an elevation range:

```racket
(define elevation-start (if (model-grounded?) 0 -90))
```

### `(maximum-segment-length [length])`

- Default behavior: one-twentieth of the wavelength at `model-frequency`.
- The zero-argument form resolves the current wavelength-derived default.
- Passing `#f` restores automatic behavior after an explicit override.
- Units: metres.
- An explicit value must be a positive real before export.
- The count for an edge is `ceiling(edge-length / maximum-segment-length)`.
- A center-fed edge's count is increased when necessary to make it odd.

### `(with-max-length length body ...)`

Records a local maximum segment length on every wire edge created by `body`.
The positive `length` is in physical metres and takes precedence over the
global `maximum-segment-length` when NEC2C or MMANA geometry is generated.
Nested forms restore the enclosing value on exit; edges outside the form keep
the global policy. Reflected copies retain the originating edge's local value.

```racket
(with-max-length {spacing / 2}
  (from-here
    (move forward (half spacing))
    (with-wire (move down feed-line-length)))
  (from-here
    (move back (half spacing))
    (with-wire (move down feed-line-length))))
```

The form changes solver subdivision, not authored geometry. It does not refine
OpenEMS Cartesian meshes, and NEC wire-port fixture edges remain one segment.
Use `show-segmentation-report` to inspect the resolved mixed segmentation.

### `(maximum-nec2c-patch-length [length])`

- Default behavior: one-fifth of the wavelength at `model-frequency`.
- Controls the longest edge of rectangular cells reconstructed for NEC2
  `form surface` bodies; units are physical metres. Axis alignment is evaluated
  in the body's local frame, while any enclosing scale is accounted for.
- Passing `#f` restores the wavelength-derived default.
- Smaller values improve representation of surface current and attachment
  locations, but each patch contributes two unknowns to NEC2's dense matrix.
- This setting has no effect on wire segmentation or OpenEMS geometry.

### `(snap-length [length])`

- Default behavior: one-millionth of the wavelength at `model-frequency`.
- Units: metres in the global model coordinate system.
- Passing `#f` restores the automatic wavelength-derived default.
- Passing `0` disables proximity snapping; exactly equal coordinates still
  share a vertex.
- A positive setting snaps a newly drawn endpoint to the nearest eligible
  existing vertex within the distance. Exact coordinates are copied, and the
  turtle finishes at the canonical coordinate.
- Ties retain vertex creation order. The prospective edge's own source is
  excluded so that an intentionally short edge is not silently collapsed.
- Snapping applies only to explicit vertices, not crossings or the interior of
  an existing edge.

### `(wire-diameter length)`

- Initial value: `1 millimeter`.
- Requires a positive finite real.
- Sets the base diameter for subsequently created edges.
- Effective diameter also includes the current `scale-all` diameter factor.

### `(wire-material [material])`

- Initial value: `pec`.
- The setter accepts `pec` or a material produced by `conductor`.
- Catalog conductors include `silver`, `copper`, `gold`, `aluminum`, `brass`,
  and generic nonmagnetic `steel`.
- Sets the material captured by subsequently created wire edges. Existing
  edges retain their authored material.
- The getter returns the active material value.

For NEC2C, finite conductor material is exported as an `LD 5` surface-
impedance load. NEC2C needs only the material's bulk electric conductivity in
siemens per metre (S/m); wire diameter comes independently from
`wire-diameter`. The material model does not capture magnetic permeability,
plating interfaces, or turn-to-turn proximity effects.

```racket
(model wire-material copper)
(wire-material steel)
```

### `(wire-conductivity [siemens-per-metre])`

Provides an empirical alternative to `wire-material`. A positive finite value
constructs an anonymous conductor with that bulk conductivity for subsequent
wire edges. Passing `#f` restores PEC. The zero-argument getter returns the
active finite conductivity or `#f` for PEC.

```racket
(model wire-conductivity 5.8e7)
(wire-conductivity 6.0e6)
(wire-conductivity #f)
```

`clear-wires` preserves the active material declaration so iterative geometry
builders can reuse it; `reset-model!` restores PEC.

### `(with-conductivity siemens-per-metre body ...)`

Temporarily selects a positive finite bulk wire conductivity while evaluating
`body`, then restores the previous material on normal or exceptional exit.
Passing `#f` creates a temporary PEC scope. Forms may be nested arbitrarily;
each completed edge captures the setting active at its creation.

```racket
(wire-material steel)
(with-conductivity 5.8e7
  (with-wire (move up coil-height))
  (with-conductivity #f
    (with-wire (move right fixture-length))))
;; The active material is steel again here.
```

### `(wire-coating material dielectric-material diameter outside-diameter)`

Sets persistent dielectric coating state for subsequently created wire edges.
`dielectric-material` must be a dielectric `em-material` with relative
permittivity at least 1, relative permeability 1, and either constant or
narrow-band loss. `outside-diameter` is the coating's complete physical
diameter in metres; the metal diameter remains controlled independently by
`wire-diameter`.

Each edge captures its coating when the edge is created. Later calls do not
retroactively change existing edges. The effective outside diameter includes
the current `scale-all` factor but not the movement-only `scale` factor. It
must be at least the effective metal diameter when the edge is emitted.

### `(wire-coating-off)`

Clears persistent coating state, so subsequently created edges are bare.
`clear-wires` preserves the active coating declaration; `reset-model!` clears
it.

### `(current-wire-coating)`

Returns the effective `wire-coating-spec` for newly created edges, including
the current `scale-all` factor, or `#f` when coating is off.

### `(with-wire-coating material dielectric-material diameter outside-diameter body ...+)`

Temporarily selects a coating while evaluating `body`, then restores the
previous coating on normal or exceptional exit. It changes no turtle position,
orientation, wire state, or metal diameter.

Coated wires are currently supported only by NEC2C-N5HXR. NEC export writes
one complete-tag `LD 7` card for each coated edge. MMANA, MATLAB, and OpenEMS
operations reject a coated model explicitly rather than silently discarding
the coating.

## 4. Wire Operations

### `(wire-off)`

Subsequent movement changes turtle state without generating an edge. Calling
it also terminates any open `point` trace, even when the wire is already off.

### `(wire-on)`

Subsequent nonzero movement generates a wire edge and any open `point` trace is
terminated.

### `(with-wire body ...+)`

Requires the wire to be off, turns it on for `body`, and restores wire-off on
normal or exceptional exit. Returns the body's values. Entering while wire is
already on is an error.

```racket
(with-wire
  (forward 1)
  (turn left 90)
  (forward 1))
```

`pen-up`, `pen-down`, and `with-pen` remain as compatibility aliases for
existing models; their signatures are `(pen-up)`, `(pen-down)`, and
`(with-pen body ...+)`. New code should use the wire terminology.

## 5. Movement

All directions below are in the current local frame. Distance expressions are
evaluated exactly once and multiplied by the current movement scale.

### `(forward distance)` / `(forwards distance)`

Moves along local `+X`.

### `(back distance)` / `(backward distance)` / `(backwards distance)`

Moves along local `-X`.

### `(move direction distance ... [feed descriptor | steps count])`

`direction` is a contextual keyword and does not require quoting:

```racket
(move forward distance)   ; +X
(move forwards distance)  ; +X
(move back distance)      ; -X
(move backward distance)  ; -X
(move backwards distance) ; -X
(move left distance)    ; +Y
(move right distance)   ; -Y
(move up distance)      ; +Z
(move down distance)    ; -Z
```

A lexical variable with the same name as a direction does not affect parsing.

Multiple direction/distance pairs form one displacement in the current local
frame:

```racket
(move forward 10 up 1)
```

The optional contextual `feed` pair marks the resulting edge. Bare `start`,
`center`, and `end` are contextual DSL keywords and need no quotation:

```racket
(move forward length feed start)
(move forward length feed (center "driven" 1.0 90))
```

The legacy quoted symbols and expressions evaluating to one of those symbols
remain valid. The four-field descriptor is described under Feeds.

This creates one diagonal edge from the old position to the new position when
the wire is on. It does not create a forward edge followed by an upward edge.
Pairs may be supplied in any order, repeated directions are added, and opposing
directions subtract. Every distance expression is evaluated exactly once in
source order. The current movement scale applies uniformly to the completed
local displacement vector.

The optional contextual `steps` pair divides that one combined displacement
into `count` equal edges:

```racket
(move forward width up rise steps 8)
```

`count` must be an exact positive integer and is evaluated once. Every target
is calculated from the original position, avoiding accumulated stepping drift.
This is particularly useful when a warp needs explicit intermediate vertices;
exporter segmentation cannot bend a chord after mapping. `feed` and `steps`
cannot be combined, and a segmented move cannot consume an already pending
feed. Mark the desired constituent segment explicitly when it needs a feed.

### `(point direction distance ... [feed descriptor])`

Calculates a point relative to the current turtle position and local frame
without relocating the turtle. It accepts the same chained directions,
scaling, contextual keywords, and evaluate-once behavior as `move`.

`point` is legal only while the wire is off. The first call stores a trace
anchor but does not insert an isolated model vertex. Each subsequent call
creates an edge from the saved anchor to the newly calculated point, then saves
the canonical, possibly snapped endpoint as the next anchor:

```racket
(point right radius)
(turn left angle)
(move up rise)
(point right radius)
```

Wire-off movement, turning, and scaling leave an open point trace intact.
Calling either `wire-on` or `wire-off` terminates it; a lone anchor is silently
discarded. An open anchor at export or program termination is legal.

Inline `feed` applies to the edge ending at that call. It is an error on the
first point because no edge exists. Zero-length point edges follow ordinary
zero-movement feed rules. Completed point edges use current wire diameter,
exact endpoint merging, and proximity snapping. The point anchor is part of
the complete turtle state saved and restored by `push`, `pop`, and `from-here`.

### `(with-points body ...+)`

Runs `body` as an independent, exception-safe point trace. Wire must be off and
no point trace may already be active on entry. The final trace anchor is
discarded on normal or exceptional exit; generated geometry, position,
orientation, scales, settings, and body result values otherwise survive.

Use a direct `(wire-off)` call as the lower-level way to snip an open point
trace without first turning the wire on.

### `(spread direction distance [feed descriptor] | [port (name gap length ...)])`

Creates one full segment centered at the current position without moving the
turtle. Conceptually, the turtle stretches a conductor equally in both
directions and leaves it in place.

- Wire on: creates exactly one centered edge.
- Wire off: creates no edge and changes no turtle state.
- Pending feed: applies to the centered full edge.
- Final position and all other turtle state are unchanged.

All six `move` direction words are accepted. Opposite names create identical
geometry with reversed edge orientation, which matters for `'start` and `'end`
feed locations.

A `port` clause constructs a centered or endpoint differential fixture while
building the spread, rather than overlaying a second wire on an existing edge:

```racket
(with-wire
  (spread forward half-wave
          port (feedpoint gap inch anchor center)))
```

The port direction is inferred from `spread`. `gap` is required; `diameter`
and `feed` are optional; `anchor` defaults to `center` and may be `start`,
`center`, or `end` relative to the full spread. The resulting conductor has
one or two ordinary wire edges around the dedicated one-segment port fixture.

### `(rectangular-wire-mesh length width length-divisions width-divisions)`

Traces a rectangular planar wire grid in the turtle's local forward/left plane,
centered on the current turtle position without moving it. `length` runs along
local forward and `width` along local left. The division counts are positive
integers that count cells, so a `length-divisions` by `width-divisions` mesh has
`width-divisions + 1` forward wires and `length-divisions + 1` left wires.
Every crossing is a shared model vertex, so the resulting conductors are
electrically connected as a mesh rather than merely crossing in the preview.

```racket
(rectangular-wire-mesh 4 2 8 4) ; 4 m by 2 m, with 8 × 4 cells
```

It always generates conductors; no surrounding `with-wire` is needed. It
preserves the full turtle state, including the caller's wire state, position,
orientation, scale, and diameter. A pending feed is rejected because a mesh has
no unambiguous edge on which to place it.

### `(cuboid-wire-mesh size dimensions divisions counts [anchor placement])`

Builds an electrically connected wire grid over all six faces of a cuboid:

```racket
(with-conductivity 35000000
  (cuboid-wire-mesh
    size (list (* 52 millimeter) (* 32 millimeter) (* 100 millimeter))
    divisions '(8 6 16)
    anchor top))
```

`size` and `divisions` are three-element lists or vectors in local
forward/left/up order. Division counts describe cells, so a count of eight
places nine wire planes across that axis. The default anchor is `center`;
directional face, edge, and corner anchors use the same `front`, `back`,
`left`, `right`, `top`, and `bottom` vocabulary as `cuboid`.

The anchor must coincide with a grid junction. Consequently, every axis left
centered by an anchor needs an even division count. For example, `anchor top`
requires even forward and left counts, while a three-face corner anchor has no
parity requirement. This guarantees that the turtle position is an explicit
model vertex suitable for attaching a feed or another conductor.

The helper calculates one uniform equal-area wire diameter from the cuboid's
surface area and the total length of its unique grid edges. It captures the
active wire material or `with-conductivity` setting on every edge, and restores
the caller's position, orientation, scale, wire state, and diameter afterward.
The dimensions and derived diameter share the same local coordinate system, so
both honor enclosing `with-scale` and `scale-all` forms. No surrounding
`with-wire` is needed.

### `(move-nearest)`

Moves to the closest existing model vertex, copying its coordinates exactly.
The search excludes vertices equal to the current point and the source of the
immediately preceding movement. Ties retain vertex creation order. Wire state
controls whether the closing movement draws.

### `(here)` and `(goto coordinates)`

`here` returns the current global `point3`. `goto` moves directly to such a
global coordinate, ignoring local orientation and movement scale while still
honoring wire and pending-feed state:

```racket
(define origin (here))
(move forward 10)
(goto origin)
```

### Zero movement

Zero distance is legal and creates no edge. It is an error when a feed is
pending because no segment would receive the feed.

## 6. Rotation

Rotations occur in place around local axes and use degrees.

### `(turn direction degrees [direction degrees] ...)`

```racket
(turn left degrees)   ; positive local Z
(turn right degrees)  ; negative local Z
(turn up degrees)     ; negative local Y
(turn down degrees)   ; positive local Y
(turn roll-left degrees)  ; negative local X
(turn roll-right degrees) ; positive local X
```

The directions are contextual keywords. Chained rotations occur sequentially
in source order because 3D rotations do not commute. Roll names use the
turtle's point of view looking forward: roll-left lowers local `+Y`.

### Axis-specific forms

```racket
(turn-x degrees)
(turn-y degrees)
(turn-z degrees)
(turn-axis degrees x y z)
```

`turn-axis` accepts any finite, nonzero vector in local coordinates and
normalizes it internally. Vector magnitude has no effect.

## 7. Scale

### `(scale factor)`

Multiplies the current movement and solid-geometry scale by a positive factor.
Wire diameter is unchanged.

### `(scale-all factor)`

Multiplies movement, solid-geometry, and wire-diameter scale by a positive
factor.

### `(with-scale factor body ...+)`

Temporarily multiplies movement and newly registered solid-geometry scale for
the body, then restores the prior scale on every exit. This includes Manifold
bodies, solid primitives, sheet coordinates and thickness, and explicit port
dimensions. It does not change ordinary wire diameter; use `scale-all` for
that. Automatic wavelength-derived port dimensions are already SI values and
are not scaled a second time. The form does not rewind position, orientation,
wire state, other settings, or generated geometry.

Neither scaling form changes the global `maximum-segment-length` setting.

## 8. Turtle State Stack

### `(push)` and `(pop)`

`push` saves position, orientation, wire state, movement and diameter scales,
base diameter, and previous-movement information. `pop` restores that state.
Generated geometry is global and is not removed. Popping an empty stack is an
error; exiting a model with unmatched pushes is legal.

### `(from-here body ...+)`

Exception-safe `push`/`pop`. Returns the body's values, restores the complete
turtle state, and retains geometry generated inside the body.

`with-push` remains as a compatibility alias.
Its signature is `(with-push body ...+)`, identical to `from-here`.

### `(reflect direction body ...+)`

Executes `body` exactly once and mirrors its wire edges and `with-traces`
sheets across a plane through the turtle position captured on entry. The plane is
oriented in the local frame captured on entry:

- `up` or `down`: negate local Z across the local XY plane;
- `left` or `right`: negate local Y across the local XZ plane;
- `forward`, `forwards`, `back`, `backward`, or `backwards`: negate local X
  across the local YZ plane.

Opposite direction names intentionally select the same plane. Reflected edges
retain their diameters but never copy feeds. Vertices in the plane are shared,
and an edge wholly in the plane is not duplicated. Vertex snapping applies to
the copy. Arbitrary Racket effects in the body occur only once; the body's
result values and final turtle state are preserved. The body must not reset or
replace the current model.

A mirrored trace keeps the material, thickness, and mesh settings of its
original and receives a generated name. A trace whose footprint is invariant
under the reflection is registered once.

### `(radial-repeat count body ...+)`

Executes `body` at `count` evenly spaced headings around the entry frame's
local up axis. The first copy uses the current heading. Later copies use
absolute `index * 360/count` rotations from the captured entry orientation, so
roundoff does not accumulate between copies. `count` must be an exact positive
integer and is evaluated once.

Every copy begins with the complete entry turtle state, and the form restores
that state on normal or exceptional exit. Geometry is retained. The body truly
executes `count` times, so ordinary side effects and feeds are repeated too.
The form returns `void`.

`radial-iterations` is available in the body as an outermost-to-innermost list
of zero-based `(index count)` pairs. For example, the third copy of six
containing the fifth copy of eight sees:

```racket
'((2 6) (4 8))
```

This supports nested radial repetition without losing the outer context.
Using `radial-iterations` outside `radial-repeat` is an error. Entering with a
pending feed, leaving an iteration with an unconsumed feed, or resetting the
model in the body is also an error.

## 9. Coordinate Warping and Surfaces

### `(with-warp mapper body ...+)`

Generates `body` in a transformed coordinate space. `mapper` receives local
`x`, `y`, and `z` and must return a list containing exactly three finite real
coordinates. It should be deterministic because a shared logical endpoint may
be mapped once for each incident edge:

```racket
(with-warp
 (lambda (x y z)
   (list x y (+ z (/ (+ (* x x) (* y y)) (* 4 focal-length)))))
 (construct-flat-dish-grid))
```

The mapper's coordinate system is the turtle frame captured on entry: `x` is
forward, `y` is left, and `z` is up. Returned coordinates are interpreted in
that same fixed frame. Only emitted model vertices are mapped; turtle movement,
`here`, and point tracing remain in ordinary logical space inside the body.
On every exit, the complete entry turtle state is restored like `from-here`,
while transformed geometry and the body's return values are retained.

Warps may not be nested. `move-nearest`, `reset-model!`, and a `reflect` call
inside a warp are rejected because they require an inverse or an ambiguous
physical frame. A warp may be wrapped by `reflect`, which copies the completed
physical geometry. Collapsing a nonzero logical edge to one mapped point is an
error.

### `(with-surface height-function body ...+)`

Height-field shorthand for the common case. `height-function` receives
entry-local `x` and `y` and returns one finite real height. The effective map
is `(list x y (+ z height))`, so logical `z` remains a straight-up offset in
the enclosing coordinate system rather than an offset along the surface
normal.

```racket
(define (paraboloid-height x y)
  (/ (+ (* x x) (* y y)) (* 4 focal-length)))

(with-surface paraboloid-height
  (construct-flat-dish-grid))
```

Warping maps vertices, not the continuous interior of an edge. Each edge is
the straight chord between mapped endpoints, so curved paths need enough
explicit points for the desired approximation. Exporter segmentation cannot
bend an existing chord. Snapping, feeds, `wire-used`, viewing, and exporters
use the resulting physical geometry. Movement scaling occurs before mapping;
wire diameter is unchanged.

### `(paraboloid focal-length)`

Returns the centered height function
`(x² + y²) / (4 * focal-length)` for use with `with-surface`:

```racket
(with-surface (paraboloid focal-length)
  (construct-flat-dish-grid))
```

`focal-length` must be a positive finite real number. The aperture plane is
local XY and the surface rises along local positive Z.

### `(cylinder radius)`

Returns a three-coordinate mapper for `with-warp`. Local X is arc length around
the cylinder, local Y is its axis, and local Z is an inward radial offset. At
X zero, logical and physical axes coincide; the unoffset surface curves toward
local positive Z:

```racket
(with-warp (cylinder radius)
  (with-wire
    (move forward (* 2 pi radius) steps 48)))
```

One circumference returns to the seam. `radius` must be positive.

### `(dome radius)` and `(bowl radius)`

Return hemispherical height fields for `with-surface`. Both place their vertex
at local origin and accept coordinates within the radius:

- `dome` falls away from its crown toward local negative Z;
- `bowl` rises away from its bottom toward local positive Z.

Their respective formulas are `sqrt(radius² - x² - y²) - radius` and its
negative. Coordinates outside the circular domain produce an error; tiny
floating-point overshoot at the rim is tolerated.

### `(catenary span sag)`

Returns a centered hanging-catenary height field for `with-surface`. The curve
runs along local X and is extruded unchanged along local Y. Its supports are at
`x = -span/2` and `x = span/2`, both at height zero; its lowest point is at
`x = 0`, at height `-sag`:

```racket
(with-surface (catenary support-spacing center-sag)
  (construct-segmented-hanging-wire))
```

Both arguments must be positive finite real numbers. `span` calibrates the
curve but does not restrict its domain, so coordinates beyond the nominal
supports continue along the same mathematical catenary. As with every warp,
the body must emit intermediate vertices: one straight edge between the two
supports would remain a straight chord and would not represent the sag.

## 10. Feeds

### `(feed descriptor)`

Marks the next nonzero edge. A descriptor may be a bare contextual location,
a legacy quoted location symbol, a computed expression returning a location
symbol, or a named excitation:

```racket
(feed center)
(feed 'start)                         ; compatibility form
(feed (center "A" 1.0 0))
(move forward half-wave feed (end "B" 1.0 90))
```

The named form is `(LOCATION NAME AMPLITUDE PHASE)`. `LOCATION` is `start`,
`center`, or `end`; `NAME` is a nonempty string unique within the model;
`AMPLITUDE` is a nonnegative voltage magnitude; and `PHASE` is a real angle in
degrees. Shorthand feeds receive deterministic unused names such as
`"feed-1"`. Multiple feeds are driven simultaneously.

These parenthesized descriptors are contextual macro syntax, not calls to
procedures named `start`, `center`, or `end`. A bare location in feed position
therefore remains a keyword even if a lexical binding has the same spelling.
`move`, `point`, and `spread` accept the same descriptors inline.

Before the marked edge, the program may rotate or change non-movement settings.
These are errors while a feed is pending:

- another `feed`;
- wire-off movement;
- zero movement;
- module termination without a consuming edge.

A completed `point` edge may consume a feed while ordinary turtle movement is
wire-off. Inline feed notation on the first point of a trace is an error
because that call establishes only an anchor.

Target behavior:

- NEC2C: complex excitation voltage on the first, middle, or last solver
  segment;
- MMANA: `b`, `c`, or `e` source designation plus amplitude and phase;
- MATLAB: center feeds only; start or end feeds produce an export error.

The procedural constructor is
`(make-feed-spec location [name #f] [amplitude 1.0] [phase 0.0])`. It accepts
`'start`, `'center`, or `'end`; a missing name is assigned when the feed is
attached. It is useful to calculated geometry that supplies a descriptor to a
lower-level operation:

```racket
(define driven (make-feed-spec 'center "driven" 1.0 90))
(move forward half-wave feed driven)
```

## 11. Model Lifecycle and Inspection

### `(clear-wires)`

Clears all vertices and edges and returns the turtle to the origin with its
initial orientation and wire drawing off. It also clears the turtle stack,
point-trace anchor, and any pending feed. Model settings—including frequency,
ground, height, segmentation, impedance, and wire diameter—are preserved.

Use this when regenerating geometry interactively under the current `(model
...)` declaration. It may not be called inside `with-warp`, `with-surface`, or
`radial-repeat`.

### `(clear-bodies)` and `(clear-mesh-constraints)`

`clear-bodies` closes owned Manifold handles and clears bodies, sheets, ports,
lumped components, and impressed sources. `clear-mesh-constraints` clears only explicit
`mesh-point`/`mesh-plane` annotations. `reset-model!` calls both through reset
hooks.

```racket
(clear-wires)             ; regenerate only centerline geometry
(clear-bodies)            ; regenerate only physical geometry
(clear-mesh-constraints)  ; discard manual Yee-grid constraints
```

### `(reset-model!)`

Clears geometry, turtle state (including any point-trace anchor), stack,
pending feed, and settings.

### `(validate-model!)`

Currently verifies that no feed marker remains unused.

`(validate-solid-scene! [scene (current-solid-scene)])` verifies unique names,
material overlap/precedence rules, and solid-scene consistency. The language
module-begin runs both validators automatically. Call them explicitly after
interactive construction with ordinary `(require antenna-turtle)`.

### `(current-position)`

Returns the current `point3`.

`here` is the preferred geometry-facing synonym.

### `(current-wire-diameter)`

Returns base diameter multiplied by the active diameter scale.

### `(current-antenna-model)`

A parameter containing the mutable `antenna-model` value.

The corresponding solid-scene parameter is `(current-solid-scene [scene])`.
`(model-bodies [scene])`, `(model-sheets [scene])`, `(model-ports [scene])`,
`(model-components [scene])`, and `(model-sources [scene])` return its lists, defaulting to the current
scene. `(model-mesh-constraints)` returns the current manual constraints.

```racket
(for ([port (in-list (model-ports))])
  (printf "port: ~a\n" (lumped-port-name port)))
```

### `(model-vertices [model])` and `(model-edges [model])`

Return model vertices and edges; the current model is the default.

### `(wire-used [model])`

Returns the sum of the model's physical wire-edge lengths in metres; the
current model is the default. This is an odometer over completed geometry, so
saved readings can measure one construction without special marker state:

```racket
(define mark (wire-used))
(curl)
(define curl-length (- (wire-used) mark))
```

The result reflects actual final endpoints after movement scaling, arbitrary
rotations, point tracing, snapping, and reflection. Wire-off movement, a lone
point anchor, and solver subdivision do not contribute. Deliberately generated
overlapping edges each count because each represents a laid wire edge.

### Public structures

```racket
(point3 x y z)
(vertex id point)
(feed-spec location name amplitude phase)
(ground-spec kind relative-permittivity conductivity)
(wire-edge id start end diameter feed-info)
(antenna-model vertices edges)
```

`wire-edge-feed-location` returns `#f`, `'start`, `'center`, or `'end`.
`wire-edge-feed-name`, `wire-edge-feed-amplitude`, and
`wire-edge-feed-phase` expose the remaining excitation metadata.
`wire-edge-feed?` remains available as a Boolean convenience predicate.
`wire-edge-material` returns the conductor material captured when the edge was
created, defaulting to `pec`; `wire-edge-conductivity` returns its finite S/m
value or `#f` for PEC.
`wire-edge-maximum-segment-length` returns the local positive length captured
by `with-max-length`, or `#f` when the edge uses global segmentation.
All structure predicates and accessors are exported. A `ground-spec` has kind
`'none`, `'perfect`, or `'real`; only real ground carries numeric material
fields. `antenna-model` also
exports mutators because it is declared mutable; tooling should prefer normal
turtle operations unless deliberate model transformation is required.

### `(edge-length edge)`

Returns Euclidean edge length.

### `(edge-segment-count edge maximum-length)`

Returns the solver subdivision count, including odd-count adjustment for a
center-fed edge. The exact signature is
`(edge-segment-count edge [fallback-maximum-length
(maximum-segment-length)])`. An edge-local value recorded by `with-max-length`
takes precedence over the fallback argument.

## 12. Geometry Viewer

### `(show-model [model] [#:vertices? vertices?] [#:wire-color color] [#:wire-width line-width] [#:wire-opacity alpha] [#:width width] [#:height height] [#:aspect-ratio ratio] [#:legend? #f])`

Opens the current model in a separate interactive Plot3D window. The optional
`model` defaults to `(current-antenna-model)`. Drag the plot to rotate it.

Conductors default to medium blue (`"steelblue"`) and feed locations are marked
in red. `#:wire-color` accepts a Plot3D color such as `"navy"` or `"orange"`.
`#:wire-width` selects a positive screen-space line width and defaults to `2`;
`#:wire-opacity` ranges from `0` (invisible) through `1` (opaque) and defaults
to `1`. These settings affect conductor lines only, leaving feeds, ports,
vertices, and other annotations opaque. A useful dense-model view is
`(show-model #:wire-width 1 #:wire-opacity 0.25)`. With `#:vertices? #t`, every
Antenna Turtle vertex is also marked. `width` and `height` are positive integer
window dimensions and default to `900` and `700`.
`#:aspect-ratio` is an additional width-to-height projection multiplier and
defaults to `1` for an undistorted view.

When Manifold support is available, the same view also renders registered
volume bodies, `form surface` bodies, and planar sheets and includes them in
its automatic bounds and legend. These are the authored solids, including the
PEC body from which NEC2C reconstructs its surface-patch lattice; wire
centerlines remain lightweight lines and no OpenEMS simulation port is
derived. Consequently, a multi-feed NEC2C array can be previewed normally.

The viewer gives every coordinate axis the same metric range and dynamically
adjusts the Plot3D viewport during rotation so horizontal and vertical screen
units remain equal. This avoids both independent data-axis stretching and the
angle-dependent distortion of Plot3D's normal fit-to-window behavior. It
renders DSL edges before solver subdivision and uses a fixed visible line
width rather than physical conductor diameter. Plot3D windows use independent
GUI eventspaces, so they remain interactive while a synchronous solver call is
running. The legend occupies a separate side panel instead of covering the
model; its **Show legend** checkbox reveals the panel on demand. Pass
`#:legend? #t` to start with it visible. An empty model or an unused pending
feed is an error.

The command-line equivalent is:

```sh
raco antenna-turtle build model.rkt --view
```

### `(show-solid-model [#:width 900] [#:height 700] [#:aspect-ratio 1] [#:legend? #f] [#:wire-segments 24])`

Opens registered Manifold volume bodies, planar sheets, and any ordinary
Turtle wire network in a proportion-preserving Plot3D window. Wires are shown
as the same temporary capsule union used by OpenEMS, including its derived
physical feed gap. `#:wire-segments` controls circular tessellation. PEC,
dielectric, and sheet geometry receive distinct materials. Derived and
explicit lumped ports appear as red boxes with a polarity arrow. This is a
geometry preflight viewer; the OpenEMS-generated `model.xml` remains the
authoritative view of the final Yee mesh and CSXCAD properties.
Like `show-model`, this window remains interactive during a blocking
`openems-sweep` call. Its external legend starts collapsed; pass
`#:legend? #t` when it should be visible initially.

## 13. Physical Solid Scene and OpenEMS

The high-level solid constructors follow the turtle frame and use centered
placement by default:

```racket
(define fr4 (dielectric name fr4 er 4.4))

(with-scale millimeter
  (with-material fr4
    (cuboid name substrate size '(150 150 1.6) anchor bottom))

  (sheet rect name ground size '(150 150) mesh-edges exact)

  (from-here
    (move up 1.6)
    (sheet rect name patch size '(89 70) mesh-edges metal))

  (from-here
    (move left -13)
    (port up name feed gap 1.6 size 2 anchor start)))
```

`cuboid` dimensions are `(length width height)`, corresponding to turtle
forward/back, left/right, and up/down. `sphere` takes `radius` or `diameter`.
`cylinder` and `capsule` take `length` plus `radius` or `diameter`; their axes
follow turtle up. A capsule's length is the cylindrical center-to-center
length, and `anchor start` or `anchor end` selects the corresponding sphere
center so consecutive capsules enmesh exactly.

`anchor center` is the primitive default. A face name (`front`, `back`,
`left`, `right`, `top`, or `bottom`) slides that bounding-box face onto the
turtle. A list combines orthogonal faces, as in `anchor '(bottom left)`.
Curved and imported geometry deliberately uses its bounding box for these
anchors. The programmer remains responsible for whether that is meaningful.

`(stl [name object-name] path path-expression ...)` reads either binary or ASCII STL and
places it through the same turtle, material, precedence, anchor, and
`with-scale` pipeline. STL has no unit metadata; coordinates are interpreted
as metres outside a scaling scope. `read-stl-solid` is the lower-level reader
for callers that need to apply Manifold CSG before registering the result.

`with-material` supplies a scoped default. Constructors choose backend-neutral
default precedence values: dielectric 10 and PEC/conducting geometry 20.
`precedence` overrides the default. OpenEMS maps precedence to CSXCAD priority;
future backends may instead use it to resolve mesh-region ownership.

Names are optional on scene objects. Every explicit name uses the contextual
`name value` pair; no constructor has a positional name. Omitting it assigns a
fresh uninterned symbol with a descriptive prefix; supply an
explicit name when code, plots, or measurements need a stable human-facing
reference. This makes repeated geometry procedures safe without requiring
their callers to manufacture names. A bare identifier is a concise literal
label (`name feed`); strings and expressions such as
`name (gensym 'fixture)` are also accepted.

Ports are centered on the turtle by default. `anchor start` instead places the
port's negative-direction terminal at the turtle, while `anchor end` places
its positive-direction terminal there; the names are relative to the declared
port direction and continue to work after turtle rotation. `size n` is a
square transverse profile. Use `size '(width depth)` or separate `width` and
`depth` settings for a rectangular profile.

Given a registered `lumped-port`, `(lumped-port-start port)` and
`(lumped-port-stop port)` return its negative- and positive-direction terminal
centers as `point3` values. This is convenient for geometry diagnostics:

```racket
(define input-port (first (model-ports)))
(list (lumped-port-start input-port) (lumped-port-stop input-port))
```

### Solid constructor reference

The solid DSL uses contextual `setting value` pairs rather than Racket
keywords. Settings may appear in any order and at most once. The exact public
forms are:

```racket
(with-material material body ...+)

(pcb-stack ground-material substrate-material size dimensions)

(body [name value] geometry manifold-solid
      [material material] [priority integer | precedence integer]
      [coordinates (local | world)] [anchor anchor]
      [metal-thickness length])

(cuboid [name value]
        [size (list length width height)
         | length length width width height height]
        [material material] [precedence integer]
        [anchor anchor] [metal-thickness length])

(sphere [name value] (radius radius | diameter diameter)
        [material material] [precedence integer]
        [anchor anchor] [segments integer]
        [metal-thickness length])

(cylinder name-and-settings ...)
(capsule name-and-settings ...)
;; cylinder and capsule settings:
;;   [name value] length length (radius radius | diameter diameter)
;;   [material material] [precedence integer] [anchor anchor]
;;   [segments integer] [metal-thickness length]

(stl [name value] path path
     [material material] [precedence integer] [anchor anchor])

(sheet rect [name value]
       [size (list length width) | length length width width]
       [material material] [precedence integer | priority integer]
       [anchor (center | forward | back | left | right)]
       [mesh-edges (exact | metal)] [thickness length])

(sheet [name value] points point-list
       [material material] [precedence integer | priority integer]
       [coordinates (local | world)]
       [mesh-edges (exact | metal)] [thickness length])

(port direction [name value] [impedance ohms]
      [gap length] [size size | width width depth depth]
      [anchor (start | center | end)]
      [precedence integer | priority integer])

(electric-dipole-source direction
      [name value] [length length] [amplitude real]
      [anchor (start | center | end)])
```

A rectangular sheet defaults to `anchor center`. An edge anchor places the
midpoint of that edge at the turtle position in the local frame. For example,
`(sheet rect size '(100 50) anchor back)` extends 100 units forward.
`forwards` and `front` are aliases for `forward`. `backward`, `backwards`,
and `rear` are aliases for `back`.

`electric-dipole-source` is an experimental OpenEMS-only hard impressed
electric-field source, following the excitation used by OpenEMS's canonical
infinitesimal-dipole example. It follows the turtle position and frame but creates no
conductor geometry, port, feed gap, reference impedance, or network
measurement. Its default length is wavelength/100 and its default amplitude is
1 V/m along the selected direction. The two endpoints are hard Yee-mesh coordinates;
the source therefore spans
the mesh without imposing the transverse refinement of a physical probe or
coupling loop.

Use it to excite free-space fields, search for cavity modes, and compare an
ideal electric dipole with a physical antenna. The returned
`openems-source-result` supports field capture, portable OpenEMS reports, and
`openems-radiation-grid`. It deliberately does not support S-parameters,
VSWR, input impedance, or power-budget functions: those quantities require a
physical port. Field captures retain the authored source amplitude rather than
being normalized to one watt incident power, and NF2FF values represent
directivity derived from radiated power.

The initial implementation permits one impressed source and no simultaneous
lumped ports. It is a mode-excitation tool, not a model of how strongly a real
probe couples to a cavity.

`pcb-stack` places a dielectric cuboid and a full rectangular ground sheet
at the turtle's bottom-center position. Its dimensions are length, width, and
height in the active scale. It returns the dielectric body and moves the
turtle to the top center in its local frame, ready for top-layer traces.
`(pcb-stack-ground-spacing sheet)` returns the substrate thickness in meters
for a ground sheet created by `pcb-stack`, or `#f` for any other sheet.

```racket
(with-scale millimeters
  (pcb-stack copper matte-pla size '(80 25 1.6))
  (move back 40)
  (with-traces 4.4 material copper
    (move forward 80)))
```

`with-material` is syntax over
`(call-with-solid-material material thunk)`. The parameter
`(current-solid-material [material])` holds the scoped value, while
`(current-geometry-scale)` reports the accumulated scale used for new solid
dimensions. The material parameter defaults to `pec`. Libraries can use the
procedural form without manufacturing DSL
syntax:

```racket
(call-with-solid-material copper
  (lambda () (sheet rect size '(20 10))))
```

`direction` accepts `forward`, `forwards`, `back`, `backward`, `backwards`,
`left`, `right`, `up`, or `down`. `anchor` is `center` by default and may be a
face symbol (`front`, `back`, `left`, `right`, `top`, or `bottom`) or a list of
orthogonal faces. `stl` and other arbitrary solids use their bounding box for
anchoring. `segments` controls radial tessellation of curved primitives.

`material` defaults to the current `with-material` value. `precedence`
defaults to 10 for dielectrics and 20 for PEC/conductors. A conductive sheet
inherits its material's absolute default foil thickness when present;
otherwise `thickness` is required. `mesh-edges` defaults to `metal` for metal
sheets. Ports default to `model-impedance`, use wavelength/1000 for omitted
dimensions, and receive automatic precedence between touching dielectric and
metal geometry.

An idiomatic two-port microstrip fixture therefore needs very few settings:

```racket
(with-scale millimeters
  (with-material fr4
    (cuboid size '(80 50 1.6) anchor bottom))
  (with-material copper
    (sheet rect size '(80 50))
    (move back 20 up 0.8)
    (port up name input gap 1.6 size 3)
    (move up 0.8)
    (with-traces 3 (move forward 40))
    (move down 0.8)
    (port up name output gap 1.6 size 3)))
```

The one-argument `(cylinder radius)` remains the wire-warp mapper documented
in section 9. Supplying solid settings selects the solid primitive instead.
`read-stl-solid` is the procedural `(read-stl-solid path)` reader; it returns
an unregistered Manifold solid for CSG use.

### `export-stl`

The shortest way to export a single board with automatic knife guides is
`(export-stl "board.stl" #:trough-sheets 'auto)`.

```racket
(export-stl path [#:body name] [#:bodies selection]
                 [#:trough-sheets selection]
                 [#:trough-width 0.4] [#:trough-depth 0.25]
                 [#:port-taper-width #f] [#:port-taper-length 3])
```

`export-stl` writes the selected solids to a binary STL in millimeters.
For a model with several bodies, use `#:body` with a symbol name, or use
`#:bodies` with `'all` or a nonempty list of symbol names. Bodies keep their
model positions. Bodies that touch or overlap are unioned, and bodies with
clearance between them become separate pieces in the same file. Planar
sheets, ports, and lumped elements stay outside the STL.

```racket
(export-stl "calibration-microstrips.stl" #:bodies 'all #:trough-sheets 'auto)
```

Request knife guides with `#:trough-sheets 'auto`. This selects conductive
sheets that overlap the top, bottom, or axis-aligned side planes of each
selected body's bounds. Each guide cuts into the body from the face that
carries its sheet. Bodies without matching sheets are exported without guides
when another selected body has matching sheets.
Pass a list of sheet names (symbols or strings) to limit which foil
footprints get guides. The default empty list exports the body without guides.

```racket
(export-stl "coupon.stl"
            #:body 'printed-pla
            #:trough-sheets 'auto
            #:trough-width 0.4
            #:trough-depth 0.25)
```

Width and depth are in millimeters and default to the values shown. The
export unions the selected foil footprints on each face and cuts a shallow trough on the
waste side of the resulting edges. The inner lip follows the modeled foil
edge. Troughs reach the board edge wherever the foil does, and overlapping
sheets on the same face have no cut line at the join. If a ground sheet
covers the entire face, its outline produces no trough within the board.
The model geometry used for simulation stays intact.

For repeatable connector launches on a rectangular board, add
`#:port-taper-width` and `#:port-taper-length` in millimeters:

```racket
(export-stl "coupon-sma.stl"
            #:trough-sheets 'auto
            #:port-taper-width 1.2
            #:port-taper-length 3)
```

The guides taper to the specified width at the board edge, centered on each
vertical edge port. The taper starts at the full feed width the specified
distance inward. The feed must be straight and match the port width over
that distance. The default taper length is 3 mm. The taper applies to the
top-face cutting guides and leaves the model's simulated feed geometry intact.

### Planar turtle traces: `(with-traces width settings ... body ...)`

`with-traces` sweeps a constant-width conducting sheet along ordinary turtle
movements. It is the planar-sheet counterpart to `with-wire`:

```racket
(with-traces width
  [name value] [material material] [thickness length]
  [priority integer | precedence integer]
  [mesh-edges (metal | exact)]
  [join (miter | bevel)] [miter-limit factor]
  body ...+)
```

The width, explicit thickness, and all turtle movement are interpreted in the
active `with-scale`. `miter-limit` defaults to 4, `join` to `miter`, material
to the current solid material, and name to a fresh scene-local symbol.
`mesh-edges metal` is the default. Use `mesh-edges exact` to place OpenEMS
mesh lines on orthogonal trace boundaries, including inside corners and
holes, without the shifted metal-edge pairs. Oblique segments still receive
width-based refinement.

```racket
(with-scale millimeters
  (with-traces 3
    name resonator
    material copper
    (move forward 20)
    (turn left 45)
    (move forward 12)
    (turn left 135)
    (move forward 8)))
```

The path may turn through arbitrary angles, but all movement must remain in
the globally aligned XY, XZ, or YZ plane in which the scope began. Leaving the
plane, branching with `from-here` or `push`/`pop`, nesting `with-traces`, or
mixing active wire construction into the scope is an error. Returning to the
starting point creates a closed trace with an open center rather than filling
the loop. Open paths have butt ends.

Corners default to `join miter` with `miter-limit 4`; an excessively long
miter falls back to a bevel. `join bevel` requests bevels directly. Other
settings are `name`, `material`, `thickness`, `precedence`, and `priority`.
The catalog `copper` material supplies its 35-micrometer foil thickness and
normal conductor precedence when those settings are omitted.
One scope creates one sheet and has one width. Adjacent scopes are independent
and are not joined automatically.

OpenEMS examines the completed outline. A wholly axis-aligned orthogonal trace
receives the normal 1/3-inside, 2/3-outside metal-edge treatment. An outline
with oblique edges receives enough extra rectilinear coordinates to resolve
the trace width; a mixed outline uses both strategies where applicable. The
profile minimum is three cells across a trace for `draft` and five for
`standard`. Oblique copper still has the unavoidable Yee-grid staircase, so
mesh convergence remains important for tight bends and electrically narrow
features.

### Pixelized planar geometry

`(pixelize pitch body ...+)` rasterizes sheets and traces created by its body
onto square cells in the active scale. The grid starts at the turtle position
on entry and follows the world axes of each sheet's XY, XZ, or YZ plane.
Subsequent moves and turns place geometry on that same grid. Sheets on
opposite faces use the same projected grid origin and retain their own
material, thickness, elevation, and mesh-edge settings.

```racket
(with-scale millimeters
  (pixelize 2
    (with-traces 6 mesh-edges exact
      (turn left 45)
      (move forward 25))))
```

A cell is filled according to its center. Use a pitch fine enough to retain
narrow traces and gaps, and check that intended connections share an edge.
The raster outlines feed the viewer, OpenEMS, and STL knife-guide export.
For a rasterized tapered pair, OpenEMS uses the resulting steps directly.
The pitch specifies the geometry, while OpenEMS still chooses its solver
grid. Solid bodies, wires, and explicit port geometry keep their ordinary
placement. Place fine connector geometry outside the block when it needs
to retain its original outline.

See [the printed 13 cm ground-plane example](../examples/planar/pixel-ground-plane.rkt)
for mirrored radials on the back face and a separate front-side launch.

### PCB transmission-line traces and contextual ports

The line forms draw copper from one turtle path. Start the turtle on the
signal face, with its local up pointing away from the opposite face. The
turtle advances once, so adjacent forms can share a joint.

```racket
(with-scale millimeters
  (with-material copper
    (with-tapered-pair 14 4.49 4.4 4.4 spacing 1.6
      (port name feed)
      (move forward (rescale half-wave)))
    (with-broadside-pair 4.4 spacing 1.6
      (move forward 10))))
```

| Form | Dimensions before the body |
| --- | --- |
| `with-microstrip` | Signal width, optional `spacing height` |
| `with-broadside-pair` | Strip width, optional `spacing height` |
| `with-tapered-pair` | Bottom start width, top start width, bottom end width, top end width, optional `spacing height` |
| `with-differential-pair` | Strip width, edge-to-edge gap |
| `with-coupled-lines` | Left width, right width, edge-to-edge gap, optional `spacing height` |

Dimensions use the current turtle scale. The taper is straight and changes
each width linearly. The constant-width forms can follow an open planar path
with bends. For forms that use a lower face, specify the spacing or start on
the top face of a `pcb-stack` so the line can use its substrate thickness.
Microstrip and coupled lines draw signal copper in the turtle's current plane
and use existing ground copper below it. Since `pcb-stack` leaves the turtle
on the top face, move along the board to the launch point without moving up
again. An explicit `spacing` sets the distance down to ground for contextual
ports. Broadside and tapered pairs draw both strips. OpenEMS automatically refines a
transverse band spanning the taper and roughly one layer spacing beyond each
edge. The target spacing uses the layer separation and the trace-resolution
profile. The exporter subdivides intervals between existing lines and reuses
nearby required planes at the band edges.
For a taper aligned with the solver axes, the OpenEMS driver emits
axis-aligned copper steps sampled from that grid. The step count follows
the slope, length, and grid resolution. The terminal widths and the model
outline used by STL export retain their original dimensions.

Inside these forms, `(port name feed)` uses the local line geometry and the
model's reference impedance. Use `(port name feed impedance 100)` to set a
different reference.

For `with-microstrip`, place the port before the first move or after the
last move. The microstrip source and its feeding resistance are at that
endpoint. OpenEMS measures on a separate plane **5 mm inward** by default.
Set `length` in the active drawing units to move that plane:

```racket
(with-scale millimeters
  (with-microstrip 4.5 spacing 1.6
    (port name feed length 10)
    (move forward 26)))
```

The first straight section inward from the port must be longer than the
reference offset. OpenEMS locks the reference plane and its neighboring
probe stations onto the solver mesh. The model's signal copper and ground
return must cover this section. This sets the reference plane of the
simulation without adding connector pin or shell geometry. The solver
results are normalized to the port's reference impedance.

The other line forms use contextual lumped ports. A broadside port crosses
the substrate, with its footprint extending one layer spacing along the
line and spanning the local shared trace width across it. A same-layer
differential port crosses the gap. These ports can also be placed along a
straight section between the endpoints. Endpoint footprints fit inward and
are shortened as needed to stay on the straight section. For coupled lines,
use `(port name input conductor left)` or `conductor right` to select the
trace. Use an explicit direction-based port such as `(port up ...)` for a
custom lumped launch.

Use `(terminate-line short)` after the final move of a microstrip, broadside
pair, or tapered pair. The ideal PEC bridge lies in the endpoint plane and
spans the layer spacing. A microstrip short spans the signal trace width and
contacts the existing ground copper, which must extend beneath the endpoint.
On a pair, the bridge spans the shared width of the two strips. The final
segment must follow a coordinate axis. To attach geometry at the endpoint,
use `(at-line-end body ...+)`. Its body runs at the final turtle pose after
the line and its ports are registered.

```racket
(define load 'short)  ; or 'dipole

(with-broadside-pair pair-width spacing board-thickness
  (port name feed)
  (move forward line-length)
  (case load
    [(short) (terminate-line short)]
    [(dipole) (at-line-end (draw-dipole-arms))]))
```

Use `(terminate-line z0)` as the endpoint action to place a passive resistor
equal to the model's reference impedance. It fits inward at the endpoint and
works in microstrip, broadside, tapered-pair, and differential-pair lines. For example, replace
`(port name p2)` at the end of an output microstrip with `(terminate-line z0)`
to keep the output loaded while running a single-port sweep. The termination
does not add an excitation or a measurement port.

Use one endpoint action per line. It follows the last move and turn.

### CSG bodies: `with-body`, `union`, `difference`, `intersect`, and `hull`

`with-body` collects unnamed solid primitives into one Manifold body and then
registers that result in the solid scene. Settings precede the solid forms and
use the same material, precedence, metal-thickness, and anchor vocabulary as
ordinary bodies:

```racket
(with-body [name value] [material material]
           [priority integer | precedence integer]
           [anchor anchor] [metal-thickness length]
           [form (solid | surface)]
  solid-form ...+)

(union solid-form ...+)
(difference base-solid cutter-solid ...+)
(intersect solid-form solid-form ...)
(hull solid-form ...+)
(scale factor solid-form ...+)
(mark-surface name solid-form ...+)
(mark-wire-path name wire-construction ...+)
```

```racket
(with-scale millimeters
  (with-body name shield
    material aluminum
    metal-thickness 2
    precedence 100
    anchor bottom
    (difference
      (cuboid size (list board-length board-width 12) anchor bottom)
      (from-here
        (move up 2)
        (cuboid size (list (- board-length 4)
                           (- board-width 4)
                           10)
                anchor bottom)))))
```

The primitives inside `with-body` are unnamed because only the completed body
is added to the scene and shown in its legend. The available primitives are
`cuboid`, `sphere`, `cylinder`, `capsule`, and `stl`; each retains its ordinary
dimension, segment, and bounding-box anchor settings. Turtle movement and
rotation place each primitive. The scope restores the turtle afterward, just
like `from-here`.

Top-level forms within `with-body` are unioned implicitly. An explicit `union`
is useful when a group must occupy one operand position inside another Boolean
operation. `difference` treats its first solid as the base and the remaining
solids as cutters. `intersect` requires at least two solids. `hull` produces
one convex hull around its children. Intermediate solids are temporary and do
not become separate model objects.

`mark-surface` gives selected authored boundary surfaces a persistent identity
for OpenEMS post-processing. The wrapped solid still participates normally in
the enclosing Boolean expression; the marker adds no solver geometry. Only
the portions of its boundary that coincide with the completed body's surviving
boundary are retained. Reusing a marker name unions those portions, including
across bodies. Revision 1 requires the marked and completed facets to be
axis-aligned after the model-to-solver transform.

```racket
(with-body name coax-shield form surface
  (difference
    (mark-surface coax-exterior
      (cuboid size (list outer-width outer-width line-length)))
    (cuboid size (list inner-width inner-width line-length))))
```

`mark-wire-path` is the wire/NEC analogue. It associates every wire edge
created dynamically by its body with a name, without changing geometry,
segmentation, or solver cards:

```racket
(mark-wire-path coax-feedline
  (move down feedline-length))
```

The mark follows exporter subdivision, so each NEC segment derived from those
authored edges can be recovered after a solve. Nested marks are allowed;
reflection copies marks with the reflected wire.

The ordinary one-argument `(scale factor)` operation remains stateful: it
changes the scale of subsequent turtle movement and primitives. Within a body,
`(scale factor solid-form ...)` instead uniformly scales the collected forms
about the turtle's current point. Per-axis stretching is deliberately reserved
for a future `stretch` operation.

`with-body` also accepts `form solid` (the default) or `form surface`.
`form solid` retains the completed Manifold as an OpenEMS STL volume. The
OpenEMS mesher adds an interior coordinate when a PEC body's bounding extent
would otherwise have fewer than two cells. Build hollow PEC enclosures from
separate wall bodies when relying on this rule: a completed Boolean
`difference` exposes the enclosure's outer bounds, not each wall thickness.

`form surface` is an opt-in PEC-only representation shared by OpenEMS and
NEC2C. For OpenEMS, the exporter converts every surviving triangle of the
final Manifold boundary—including inner faces created by `difference`—to
native CSXCAD metal polygons and adds their planes as critical mesh
coordinates. Every facet must be axis-aligned after the model-to-solver
transform. Omitting `material` forces PEC and prints a notice; explicit
`material pec` is allowed, and an explicit non-PEC material is an error. The
manifest records `form`, `material_source`, and representation
`"pec-boundary-surfaces"`.

For NEC2C, Revision 1 supports a deliberately constrained solid-body workflow:
build a closed Manifold union from overlapping, translated cuboids. Internal
faces disappear in the Boolean union. The remaining exterior is inspected in
the coordinate frame captured on entry to `with-body`, reconstructed as a
predictable rectangular lattice, and emitted as outward-normal MFIE `SP`
patches. The completed body may then be rotated or translated freely; rotations
of individual cuboids and other oblique local facets are rejected. Patch edge
length is bounded by `maximum-nec2c-patch-length`.

A wire endpoint may attach where it lies on an exterior face and is not
coplanar with that face. NEC requires the junction at a patch center, so export
snaps to the nearest reconstructed patch center by rigidly translating the
entire connected wire component. Its length, angles, and internal feed position
are preserved. Multiple contacts that demand incompatible translations are an
error. Perfect or real NEC ground may be used normally; the body itself remains
PEC, and no patch corner may be below ground. The portable NEC report includes
the surface lattice and the translated wire geometry.

### `(mesh-point)` and `(mesh-plane xy|xz|yz)`

Registers hard rectilinear-mesh constraints at the turtle's current global
position. `mesh-point` requires X, Y, and Z mesh coordinates through that
point. `mesh-plane xy` requires its global Z coordinate, `mesh-plane xz`
requires its global Y coordinate, and `mesh-plane yz` requires its global X
coordinate. The constraint is captured immediately; `from-here` restores the
turtle state but does not remove it. An enclosing `with-scale` affects the
movement used to reach the point and does not scale the captured coordinate a
second time.

OpenEMS transforms constraints with the rest of the scene and supplies them to
`SmoothMeshLines` before automatic metal-edge refinement. A point remains
valid under any rigid transform. A plane whose global normal becomes oblique
to the solver's Yee grid after automatic one-port alignment is an error.
Manual coordinates take precedence when automatic metal-edge lines conflict,
and the generated driver verifies that smoothing retained every requested
coordinate before starting FDTD. Closely spaced manual constraints are honored
and can therefore reduce the global Courant timestep substantially.

Constraints do not expand the simulation domain and must fall within its
automatically padded bounds. They are recorded in the reproducibility manifest
and are cleared by `clear-bodies` and `reset-model!`.

The lower-level `(add-mesh-plane plane-symbol)` accepts `'xy`, `'xz`, or `'yz`.
`current-mesh-constraints` is a parameter containing the constraint list;
prefer `(model-mesh-constraints)` for read-only inspection and
`clear-mesh-constraints` for removal.

```racket
(add-mesh-plane 'xy)
(map mesh-constraint-kind (model-mesh-constraints)) ; '(plane)
```

The lower-level Manifold registration interface remains available for CSG and
generated geometry:

Import Manifold with a prefix, then register solids and an explicit port:

```racket
(require (prefix-in m: manifold))

(body name radiator
  material pec
  geometry shape
  priority 20
  anchor center)

(port up
  name "feed"
  impedance 50
  gap {0.5 * millimeter}
  width {0.5 * millimeter}
  depth {0.5 * millimeter}
  priority 15)
```

The complete procedural registration signatures, useful to geometry
libraries, are:

```racket
(add-body name-or-#f material manifold-solid
          #:priority [integer-or-#f #f]
          #:precedence [integer-or-#f #f]
          #:coordinates [(or 'local 'world) 'local]
          #:anchor [anchor 'origin]
          #:metal-thickness [length-or-#f #f]
          #:form [(or 'solid 'surface) 'solid]
          #:material-source [symbol 'explicit-or-context])

(add-sheet name-or-#f material point-list
           #:priority [integer-or-#f #f]
           #:precedence [integer-or-#f #f]
           #:coordinates [(or 'local 'world) 'local]
           #:mesh-edges [(or #f 'exact 'metal) #f]
           #:thickness [length-or-#f #f])

(add-lumped-port direction
                 #:name [name-or-#f #f]
                 #:impedance [ohms (model-impedance)]
                 #:gap [length automatic]
                 #:width [length automatic]
                 #:depth [length automatic]
                 #:anchor [(or 'start 'center 'end) 'center]
                 #:priority [integer-or-#f #f]
                 #:precedence [integer-or-#f #f])

(add-electric-dipole-source direction
                            #:name [name-or-#f #f]
                            #:length [length (/ (model-wavelength) 100)]
                            #:amplitude [nonzero-real 1]
                            #:anchor [(or 'start 'center 'end) 'center])

(add-lumped-element direction
                    #:name [name-or-#f #f]
                    #:resistance [ohms-or-#f #f]
                    #:inductance [henries-or-#f #f]
                    #:capacitance [farads-or-#f #f]
                    #:topology [(or #f 'series 'parallel) #f]
                    #:caps [boolean #t]
                    #:gap length #:width length #:depth length
                    #:anchor [(or 'start 'center 'end) 'center]
                    #:priority [integer-or-#f #f]
                    #:precedence [integer-or-#f #f])
```

Use either `#:priority` or `#:precedence`; they are aliases and cannot both be
present. `add-sheet/world-polygons` is the trace engine's lower-level entry:

```racket
(add-sheet/world-polygons name-or-#f material polygons boundaries normal
                          #:priority [integer-or-#f #f]
                          #:precedence [integer-or-#f #f]
                          #:mesh-edges [(or 'exact 'metal) 'metal]
                          #:thickness [length-or-#f #f]
                          #:trace-width [length-or-#f #f])
```

Its polygons, boundaries, and normal are already-global `point3` values; most
programs should use `with-traces` instead.

Procedural primitive registration mirrors the contextual constructors:

```racket
(add-cuboid name-or-#f length width height
            #:material [material (current-solid-material)]
            #:precedence [integer-or-#f #f]
            #:metal-thickness [length-or-#f #f]
            #:anchor [anchor 'center])
(add-cuboid/size name-or-#f size same-keywords ...)
(add-solid-sphere name-or-#f radius same-keywords ...
                  #:segments [integer-or-#f #f])
(add-solid-cylinder name-or-#f length diameter same-keywords ...
                    #:segments [integer-or-#f #f])
(add-solid-capsule name-or-#f cylindrical-length diameter same-keywords ...
                   #:segments [integer-or-#f #f])
(add-rect-sheet name-or-#f length width
                #:material [material (current-solid-material)]
                #:precedence [integer-or-#f #f]
                #:thickness [length-or-#f #f]
                #:mesh-edges [(or #f 'exact 'metal) #f])
(add-rect-sheet/size name-or-#f size same-keywords ...)
```

`size` may be a list or vector containing three dimensions for a cuboid or two
for a rectangle. These calls register and return the completed scene object;
the DSL forms are normally clearer in model source.

Bodies use the current turtle frame unless `coordinates world` is supplied.
The scene owns a transformed copy; the caller remains responsible for closing
the original Manifold handle. `anchor origin` is the default; `anchor center`
first places the center of the solid's axis-aligned bounding box on the turtle,
which is convenient for Yagi elements and arbitrary CSG assemblies. Manifold
primitives such as `m:cylinder` and `m:cube` also accept `#:center? #t` when
constructor-level centering is preferable. `clear-bodies` closes and clears
registered bodies, sheets, and their subordinate ports.

Dielectric volumes use `(dielectric name substrate er 4.4)` or the equivalent
keyword constructor. Compact loss specifications are:

```racket
loss (narrow 0.015 1000)
loss (broad 0.015 200 2000)
loss (broad 0.015 200 2000 at 1000)
loss (relax (0.42 8e-11) (0.18 1.7e-10))
```

Frequencies are MHz. `narrow` converts the loss tangent to constant
conductivity at its reference frequency. `broad` constructs a causal
Djordjevic--Sarkar approximation represented by Debye relaxation terms; its
reference defaults to `model-frequency`, and the optional `at` value overrides
that default. In `relax`, `er` is epsilon at infinite frequency and each pair
is `(delta-epsilon relaxation-time-seconds)`. The older `loss-tangent` and
`loss-frequency` settings remain compatible aliases for `narrow`.

The concise and procedural material APIs expose the same complete set of
parameters:

```racket
(dielectric [name value]
            (er value | relative-permittivity value)
            [ur value | relative-permeability value]
            [loss loss-spec]
            [loss-tangent value] [loss-frequency ('model | MHz)]
            [conductivity siemens-per-metre])

(make-dielectric #:name [name 'dielectric]
                 #:relative-permittivity epsilon-r
                 #:relative-permeability [mu-r 1]
                 #:loss-tangent [tangent #f]
                 #:loss-frequency [reference 'model]
                 #:loss [loss-spec #f]
                 #:conductivity [siemens-per-metre #f])

(conductor [name value] conductivity siemens-per-metre
           [sheet-thickness metres])

(make-conductor #:name [name 'conductor]
                #:conductivity siemens-per-metre
                #:sheet-thickness [metres #f])

(make-narrow-loss tangent [reference-frequency 'model])
(make-broad-loss tangent lower-mhz upper-mhz
                 #:reference-frequency [reference 'model])
(make-relaxation-loss (list (list delta-epsilon seconds) ...))
(model-dielectric prototype [factor 2])
```

Use either `#:loss` or the compatibility `#:loss-tangent` pair. A narrow loss
tangent and direct conductivity are alternative models and cannot be combined;
broad/relax loss may coexist with conductivity when a separate baseline
conduction term is intentional. A loss frequency is in MHz. Relative
permeability defaults to 1. A catalog conductor thickness is always SI metres
and is not affected by `with-scale`.

```racket
(define low-loss-board
  (make-dielectric
   #:name 'low-loss-board
   #:relative-permittivity 3.55
   #:loss (make-broad-loss 0.0027 100 6000
                           #:reference-frequency 1000)))

(define half-ounce-copper
  (make-conductor #:name 'half-ounce-copper
                  #:conductivity 5.8e7
                  #:sheet-thickness 17.5e-6))
```

`conducting-sheet-material` is retained for compatibility:

```racket
(conducting-sheet-material #:name [name 'conducting-sheet]
                           #:conductivity [value 0]
                           #:thickness [value 0])
```

Unlike normal conductor catalog thickness, this older constructor's thickness
is scale-relative. New code should normally use `conductor`/`make-conductor`.
`material-default-precedence` accepts an `em-material` and returns 10 for a
dielectric or 20 for PEC/conductor material.
`(material-loss-tangent loss-or-#f)` returns the tangent stored by a narrow or
broad loss model and returns `#f` for no loss or explicit relaxation poles.

`(model-dielectric prototype [factor])` derives a broadband material from a
lossy prototype. Its reference is the model frequency and its fit range is
`model-frequency/factor` through `model-frequency*factor`; the factor defaults
to 2 and must exceed 1. Resolution is deferred until OpenEMS export so one
geometry can be reused under different simulation profiles. A warning is
printed when the requested sweep escapes the fit range.

`silver`, `copper`, `gold`, `aluminum`, `brass`, and nonmagnetic nominal
`steel` are reusable finite-conductivity materials. `copper` includes a
35-micrometer (one-ounce PCB foil) default for sheets and traces. That default
is an absolute material property in meters and is never multiplied by
`with-scale`. An explicit geometry `thickness` overrides it and does follow the
active scale. Custom defaults use, for example,
`(conductor name foil conductivity 2.4e7 sheet-thickness 18e-6)`.
`conducting-sheet-material` remains as a compatible constructor whose stored
thickness follows the older, scale-relative behavior. The sheet follows the
complete turtle frame, including arbitrary rotation.

Nominal dielectric constants are `air`, `fr4`, `fr4-vhf`, `fr4-uhf`,
`fr4-shf`, `matte-pla`, `hips`, `ptfe`/`teflon`,
`rogers-4003c`, `rogers-4350b`, and `rogers-5880`. They provide convenient
room-temperature permittivity and loss-tangent values. The band-named FR4
materials use broadband ranges of 50--300, 300--3000, and 3000--10000 MHz;
define a custom dielectric for a specific vendor datasheet or frequency.
`matte-pla` represents the measured printed matte PLA with relative
permittivity 2.5 and nominal loss tangent 0.011. It uses the default
model-relative broadband range from `model-dielectric`. The `hips` preset for
printed high-impact polystyrene uses that same range with relative permittivity
2.4 and an assumed loss tangent of 0.005.

Finite-conductivity volume bodies use `material copper metal-thickness ...`.
Revision 1 accepts only solids whose triangulated boundary facets align with
the Yee grid after the model-to-solver transform; each boundary triangle is
exported as a conducting-sheet polygon, and every distinct surface plane is a
required mesh coordinate. When physical metal exceeds OpenEMS's recommended
500-micrometer sheet thickness, the backend uses ten skin depths as the
numerical thickness and records both values in the manifest; this keeps the
narrowband surface model inside the recommended range without changing model
geometry.
Non-axis-aligned finite-conductor or `form surface` facets raise an error
before the solver starts. PEC `form solid` bodies retain arbitrary STL
geometry.
Conductive sheets default to `mesh-edges metal`, which applies the openEMS
1/3--2/3 treatment to
an axis-aligned rectangular metal sheet: each in-plane edge is represented by
a line one-third of the local edge resolution inside and another two-thirds
outside. Use `mesh-edges exact` explicitly to put planes on the geometric
bounds instead. Other polygons and rotated sheets reject metal-edge treatment
explicitly. `with-traces` also inherits its material's standard precedence
when none is specified.

Port `priority`/`precedence` is optional. By default, the OpenEMS exporter chooses an
integer priority between touching dielectric and conductor geometry, following
the usual `dielectric < port < conductor` ordering. An explicit value overrides
that inference and is useful when a more complex overlap hierarchy requires
manual control. The effective value and whether it was automatic or explicit
are recorded in the simulation manifest.

### `(lumped-element direction setting value ...)`

Places an ideal two-terminal R, L, C, or compound RLC element at the turtle.
The same form supports inline NEC wire loads and spatial OpenEMS components.
Its complete contextual signature is:

```racket
(lumped-element direction
  [name value]
  [resistance ohms] [inductance henries] [capacitance farads]
  [topology (series | parallel)] [caps boolean]
  gap length
  [(size size | width width depth depth)]
  [anchor (start | center | end)]
  [priority integer | precedence integer])
```

`direction` is its terminal axis. `gap` and at least one of `resistance`,
`inductance`, and `capacitance` are required. `name` is optional and otherwise
generated.

Inside `with-wire`, omit `size`, `width`, and `depth` to mark the current wire
vertex for NEC2C loading:

```racket
(with-wire
  (move forward 1 feed center)
  (lumped-element forward
    name trap
    resistance 18000
    inductance 1.8e-6
    capacitance 56e-12
    topology parallel
    gap 0.02)
  (move forward 1))
```

The declaration does not move the turtle. At NEC export the vertex must have
exactly two collinear incident wires along `direction`. The exporter shortens
each adjacent wire by half of `gap`, inserts a dedicated one-segment bridge,
and loads that segment. `topology series` emits NEC load type 0 and `topology
parallel` emits type 1. Feedpoints and lumped elements cannot occupy the same
wire vertex. A declaration made outside `with-wire` may resolve to a vertex
within `snap-length`, but must still match exactly one vertex.
`reflect` duplicates wire lumped elements along with the wire geometry.
`show-model` displays their centers as orange diamond markers.

Supplying `size`, or both `width` and `depth`, also creates the spatial OpenEMS
component. A scalar `size` gives a square profile; a two-element list gives
`(width depth)`. Spatial elements accept `anchor start`, `anchor center`, and
`anchor end`:

```racket
(with-scale millimeters
  (lumped-element forward
    name coupling-network
    resistance {0.4 * ohms}
    inductance {1.2 * nanohenries}
    capacitance {2.2 * picofarads}
    topology series
    caps #t
    gap 1
    size 3
    anchor start))
```

When multiple electrical values are supplied, `topology series` or `topology
parallel` is required. A topology on a pure R, L, or C is harmless. `caps`
defaults to `#t`; specify `#f` explicitly to disable OpenEMS terminal caps.

For NEC wire placement, `anchor center` is currently required. Spatial
dimensions and the NEC gap follow `with-scale`; electrical quantities remain
SI. All six OpenEMS region faces become required mesh coordinates. The backend
rejects a component with a terminal face that provably does not touch conductive solid
or sheet geometry and requires its transformed frame to align with the Yee
grid. `precedence` overrides the normal automatic `dielectric < lumped feature
< conductor` choice. `clear-bodies` clears spatial lumped elements;
`clear-wires` and `reset-model!` clear NEC wire declarations.

### `(wire-port name direction setting value ...)`

Declares a named differential fixture segment for a NEC transmission line:

```racket
(wire-port antenna-feed forward gap {2 * inch} anchor center)
```

`direction` points from the negative terminal to the positive terminal.
`gap` is required; `diameter` defaults to the current wire diameter and
`anchor` defaults to `center`. `anchor start` puts the negative terminal at the
turtle and `anchor end` puts the positive terminal there. Names are registered
with the current model, survive nested `from-here` scopes, and can be used
directly in `output` and `input` settings. The older expression form with
`name` remains supported for programmatic models. An embedded `spread` port accepts a
bare identifier as a literal name or an expression that returns a name:

```racket
(with-wire
  (spread left driven-length
          port ((format "antenna-~a" index) gap feed-gap anchor center)))
```

NEC export always emits the fixture with exactly one segment. `show-model`
draws its negative and positive terminals as blue and turquoise markers.

### `(coax setting value ... body ...)`

Models coax as an ideal, non-radiating NEC `TL` for the internal differential
mode plus a radiating turtle wire for current on the shield exterior:

```racket
(coax type rg58
      output antenna-feed
  (move down {4 * meters}))
```

The body starts at the output port's negative terminal and traces from the
antenna toward the input measurement plane with wire generation already on.
That shield-exterior wire is electrically attached to the negative terminal;
it may itself be the cold radiating element of a coaxial dipole.
At its end, `coax` creates a generated input port whose negative terminal joins
the shield path. `type` selects a catalog profile; current profiles are
`rg58`, `rg6`, `rg8`, `rg8x`, `rg213`, `rg174`, `rg316`, `rg400`, `rg142`,
`rg402`, `rg405`, `lmr195`, `lmr240`, `lmr400`, and `lmr600`. Explicit
`impedance`, `velocity-factor`, `diameter`, `color`, and `input-gap` settings
override profile values. Without a profile, `impedance` defaults to 50 ohms,
`diameter` to the current wire diameter, `color` to `"purple"`, and
`velocity-factor` is required. `input-direction` defaults to `up`.

The generated input is normally fed at amplitude 1 and phase 0 degrees. Use
`feed (input amplitude phase)` for a phased array, or `feed none` for a passive
section in a cascade:

```racket
(coax name (format "coax-~a" index)
      type rg58
      output antenna-port
      feed (input 1.0 phase-degrees)
  (move down feedline-length))
```

A named coax may itself be referenced as the input terminal of a passive
section, so an antenna-side RG-6 matching section followed by an RG-58 feedline
can be declared as:

```racket
(coax name quarter-stub type rg6 output antenna-feed feed none
  (move down {wavelength * 0.82 / 4}))
(coax name feedline type rg58 output quarter-stub
  (move down {wavelength * 0.66 / 2}))
```

By default, `coax` also draws the radiating shield exterior. Use `shield none`
to model only the ideal differential TL, matching a circuit-simulator
transmission line while retaining the route's physical length:

```racket
(coax name ideal-rg6 type rg6 output antenna-feed shield none
  (move down {66 * feet}))
```

With `shield none`, the body is an invisible turtle route; it must contain a
nonzero sequence of motions, and shield-path components such as
`lumped-element` have no physical conductor to modify.

The NEC line length is the body's physical route length divided by velocity
factor. The shield path is ordinary wire geometry, may contain inline
`lumped-element` declarations, radiates, and appears in current plots. Ending
the body leaves the shield open; grounding, chassis, counterpoise, and choke
behavior must be modeled explicitly. Active NEC dielectric volumes and NEC
surface bodies are rejected with this revision. The internal ideal line is
not drawn and has no direct radiation or coupling.

See `examples/coax-fed-20m-dipole.rkt` for direct-feed, symmetric-coax, and
geometrically unbalanced comparisons over perfect ground.

### `(transmission-line setting value ...)`

The low-level layer behind `coax` connects two `wire-port` values:

```racket
(transmission-line
  name line
  input input-port
  output antenna-feed
  impedance 50
  physical-length 4.7
  velocity-factor 0.66)
```

Both ports must already exist. A port may be the input of one line and the
output of one other line, allowing a serial cascade, but cannot fan out to
multiple lines in either direction. The form does not add an excitation;
`coax` supplies the fed input fixture for the common case.

### `(two-port-y setting value ...)`

Connects two existing `wire-port` fixtures with a reciprocal NEC `NT` network.
The required settings are `input`, `output`, `y11`, `y12`, and `y22`; the
admittances are complex siemens and remain constant throughout a frequency
sweep. Optional `name` identifies the declaration. This low-level form is
appropriate for a fixed-frequency equivalent circuit or externally calculated
Y parameters.

### `(ideal-transformer setting value ...)`

Creates the finite NEC Y-network approximation of an ideal transformer:

```racket
(ideal-transformer
  name transformer-4:1
  input primary-port
  output antenna-port
  turns-ratio 2)
```

`turns-ratio` is `Voutput/Vinput`, so an output load `Z` is seen at the input
as `Z / turns-ratio^2`. Thus a 2:1 turns ratio is a 4:1 impedance
transformation. Because an exact ideal transformer has a singular Y matrix,
the generated network includes a primary-referred `series-resistance`, which
defaults to 0.001 ohm and may be specified explicitly. Its Y terms are
`1/r`, `-1/(n*r)`, and `1/(n^2*r)`. This is an idealized matching element; use
`two-port-y` for winding loss, leakage, magnetizing inductance, core loss, or
measured behavior.

Export requires OpenEMS 0.37 / CSXCAD 0.7 or newer. Upstream installations
under `/usr/local` are found automatically; set `OPENEMS_ROOT` for another
installation prefix.

### `(simulate engine openems sweep '(start-mhz stop-mhz) profile profile-value ...)`

`simulate` is the compact, data-only frontend to `openems-sweep`. It does not
open plots. Its complete contextual signature is:

```racket
(simulate engine openems
          sweep (list start-mhz stop-mhz)
          [profile simulation-profile]
          [octave path-or-#f]
          [keep-artifacts boolean]
          [excite port-name-or-#f]
          [progress boolean]
          [quiet boolean]
          [record-radiation boolean]
          [record-fields field-capture-request]
          [dry-run boolean]
          [timeout seconds-or-#f])
```

`sweep` is required and `profile` defaults to `standard`. `octave` defaults to
`#f` (use `octave-executable`, `OCTAVE`, or `PATH` discovery), artifact
retention and progress default to `#t`, quiet mode defaults to `#f`, radiation
recording defaults to `#t`, field recording and dry-run mode default to
disabled, and timeout defaults to `#f` (unlimited). With `quiet #t`, routine
simulation output—including artifact paths, mesh notices, and dry-run
summaries—is suppressed; exceptions still propagate normally. Numerical
policy lives in the profile:

```racket
(define result
  (simulate engine openems
            sweep '(800 1050)
            profile draft
            keep-artifacts #t))

;; A network-only run can omit broadband NF2FF field recording.
(define network-result
  (simulate engine openems
            sweep '(650 1350)
            profile standard
            quiet #t
            record-radiation #f))

(define convergence
  (derive-simulation-profile
   standard
   #:name 'convergence
   #:cells-per-wavelength 40
   #:minimum-dielectric-cells 8
   #:minimum-trace-cells 7))
```

`draft` uses lambda/20, four cells through thin dielectrics, three across
oblique traces, 100,000 maximum timesteps, and a -40 dB residual-energy
threshold. `standard` uses lambda/30, six dielectric cells, five across
oblique traces, 250,000 timesteps, and -50 dB. Both use 101 frequency
samples, mesh grading 1.4, half-wavelength padding, automatic metal-edge
resolution, and 24 segments around derived wire capsules. `wire-reference`
uses lambda/30, mesh grading 1.3, 32 capsule segments, six cells across each
ordinary wire diameter, and a six-radius fine-mesh halo. It is an expensive,
opt-in profile for small wire validation articles, not the routine wire
backend.

`simulation-profile` is a transparent structure. Construct one directly in
the following field order, or more readably derive it with keywords:

```racket
(simulation-profile name frequency-steps cells-per-wavelength
                    minimum-dielectric-cells minimum-trace-cells
                    metal-edge-resolution mesh-grading padding-wavelengths
                    maximum-timesteps end-criteria wire-segments
                    minimum-wire-cells wire-halo-radii)

(derive-simulation-profile
 base
 #:name [name (simulation-profile-name base)]
 #:frequency-steps [count (simulation-profile-frequency-steps base)]
 #:cells-per-wavelength [count (simulation-profile-cells-per-wavelength base)]
 #:minimum-dielectric-cells [count (simulation-profile-minimum-dielectric-cells base)]
 #:minimum-trace-cells [count (simulation-profile-minimum-trace-cells base)]
 #:metal-edge-resolution [metres-or-#f (simulation-profile-metal-edge-resolution base)]
 #:mesh-grading [ratio (simulation-profile-mesh-grading base)]
 #:padding-wavelengths [count (simulation-profile-padding-wavelengths base)]
 #:maximum-timesteps [count (simulation-profile-maximum-timesteps base)]
 #:end-criteria [fraction (simulation-profile-end-criteria base)]
 #:wire-segments [count (simulation-profile-wire-segments base)]
 #:minimum-wire-cells [count-or-#f (simulation-profile-minimum-wire-cells base)]
 #:wire-halo-radii [count (simulation-profile-wire-halo-radii base)])
```

Every omitted derivation keyword inherits from `base`. Frequency steps must be
at least 2; cell minima and timestep limits are positive exact integers;
grading is greater than 1; end criteria is between 0 and 1; and wire segments
is at least 3. `minimum-wire-cells` is `#f` for legacy diameter-aware helpers
or an exact integer of at least 2 for resolved-wire meshing; `wire-halo-radii`
is at least 1. For example, a convergence run that changes only mesh density
is:

```racket
(define dense
  (derive-simulation-profile standard
    #:name 'dense
    #:cells-per-wavelength 50
    #:minimum-dielectric-cells 10
    #:minimum-trace-cells 9))
```

`record-radiation` defaults to `#t`. Setting it to `#f` omits the six-face
time-domain NF2FF recording, reducing solver I/O and retained artifact size.
It does not suppress physical radiation or change the mesh, timestep, or
termination criterion. Network, port, dielectric-loss, and lumped-element
measurements remain available, but `radiation-pattern` and the radiated-power
portion of `power-budget` require a run made with radiation recording enabled.

`record-fields` accepts a solver-neutral `field-capture` request. The capture
frequency is in MHz and must lie inside the inclusive simulation sweep. An
omitted excitation selects the first port; otherwise name a port with the same
symbol or string used in the solid model. `#:max-samples` controls automatic
spatial subsampling per requested dump, not the FDTD mesh.

```racket
(define capture
  (field-capture
   #:frequency 1000
   #:excitation 'input
   #:current 'conductors
   #:volume '(electric magnetic)
   #:max-samples 250000))

(define result
  (simulate engine openems
            sweep '(850 1150)
            record-radiation #f
            record-fields capture
            keep-artifacts #t))
```

The complete constructors and accessors are:

```racket
(field-slice quantity axis position-metres)
  quantity : (or 'electric 'magnetic)
  axis     : (or 'x 'y 'z)

(field-capture #:frequency frequency-mhz
               #:excitation [port-name-or-#f #f]
               #:current [(or #f 'conductors) #f]
               #:slices [(listof field-slice?) '()]
               #:volume [(listof (or 'electric 'magnetic)) '()]
               #:max-samples [positive-exact-integer 250000])

field-slice?
field-slice-quantity
field-slice-axis
field-slice-position
field-capture?
field-capture-frequency
field-capture-excitation
field-capture-current
field-capture-slices
field-capture-volume
field-capture-max-samples
```

At least one current, slice, or volume request is required. Field-slice coordinates are
expressed in the model's user coordinate system and must transform to an
axis-aligned Yee-grid plane. Planar sheets use direct `rot(H)` and normal-`D`
captures. Triangulated PEC, STL, CSG, and finite-conductivity boundary bodies
use paired thin-shell `H` and `D` captures. The report reconstructs complex
surface current as `K = n × (H_out - H_in)` and free surface charge as
`rho_s = n · (D_out - D_in)`. For a closed PEC volume, the interior terms are
zero and the exporter records one-sided reconstruction metadata.

Solid-body shell captures share `#:max-samples` with other requested dumps.
Their manifest entries identify the associated geometry, physical sampling
offset, whether both sides are used, units, and phasor convention. This is a
spatial interpolation of Yee-grid fields onto the rendered surface, not a
claim that openEMS solved directly at each display vertex.

`#:volume` records cell-centered complex phasors throughout the padded
simulation domain. A report can derive X-, Y-, or Z-normal planes at any
position from the same data and interpolate continuously between retained
voxel planes. `#:max-samples` is the spatial voxel budget for each requested
quantity; electric and magnetic fields use the same retained grid. The
exporter incrementally reduces the longest retained axis first. This balances
the retained dimensions for useful arbitrary slicing while still preserving
more of the densely refined transverse mesh when one transmission-line axis is
substantially longer. This subsampling only affects retained report data,
never the FDTD mesh or solver result.

Captured complex phasors are normalized to one watt of incident power at the
selected excitation and frequency. The manifest records the reconstruction
convention as `instantaneous = real(phasor * exp(+j*phase))`, coordinates,
units, component order, normalization, and source dump details.

### Marked surface-current profiles

`surface-current-profile` extracts numerical conductor current along one
explicit user axis. It requires a result made with `#:current 'conductors`,
retained artifacts, and a matching `mark-surface` name:

```racket
(define exterior-current
  (surface-current-profile result
                           #:surface 'coax-exterior
                           #:axis 'z))

(show-surface-current-profile exterior-current)
(write-surface-current-csv exterior-current "coax-current.csv")
```

`#:axis` is always explicit and accepts `'x`, `'y`, or `'z`; no longest
dimension is inferred. At each native Yee cross-section, the profile stores
the complex axis-parallel current integrated around the marked cross-section
in amperes, plus perimeter-weighted mean and RMS current magnitude and maximum
sampled current magnitude in A/m. The complex current is integrated before its
magnitude is taken, preserving phase cancellation around the cross-section.
Profile coordinates are native Yee interval midpoints rather than a silently
resampled uniform grid.

```racket
(show-surface-current-comparison
 (list (surface-current-case "No balun" no-balun-current)
       (surface-current-case "Sleeve balun" balun-current))
 #:measure 'net-axis-current
 #:scale 'db
 #:reference 'shared
 #:floor-db -50)
```

`#:measure` accepts `'net-axis-current`, `'mean-magnitude`,
`'rms-magnitude`, or `'maximum-magnitude`. `#:scale` is `'linear` or `'db`;
the dB view uses `20 log10` amplitude scaling. `#:reference` may be `'shared`
or a positive value in the selected measure's physical unit. The extraction
and charts are ordinary Racket analysis features and are deliberately not
added to the general HTML report.

To plot suppression relative to one comparison case, select it by label with
`#:relative-to`:

```racket
(show-surface-current-comparison
 (list (surface-current-case "No choke" unchoked-current)
       (surface-current-case "100 ohm choke" choke-100-current)
       (surface-current-case "500 ohm choke" choke-500-current))
 #:measure 'net-axis-current
 #:scale 'db
 #:relative-to "No choke"
 #:floor-db -60)
```

The selected case is plotted at 0 dB. Every other curve is the point-by-point
amplitude ratio `20 log10(|Icase| / |Ireference|)`, so -20 dB means one tenth
the reference current at that coordinate; positive values show an increase.
With `#:scale 'linear`, the plot shows the direct amplitude ratio instead.
Relative profiles must have the same axis and identical native sample
coordinates. The comparison deliberately refuses to interpolate mismatched
meshes or segment layouts.

### Marked NEC wire-current profiles

NEC directly reports the complex total axial current of every thin-wire
segment. Mark the relevant turtle construction with `mark-wire-path`, request
segment diagnostics, and adapt those samples into the same profile and
comparison chain used above:

```racket
(mark-wire-path coax-feedline
  (move down feedline-length))

(define diagnostics (nec2c-segment-diagnostics 915))
(define coax-current
  (wire-current-profile diagnostics
                        #:path 'coax-feedline
                        #:axis 'path))

(show-surface-current-profile coax-current
                              #:measure 'net-axis-current
                              #:scale 'db)
```

`#:axis 'path` uses cumulative distance in authored traversal order and
requires one continuous trace. `#:axis 'x`, `'y`, or `'z` instead uses the
global segment-center coordinate and projects the complex wire current onto
that axis. `wire-current-profile` also accepts a `nec2c-pattern-grid` or
`nec2c-near-field-result` containing diagnostics, allowing an existing solve
to be reused.

NEC's thin-wire result is total current in amperes, not a sampled surface
current density. Consequently NEC profiles support
`#:measure 'net-axis-current`; the mean, RMS, and maximum A/m measures remain
OpenEMS-only. NEC and OpenEMS profiles otherwise share
`surface-current-case`, `show-surface-current-comparison`, shared dB scaling,
and the same `20 log10` amplitude convention.

### `(openems-auto-report destination ...)`

Runs OpenEMS for the current model and writes a self-contained HTML report.
It returns the complete report path and retains the simulation artifacts.
By default it uses the `standard` profile, sweeps half an octave on either
side of `model-frequency`, and records conductor currents at
`model-frequency` for the first excitation. Radiation recording is off.

```racket
(openems-auto-report "stepped-filter.html" #:sweep '(1000 4400))
```

Use `#:profile` to select a simulation profile, `#:field-capture` to supply
a capture request, `#:record-radiation? #t` to retain radiation data, and
`#:title` to override the model title. Sweep bounds are in MHz and must
include the capture frequency.

### `(write-openems-html-report result destination [#:title title])`

Writes the interactive HTML report for an existing OpenEMS sweep or multiport
result and returns the complete destination path. The result must include
field capture and its retained artifacts must be available. Use this when the
solver run is already complete.

### `(write-html-report result destination ...)`

Writes a single self-contained interactive HTML report and returns its complete
path. This common entry point accepts either an OpenEMS result or a NEC2C sweep
result. NEC2C report generation is always available and does not load Manifold
or OpenEMS; its optional `#:pattern` and `#:frequency` arguments have the same
meaning as for `write-nec2c-html-report`. OpenEMS report support is resolved
only when passed an `openems-sweep-result` or `openems-multiport-result`.

An OpenEMS result must have been created with `record-fields`, and its retained
artifacts must still be available. `destination` is a path string. `#:title`
defaults to the model title recorded in the manifest.

```racket
(define report-path
  (write-html-report result "scratch/dipole-report.html"
                     #:title "One-watt dipole current"))
```

The report embeds geometry, gzip-compressed complex float arrays, metadata,
Three.js, and all controls. It opens directly from a `file:` URL in a modern
browser and performs no network fetch. Planar conductors offer `|current|`,
`dir(current)`, and surface-charge color modes. Current is width-integrated for
the primary presentation so ideal PEC edge crowding does not consume the
palette. Planar sheet charge is the jump in normal electric displacement
between the adjacent Yee cells on both sides of the sheet. Choose `charge`
for animated signed density or `|charge|` for the phase-independent phasor
magnitude. Earlier reports label their one-sided sheet captures separately.
Adjacent station colors are interpolated across display triangles without changing the
underlying capture resolution.
Planar conductor layers also provide an independent current-map choice.
`transport current` retains the width-integrated station presentation used to
suppress ideal PEC edge crowding on narrow antenna strips. `surface density`
colors the two-dimensional Yee-cell mesh from its local samples, preserving
lateral return-current structure on PCB ground planes. `auto` selects surface
density for the whole planar group when any conductor is a broad sheet and
otherwise selects transport current, keeping normalization and units
consistent within the displayed group. No additional solver capture is needed.
The `0 dB REF` control normally uses the selected layer's current maximum. Set
it to `fixed` and enter a positive physical value to give separate reports the
same current color reference. The input's displayed unit follows the current
map: conductor-face surface current is A/m, planar-sheet surface density is
A/m², and width-integrated transport current is A/m. Fixed reference is
disabled for a layer that mixes incompatible units. Values above the selected
reference saturate at the top color; the logarithmic floor remains relative to
that 0 dB value.
When a current layer is active, its colored surface replaces the ordinary model
polygons instead of being drawn over them. The `MODEL` checkbox is relabeled
`OCCLUSION`: while enabled, a colorless metal depth pass hides current surfaces
behind the nearest conductor wall; disabling it intentionally reveals all
captured internal conductor surfaces as an X-ray view. Closed `solid` bodies
also use their signed triangle winding to render only the outward-facing side.
Open and hollow `surface` conductors remain two-sided because currents on their
inner walls can be physically meaningful. On field layers without a current
overlay, the control returns to its normal `MODEL` behavior.
For axis-aligned triangulated conductor faces, the viewer subdivides the source
triangles at every retained shell-capture grid coordinate instead of stretching
a few vertex colors across the original CAD triangles. `SURFACE DETAIL` selects
either interpolation across that denser mesh (`capture grid · smooth`) or a
piecewise-constant view of the retained cells (`capture grid · cells`). The cell
view is useful for judging whether a narrow gap or rapid current transition is
actually resolved. This is the retained report-capture grid, which may have
been reduced by `#:max-samples`; it is not necessarily every Yee cell in the
solver. Oblique faces that do not align with a capture-grid plane retain their
source triangulation.
Triangulated conductor surfaces additionally offer a combined exploratory mode:
instantaneous charge polarity controls hue while instantaneous current
magnitude adds a neutral white highlight. The two quantities retain independent
normalization and units; the combination is a visual encoding, not a derived
physical scalar.

Report metadata includes solver termination/timing, mesh dimensions and
spacing, ports and reference impedances, the complete one-port sample or
multiport S-parameter tables, and exact-frequency port, dielectric, and lumped
power results. Power rows retain their absolute solver values and normalized
ratios relative to one watt incident at the selected capture excitation.

Co-located electric and magnetic captures on the same physical plane are
grouped into one selectable slice with an E/H toggle. Field views include
static total and plane-tangential phasor envelopes, instantaneous tangential
intensity, animated signed normal or user x/y/z components, denser
instantaneous vectors, and projected instantaneous field lines. Static
envelopes mute phase and playback controls. The normal component is the
Cartesian component named by the selected plane axis. Every scalar field view
may be linear or logarithmic with an adjustable floor; signed components use a
symmetric logarithmic transfer that preserves polarity. Vector length,
field-line visibility, and field-line color honor the same transfer. Opacity is
adjustable.
The default slice-auto range uses the
98th percentile of the complex field amplitude on the displayed plane so a
PEC- or feed-adjacent outlier cannot make the radiating field disappear. This
range is phase-independent and does not flicker during animation. A volume
range option preserves one absolute color scale while the plane moves. E uses
a warm palette and H a cool palette. The complete simulation plane is
displayed, with a toggleable dashed outline marking the inner PML boundary.

Volumetric E/H captures add a model-coordinate X/Y/Z plane selector and a
position slider. The viewer interpolates complex components before deriving
magnitude, signed components, or instantaneous vectors, preserving phase
relationships through the RF cycle. Fixed `#:slices` remain useful when a
small report needs only predetermined cross-sections. Field lines are
streamlines of the instantaneous field projected into the selected plane; they
are a visualization aid, not particle trajectories or independent solver data.

Full-volume captures also provide static-envelope and instantaneous 3-D
isosurfaces for E and H, plus time-average and instantaneous power-magnitude
isosurfaces when both fields are present. These heavier views are opt-in and
appear last in the view menu. Their dedicated dB threshold is linearly
interpolated along the retained nonuniform Yee-cell edges by marching
tetrahedra; it is not snapped to grid points. The browser bounds the traversed
cell count and throttles animated mesh replacement. This remains an
exploratory spatial overview; movable planes and the existing numerical plots
remain the clearer tools for quantitative inspection.

When co-registered E and H captures are present, `POWER` derives the Poynting
vector without another solver run. Time-average power uses
`0.5 Re(E × conjugate(H))`; instantaneous power reconstructs E and H at the
selected phase before taking `E(t) × H(t)`. Views include magnitude, signed
through-plane flow, vectors, and plane-projected flow lines. The detail line
estimates integrated time-average signed power over the non-PML portion of the
selected plane and reports it in watts. Solver port/power results remain the
authoritative accounting. A `CURRENT` checkbox overlays conductor current
on a field or power slice. Color legends retain physical units and maxima;
scale choices affect presentation only.

See `docs/HTML-REPORTS-M0.md` for schema boundaries, normalization, packaging,
security, and the limitations of direct surface-current capture.

### `(radiation-pattern result keyword-arguments ...)`

Runs or reuses NF2FF postprocessing for a completed simulation result. It is
the high-level name for `openems-radiation-grid` and accepts the same frequency,
excitation, angular resolution, Octave, reuse, and timeout keywords.

### `(power-budget result keyword-arguments ...)`

Returns an `openems-power-budget` at the model frequency. The accepted input
power is divided into power delivered to passive output ports, NF2FF radiated
power, volumetric dielectric heat, resistive lumped-element heat, and a final
conducting-sheet/numerical remainder. Port powers come directly from
`calcPort`; the dielectric subtotal comes from an OpenEMS raw-SAR dump and
`CalcSAR`. Ideal capacitors and inductors dissipate no average power.

```racket
(define budget
  (power-budget result #:excitation 'input))
(display-power-budget budget)
;; Or retain the formatted report without printing it:
(define report-text (format-power-budget budget))
```

Optional keywords are `#:frequency`, `#:excitation`, `#:theta-step`,
`#:phi-step`, `#:octave`, `#:reuse?`, and `#:timeout`. Revision 1 power
accounting records narrowband conductivity loss only at `model-frequency`, so
an explicit frequency must equal that value. Dispersive dielectric relaxation
heat is deliberately excluded and remains in the conductor/numerical
remainder. NF2FF postprocessing is performed lazily and cached just as it is
for `radiation-pattern`.

The exact related signatures are:

```racket
(power-budget result
              #:frequency [MHz-or-#f #f]
              #:excitation [port-name-or-#f #f]
              #:theta-step [degrees 2]
              #:phi-step [degrees 2]
              #:octave [path-or-#f #f]
              #:reuse? [boolean #t]
              #:timeout [seconds-or-#f #f])
(format-power-budget budget)
(display-power-budget budget [output-port (current-output-port)])
```

`format-power-budget` returns a string; `display-power-budget` writes that
report to the selected output port and returns `void`.

Raw watts reflect OpenEMS's solver excitation amplitude; percentage and dB
columns are normalized to incident power. The final conductor category also
contains PML, discretization, and numerical closure error because conducting
sheets use a surface-loss model not represented in the volumetric loss dump.
Use mesh convergence to judge that remainder before treating it as measured
copper or aluminum heat.

### `(openems-sweep start-mhz stop-mhz keyword-arguments ...)`

The current executable slice supports ordinary Turtle wires, PEC and lossy,
lossless, or Debye-dispersive dielectric volume bodies, planar PEC/conducting sheets,
rectilinear finite-conductivity body boundaries, and one or more derived or
explicit lumped ports. One-port runs return an
`openems-sweep-result`; multiport runs return an `openems-multiport-result`
containing complex S-parameters and active input impedance for every recorded
excitation and requested frequency. By default it contains the full matrix.
Materials that
overlap or touch through a sheet interface require distinct explicit CSXCAD
priorities. The mesh wavelength is reduced by the largest dielectric
`sqrt(epsilon-r * mu-r)` in the scene, including the conservative static-limit
permittivity of dispersive materials.

```racket
(openems-sweep
 800 1050
 #:steps 101
 #:cells-per-wavelength 20
 #:minimum-dielectric-cells 4
 #:minimum-trace-cells 3
 #:metal-edge-resolution #f ; defaults to half the wavelength cell limit
 #:mesh-grading 1.4
 #:padding-wavelengths 0.5
 #:max-timesteps 100000
 #:end-criteria 1e-5
 #:wire-segments 24
 #:minimum-wire-cells #f
 #:wire-halo-radii 2
 #:octave #f
 #:keep-artifacts? #t
 #:excite #f         ; or a port name for a single drive
 #:progress? #t
 #:quiet? #f
 #:record-radiation? #t
 #:field-capture #f
 #:dry-run? #f
 #:timeout #f)
```

This is the complete signature and shows every default. Start and stop are
positive MHz values with stop greater than start; `#:steps` includes both
endpoints. `(octave-executable [path-or-#f])` is the process-wide default
executable parameter used when `#:octave` is `#f`:

```racket
(octave-executable "/opt/openems/bin/octave")
(define result (openems-sweep 800 1000 #:progress? #f))
```

Every wire edge becomes a physical Manifold capsule using its modeled
diameter. Connected and disconnected capsules are combined into one temporary
PEC body without changing the live centerline graph. A marked wire feed becomes
a physical gap and lumped port. Its default gap is
`max(wavelength/1000, wire-radius)`; a warning is printed when that gap exceeds
the marked edge's length. `#:wire-segments` controls capsule circular
tessellation and must be at least three.

`#:minimum-wire-cells` enables resolved-wire helpers when set to an integer of
at least 2. Each wire diameter uses that many cells and retains that pitch
through `#:wire-halo-radii` conductor radii around its centerline. Straight
runs receive fine endpoint neighborhoods; oblique runs require their complete
Cartesian projections to use the fine pitch. Because rectilinear planes are
global, this policy can become extremely expensive. `wire-reference` selects
6 and 6 respectively.

`#:dry-run? #t` performs scene export and the exact Octave mesh construction,
then exits before FDTD. It returns an `openems-dry-run` containing axis line
counts, total mesh-cell estimate, minimum spacing, a 96--256 byte/cell memory
planning range, warnings, and the ordinary run/artifact metadata. This is a
cost estimator, not evidence of numerical convergence.

The exporter derives diameter-aware mesh helpers for capsule wires. A
grid-aligned straight wire contributes transverse lines at its physical
boundaries. If a path bends or runs obliquely, every traversed mesh axis is
subdivided at no more than the thinnest participating wire diameter. This
keeps thin loops and curved wires electrically connected in the Cartesian
FDTD grid without imposing the same fine resolution throughout unrelated
axes. Rectilinear mesh planes are global, however, so a physically large
oblique path can still increase the cell count substantially. The exporter
prints its X/Y/Z helper-line counts and records `mesh_refinement` and
`mesh_helper_lines_by_axis` under `wire_conversion` in the run manifest.

With exactly one port, the backend rigidly rotates and translates the model
into the port's local Cartesian frame. With two or more ports, it performs no
automatic rotation: every port's direction, width, and depth axes must already
align with global X, Y, and Z. An unaligned multiport frame is an error naming
the offending port. The initial implementation also requires a common
reference impedance so voltage-wave ratios are unambiguous. Each port is
excited in an independent FDTD run while all other ports remain present,
unexcited, and terminated in that reference impedance. To iterate on a
two-port model with one drive, use `#:excite 'p1` with `openems-sweep`
or the contextual `excite 'p1` setting:

```racket
(simulate engine openems sweep '(1200 4800) profile draft excite 'p1)
```

This retains both physical ports and records only the driven column
(`S11` and `S21` for the first port). Omit the setting for a full sweep.
An `.s2p` export requires both measured columns.

The mesh settings are deliberately explicit numerical controls, not promises
of cross-backend equivalence. `#:cells-per-wavelength` controls the global
wavelength-based maximum cell dimension. `#:minimum-dielectric-cells` inserts
evenly spaced critical coordinates across a dielectric extent when that global
limit would otherwise produce fewer cells; its default is 4. The effective
value and resulting critical coordinates are retained in the manifest.
`#:minimum-trace-cells` similarly resolves the width of turtle traces whose
outline contains oblique edges; wholly orthogonal traces retain ideal
metal-edge treatment without this extra refinement. Its default is 3. The
optional `#:metal-edge-resolution` is an absolute distance in metres used by
all sheets marked `mesh-edges metal`; `#f` follows the official patch tutorial
and uses half the wavelength-based maximum cell size. Metal-edge constraints
are generated before `SmoothMeshLines`. If a shifted line would create a
near-coincident sliver, the exporter reuses an existing line at that edge or
falls back to the exact geometric edge, with a warning. The
generated Octave driver reports exact mesh dimensions and cell count before
starting OpenEMS. The default `#:timeout #f`
allows long simulations to finish and remains interruptible with Ctrl-C.
By default a non-modal progress window follows the timestep, solver speed, and
residual-energy reports written to `octave.stdout`. A live history graph keeps
0 dB at the top, includes the configured stop threshold, and expands its time
and energy axes to retain every reported sample. Independent multiport
excitations are drawn as separate line segments. Its **Cancel simulation**
button terminates the complete Octave/OpenEMS process group, including all
remaining excitations. Multiport progress reports the current excitation and
aggregate completion. A cancelled call returns the corresponding result type
with empty samples and records
`"cancelled"` in the manifest status; retained artifacts remain available for
diagnosis. Closing the window merely hides it and does not cancel OpenEMS. Use
`#:progress? #f` for batch runs or when terminal-only output is preferred. If
no graphical display is available, the simulation automatically continues
without the popup and reports the GUI initialization error. The artifact
directory is printed before Octave starts, so `model.xml`, logs, and live
stdout are discoverable during a long run. Set `#:quiet? #t` to suppress
routine terminal output, including artifact paths and mesh and material
notices. Solver exceptions still propagate, and artifacts follow
`#:keep-artifacts?`. Use `#:progress? #f` to also disable the popup.

Successful and failed runs carry an artifact directory containing STL bodies,
the Octave driver, CSXCAD XML, mesh lines, raw probes, logs, results, and a
reproducibility manifest. Sheet polygons, their transforms, complete material
properties, and dielectric-adjusted mesh values are recorded in that manifest.
Call `openems-close!` to release retained artifacts. For a result created by
`openems-sweep`, this removes its temporary directory. For a result opened by
`openems-load-artifacts`, it only invalidates that in-memory handle; the
caller-owned directory remains on disk.
The driver also records a broadband time-domain NF2FF box. To keep the eight
PML cells and the NF2FF surface outside all conductors, the backend enlarges a
requested domain padding when necessary; the effective padding is recorded in
the manifest.

OpenEMS one- and multiport results can be passed directly to `show-vswr-sweep`,
`show-return-loss-sweep`, `show-impedance-sweep`, and `show-smith-chart`.
Multiport use shows each diagonal reflection/input-impedance term.
`show-s-parameter-magnitude` and `show-s-parameter-phase` display the complete
matrix.

### `(openems-load-artifacts directory)`

Reconstructs an `openems-sweep-result` or `openems-multiport-result` from a
retained OpenEMS artifact directory. It reads the reproducibility manifest and
saved network CSV files; it does not run OpenEMS or Octave.

Use `openems-use-ssh-alias` to run OpenEMS on a Linux host configured in
OpenSSH. The setting applies to `openems-sweep`, `(simulate engine openems …)`,
mesh dry runs, and any new NF2FF calculation by `openems-radiation-grid`.

```racket
(parameterize ([openems-use-ssh-alias "atlantis"])
  (define result (openems-sweep 850 950 #:steps 21))
  (openems-radiation-grid result #:frequency 915))
```

First confirm that `ssh -o BatchMode=yes atlantis command -v octave` works.
The host needs `octave` on the noninteractive SSH PATH, the OpenEMS and CSXCAD
Octave interfaces, and the Linux utilities `tar`, `mktemp`, `setsid`, and
`flock`. Configure `OPENEMS_ROOT` on the host if its installation needs it.
The client needs OpenSSH and the usual Racket geometry dependencies. It can
use the remote backend without local Octave. Host-key verification follows
the normal OpenSSH configuration. Set `(openems-use-ssh-alias #f)` to use
local execution. `#:octave` and `octave-executable` configure local Octave.

A job uploads a tar bundle, runs in a private temporary directory, streams
solver output to the local progress window and logs, and downloads the
artifacts to the usual local directory. The progress window also reports
upload and download phases. Cancellation and solver timeout attempt to stop
the remote process group through a second SSH connection. A connection
failure can prevent remote cleanup. A failed download reports the remote
directory for manual recovery. A retained result can be loaded locally, and
another NF2FF calculation uses the SSH alias in effect for that call.

For a host acceptance check, run a small patch sweep, watch its progress
window, and check the local solver logs and downloaded port data. Request a
new radiation cut using the same alias. Start a longer sweep, cancel it during
the solve, and confirm the job and its temporary directory are gone from the
remote host. Compare the short sweep with a local run using the same OpenEMS
version and mesh settings if both installations are available.

```racket
(define recovered
  (openems-load-artifacts
   "/var/tmp/antenna-turtle-openems17915763761791576376090"))

(show-return-loss-sweep recovered)
(show-impedance-sweep recovered)
(show-smith-chart recovered)

(define recovered-pattern
  (openems-radiation-grid recovered))
(show-radiation-pattern-opengl recovered-pattern #:palette 'inferno)
```

If the requested frequency and angular grid match an existing NF2FF CSV,
`openems-radiation-grid` reuses it. Otherwise it performs NF2FF
postprocessing from the retained time-domain fields, which is much quicker
than rerunning FDTD. Loaded directories are treated as caller-owned and are
never deleted by `openems-close!`.

### `(openems-close! result-or-run-or-artifacts)`

Accepts an `openems-sweep-result`, `openems-multiport-result`,
`openems-source-result`, `openems-dry-run`, `openems-run-info`, or
`openems-artifacts`. It deletes a solver-created
temporary directory, leaves a directory loaded by `openems-load-artifacts`
on disk, marks the artifact handle unavailable, and returns `void`.

```racket
(define run (openems-sweep 800 1000 #:keep-artifacts? #t))
(define artifacts
  (openems-run-info-artifacts (openems-sweep-result-run run)))
(displayln (openems-artifacts-directory artifacts))
;; Inspect or copy the directory before releasing it.
(openems-close! run)
```

### `(openems-radiation-grid result keyword-arguments ...)`

Transforms the retained near fields from an `openems-sweep-result` or
`openems-multiport-result` into the same three-dimensional pattern grid
consumed by the existing radiation viewers:

```racket
(define pattern
  (openems-radiation-grid
   result
   #:frequency #f       ; model frequency; or MHz or 'best-match
   #:excitation #f      ; first port, or a port name for multiport data
   #:theta-step 2
   #:phi-step 2
   #:octave #f
   #:reuse? #t
   #:timeout #f))

(show-radiation-pattern-opengl pattern #:palette 'inferno)
;; The Plot3D viewer works too:
;; (show-radiation-pattern-3d pattern)
```

NF2FF postprocessing does not rerun FDTD. With the default `#:reuse? #t`, a
matching saved CSV is loaded directly; use `#:reuse? #f` to force fresh NF2FF
postprocessing. It may be repeated at arbitrary frequencies inside the
original sweep while the field artifacts remain available. The returned grid
is independent of those files and remains usable after `openems-close!`.
Directions and complex polarization components are rotated back from the
port-aligned solver frame into the user's original Turtle coordinate system.
The grid metadata records maximum directivity and radiated power. For this PEC
proof of concept the viewer's dBi scale is directivity; efficiency and realized
gain are not yet reported.

### `(show-s-parameter-magnitude result [#:legend? #f])`

### `(show-s-parameter-phase result [#:legend? #f])`

Display every term of an `openems-multiport-result`. Labels include both the
conventional matrix index and named direction, such as
`S21 (output <- input)`. Phase is unwrapped independently for each term. Both
views retain left-drag zoom and right-drag sample inspection.
For a single-port `openems-sweep-result`, `show-s-parameter-magnitude` displays
the S11 return-loss plot.

All interactive 2-D plots put their legend in a separate, collapsible side
panel. The panel starts hidden; `#:legend? #t` starts a window with it visible.
The window's **Show legend** checkbox can reveal it later. Right-click or right-drag places
a cursor on the nearest measured sample and writes its complete value into a
two-line status area beneath the plot. Inspection text therefore cannot cover
the data or extend beyond the plotting viewport.

### Measurement queries

The measurement API accepts native solver results directly and returns ordinary
Racket numbers and lists. Frequencies are in MHz, impedance is complex ohms,
phase and directions are in degrees, and gain and S-parameter levels are in
dB. Queries interpolate between sampled frequencies or directions by default;
pass `#:interpolate? #f` when an exact sample is required. The API never
extrapolates.

The complete one-port/network signatures are:

```racket
(impedance-at result frequency #:port [name #f]
              #:ports [names-or-all #f]
              #:combine [method #f]
              #:interpolate? [boolean #t])
(admittance-at result frequency #:port [name #f]
               #:interpolate? [boolean #t])
(resistance-at result frequency #:port [name #f]
               #:interpolate? [boolean #t])
(reactance-at result frequency #:port [name #f]
              #:interpolate? [boolean #t])
(reflection-at result frequency #:port [name #f]
               #:interpolate? [boolean #t])
(s11-db-at result frequency #:port [name #f]
           #:interpolate? [boolean #t])
(return-loss-at result frequency #:port [name #f]
                #:interpolate? [boolean #t])
(vswr-at result frequency #:port [name #f]
         #:interpolate? [boolean #t])
(find-s11-minimum result #:port [name #f])
  -> (list frequency s11-db)
```

```racket
(impedance-at sweep 435 #:port 'input)
(admittance-at sweep 435 #:port 'input)
(resistance-at sweep 435 #:port 'input)
(reactance-at sweep 435 #:port 'input)
(reflection-at sweep 435 #:port 'input)
(s11-db-at sweep 435 #:port 'input)
(return-loss-at sweep 435 #:port 'input)
(vswr-at sweep 435 #:port 'input)
(define null (find-s11-minimum sweep #:port 'input))
(define null-frequency (first null))
(define null-s11-db (second null))
```

For a native NEC2C impedance or VSWR sweep containing several simultaneously
driven, equal-voltage feeds, `impedance-at` can treat selected feeds as one
parallel port. Use `#:ports 'all` or provide a nonempty list of feed names;
symbol and string spellings are interchangeable. The optional `#:combine`
method currently accepts only `'parallel` and defaults to it when `#:ports`
is present. Conversely, `#:combine 'parallel` without `#:ports` combines all
feeds:

```racket
(impedance-at sweep 915 #:combine 'parallel)
(impedance-at sweep 915 #:ports 'all)
(impedance-at sweep 915
              #:ports '(f0 f1 f2 f3)
              #:combine 'parallel)
```

The query sums the actual complex feed currents reported by NEC2C and divides
their common complex source voltage by that total. Thus it includes coupling
and remains valid when the individual active impedances are unequal. It
rejects feeds with unequal voltage or polarity, missing feeds, and generic or
independently excited network sweeps. `#:port` is mutually exclusive with the
aggregate `#:ports` and `#:combine` options.

### `(deembed-transmission-line sweep line [#:feed name])`

Returns a solver-neutral copy of a network sweep with the named model
transmission line mathematically removed. The original source-plane sweep is
unchanged; pass the returned result to the usual impedance, VSWR, return-loss,
or Smith-chart reporting functions when you want the antenna-side view.
`line` may be a `coax` name, since every `coax` declares a transmission line
with the same name. The feed defaults to that name and can be overridden for
an explicitly named source.

```racket
(coax name feedline type rg58 output feedpoint
  (move down {quarter-wave - (half foot)}))

(define source-sweep (nec2c-vswr-sweep 13 15))
(define feedpoint-sweep
  (deembed-transmission-line source-sweep 'feedline))

(show-smith-chart source-sweep)    ; input of the feedline
(show-smith-chart feedpoint-sweep) ; output of the feedline / antenna port
(impedance-at feedpoint-sweep 14.1) ; antenna-side impedance
```

Each sample uses the recorded characteristic impedance, routed physical length,
and velocity factor to reverse the lossless transmission-line transformation.
S11 and VSWR are recalculated against the sweep's reference impedance.
De-embed one line at a time when inspecting a cascade.

The `#:port` argument may be omitted when there is exactly one port. Port
symbols and strings with the same spelling match. Complex impedance and
reflection values use rectangular interpolation, so all derived quantities
remain mutually consistent. `s11-db-at` is the signed S11 magnitude; return
loss is its positive inverse.

`find-s11-minimum` finds the deepest S11 null among the frequencies actually
sampled by the sweep and returns `(list frequency s11-db)`. It
does not interpolate a possibly deeper point between samples; use a finer
sweep around the returned frequency when additional precision is needed.

Matching conversions operate on ordinary numbers without requiring a solver
result. Impedance conversions use the current `model-impedance` by default;
pass a second argument to use another positive system impedance.

```racket
(impedance->reflection-coefficient impedance [system-impedance (model-impedance)])
(impedance->return-loss impedance [system-impedance (model-impedance)])
(impedance->vswr impedance [system-impedance (model-impedance)])
(reflection-coefficient->return-loss reflection-coefficient)
(reflection-coefficient->vswr reflection-coefficient)
(return-loss->vswr return-loss-db)
(vswr->return-loss vswr)
```

```racket
(impedance->vswr 25-20i)       ; compare with the model impedance
(impedance->vswr 25-20i 75)    ; compare with a 75-ohm system
(impedance->return-loss 25-20i)
(return-loss->vswr 20)         ; approximately 1.22
```

OpenEMS multiport results expose named matrix queries. `#:from` names the
excited/input port and `#:to` names the measured/output port; omitting `#:to`
selects the diagonal reflection term for `#:from`.

```racket
(s-parameter-at result frequency
                #:from [input-name #f] #:to [output-name #f]
                #:interpolate? [boolean #t])
(s-parameter-db-at result frequency
                   #:from [input-name #f] #:to [output-name #f]
                   #:interpolate? [boolean #t])
(s-parameter-phase-at result frequency
                      #:from [input-name #f] #:to [output-name #f]
                      #:interpolate? [boolean #t])

(characteristic-impedance-at result frequency
                             #:input [name 'input]
                             #:output [name 'output]
                             #:zref [ohms 50]
                             #:interpolate? [boolean #t])
```

```racket
(s-parameter-at result 435
                #:from 'input #:to 'output)
(s-parameter-db-at result 435
                   #:from 'input #:to 'output)
(s-parameter-phase-at result 435
                      #:from 'input #:to 'output)
```

`s-parameter-phase-at` returns principal phase in the range -180 through 180
degrees. `characteristic-impedance-at` derives the characteristic impedance of
a reciprocal two-port transmission-line fixture from its complete S matrix;
`#:zref` is the S-parameter reference impedance, not a forced answer.

```racket
(define z0
  (characteristic-impedance-at result 1000
                               #:input 'input #:output 'output))
(printf "fixture Z0: ~a ohms\n" z0)
```

Radiation queries accept either a `nec2c-pattern` cut or the backend-neutral
`nec2c-pattern-grid` returned by NEC2C and OpenEMS. Grid interpolation is
bilinear with azimuth wrapping at 360 degrees. Gain is interpolated in linear
power rather than directly in dB.

```racket
(gain-at pattern #:azimuth degrees #:elevation degrees
         #:component [component 'total] #:interpolate? [boolean #t])
(maximum-gain pattern #:component [component 'total])
(maximum-gain-direction pattern #:component [component 'total])
(front-to-back-ratio pattern #:component [component 'total]
                     #:interpolate? [boolean #t])
(front-to-side-ratio pattern #:component [component 'total])

(polarization-at pattern #:azimuth degrees #:elevation degrees
                 #:interpolate? [boolean #t]
                 #:tolerance [nonnegative-real 1e-12]
                 #:minimum-power [nonnegative-real 0.0])
(axial-ratio-at pattern #:azimuth degrees #:elevation degrees
                #:interpolate? [boolean #t])
(polarization-tilt-at pattern #:azimuth degrees #:elevation degrees
                      #:interpolate? [boolean #t])
(polarization-sense-at pattern #:azimuth degrees #:elevation degrees)
(e-field-at pattern #:azimuth degrees #:elevation degrees
            #:interpolate? [boolean #t])
```

```racket
(gain-at pattern #:azimuth 45 #:elevation 10
         #:component 'total)
(maximum-gain pattern)                    ; dBi
(maximum-gain-direction pattern)          ; '(azimuth elevation)
(front-to-back-ratio pattern)             ; dB
(front-to-side-ratio pattern)             ; dB

(polarization-at pattern #:azimuth 45 #:elevation 10)
(axial-ratio-at pattern #:azimuth 45 #:elevation 10)
(polarization-tilt-at pattern #:azimuth 45 #:elevation 10)
(polarization-sense-at pattern #:azimuth 45 #:elevation 10)
(define-values (e-theta e-phi)
  (e-field-at pattern #:azimuth 45 #:elevation 10))
```

F/B compares the maximum-gain direction with the same elevation at 180 degrees
opposite azimuth. F/S compares the main lobe with the worst (highest-gain)
available direction on the great circle 90 degrees from it. Both return
positive rejection ratios when the main lobe is stronger. For a grounded
pattern, F/S searches only the modeled upper hemisphere and never invents
below-ground data. Because a single cut cannot establish the worst side lobe
around that full circle, `front-to-side-ratio` requires a pattern grid.

Use these discovery helpers when writing backend-independent optimization or
reporting code:

```racket
(measurement-frequencies result)     ; sorted MHz values
(measurement-frequency-range result) ; '(minimum maximum), or #f
(measurement-ports result)            ; names in result order
(pattern-angular-resolution pattern)  ; '(azimuth-step elevation-step)
```

Power measurements use absolute power gain rather than NEC's historical
`RADIATED POWER` subtotal. This matters over real ground: the historical
subtotal subtracts wire and network loss but does not separate energy absorbed
by the ground. A complete upper-hemisphere or full-sphere pattern contains the
information needed to integrate the power that actually reaches the air far
field.

```racket
(pattern-power-gain-integral pattern)       ; linear gain integral, steradians
(pattern-air-radiation-efficiency pattern)  ; ratio, normally 0 through 1
(reflection-mismatch-efficiency gamma)      ; 1 - |gamma|^2

(analyze-power source
               #:reference-impedance [ohms (model-impedance)])
(radiation-efficiency source)               ; ratio, radiated / accepted
(air-radiation-efficiency source)           ; synonym
(mismatch-efficiency source)                ; ratio, accepted / incident
(realized-efficiency source)                ; ratio, radiated / incident
(power-loss-breakdown source)               ; immutable symbol -> watts hash

(format-power-report source
                     #:reference-impedance [ohms (model-impedance)])
(power-report [source #f]
              #:frequency [MHz (model-frequency)]
              #:theta-step [degrees 2]
              #:phi-step [degrees 2]
              #:reference-impedance [ohms (model-impedance)]
              #:output [port (current-output-port)])
```

`source` may be a NEC2C power-gain `nec2c-pattern-grid`, a previously calculated
`power-metrics`, or an OpenEMS `openems-power-budget`. OpenEMS pattern grids
contain directivity rather than accepted-power gain and are therefore rejected;
use `(power-budget result)` for that backend. The efficiency
accessors return ratios so they compose naturally in optimization scores;
`power-report` formats them as percentages and dB.

With no source, `power-report` runs one NEC2C radiation grid at the requested
resolution and writes its table to standard output:

```racket
(power-report)
```

Pass an existing pattern to avoid another solve:

```racket
(define pattern
  (nec2c-radiation-grid #:theta-step 2 #:phi-step 2))
(power-report pattern)
(printf "efficiency: ~a%\n" (* 100 (radiation-efficiency pattern)))
```

For OpenEMS, first request its detailed budget and then use the same reporting
and query layer:

```racket
(define budget (power-budget result #:excitation 'input))
(power-report budget)
```

For NEC2C, `analyze-power` integrates linear absolute gain over every spherical
cell and divides by `4*pi`. Grounded grids cover the upper hemisphere;
free-space grids cover the full sphere. Retained feed impedance supplies
mismatch and realized efficiency when exactly one feed is present.
Air-radiated watts are the integrated efficiency times accepted power. After
subtracting explicit structure and network losses, a grounded model's
remainder is labeled `ground-or-unaccounted`; it can include ground absorption
as well as angular integration and solver closure error.

The NEC report shows the residual as a percentage of accepted power, separately
from the table's incident-referenced percentages. It also shows radiated divided
by accepted power from NEC's own budget alongside the efficiency derived from
the far field. A solver budget that closes can still disagree with the pattern
integral. The report flags residuals larger than 5% in free space, or excess
accounted power larger than 5% with ground. This threshold is a reporting
heuristic, not an accuracy guarantee. Check both angular resolution and
geometry segmentation before using the absolute gain for antenna comparisons.

## 14. Export Functions

Each exporter validates pending-feed state and returns its output path. NEC2C
and MATLAB exports replace the requested file. MMANA has the update behavior
described below.

### `(nec2c-segmentation-report)` and `(show-segmentation-report [report] [output-port])`

`nec2c-segmentation-report` analyzes the completed current model using the
same wire-subdivision rules as `export-nec2c`. It returns a transparent
`segmentation-report` value. `show-segmentation-report` prints a compact human
readable summary and returns that value, so the common interactive use is:

```racket
(show-segmentation-report)
```

The report includes:

- authored wire-edge, NEC wire-segment, and NEC surface-patch counts;
- total wire length in metres and wavelengths;
- minimum, average, and maximum emitted segment lengths;
- the number of disconnected components in the wire graph;
- exported-coordinate bounding-box minima, maxima, X/Y/Z spans, and volume;
- the model frequency and configured target segment length.

Wire-port fixture edges are forced to one segment, as they are during export.
Generated wire segments for inline lumped elements also participate in the
count and length statistics. A contiguous path is a connected component of
wire edges sharing model vertices: a closed loop is one path, while isolated
Yagi elements are separate paths. Merely crossing at an unsegmented interior
point does not connect two paths. Bounds describe wire centerlines and include
NEC surface-patch corners when the model has an NEC surface body.

The transparent structure accessors are:

```racket
segmentation-report-frequency-mhz
segmentation-report-target-segment-length-m
segmentation-report-wire-edge-count
segmentation-report-surface-patch-count
segmentation-report-segment-count
segmentation-report-total-length-m
segmentation-report-total-length-wavelengths
segmentation-report-average-segment-length-m
segmentation-report-minimum-segment-length-m
segmentation-report-maximum-segment-length-m
segmentation-report-contiguous-path-count
segmentation-report-bounds-minimum
segmentation-report-bounds-maximum
segmentation-report-x-span-m
segmentation-report-y-span-m
segmentation-report-z-span-m
segmentation-report-bounding-volume-m3
```

Minimum, average, and maximum segment lengths are `#f` for a model without
wire segments. Bounding minima and maxima are `#f` for a model with no wire or
surface geometry; its spans and volume are zero.

### `(export-nec2c path)`

Writes `CM`, `CE`, `GW`, ground, complex feed `EX`, and `EN` cards. Coordinates
are metres and receive the `model-height` Z offset. Free space emits `GE 0`.
Perfect ground emits `GE 1` and `GN 1`; real ground emits `GE 1` and a
Sommerfeld `GN 2` card carrying relative permittivity and conductivity.
Frequency, execution, and pattern cards are omitted; the NEC2C measurement API
decorates a temporary copy with them.

For grounded models, endpoints at Z=0 connect to their ground-plane image.
Geometry below Z=0 and wires lying along Z=0 are rejected before NEC2C runs.

### `(export-mmana path)`

For a new path, writes MMANA-GAL Basic geometry, explicit edge subdivision
counts, free-space defaults, `model-frequency`, and source declarations.

For an existing recognizable `.maa` file, it atomically replaces only the
Antenna Turtle-owned prefix:

- title and frequency;
- wire count and wire rows;
- sources;
- loads (currently reset to an empty load section).

The existing file is retained byte-for-byte from `*** Segmentation ***`
onward. This preserves MMANA's global segmentation and calculation settings,
including ground selection, height, material, reference impedance, and pattern
angles. It also preserves the existing line-ending style in the regenerated
prefix. If the expected MMANA sections cannot be recognized in order, export
raises an error and leaves the original file untouched.

### `(export-matlab path)`

Writes the approximate rectangular-ribbon representation, a `customAntenna`,
feed creation, geometry display, and directivity stub. Only center feeds are
supported.

### `(export-matlab-loft path)`

Writes closed square-prism loft geometry with bevel joints, flat terminal caps,
a four-edge feed contour, topology checks, diameter-sensitive meshing, display,
and directivity analysis.

Current loft restrictions:

- degree-two paths and loops only; no branch vertex;
- equal diameters among edges incident on one vertex;
- zero or one feed;
- center feed location only;
- no 180-degree path reversal;
- enough adjacent length to construct every bevel setback.

## 15. NEC2C Measurement and Plotting

The measurement functions execute NEC2C as a subprocess and return transparent
data structures. They never print results or open windows implicitly. A caller
may inspect, serialize, optimize against, or explicitly plot the returned
values.

NEC2C analysis honors the model's ground and height settings. Azimuth patterns
over ground require a nonnegative elevation. Elevation cuts default to the
above-ground arc from 0 through 180 degrees, and radiation grids contain theta
0 through 90 degrees rather than a physically nonexistent lower hemisphere.

### Executable selection

`(nec2c-executable [path-or-#f])` configures an executable for subsequent
runs. With the default `#f`, each operation tries the `NEC2C` environment
variable and then searches `PATH` for `nec2c`.

### NEC2C-N5HXR wire and ground engines

`(nec2c-wire-engine [engine])` selects `'nec2`, `'nec4ish`, or `'auto` for
subsequent analyses. `(nec2c-ground-engine [engine])` independently selects
the same choices for half-space interaction. `(nec2c-model-check [policy])`
selects `'warn`, `'strict`, or `'off` validity diagnostics. Their defaults are
`'nec2`, `'nec2`, and `'warn`, respectively.

The settings are execution policy, not geometry: they persist across
`reset-model!`, affect every NEC2C measurement and report function, and may be
scoped with `parameterize`. Default values add no command-line switches, so
ordinary NEC2C executables remain compatible. Nondefault values require an
executable that advertises the corresponding NEC2C-N5HXR capability.

For an A/B comparison of the experimental wire formulation while retaining
classic ground treatment:

```racket
(parameterize ([nec2c-wire-engine 'nec4ish]
               [nec2c-ground-engine 'nec2]
               [nec2c-model-check 'warn])
  (power-report))
```

NEC4ish is an independent NEC2C-N5HXR formulation, not licensed NEC-4. Its
wire engine targets junction/end charge treatment and short or near-axis wire
interactions. It is normally slower than the classic NEC2 engine. `'auto`
allows NEC2C-N5HXR to choose an applicable engine from the model features.

### Remote NEC2C over SSH

`(nec2c-use-ssh-alias [destination-or-#f])` selects a remote NEC2C host for
subsequent NEC2C measurements. The destination is passed directly to OpenSSH,
so it may be a hostname, `user@hostname`, `user@192.168.1.1`, or an alias
defined in `~/.ssh/config`:

```racket
(nec2c-use-ssh-alias "atlantis")
```

When set, Antenna Turtle expects `ssh` and `scp` on the local `PATH` and a
`nec2c` command on the remote host's `PATH`. It writes the normal temporary
analysis directory locally, copies it to a unique directory below remote
`/tmp`, runs NEC2C there, retrieves the generated artifacts, and performs all
result parsing and plotting locally. Version and capability probes run on the
remote host as well; no local NEC2C installation is required.

`#:executable` remains a local-execution option and cannot be combined with an
SSH destination. Set `(nec2c-use-ssh-alias #f)` to restore local execution.
Completed remote directories are removed after their artifacts are retrieved.
On a timeout the remote directory is retained, because an interrupted SSH
connection cannot guarantee that every remote solver process has exited.

### Experimental coated-wire junctions

`(set-coating-experimental boolean)` controls NEC2C-N5HXR's mixed-junction
execution policy. Its default is `#f`, leaving NEC2C's strict rule in force:
wires meeting at a node must have identical coating parameters. With `#t`, a
coated model is executed with:

```text
--coated-wire-junctions experimental
```

This permits coated/bare and unequal-coating junctions under NEC2C's explicitly
experimental treatment. `(coating-experimental?)` reports the current value.
Like `nec2c-use-ssh-alias`, this is process execution state rather than model
geometry and therefore persists across `reset-model!`. Disable it explicitly
with `(set-coating-experimental #f)`.

Every measurement function accepts these common keyword arguments:

```racket
#:model-path path-or-#f
#:executable path-or-#f
#:keep-artifacts? boolean
#:timeout seconds-or-#f
```

### Automatic NEC2C-N5HXR dielectric meshes

For one axis-aligned dielectric cuboid, automatic mode finds the coarsest safe
cubic lattice within the electrical-resolution and conductor-clearance limits:

```racket
(nec2c-dielectric-mesh mode auto max-cells 2000)
```

`max-kh` is an optional quality ceiling and defaults to `0.5`. The planner may
move each cuboid face by at most the smaller of the shortest material
wavelength divided by `snap-wavelength-divisor` (default 1000) and the
smallest cuboid dimension divided by `snap-feature-divisor` (default 100). It
preserves the cuboid center. The exported resource records the chosen pitch,
cell count, actual snap, and minimum conductor clearance in an `AUTO_MESH`
comment.

The planner rejects a result when the bounded snap would contact a conductor,
violate NEC2C-N5HXR's cell/segment clearance rule, or exceed `max-cells`; it
does not silently move the antenna. Automatic revision 1 supports one cuboid.
Multi-volume studies and deliberately tuned lattices retain the manual form:

```racket
(nec2c-dielectric-mesh
 max-kh 0.3 max-cells 5000 max-aspect 1.0)
```

`(plan-nec2c-dielectric)` returns the transparent selected plan for inspection
without running NEC2C.

An explicit `#:model-path` is used as the base deck. Otherwise the most recent
`export-nec2c` path for the current model is reused. If neither exists, a base
deck is generated in a fresh temporary directory. Analysis cards are added to
a temporary copy; an explicit export is never modified.

Successful temporary artifacts are deleted unless `#:keep-artifacts? #t` is
specified. Failed or incomplete runs retain their directory and report its
path. The default `#:timeout #f` waits without a time limit, so an expensive
analysis is allowed to finish. Ctrl-C terminates the NEC2C subprocess and
interrupts the Racket program. Supply a positive number of seconds to opt into
an automatic timeout.

### `(nec2c-measure-impedance [frequency] common-keywords ...)`

Runs one frequency, defaulting to `model-frequency`, and returns a
`nec2c-impedance-result`. Its `samples` list contains one
`nec2c-feedpoint-sample` per simultaneously driven feed, including:

- feed name, frequency, NEC wire tag, and source segment;
- complex voltage and current;
- complex active impedance and admittance;
- input power.

For multiple feeds, impedance means the active impedance under the declared
simultaneous excitations. It is not an isolated port impedance or an
S-parameter measurement.

### `(write-s1p destination sweep [#:reference-impedance ohms] [#:feed name])`

Writes a one-port Touchstone (`.s1p`) file from a `nec2c-vswr-sweep` result or
a solver-neutral `network-sweep`. Data is emitted as S11 in MHz, real/imaginary
form (`# MHz S RI R ...`). The reference impedance defaults to the current
`model impedance` and can be overridden; S11 is recalculated from each complex
feedpoint impedance for that selected reference.

```racket
(define sweep (nec2c-vswr-sweep 3.3 4.1 #:steps 161))
(write-s1p "scratch/antenna.s1p" sweep)
(write-s1p "scratch/antenna-50.s1p" sweep #:reference-impedance 50)
```

For a sweep with multiple feeds, provide `#:feed` as its string or symbolic
name. Export the antenna-only network when the file will be used as a load in
another simulator; exporting a model that already contains its matching
network and then recreating that network elsewhere double-counts it.

### Two-port Touchstone sweeps

`(import-s2p path)` reads Touchstone 1.x two-port S data in RI, MA, or DB format. It retains the real reference impedance, each sample frequency in MHz, and the complex coefficients in S11, S21, S12, S22 order. Continued records and `!` comments are accepted. The importer supports network records only.

`(write-s2p destination sweep)` writes MHz/RI Touchstone from an imported sweep or a two-port OpenEMS result. The destination can be a path or output port. OpenEMS export uses the result's port order and common reference impedance. Every frequency must contain all four coefficients.

```racket
(write-s2p "openems.s2p" result)
(define cases
  (list (sweep-case "Calculated" (import-s2p "filter.s2p"))
        (sweep-case "Simulated" (import-s2p "openems.s2p"))
        (sweep-case "Measured" (import-s2p "vna.s2p"))))
(show-s-parameter-comparison cases #:frequency-range '(1000 4400))
(show-s-parameter-phase cases)
(show-smith-chart cases)
```

`show-s-parameter-comparison` also accepts live two-port OpenEMS sweeps in `sweep-case`. By default it plots S21 and S11 magnitude with colors for cases and line styles for parameters. Use `#:parameters` to select S11, S21, S12, or S22, `#:part 'phase` for unwrapped phase, and `#:floor-db` to set the magnitude floor. Each trace retains its own frequency samples. Cases in a graph must share a reference impedance.

`show-s-parameter-magnitude`, `show-s-parameter-phase`, `show-return-loss-sweep`, `show-vswr-sweep`, `show-impedance-sweep`, and `show-smith-chart` accept lists of `sweep-case` values. The reflection-based plots use S11 (port 1) for imported sweeps. `show-gain-sweep` and its `show-gain-and-match-sweep` alias accept labeled NEC2C gain sweeps.

### `(nec2c-vswr-sweep start stop [#:steps count | #:step increment] common-keywords ...)`

Runs an inclusive additive frequency sweep. `#:steps` counts both endpoints;
`#:step` is a MHz increment that must land exactly on `stop`. The default is
101 samples.

Returns a `nec2c-sweep-result`. Each `nec2c-sweep-frequency` contains one
`nec2c-sweep-sample` per feed. A sample retains its raw feedpoint result and
adds reflection coefficient, return loss in dB, and VSWR calculated against
`model-impedance`. Infinite return loss and VSWR are represented with Racket's
positive infinity where mathematically appropriate.

### `(nec2c-vswr-frequencies frequencies common-keywords ...)`

Measures an arbitrary nonempty list of positive frequencies in MHz in one
NEC2C invocation. Unlike a uniform sweep, only the requested frequencies are
solved. Duplicate frequencies are removed while preserving the order of their
first occurrence. The returned value is the same `nec2c-sweep-result` used by
the ordinary sweep, plotting, measurement, and serialization APIs.

```racket
(define target-frequencies '(3.6 7.1 10.1 14.1 21.1 28.1))
(define targets (nec2c-vswr-frequencies target-frequencies))
```

This is especially useful in parameter searches, where a dense 3--30 MHz
sweep for every candidate would calculate many frequencies that do not
participate in the objective.

### Multiband matching metrics

```racket
(multi-match result frequencies
             [#:port port-name #f]
             [#:good-vswr 2.0]
             [#:maximum-vswr 10.0]
             [#:interpolate? #t])

(multi-match-rank metric)
(multi-match<? left right)
```

`multi-match` returns a transparent `multi-match-result`. Its `points` contain
one `multi-match-point` per target frequency with VSWR, return loss, mismatch
loss, and a classification of `'good`, `'tunable`, or `'outside-limit`.
Aggregate fields include a 0--100 presentation score, counts for each
threshold, worst and mean VSWR, and mean mismatch loss.

The score is convenient for tables and heat maps. Optimization should use
`multi-match<?`, which ranks results lexicographically by fewer targets over
the hard limit, lower worst-case VSWR, more targets under the good limit,
lower mean mismatch loss, and lower mean VSWR. `multi-match-rank` exposes this
tuple directly.

### Deferred simulation stanzas

A top-level `stanza` names a runnable block and exposes its direct definitions
as bindings in the sketch. Use it for simulations or comparisons you want to
run separately from the geometry.

```racket
(stanza run-match! #:run? #f
  (define sweep (openems-sweep 2000 3000 #:steps 101))
  (define z0 (impedance-at sweep 2420)))
```

`#:run?` defaults to `#f`. Loading the sketch, including via Emacs
`C-c C-c`, creates the bindings with initial values of `#f`. With
`#:run? #t` it also evaluates the body. From the loaded sketch's REPL, call
`(run-match!)` to run the definition from the loaded file. With the Emacs
helper installed, press `C-c C-e` at the stanza's closing parenthesis to
evaluate the current buffer text regardless of the flag.

Direct `define` and `define-values` forms supply the outputs. The body can
refer to earlier definitions normally. The stanza publishes completed
definitions to the sketch and its REPL when the body finishes or raises.
It re-raises the original error. Definitions that failed or were never
reached keep their previous values, or `#f` if they have yet to succeed.
Reload the sketch if you change which names a stanza defines.

### Optimization tracking

```racket
(with-optimizer better?
  body ...)

;; Within with-optimizer only:
(track key result)
(best [selector])

(make-optimizer better?)
(optimizer-track! optimizer annotation result)
(optimizer-best optimizer)
(optimizer-best-annotation optimizer)
(optimizer-best-result optimizer)
(optimizer-list optimizer)
(optimizer-count optimizer)
```

`with-optimizer` is the concise, scoped interface. It creates a tracker and
evaluates its body in an internal-definition context, so local measurement
functions and arbitrary candidate-generation logic may appear inside it.
`track` records a candidate's opaque reconstruction key and comparison result.
`best` accepts `'key`, `'result`, `'run`, or `'number`; `'annotation` is an alias
for `'key`. With no selector it returns the complete run. Every form returns
`#f` when no candidate has been tracked. `track` and `best` report a syntax
error when used outside `with-optimizer`.

```racket
(define winning-parameters
  (with-optimizer multi-match<?
    (define (measure)
      (multi-match (nec2c-vswr-frequencies target-frequencies)
                   target-frequencies
                   #:interpolate? #f))

    (loop for len from 0.9 to 1.1 by 0.02 do
      (loop for per from 0.6 to 0.8 by 0.02 do
        (build-ocfd! len per)
        (track `(len ,len per ,per) (measure))))

    (best 'key)))
```

The procedure interface below exposes the same tracker for libraries and cases
that need to pass it between functions.

An optimizer records experiments without generating candidates or rebuilding
models. `better?` is a strict ordering predicate over result values: it receives
two results and returns true when the first should rank ahead of the second.
`optimizer-track!` accepts an arbitrary annotation describing how the candidate
was produced and an arbitrary result understood by `better?`. It returns the
new transparent `optimization-run`, whose accessors are
`optimization-run-annotation`, `optimization-run-result`, and
`optimization-run-number`.

`optimizer-best` returns the best run seen so far, or `#f` before anything has
been tracked. `optimizer-best-annotation` and `optimizer-best-result` directly
return the corresponding part of that run, also returning `#f` when empty.
`optimizer-list` returns every run in best-first order;
comparatively tied runs remain in evaluation order. The optimizer never changes
the current Turtle model and does not interpret annotations.

```racket
(define search (make-optimizer multi-match<?))

(loop for len from 0.9 to 1.1 by 0.02 do
  (build-ocfd! len 0.7)
  (optimizer-track!
   search
   (list 'length-scale len)
   (multi-match
    (nec2c-vswr-frequencies target-frequencies)
    target-frequencies
    #:interpolate? #f)))

(define winning-attributes (optimizer-best-annotation search))
(define winning-match (optimizer-best-result search))
```

Hard constraints can be expressed by the comparator. It should return `#f`
when its left result is disqualified and `#t` when only its right result is
disqualified. If it returns `#f` in both directions, the runs are tied.

### Programmatic optimizer runs and results

```racket
(auto-optimize apply-candidate
               #:parameters parameters #:measure measure-candidate
               #:fitness fitness #:budget budget)
(auto-optimization-summary experiment)
(explain-auto-optimization experiment)

(optimization-progress experiment)
(optimization-trial-table experiment
                          [#:cohort cohort] [#:parameters parameter-names]
                          [#:metrics metric-names] [#:fitness fitness])
(show-optimization-convergence experiment fitness [#:cohort cohort])
(show-optimization-tradeoff experiment #:x x-name #:y y-name [#:cohort cohort])
```

`auto-optimize` accepts a candidate application procedure and a measurement
procedure and returns the experiment. It runs a seeded initial search and
local refinement within the evaluation budget. `auto-optimization-summary`
returns a hash with budget usage, stage summaries, and the winning candidate
and score. `explain-auto-optimization` formats that information as text.

`optimization-progress` returns the experiment's stage summaries.
`optimization-trial-table` returns rows for the selected trials, and
`display-optimization-trial-table` prints those rows. The convergence plot
shows the incumbent objective by evaluation, and the tradeoff plot compares
two named numeric values. Use `optimization-convergence-data` and
`optimization-tradeoff-data` for the underlying plot data.

### Easy model optimization

```racket
(optimize
  (#:measure measurement-expression
   #:optimize metric-name
   #:require ([metric-name target] ...)
   #:effort [quick | standard | thorough]
   #:budget [positive-integer]
   #:mapping-trials [positive-integer]
   #:max-regions [positive-integer]
   #:refinement-rounds [positive-integer]
   #:refinement-budget [positive-integer]
   #:seed [integer]
   #:color? ['auto | #t | #f]
   #:silent? [boolean])
  ([parameter-name minimum maximum parameter-options ...] ...)
  drawing-body ...)

(nec2c-metrics frequency
                #:theta-step [degrees 5]
                #:phi-step [degrees 5]
                #:timeout [seconds-or-#f 30])

(optimization-best experiment)
(optimization-best-candidate experiment)
(optimization-best-measurements experiment)
(easy-optimization-plan parameters [#:effort effort] [#:budget budget])
```

`easy-optimization-plan` returns the calculated search plan without running
a simulation. Give it a parameter space or a list of parameter definitions.
It accepts the same mapping, region, and refinement limits as `optimize`.

`optimize` performs a seeded space-filling map followed by multi-region local
refinement. Parameter names are lexically bound throughout `drawing-body`, so
an ordinary sketch can be optimized without first converting it into a builder
procedure. Before every candidate it clears wires, solid bodies, and mesh
constraints, while preserving the surrounding `model` declaration. After the
search it redraws the selected candidate without another solver run and returns
the complete expert-compatible optimization experiment.

`#:effort` controls calculated defaults. The planner uses parameter-space
dimensionality to choose the map size, identifies separated promising regions,
and successively halves those regions over shrinking refinement passes. Before
simulation it prints the estimated trial range; the explicit budget options
override individual choices, and `#:budget` is always a hard total ceiling.

The easy metric catalog contains `gain`, `realized-gain`, `front-to-back`,
`front-to-side`, `circularity`, `return-loss`, and `vswr`. `nec2c-metrics`
measures all seven at one frequency and also attaches the NEC2C result and
radiation pattern. `circularity` is the absolute signed circularity at the
maximum-total-gain direction: 0 is linear and 1 is perfectly circular,
regardless of handedness. Thus `#:optimize circularity` seeks perfect
circularity, while `#:require ([circularity 0.94])` is approximately a 3 dB
axial-ratio requirement. Easy mode knows whether each catalog metric is
maximized or minimized and how its requirements are interpreted. Use the
expert fitness and stage APIs for handedness-specific, angular-coverage, or
other custom polarization policies.

Each `nec2c-metrics` solver invocation has a 30-second timeout by default so a
pathological geometry becomes a failed trial rather than stalling an automatic
search indefinitely. Supply another positive number of seconds to adjust the
ceiling, or `#f` to allow an unlimited run. Optimization progress prints and
flushes each candidate before invoking the measurement, then appends either its
metrics or its failure on the same line.

At completion, easy mode prints an interpreted optimization report. It states
how many successful trials satisfied every hard requirement, labels each
requirement `PASS` or `FAIL` with its margin or shortfall, and explains whether
the requested objective actually governed selection. If no feasible candidate
was found, the reported model is explicitly identified as the least-violating
compromise and the failed requirements are suggested for relaxation or further
search. Selected numeric parameters within two percent of a search bound are
also identified so the user can consider widening that bound. `#:silent? #t`
suppresses this report along with the ordinary progress output.

For example:

```racket
(define search
  (optimize
    (#:measure (nec2c-metrics 146)
     #:optimize front-to-back
     #:require ([return-loss 12] [gain 5])
     #:effort standard)
    ([scale 1.0 1.3]
     [gap-mm 20 50 #:units 'mm])
    (with-scale scale
      (draw-antenna gap-mm))))
```

### `(nec2c-azimuth-pattern ...)`

```racket
(nec2c-azimuth-pattern
 #:frequency [frequency (model-frequency)]
 #:elevation [degrees 0]
 #:start [degrees 0]
 #:stop [degrees 360]
 #:step [degrees 1]
 common-keywords ...)
```

Returns a `nec2c-pattern` in requested azimuth order at one fixed elevation.

### `(nec2c-elevation-pattern ...)`

```racket
(nec2c-elevation-pattern
 #:frequency [frequency (model-frequency)]
 #:azimuth [degrees 0]
 #:start [degrees (if grounded? 0 -90)]
 #:stop [degrees (if grounded? 180 270)]
 #:step [degrees 1]
 common-keywords ...)
```

Returns a vertical-plane `nec2c-pattern`. The runner samples both the requested
azimuth and its opposite bearing, then orders them as one continuous elevation
cut. Free space defaults to a full -90 through 270 degree circle. Grounded
models default to the above-ground 0 through 180 degree arc.

### `(nec2c-radiation-grid ...)`

```racket
(nec2c-radiation-grid
 #:frequency [frequency (model-frequency)]
 #:theta-step [degrees 5]
 #:phi-step [degrees 5]
 common-keywords ...)
```

Returns a `nec2c-pattern-grid` covering theta 0–180 degrees in free space or
0–90 degrees over ground, and phi 0 up to but excluding 360 degrees. The seam
is not duplicated. The same solve also retains complex current and linear
charge density for every NEC wire segment plus the NEC power budget in
`nec2c-pattern-grid-diagnostics`; no additional solver pass is required.
The optional `#:frequency` defaults to the current `model-frequency`, including
the value established by `(model frequency ...)`.

Every `nec2c-pattern-sample` retains NEC theta/phi, friendly
elevation/azimuth, vertical/horizontal/total gain, axial ratio, polarization
tilt and sense, and complex E-theta/E-phi fields. NEC's unavailable-gain
sentinel is represented by `#f`.

### `(nec2c-segment-diagnostics ...)`

```racket
(nec2c-segment-diagnostics
 [frequency (model-frequency)]
 [#:model-path path-or-#f]
 [#:executable path-or-#f]
 [#:keep-artifacts? boolean]
 [#:timeout seconds-or-#f])
```

Runs one frequency without a radiation-pattern request and returns a
`nec2c-diagnostics` snapshot containing complex current in amperes and complex
linear charge density in coulombs/meter for every wire segment, together with
input power, radiated power, structure loss, network loss, and efficiency.
When the model contains NEC surface patches, the snapshot also contains each
solver patch's complex Cartesian surface-current-density vector in
amperes/meter. This is segment current and surface current density, not
volumetric current density. Ordinary impedance
and gain sweeps suppress NEC's default segment-current printing to keep their
solver reports compact.

### `(near-field-section ...)` and `(nec2c-near-field-planes ...)`

```racket
(near-field-section
 #:plane [plane 'xy]
 #:position [normal-coordinate #f]
 #:x-range [meters-or-#f #f]
 #:y-range [meters-or-#f #f]
 #:z-range [meters-or-#f #f]
 #:samples [count-or-pair 121]
 #:fields [quantities '(electric magnetic)])

(nec2c-near-field-planes
 #:frequency [frequency (model-frequency)]
 #:planes [sections #f]
 #:max-samples [count 250000]
 common-keywords ...)
```

Requests complex near electric and/or magnetic fields from NEC2C on explicit
rectangular planes. `#:plane 'x`, `'y`, or `'z` names the normal axis; the
equivalent contained-axis names are `'yz`, `'xz`, and `'xy`. A missing
`#:position` places the plane through the centroid of all model feedpoints.

Automatic in-plane bounds form a square centered on that centroid. It is at
least two wavelengths wide and expands as necessary to leave one full
wavelength between every model extremum and the square boundary. Wire radii
and all NEC surface-patch corners are included in the extrema. An axis-specific
range overrides that automatic axis. `#:samples` accepts one count for both
axes or `(list u-count v-count)`;
each count must be at least two.

For grounded models, an automatic Z range starts at zero and extends to at
least two wavelengths or one wavelength beyond the highest model extremum,
whichever is greater. NEC's below-ground half-space is therefore not sampled.
An explicit `#:z-range` still takes precedence.

With no `#:planes`, the runner requests X-, Y-, and Z-normal planes, each at
121 by 121 samples with both E and H. It returns a
`nec2c-near-field-result`; every sample contains complex Cartesian vectors in
V/m and A/m. The result also retains segment diagnostics and the power budget
from the same NEC run. `#:max-samples` counts field rows, so requesting both E
and H consumes twice the spatial point count.

```racket
(define fields
  (nec2c-near-field-planes
   #:planes
   (list (near-field-section #:plane 'xz #:samples '(181 121))
         (near-field-section #:plane 'z #:position 3.0
                             #:x-range '(-20 20)
                             #:y-range '(-20 20)
                             #:fields '(electric)))))
```

### `(show-near-field ...)`

The general native near-field entry point begins with the polarization view:

```racket
(show-near-field fields #:view 'polarization [#:section 0])
```

It opens the selected-point and plane-wide polarization workbench, including
electric-field trajectories, average and instantaneous Poynting vectors,
ellipse grids, normalized spin, and selectable power backgrounds. `#:view` is
required so future electric, magnetic, power, vector-field, field-line, and
volume displays can be added to the same API without introducing unrelated
top-level functions.

### `(show-near-field-poynting-particles ...)` — experimental

```racket
(show-near-field-poynting-particles
 fields
 [#:section section-index 0]
 [#:mode mode 'reactive]
 [#:particles maximum-count 12000]
 [#:spawn-rate particles-per-second 1800.0]
 [#:trail-length samples 8]
 [#:cycles-per-second cycles 0.28]
 [#:jitter field-span-fraction 0.0006]
 [#:particle-size scale 1.0]
 [#:antenna? antenna? #t]
 [#:width pixels 1120]
 [#:height pixels 760])
```

Opens a native Racket/OpenGL workbench for experimenting with animated
near-field energy-flow tracers. It consumes an existing
`nec2c-near-field-result`, so changing visualization controls does not rerun
NEC2C or regenerate an HTML report. The default `'reactive` mode advects
tracers with instantaneous Poynting flow after subtracting the time-average
flow, making reversible near-field “sloshing” easier to see. The other modes
are `'instantaneous` and `'average`.

Motion uses normalized energy velocity `S/u`, clamped to the speed of light.
Tracer advection is locked 1:1 to RF phase time: independently accelerating
the particles moves them into a different spatial phase before the natural
field reversal and can create artificial net drift. Particle hue shows
flow direction on the outer body and trail: amber moves inward toward the
feed, cyan moves outward, and pale motion is tangential or nearly stationary.
A smaller inner core retains the stored-energy indication: amber is
magnetic-dominant, cyan is electric-dominant, and pale marks the handoff.
Each trail bead retains the direction color it had when created instead of
being recolored from the particle head's later state. Trails restart when
local motion reverses so that retracing does not hide the turnaround. These
are visualization probes, not conserved photons, charges, or solver particles.
The window provides pause/play, phase scrubbing, mode selection, and continuous
particle emission. Particles that escape the sampled
volume are removed rather than replaced immediately; new particles appear at
the steady `#:spawn-rate`, allowing the active population to settle according
to residence time. `#:particles` is now a safety ceiling, not a maintained
population target. The default also includes a self-lit conductor overlay and
a highlighted feedpoint; pass `#:antenna? #f` to suppress that model context.
Particles and their trails are packed into one dynamic GPU buffer rather than
constructed as individual 3D objects. Their translucent additive rendering
keeps isolated probes delicate while dense streams merge into brighter,
fluid-looking structures. The 12,000-particle default is therefore practical
without multiplying the scene graph by every trail bead.
`#:jitter` adds a tiny random displacement per frame, expressed as a fraction
of the field view radius, so probes can diffuse away from exact numerical
stagnation lines. This is a visualization aid rather than physical motion; set
it to `0` for unperturbed advection. `#:particle-size` scales the screen-space
point diameter. Both values can also be adjusted interactively with the
`MICRO-JITTER` and `PARTICLE SIZE` sliders. Particle colors are reused from the
advection sample and the packed buffer is cached between simulation updates,
so orbit and zoom repaints do not resample all probes.

Additive particle light is accumulated into a floating-point offscreen buffer
and passed through a Reinhard `x / (1 + x)` tone-map before compositing over
the model. This replaces hard framebuffer clipping with a gradual highlight
shoulder, preserving structure in dense near-conductor regions. The interactive
`EXPOSURE` slider (default 1.5) controls the input to that curve from 0.1 to
5.0. Display brightness still combines biased seeding, tracer residence time,
and overlap; it is not a calibrated map of electromagnetic energy density.

Expensive phase-scrub redraws are coalesced until the slider briefly rests. It
returns a `visualization-handle`.

The paused workbench can also export its current presentation as a video. Set
`VIDEO CYCLES` (1–60), choose `DEGREES / FRAME` (0.1–30, default 1), click
`EXPORT MP4`, and choose a destination. Export preserves the current camera,
zoom, flow mode, phase, particle size, jitter, and active particle state. It
captures only the OpenGL scene and advances the field and tracers at their
normal 1:1 RF time scale. One degree per frame produces 360 frames—or twelve
seconds at 30 fps—for each requested cycle. Values that do not divide 360 are
rounded up to an integral frame count and use the corresponding exact phase
step. Particle emission, lifetime, and jitter diffusion are normalized to RF
phase elapsed, preventing finer sampling from changing the flow's per-cycle
behavior. The result is an H.264/yuv420p MP4 suitable for sharing. The field
phase is cycle-complete, although continuously emitted and diffusing tracer
positions are not forced into a seamless loop. The system `ffmpeg` executable
is a runtime requirement for this experimental exporter.

```racket
(define fields
  (nec2c-near-field-planes
   #:planes (list (near-field-section #:plane 'xz
                                      #:samples '(181 121)))))
(show-near-field-poynting-particles fields)
```

### `(write-nec2c-html-report result destination ...)`

```racket
(write-nec2c-html-report
 result destination
 [#:pattern pattern-grid]
 [#:frequency frequency-mhz]
 [#:near-fields near-field-request]
[#:title title-or-#f])
```

For an ordinary first look, the one-step convenience entry point derives its
simulation parameters from the current model:

```racket
(html-auto-report destination
                  [#:pattern pattern-grid]
                  [#:pattern-step degrees])
```

It makes a 301-point linear sweep from half an octave below through half an
octave above `model-frequency` (`frequency / sqrt(2)` through
`frequency * sqrt(2)`), calculates a 5-degree spherical radiation grid exactly
at `model-frequency`, and writes the normal portable report with its automatic
near-field planes. Network values at the model frequency are interpolated when
it falls between sweep samples. It uses `model-title`, `model-impedance`, the
model ground, feeds, geometry, and normal NEC2C solver settings, then returns
the completed report path. Set `#:pattern-step` to a positive angular step in
degrees to replace the 5-degree default for both theta and phi; for example,
`#:pattern-step 1` produces a fine 1-degree model. Alternatively, pass an
existing `nec2c-pattern-grid` as `#:pattern` to reuse work already performed
and retain its custom angular resolution. Its frequency and diagnostics are
preserved. `#:pattern` and `#:pattern-step` are mutually exclusive. Use the
separate sweep, near-field, and report operations below when those choices
also need customization.

Writes a single self-contained interactive HTML report for the wire-native
NEC2C backend and returns its complete path. The report contains four
workspaces: a combined 3-D view with independently switchable antenna geometry
and radiation pattern, the same Smith/S11/return-loss/VSWR and impedance plot
viewer used by the OpenEMS report, interactive azimuth and elevation-plane
pattern cuts, and selectable planar near fields.
The near-field workspace displays E and H envelopes, instantaneous magnitude,
and Cartesian components. `POWER` derives time-average and instantaneous
Poynting intensity from co-registered complex E and H samples, with selectable
average or animated instantaneous vector overlays. Phase animation and linear
or relative-dB scaling are available where meaningful. Hover reports the
complete complex E/H vector or the selected average/instantaneous Poynting
vector. All planes of one quantity share a stable reference maximum.
Cells on or immediately adjacent to wire and PEC patch geometry, inside a
closed PEC body, or on/below a configured ground plane are masked and do not
participate in that reference maximum, because those NEC values are singular,
inside a conductor, or outside the physical solution half-space.

The 3-D conductor controls apply to both wire segments and surface patches.
Surface-patch magnitude and phase use NEC's Cartesian current-density phasors
in amperes/meter; if NEC subdivides a connected feed patch, its child samples
are aggregated back onto the authored display patch. Instantaneous surface
color represents the magnitude of the instantaneous current-density vector,
while signed instantaneous wire color follows the current along the wire. The
optional `SMOOTH PATCH CURRENTS` control averages colors at shared patch
corners for Gouraud interpolation; the explicit patch lattice remains visible.

When `#:near-fields` is omitted, the writer makes one selected-frequency NEC
run for the default X-, Y-, and Z-normal sections described above. Pass `#f`
to omit near fields, a list of `near-field-section` requests to customize the
capture, or an existing `nec2c-near-field-result` to reuse prior work. This
field run also supplies conductor diagnostics, avoiding another diagnostic
solve. The 3-D pattern is centered on the
feedpoint, or the centroid of all feedpoints, and offers ARRL modified-log,
fixed-range dB, and linear-power radial scales plus the same MMANA, magma/SDR,
inferno, viridis, grayscale, and electric color ramps as the native OpenGL
viewer. Pattern opacity is adjustable. The radiation surface uses unlit colors,
so scene lighting cannot distort the selected ramp, and an on-screen legend
labels that ramp in both dB relative to the total-pattern maximum and absolute
dBi. Total, vertical, and horizontal components all share that total-pattern
reference; component surfaces therefore preserve their correct size relative
to each other instead of each being normalized independently. NEC's vertical
and horizontal values are the local spherical-polarization components E-theta
and E-phi, respectively; the controls label that basis explicitly rather than
implying fixed Cartesian axes. The 3-D camera is Z-up, matching Antenna
Turtle and NEC coordinates; screen orientation therefore no longer makes a
horizontal Y-axis element appear vertically erected.

The optional `3 dB COLOR BANDS` checkbox matches the native Racket viewer's
banded presentation: every display triangle receives the palette color for
the 3 dB interval containing its average relative gain. The legend changes to
the identical quantized ramp, while radial geometry and simulation data remain
unchanged.
The 3-D model can also color its NEC segments by current magnitude or phase,
animate instantaneous signed current, and display charge-density magnitude or
instantaneous signed charge. Instantaneous wire current has three presentations:
the existing canonical scalar direction, the raw authored start-to-end direction,
and a physical `XYZ direction` vector view. The vector view mixes red/cyan for
+/-X, green/magenta for +/-Y, and blue/yellow for +/-Z. All three opponent
ramps are centered on black, so current magnitude controls brightness while
direction controls their mixture; at full brightness, reversing the physical
vector produces the complementary color. A
compact legend reports the applicable peak and units. Current magnitude may be referenced to all conductors, the selected
wire, the selected coax shield, or a fixed current, and its logarithmic floor
is adjustable. Wire-current phase and instantaneous signs are projected onto a
canonical Cartesian direction for each straight segment, so reversing the
authored direction of a collinear wire does not introduce a false 180-degree
phase or color discontinuity. The phase legend follows the same cyclic hue
mapping as the conductors, with -180 and +180 degrees meeting at the same
color. The scalar and vector bipolar ramps use black at zero current.

Wire conductors default to a minimum presentation diameter derived from the
model bounds. This makes thin wires readable and provides a practical hover
target without changing their simulated diameter. `ACTUAL DIAMETER` restores
the geometry to scale; invisible presentation-sized hit targets keep segment
inspection usable in either mode.

When `MARKERS / INSPECTOR` is enabled, hovering over a conductor segment shows
its complex current, phase, charge density, and normalized current; clicking
pins the readout. Port terminals and resolved lumped loads have visible markers.
A load readout additionally calculates its impedance, voltage drop, and complex
power at the report frequency. A coax-shield segment or load can open a profile
of shield-current magnitude and phase versus distance from the antenna, with
load positions identified. Ordinary wire segments do not claim a local
"power" value: NEC supplies segment current and charge, while complex power is
only calculated across an actual lumped load. Clearing `MARKERS / INSPECTOR`
hides all of these markers and disables both hover and pinned detail boxes.

The report shows NEC's input/radiated/loss/efficiency power budget below the
geometry controls. These diagnostics come from the supplied radiation grid;
when a gain sweep supplies the report pattern, the writer performs one compact
diagnostic solve at the selected report frequency rather than retaining current
tables at every sweep frequency.
The display-settings panel can be hidden for an unobstructed presentation view;
a compact `SHOW SETTINGS` button restores it without resetting the camera or
the selected visualization.
An independently switchable XYZ triad is placed at the pattern origin; its
legend identifies the example's X boom, Y elements, and physical Z vertical
without confusing screen-up with world-up. The canonical initial/reset view
keeps model Z perceptually screen-up and places model Y across the screen, so
the Yagi elements read horizontally without allowing camera roll to redefine
physical vertical.

The 2-D pattern workspace can show either an azimuth cut at a selectable
elevation or an elevation-plane cut at a selectable bearing. Grounded models
show the upper elevation semicircle; free-space models show the complete
vertical plane. The display defaults to the conventional outer 30 dB, with
adjustable 30/40/60/80 dB depth. This prevents exact or
near-exact numerical nulls from compressing the useful outer pattern into an
apparently circular trace. The cut uses linear-power interpolation between NEC
angular samples and reports both the plotted value and absolute gain on hover. Its polarization
readout additionally reports interpolated complex E-theta and E-phi magnitude
and phase, their relative phase, axial ratio, tilt, and handedness. Relative cuts use
the total pattern's maximum gain as zero—even while viewing a polarization
component—and one stable radial range derived
from the complete grid, so moving the elevation control never renormalizes or
rescales the chart. The Smith chart permanently marks `model-frequency` in
addition to its movable selected-frequency marker. Network-plot hover values
appear in a dedicated strip outside the plotting area, leaving the traces
unobscured. Solver markers and interpolated Smith points report the same
frequency, impedance, normalized impedance, reflection coefficient, and sample
provenance. No network connection is
required to open the resulting file.

Dense numeric report data is rounded to eight significant digits, compressed
with gzip, and embedded as base64 in the same HTML file. On opening the report,
the browser expands it locally with the standard Compression Streams API; no
data is uploaded and no server is needed. This requires a current Chrome,
Firefox, or Chromium-based Edge browser. The viewer reports a clear error when
the required `DecompressionStream` API is unavailable.

For an ordinary `nec2c-sweep-result`, supply the radiation grid explicitly:

```racket
(define sweep (nec2c-vswr-sweep 120 180 #:steps 121))
(define pattern
  (nec2c-radiation-grid #:frequency 150 #:theta-step 3 #:phi-step 3))

(write-nec2c-html-report
 sweep "scratch/yagi-report.html"
 #:pattern pattern)
```

A `nec2c-gain-sweep-result` already retains a complete grid at every swept
frequency, so `#:pattern` may be omitted. `#:frequency` then selects the
nearest retained grid and defaults to the model frequency. The geometry comes
from the current Antenna Turtle wire model, so write the report before resetting
or replacing that model. Unlike the solid/OpenEMS writer, NEC2C reports do not
require retained solver artifacts or the optional Manifold package.

### `(nec2c-gain-sweep start stop ...)`

```racket
(nec2c-gain-sweep
 start-mhz stop-mhz
 #:steps [count #f]       ; or #:step MHz
 #:theta-step [degrees 5]
 #:phi-step [degrees 5]
 common-keywords ...)
```

Runs one inclusive multi-frequency NEC2C analysis and returns a
`nec2c-gain-sweep-result`. Any number of simultaneous feeds may contribute to
the combined phased radiation pattern. Each `nec2c-gain-sweep-sample` retains
all active-feed measurements, the complete `nec2c-pattern-grid`, maximum gain
and its `(azimuth elevation)` direction, maximum horizon gain, and both gains
after reference-impedance mismatch loss.

For one feed, realized values use `10 log10(1 - |Gamma|^2)` relative to
`model-impedance`. For multiple feeds, the mismatch efficiency is total
accepted source power divided by total incident power-wave power across all
feeds. The sample's legacy singular feedpoint, reflection, return-loss, and
VSWR fields describe the worst-matched active feed; `active-feeds` retains the
individual values. Consequently easy optimizer `return-loss` requirements are
conservative for arrays without requiring extra source-code machinery.

```racket
(define performance
  (nec2c-gain-sweep 300 2000 #:steps 101
                    #:theta-step 5 #:phi-step 5))

(show-gain-sweep performance)
(show-radiation-pattern-opengl
 (radiation-pattern-at-frequency performance 1660))
```

The result also implements the ordinary network measurement interface, so
`impedance-at`, `s11-db-at`, `return-loss-at`, `vswr-at`, and all four network
plots can consume it directly. Select a `#:port` when the result has multiple
feeds. Scalar gain queries optionally interpolate in linear power:

```racket
(maximum-gain-at-frequency result frequency
                           #:interpolate? [boolean #t])
(realized-maximum-gain-at-frequency result frequency
                                    #:interpolate? [boolean #t])
(horizon-gain-at-frequency result frequency
                           #:interpolate? [boolean #t])
(realized-horizon-gain-at-frequency result frequency
                                    #:interpolate? [boolean #t])
(maximum-gain-direction-at-frequency result frequency)
(radiation-pattern-at-frequency result frequency)

;; Idiomatic queries interpolate scalar values by default:
(maximum-gain-at-frequency performance 906)
(realized-maximum-gain-at-frequency performance 906)
(horizon-gain-at-frequency performance 906)
(realized-horizon-gain-at-frequency performance 906)
(maximum-gain-direction-at-frequency performance 906)
(radiation-pattern-at-frequency performance 906)
```

Directions and complete patterns require an exact sampled frequency because
interpolating across a lobe switch would be misleading. Runtime and output
size grow with frequency count times theta count times phi count; use a coarse
5- or 10-degree grid to discover interesting modes, then inspect selected
frequencies with a finer grid.

### Plotting

These operations explicitly open Racket Plot windows. The four network plots
accept either a `nec2c-sweep-result` or an `openems-sweep-result`:

```racket
(show-vswr-sweep sweep [#:max-vswr #f]
                 [#:combine #f] [#:legend? #f])
(show-return-loss-sweep sweep [#:floor-db #f]
                        [#:combine #f] [#:legend? #f])
(show-gain-sweep gain-sweep [#:legend? #f])
(show-gain-and-match-sweep gain-sweep [#:legend? #f]) ; alias
(show-impedance-sweep sweep [#:legend? #f])
(show-smith-chart sweep [#:markers? #t] [#:theme 'light]
                  [#:combine #f] [#:legend? #f])
(show-radiation-cut pattern-or-grid
                    [#:cut 'azimuth]
                    [#:azimuth 0]
                    [#:elevation 0]
                    [#:component 'total]
                    [#:floor-db -40]
                    [#:normalize? #t]
                    [#:legend? #f])
(show-radiation-cut-comparison
 (list (radiation-case title grid) ...)
 [#:cut 'elevation]
 [#:azimuth 0]
 [#:elevation 0]
 [#:component 'total]
 [#:floor-db -40]
 [#:scale 'relative]
 [#:legend? #t])
(show-radiation-pattern-3d grid
                           [#:component 'total]
                           [#:floor-db -40]
                           [#:normalize? #t]
                           [#:mesh-step 5]
                           [#:aspect-ratio 1]
                           [#:legend? #f])
(show-radiation-pattern-opengl grid
                               [#:view 'gain]
                               [#:component 'total]
                               [#:floor-db -40]
                               [#:normalize? #t]
                               [#:scale 'arrl]
                               [#:palette 'magma]
                               [#:color-step #f]
                               [#:mesh-step 2]
                               [#:axes? #t]
                               [#:antenna? #t]
                               [#:width 1000]
                               [#:height 760])
(show-near-field result
                 #:view view
                 [#:section 0]
                 [#:antenna? #t]
                 [#:width 1180]
                 [#:height 780])
(show-radiation-palette-lab grid
                            [#:component 'total]
                            [#:floor-db -40]
                            [#:normalize? #t]
                            [#:scale 'arrl]
                            [#:palette 'magma]
                            [#:mesh-step 2]
                            [#:axes? #t]
                            [#:antenna? #t]
                            [#:spherical-grid? #f]
                            [#:width 1240]
                            [#:height 800])
(show-radiation-comparison
 (list (radiation-case title grid) ...)
 [#:component 'total]
 [#:floor-db -40]
 [#:scale 'arrl]
 [#:palette 'magma]
 [#:color-step #f]
 [#:difference? #f]
 [#:difference-range-db 'auto]
 [#:mesh-step 2]
 [#:aspect-ratio 16/9]
 [#:width 1400])

(visualization-handle? value)
(visualization-update! handle replacement)
(visualization-restage! handle)
(visualization-show! handle)
(visualization-close! handle)
(visualization-open? handle)
```

Plots whose horizontal axis is frequency in MHz include a non-scaling,
background overlay of intersecting United States amateur allocations from
2200 meters through 3 centimeters. This includes the network and S-parameter
sweep viewers, but not the Smith chart, whose axes are normalized reflection
coordinates.

Components are `'total`, `'vertical`, or `'horizontal`. The corresponding
headless renderer constructors—`vswr-sweep-renderers`,
`return-loss-sweep-renderers`, `gain-sweep-renderers`,
`impedance-sweep-renderers`,
`smith-chart-renderers`,
`show-radiation-cut` accepts either a one-dimensional pattern from
`nec2c-azimuth-pattern`/`nec2c-elevation-pattern` or a full
`nec2c-pattern-grid`.  A grid is sliced without another simulator run; its
default is the conventional azimuth cut at 0 degrees elevation.  Select an
elevation cut with `#:cut 'elevation` and set its bearing with `#:azimuth`.

`radiation-cut-renderers`,
`radiation-cut-comparison-renderers`, and
`radiation-grid-renderers`—return ordinary Racket Plot renderers for custom
figures or bitmap generation.

Their complete signatures are:

```racket
(vswr-sweep-renderers result #:max-vswr [number-or-#f #f])
(return-loss-sweep-renderers result #:floor-db [negative-number-or-#f #f])
(gain-sweep-renderers gain-sweep)
(impedance-sweep-renderers result)
(smith-chart-renderers result #:markers? [boolean #t]
                       #:theme [(or 'light 'dark) 'light])
(s-parameter-magnitude-renderers multiport-result)
(s-parameter-phase-renderers multiport-result)
(radiation-cut-renderers pattern-or-grid
                         #:cut [cut 'azimuth]
                         #:azimuth [azimuth 0]
                         #:elevation [elevation 0]
                         #:component [component 'total]
                         #:floor-db [dB -40]
                         #:normalize? [boolean #t])
(radiation-grid-renderers grid #:component [component 'total]
                          #:floor-db [dB -40]
                          #:normalize? [boolean #t]
                          #:mesh-step [degrees 5])
```

For example, headless CI can render the same return-loss data without opening
the interactive viewer:

```racket
(require plot/no-gui)
(plot-file (return-loss-sweep-renderers sweep #:floor-db -40)
           "return-loss.png"
           #:x-label "frequency (MHz)" #:y-label "S11 (dB)")
```

The 2-D `show-*` windows preserve Racket Plot's left-drag zoom and left-click
unzoom controls. Right-click or right-drag selects the nearest actual analysis
sample in display coordinates, places a cursor on it, and writes its series
name and precise values in the status pane below the plot. Sweep status text
reports frequency plus VSWR, S11, resistance, or reactance as appropriate.
Radiation-cut status text reports angle and raw component gain in dBi.

The gain sweep overlays maximum gain, mismatch-adjusted realized maximum gain,
realized maximum horizon gain, and the worst active reflection on their common
dB scale. Its data tip also reports maximum-lobe direction, unmatched horizon
gain, and the worst-matched feed's impedance and VSWR. This distinguishes a
well-matched mode from one whose strongest lobe has moved away from the horizon.

For a native NEC2C sweep with simultaneous equal-voltage feeds,
`show-vswr-sweep`, `show-return-loss-sweep`, and `show-smith-chart` accept
`#:combine 'parallel`. The views then show one aggregate trace computed from
the common source voltage divided by the sum of all complex feed currents.
This is the same coupling-aware calculation used by
`(impedance-at sweep frequency #:combine 'parallel)`.

`show-smith-chart` uses the sweep's reference impedance and plots
`(Z - Z0) / (Z + Z0)` on a fixed, equal-scale unit circle. Its dense normalized
impedance grid distinguishes major and minor divisions with different line
weights and includes dashed 1.5:1 and 2.0:1 VSWR circles. Each feed is a
separate solid-colored line. With `#:markers? #t`, a right-pointing triangle
marks the first frequency, a filled circle marks the last, and an open circle
marks the minimum-VSWR sample. Values outside the passive unit circle are
clipped. `#:theme` accepts `'light` (the default) or `'dark`. Smith-chart data
tips report frequency, complex impedance, S11, and VSWR without drawing the
Cartesian viewer's vertical cursor rule. Its legend is anchored outside the
chart at the upper-left, so a sufficiently wide window keeps it entirely in
the chart's unused side margin. Smith-chart data tips use a compact two-line
layout so Plot's square overlay boundary is unlikely to clip them.

The OpenGL viewers return an opaque `visualization-handle`. Save it to
replace a live view without closing its window:

```racket
(define view
  (show-radiation-pattern-opengl initial-grid #:palette 'inferno))

;; Camera orientation, zoom, window size, and presentation options survive.
(visualization-update! view revised-grid)
```

For a comparison handle, the replacement is another list of
`radiation-case` values. It must contain exactly the same number of cases as
the original call. Titles, grids, tile peak labels, drag proxies, shared
radius, and the shared legend are all replaced in place; changing the tile
count requires closing and opening a new comparison. A single-pattern update
also snapshots the current Antenna Turtle geometry for its antenna inset.
Surface construction occurs in the calling thread and the finished scene swap
is queued to the GUI, so NEC2C analysis remains explicit and under programmer
control. `visualization-close!` hides the window, which may be reopened with
`visualization-show!`; `visualization-open?` reports its current visibility.
`visualization-restage!` is available for a radiation-pattern OpenGL handle:
it hides that window and creates a fresh Pict3D frame and OpenGL context from
the most recently displayed grid, returning a replacement handle. This is a
recovery path for a failed driver/context, not an in-place repair, so retain
the returned handle:

```racket
(set! view (visualization-restage! view))
```

The Plot and Plot3D operations do not yet return these handles.

The Plot3D viewer uses equal symmetric X/Y/Z bounds and a proportional
orthographic projection. During rotation it dynamically adjusts the plot-area
shape so that one horizontal screen unit remains the same size as one vertical
screen unit. This preserves the physical proportions of the radiation surface
instead of stretching every rotated bounding box to fill the window.
`#:aspect-ratio` is an additional width-to-height multiplier; leave it at `1`
for an undistorted view. For example, `4/3` intentionally makes the view 33%
wider than its physically proportional projection.

`show-radiation-pattern-3d` and the headless `radiation-grid-renderers`
constructor deliberately use one steel-blue surface. Its geometry is
precomputed once, making it the portable and responsive Plot3D baseline.

`show-radiation-pattern-opengl` uses Pict3D's OpenGL renderer. Its additive
`#:view` selector defaults to `'gain`, preserving the established viewer and
all of its options. `#:view 'polarization` opens the native polarization
workbench with signed-circularity and axial-ratio surfaces, exact inspection,
and optional animated ellipse glyphs. Gain styling options remain accepted for
source compatibility, but the polarization view uses its approved ARRL radius
and polarization colors.

The ordinary gain view uploads and freezes a triangle mesh with smoothly
interpolated per-vertex colors, then
moves only the camera during interaction. Drag to orbit and use the mouse
wheel to zoom. The camera orbits the center of the radiation surface's 3-D
bounds rather than the RF origin, allowing asymmetric patterns to use the
viewport efficiently. `#:palette` selects the surface and legend color ramp:
`'magma` (the default, with `'sdr` as its alias) provides a dark
navy/purple/magenta/orange SDR-style ramp. `'mmana` follows the conventional
antenna-plot progression from deep blue through cyan, green, yellow, red, and
magenta, with its own strongly curved distribution near the peak. All other ramps use common stops at -30,
-25, -19, -15, -11, -7, -3, -1, and 0 dB, preserving fine main-lobe detail
while bringing midtones into ordinary sidelobe ranges. `'inferno`,
`'viridis`, and `'grayscale` are also available. Every palette covers 0
through -30 dB, independently of the radial geometry selected by `#:scale`.
The legend's right side shows those relative values. Its left side adds each
relative value to the selected component's measured peak and labels the result
in dBi, allowing colors to be read either relative to the main lobe or as
absolute gain.

`show-radiation-palette-lab` is an experimental companion to the normal
OpenGL viewer. It offers every named color ramp in a drop-down and gives each
interior ramp color a 0.1 dB position slider. Sliders cannot cross their
neighbors; the first and last colors remain anchored at -30 and 0 dB so the
legend always covers the same range. `RESET RAMP` restores the named ramp and
`COPY STOPS` copies the resulting association list for use in a source-level
palette definition. The display waits until the sliders have been idle for
half a second before rebuilding the display mesh. Mesh construction runs in a
worker thread, and a completed surface is discarded if a newer slider change
has superseded it, so tuning the controls remains responsive. This workbench
changes presentation only and deliberately does not modify the production
ramp definitions.

Enable `#:spherical-grid? #t`, or its checkbox, to draw a sparse
latitude/longitude net just above the radiation surface. The net follows the
pattern radius instead of drawing a reference sphere, adding depth and angular
cues without suggesting that the surface is spherical. The laboratory returns
the same kind of `visualization-handle` as the ordinary OpenGL viewer.

By default, colors vary smoothly between mesh vertices. Set `#:color-step` to
a positive number of decibels, such as `3`, to use hard gain bands instead.
Each display triangle receives the palette color for the band containing its
average relative gain, and the legend uses the same quantization. Band edges
therefore follow the display mesh; request smaller NEC2C theta/phi steps when a
finer contour is desired. This changes presentation only, not radial geometry
or the returned samples.

Its default `#:scale 'arrl` applies the traditional ARRL modified-log radial
mapping. For attenuation `A` dB below the peak, normalized radius is
`0.89^(A/2)`: -3 dB is therefore about 0.84 radius and -23.1 dB about 0.26.
The mapping continues toward the conventional -100 dB chart center and does
not use `#:floor-db`. Select `#:scale 'db` for the earlier behavior, which maps
decibels linearly from `#:floor-db` at the center to 0 dB at the outer radius.
Surface colors continue to encode actual relative gain under either geometry
scale.
When a grounded result ends at theta 90 degrees, both 3-D viewers close the
horizon ring with a triangulated bottom cap. The cap is display geometry only;
it does not invent below-ground radiation samples.
By default, a separate lower-left orientation inset displays red X, blue Y,
and green Z arrows. Because it is drawn in screen space rather than inserted
into the radiation scene, the surface cannot occlude it and depth clipping
cannot make an axis flicker. An axis aimed almost directly at the camera is
shown as a labeled bullseye. Pass `#:axes? #f` to hide the inset.

A neighboring antenna inset projects the current Antenna Turtle wire model
using the same camera orientation. It is independently scaled around the
geometry's bounding sphere, so the complete antenna remains visible while the
view rotates; feed locations are marked in red. Pass `#:antenna? #f` to hide
this inset. The inset snapshots the current model when the viewer is opened.

`show-radiation-comparison` displays one through nine named radiation grids in
a fixed tiled window. Construct each entry with `(radiation-case title grid)`,
where `title` is a string. Dragging any tile or using its mouse wheel changes
the orbit or zoom of every tile; clicking without dragging has no other
effect. The viewer deliberately uses one orientation inset and no antenna
insets. While the mouse button is held, each surface is replaced by a coarse
wireframe sampled from the same result and projected with Racket's ordinary
2-D canvas drawing. Far-side lines remain visible, and no OpenGL work is
queued during the drag. Releasing the button restores all full-resolution
colored surfaces at the final orientation. This keeps a large comparison
responsive without changing the analyzed data or resting view.

Pass `#:view 'polarization` to retain the synchronized tiled geometry while
coloring every surface with the signed-circularity polarization ramp used by
`show-radiation-pattern-opengl`. The default is `#:view 'gain`. Polarization
comparison always uses total-gain ARRL geometry; gain-only component, scale,
palette, and color-step styling remains accepted for source compatibility but
does not affect the polarization view. The comparison is color-only and does
not include glyphs, animation, or workbench controls. Because polarization
difference semantics are not defined, `#:difference?` must be `#f` in this
view.

In the ordinary comparison mode, the comparison is absolute, not merely
stylistic: all surfaces share the largest selected-component peak as their
0 dB color and radial reference, and all cameras share the same world-space
radius. A lower-gain antenna therefore appears both smaller and lower on the
common color scale. Each tile title reports its own peak in dBi, while one
compact horizontal legend reports the shared reference. Its tick density
adapts to the available width.
`#:aspect-ratio` is the requested width/height of the window; `#:width`
selects the width and the height is derived from both values. The viewer picks
a row/column arrangement once when it opens, favoring nearly square tiles and
few empty cells. Resizing does not rearrange the cases.

For example:

```racket
(show-radiation-comparison
 (list (radiation-case "Dipole" dipole-grid)
       (radiation-case "Yagi" yagi-grid)
       (radiation-case "Franklin" franklin-grid))
 #:aspect-ratio 16/9
 #:palette 'inferno)
```

Pass `#:difference? #t` (or the explicit synonym `#:difference? 'color`) to
treat the first case as the reference. The first tile keeps its ordinary
absolute-gain rendering. Every subsequent tile uses the reference surface
geometry and colors each direction by its signed absolute-gain change,
`candidate dBi - reference dBi`. Blue indicates lower gain, gray no change,
and red higher gain.

Pass `#:difference? 'surface` for a geometric difference pattern. Candidate
and reference gains at each sampled angle are converted to radii with the
selected `#:scale` and shared reference peak, then subtracted. The absolute
radial difference forms the new surface while the same blue/gray/red color
retains its sign. Exact agreement therefore collapses to the origin instead
of reproducing the reference shape. This is subtraction of the displayed
radial surfaces; the color remains the absolute-gain difference in dB.

Both modes use one shared symmetric difference legend. It defaults to
`#:difference-range-db 'auto`: its endpoints are the largest absolute
difference within 30 dB of the reference peak, with a 0.1 dB minimum that
avoids magnifying numerical noise. Pass a positive number for a fixed range.
Difference rendering deliberately requires identical theta and phi sample
grids and at least two cases.

```racket
(show-radiation-comparison
 (list (radiation-case "reference" reference-grid)
       (radiation-case "loaded" loaded-grid))
 #:difference? 'surface)
```

In color mode an identical candidate appears uniformly gray. In surface mode
it collapses to the origin. Both are exact zero-difference results rather than
a missing color range.

`#:mesh-step` controls only the displayed surface mesh, in degrees. Plot3D
defaults to 5 degrees; OpenGL defaults to 2 degrees and uses every available
sample when the analysis grid is coarser. Neither viewer alters or discards
samples in the returned `nec2c-pattern-grid` data object.

VSWR plots are uncapped by default, allowing Plot to choose an axis that
contains every finite sample. Pass a positive `#:max-vswr` greater than one
when a manual ceiling is useful. Samples with mathematically infinite VSWR
create a break in an uncapped curve; specifying a ceiling displays them at the
ceiling instead.

Return-loss plots use the analyzer-style negative
`20 log10(|reflection coefficient|)` display, so a good match appears as a
downward dip, and include a -10 dB reference line. The returned data object
still retains conventional positive return loss. An exact match creates a
break in an uncapped curve; pass a negative `#:floor-db` to draw it at a
chosen finite floor instead.

### Run metadata, errors, and parsing

Every top-level result contains `nec2c-run-info`, including executable,
version, elapsed milliseconds, exit status, captured standard output/error,
and `nec2c-artifacts`. Retained artifact paths are useful for reproducing or
diagnosing a run.

Runner failures use `exn:fail:nec2c`; its `run-info` field is available when a
process was started. `parse-nec2c-output` accepts an input port, report string,
or path value and returns a `parsed-nec2c-report`. The parser structures retain
raw NEC coordinates and tags and are primarily useful for fixtures and
external tooling.

## 16. Public Data Structures and Low-Level Parsing

All public structures below are transparent. Each declaration exports its
constructor, `STRUCT?` predicate, and one `STRUCT-FIELD` accessor per field in
the order shown. For example, `(openems-run-info-artifacts run)` reads the
`artifacts` field from an `openems-run-info`. This convention documents the
large accessor surface without requiring callers to memorize a separate name
list.

`wire-edge-material` returns the conductor material captured by an edge, and
`wire-edge-conductivity` returns its finite conductivity or `#f` for PEC.
`wire-edge-coating` returns `#f` for a bare `wire-edge` or its captured
`wire-coating-spec` for a coated edge. Material and coating metadata are
associated with the edge without changing the historical five-field
transparent structure or its constructor signature shown below.

### Core and solid-scene structures

```racket
(point3 x y z)
(vertex id point)
(feed-spec location name amplitude phase)
(ground-spec kind relative-permittivity conductivity)
(wire-coating-spec material outside-diameter)
(wire-edge id start end diameter feed-info)
(antenna-model vertices edges)

(material-loss kind value reference-frequency)
(broadband-loss-range lower-frequency upper-frequency
                      reference-frequency model-factor)
(relaxation-pole delta-epsilon relaxation-time)
(em-material name kind relative-permittivity relative-permeability
             electric-conductivity magnetic-conductivity thickness loss-spec)

(solid-body name material solid priority coordinates placement-transform
            metal-thickness form material-source)
(planar-sheet name material points normal priority placement-transform
              mesh-edges thickness polygons boundaries trace-width)
(lumped-port name impedance center direction transverse-u transverse-v
             gap width depth priority placement-transform)
(lumped-component name resistance inductance capacitance topology caps
                  center direction transverse-u transverse-v
                  gap width depth priority placement-transform)
(solid-scene bodies sheets ports components)
(mesh-constraint kind point plane normal)
(simulation-profile name frequency-steps cells-per-wavelength
                    minimum-dielectric-cells minimum-trace-cells
                    metal-edge-resolution mesh-grading padding-wavelengths
                    maximum-timesteps end-criteria wire-segments
                    minimum-wire-cells wire-halo-radii)
```

`antenna-model` and `solid-scene` additionally export field mutators because
they are mutable. `openems-artifacts` below also exports mutators, and
`nec2c-pattern-sample` exports `set-nec2c-pattern-sample-direction!`. These are
intended for backends and tooling; ordinary models should use the DSL and
lifecycle calls.

```racket
(define substrate
  (first (model-bodies)))
(printf "~a uses epsilon-r ~a\n"
        (solid-body-name substrate)
        (em-material-relative-permittivity
         (solid-body-material substrate)))
```

### NEC2C result structures

```racket
(nec2c-artifacts model-path input-path output-path temporary? available?)
(nec2c-run-info executable version elapsed-ms exit-code stdout stderr artifacts)
(nec2c-feedpoint-sample feed-name frequency-mhz wire-id segment
                        voltage current impedance admittance input-power)
(nec2c-impedance-result run samples)
(nec2c-sweep-sample feedpoint reflection-coefficient return-loss-db vswr)
(nec2c-sweep-frequency frequency-mhz feed-samples)
(nec2c-sweep-result run reference-impedance frequencies)
(nec2c-pattern-sample frequency-mhz theta-deg phi-deg elevation-deg azimuth-deg
                      vertical-gain-db horizontal-gain-db total-gain-db
                      axial-ratio tilt-deg polarization-sense e-theta e-phi
                      [direction #f])
(nec2c-pattern run kind fixed-angle samples)
(nec2c-pattern-grid run theta-values phi-values samples [diagnostics #:auto])
(nec2c-segment-sample frequency-mhz wire-id segment current charge-density)
(nec2c-power-budget frequency-mhz input-power radiated-power structure-loss
                     network-loss efficiency-percent)
(nec2c-diagnostics frequency-mhz segments power-budget
                    [feedpoints #:auto]
                    [surface-currents #:auto]
                    [volume-currents #:auto])
(power-metrics backend frequency-mhz excitation
               incident-power-w reflected-power-w accepted-power-w
               air-radiated-power-w delivered-power-w
               structure-loss-w network-loss-w dielectric-loss-w lumped-loss-w
               residual-loss-w residual-label
               radiation-efficiency mismatch-efficiency realized-efficiency
               gain-integral-sr sampled-solid-angle-sr angular-resolution-deg
               notes)
(nec2c-active-feed feedpoint reflection-coefficient return-loss-db vswr
                   incident-power)
(nec2c-gain-sweep-sample frequency-mhz feedpoint reflection-coefficient
                         return-loss-db vswr pattern maximum-gain-db
                         realized-maximum-gain-db maximum-gain-direction
                         horizon-gain-db realized-horizon-gain-db
                         [active-feeds #:auto]
                         [mismatch-efficiency #:auto])
(nec2c-gain-sweep-result run reference-impedance samples)
```

The raw parser uses:

```racket
(parsed-nec2c-feed frequency-mhz tag segment voltage current
                   impedance admittance input-power)
(parsed-nec2c-pattern frequency-mhz theta-deg phi-deg
                     vertical-gain-db horizontal-gain-db total-gain-db
                     axial-ratio tilt-deg polarization-sense e-theta e-phi)
(parsed-nec2c-segment-current frequency-mhz segment tag x-wavelengths
                               y-wavelengths z-wavelengths length-wavelengths current)
(parsed-nec2c-segment-charge frequency-mhz segment tag x-wavelengths
                              y-wavelengths z-wavelengths length-wavelengths
                              charge-density)
(parsed-nec2c-power-budget frequency-mhz input-power radiated-power
                            structure-loss network-loss efficiency-percent)
(parsed-nec2c-report feeds patterns [currents #:auto] [charges #:auto]
                      [power-budgets #:auto])
(parse-nec2c-output input-port-or-string-or-path)
```

```racket
(define parsed (parse-nec2c-output "fixture.out"))
(map parsed-nec2c-feed-impedance (parsed-nec2c-report-feeds parsed))
```

`exn:fail:nec2c` adds the field `run-info` to ordinary `exn:fail` fields.
`nec2c-sweep->network-sweep` and `nec2c-gain-sweep->network-sweep` each accept
their corresponding result and return the solver-neutral sweep used by plots
and measurement accessors.

### OpenEMS result structures

```racket
(openems-artifacts directory driver-path simulation-directory manifest-path
                   temporary? available?)
(openems-run-info octave-executable elapsed-ms exit-code stdout stderr
                  artifacts manifest)
(openems-port-sample frequency-mhz reflection-coefficient impedance s11-db)
(openems-sweep-result run port-name reference-impedance samples)
(openems-result-port name reference-impedance)
(openems-s-parameter-sample frequency-mhz output-port input-port value db)
(openems-multiport-result run ports s-parameters input-samples)
(openems-source-result run source-name)
(openems-dry-run run line-counts cell-count minimum-spacing-m
                 estimated-memory-low-bytes estimated-memory-high-bytes
                 warnings)
(openems-power-budget run frequency-mhz excitation-port
                      incident-power-w reflected-power-w accepted-power-w
                      delivered-power-w radiated-power-w dielectric-power-w
                      lumped-power-w conductor-and-unaccounted-power-w)
```

`exn:fail:openems` adds a `run-info` field. `openems-sweep->network-sweep`
accepts either OpenEMS result type. The CSV parsers are deliberately low-level:

```racket
(parse-openems-port-results csv-path)
(parse-openems-s-parameter-results csv-path port-name-list)
(parse-openems-nf2ff-results csv-path frequency-mhz directivity-linear
                             radiated-power-w inverse-transform run-metadata)
```

The first two are useful for external tooling; the NF2FF parser normally
receives its transform and metadata from `openems-radiation-grid`.

```racket
(define samples (parse-openems-port-results "simulation/port-results.csv"))
(openems-port-sample-impedance (first samples))
```

`radiation-case` has fields `title` and `grid` and is used only by the
comparison viewer. A `visualization-handle` is intentionally opaque; use
`visualization-handle?`, `visualization-update!`, `visualization-show!`,
`visualization-close!`, and `visualization-open?` rather than inspecting it.

## 17. Model Shaker Robustness Audits

Model Shaker repeatedly perturbs the current completed model to reveal
sensitivity to plausible construction error and NEC2C segmentation. It does
not optimize, rank, or repair the design.

```racket
(define audit
  (model-shake
   'nec2c
   #:frequency 915
   #:degree 0.01
   #:segment-count-range '(1.0 2.0)
   #:variants 24
   #:seed 1729))

(model-shake-report audit)
(show-model-shake audit #:metric 'realized-gain)
(show-model-shake-comparison audit)
```

`model-shake` is the concise form. If `#:measure` is supplied, its value is a
measurement expression evaluated separately while each baseline or shaken
scene is installed. The expression need not be wrapped in a procedure:

```racket
(define audit
  (model-shake
   'nec2c
   #:variants 12
   #:measure
   (let ([sweep (nec2c-vswr-sweep 800 1000)])
     (measurements
      (metric 'return-loss-at-915 (return-loss-at sweep 915) #:units 'dB)
      (attachment 'sweep sweep)))))
```

Use `run-model-shake` when the measurement needs the transparent variant
descriptor or when constructing higher-level audit tools. It accepts a
one-argument callback instead of a measurement expression.

The authored scene is captured once and restored exactly after every attempt.
Each eligible straight wire receives independent endpoint displacement and a
provenance-linked displaced midpoint. `without-shaking` protects a rigid wire
fixture. Ground contacts, differential port edges, feed identity, inline
lumped elements, transmission lines, two-port networks, and coax declarations
remain attached to the corresponding variant geometry.

`#:variants` counts successful shaken results; the unshaken baseline is an
additional trial. `#:attempt-limit` bounds retries after invalid geometry,
export failure, or solver failure. `#:silent? #t` suppresses progress and
`#:color?` accepts `#t`, `#f`, or `'auto`.

When `#:seed` is omitted, Model Shaker generates one and prints it before the
first simulation. The same value is retained in `model-shake-audit-seed` and
the report header; pass it back as `#:seed` to replay the exact perturbation
plans. An explicit seed remains the right choice when comparing two models
under identical randomized conditions.

### Custom measurements

At the expert layer, supply a one-argument procedure to `run-model-shake` when
the measurement needs the installed `model-shake-variant`. Ordinary model and
simulator functions see that exact variant. Return the same open-ended
`measurements` value used by the optimizer:

```racket
(define audit
  (run-model-shake
   'nec2c
   #:variants 12
   #:measure
   (lambda (variant)
     (define sweep (nec2c-vswr-sweep 800 1000))
     (measurements
      (metric 'installed-wire-parts (length (model-edges)))
      (attachment 'sweep sweep)
      (attachment 'variant variant)))))
```

Metric names are unrestricted. Attach full solver results, sweeps, artifacts,
or investigation-specific values instead of squeezing them into scalar
metrics. The report summarizes all available numeric metrics without a shaker
catalog.

There is deliberately no `#:frequencies` shortcut yet. A multifrequency or
band robustness experiment should use one custom callback and retain its
sweep as an attachment. This keeps the frequency aggregation rule explicit
until a generally useful band-result convention emerges.

Plot ranges for standard metrics are stable and expand when necessary.
`#:y-range 'tight` restores data-fitted bounds, while a two-number list sets an
explicit range:

```racket
(show-model-shake audit #:metric 'return-loss #:y-range '(0 20))
```

`show-model-shake-comparison` overlays every numeric measurement in one
overview. Each metric uses a distinct color family; its filled point at variant
zero and matching dotted rule show the baseline, while smaller filled points
show shaken variants. The shared Y axis fits the observed values with a small
margin and remains fixed while series are toggled. Every metric row in the
legend has a checkbox. `Y min` and `Y max` accept explicit numeric bounds;
`Apply` redraws with those bounds, while `Fit visible` deliberately refits the
axis to only the currently selected measurements.
Restrict the initial view with
`#:metrics '(gain return-loss front-to-back)`, or use the same `#:y-range`
options as the single-metric plot.

## 18. Command-Line and Build API

### Command line

```text
raco antenna-turtle build [options] model.rkt
```

Options:

```text
--nec2c
--mmana
--matlab, --matlab-loft
--matlab-ribbon
--all
--view
-o directory, --output-dir directory
```

With no format switches, the formats are `nec2c`, `mmana`, and `matlab`.

### `(build-model source-path ...+)`

Import separately:

```racket
(require antenna-turtle/build)
```

Signature:

```racket
(build-model source-path
             #:output-directory [directory #f]
             #:formats [formats default-build-formats]
             #:view? [view? #f])
```

- Evaluates the model module, which constructs and validates the shared model.
- Default output directory: the source file's directory.
- Default formats: `'(nec2c mmana matlab)`.
- Supported symbols: `nec2c`, `mmana`, `matlab`, `matlab-ribbon`.
- Returns generated paths in requested-format order.
- Creates the output directory when necessary.
- Opens the completed model in the Plot3D viewer when `view?` is true.

Exported constants:

```racket
default-build-formats
supported-build-formats
```

When both MATLAB formats are requested, loft receives `<stem>.m` and ribbon
receives `<stem>-ribbon.m`.

## 19. Common Lisp LOOP

The imported package supports clauses such as `repeat`, `for`, `in`, `from`,
`while`, `until`, `collect`, `sum`, `initially`, and `finally`. Examples:

```racket
(loop repeat 4
      do (forward 1)
         (turn left 90))

(loop for (role position length) in element-layout
      do (element role position length))
```

Racket's native iteration forms remain available and are preferable when their
semantics are clearer for a particular model.

## 20. Geometry Semantics

- Every wire-on nonzero movement creates one DSL edge.
- Geometry survives `pop` and `from-here`.
- Vertices merge only when all coordinates compare equal with numeric `=`.
- Crossing wire interiors do not connect automatically.
- `move-nearest` is the explicit tool for robust loop closure.
- Centerline wires and ordinary OpenEMS wire capsules are PEC. Physical sheets
  and rectilinear body boundaries may instead use finite-conductivity
  materials such as copper or aluminum.
- Ground and height assumptions are deferred to target simulators.

## 21. Live Geometry Stream

The live geometry stream is a read-only TCP/NDJSON feed for a passive viewer
process. A `#lang antenna-turtle` model starts it automatically. All socket work
runs behind a bounded queue; model construction continues if the viewer is
absent, slow, or disconnected. On connection or reconnection, the producer
sends an authoritative full snapshot before live incremental events.

```racket
(geometry-stream-start! [host "127.0.0.1"]
                        [port 47177]
                        #:queue-limit [queue-limit 64]
                        #:retry-seconds [retry-seconds 1.0])
(geometry-stream-start-from-environment!)
(geometry-stream-stop!)
(geometry-stream-enabled?)
(geometry-stream-status)
(geometry-stream-send-snapshot!)
```

`geometry-stream-start!` replaces any active stream and returns `void` without
waiting for a receiver. `geometry-stream-stop!` is idempotent.
`geometry-stream-send-snapshot!` requests a new authoritative snapshot and
reports an error if streaming is disabled.

`geometry-stream-start-from-environment!` starts with the default destination
when `ANTENNA_TURTLE_GEOMETRY_STREAM` is unset, returning `#t` when it starts
and `#f` when explicitly disabled. Optional `ANTENNA_TURTLE_GEOMETRY_HOST` and
`ANTENNA_TURTLE_GEOMETRY_PORT` values override the defaults. The `#lang
antenna-turtle` module startup calls this form before user geometry. Values
`0`, `false`, `no`, `off`, and the empty string disable automatic streaming.
Requiring the library from an ordinary Racket module does not invoke the
language startup hook and therefore opens no connection by itself.

`geometry-stream-status` returns a hash. While active it contains `enabled`,
`state`, `host`, `port`, `session`, `sequence`, `generation`, `revision`,
`dropped`, and `last_error`. A positive `dropped` count means incremental
records were intentionally discarded to protect the producer; recovery uses
the current full snapshot. When stopped, the result contains `enabled #f` and
`state 'stopped`.

The stable external contract is [protocol version 1](GEOMETRY-STREAM-PROTOCOL.md),
not the producer's private Racket structures. Independent viewer
implementations can consume the files under
`protocol-fixtures/geometry-stream-v1` as newline-delimited JSON conformance
inputs.
