# Antenna Turtle User Manual

## 1. What Antenna Turtle Does

Antenna Turtle is a Racket language for describing wire antennas by moving a
stateful three-dimensional turtle. Wire-on movement creates PEC wire geometry;
wire-off movement only repositions the turtle. Models can be built into:

- NEC/`nec2c` input (`.nec`);
- MMANA-GAL Basic input (`.maa`);
- MATLAB Antenna Toolbox programs (`.m`).

Generated geometry can also be inspected immediately in an interactive 3-D
preview without loading an external simulator.

The language describes geometry, conductor diameter, segmentation guidance,
and feed locations. Ground, material choices other than PEC, source details
beyond the default unit-voltage feed, and most measurement setup remain in the
target simulator.

## 2. Installing on Windows 11

### 2.1 Install Racket

1. Download the Windows installer from the
   [official Racket download page](https://download.racket-lang.org/).
2. Install the full distribution. DrRacket is useful but not required.
3. Open a new PowerShell window and verify the command-line tools:

```powershell
racket --version
raco --help
```

If Windows cannot find either command, add the directory containing
`racket.exe` and `raco.exe` to `PATH`, then open a new PowerShell window. This
is commonly the Racket installation directory selected by the installer.

Racket packages are installed with `raco pkg`; local package directories can
be installed as links, so edits to the source tree take effect without copying
the package. See the official
[Racket package guide](https://docs.racket-lang.org/pkg/getting-started.html).

### 2.2 Copy Antenna Turtle

Copy the complete `antenna-turtle` project directory to the laptop using Git,
a ZIP archive, a network share, or removable storage. The directory is correct
when it contains both `info.rkt` and the inner `antenna-turtle` directory.

For example:

```text
C:\Users\YourName\source\antenna-turtle\
    info.rkt
    README.md
    antenna-turtle\
    docs\
    examples\
```

### 2.3 Install the Language

In PowerShell:

```powershell
cd C:\Users\YourName\source\antenna-turtle
raco pkg install --auto --link .
```

The first installation may download the `k-infix` package and the pinned
Common Lisp `LOOP` package, so an Internet connection is useful. Verify the
language and build command:

```powershell
racket .\examples\dipole.rkt
raco antenna-turtle --help
```

Manifold is optional. If its Racket package or native library is unavailable,
Antenna Turtle prints a warning and loads the wire-modeling language with the
NEC2C, MMANA, and MATLAB file exporters; solid-modeling and OpenEMS names are
not exported. This permits a minimal Windows installation to work without a
native Manifold build.

After Manifold has been installed or repaired, enable the full language by
recompiling Antenna Turtle:

```powershell
raco pkg install --auto --name racket-manifold https://github.com/N5HXR/racket-manifold.git
raco setup antenna-turtle
```

Likewise, rerun `raco setup antenna-turtle` after removing Manifold so
the language is rebuilt in its wire-only configuration.

The first command validates the model and normally prints nothing. The second
should display the `build` command.

If the language works but the `raco` command is not registered, refresh the
linked package:

```powershell
raco setup antenna-turtle
```

For an offline installation where the LOOP dependency is not already cached,
install it while connected and then rerun setup:

```powershell
raco pkg install --auto k-infix
raco planet install jphelps loop.plt 1 25
raco setup antenna-turtle
```

### 2.4 Updating or Removing

After replacing or updating files in a linked source tree:

```powershell
raco setup antenna-turtle
```

To remove the package registration:

```powershell
raco pkg remove antenna-turtle
```

This removes the link from Racket; it does not delete the project directory.

## 3. First Model

Create `dipole.rkt`:

```racket
#lang antenna-turtle

(model title "Center-fed half-wave dipole"
       frequency 14.2
       max-length {wavelength / 100}
       snaplen {wavelength / 1000000}
       wire-diameter {2 * millimeter})

(define total-length half-wave)

;; One wire centered at the origin and directed along local +X.
(with-wire
  (spread forward total-length feed center))
```

The entire `model` form is optional. With no declaration, the title is
`"Turtle Antenna"`, frequency is 14.1 MHz, wire diameter is 1 mm, maximum
segment length is one-twentieth wavelength, and vertex snap length is
one-millionth wavelength. The NEC2C environment defaults to free space with no
height offset. Therefore this is also complete:

```racket
#lang antenna-turtle
(with-wire (move forward 5))
```

Validate it:

```powershell
racket .\dipole.rkt
```

Build the standard outputs:

```powershell
raco antenna-turtle build .\dipole.rkt
```

This writes `dipole.nec`, `dipole.maa`, and loft-based `dipole.m` beside the
source. To keep generated files separate:

```powershell
raco antenna-turtle build .\dipole.rkt --output-dir .\build\dipole
```

### 3.1 Curly infix arithmetic

Antenna Turtle retains Racket's S-expression structure while allowing ordinary
mathematical notation inside curly braces:

```racket
(define circumference {diameter * pi})
(define segment-length {circumference / segments-per-turn})
(define angle {360 / segments-per-turn})

(with-scale {28.5 / 29.0}
  (with-wire
    (move forward segment-length up {pitch / segments-per-turn})
    (turn left angle)))
```

Multiplication and division bind more tightly than addition and subtraction.
Nested braces provide explicit grouping, lexical variables work normally, and
exact inputs remain exact:

```racket
{1 + 2 * 3}       ; 7
{{1 + 2} * 3}     ; 9
{360 / 7}         ; exact 360/7
```

Put spaces around operators. Racket reads `{a+b}` as a single identifier, so
write `{a + b}`. Use `~` when embedding a prefix Racket expression that should
not be interpreted as infix syntax:

```racket
{radius * ~(sin angle)}
```

Curly infix notation is provided by the `#lang antenna-turtle` reader. It is
not enabled in an ordinary `#lang racket` module merely by requiring the API.
Parenthesized prefix expressions remain available everywhere.

## 4. Build Command

With no format switches, `build` produces NEC2C, MMANA, and loft MATLAB files:

```powershell
raco antenna-turtle build model.rkt
```

Select formats explicitly when desired:

```powershell
raco antenna-turtle build model.rkt --nec2c
raco antenna-turtle build model.rkt --mmana
raco antenna-turtle build model.rkt --matlab
raco antenna-turtle build model.rkt --matlab-ribbon
raco antenna-turtle build model.rkt --all --output-dir build
raco antenna-turtle build model.rkt --view
```

`--matlab` and `--matlab-loft` are synonyms. When both MATLAB representations
are requested, the preferred loft output is `<model>.m` and the ribbon output
is `<model>-ribbon.m`. `--view` generates the selected outputs and opens the
completed model in the interactive geometry viewer.

Use quotes around Windows paths containing spaces:

```powershell
raco antenna-turtle build ".\My Antennas\yagi.rkt" `
  --output-dir ".\Simulation Output\yagi"
```

### 4.1 MMANA save-and-regenerate workflow

MMANA builds are designed for an iterative division of responsibility:

1. Build the model to create its `.maa` file.
2. Open it in MMANA-GAL, configure the simulation, and save the file.
3. Edit the turtle program and build it again.
4. Reload the file in MMANA-GAL and rerun the simulation.

When the target does not exist, Antenna Turtle writes the normal free-space
defaults. When an existing target is a recognizable MMANA model, Antenna
Turtle replaces its title, frequency, wires, sources, and loads, then preserves
everything from the global `*** Segmentation ***` section onward. Thus MMANA's
saved ground, height, material, reference-impedance, segmentation, and pattern
settings survive geometry regeneration.

`model-frequency` remains authoritative, because frequency is part of the
antenna program. Loads are currently cleared on every regeneration so stale
wire references cannot survive changed geometry. If an existing file is not
recognizable, the exporter reports an error without modifying it. Updates are
written atomically, and the existing LF or CRLF line-ending style is retained.

### 4.2 Watching geometry build in another process

Antenna Turtle can stream a live, read-only description of the model to a
separate animated viewer. The viewer is passive: it cannot change geometry or
simulation state. A missing, disconnected, or slow viewer does not delay model
construction, including rapid optimizer rebuilds.

The simplest workflow requires no changes to a model file or its environment.
Start the viewer so it is listening, then run the model normally:

```sh
racket my-antenna.rkt
```

The default destination is `127.0.0.1:47177`. Override it when needed:

```sh
ANTENNA_TURTLE_GEOMETRY_HOST=127.0.0.1 \
ANTENNA_TURTLE_GEOMETRY_PORT=47179 \
racket my-antenna.rkt
```

Set `ANTENNA_TURTLE_GEOMETRY_STREAM=0` to disable automatic streaming; `false`,
`no`, `off`, and the empty string are also recognized as disabled values.
Merely installing Antenna Turtle or requiring its library from an ordinary
Racket module opens no connection. `#lang antenna-turtle` startup occurs before
the first model form, so a viewer sees construction from its first turtle
gesture. Resets and optimizer candidates appear as new scene generations.

For protocol debugging, run the deliberately plain receiver in one terminal:

```sh
racket tools/geometry-stream-trace.rkt --port 47179
```

Then run [`examples/geometry-stream-environment-demo.rkt`](../examples/geometry-stream-environment-demo.rkt)
with the environment settings above. The example pauses so the receiver can be
stopped and restarted; reconnection should produce a complete replacement
snapshot of the current model.

Programs that need explicit lifecycle control may instead use
`geometry-stream-start!`, `geometry-stream-stop!`,
`geometry-stream-status`, and `geometry-stream-send-snapshot!`. See the API
guide for those forms. The implementation-neutral wire format is documented in
the [live geometry protocol](GEOMETRY-STREAM-PROTOCOL.md).

## 5. Turtle Model

### 5.1 Coordinates

The initial local frame is right-handed:

- forward/forwards is `+X`;
- back/backward/backwards is `-X`;
- left is `+Y`;
- up is `+Z`.

Every move and turn is relative to the current local frame. Rotations occur in
place and do not translate the turtle.

Several local axes can be combined into one movement:

```racket
(move forward 10 up 1)
```

With the wire on, that expression draws one diagonal wire—not two wires with
a corner between them.

Add `steps` to divide the combined displacement into explicit equal edges:

```racket
(move forward run up rise steps 12)
```

This is useful for grids and warped curves because each step supplies a vertex
for transformation. The count must be an exact positive integer. A segmented
move cannot carry or consume a feed marker; draw and mark the desired feed
segment separately.

For radial curves, `point` can instead emit endpoints relative to a stationary
turtle. The first point establishes a trace anchor; later points connect to it
without moving the turtle itself. One turn of a rising helix can therefore be
written directly in terms of radius:

```racket
(define segments-per-turn 12)
(define angle (/ 360 segments-per-turn))
(define rise-per-segment (/ helix-pitch segments-per-turn))

(point right helix-radius)
(loop repeat segments-per-turn
      do (turn left angle)
         (move up rise-per-segment)
         (point right helix-radius))
```

No circumference, chord-length, or pi calculation is needed. Any number of
direction/distance pairs may be combined in either `move` or `point`. All are
interpreted in the same local frame.

Turns may also be chained, but they are applied sequentially because 3D
rotations do not commute:

```racket
(turn left 90 up 15 roll-right 30)
```

`roll-left` and `roll-right` rotate around local forward. The direction is
named from the turtle's point of view looking forward; roll-left lowers its
local left side.

`here` records the current global `point3`, and `goto` returns directly to a
recorded global coordinate regardless of current local orientation or scale:

```racket
(define anchor (here))
(move forward 10 up 2)
(goto anchor)
```

Wire state still determines whether `goto` merely repositions or draws.

### 5.2 Wire State

Wire-on movement creates a wire segment. Wire-off movement only repositions the
turtle. Prefer the scoped form for drawing:

```racket
(with-wire
  (move forward 1)
  (turn left 90)
  (move forward 1))
```

`with-wire` requires the wire to be off on entry. It restores wire-off even if
the body raises an error, helping reveal accidentally overlapping drawing
scopes.

#### Dielectric Wire Coating

Use `wire-coating` when subsequently drawn metal wire is surrounded by a
uniform dielectric jacket. The wire diameter and coating outside diameter are
separate physical dimensions:

```racket
(define petg
  (dielectric name petg er 3.2
              loss (narrow 0.015 435)))

(wire-diameter (* 2 millimeters))
(wire-coating material petg diameter (* 12 millimeters))
(with-wire
  (forward half-wave))
(wire-coating-off)
```

The setting is persistent and each new edge remembers the coating active when
it was drawn. Changing or clearing the setting later does not change earlier
edges. For a local section, `with-wire-coating` restores the previous setting
even if its body fails:

```racket
(with-wire-coating material petg diameter (* 12 millimeters)
  (with-wire
    (forward half-wave)))
```

This capability targets NEC2C-N5HXR's coated-wire `LD 7` model. Other solver
and geometry exporters reject coated models rather than treating them as bare.
NEC2C normally requires every wire meeting at a junction to have identical
coating. Deliberate research into mixed junctions requires the separate,
persistent execution opt-in `(set-coating-experimental #t)`; restore strict
behavior with `#f`.

#### Point Traces

An explicit `point` sequence is the exception to the usual wire-off geometry
rule. It traces between stationary relative endpoints while ordinary turtle
movement remains non-drawing. `point` is an error while the wire is on. Calling
either `wire-on` or `wire-off` ends any open point trace, so `wire-off` is the
simple low-level way to separate independent paths. A single unconnected point
is discarded, including at normal program termination.

Prefer `with-points` when a path has a natural lexical extent:

```racket
(with-points
  (point right radius)
  (loop repeat segments do
    (turn roll-left angle)
    (point right radius)))
```

It requires wire-off and no active point trace, and discards its final anchor
on normal or exceptional exit. Geometry and other turtle changes survive.

The former `pen-up`, `pen-down`, and `with-pen` names remain compatibility
aliases, but new models should use wire terminology.

### 5.3 Centered Elements

`spread` creates a segment centered at the current point:

```racket
(with-wire
  (spread left (* 1/2 wavelength)))
```

The turtle remains at the center afterward. `spread left` and `spread right`
create the same geometry with reversed segment orientation, which matters for
`'start` and `'end` feeds. A center feed can be attached directly:

```racket
(with-wire (spread left length feed center))
```

To place a named differential port without overlaying a second wire on the
centered conductor, use `spread`'s `port` clause. `anchor` defaults to
`center` and may also be `start` or `end` relative to the full span:

```racket
(with-wire
  (spread forward half-wave
          port (feedpoint gap inch anchor center)))
```

### 5.4 Temporary Coordinate Contexts

`from-here` restores the complete turtle state after its body but retains all
geometry produced inside it:

```racket
(define (element boom-position length driven?)
  (from-here
    (move forward boom-position)
    (with-wire
      (if driven?
          (spread left length feed center)
          (spread left length)))))
```

This is useful for arrays because each element can be positioned relative to a
stable boom origin.

The former name `with-push` remains a compatibility alias.

### 5.5 Bilateral Symmetry

`reflect` executes a construction once and mirrors the wire geometry produced
inside it. Directions are local and select the normal of the reflection plane:

```racket
(reflect up
  (construct-upper-half))
```

Here the original geometry is reflected across the local XY plane through the
turtle's position at entry. `down` is equivalent. Likewise, left/right reflect
local Y and forward/back reflect local X. This remains local-relative after any
prior turtle rotation.

Only geometry is copied: the body and its ordinary Racket side effects execute
once. Wire diameter is retained, feeds are suppressed on the reflected copy,
and geometry in the reflection plane is shared rather than duplicated. The
turtle remains wherever the original body finished.

For rotational repetition around local up, use `radial-repeat`:

```racket
(radial-repeat 42
  (rib))
```

The current heading is used first, every copy starts from the same captured
turtle state, and that state is restored afterward. Feeds and ordinary side
effects in the body are repeated normally. Inside the body,
`radial-iterations` reports the nested repetition context as zero-based
`(index count)` pairs. A nested 2-by-3 repetition therefore reaches values such
as `'((1 2) (2 3))`.

### 5.6 Common Wire Constructions

`cuboid-wire-mesh` constructs a connected grid over all six faces of an
enclosure using cell counts rather than physical spacing:

```racket
(with-conductivity 35000000
  (cuboid-wire-mesh
    size (list (* 52 millimeter) (* 32 millimeter) (* 100 millimeter))
    divisions '(8 6 16)
    anchor top))
```

The size and division triples run in local forward/left/up order. `anchor top`
places the top-face center at the turtle. Its first two division counts must be
even, producing odd numbers of wire planes and therefore a junction exactly at
that attachment point. In general, every axis that an anchor leaves centered
needs an even count; corner axes already lie on boundary planes.

The helper chooses one equal-area diameter for the complete grid and uses the
active wire material or conductivity. It restores the caller's turtle and
diameter settings after construction. Enclosing `with-scale` and `scale-all`
forms apply equally to the enclosure dimensions and this derived diameter.

`circular-wire-mesh` draws the radial ribs and concentric rings used by dish
reflectors, circular ground screens, and similar structures:

```racket
(circular-wire-mesh diameter ribcount ringcount)
(circular-wire-mesh outer-diameter inner-diameter ribcount ringcount)
(circular-shielded-reflector diameter height ribcount ringcount
                             #:wall-ringcount wall-ringcount)
```

The turtle's current location is the center. The mesh lies in its local
forward/left plane, its normal points local up, and the first rib points local
forward. Rings are spaced evenly from the center through `diameter / 2`. Every
rib is segmented at each ring crossing, so crossings are shared model vertices
rather than unrelated wires that merely pass through one another.

The four-argument form leaves a circular opening in the center. Its rings are
spaced evenly in radius from `inner-diameter / 2` through
`outer-diameter / 2`, and every rib begins on the innermost ring. Besides
modeling an actual center opening, this avoids making every rib meet at one
high-degree NEC junction:

```racket
(circular-wire-mesh (* 13 inches) (* 2.17 inches) 18 6)
```

The helper manages its own wire traces and restores the complete turtle state
like `from-here`; call it directly rather than wrapping it in `with-wire`. It
also composes with the surface transformations in the next section. The dish
example reduces to:

```racket
(with-surface (paraboloid focal-length)
  (circular-wire-mesh dish-diameter 42 7))
```

`ribcount` must be an exact integer of at least three. `ringcount` must be a
positive exact integer for a filled mesh and at least two for an annular mesh.
The inner diameter must be positive and smaller than the outer diameter.

`circular-shielded-reflector` draws the filled form of `circular-wire-mesh`
and continues every rib upward by `height` along local up. Horizontal rings
divide that cylindrical wall, including a final ring around its top edge. The
floor's outer ring is reused as the bottom edge, so all crossings are shared
model vertices:

```racket
(circular-shielded-reflector (* 18 inches) (* 4 inches) 18 6
                             #:wall-ringcount 3)
```

`#:wall-ringcount` counts the horizontal rings above the floor, including the
top rim. When omitted, the helper selects enough evenly spaced wall rings to
approximate the radial spacing between the floor rings. This keeps the simple
four-argument form useful as the wall height changes while still allowing
explicit control of wall density.

### 5.7 Warped Surfaces

`with-surface` lets the turtle draw an ordinary flat parameter-space mesh and
projects each emitted vertex straight up onto a height field. For a centered
parabolic reflector:

```racket
(define focal-length (* 30 centimeters))

(define (dish-height x y)
  (/ (+ (* x x) (* y y)) (* 4 focal-length)))

(with-surface dish-height
  (flat-circular-dish-grid))
```

The standard paraboloid constructor removes the formula boilerplate:

```racket
(with-surface (paraboloid focal-length)
  (flat-circular-dish-grid))
```

Other standard mappings are available:

```racket
;; X is circumferential arc length; Y is the cylinder axis.
(with-warp (cylinder radius)
  (cylindrical-grid))

;; Both are vertex-anchored at the current turtle position.
(with-surface (dome radius)
  (flat-circular-grid))

(with-surface (bowl radius)
  (flat-circular-grid))

;; X spans the supports; Y is the extrusion axis.
(with-surface (catenary support-spacing center-sag)
  (segmented-hanging-wire))
```

A dome falls toward local negative Z away from its crown. A bowl rises toward
local positive Z away from its bottom. Hemisphere inputs must remain inside
the radius. A cylinder wraps local X as arc length around an axis parallel to
local Y; logical Z represents inward radial offset. A catenary places supports
at local X `+/- span/2` at height zero and lowers its center by `sag`; local Y
does not affect its height.

Coordinates are local to the turtle pose enclosing the form: `x` is forward,
`y` is left, and height is local up. Logical `z` from the body is added to the
surface height. The complete turtle state is restored afterward, as though the
form were wrapped in `from-here`.

For transformations that also alter `x` or `y`, use `with-warp`. Its procedure
receives three coordinates and returns a three-item list:

```racket
(with-warp
 (lambda (x y z)
   (list x (* y 0.8) (+ z (dish-height x y))))
 (flat-circular-dish-grid))
```

These forms move vertices rather than bending continuous wires. Add explicit
intermediate points wherever a curved surface needs a closer chord
approximation. Warps cannot be nested, and `move-nearest`, model reset, and
reflection initiated inside a warp are deliberately rejected. Wrapping a warp
in `reflect` is supported.

### 5.8 Scaling and Frequency Retuning

`scale` multiplies movement distances but not conductor diameter. The scoped
form makes frequency correction concise:

```racket
;; A model optimized at 28.5 MHz is being retuned to 29.0 MHz.
(with-scale (/ 28.5 29.0)
  (construct-antenna))
```

Resonant frequency varies approximately inversely with linear dimensions, so
`observed-frequency / target-frequency` is a useful first correction. Physical
wire diameter remains unchanged. Newly created solid bodies, sheets, their
physical sheet thickness, and explicit port dimensions do scale, making the
same idiom suitable for retuning a complete solid model. Automatic port sizes
derived from wavelength remain physical SI values. Use `scale-all` only when
ordinary wire diameter should scale with geometry too.

The conversion helpers remove the unit arithmetic normally needed around this
workflow:

```racket
(model-frequency 446)

;; The wavelength identifiers are physical lengths in metres. Convert one to a
;; unitless count when authoring under (with-scale millimeter ...).
(define wavelength-mm (span wavelength millimeter))

;; Convert either direction for calculated designs.
(define two-metre-frequency (wavelength->frequency {2 * meter}))
(define seventy-centimetre-wave (frequency->wavelength 446))

(with-scale (frequency-retuning-scale 28.5 29.0)
  (construct-antenna))
```

`frequency->wavelength` and `wavelength->frequency` accept positive values in
MHz and metres respectively. They use the exact SI speed of light, so exact
inputs remain exact. `span` accepts a physical length and a positive unit and
returns the unitless number of those units; signed lengths are allowed for
offset calculations. The read-only identifiers `wavelength`, `half-wave`, and
`quarter-wave` resolve from the current model frequency whenever used. They
therefore follow `reset-model!` and a subsequent frequency change in iterative
generators. `(model-wavelength)` remains the equivalent procedural API.

### 5.9 Measuring Wire Usage

`wire-used` reports the total physical conductor length generated so far in
metres. Record a reading before a helper call and subtract it afterward to
measure that construction:

```racket
(define curl-start (wire-used))
(curl #f)
(displayln (- (wire-used) curl-start))
```

The same idiom measures a complete antenna:

```racket
(define antenna-start (wire-used))
(construct-antenna)
(define required-wire (- (wire-used) antenna-start))
```

This is an odometer over actual model edges. It accounts for movement scale,
diagonal point-to-point distances, snapped endpoints, and reflected geometry.
It ignores wire-off positioning, an unpaired point anchor, and the solver's
export-time segmentation because none of those adds physical conductor.

### 5.10 Previewing Geometry

Call `show-model` after constructing geometry to open a Plot3D window:

```racket
(with-wire
  (spread forward half-wave feed center))

(show-model)
```

Drag inside the window to rotate the view. Feedpoints are red and conductors
default to medium blue. When the optional solid backend is present, registered
volume and `form surface` bodies and planar sheets are drawn in the same view;
this includes the authored PEC body from which NEC2C surface patches are
generated. A different Plot3D wire color can be selected directly:

```racket
(show-model #:wire-color "navy")
```

Dense wire models can be drawn with thin, translucent conductor centerlines
while keeping feeds, ports, vertices, and other annotations opaque:

```racket
(show-model #:wire-width 1 #:wire-opacity 0.25)
```

`#:wire-width` is a positive screen-space line width (default `2`), and
`#:wire-opacity` ranges from `0` through `1` (default `1`).

To expose the endpoints created by turtle operations:

```racket
(show-model #:vertices? #t)
```

The viewer keeps its legend in a side panel so it never covers the geometry.
The panel starts collapsed; use the **Show legend** checkbox to reveal it, or
pass `#:legend? #t` to start with the legend visible.

The viewer uses an equal numeric range for X, Y, and Z and dynamically adjusts
the Plot3D viewport while it rotates, preserving the model's physical
proportions at every viewing angle. `#:aspect-ratio` defaults to `1`; another
positive value deliberately multiplies the projected width-to-height ratio.
The viewer shows Antenna Turtle's edges before NEC/MMANA solver subdivision.
Lines are intentionally screen-visible and do not depict the physical wire
diameter; use the simulator or MATLAB solid export when surface geometry
matters.

For a physical Manifold scene or the OpenEMS interpretation of ordinary wire
geometry, use `show-solid-model` instead. It displays actual triangulated
volume surfaces, planar conducting sheets, derived or explicit lumped ports
as red boxes and polarity arrows, and ideal lumped-element regions in violet:

```racket
(show-solid-model)
```

The solid-model legend uses the same collapsible side panel. Long lists of
bodies, sheets, ports, and lumped elements therefore reduce the plot width
only while the legend is visible instead of obscuring the model.

Wire edges appear as a temporary union of physical capsules with the modeled
wire diameter. A marked feed appears as the actual gap OpenEMS will use. The
live centerline model is not changed, so the same construction remains ready
for NEC2C. Use `#:wire-segments` to trade circular smoothness for triangle
count. OpenEMS also derives diameter-aware mesh helpers from these capsules:
straight grid-aligned wires receive transverse lines at their physical edges,
while bent or oblique paths are resolved at no more than one wire diameter on
each axis they traverse. This avoids a wavelength-sized grid reducing a thin
loop or curved wire to a disconnected staircase. Because rectilinear mesh
planes span the whole simulation domain, a large oblique wire structure can
still make a simulation substantially more expensive; the exporter reports
the helper-line counts and records them in the run manifest.

Plot3D viewers run in independent GUI eventspaces and remain responsive
while `openems-sweep` blocks the calling evaluation thread.

The turtle-oriented solid layer normally avoids direct Manifold boilerplate:

```racket
(define foam (dielectric name foam er 1.15))

(with-scale millimeter
  (with-material foam
    (cuboid name substrate size '(150 150 1.6) anchor bottom))
  (sheet rect name ground size '(150 150))
  (move up 1.6)
  (sheet rect name patch size '(89 70) mesh-edges metal))
```

Names on bodies, sheets, traces, ports, and lumped elements are optional and
always use the contextual `name value` pair. Antenna Turtle allocates a fresh
uninterned symbol when one is omitted. Give an
object an explicit name when it needs a stable label in a plot or must be
selected later by a measurement query; reusable geometry procedures can
usually leave their internal objects anonymous. Bare identifiers are
literal labels. Arbitrary expressions such as `name (gensym 'fixture)` are
accepted too.

Solids are centered at the turtle by default. `cuboid` uses length, width, and
height in the turtle's forward, left, and up directions. `sphere`, `cylinder`,
and `capsule` provide common volumes; cylinder and capsule axes follow turtle
up. Face anchors move a bounding-box face to the turtle, and orthogonal faces
can be combined, for example `anchor '(bottom left)`. A capsule's `start` and
`end` anchors are the centers of its hemispherical ends, which makes chained
capsules overlap cleanly.

Imported STL geometry uses the same placement rules:

```racket
(with-scale millimeter
  (stl name enclosure path "enclosure.stl" anchor bottom))
```

STL files do not encode units. Antenna Turtle treats their raw coordinates as
metres, so use `with-scale` when the producing CAD tool exported another unit.
Both ASCII and binary STL are accepted. Use `read-stl-solid` when CSG should be
applied to the imported Manifold solid before `body` registers it.

To place a Yagi element or another arbitrary solid by its midpoint, either construct a
centered Manifold primitive such as `(m:cylinder length radius #:center? #t)`
or use `anchor center` in its `body` form. The latter works for arbitrary CSG
results by placing the center of their bounding box on the current turtle.

Boolean solids can be authored without dropping into the Manifold API. A
`with-body` scope collects unnamed primitives, unions its top-level shapes, and
registers only the completed body:

```racket
(with-scale millimeters
  (with-body name shield
    material aluminum
    metal-thickness 2
    precedence 100
    anchor bottom
    (difference
      (cuboid size '(80 50 12) anchor bottom)
      (from-here
        (move up 2)
        (cuboid size '(76 46 10) anchor bottom)))))
```

Use `union` to group operands explicitly, `difference` for a base followed by
one or more cutters, `intersect` for common volume, and `hull` for a convex
envelope. Turtle movement and turning position each `cuboid`, `sphere`,
`cylinder`, `capsule`, or imported `stl`. Primitive and completed-body anchors
use the same bounding-box rules as ordinary solids. The turtle returns to its
entry state when `with-body` finishes.

`with-body` normally uses `form solid`: OpenEMS imports the completed body as
an STL volume. Thin PEC solids receive an interior mesh plane whenever needed
to guarantee at least two cells across each bounding-box dimension. For a PEC
enclosure made from distinct wall cuboids, this prevents a wall from collapsing
to one ambiguous Yee cell. A hollow Boolean `difference` does not expose its
wall thickness through the completed body's bounding box, so the conservative
Revision 1 choices are separate wall cuboids or the opt-in boundary form:

```racket
(with-body name cavity form surface
  (difference
    (cuboid size '(80 50 30))
    (cuboid size '(76 46 26))))
```

`form surface` converts every surviving axis-aligned triangle of the final
Manifold boundary into a native PEC polygon for OpenEMS. It therefore preserves
both the outer and subtracted inner faces without importing an STL volume. The
form implies PEC; when `material` is omitted it overrides any enclosing
material context and prints a notice. Explicit `material pec` is accepted,
while an explicit conductor or dielectric is an error.

Name a diagnostically important portion of the authored surface with
`mark-surface`. A marker does not add metal or change the Boolean result; it
remembers only wrapped surface portions that survive on the completed body.
This is useful for separating a coax shield exterior from its inner wall:

```racket
(with-body name coax-shield form surface
  (difference
    (mark-surface coax-exterior
      (cuboid size (list outer-width outer-width line-length)))
    (cuboid size (list inner-width inner-width line-length))))
```

After simulating with conductor-current field capture, extract a numerical
profile along an explicitly named model axis:

```racket
(define no-balun-current
  (surface-current-profile no-balun-result
                           #:surface 'coax-exterior
                           #:axis 'z))
(define balun-current
  (surface-current-profile balun-result
                           #:surface 'coax-exterior
                           #:axis 'z))

(show-surface-current-comparison
 (list (surface-current-case "No balun" no-balun-current)
       (surface-current-case "Balun" balun-current))
 #:scale 'db
 #:reference 'shared)
```

For a suppression experiment, one case can instead serve as the pointwise
baseline:

```racket
(show-surface-current-comparison
 (list (surface-current-case "No choke" no-choke-current)
       (surface-current-case "Choke" choke-current))
 #:scale 'db
 #:relative-to "No choke")
```

This plots `20 log10(|Ichoke| / |Ino-choke|)` at each coordinate. The
reference case is the 0 dB curve, negative values are suppression, and
positive values are increased current. The profiles must use identical native
sample coordinates; the comparison does not conceal mesh or segment-layout
differences by interpolating them.

The axis is never guessed from the body's dimensions. “Net axis current” means
the complex surface-current component parallel to that X, Y, or Z axis,
integrated around each marked cross-section before its magnitude is taken.
Mean, RMS, and maximum surface-current-density plots are also available, and
`write-surface-current-csv` exports all measures for external analysis. These
investigation-specific plots remain separate from the portable HTML report.

For a NEC thin-wire model, mark the authored feedline path instead. The mark
does not alter its wire tags or segmentation:

```racket
(mark-wire-path coax-feedline
  (move down feedline-length))

(define coax-current
  (wire-current-profile (nec2c-segment-diagnostics 915)
                        #:path 'coax-feedline
                        #:axis 'path))

(show-surface-current-profile coax-current
                              #:measure 'net-axis-current
                              #:scale 'db)
```

`'path` plots cumulative distance along one continuous authored trace. An
explicit `'x`, `'y`, or `'z` instead plots by global coordinate and projects
the segment current onto that axis. NEC reports total complex wire current in
amperes, so the OpenEMS-only surface-density measures do not apply. The
resulting profile can nevertheless be placed in `surface-current-case` and
compared against other NEC profiles with the same shared scale.

The same syntax provides a constrained NEC2 surface-body feature. Build the
body "Minecraft style" as a Boolean union of overlapping cuboids. Antenna
Turtle removes internal faces with Manifold, examines the exterior in the local
frame captured by `with-body`, and replaces it with regular rectangular MFIE
patches. Thus the whole completed body can be placed at any angle, while the
cuboids within it must remain axis-aligned in that local frame. Use model
setting `nec2-patch-length` to override the default maximum edge of one-fifth
wavelength. Finer patches increase NEC2's dense matrix rapidly.

When a non-coplanar wire endpoint touches the exterior, the NEC2 exporter moves
that entire connected wire assembly rigidly to the nearest patch center. It
never stretches one segment or bends the antenna. Conflicting contacts are
reported instead of distorting the model. The result works with free space,
perfect ground, or NEC's real-ground model, and appears as filled patch cells in
the HTML report. See `examples/nec2c-car-roof-monopole.rkt` for a 1.25 m-band
monopole mounted on a three-cuboid vehicle body.

`(scale factor solid-form ...)` uniformly scales those forms about the current
turtle point. The existing `(scale factor)` call still changes the scale of
subsequent movement and geometry. Nonuniform stretching is intentionally left
for a later revision.

PCB traces can be drawn directly with turtle movement instead of assembling a
chain of centered rectangles:

```racket
(with-scale millimeters
  (with-traces 3
    material copper
    (move forward 20)
    (turn left 45)
    (move forward 12)
    (turn left 135)
    (move forward 8)))
```

One `with-traces` scope creates one constant-width conducting sheet. Arbitrary
turn angles are supported, with mitered corners and a default miter limit of
four; use `join bevel` or change `miter-limit` when desired. A path that
returns to its starting point becomes a hollow closed trace. Open paths have
butt ends, and separate trace scopes are not joined automatically.

Trace motion must remain in the globally aligned XY, XZ, or YZ plane in which
the scope began. Branching operations such as `from-here`, turtle-stack
operations, nested traces, and active wire drawing are rejected with a
specific error because they cannot describe one continuous swept centerline.
OpenEMS uses ideal metal-edge treatment on wholly orthogonal outlines. Oblique
outlines receive width-based Yee-grid refinement—three cells across in the
`draft` profile and five in `standard`—and mixed outlines combine both modes.
Oblique edges remain stair-stepped, so convergence testing is prudent.

Planar conductors default to openEMS metal-edge meshing. This replaces an exact
in-plane edge line with the conventional 1/3-inside, 2/3-outside pair before
mesh smoothing. Request `mesh-edges exact` explicitly when exact geometric
planes are preferable for a particular ground plane or boundary.
`#:metal-edge-resolution` on `openems-sweep` sets the pair's total spacing in
metres; its default is half the wavelength-based cell limit.

When the model itself reveals a critical coordinate that the automatic mesh
cannot infer, register a hard constraint at the current turtle position:

```racket
(mesh-point)       ; require X, Y, and Z coordinates
(mesh-plane xy)    ; require the current global Z coordinate
(mesh-plane xz)    ; require the current global Y coordinate
(mesh-plane yz)    ; require the current global X coordinate
```

These constraints survive `from-here`, are transformed with the model, and
are recorded in the OpenEMS manifest. A plane that becomes oblique to the Yee
grid after one-port alignment is rejected. Manual constraints are exact and
may create very small cells, so use them sparingly: the smallest cell controls
the FDTD Courant timestep. `clear-bodies` and `reset-model!` clear them.

Ideal lumped R, L, C, and compound RLC elements use the same centered turtle
placement idiom across the wire and solid backends. For NEC2C, place the form
between two wire moves and omit transverse dimensions:

```racket
(with-wire
  (move forward 1 feed center)
  (lumped-element forward
    name trap
    inductance 1.8e-6
    capacitance 56e-12
    resistance 18000
    topology parallel
    gap 0.02)
  (move forward 1))
```

The form marks the current turtle vertex without moving it. NEC export opens
the requested gap symmetrically, adds a one-segment bridge, and applies the
load to that segment. The two adjoining wires must be collinear with the
declared direction, and the marker must occupy a degree-two vertex. `series`
maps to NEC load type 0 and `parallel` to type 1.
Reflected construction duplicates the marker as well as its adjoining wire.
`show-model` draws wire lumped elements as orange diamonds so their resolved
locations can be checked before starting a solver run.

NEC coaxial feedlines combine two models: an ideal `TL` network carries the
non-radiating differential mode inside the cable, while an explicit turtle
wire carries radiating common-mode current on the outside of the shield. Make
the antenna-side differential fixture explicit, then trace the shield from the
antenna toward the radio:

```racket
(wire-port antenna-feed forward gap {2 * inch} diameter 0.002)

(coax type rg58
      output antenna-feed
  (move down {4 * meters}))
```

The direction of `wire-port` runs from cold/negative to hot/positive. The coax
body begins at that negative terminal, so a dipole cold arm and shield exterior
form the expected three-way junction there. The generated input port is the
reported feedpoint. Its impedance therefore includes the ideal line transform
and whatever common-mode behavior the explicit shield geometry produces.
Ending the route leaves the shield open rather than grounding it implicitly.
Add `color "dark orange"` (or another Plot color string or symbol) to make the
shield route visually distinct in `show-model`; port polarity keeps its own
blue/turquoise markers.
Inline wire `lumped-element` forms can represent a first-order common-mode
choke on the shield path.

For arrays, names may be computed and each generated coax input can carry its
own excitation amplitude and phase:

```racket
(define antenna-port
  (with-wire
    (spread left driven-length
            port ((format "antenna-~a" index) gap feed-gap anchor center))))
(coax name (format "coax-~a" index)
      type rg58
      output antenna-port
      feed (input 1.0 phase-degrees)
  (move down feedline-length))
```

Coax profiles include `rg58`, `rg6`, the RG-8/RG-174/RG-3xx families, and
LMR-195/240/400/600. Profile values can always be overridden. To cascade a
passive 75-ohm RG-6 matching section with an outer RG-58 feedline, declare the
antenna-side section first and use its coax name as the outer line's output:

```racket
(coax name quarter-stub type rg6 output antenna-feed feed none
  (move down {wavelength * 0.82 / 4}))
(coax name feedline type rg58 output quarter-stub
  (move down {wavelength * 0.66 / 2}))
```

To compare against a circuit-only matching model, add `shield none`. The
route still establishes physical cable length for the ideal TL, but no
shield-exterior wire is drawn or allowed to radiate:

```racket
(coax name ideal-rg6 type rg6 output antenna-feed shield none
  (move down {66 * feet}))
```

Place an idealized transformer between two explicit ports with
`ideal-transformer`. A 2:1 output-to-input turns ratio transforms a nominal
200-ohm antenna load to 50 ohms:

```racket
(ideal-transformer
  name transformer-4:1
  input coax-primary
  output antenna-feed
  turns-ratio 2)
```

The primitive uses a 0.001-ohm primary-referred series resistance to make the
otherwise singular ideal-transformer Y matrix finite for NEC. Raw
`two-port-y` remains available for fixed-frequency equivalent circuits and
parameters exported by network-design tools.

Portable NEC2C reports draw very thin wires with a minimum presentation
diameter by default, making conductor-current colors and hover inspection easy
to see. Select `ACTUAL DIAMETER` to restore geometrically scaled conductors;
this affects only display geometry, never the NEC model.

The conductor menu offers three instantaneous wire-current views. `canonical`
uses blue and red for opposite canonical current directions with black at zero;
collinear wire pieces remain visually continuous even when their authored
start/end directions are reversed. `authored path` instead preserves the NEC
start-to-end sign, which makes a continuously authored loop read naturally as
current around the path. `XYZ direction` reconstructs the physical Cartesian
current vector. It mixes three opponent color pairs—red/cyan for +/-X,
green/magenta for +/-Y, and blue/yellow for +/-Z. Each pair is centered on
black, so current magnitude controls brightness while direction controls their
mixture. At full brightness, opposite physical directions have complementary
colors; low current fades naturally toward black.

This is not geometrical coax: the center conductor and shield interior are not
drawn, do not radiate, and do not couple to nearby objects. Revision 1 is
lossless and wire-only, and cannot be combined with NEC dielectric volumes or
surface bodies. See `examples/coax-fed-20m-dipole.rkt` for a comparison of a
direct feed, a symmetric coax-fed dipole, and an intentionally unbalanced
case.

For OpenEMS, add a transverse `size` or `width` and `depth` to create a spatial
two-terminal region:

```racket
(with-scale millimeters
  (lumped-element forward
    name input-coupling
    capacitance {2.2 * picofarads}
    gap 1
    size 3
    anchor start))
```

The direction joins the two conductor terminals. `gap` is the terminal-face
separation. A scalar `size` creates a square transverse profile; a two-element
list creates a rectangular one. `anchor start` places the negative-direction
terminal at the turtle, `anchor end` places the positive-direction terminal
there, and `anchor center` is the default. Anchors are relative to the declared
direction and work equally for ports and lumped elements. Physical dimensions
scale with the surrounding geometry, but electrical unit constants remain SI.
Use `topology series` or `topology parallel` when combining R, L, and C;
terminal `caps` default to `#t`. The backend requires Yee-grid alignment,
locks all six box faces into the mesh, and reports a provably disconnected
terminal before starting OpenEMS. See `examples/openems-lumped-load.rkt` and
`examples/openems-lumped-bandpass.rkt`.

After an OpenEMS sweep, the returned value works with the ordinary network
plot functions:

```racket
(define sweep (openems-sweep 800 1050))
(show-return-loss-sweep sweep)
(show-impedance-sweep sweep)
(show-smith-chart sweep)
```

The compact simulation frontend separates solver policy from visualization:

```racket
(define result
  (simulate engine openems
            sweep '(800 1050)
            profile draft
            quiet #t))

(show-return-loss-sweep result)
(define pattern (radiation-pattern result))
(show-radiation-pattern-opengl pattern #:palette 'electric)
```

`quiet #t` suppresses routine simulation messages such as retained-artifact
paths and mesh notices. It is useful for automated sweeps; solver failures and
other exceptions still propagate normally. It is independent of `progress`,
which controls the graphical progress window.

`draft` selects lambda/20, four dielectric cells, 100,000 maximum timesteps,
and -40 dB termination. `standard` selects lambda/30, six dielectric cells,
250,000 timesteps, and -50 dB. The opt-in `wire-reference` profile resolves
ordinary Turtle wires with six cells across their diameter and a six-radius
fine-mesh halo. It is intended only for small validation articles; always
estimate it before starting FDTD:

```racket
(define estimate
  (simulate engine openems
            sweep '(400 470)
            profile wire-reference
            dry-run #t
            progress #f))

(openems-dry-run-cell-count estimate)
(openems-dry-run-estimated-memory-high-bytes estimate)
```

The dry run builds the exact smoothed mesh in Octave but does not construct or
run an FDTD operator. It also reports axis line counts, minimum spacing, a
broad memory-planning range, and size warnings. See
`docs/OPENEMS-WIRE-REFERENCE.md` for scope and initial validation evidence.
The estimate does not predict wall time: fine wire spacing controls the FDTD
timestep while RF frequency and bandwidth control excitation duration.
Use `derive-simulation-profile` to define a project-specific profile while
preserving all unspecified settings. See `examples/openems-patch-dsl.rkt` for
a complete solid-DSL example.

With two or more ports, `openems-sweep` performs one independent excitation
per port and returns the complete S-matrix. Unlike the convenient one-port
case, a multiport model is not rotated automatically: every port's direction,
width, and depth axes must already align with global X/Y/Z. The initial
implementation requires the same reference impedance at every port.

```racket
(define two-port (openems-sweep 1800 3000))
(show-s-parameter-magnitude two-port)
(show-s-parameter-phase two-port)
```

Plot legends appear beside the plotting viewport when enabled with the
window's **Show legend** checkbox. They start collapsed by default; every
plotting procedure accepts `#:legend? #t` when the legend should start open.
Right-click or right-drag over a 2-D plot places a cursor at the nearest measured sample; its
full value appears in the two-line status area below the plot rather than in a
floating label that can cover or overflow the data.

Simulation values can be queried directly without unpacking backend structs:

```racket
(impedance-at two-port 2400 #:port 'input)
(s-parameter-db-at two-port 2400
                   #:from 'input #:to 'output)

(define pattern (radiation-pattern two-port))
(maximum-gain pattern)
(maximum-gain-direction pattern) ; '(azimuth elevation)
(front-to-back-ratio pattern)
(front-to-side-ratio pattern)
```

Several simultaneous NEC2C feeds at the same complex voltage can also be
measured as one parallel port. This is useful for a symmetric distributed feed
whose individual source edges form one physical terminal:

```racket
(impedance-at sweep 915 #:combine 'parallel)
```

The result is the common source voltage divided by the sum of the reported
complex feed currents. Unlike dividing one feed's active impedance by the feed
count, this remains correct when nearby geometry makes the currents unequal.
With no `#:ports` list, all feeds are combined. The selected feeds must retain
equal voltage and polarity.

Named ports remove any need to remember S-matrix indexes. Queries interpolate
by default and never extend beyond the sampled range; pass `#:interpolate? #f`
when an exact sample is required. See the measurement-query section of `docs/API.md`
for impedance, matching, polarization, field, and discovery helpers.

The familiar network plots show the diagonal reflection and active input
impedance for each named port. Radiation postprocessing accepts
`#:excitation 'port-name` to select the independently recorded field data.

OpenEMS runs can take minutes. The generated driver prints its exact mesh cell
count, maximum timesteps, and residual-energy stop threshold before launching
the FDTD engine. Antenna Turtle prints the artifact directory before launch,
so you can inspect `simulation/model.xml` with AppCSXCAD while the solver is
running. The progress window plots every residual-energy report so the decay
envelope and its threshold crossings remain visible during a long run. Its
**Cancel simulation** button stops both Octave
and its OpenEMS child and returns an empty sweep result. Simply closing the
window still only hides it. Retain artifacts when you want them to remain
available after the result is returned.
`examples/openems-dipole.rkt` is the explicit PEC-volume reference, while
`examples/openems-patch.rkt` demonstrates a lossless dielectric substrate with
PEC ground and patch sheets. `examples/openems-wire-yagi.rkt` builds an
ordinary wire model once, derives its capsule representation for OpenEMS, and
compares the resulting pattern with NEC2C. Dielectric scenes automatically use
the shortest material wavelength when selecting the basic mesh resolution.
Use `#:minimum-dielectric-cells` on `openems-sweep` to increase the minimum
number of cells through electrically thin dielectric extents; the default is
4. This is independent of the broader `#:cells-per-wavelength` limit.
`examples/openems-two-port-microstrip.rkt` is a simple multiport diagnostic;
`examples/openems-interdigital-bandpass.rkt` is a three-resonator distributed
filter modeled from calculator dimensions.

### Realistic material loss

Use a compact `loss` tuple to select a dielectric model:

```racket
(dielectric name board er 4.4 loss (narrow 0.015 1000))
(dielectric name board er 4.4 loss (broad 0.015 300 3000))
(dielectric name measured er 3.7
            loss (relax (0.42 8e-11) (0.18 1.7e-10)))
```

`narrow` is the constant-conductivity approximation. `broad` creates a causal
broadband fit from the tangent and frequency range, using `model-frequency` as
its reference unless an `at FREQUENCY` suffix is present. `relax` accepts
explicit `(delta-epsilon relaxation-time-seconds)` poles and interprets `er`
as epsilon at infinite frequency. The older `loss-tangent` and
`loss-frequency` settings remain supported.

For the common model-centered case, derive a broadband material from a catalog
prototype. The default factor 2 spans half through twice the model frequency:

```racket
(with-material (model-dielectric fr4) ...)
(with-material (model-dielectric fr4 5) ...)
```

Or start with the nominal built-in `fr4` material:

```racket
(with-scale millimeters
  (with-material fr4
    (cuboid size '(80 50 1.6) anchor bottom))
  (with-material copper
    (sheet rect size '(80 50))
    (move up 1.6)
    (with-traces 3 (move forward 40))))
```

Broadband materials use the CSXCAD Djordjevic--Sarkar/Debye path and are
recorded in the artifact manifest. Their polarization-relaxation heat is not
included in the current SAR-based power budget. Built-in
room-temperature conductors are `silver`, `copper`, `gold`, `aluminum`,
`brass`, and a nominal nonmagnetic `steel`. A custom material uses
`(conductor name custom conductivity 2.4e7)`. `copper` carries the common
one-ounce PCB foil thickness of 35 micrometers, so copper sheets and traces may
omit `thickness`. This catalog thickness is already in meters and **never**
changes under `with-scale`. An explicit `thickness` overrides it and is a
normal geometry dimension in the active scale. Conductive sheets default to
`mesh-edges metal`; use `mesh-edges exact` explicitly when exact geometric edge
planes are intentional. Traces also inherit the normal conductor precedence.

Nominal substrate constants are `air`, `fr4`, `fr4-vhf`, `fr4-uhf`, `fr4-shf`,
`matte-pla`, `hips`, `ptfe` (also `teflon`),
`rogers-4003c`, `rogers-4350b`, and `rogers-5880`. Their permittivity and loss
tangent are convenient room-temperature starting points; use a custom
`dielectric` when a particular laminate datasheet or frequency calls for other
values. The three band-named FR4 choices cover 50--300, 300--3000, and
3000--10000 MHz respectively. The printed HIPS preset uses relative
permittivity 2.4 and an assumed loss tangent of 0.005 with a model-relative
broadband fit.

Rectilinear finite-conductivity bodies additionally require
`metal-thickness`. Their boundary facets must remain aligned with the Yee grid;
curved or oblique finite-conductivity bodies are rejected before simulation.
For metal thicker than OpenEMS's recommended 500-micrometer sheet limit, the
backend uses ten skin depths numerically while retaining both physical and
effective values in the manifest. Use PEC for arbitrary STL geometry until a
volumetric or dispersive conductor backend is added.

### Power accounting

Completed OpenEMS runs retain absolute port powers and, at the model
frequency, the field data needed to integrate dielectric loss. Combine those
measurements with the recorded NF2FF surface to print a normalized report:

```racket
(define budget (power-budget result #:excitation 'input))
(display-power-budget budget)
```

The report shows reflected power, power delivered to other ports, radiation,
dielectric heat, lumped-resistor heat, and a conductor/numerical remainder in
watts, percent of incident power, and dB relative to incident power. Absolute
watts follow the solver's arbitrary source amplitude; the ratios are normally
the useful quantities. The conductor line is obtained by conservation and
therefore also includes PML and numerical closure error. Loss data is selected
before FDTD, so simulations made by an older harness must be rerun before they
can produce this report.

The solver-neutral power measurement layer can print the same style of report
for either backend. For an ordinary NEC2C wire model, the shortest form runs a
complete absolute-gain grid and writes the result to standard output:

```racket
(power-report)
```

When a pattern has already been calculated, reuse it:

```racket
(define pattern (nec2c-radiation-grid #:theta-step 2 #:phi-step 2))
(power-report pattern)

(define eta (radiation-efficiency pattern)) ; ratio, not percent
(define eta-realized (realized-efficiency pattern))
```

NEC's traditional power-budget efficiency does not isolate absorption by a
real ground. Antenna Turtle therefore integrates the pattern's absolute linear
power gain over the modeled sphere or upper hemisphere. The report calls the
remaining accepted power `Ground / unaccounted loss`, because that residual
also contains angular-integration and solver closure error. Repeat important
calculations with a finer theta/phi step to establish convergence.

An OpenEMS budget uses the identical convenience interface:

```racket
(define budget (power-budget result #:excitation 'input))
(power-report budget)
```

## 6. Repetition and Layout Tables

Normal Racket iteration is available, and Antenna Turtle also imports the
Common Lisp `LOOP` macro. A self-describing Yagi layout can keep each element's
role, boom position, and length together:

```racket
(define element-layout
  '((reflector    0 330)
    (driven     164 342)
    (director-1 216 311)
    (director-2 339 308)))

(define (element role position length)
  (from-here
    (move forward position)
    (with-wire
      (if (eq? role 'driven)
          (spread left length feed center)
          (spread left length)))))

;; The table contains millimetres; scale only the movements in this scope.
(with-scale millimeter
  (loop for (role position length) in element-layout
        do (element role position length)))
```

Racket's native `for`, `for/list`, and `for/fold` remain available as well.

## 7. Closing Loops Reliably

Trigonometric rotations can introduce inexact coordinates. To close a polygon,
draw all but the final side and use `move-nearest`:

```racket
(define (regular-loop sides perimeter)
  (define side (/ perimeter sides))
  (from-here
    (with-wire
      (loop repeat (sub1 sides)
            do (forward side)
               (turn left (/ 360 sides)))
      (move-nearest))))
```

`move-nearest` copies the selected existing vertex coordinate exactly. It
excludes the current point and the source of the immediately preceding move.

## 8. Feeds and Segmentation

`feed` requires one of `start`, `center`, or `end` and marks the next
nonzero wire-on segment. Turns and non-movement settings may occur between
`feed` and that segment, but a wire-off move is an error. Usually the inline
form is clearer:

```racket
(move forward radiator feed start)
(spread left driven-length feed center)
```

The older quoted forms remain valid. For simultaneous sources, add a unique
name, voltage magnitude, and phase in degrees:

```racket
(move forward radiator feed (center "horizontal" 1.0 0))
(move left radiator feed (center "vertical" 1.0 90))
```

NEC2C and MMANA subdivide every DSL edge according to
`maximum-segment-length`. When no explicit maximum is supplied, one-twentieth
of `model-wavelength` is used. A center-fed edge receives an odd subdivision
count so the source occupies the unique center solver segment. Start and end
feeds use the first and last NEC segment or MMANA's `b` and `e` locations.
MATLAB supports center feeds only and reports an error for start/end feeds.

Use `with-max-length` to refine only the edges created in one lexical scope.
The value is stored with those edges and applied later when NEC2C or MMANA
geometry is generated:

```racket
(with-max-length {spacing / 2}
  (from-here
    (move forward (half spacing))
    (with-wire (move down feed-line-length)))
  (from-here
    (move back (half spacing))
    (with-wire (move down feed-line-length))))
```

This is useful for closely spaced conductors without forcing the complete
antenna to use the same fine segmentation. The local value takes precedence
over the model's global maximum, nests dynamically, and follows reflected
wire copies. It has no effect on OpenEMS Cartesian mesh generation. NEC port
fixture edges retain their required single-segment representation.

Multiple feeds are supported by the core language and wire exporters. The loft
MATLAB exporter currently supports at most one.

After constructing a model, inspect the actual NEC2C subdivision with:

```racket
(show-segmentation-report)
```

This prints the emitted wire-segment count; total wire length in metres and
wavelengths; minimum, average, and maximum segment lengths; disconnected wire
path count; surface-patch count; and the model bounding box, axis spans, and
volume. The returned `segmentation-report` value has public accessors for
optimization code, such as `segmentation-report-segment-count` and
`segmentation-report-contiguous-path-count`. Port fixtures and inline lumped
element gaps follow their special NEC2C export rules, so this count can differ
from simply summing `edge-segment-count` over authored edges.

### Vertex snapping

Newly drawn endpoints snap to an existing model vertex when they differ only
by the configured tolerance. The default is `model-wavelength / 1000000`,
which is intended to absorb floating-point rotation error without closing
ordinary intentional gaps. Override it in metres or disable proximity snapping:

```racket
(model snaplen {0.5 * millimeter})
(model snaplen 0) ; exact coordinate merging remains enabled
```

The nearest qualifying vertex wins, with creation order breaking ties. The
turtle adopts the copied exact coordinate, preventing drift from propagating.
Only endpoints are considered: crossing wires and endpoints near the interior
of another wire do not become junctions automatically.

## 9. MATLAB Workflow

The preferred MATLAB exporter builds closed square-prism loft geometry, creates
the feed, displays the antenna, meshes it, and runs a directivity pattern stub.
Its generated mesh limit is:

```text
min(wavelength / 10, 5 * minimum wire diameter)
```

This diameter-sensitive rule helps MATLAB retain long, thin conductors. The
generated frequency is initialized from `model-frequency`; edit or sweep it in
MATLAB when tuning a physical design.

The ribbon exporter is lighter and useful for comparison, but represents wires
as rectangular strips rather than closed solids.

## 10. Programmatic and Optimization Workflows

The individual exporters remain callable from Racket:

```racket
(require antenna-turtle)

(reset-model!)
;; Generate or mutate geometry here.
(validate-model!)
(export-nec2c "candidate.nec")
(export-mmana "candidate.maa")
(export-matlab-loft "candidate.m")
```

For interactive regeneration under the current model settings, use
`clear-wires` instead of `reset-model!`. It removes the generated geometry and
returns the turtle to its initial construction state while retaining settings
such as frequency, ground, height, impedance, segmentation, and wire diameter:

```racket
(define (build scale)
  (clear-wires)
  (with-scale scale
    (with-wire
      (spread left half-wave feed center))))
```

NEC2C can also be invoked directly. Measurements return data and never open a
window unless the program explicitly calls a `show-*` operation:

```racket
(nec2c-executable "/path/to/nec2c") ; omit when it is on PATH

;; Optional NEC2C-N5HXR execution policy. The defaults are classic NEC2.
(nec2c-wire-engine 'nec4ish)
(nec2c-ground-engine 'nec2)
(nec2c-model-check 'warn)

(define feedpoint (nec2c-measure-impedance))
(define sweep (nec2c-vswr-sweep 440 450 #:steps 51))
(define horizontal-cut
  (nec2c-azimuth-pattern #:elevation 0 #:step 2))
(define vertical-cut
  (nec2c-elevation-pattern #:azimuth 0 #:step 2))
(define sphere
  (nec2c-radiation-grid #:theta-step 5 #:phi-step 5))
(define performance
  (nec2c-gain-sweep 300 2000 #:steps 101
                    #:theta-step 5 #:phi-step 5))

(show-vswr-sweep sweep)
(show-return-loss-sweep sweep)
(show-smith-chart sweep)
(show-radiation-cut horizontal-cut)
(show-radiation-cut sphere) ; reuse the grid for an azimuth cut at elevation 0
(show-radiation-cut sphere #:cut 'elevation #:azimuth 90)
(show-radiation-pattern-3d sphere)
(show-radiation-pattern-opengl sphere #:palette 'magma)
(show-gain-sweep performance)
```

The engine settings apply uniformly to impedance, sweep, pattern, near-field,
power-report, and HTML-report analyses. They are process settings rather than
model geometry and can be restricted to one experiment with `parameterize`.
`'auto` delegates applicability decisions to NEC2C-N5HXR; the default `'nec2`
passes no new option and remains compatible with classic NEC2C programs.

To transfer an antenna-only NEC2C impedance sweep into a matching-network
tool, write a one-port Touchstone file. The file uses the model reference
impedance by default; supply `#:reference-impedance` to change the S11
reference used in the exported data.

```racket
(define sweep (nec2c-vswr-sweep 3.3 4.1 #:steps 161))
(write-s1p "scratch/antenna.s1p" sweep)
(write-s1p "scratch/antenna-50.s1p" sweep #:reference-impedance 50)
```

For multiple feeds, select one with `#:feed`. Model the antenna alone when it
is to become a Touchstone load in another simulator; otherwise its matching
network would be included twice.

For multiband optimization, solve only the target frequencies and score them
as a group:

```racket
(define targets '(3.6 7.1 10.1 14.1 21.1 28.1))
(define target-sweep (nec2c-vswr-frequencies targets))
(define match (multi-match target-sweep targets #:maximum-vswr 10))

(multi-match-result-score match)         ; 0--100 presentation score
(multi-match-result-worst-vswr match)
(multi-match-result-outside-count match) ; targets above 10:1
(multi-match-result-points match)         ; per-frequency measurements
```

Sort candidate metrics with `multi-match<?`. It prioritizes keeping every
target within the hard limit before improving worst-case VSWR, the count below
the good threshold, and aggregate mismatch. This avoids selecting a design
whose excellent average conceals one unusable band. A dense broadband sweep
is still valuable for visually checking the finalists.

The scoped optimization tracker removes the bookkeeping from a
programmer-controlled search without choosing a search strategy:

```racket
(define winning-attributes
  (with-optimizer multi-match<?
    (define (measure)
      (multi-match (nec2c-vswr-frequencies targets)
                   targets
                   #:interpolate? #f))

    (loop for len from 0.9 to 1.1 by 0.02 do
      (build-ocfd! len 0.7)
      (track `(length-scale ,len) (measure)))

    (best 'key)))
```

Keys and results are opaque to the tracker. The program remains free to
use nested loops, random candidates, manual refinement, or another generator.
Within `with-optimizer`, `(best 'result)` returns the winning measurement and
`(best 'run)` returns its complete record. The tracker does not reconstruct the
winning geometry; use the returned key to do that explicitly when desired. The
underlying `make-optimizer`, `optimizer-track!`, and `optimizer-list` procedures
remain available when a tracker must be passed among functions or every run is
needed in best-first order.

When NEC2C-N5HXR dielectric support is in use, a simple one-cuboid model can
delegate its cubic mesh arithmetic and small commensurability adjustments:

```racket
(nec2c-dielectric-mesh mode auto max-cells 2000)
```

Automatic mode bounds each face adjustment by both one-thousandth of the
shortest wavelength in the dielectric and one-hundredth of the cuboid's
smallest dimension. It checks the adjusted box against every wire and refuses
the model when no electrical, cubic, cell-count, and clearance-safe solution
exists. The error suggests whether to increase the cell budget, segment wires
more finely, move the dielectric, or return to explicit `max-kh`, `max-cells`,
and `max-aspect` settings. Revision 1 intentionally handles one axis-aligned
cuboid; manual mode remains available for expert and multi-volume work.

`nec2c-gain-sweep` evaluates impedance and a complete spherical pattern at
every requested frequency in one NEC2C run. Its graph overlays maximum gain,
maximum gain after mismatch loss, realized maximum gain on the horizon, and
the worst active source reflection. Multiple phased feeds are evaluated
together as one array pattern; realized gain uses aggregate accepted versus
incident source power, while the default match value is the worst active feed.
The distinction catches higher-frequency modes whose absolute peak looks
strong but has split away from useful horizontal coverage. A right-button
data tip reports the peak direction, horizon gain, worst-feed impedance, and
VSWR.

The same result supports the ordinary measurement functions and retains each
complete pattern grid:

```racket
(maximum-gain-at-frequency performance 906)
(realized-horizon-gain-at-frequency performance 906)
(impedance-at performance 906)

(define interesting-mode
  (radiation-pattern-at-frequency performance 1660))
(show-radiation-pattern-opengl interesting-mode)
```

Pattern and lobe-direction lookup requires an exact sampled frequency because
a lobe can switch discontinuously between samples. Start with a 5- or
10-degree angular grid for broadband discovery, then calculate a finer pattern
at the selected frequency.

To compare previously calculated designs in one synchronized view, name each
grid and pass up to nine of them to the comparison viewer:

```racket
(show-radiation-comparison
 (list (radiation-case "reference" reference-grid)
       (radiation-case "longer directors" longer-grid)
       (radiation-case "wider spacing" wider-grid))
 #:aspect-ratio 16/9
 #:palette 'inferno)
```

To compare polarization instead of the gain palette, select the color-only
polarization view:

```racket
(show-radiation-comparison
 (list (radiation-case "without balun" unbalanced-grid)
       (radiation-case "with balun" balanced-grid))
 #:view 'polarization)
```

The tiles retain synchronized orbit and zoom and share total-gain ARRL
geometry. Their surfaces use the same signed-circularity ramp as the
single-pattern polarization viewer: pink is LHCP, green is linear, and blue is
RHCP, with brightness following gain within each pattern. This comparison is
deliberately color-only; it does not add polarization glyphs, animation, or
controls. Gain-palette styling keywords are accepted but do not affect this
view. Polarization difference rendering is not currently defined, so
`#:difference?` cannot be combined with `#:view 'polarization`.

The same named grids can be compared as traces through a selected plane:

```racket
(show-radiation-cut-comparison
 (list (radiation-case "reference" reference-grid)
       (radiation-case "longer directors" longer-grid)
       (radiation-case "wider spacing" wider-grid))
 #:cut 'elevation
 #:azimuth 0
 #:scale 'relative)
```

An elevation cut joins the selected azimuth and its reciprocal bearing into
one vertical plane. Use `#:cut 'azimuth` with `#:elevation` for a horizontal
cut. All traces share the maximum gain across every complete grid. The
default `'relative` scale labels that reference as 0 dB; `'absolute` labels
the same rings in dBi, without changing the trace geometry. `#:floor-db`
sets the displayed dynamic range below the shared peak.

For a direct pattern-difference view, make the first case the reference and
enable difference coloring:

```racket
(show-radiation-comparison
 (list (radiation-case "reference" reference-grid)
       (radiation-case "loaded" loaded-grid))
 #:difference? #t)
```

The reference retains its ordinary absolute-gain surface. Each later tile is
drawn with that same shape and colored by `candidate dBi - reference dBi` on
a shared blue/gray/red scale. This intentionally compares absolute gain, not
independently normalized pattern shape. The grids must have identical theta
and phi samples; identical patterns produce a uniformly gray difference
surface. The default automatic range uses the largest absolute difference in
the portion of the reference pattern within 30 dB of its peak. Supply a
positive `#:difference-range-db` value when several separately opened viewers
need an identical fixed scale.

Use `#:difference? 'surface` to render the geometric difference instead. At
each angle the viewer converts the candidate and reference gains through the
selected ARRL or dB radial scale, subtracts those radii, and uses the absolute
difference as the new radius. The diverging color still shows the sign of
`candidate dBi - reference dBi`, so improvements remain red and reductions
blue. An unchanged candidate collapses to the origin. `#t` remains the
backward-compatible spelling of the color-only mode; `'color` is its explicit
name.

Both OpenGL viewers return a reusable visualization handle. This is useful at
a REPL when geometry and analysis are being regenerated repeatedly:

```racket
(define view
  (show-radiation-pattern-opengl reference-grid #:palette 'inferno))

;; Rebuild the model and calculate another NEC2C grid, then:
(visualization-update! view revised-grid)
```

The same window, camera orientation, zoom, dimensions, palette, and other
presentation choices remain in use. The surface, gain legend, centroid and
radius are replaced, and the single-view antenna inset snapshots the current
model geometry. A comparison handle accepts a revised list with the same
number of `radiation-case` values; changing the tile count still requires a
new window. Use `visualization-close!`, `visualization-show!`, and
`visualization-open?` to manage the retained window. The ordinary Plot and
Plot3D graph windows are not yet dynamically replaceable.

Every tile rotates and zooms together. The brightest and largest case sets the
single absolute gain reference, so weaker antennas are not independently
normalized to look equally strong. Tile headings retain their individual peak
gain in dBi. The window aspect ratio is explicit, and the initial tiling is
kept when the window is resized. The comparison view has one shared axis inset
and legend and omits antenna thumbnails to preserve tile area. During a drag,
the viewer temporarily substitutes inexpensive 2-D projected wireframes for
the colored OpenGL surfaces; the full meshes return at the requested
orientation on mouse release.

VSWR plots include every finite value by default and let Plot choose the
vertical extent. For a deliberately clipped overview, supply a ceiling such
as `(show-vswr-sweep sweep #:max-vswr 10)`. Reference rules mark 2:1, 3:1,
and 10:1; the last is a common upper matching-range commitment for external
antenna tuners.

Frequency-sweep graphs shade the United States amateur allocations from 2200
meters through 3 centimeters with a subtle blue background. Only allocations
that intersect the displayed MHz range are drawn; wide enough spans also carry
a small band label at the top edge. The discontinuous 60-meter and microwave
allocations remain separate instead of being presented as continuous bands.
This applies to VSWR, return loss, impedance, gain-and-match, and OpenEMS
S-parameter graphs. It does not alter plot scaling or the underlying samples.

All 2-D analysis graphs include a data cursor. Left-drag zooms and left-click
unzooms as usual. Right-click or hold the right button while dragging to select
the nearest actual NEC2C sample; release the button to leave its label pinned.
On sweep plots the label identifies the feed or impedance component, frequency,
and value. On polar cuts it reports angle and raw gain in dBi.

Return loss presents the same match data on the familiar analyzer-style
`20 log10(|reflection coefficient|)` scale: a better match makes a deeper
negative dip. Use `(show-return-loss-sweep sweep)` for the automatically scaled
plot. It includes a -10 dB reference line. The data object retains conventional
positive return loss, and a mathematically exact match remains infinite there;
the uncapped plot omits that point. Supply a floor such as `#:floor-db -40`
when you want it drawn at a finite limit.

When a distributed NEC2C excitation represents one physical port, pass
`#:combine 'parallel` to the VSWR, return-loss, or Smith-chart view:

```racket
(show-vswr-sweep sweep #:combine 'parallel)
(show-return-loss-sweep sweep #:combine 'parallel)
(show-smith-chart sweep #:combine 'parallel)
```

Each graph then contains one aggregate trace derived from the common complex
source voltage and the sum of every feed current. The calculation therefore
continues to account for unequal currents caused by asymmetric geometry.

For a normalized impedance view of the same sweep, use
`(show-smith-chart sweep)`. The chart uses the sweep's reference impedance,
draws fine minor grid divisions beneath stronger major divisions, and includes
dashed 1.5:1 and 2.0:1 VSWR circles. Separate feeds retain separate line
colors. By default a triangle marks the first frequency, a filled circle the
last frequency, and an open circle the minimum-VSWR sample; pass
`#:markers? #f` for an unmarked trace. The default `#:theme 'light` matches the
other Plot windows, while `#:theme 'dark` provides a black presentation.
Right-button inspection reports frequency, complex impedance, S11, and VSWR.
The legend stays outside the upper-left of the circular plot; widening the
window gives it a side margin without covering the Smith grid. Smith data tips
are split over two compact lines to stay inside the square plot boundary.

The Plot3D viewer locks all coordinate axes to the same scale and dynamically
adjusts its orthographic viewport during rotation. Resizing or rotating the
window therefore does not stretch the radiation pattern. `#:aspect-ratio` is
an optional additional width-to-height multiplier; `1` is the
distortion-free default.

`show-radiation-pattern-3d` is the conservative, single-color Plot3D view.
Its polygons are prepared once, and it renders at a 5-degree mesh step by
default even when NEC2C was asked for a finer analysis grid.

`show-radiation-pattern-opengl` is the accelerated presentation view. It uses
a frozen Pict3D mesh with smoothly interpolated gain colors, a perspective
camera, drag-to-orbit navigation, and wheel zoom. Its display mesh defaults to
2 degrees. The camera targets the center of the pattern's 3-D bounds, so an
asymmetric main lobe does not waste zoom room on the opposite side of the RF
origin.

Pass `#:view 'polarization` to use the same measured radiation surface as a
polarization workbench:

```racket
(show-radiation-pattern-opengl pattern #:view 'polarization)
```

The default color surface maps LHCP through linear to RHCP while retaining
gain-derived brightness and ARRL gain-derived radius. The right panel can
instead select axial ratio or axial tilt. Click the surface for exact complex
field, axial-ratio, tilt, sense, and gain values; click the black background to
clear the selection. Optional white ellipse glyphs display the local electric
trajectory and a globally coherent phase bead. They are off by default. The
default-off **SHADE SURFACE FOR SHAPE** control applies fixed sun-vector
polygon shading when a nearly uniform polarization color makes lobes and nulls
difficult to see; it does not alter measured radius or inspector values. The
polarization convention and detailed control reference are in
`POLARIZATION.md`.

Select the color ramp with `#:palette`. The choices are `'magma` (the default,
also named `'sdr`) for a dark-purple through orange SDR-waterfall style,
`'mmana` for the bright conventional antenna-plot palette,
`'inferno`, `'viridis`, and `'grayscale`. The
legend names the active palette and radial scale. Relative attenuation appears
to the right of its color strip; matching absolute gain in dBi appears to the
left, calculated from the selected component's peak.

MMANA retains its conventional nonlinear tone positions. The other ramps
share stops at -30, -25, -19, -15, -11, -7, -3, -1, and 0 dB. This gives the
first few decibels enough resolution to show main-lobe shape, places midtones
near common sidelobe levels, and reserves the darkest end for deep nulls.

When developing or revising those ramps, use the separate palette laboratory:

```racket
(show-radiation-palette-lab pattern
                            #:palette 'magma
                            #:spherical-grid? #t)
```

Its named-ramp menu and neighbor-constrained sliders move each interior color
stop through the -30 to 0 dB range in 0.1 dB increments. The endpoint colors
remain fixed at -30 and 0 dB, `RESET RAMP` restores the selected definition,
and `COPY STOPS` copies the tuned association list. These experiments do not
alter the ordinary viewer's built-in palettes. The optional spherical grid is
a sparse latitude/longitude net laid just above the radiation surface, useful
for judging whether angular guides improve the sense of depth. Redrawing waits
until a slider has been idle for half a second, and the mesh is built in the
background so dragging remains responsive.

Add `#:color-step 3` to either OpenGL viewer for hard 3 dB color bands instead
of a continuous gradient. A triangle is colored from its average gain, so the
contour precision follows the theta/phi resolution requested from NEC2C. The
legend switches to the same stepped ramp automatically.

The default ARRL radial scale emphasizes the main pattern without making weak
lobes disappear: a point `A` dB below peak is drawn at radius `0.89^(A/2)`.
Use `#:scale 'db` to recover the linear-in-decibels geometry controlled by
`#:floor-db`.

Grounded radiation grids contain an upper hemisphere only. The viewers add a
downward-facing cap across its horizon ring so the display remains a solid
model when viewed from below; the cap is not additional simulated radiation.

A separate lower-left inset displays red X, blue Y, and green Z
orientation arrows without subjecting them to surface occlusion or 3-D depth
clipping. An axis aimed into the camera becomes a labeled bullseye instead of
vanishing. The inset can be hidden with `#:axes? #f`. Beside it, a synchronized
wireframe inset shows the current antenna in the same orientation, always
scaled to contain its complete geometry and with feedpoints marked in red.
Hide that inset with `#:antenna? #f`. Both viewers preserve the full-resolution
result returned to the program; `#:mesh-step` changes only what is displayed.

The model's `impedance` setting controls the reference used for VSWR and
return loss and defaults to 50 ohms:

```racket
(model frequency 446 impedance 200)
```

Every feed retains complex voltage, current, active impedance, admittance, and
power in the returned structures. With multiple feeds, those are active
impedances under simultaneous excitation rather than S-parameters. The
pattern is the combined field.

`nec2c-radiation-grid` also retains one diagnostic snapshot at its frequency:
complex current in amperes and complex linear charge density in coulombs/metre
for every NEC segment, plus the input/radiated/structure-loss/network-loss
power budget and efficiency. For models containing NEC surface patches, it
also retains the complex Cartesian surface-current-density vector in
amperes/metre at every solver patch. The portable HTML report can color both
wires and patches by current magnitude or phase, animate instantaneous current
or charge, and optionally Gouraud-shade patch currents across shared patch
corners while retaining the visible mesh. It also displays the power budget.
Current colors can use a global, selected-wire, selected-coax, or fixed-amperes
reference, with an adjustable logarithmic floor. With `MARKERS / INSPECTOR`
enabled, hover over a wire segment to read its complex current, phase, charge
density, and normalized current; click to pin the box. Port and lumped-load
markers expose their identities, and a load also reports its calculated
impedance, voltage drop, and complex power. Coax shield segments offer a plot
of current magnitude and phase along the feed line, with choke/load positions
marked. Current phase and instantaneous-current direction use a canonical
spatial orientation, so reflected wire geometry does not create a false
180-degree discontinuity; the cyclic phase legend uses the identical hue
mapping. Turn off `MARKERS / INSPECTOR` to hide the markers and disable the
hover and pinned detail boxes together. An ordinary wire segment reports
current and charge rather than a misleading local power figure.
Its 2-D pattern hover readout includes complex
E-theta/E-phi magnitude and phase, relative phase, axial ratio, tilt, and
handedness. Ordinary frequency and gain sweeps suppress NEC's default current
tables; a gain-sweep report requests just one diagnostic snapshot at the chosen
report frequency rather than retaining segment data at every sweep point.

Portable NEC2C reports also request three near-field sections at the selected
frequency by default. The X-, Y-, and Z-normal planes cross at the centroid of
all feedpoints. Each is a 121 by 121 square centered there, at least two
wavelengths wide, and automatically enlarged until every wire extremum has a
full wavelength of margin. Surface-body patch corners participate in those
bounds as well, so large PEC structures cannot be clipped to wire-only limits.
For a grounded model, vertical planes begin at `z=0` and use their samples only
in NEC's physical upper half-space instead of wasting half below ground.
The `NEAR FIELD` report workspace switches among those planes and displays
complex E and H with envelope, Cartesian-component, and instantaneous-phase
views. Its `POWER` modes derive both time-average and instantaneous Poynting
intensity from the co-registered complex E and H samples. Average and animated
instantaneous power vectors can be overlaid on the plane; all heat maps support
linear and logarithmic scales. Instantaneous vectors may reverse locally where
reactive energy moves back and forth, while the average vectors show net power
transport.

The approved native polarization workbench is available directly from the DSL
without generating a report:

```racket
(show-near-field fields #:view 'polarization)
```

This general entry point intentionally requires `#:view`. Polarization is its
first native view; the report's E, H, power, vector, streamline, and volume
displays can be promoted under the same interface in later work.

For a faster experimental loop, the native OpenGL particle workbench reuses an
already-computed near-field result without generating or navigating an HTML
report:

```racket
(define fields
  (nec2c-near-field-planes
   #:planes
   (list (near-field-section #:plane 'xz #:samples '(181 121)))))

(show-near-field-poynting-particles fields)
```

Its default reactive mode subtracts average power flow from instantaneous
Poynting flow, emphasizing energy that moves away from and then back toward the
antenna. Short tracer trails show reversals; amber particles are locally
magnetic-energy dominant, cyan particles are electric-energy dominant, and
pale particles are near the quadrature handoff. Switch the GUI to full
instantaneous or time-average flow for comparison. The particles are moving
visualization probes, not literal packets of RF energy. The default workbench
uses 12,000 GPU-batched, partially transparent probes; overlapping particles
and trails accumulate into a brighter fluid-like stream while isolated probes
remain visually light. `MICRO-JITTER` supplies a small optional visual
diffusion that can dislodge probes from exact stagnation lines, while
`PARTICLE SIZE` changes their screen-space diameter and therefore the apparent
texture of dense flows. Jitter is not part of the electromagnetic solution and
can be set to zero for strictly field-driven advection.

Particle light is accumulated in a floating-point buffer before display. A
Reinhard tone-map shoulder compresses dense overlap instead of clipping it
directly to white, retaining more structure around high-residence regions near
the conductors while leaving isolated outer tracers visible. `EXPOSURE`
controls the amount of accumulated light entering that curve; lower it when a
dense conductor halo dominates the view and raise it for sparse flows. The
result remains a qualitative tracer-density presentation rather than a
calibrated energy-magnitude map.

To make a shareable animation, pause the workbench at the desired camera,
zoom, phase, flow mode, and particle appearance. Set `VIDEO CYCLES` to the
number of complete RF cycles to record, choose `DEGREES / FRAME`, and click
`EXPORT MP4`; the file chooser selects the destination. The default 1° setting
renders 360 frames per cycle, or twelve seconds of video per cycle at 30 fps.
The exporter records the OpenGL scene without the native controls and writes
an H.264 MP4 through the system `ffmpeg` command. Emission, tracer lifetime,
and random-walk diffusion are scaled to RF phase elapsed, so finer sampling
changes temporal smoothness without changing their per-cycle behavior. Because
the capture contains an integral number of cycles, the field phase is
cycle-complete; continuously emitted and diffusing tracers are not forced to
repeat their starting positions. FFmpeg is required on `PATH`.

Samples on or immediately adjacent to wires and PEC patches, inside a closed
PEC body, on the ground plane, or below ground are singular, source-defined,
or outside the physical solution half-space rather than useful free-space
field measurements. The report masks those heat-map cells and excludes them
from the shared color reference, preventing one such sample from making the
surrounding field appear artificially black.

Customize or disable this work at report generation time:

```racket
(write-nec2c-html-report
 sweep "yagi.html" #:pattern sphere
 #:near-fields
 (list (near-field-section #:plane 'xz #:samples '(181 121))
       (near-field-section #:plane 'z #:position 2.0
                           #:x-range '(-15 15) #:y-range '(-15 15))))

;; A lightweight network/pattern report with no near-field solver pass:
(write-nec2c-html-report sweep "yagi-light.html"
                         #:pattern sphere #:near-fields #f)
```

For a complete first-look report using the current model's ordinary defaults,
the one-step form is:

```racket
(html-auto-report "antenna-report.html")
```

This makes a 301-point linear sweep from half an octave below through half an
octave above `model-frequency` (`frequency / sqrt(2)` through
`frequency * sqrt(2)`), makes a 5-degree spherical pattern exactly at the model
frequency, and includes the report's automatic near-field planes. Network
values at the model frequency are interpolated when it falls between sweep
samples. The function returns the completed report path. When any of those
choices need to change, use the sweep, radiation-grid, and report functions
separately as shown above.

For a finer report without constructing the pattern separately, set the shared
theta/phi step in degrees:

```racket
(html-auto-report "antenna-report.html" #:pattern-step 1)
```

An already-computed pattern can instead be handed to the same convenience
function. This avoids another radiation-pattern run and preserves its angular
resolution:

```racket
(define fine-pattern
  (nec2c-radiation-grid #:theta-step 1 #:phi-step 1))

(html-auto-report "antenna-report.html" #:pattern fine-pattern)
```

The automatic sweep and near-field planes are still generated normally. The
supplied pattern's frequency and diagnostics are used in place of the default
5-degree pattern. `#:pattern` and `#:pattern-step` cannot be used together.

Portable NEC2C reports round serialized numeric display data to eight
significant digits, gzip the JSON payload, and embed its base64 representation
in the same HTML file. A current Chrome, Firefox, or Chromium-based Edge browser
decompresses it locally through the standard Compression Streams API. Opening a
report does not upload its contents or require a web server.

The aliases `'x`, `'y`, and `'z` name a plane by its normal; `'yz`, `'xz`, and
`'xy` name the same planes by their contained axes. Missing positions and
ranges retain the automatic feed-centered defaults. NEC evaluates these field
points after solving the segment currents; increasing plane resolution adds
postprocessing time and report size but does not change the wire segmentation
or run a time-domain simulation.

NEC2C ground and antenna height belong in the same declarative model block:

```racket
(model title "20 m dipole"
       frequency 14.1
       ground real
       height half-wave)
```

`ground none` is free space and remains the default. `ground perfect` is an
infinite perfect conductor. `ground real` selects average earth with relative
permittivity 13 and conductivity 0.005 S/m. Use
`ground (real permittivity conductivity)` for measured or chosen soil values.
Conductivity is in siemens per metre.

Grounded decks use NEC's ground-contact geometry mode: a wire endpoint at the
translated Z=0 plane is grounded. Put an endpoint distinctly above zero when
it should remain insulated. Wires below the plane or lying along it are model
errors. Pattern requests become hemisphere-aware automatically: azimuth cuts
cannot be below the horizon, default elevation cuts traverse horizon–zenith–
opposite horizon, and 3-D grids stop at the ground plane.

This supports optimization harnesses that generate a candidate, measure it,
score the returned values, and repeat. The command-line build also has a
programmatic layer:

```racket
(require antenna-turtle/build)

(build-model "candidate.rkt"
             #:output-directory "build"
             #:formats '(nec2c mmana matlab))
```

## 11. Troubleshooting

### `raco: Unrecognized command: antenna-turtle`

From the project directory, run:

```powershell
raco setup antenna-turtle
```

If that fails, verify installation with `raco pkg show antenna-turtle` and
repeat `raco pkg install --auto --link .`.

### `collection not found` for `antenna-turtle`

The package is not installed for the Racket installation used by the current
terminal. Check `where.exe racket` and `where.exe raco`; both should belong to
the same Racket installation.

### LOOP package download failure

Connect to the Internet and run:

```powershell
raco planet install jphelps loop.plt 1 25
raco setup antenna-turtle
```

### `with-wire: wire is already on`

Remove an outer `wire-on` or nested `with-wire`. Scoped drawing deliberately
rejects an already-on wire.

### Unused or misplaced feed error

Ensure `(feed location)` is followed by a nonzero wire-on movement or a
completed point-trace edge. Prefer `(move ... feed location)`,
`(point ... feed location)`, or `(spread ... feed location)` when the feed
belongs directly to that edge.

### Loft MATLAB export rejects geometry

Loft mode currently rejects branch vertices, unequal diameters at a junction,
180-degree reversals, more than one feed, and bends too short for their wire
width. Use NEC2C/MMANA, simplify the junction, or use the ribbon MATLAB output.

## 12. Next Reference

See [API.md](API.md) for signatures, defaults, detailed semantics, model data
structures, and programmatic exporter interfaces.

## 13. Emacs Scheme Mode and Racket Mode Support

The project includes `editors/antenna-turtle-emacs.el`. It teaches
both Emacs Scheme Mode and the optional Racket Mode package how to indent the
scoped macros, and adds theme-aware font-lock faces for:

- Antenna Turtle procedures and exporters;
- DSL macros such as `move`, `point`, `turn`, `spread`, and the `with-*` forms;
- contextual direction words and unit constants;
- emphasized infix operators with muted `{` and `}` delimiters;
- `loop` and its Common Lisp clause words.

Load it from `init.el`, using the actual project location. On Windows:

```elisp
(load "C:/Users/YourName/source/antenna-turtle/editors/antenna-turtle-emacs.el")
```

On macOS, first install the Emacs `racket-mode` package. The native installer
generates a complete machine-specific bootstrap, so the only Antenna Turtle
form needed in `.emacs` or `init.el` is:

```elisp
(require 'antenna-turtle-macos
         "/Users/YourName/source/antenna-turtle/.local/macos/antenna-turtle-env.el")
```

That bootstrap configures Racket Mode with the installed Racket executable,
sets the native solver and library environment, and loads the indentation and
font-lock support from the checkout.

After adding the line, restart Emacs. Loading or reloading the helper refreshes
already-open Antenna Turtle buffers. Its setup command is also available as
`M-x antenna-turtle-setup` (with `antenna-turtle-scheme-setup` retained as a
compatibility alias); re-entering the major mode is unnecessary.

The extension activates font-lock additions only when the buffer starts with
`#lang antenna-turtle`; ordinary Scheme and Racket buffers retain their normal
coloring. Racket Mode is not required merely to load the helper; when installed,
its normal `racket-mode-hook` activates the same Antenna Turtle support.
