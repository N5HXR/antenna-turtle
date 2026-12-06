# Model Shaker — Revision 2 Specification

Status: **Ready for milestone implementation and user acceptance testing**

## 1. Purpose

Add a deterministic robustness-audit facility that reruns the current Antenna
Turtle wire model under small, controlled perturbations using a selected
simulation engine. The report answers:

> Does the modeled result remain substantially stable when numerically or
> physically insignificant details are changed?

The shaker is a diagnostic tool, not an optimizer and not a proof that a model
is correct. Stability increases confidence; instability identifies a model,
feed, or requested measurement that needs closer inspection.

### 1.1 Relationship to the optimizer substrate

The optimizer now provides the common experimental substrate that did not
exist when Revision 1 was written: typed measurements and attachments,
proposals with provenance, successful and failed trials, cohorts, seeded
strategies, experiment stores, and generic reporting support. Model Shaker
must reuse those types rather than introduce a parallel result system.

This is an implementation relationship, not a conceptual one. A shaker audit
does not optimize, rank, select an incumbent, or apply a fitness policy. Its
public result is a `model-shake-audit`, with baseline and variant vocabulary.
Internally, its baseline and randomized realizations are ordinary experiment
trials stored in an `optimization-experiment`. This gives future in-memory and
SQL stores one representation for expensive solver work without exposing
optimization terminology in the easy API.

Each accepted or rejected realization has a stable, backend-independent trial
ID. The private candidate may contain only a deterministic variant index; the
complete perturbation recipe belongs in proposal provenance and trial
metadata. A seed plus variant index must reproduce the same proposed geometry
without depending on which earlier variants were rejected.

## 2. Initial scope

The public design is engine-agnostic. The first argument selects a backend:

```racket
(model-shake 'nec2c ...)
(model-shake 'openems ...)
```

Common physical perturbations and result summaries belong to the model-shaker
layer. Numerical perturbations and some measurements are capabilities of the
selected engine. Unsupported requested capabilities produce a clear error;
the front end does not silently substitute a different experiment.

The first useful release should support two explicitly distinct classes of
perturbation.

### 2.1 Numerical perturbations

These preserve the authored physical geometry:

- bounded stochastic wire-segmentation changes.

Revision 1 proposed a random frequency offset as a second numerical
perturbation. Revision 2 removes it: changing frequency and geometry in the
same randomized trial confounds two causes. A custom measurement may instead
run a small sweep on each installed realization and retain that sweep as an
attachment. That directly reveals resonance movement without changing the
meaning of the variant.

Revision 2 does not move excitation away from the authored feedpoint or change
its authored formulation. Feed perturbations are deferred unless experience
demonstrates a need.

### 2.2 Physical-tolerance perturbations

These intentionally alter the already-constructed wire scene within explicit
bounds. Physical shaking is a core part of the first useful feature, not a
requirement that the programmer rewrite geometry construction as a function.

Initial physical perturbation families should include:

- displacement of existing wire vertices and junctions;
- small changes to wire length and endpoint position where constraints allow;
- transverse bow or kink applied to nominally straight conductors
  ("non-straightening").

Revision 2 does not vary wire diameter. Diameter tolerance is a distinct
manufacturing property and may be added later as an explicit perturbation.

Excursion is based primarily on a percentage of each baseline edge explicitly
authored by the DSL, not its solver segment length and not wavelength. An
authored edge is one `move`/`spread` operation, or one line between consecutive
`point` calls in a `with-points` scope. Subdivision introduced later by NEC2C,
OpenEMS conversion, rendering, or any other model-generation phase does not
change the physical tolerance scale. This keeps short feed networks and
phasing details on an appropriate scale. An optional absolute cap may prevent
unusually long authored edges from receiving implausibly large excursions.

Revision 2 exposes this as one dimensionless physical-severity parameter,
`#:degree`. A value of `0.01` permits physical excursions up to one percent of
the applicable authored-edge length. This is deliberately a literal fraction,
not an opaque `low`/`medium`/`high` preset.

The default degree is `0.01`.

- An interior bow or wander point uses the length of its originating authored
  edge.
- An existing vertex or junction uses the shortest incident authored edge,
  preventing a long element from imposing an excessive movement on a small
  attached feed structure. Any protected incident edge fixes that vertex
  entirely.
- An optional `#:maximum-excursion` caps the resulting physical distance in
  metres.
- Revision 2 has no absolute excursion floor.

Existing movable vertices use isotropic offsets sampled uniformly by volume
inside the permitted three-dimensional ball. A bow midpoint uses an offset
sampled uniformly by area inside the permitted disk perpendicular to its
baseline edge. Sampling independent Cartesian coordinates from a box is not
used, because it over-represents corner directions and permits a larger
diagonal excursion than the stated bound.

`#:maximum-excursion` defaults to `#f`, meaning no absolute cap. The programmer
may supply a cap for models containing unusually long authored edges.

`#:degree` controls physical geometry only. Engine-specific numerical shaking,
such as NEC2C segmentation bounds, remains explicit so the same degree never
acquires different hidden meanings across engines.

Physical perturbations operate on a frozen copy of the current generated wire
scene. They require no knowledge of the turtle program or its construction
parameters. Moving a junction moves every incident conductor endpoint and
attached component together. A perturbation that would disconnect or reconnect
the model is rejected unless a future API explicitly requests a
topology-changing experiment.

This boundary is intentional. Ratios, taper rules, symmetry constraints, and
other relationships used to construct an optimized nominal design are not
available to the shaker and must not be reconstructed. Manufacturing errors
such as inaccurate cuts, off-center mounting, skew, and bent conductors do not
generally preserve those design relationships. Parameter-space neighborhood
testing belongs to the optimizer; Model Shaker tests the frozen physical
realization produced by it.

Non-straightening may insert degree-two intermediate nodes into a conductor and
replace one straight edge with a connected polyline. This is considered
topology-preserving: the perturbed graph must be homeomorphic to the baseline
graph after degree-two subdivision vertices are suppressed. The original wire
scene remains unchanged.

Revision 2 inserts one midpoint into each eligible authored edge and displaces
it randomly within the edge's bounded excursion. This intentionally favors a
small, explainable kink model over a more elaborate synthetic smooth curve.

## 3. Required invariants

Every accepted variant must satisfy all of the following.

### 3.1 Electrical topology

- The conductor connected-component count is unchanged.
- The conductor graph is unchanged up to subdivision or removal of degree-two
  nodes introduced solely to represent curvature or wander.
- Every feed, port, load, transmission line, transformer, and network
  attachment remains attached to the same logical conductor node or edge.
- Coincident endpoints that form one authored junction are moved as a unit.
- A moved junction retains its baseline degree and incident-edge identities.
- No new conductor contact or intersection is introduced.
- No existing conductor contact is lost.

The baseline graph is extracted once from the frozen generated wire scene.
Variants are checked against that graph before the selected solver is run.
Graph identity should use stable wire and attachment identities where
available; geometric proximity is only the fallback used to discover a
baseline junction.

Each baseline edge retains provenance through any subdivision so loads, feeds,
ports, and per-wire settings can be mapped to the correct variant edge or
sub-edge. Attachments located in the interior of a wire become protected
topology nodes before perturbation.

### 3.2 Geometric validity

- No wire has zero or negative usable length.
- Wire radius and NEC2C thin-wire validity checks still pass.
- No element crosses below the configured ground plane.
- Baseline ground-contact points are fixed in the initial implementation. A
  point above ground may not be perturbed onto or through the ground plane.
- Programmer-declared fixed points, axes, planes, and dimensional bounds are
  respected.
- The complete variant stays inside any requested model envelope.

Invalid candidates are recorded as rejected variants with a reason. They are
not silently clipped, because clipping biases a perturbation distribution and
can collapse distinct candidates onto the same geometry.

Moving ground contacts—especially their relative spacing in models with more
than one contact—may be a useful future physical-tolerance experiment. It is
explicitly deferred until its ground and attachment semantics are understood.

### 3.3 Reproducibility

- Physical variants are generated by a seeded pseudo-random process.
- Every audit records its seed. Supplying the same seed, baseline model, engine,
  and options reproduces the same candidate geometries.
- If the programmer omits a seed, the shaker generates one and makes it
  prominent in the result and report.
- Every variant records its complete perturbation description and generated
  NEC artifact metadata.

Random choices use domain-separated deterministic substreams derived from the
audit seed, variant index, perturbation-family name, and stable entity ID.
Consequently, rejection of one variant, addition of a later perturbation
family, or iteration-order changes do not reshuffle unrelated offsets in
already defined variants. The segmentation factor has its own engine-specific
substream.

Physical offsets are sampled uniformly inside their permitted bounds. Each
physical variant perturbs all eligible geometry simultaneously, approximating
one imperfect realization of the complete antenna rather than isolating one
geometric cause at a time.

Each requested variant also receives one stochastic, engine-specific
segmentation choice. Segmentation is sampled within documented conservative
bounds rather than expanded as a Cartesian product. The same shaken geometry
and segmentation choice are available to the complete measurement callback.
If that callback measures several frequencies, it must reuse the installed
variant rather than generate a separate geometry for each frequency.
Increasing `#:variants` or performing another seeded run increases sampling
confidence without changing the meaning of one variant.

## 4. Measurements and comparisons

The measurement callback returns the existing optimizer `measurements` value.
Every scalar quantity is an ordinary named `metric`, and expensive or
structured solver products are ordinary `attachment` values. This keeps
custom investigations first-class: the shaker neither defines all possible
metrics nor needs to understand a user-defined metric in order to retain,
summarize, or export it.

The built-in NEC2C measurement extends the existing `nec2c-metrics` catalog
(`gain`, `realized-gain`, `front-to-back`, `front-to-side`, `return-loss`, and
`vswr`) with the diagnostic quantities listed below. The radiation-grid
diagnostics already contain feedpoint and power data, so the default should not
perform a redundant solver pass. Pattern, run, and diagnostics products remain
attachments. More specialized audits may return any `measurements` value from
their callback. Metrics unavailable for a particular realization use the
existing `metric-unavailable` representation rather than a shaker-specific
sentinel.

The common result model records measurements supported by the selected engine.
At minimum, each successful NEC2C run records:

- complex impedance, including resistance, reactance, and magnitude;
- complex admittance, including conductance, susceptance, and magnitude;
- the change in conductance and susceptance separately;
- equivalent shunt-capacitance shift when that interpretation is meaningful,
  using `delta-C = delta-B / (2 pi f)`;
- VSWR at the configured reference impedance;
- maximum gain and, when requested, selected pattern samples;
- average-gain-test result where applicable; and
- available input/radiated/lost-power quantities and closure error.

Maximum gain and AGT use a 5-degree theta/phi grid by default. Engine-specific
resolution options may request a finer grid for narrow-beam antennas.
Because AGT is derived from the same radiation grid needed for maximum gain,
it is included by default where the engine and model support it. Available
power-balance quantities are likewise retained by default when they do not
require a separate expensive solver pass.

The summary should emphasize spread and worst excursion rather than collapse
the audit into a single opaque score. The shaker does not assign a fitness
score or label the model `stable` or `sensitive`; those judgments depend on the
model's purpose and acceptable engineering tolerances. Suggested headline
results are:

- median, minimum, maximum, and maximum deviation from baseline;
- enabled perturbation families and their realized magnitudes;
- requested and completed valid-variant counts;
- total attempt count; and
- geometry-rejection, export-failure, and solver-failure counts with reasons.

The raw trials and attachments remain inspectable so the programmer can apply
a different judgment without rerunning the solver.

Revision 2 does not add a second multidimensional metric model for frequency.
A custom band measurement should return scalar headline metrics (for example,
worst return loss or minimum gain) and retain its sweep as an attachment.
Auditing several independent frequencies may also be expressed as separate
audits. A later band helper may standardize this convention without changing
the underlying trial representation.

## 5. Proposed programmer interface

The easy form snapshots the current constructed model and delays its
`#:measure` expression so that it is evaluated once for the installed baseline
and once for every valid variant:

```racket
(define audit
  (model-shake
   'nec2c
   #:frequency 14.1
   #:segment-count-range '(1.0 2.0)
   #:degree 0.01
   #:maximum-excursion 0.02
   #:variants 24
   #:seed 314159))

(model-shake-report audit)
```

`model-shake` is therefore a syntactic convenience, like the optimizer easy
mode, rather than an ordinary procedure whose measurement expression would be
evaluated too early. The measurement expression must produce a `measurements`
value. It may use any public measurement API and may return custom metrics. If
`#:measure` is omitted, the backend supplies its standard audit measurement at
the current model frequency; `#:frequency` overrides that frequency for the
NEC2C default.

The expert layer is an ordinary procedure:

```racket
(run-model-shake
 'nec2c
 #:measure (lambda (variant) (measure-current-model variant))
 #:variants 24
 #:seed 314159)
```

The callback receives a transparent variant descriptor containing the trial
ID, variant index, baseline flag, realized perturbations, and engine-specific
choices. The corresponding scene is already installed while the callback is
running. This supports custom diagnostics without requiring the callback to
understand snapshot installation.

The Revision 2 call surface is:

```racket
(model-shake
 engine
 [#:measure measurement-expression]
 [#:frequency frequency-mhz]
 [#:degree fraction]
 [#:maximum-excursion metres-or-#f]
 [#:segment-count-range (list minimum-factor maximum-factor)]
 [#:variants successful-count]
 [#:attempt-limit total-count]
 [#:seed exact-integer]
 [#:silent? boolean]
 [#:color? (or/c boolean? 'auto)])
```

`#:measure` and `#:frequency` are mutually exclusive in Revision 2. An
omitted `#:attempt-limit` means ten times `#:variants`. Output behavior and
automatic Emacs color detection match the optimizer.

`model-shake-audit` exposes its engine, seed, requested-success count, attempt
limit, baseline trial ID, variant trial IDs, options, and underlying
`optimization-experiment`. Convenience accessors return the baseline trial,
all attempts, successful variants, and failed/rejected attempts without
copying their data. `model-shake-variant` exposes the trial ID, deterministic
index, baseline flag, physical perturbation plan, and engine-specific plan.
The trial remains the sole owner of measurements, attachments, status, and
failure details.

The default input is the current constructed scene, consistent with other
Antenna Turtle measurement operations. The programmer does not have to provide
a builder function, parameter database, named geometry, or optimizer campaign.
The exact original scene is restored after every attempt and when the audit
returns or raises. The programmer may immediately continue using the authored
model.

Scene capture is an extensible protocol, not merely a copy of
`current-antenna-model`. The core wire snapshot preserves shared vertex
identity, stable edge identities, feed information, coatings, materials,
edge-local maximum segment lengths, path marks, and shaker annotations.
Modules that own auxiliary state—lumped elements, ports, transmission lines,
networks, coax definitions, and later solid geometry—register snapshot,
installation, validation, and restoration providers. A requested backend must
reject an unsupported scene feature before the baseline solver run; it must
never silently omit that feature from variants.

`#:variants` means successful solver results. When generated geometry is
invalid or a solver/export attempt fails, the shaker records the failed attempt
and continues sampling until it obtains the requested number of valid results
or reaches a bounded attempt limit. By default, the dead-man limit is ten times
the requested variant count. Failure frequency is itself reported evidence;
repeated rejection may reveal a model with little geometric margin or an
unsuitable perturbation degree.

The unshaken baseline is an additional result and does not consume one of the
requested variants. Thus `#:variants 24` requests one baseline plus 24 valid
shaken constructions.

Backend-specific keywords are validated by that backend. Documentation for
each engine lists its accepted options. An option unsupported by the selected
engine is an error rather than being ignored or approximated.

For NEC2C, Revision 2 treats segmentation as a stochastic variable. The
default range is the baseline through twice the baseline segment count. The
shaker refines but does not coarsen the programmer's selected discretization:
divergence under refinement is the actionable evidence. One global stochastic
factor is applied to every authored edge's baseline count, preserving relative
edge-local segmentation policies, then adjusted for feed-placement
requirements, parity rules, and other legality constraints. No variant may
exceed twice the baseline count by default. The factor and exact realized
segment counts are retained in every run result. The authored feedpoint and
source formulation are unchanged.

`#:frequency` selects the frequency for the standard NEC2C audit measurement.
Supplying it together with a custom `#:measure` is an error. The prior
Revision 1 `#:frequencies` form is deferred in favor of custom measurements or
separate audits until a band-result convention has proved useful in practice.

```racket
(model-shake 'nec2c #:frequency 14.1 #:degree 0.01)
```

### 5.1 Optional protection of sensitive structures

Automatic shaking will sometimes expose real sensitivity in closely spaced
structures such as parallel feed lines. That is normally useful evidence, not
an error. However, a programmer may know that a particular assembly is rigid,
commercially manufactured, or outside the intended tolerance experiment.

The smallest opt-out follows the existing `with-max-length` precedent by
recording out-of-band metadata on authored edges created in a lexical scope:

```racket
(without-shaking
  (from-here
    (with-wire (move down feed-line-length)))
  (from-here
    (move right spacing)
    (with-wire (move down feed-line-length))))
```

`without-shaking` prevents physical geometry perturbations of those authored
edges. The protection annotation is stored out of band by authored edge
identity, parallel to the existing edge-local segmentation database used by
`with-max-length`; it does not alter the historical public wire-edge shape.
The same principle applies to authored point-trace lines when they participate
in a shaker-supported wire model.

The annotation protects geometry only. It does not prevent engine-specific
numerical perturbations such as segmentation changes. An endpoint shared by a
protected and movable edge is fixed, so the movable edge remains connected to
the protected structure.

A possible future rigid-group form could preserve all internal distances
inside a scope while allowing the assembly to translate or rotate as a unit.
This would model uncertain placement without disturbing accurately controlled
parallel-line spacing. It is deliberately deferred so the first implementation
has only ordinary and protected geometry paths.

Physical perturbations should be bounded globally and may later accept local
exceptions for protected or unusually tolerant regions. One possible future
shape is:

```racket
(with-shake-constraints
  ([ground-contacts #:fixed? #t]
   [junctions #:within 0.01]
   [straight-edges #:wander 0.01]
   [all-points #:above-ground? #t])
  (model-shake 'nec2c ...))
```

This syntax is illustrative. The constraint and parameter-binding vocabulary
requires review before implementation. Fractional values in this example mean
a fraction of authored edge length; `0.01` is one percent.

## 6. Presentation

The first presentation can be a textual report plus transparent Racket result
structures. The report should:

1. identify the baseline;
2. show the perturbation matrix actually run;
3. identify the numerical and physical perturbations enabled in the audit;
4. compare `G` and `B` as prominently as `R` and `X`;
5. retain sweep attachments when the measurement callback investigates
   resonance shifts; and
6. identify invalid, export-failed, and solver-failed attempts without treating
   them as poor electrical results;
7. report failure counts and rates separately from successful measurement
   statistics; and
8. avoid a composite score or qualitative robustness label.

Revision 2 also provides ordinary Racket Plot views built from the same typed
result data. They should reuse existing plot styling and machinery rather than
introduce a new GUI framework. Text output remains complete enough for
headless use. A future band measurement helper may add
baseline/median/range plots versus frequency without changing the audit result
type. HTML and richer interactive presentation remain later work.

Computation and presentation remain separate:

```racket
(define audit (model-shake 'nec2c ...))
(model-shake-report audit) ; textual tables
(show-model-shake audit)   ; plots
```

Scalar metric plots show every valid variant point plus the baseline. Built-in
NEC2C metrics use stable semantic Y-axis ranges which expand, but do not
contract, when observations exceed their conventional domain. This prevents a
small numerical spread from looking artificially dramatic and makes separate
audits visually comparable. Callers may request tight data bounds or supply an
explicit range for unusual investigations; unknown custom metrics remain
data-scaled by default.

## 7. Development milestones

Implementation proceeds in small user-accepted milestones. Each milestone has
an executable acceptance exercise in addition to unit tests.

The internal runner uses two ordinary optimizer stages. A one-proposal manual
stage records the unshaken baseline. A private adaptive `shaker-strategy` then
proposes monotonically increasing variant indices, observes trial outcomes,
counts successful variants, and stops at either the requested success count or
the attempt budget. It has no fitness policy, predictions, acquisition score,
or incumbent. The strategy SPI therefore supplies lifecycle and persistence
without pretending that robustness auditing is optimization.

The implementation is divided by responsibility:

- `model-shake.rkt`: public audit/variant values, easy macro, expert runner,
  and experiment orchestration;
- `model-scene-snapshot.rkt`: provider registry, immutable capture,
  installation, restoration, and capability validation;
- `model-shake-geometry.rkt`: seeded physical plans, topology checks, and
  rejection details;
- `model-shake-nec2c.rkt`: segmentation choices and the standard NEC2C audit
  measurement; and
- `model-shake-view.rkt`: summaries and plots.

These names describe intended boundaries rather than a requirement to expose
additional public modules.

### Milestone 1 — Experiment shell and deterministic plan

- Add `model-shake-audit` and `model-shake-variant` public values.
- Build baseline and variant proposals on the existing experiment store.
- Accept synthetic measurement callbacks; record successes, unavailable
  metrics, callback failures, seed, provenance, and attempt counts.
- Demonstrate that the same seed produces the same perturbation descriptors,
  including after an earlier proposal is rejected.

User exercise: run a no-solver audit whose callback returns two synthetic
metrics, inspect the live per-trial output, silence it, and compare two seeded
runs.

### Milestone 2 — Safe scene snapshot and restoration

- Add the extensible scene-snapshot provider protocol.
- Implement the plain wire/feed provider, preserving shared junctions, IDs,
  feeds, coatings, materials, max-length metadata, path marks, and protection
  annotations.
- Install a cloned scene only within an attempt and restore the exact original
  scene under success, rejection, and exception paths.
- Detect auxiliary state that has no provider and fail before simulation.

User exercise: snapshot a small fed Yagi, install a visibly displaced clone,
confirm junction sharing and metadata, then confirm `show-model` still displays
the untouched authored model after the exercise.

### Milestone 3 — Physical perturbations and validation

- Implement seeded bounded displacement of eligible vertices/endpoints.
- Preserve connected components, junction degrees, feed attachment, protected
  points, ground clearance, and the configured envelope.
- Record complete realized offsets and rejection reasons.
- Add `without-shaking` for wire geometry.

User exercise: shake the example Yagi at an exaggerated degree for visual
inspection, then at a realistic degree; confirm protected geometry remains
fixed and invalid intersections or ground crossings are rejected.

### Milestone 4 — NEC2C numerical shaking and real measurements

- Apply the seeded 1x–2x segmentation refinement through cloned edge-local
  segmentation metadata while preserving legality and feed placement.
- Run the standard NEC2C audit measurement and retain its attachments.
- Continue until the requested successful-variant count or dead-man limit,
  recording export and solver failures independently from bad electrical
  values.

User exercise: run a small 915 MHz Yagi audit and inspect gain, return loss,
front-to-back, and front-to-side distributions; repeat it with the same seed.

### Milestone 5 — Reports and plots

- Print each completed attempt as it runs, with `#:silent?` and `#:color?`
  behavior matching optimizer output.
- Summarize baseline, median, minimum, maximum, maximum baseline deviation,
  valid/attempt counts, and failure classes for arbitrary numeric metrics.
- Add ordinary Racket Plot views without introducing another GUI framework.
- Keep the audit and underlying trials directly inspectable.

User exercise: compare a known low-spread dipole with a deliberately sensitive
fixture and verify that the report exposes the difference without assigning a
qualitative verdict.

### Milestone 6 — Bow, attachments, and release hardening

- Add provenance-preserving midpoint bow/non-straightening.
- Add snapshot providers for lumped elements, ports, transmission lines, and
  wire networks required by NEC2C models.
- Validate complete topology and attachment identity across subdivision.
- Document custom measurement callbacks and the deferred multifrequency
  convention.

User exercise: audit one bent-wire model and one model with an auxiliary
attachment, verify both remain electrically connected, and inspect the
generated NEC artifacts.

Implementation note: a bowed authored edge becomes a two-edge path with one
inserted degree-two vertex. Both children retain the authored edge ID as
explicit provenance while receiving distinct installed edge IDs and ordered
part indices. Engine segmentation targets continue to apply to the complete
authored path. Center feeds move to the shared midpoint as an endpoint feed;
differential port fixtures remain straight and single-segment. Auxiliary scene
providers rebuild lumped elements, ports, TL/NT networks, and coax declarations
against the installed graph rather than retaining references into the authored
graph.

### Milestone 7 — Easy form and release integration

- Add the public `model-shake` syntactic convenience promised by the API,
  evaluating `#:measure` once inside every installed realization.
- Retain `run-model-shake` as the expert callback layer for code that needs the
  variant descriptor.
- Convert the small NEC2C Yagi acceptance example to the easy form and run the
  complete regression suite before release.
- Add a combined measurement overview with metric-specific colors, baseline
  references, variant points, and a shared axis large enough for every series.
- Verify the public language exports, API examples, deterministic rerun, and
  exact authored-scene restoration together rather than only in private-module
  tests.

User exercise: run `examples/model-shake-nec2c.rkt` unchanged, inspect its live
trial output and three standard plots, rerun with the recorded seed, and
confirm that the concise form leaves the authored three-element Yagi in place.

### Milestone 8 — Reproducibility and sensitivity acceptance

- Generate a fresh seed when `#:seed` is omitted and print the complete replay
  instruction before the first expensive simulation.
- Retain the effective seed in the audit and experiment metadata, while
  preserving exact deterministic behavior for explicit seeds.
- Add a solver-backed comparison exercise that applies the same perturbation
  sequence to a well-segmented reference and a deliberately coarse model.
- Use ordinary reports and open metrics—including separate conductance and
  susceptance—to expose numerical sensitivity without inventing a robustness
  score or qualitative verdict.

User exercise: run `examples/model-shake-segmentation-sensitivity.rkt`, compare
the two report spreads, and rerun either audit with its printed seed to verify
that the same physical and segmentation plans are recovered.

## 8. Non-goals for the Revision 2 build

- automatic geometry repair;
- topology-changing experiments;
- unconstrained movement of model coordinates;
- full-factorial, genetic, or adaptive search;
- automatic selection of the "correct" variant;
- reconstructing or replacing the programmer's current geometry;
- redesigning optimizer measurements, trials, strategies, or stores;
- implementing the future SQL experiment store;
- implementing OpenEMS physical shaking before the NEC2C path establishes the
  scene protocol;
- a custom interactive GUI or polished HTML reporting; and
- claiming agreement between solvers proves physical correctness.

## 9. Acceptance criteria

- Repeating an audit with the same explicit or recorded seed produces the same
  variants and results, within solver numerical tolerance.
- Rejection or failure of one variant does not change any later variant
  proposed from the same seed and index.
- The exact authored model and all supported auxiliary state are restored
  after every attempt and after the complete audit.
- Unsupported scene state is rejected before a baseline simulation rather
  than being silently omitted.
- Every excitation formulation remains attached to the feedpoint specified by
  the authored model.
- Segmentation changes preserve attachment identity and produce legal NEC2C
  decks.
- A deliberately disconnected or newly intersecting test variant is rejected
  before the solver runs.
- A straight-edge-wander variant inserts only provenance-linked degree-two
  nodes and remains homeomorphic to the baseline conductor graph.
- A ground-crossing physical test variant is rejected rather than clipped.
- The report makes a primarily capacitive feed-model discrepancy recognizable
  through the separate `G`/`B` comparison.
- A known low-spread reference model and a deliberately
  segmentation-sensitive model are visibly different in their reported
  measurement spreads without the shaker assigning either model a qualitative
  label.
- A real Yagi audit reports arbitrary existing optimizer metrics without a
  shaker-specific metric catalog or conversion step.

## 10. Revision 2 defaults

- engine selected explicitly by the first argument to `model-shake`;
- current model plus either the backend's standard audit measurement or a
  custom `#:measure` expression;
- 24 valid shaken variants plus one unshaken baseline;
- at most ten times the requested variant count in total attempts;
- seeded uniform bounded random physical perturbations;
- `#:degree 0.01` and `#:maximum-excursion #f`;
- all eligible geometry shaken simultaneously;
- ground contacts and `without-shaking` scopes fixed;
- one displaced midpoint per eligible authored edge;
- unchanged wire diameter, feedpoint, and feed formulation;
- NEC2C segmentation refined by one global stochastic factor from 1× through
  2× baseline, never coarsened;
- existing `measurements`, `metric`, `metric-unavailable`, and `attachment`
  values used without conversion;
- the standard NEC2C audit metric catalog and its normal angular resolution
  used when `#:measure` is omitted;
- no composite score or qualitative robustness verdict; and
- separate text and Racket Plot presentation functions.
