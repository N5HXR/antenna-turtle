# Antenna Turtle MCP language and service: design draft

Status: **Draft for design interview; no implementation authorized by this document.**

## Purpose and decisions still open

Give a conversational client a compact, inspectable way to construct antenna
and RF models, check their geometry, run supported simulations, and retrieve
numerical and visual results. Preserve the familiar S-expression style and
reuse Antenna Turtle's modeling semantics wherever they are safe and suitable.
This is a proposed contract, not a claim that the illustrated forms exist.

V1 includes NEC2C and OpenEMS, including two-port OpenEMS S-parameter sweeps.
Both hosting options run on Linux. The private server serves trusted
authenticated users, and the local option runs on the user's machine. ChatGPT
and Codex are the target clients. Models and results persist across calls
within a session with a fixed expiration. Active jobs stop at expiry, and a
new session starts with its own models, jobs, and results. The language
supports broad Racket-like programming inside the sandbox and preserves vetted Antenna Turtle macro
syntax for compatibility with existing examples, review, and export.

| Backend | Proposed v1 coverage | Acceptance fixtures |
| --- | --- | --- |
| NEC2C | Wires, feeds, segmentation and ground, impedance and match sweeps, and far-field patterns | Center-fed dipole and wire Yagi |
| OpenEMS | Wires, solids and sheets, dielectrics and lumped ports, one-port match and far field, and two-port S-parameter sweeps | One-port patch and two-port microstrip |

Use the same tools and schemas for both hosting options. Local Codex can
launch a stdio adapter under the user's Linux account. The adapter connects
to the local service using OS-controlled access, so sessions and jobs can
survive an adapter disconnect until their fixed expiry.

ChatGPT web uses Streamable HTTP with OAuth 2.1 for user authorization. Use
an established, self-hosted OAuth server with locally managed accounts. The
Racket service validates access tokens and binds sessions to the authenticated
principal. Remote Codex can use the same HTTP path. If the endpoint stays
private, use Secure MCP Tunnel where available and verify that the user's
browser can reach the OAuth authorization endpoint. Test the connection in the
intended ChatGPT workspace and on the selected Codex client. See [OpenAI's
MCP authentication guide](https://developers.openai.com/plugins/build/auth)
and [Secure MCP Tunnel documentation](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels).

## Existing foundations and implications

* `antenna-turtle/main.rkt` is a `#lang racket` language with a large export
  surface and optional dynamically loaded native functionality. Its exports
  cannot be made safe merely by hiding a few names.
* `antenna-turtle/lang/reader.rkt` enables tagged curly-brace input, and the
  normal language automatically attempts a local TCP geometry connection.
  Neither the ordinary reader nor that automatic connection should run on
  untrusted submissions.
* The geometry-stream protocol already defines authoritative scene snapshots,
  object IDs, SI coordinates and revisions. Adapt the scene representation;
  do not open its TCP listener or require event replay to inspect geometry.
* NEC2C already has structured machine-result parsing; portable HTML reports,
  measurement abstractions, model-shaker diagnostics, and verification
  examples offer starting points. Availability of individual fields and
  headless rendering still requires implementation investigation.
* Existing examples and `library/` models are useful sources of recipes, but
  ordinary Racket files, imports, and their side effects are not themselves
  safe recipes. Curate and translate them explicitly.

## Trust and execution boundaries

Authentication identifies a caller; it does not make submitted code, model
inputs, generated solver files, native geometry libraries, or backend output
trustworthy. Enforce authorization and resource budgets per principal, and
isolate every evaluation and solver job in an OS-enforced worker boundary.
Treat the language restrictions and worker isolation as complementary layers;
neither an export list nor Racket's namespace alone is a security boundary.

1. The service accepts source as data, parses only the specified grammar,
   validates the entire syntax tree and resource bounds, then evaluates a
   deliberately allowlisted language. No user-selected `#lang`, `#reader`,
   reader graphs, arbitrary reader extensions, host compile-time evaluation,
   reflection, dynamic evaluation, module loading, namespaces,
   unsafe operations, FFI, or access to host objects and capabilities.
2. No user filesystem, environment, network, subprocess, shell, thread,
   place, or GUI access. Deny implicit effects too: live geometry streaming,
   desktop windows, automatic reports, import/export and package discovery.
   Reject unsupported forms before execution, with a source location.
3. Workers run with minimal privileges, no network egress, no host secrets,
   a read-only runtime and a dedicated bounded scratch area. Apply OS-level
   isolation appropriate to the target platform, including limits on CPU,
   wall time, memory, processes, files, disk, and output. The trusted service
   launches a fixed backend executable with a fixed argument schema, never a
   user-provided command, executable, path, environment, or shell fragment.
   Solvers may require internal parallelism: distinguish trusted,
   administrator-limited solver processes/threads from user-created ones.
4. Treat generated inputs and native solvers as hostile-input surfaces. Verify
   executable and configuration provenance, isolate solver processes, cap
   output, parse defensively, and destroy the entire job process tree and
   scratch area on completion, cancellation, timeout or failure. Artifacts
   enter a controlled store through server-generated IDs, not client paths.
5. Limit request bytes, syntax depth and node count, numeric magnitude and
   precision, recursion/steps, collections, geometry objects, segments,
   frequency points, angular samples, mesh cells, solver iterations, artifact
   sizes, concurrent jobs, storage and retention. Validate estimated workload
   before execution and enforce actual limits while running. Exact values and
   admission policy are deployment configuration, exposed as capabilities.
6. Bind opaque handles to the principal and session, authorize every access,
   expire them, avoid cross-tenant caches, and redact secrets and host paths
   from diagnostics. Logs must have retention and access policies; source,
   models and results may be proprietary. Apply transport security, rate
   limits, auditability and credential rotation at deployment.

Isolation guarantees depend on the operating system and deployment. A
concrete implementation must document and test its worker boundary; it must
not advertise a production security guarantee until adversarial testing has
validated it. A single-user local deployment still benefits from these limits.

## Language surface

Define a versioned `antenna-turtle/mcp` language profile, independent of
the host Racket module system. Source is a sequence of expressions; the MCP
request supplies the language version, so `#lang` is unnecessary. Optionally
accept the exact fixed header for file ergonomics, stripped by the service;
reject all other reader directives. Parse a small documented S-expression
grammar with bounded input, standard literals, comments and lists. Do not
invoke arbitrary host reader machinery. Decide separately whether to support
the current curly infix notation with a fixed parser; prefix arithmetic is
always available.

The proposed core supports ordinary definitions and lexical functions,
conditionals, recursion, higher-order functions, iteration, and numeric and
collection operations. Meter recursive calls, allocation, and costly
primitives. Enforce worker memory and wall time limits independently.

Support existing, vetted macro forms such as `model`, `move`, `spread`,
`with-wire`, and the solid-model forms needed for the OpenEMS fixtures.
Preserve source spelling, argument semantics, lexical scope and diagnostics.
Reuse a built-in implementation where its behavior and dependencies fit the
restricted profile. Otherwise lower the same source form to approved internal
operations. Review implicit effects and dependencies separately from hygiene.
Run lowering in the isolated build worker with limits on steps, depth and
output size. Validate the lowered representation before evaluation.
User-defined macros and user-provided compile-time procedures are outside v1.

Keep submitted model source available for review and export during the
session. Port representative examples and check scene equivalence, with
diagnostics identifying any host-only forms that need rewriting. An export to
ordinary Antenna Turtle should use its supported source spellings and identify
any required translation. Preserve the associated analysis options as data so
the exported geometry and simulation setup can be reviewed together.

Turtle state belongs to one build. Pass the validated scene snapshot to
inspection and solver adapters. Validate finite physical values, dimensional
ranges and solver-specific constraints at primitive boundaries.
Document each supported identifier, arguments, units, return type, effects,
limits, errors and backend availability. Unknown forms fail closed.

Token efficiency should come from composable, unambiguous defaults and
domain-specific constructors, not cryptic abbreviations. Proposed sugar may
expand to an inspectable canonical model. For illustration only:

```scheme
(model title "Dipole" frequency 14.2 wire-diameter (* 2 millimeter))
(with-wire (with-scale 0.95 (spread forward half-wave feed center)))
```

This uses current example vocabulary; the exact approved subset and semantics
must be verified. A future compact recipe might be `(dipole #:frequency-mhz
14.2 #:length-wavelengths 0.475)`; parameter units, placement, feed and
segmentation must be explicit in recipe metadata and canonical expansion.
Do not infer physical units from context without documenting the rule.

## MCP interaction model

Tool names and schemas below are logical proposals, subject to the MCP version
and client capabilities chosen for implementation. Advertise exact input/output
JSON schemas and protocol features; do not assume every client supports images,
resource links, progress, resumable streams or asynchronous tasks.

* `capabilities`: language/version, available solvers and versions, limits,
  artifact types, retention, and supported analysis/verification operations.
* `model_build`: accept source and version; return a model handle, immutable
  revision, normalized model summary, warnings and source-located errors.
  A failed build creates no usable partial model. Rebuilding yields a new
  revision; simulation results always reference the precise input revision.
* `model_inspect`: return selectable summary, connectivity, component and
  coordinate tables, spatial checks and optional renderings. Large data is
  paginated or stored as an artifact with an explicit truncation indicator.
* `simulation_submit`: accept a model revision and typed analysis options;
  validate backend support and workload before launching; return a job handle
  and estimate or an actionable rejection. `job_status` exposes queued,
  running, cancelling, completed, failed, cancelled and expired states.
  `job_cancel` reports whether cancellation was accepted and the current state.
  Repeated
  submission needs an optional client idempotency key scoped to the principal.
* `result_get`: select summary, measurements, frequency/angle slices, tables,
  diagnostics or artifact metadata. `artifact_get` returns bounded content or
  an authorized resource reference. Every result states units, conventions,
  solver/model versions, input revision, run settings and completion status.
* `recipes_list` and `recipe_describe`: discover versioned, curated recipes,
  parameter defaults and physical assumptions, with canonical expansions.
  Recipe construction may share `model_build` rather than require another
  specialized tool. Explicitly distinguish estimated values from simulation.

OpenEMS jobs continue after client disconnect. Bind job lifetime to the
server-side workspace, and allow the same authorized session to reconnect,
query or cancel the job. Provide polling as the baseline and MCP progress
notifications where supported. Report the latest stage (queue, mesh, solve,
or postprocess), elapsed time, last update time and, when available, the
current excitation, time step and limit, and energy relative to the stop
criterion. The existing desktop OpenEMS progress view provides a starting
point for the step, energy and excitation fields. Estimated completion is
optional and should carry uncertainty. Use bounded progress history if
offered, with a cursor and a fresh snapshot when the cursor has expired.

Cancellation is idempotent. A queued job can be cancelled immediately.
For a running job, return `cancelling` until the worker and its subprocesses
have exited and resources are released. If completion wins the race, return
the terminal outcome already recorded. Identify any retained completed
excitations as partial data. Include the last stage and workload counters
in the cancellation summary so the client can use preflight and submit a
smaller sweep or a revised model, with new immutable handles. Show any
changed mesh, time-step, or analysis settings alongside the replacement
result so comparisons remain interpretable.

Results remain immutable. Retention, quotas and deletion behavior must be
visible. Structured error
codes distinguish parse, forbidden form, invalid model, unsupported capability,
quota, timeout, cancellation, solver failure and incomplete result; include
safe, actionable diagnostics without reporting failed or partial results as
successful. Handle lifecycle, retries and concurrency need precise schemas.

Bind handles to a logical workspace and its authenticated owner. Assign a
fixed expiration when the session is created and expose it as `expires_at`.
Polling, reconnecting, and active work leave that deadline unchanged. The same
session can resume after a transport disconnect before the deadline.

At expiry, invalidate all model, job, result, and artifact handles, drop
queued work, and terminate running workers and their subprocesses. Block
publication of results once the deadline has passed, including when completion
and expiry race. Reclaim scratch data and session artifacts under the cleanup
policy. A new session token grants access only to the new workspace, even for
the same principal. Clients that need a result after expiry should retrieve
it before the deadline. The configured session duration remains open.

## Results and conversational output

Return a concise machine-readable summary first, with requested metrics and
warnings, followed by optional bounded detail. Provide structured JSON with
named columns and explicit units for impedance (real/imaginary), VSWR,
return loss, gain/directivity and pattern slices where supported. Identify
frequency, angular coordinate convention, reference impedance, polarization,
ground, power normalization and interpolation; never conflate gain with
directivity or omit invalid/missing samples silently. Use stable numeric
schemas and explicit null/reason for unavailable values; no NaN/Infinity JSON.

Offer CSV or NDJSON artifacts for large numerical tables. Use static SVG as
the primary visualization format for plots and geometry. Generate consistent
XY, XZ and YZ orthographic projections with named axes, a shared scale, and
feed and port annotations. Supply the underlying geometry summary alongside
the SVG. Use fixed 2D radiation cuts whose frequency, angle convention and
plane are stated in the output. Provide quantitative values with each plot.
The v1 visualization surface is limited to static 2D views. Numerical
spherical pattern data remains available where supported.

Serve SVG as an authorized `image/svg+xml` artifact, with optional direct
UTF-8 text for small views. Establish how ChatGPT and Codex can display or
download it during interoperability testing. Provide a compact text summary
and numerical fallback in each client. Use only server-generated SVG with
escaped labels and fixed drawing primitives. Exclude scripts, external
resources, event handlers and embedded HTML from SVG output.
HTML reports can be optional downloadable artifacts, subject to safe content
handling. Server-generated artifacts have MIME type, byte size, expiration,
and integrity metadata. No direct path or arbitrary URL supplied by the model.
Large outputs require size caps, pagination or chunks and explicit completeness
markers. Streaming means bounded progress/events and artifact retrieval; it
does not assume clients consume arbitrary live byte streams. Define sequence,
resume and backpressure behavior only for a transport that actually supports
them. Loss of progress messages must never corrupt the final result.

For OpenEMS two-port sweeps, return the complex S11, S21, S12 and S22 for
each requested frequency. Include the ordered port names, per-port reference
impedances, and the convention that Sij is the response at port i for
excitation at port j. Report each required excitation's completion status.
When one excitation fails, identify the missing terms with reasons and mark
the matrix incomplete. Validate term ordering and phase using the through-line
fixture, with tolerances established from a converged run.

Estimate work before admission using backend-specific inputs. For NEC2C,
report segment count, frequency count and requested angular samples. For
OpenEMS, include estimated mesh cells, time-step limit, excitation count and
requested field outputs. Offer mesh preflight when an estimate needs refinement.
If a request exceeds budget, return the controlling limit and the estimates
that informed it so the client can offer a smaller sweep or a draft profile.
Report actual mesh and solver settings alongside completed results.

## Geometry and result verification

Separate three claims: source accepted, geometry matches intent, and physics
results are credible. Passing one does not establish the next.

* Return SI bounding box, units, coordinate frame, wire count/length/diameter,
  segmentation, named feeds and loads, endpoints, and connected components;
  include ground and model frequency. Report vertex snapping tolerance and
  distinguish physical junctions from geometric crossings and near misses.
* Provide bounded named object/edge tables and queries for distances,
  orientation, symmetry, connectivity, feed placement, overlaps and gaps.
  Expose tolerances and the exact semantics of each check, including when
  geometric intersection is not an electrical connection. Checks must return
  pass/fail/unknown with evidence; avoid treating heuristics as proofs.
* Support optional explicit assertions about intent, such as two symmetric
  arms, a feed at their common center, or a target bounding dimension. These
  are caller-provided expectations, not inferred correctness claims. A
  canonical scene snapshot and orthographic views allow human inspection.
* Validate solver preconditions and report segmentation, ground assumptions,
  numerical warnings, missing measurements and backend capability limits.
  Optional convergence runs and the existing model-shaker approach can test
  sensitivity within bounded budgets; clearly distinguish physical changes
  from numerical changes. Compare with analytical fixtures or a second solver
  only where assumptions and tolerances match. Agreement is evidence, not a
  guarantee of physical correctness.

## Documentation and milestones

The [implementation plan](MCP-IMPLEMENTATION-PLAN.md) defines the build order
and the user acceptance procedure for each milestone.

Publish a short client-oriented reference with a capability discovery workflow,
grammar, units and conventions, allowlisted signatures, errors, limits, small
complete examples, recipes, inspection and result interpretation. Include
examples of both failure and correction, and a versioned machine-readable
catalog suitable for MCP resource discovery. Use `examples/` as the primary
source of recipe ideas and candidate fixtures. Some examples reflect earlier
versions of the API. Select representative examples after checking their
forms against the current package, and record the source path, physical
assumptions, and any adaptation. The backend fixture table gives initial
candidates. A center-fed dipole, vertical, and simple Yagi are recipe
candidates. Templates expose assumptions and expand to inspectable models
with explicit solver settings.

Carry over geometry and analysis intent from older examples. Translate forms
with a clear current equivalent, and describe solver options through the MCP
analysis schema when a local example uses GUI, export, or other desktop
operations. If an example has no clear current equivalent, or a port would
change geometry, feed behavior, units, or analysis semantics, bring the
specific example and design choices to the user before adopting the change.

Build the language, macro expansion, isolation and geometry inspection
foundation first. Develop NEC2C and OpenEMS adapters against the same job and
result contracts. The v1 release gate includes both adapters, two-port results,
curated recipes, verification, client documentation, and end-to-end tests for
both Linux deployment options.

Acceptance for a future release includes forbidden-reader and capability-escape
tests, CPU/memory/output exhaustion and cancellation tests, cross-principal
access tests, representative geometry/connectivity assertions, known solver
fixtures with explicit tolerances, artifact and client interoperability tests,
and accurate reporting when a backend or requested output is unavailable.
Exercise the same build, inspect, submit, poll and retrieve workflow in ChatGPT
and Codex. Cover reconnection within the same session, rejection of expired
handles, recursive models, existing macro syntax, and expansion limits. Test
expiry with queued and running jobs, including completion at the deadline
and access attempts from a fresh session belonging to the same principal.
Compare an ordinary-language fixture with its restricted-language port at the scene
level before comparing solver results. For OpenEMS, verify a failed second
excitation leaves the completed first excitation identifiable in the result.
Disconnect during a run, reconnect, query live progress, cancel, and submit
a reduced workload. Verify that the cancelled process tree exits and that
SVG artifacts and text fallback identify the view and model revision.

## Interview decisions

1. Which outputs and verification questions matter most: geometry topology,
   feed impedance/sweeps, radiation, near field, reports, or others?
2. What initial session duration, job time limits and concurrent job budgets
   fit the intended Linux deployments?
