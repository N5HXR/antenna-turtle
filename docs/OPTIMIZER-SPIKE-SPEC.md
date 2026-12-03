# Optimizer Framework Development Spike

Status: approved; Milestones 1-7 accepted; solver-backed examples validated

Planned branch: `feature/optimizer-framework`

## Purpose

Provide a reusable optimization substrate for parameterized antenna models
without forcing every investigation to hand-write nested loops, result lists,
ranking bookkeeping, and report assembly.  The substrate must remain
inspectable enough for deep investigations while supporting a later
`auto-optimize` facade with minimal syntax.

The optimizer and the persistent simulation database are complementary but
not mutually dependent.  This spike uses an in-memory experiment store.  A
later SQLite/Deta store will implement the same protocol and add restartability,
cross-session memoization, and historical queries.

## Design principles

1. **Raw evidence precedes policy.**  Store parameter values, solver results,
   and raw measurements independently of the fitness policy used to rank them.
2. **Only real evaluations are authoritative.**  Surrogate predictions and
   proposed candidates must never silently appear as completed trials.
3. **Stages are bounded strategy runs.**  A stage reads a cohort, proposes or
   evaluates candidates, and produces another cohort.  Stage names such as
   space filling, refinement, and validation are workflow descriptions rather
   than distinct trial formats.
4. **Every automatic decision is inspectable.**  Retain seeds, budgets,
   candidate lineage, selection reasons, stopping reasons, and policy versions.
5. **Simple use is not a dead end.**  Automatic optimization returns the same
   experiment object used by the expert API, allowing inspection and continued
   refinement.
6. **Solver expense is explicit.**  Candidate generation and scoring are cheap;
   a true NEC2C or OpenEMS evaluation consumes a visible evaluation budget.
7. **Lifecycle policy belongs to the API layer.**  The expert optimizer never
   resets or clears a model implicitly; its candidate application procedure
   owns that state.  The body-oriented easy API deliberately clears ordinary
   geometry before drawing each candidate while preserving the top-level
   `model` declaration.
8. **Storage is replaceable, not prematurely persistent.**  The first store is
   in-memory, but logical records and opaque identifiers must not assume that
   backend.  A later SQL store should represent the same data without forcing
   a redesign of the optimizer API.

## Core data model

The precise struct names may change during the spike, but the concepts and
separations are required.

- **parameter-spec**: a continuous range, integer range, or finite choice set,
  with a name and optional units and description.
- **candidate**: an immutable, ordered mapping from parameter names to values,
  validated against a parameter space and carrying an opaque backend-neutral
  identifier.
- **proposal**: unevaluated parameterization with strategy provenance,
  parents, predicted metrics, uncertainty, and acquisition score when present.
- **trial**: candidate, model/run identity, status, authoritative raw
  measurements, artifacts, timing, and evaluation provenance.
- **fitness-policy**: primary objective, soft goals, hard constraints,
  normalization/tolerances, aggregation rule, and version identity.
- **score**: a derived interpretation of one trial under one fitness policy;
  it is recalculable and is not the stored physical evidence.
- **cohort**: a named, immutable selection of proposal or trial identifiers.
- **stage**: input cohorts, strategy/configuration, generated proposals,
  evaluated trials, output cohorts, budget use, and stopping state.
- **experiment**: parameter schema, candidate application procedure,
  measurement function, trial ledger, stages, policies, and store.

Completed records are immutable.  The experiment store is the mutable handle
that accumulates them.  Metric names are programmer-defined symbols rather
than members of a closed vocabulary.  Scalar metrics contain finite real
values plus optional units, description, and provenance.  A successful trial
may explicitly mark a metric unavailable, with a reason.  Rich values such as
patterns, sweeps, current traces, and solver artifacts are named attachments,
not scalar fitness inputs.

The convenience accessors are `metric-ref`, which returns the complete metric
record, `metric-value`, which returns its scalar value, and `attachment-ref`.
Duplicate metric names are errors.  Missing or unavailable metrics are never
silently represented by NaN.

Trial states are `proposed`, `running`, `succeeded`, `failed`, and
`interrupted`.  Failure records identify whether failure occurred while
applying the candidate or measuring it and retain diagnostic details.  A stage
continues after an individual failure by default, with a later fail-fast option.
Failed and interrupted trials are ineligible for ranking.

A cohort is an ordered, immutable selection of trial records.  Filtering,
sorting, ranking, and taking a prefix produce cohorts without copying or
rewriting the authoritative trials.  A trial has one originating stage but may
appear in many cohorts.

Identifiers are generated by the optimizer rather than by a storage backend,
so records from memory and future SQL stores can be combined.  The in-memory
store may retain arbitrary Racket attachment values.  Attachment serialization,
database schemas, database query facilities, reopening experiments, and exact
simulation memoization are outside this spike.

## Model lifecycle contract

The expert execution API separates candidate application from measurement:

```racket
#:apply   apply-candidate
#:measure measure-candidate
```

The optimizer calls `apply-candidate` before measuring each candidate but does
not call `reset-model!`, `clear-wires`, `clear-bodies`, or any equivalent
operation.  A geometry sweep may clear and rebuild geometry in its application
procedure.  Another experiment may retain static geometry and change only a
load or model setting.  Applying candidate B after candidate A must establish
the same simulation-affecting state as applying B in a fresh equivalent
experiment.  Because a failed application can leave state dirty, the next
application remains responsible for establishing valid state.

The easy `optimize` form has a deliberately stronger lifecycle contract.  It
calls `clear-wires`, `clear-bodies`, and `clear-mesh-constraints` before every
execution of its drawing body.  It never calls `reset-model!`: the surrounding
`model` declaration and derived model constants remain active.  This makes an
easy-mode trial equivalent to wrapping a fresh sketch body, prevents geometry
from accumulating between candidates, and removes routine cleanup ceremony.
Users who need static geometry, incremental mutation, or another lifecycle use
`auto-optimize` or the explicit stage API instead.

The ledger is append-oriented.  Rankings, frontiers, and “best” selections are
derived views rather than destructive reorderings of trial history.

## Fitness semantics

Support three distinct concepts:

- an **objective**, which should continue improving;
- a **soft goal**, whose threshold violation incurs a weighted penalty; and
- a **hard constraint**, which determines feasibility.

Weights operate on dimensionless normalized violations, not directly on mixed
units.  For an `at-least` goal, a suitable default definition is:

```
violation = max(0, (target - observed) / tolerance)
```

The first revision must support weighted-penalty and feasibility-first ranking.
With feasibility-first ranking, every feasible trial outranks every infeasible
trial; infeasible trials are ordered by normalized violation, and feasible
trials are ordered by the objective.  Preserve the component measurements,
violations, and final scalar score for explanation and plotting.

Milestone 2 refines those rules as follows:

- A missing metric has an explicit per-criterion policy: reject the trial,
  ignore that criterion, or apply a specified nonnegative normalized penalty.
- Soft-goal penalty is the weighted mean of dimensionless normalized goal
  violations.  Goal weights therefore express relative importance without
  changing merely because all weights are multiplied by the same constant.
- Hard constraints always determine feasibility.  Eligible feasible trials
  always outrank ineligible or infeasible trials.
- `feasibility-first` orders infeasible trials by total hard-constraint
  violation, then soft penalty, then the continuing objective.
- `weighted-penalty` orders infeasible trials by the sum of hard-constraint
  violation and soft penalty, then soft penalty, then the objective.  This
  permits tradeoffs among different normalized violations while preserving the
  feasible-first boundary.
- Among feasible trials, both modes minimize soft penalty and then use the
  declared maximize/minimize objective.  Once all soft goals are satisfied,
  the continuing objective decides the order.
- Scores are derived records tied to a policy ID and version.  They never
  modify the raw trial or measurements, and a cohort may be reranked under a
  different policy without reevaluation.

## API layers

### Existing lightweight tracker

Retain `with-optimizer`, `track`, `best`, and the procedural tracker API for
small programmer-controlled loops.  Document whether their implementation is
adapted to the new trial type or remains a compatibility wrapper.

### Expert experiment API

The desired source shape is approximately:

```racket
(define exp
  (make-optimization-experiment
   #:name "Moxon optimization"
   #:apply apply-moxon-candidate
   #:parameters
   (list (parameter 'width  0.25 0.40 #:units 'm)
         (parameter 'length 0.60 0.85 #:units 'm))
   #:measure measure-moxon
   #:store (make-memory-experiment-store)))

(define policy
  (fitness-policy
   #:objective (maximize 'front-back)
   #:goals
   (list (at-least 'return-loss 12 #:weight 60 #:tolerance 2)
         (at-least 'gain         5 #:weight 40 #:tolerance 0.5))
   #:constraint-policy 'feasibility-first))

(define broad
  (run-optimization-stage
   exp
   #:strategy (space-filling #:method 'latin-hypercube)
   #:count 40
   #:seed 1729
   #:fitness policy))

(show-optimization-stage broad)

(define refined
  (run-optimization-stage
   exp
   #:strategy (local-refinement)
   #:from (best-cohort broad #:count 8)
   #:budget 30
   #:fitness policy))
```

Names are illustrative.  The spike should favor a coherent data flow over
prematurely freezing exact syntax.

### Strategy protocol

A strategy needs operations equivalent to:

```
start(experiment, input-cohort, configuration) -> strategy-state
propose(state, ledger)                         -> proposals
observe(state, newly-evaluated-trials)         -> strategy-state
stop?(state, ledger, budget)                   -> reason or false
```

The protocol must permit incremental stepping so adaptive strategies can be
paused, inspected, and resumed.  Strategy-specific state is an artifact of the
stage, not an extension of every trial.

### Automatic facade

After the expert substrate works, provide an opinionated entry point similar
to:

```racket
(define result
  (auto-optimize build-moxon
    [width  0.25 0.40]
    [length 0.60 0.85]
    #:maximize 'front-back
    #:require [return-loss >= 12]
    #:require [gain >= 5]))
```

It should choose documented defaults for initial sampling, strategy, budget,
normalization, stopping, and finalist validation.  It must return the complete
experiment, not only a winning parameter list, and provide an explanation of
the choices and stopping reason.  By default it prints and flushes one compact
line as each measurement completes, followed by decisions at stage boundaries:
the initial incumbent, the first coordinate-refinement neighborhood, stage
outcomes, and final selection.  `#:silent? #t` suppresses this live presentation
without changing the experiment ledger or explicit summary functions.  ANSI
color is enabled automatically for Racket Mode REPL and terminal ports: names
use a contrasting color, numeric values are bright, and punctuation is dim.
`#:color? #t` and `#:color? #f` override automatic detection; `NO_COLOR` and
`TERM=dumb` disable automatic terminal color.  A positively identified Racket
Mode REPL remains color-capable with `TERM=dumb`, because its Emacs output
filter interprets ANSI independently of terminal capabilities.  `NO_COLOR`
still disables all automatic color.  Detection uses, in order, the Racket Mode
output-port identity, `INSIDE_EMACS`, and a bounded Linux `/proc` process-
ancestry check for Emacs.  The environment and ancestry fallbacks exclude
obvious file, string, and pipe ports so captured output remains plain.

### Body-oriented easy facade

The `optimize` form is the low-ceremony entry point for ordinary antenna
sketches.  Its first list contains policy and execution options, its second
list contains let-like parameter ranges, and its remaining forms are the
candidate drawing body:

```racket
(define search
  (optimize
    (#:measure  (nec2c-metrics 146)
     #:optimize front-to-back
     #:require  ([return-loss 12] [gain 5])
     #:effort   standard)
    ([scale      1.0  1.3]
     [wide-share 0.55 0.75]
     [split      0.45 0.75]
     [gap-mm     20   50 #:units 'mm])
    ;; Parameter names are lexical bindings in the ordinary drawing body.
    (draw-moxon scale wide-share split gap-mm)))
```

The user does not need to encapsulate the sketch in a builder procedure.  The
body may contain definitions and arbitrary drawing forms.  Before each
candidate it clears wires, solid bodies, and mesh constraints, then runs the
body.  After selection it rebuilds the winning geometry without consuming
another solver evaluation.  `search` is the same complete
`optimization-experiment` used by the expert API; `optimization-best`,
`optimization-best-candidate`, and `optimization-best-measurements` provide
convenient access to its selection.

Easy mode intentionally has a small catalog of understood scalar metrics:
`gain`, `realized-gain`, `front-to-back`, `front-to-side`, `return-loss`, and
`vswr`.  The catalog supplies objective direction, constraint relation, and
normalization tolerance.  Custom metrics and policies remain available through
`auto-optimize` and the expert fitness API rather than making this syntax
complex.

`#:effort` accepts `quick`, `standard`, or `thorough`.  The planner estimates
an effective dimension count from continuous, integer, and choice parameters,
then derives a seeded space-filling count.  After mapping, it selects up to the
effort profile's limit of high-ranked, feasible, mutually separated promising
regions.  It locally refines each region and uses successive halving between
shrinking passes, so actual refinement cost depends on how many distinct
promising regions the map reveals.  These are promising basins, not claims of
mathematically proven local maxima.

Before the first simulation the log reports effective dimensions, mapping
trials, maximum regions, passes, a typical estimate, and a hard ceiling.  After
mapping it reports successful and feasible counts plus the active-region
schedule.
The user may stop the run and override `#:budget`, `#:mapping-trials`,
`#:max-regions`, `#:refinement-rounds`, or `#:refinement-budget`; a hard total
budget always caps solver calls.  `#:seed`, `#:silent?`, and `#:color?` have the
same meanings as in `auto-optimize`.

## SADEA compatibility

The first merge need not contain a production-quality SADEA implementation,
but the strategy protocol and retained provenance must accommodate it.  A
SADEA stage would repeatedly:

1. select a population from authoritative trials;
2. generate differential-evolution children;
3. train local surrogate models from selected trials;
4. attach predicted value, uncertainty, and acquisition score to proposals;
5. commission a true solver evaluation for the selected proposal; and
6. append the resulting trial and update strategy state.

Required provenance includes population/generation membership, parentage,
mutation/crossover settings, surrogate training trial IDs, surrogate version
and hyperparameters, predicted metrics, uncertainty, acquisition score, random
seed, budget use, and stopping reason.

## Development milestones

1. **Foundation records and memory store**
   - Preserve the existing lightweight tracker unchanged.
   - Implement continuous, integer, and choice parameter definitions; validated
     immutable candidates; open-ended metrics; unavailable metrics; arbitrary
     attachments; proposals; trials and failure records; stages; cohorts; and
     experiments.
   - Establish a small experiment-store protocol and an in-memory
     implementation.  Generate opaque identifiers independently of the store.
   - Demonstrate successful, failed, interrupted, and partially unavailable
     trials plus cohort filtering/sorting without invoking a solver.

2. **Fitness policies**
   - Implement objectives, normalized soft goals, hard constraints, policies,
     scores, reranking, and explanations over the foundation records.

3. **Explicit stages and nonadaptive searches**
   - Implement exhaustive/manual candidate cohorts and one reproducible
     space-filling strategy.
   - Support budget accounting, pause/resume boundaries, stage inspection, and
     reranking under a different fitness policy.

4. **Adaptive strategy proof**
   - Implement a modest adaptive strategy, such as differential evolution or
     model-free local refinement, through the public strategy protocol.
   - Confirm that proposals and predictions remain distinct from evaluations.

5. **Examples and visualization**
   - Add progress, convergence, parameter/metric tradeoff, and trial-table
     views using the same experiment object.
   - Add the examples and acceptance cases below.

6. **Automatic facade**
   - Build `auto-optimize` from the tested expert primitives.
   - Make its defaults and decisions explainable and overridable.

7. **Advanced-strategy extensibility audit**
   - Do not implement SADEA, a genetic algorithm, or another advanced engine
     in this spike.  Instead, walk representative SADEA, population-based GA,
     and Monte Carlo workflows through the public records and execution
     protocol.
   - Remove substrate friction that would force a future engine to modify the
     optimizer core, discard provenance, or imitate population/batch behavior
     through an unnatural sequence of single-candidate callbacks.
   - Record which concerns are deliberately owned by an individual strategy
     rather than standardized by the framework.

8. **Body-oriented easy mode and adaptive cost planner**
   - Add lexical drawing-body syntax and a predefined NEC2C measurement
     catalog without narrowing the expert API.
   - Clear geometry automatically, preserve the model declaration, and leave
     the winning geometry active.
   - Derive mapping cost from effective dimensionality and refinement cost
     from promising basins observed in the initial map.
   - Return the ordinary experiment ledger and retain planner decisions in its
     metadata.

### Milestone 7 extensibility audit

The experiment records are already sufficiently general for advanced search.
Candidates support continuous, integer, and categorical variables.  Metrics
are programmer-defined, attachments may retain rich solver results, and a
strategy may attach predictions, uncertainty, acquisition values, parentage,
population membership, surrogate details, and arbitrary provenance to a
proposal without presenting any of them as an authoritative trial.  Strategies
may inspect the raw experiment ledger, so Pareto ranking, novelty scores,
custom fitness, and other algorithm-specific interpretations do not need to be
added to the common fitness-policy vocabulary.

The execution layer does, however, have four friction points that should be
removed before the first feature merge:

1. **Open strategy dispatch.**  The documented adaptive operations are plain
   functions whose implementation currently recognizes only the private local
   refinement structure.  Export a genuine strategy interface so a strategy
   implemented in another module can supply its name, initialization,
   proposal, observation, stopping, state-summary, seed/configuration, and
   provenance behavior without editing `optimization-stage.rkt`.
2. **Batched proposal and observation boundaries.**  Permit one strategy step
   to commission an ordered batch of proposals and observe the corresponding
   completed evaluations as a batch.  A batch may still be evaluated
   sequentially by the first runner.  This preserves the generation boundary
   required by a conventional GA and leaves room for later parallel execution,
   while a SADEA strategy may continue to return batches of one.
3. **Explicit execution context and observation records.**  Give strategy
   callbacks a stable context containing the experiment, stage identity,
   input cohort, ledger, and evaluation-budget limit/used/remaining.  Deliver
   each observation as an explicit proposal/trial pair rather than requiring
   a strategy to recover the proposal indirectly from trial metadata.  A
   context record avoids repeatedly changing callback arities as the runner
   gains capabilities.
4. **Explicit step outcomes and progress safety.**  Replace the ambiguous
   `#f` proposal result with an outcome that distinguishes proposals, a normal
   strategy stop with reason, and any deliberate internal transition.  The
   runner must detect a strategy that repeatedly makes no evaluable progress,
   rather than looping forever.

Strategy configuration and live state may remain arbitrary Racket values in
the memory-store spike.  The open interface should nevertheless expose a
plain-data description of strategy kind, configuration, seed, and state
summary for inspection and future SQL provenance.  Full state serialization,
process restart, concurrent/distributed evaluation, cost-weighted or
multi-fidelity budgets, and persistent duplicate-evaluation avoidance remain
follow-on features.  Nothing in the interface should preclude them.

The framework should not prescribe population representation, selection,
mutation, crossover, surrogate type, acquisition function, archive policy,
Pareto method, or Monte Carlo distribution.  Those are strategy concerns.
Likewise, the common fitness-policy API may remain convenient rather than
exhaustive: an advanced strategy can interpret the experiment's open-ended raw
metrics directly while still storing its derived decisions as proposal and
stage provenance.

### Milestone 7 acceptance exercise

`examples/optimizer-external-strategy.rkt` defines a generation-oriented
strategy entirely outside the optimizer implementation.  It proposes ordered
two-member batches, receives explicit proposal/trial observations at the
generation boundary, pauses after its first generation, and resumes for a
second adaptive generation.

Run it from the repository root with:

```
racket examples/optimizer-external-strategy.rkt
```

Acceptance should confirm:

1. No case for `two-generation-search` exists in `optimization-stage.rkt`; the
   public generic strategy protocol recognizes it.
2. The first run stops at `budget-exhausted` after two evaluations and reports
   one observed batch of size two.
3. Resume performs exactly two more evaluations, reports batches `(2 2)`, and
   completes with `generation-limit` without repeating the first generation.
4. The strategy receives its experiment, input cohort, stage ID, and budget
   through a context, and receives each result as an explicit proposal/trial
   pair.
5. The existing staged, local-refinement, and automatic examples run without
   source changes.

## Examples and tests

### Milestone 3 acceptance exercise

`examples/optimizer-staged-search.rkt` is a solver-free, public-API exercise
with a known analytic optimum.  It deliberately uses a mutable box as a stand-in
for antenna model state so the caller-owned application contract is visible.
It performs a budget-limited exhaustive-grid stage, resumes that same stage,
finds the known constrained optimum, reranks the existing trials under a second
policy without reevaluation, and runs a reproducible seeded space-filling stage.

Run it from the repository root with:

```
racket examples/optimizer-staged-search.rkt
```

Acceptance should confirm the following observable results rather than relying
only on unit tests:

1. The first stage stops after 6 of 24 evaluations with reason
   `budget-exhausted`.
2. Resuming completes all 24 proposals without repeating the first six.
3. The reliable-quality policy selects `x=2`, `y=-1`, `mode=robust`, with
   quality 20.5.
4. A minimum-cost policy selects a light-mode trial from the same ledger
   without increasing the experiment's trial count.
5. The seeded stage reports seed 1729 and 12 evaluations; rerunning the program
   yields the same sampled parameter values and best quality.

### Milestone 4 acceptance exercise

`examples/optimizer-adaptive-refinement.rkt` starts with a deliberately coarse
two-parameter grid and then hands its output cohort to `local-refinement`.  The
adaptive strategy commissions exactly one proposal at a time, observes that
trial's authoritative measurement, and updates its incumbent before proposing
again.  It intentionally pauses after three adaptive evaluations so its state
and exact resume behavior are visible.

Run it from the repository root with:

```
racket examples/optimizer-adaptive-refinement.rkt
```

Acceptance should confirm:

1. The coarse grid's best point is `(width=5, length=5)`, with quality 16.62.
2. The adaptive stage stops after three evaluations with reason
   `budget-exhausted`; its state summary exposes the incumbent, round, step
   fraction, pending moves, and evaluation count.
3. Resuming the same stage finishes at its configured `round-limit` after 24
   adaptive evaluations and selects `(width=6.25, length=3.75)`, near the known
   off-grid optimum `(6.3, 3.7)`, with quality approximately 19.995.
4. The stage contains 24 proposals and 24 authoritative trials.  Local
   refinement makes no predictions, so proposal prediction fields remain
   false and no predicted value appears as a completed trial.
5. Unit tests also verify that a stale pre-resume stage handle cannot be
   resumed again.

### Milestone 5 acceptance exercise

The Milestone 4 example now uses the public inspection API over the same
experiment ledger.  No second reporting data model or user-maintained result
list is required.  Its ordinary run prints stage progress and a trial table;
an optional flag opens interactive convergence and tradeoff plots.

Run the textual inspection path with:

```
racket examples/optimizer-adaptive-refinement.rkt
```

Then run the interactive views with:

```
racket examples/optimizer-adaptive-refinement.rkt --plots
```

Acceptance should confirm:

1. `optimization-progress` reports the nine-evaluation coarse stage and the
   24-evaluation adaptive stage, including their stopping reasons.
2. `display-optimization-trial-table` shows every adaptive trial with width,
   length, quality, return loss, and material usage.  The rows are drawn from
   the authoritative output cohort.
3. The convergence window shows the incumbent objective after each
   authoritative evaluation; it never inserts proposal predictions as
   measurements.
4. The tradeoff window plots material usage against quality.  Right-dragging
   a point reports its exact stored values and evaluation number.
5. The headless forms `optimization-convergence-data`,
   `optimization-tradeoff-data`, and `optimization-trial-table` expose the same
   underlying values for scripts and future report builders.

### Milestone 6 acceptance exercise

`examples/optimizer-auto.rkt` exercises the opinionated facade.  The user still
defines the parameter space, model application procedure, measurement
procedure, fitness policy, and an explicit solver budget; `auto-optimize`
chooses a documented space-filling/refinement split and returns the ordinary
inspectable experiment.

Run it with:

```
racket examples/optimizer-auto.rkt
```

Add `--plots` to feed the returned experiment into the Milestone 5 views.

Acceptance should confirm:

1. The explanation reports seed 1729, an eight-evaluation initial sample, a
   24-evaluation refinement allocation, actual budget use, each stage's
   stopping reason, and the selected candidate.
2. The selected width and length are close to the analytic optimum `(6.3,
   3.7)` without the program manually constructing or resuming either stage.
3. The returned value is an ordinary `optimization-experiment?`; the expert
   stage API can continue it afterward.
4. `auto-optimization-summary` returns the same decisions and winner as data,
   while `explain-auto-optimization` supplies the human-readable account.
5. The facade may stop before consuming its entire authorization when local
   refinement reaches its configured stopping rule.  Budget is a ceiling, not
   a target.
6. Each completed trial is visible immediately with its parameter values and
   all returned scalar metrics.  Stage-boundary messages identify the initial
   incumbent and refinement neighborhood.  Supplying `#:silent? #t` produces
   no automatic output while preserving the same stored experiment.
7. `#:color? #t` emits ANSI styling even to a redirected port, `#:color? #f`
   emits plain text, and the default `'auto` mode does not put escape sequences
   into redirected or captured output.

Milestone 6 was also accepted against a real NEC2C antenna investigation.  A
two-parameter dipole experiment exercised the complete automatic path,
including solver-backed measurements, constrained ranking, live per-trial
output, stage-boundary explanations, semantic ANSI coloring in Racket Mode,
and inspection of the selected radiation pattern and return-loss sweep.

### Deterministic unit examples

Use inexpensive analytic functions with known optima and constraints to test
sampling, ranking, normalization, reproducibility, stopping, pause/resume,
reranking, and candidate/evaluation separation.  These tests must not require
an electromagnetic solver.

### Small NEC2C example

`examples/optimizer-nec2c-dipole.rkt` is the official small solver-backed
example.  It varies dipole length and height above real ground, maximizes gain,
and applies a 12 dB return-loss goal.  Its 32-evaluation budget is small enough
for routine opt-in testing.  `--plots` opens optimizer inspection views and
`--winner` opens the selected return-loss sweep and radiation pattern.

The acceptance run used seed 1729, completed all 32 evaluations successfully,
and selected a 10.1961 m dipole at 12.4914 m.  Its stored measurements were
7.8308 dBi gain and 12.8724 dB return loss.

### Moxon optimization example

`examples/optimizer-nec2c-moxon.rkt` is the principal solver-backed acceptance
example.  It searches overall scale, the width/end-section allocation, the end
section split, and tip gap without using a published Moxon synthesis formula.
The policy maximizes front-to-back ratio while requiring at least 5 dBi gain
and 12 dB return loss.  It uses the body-oriented easy facade, so the complete
model, policy, parameter ranges, and sketch fit in one short example without
candidate plumbing or explicit fitness construction.

For four effective dimensions at `standard` effort, the planner selected 16
mapping trials, up to three promising regions, and five shrinking refinement
passes, estimating a typical 66 simulations with a hard maximum of 96.  The
seed-1729 acceptance run completed after 64 simulations because duplicate
neighborhood points were not reevaluated.  It
selected `scale=1.1484`, `wide-share=0.6347`, `split=0.6201`, and
`gap-mm=27.0763`; its stored search-grid measurements were 6.1050 dBi gain,
46.3341 dB front-to-back ratio, and 15.9239 dB return loss.  The current model
was then rebuilt at those winning dimensions without another NEC2C run.

The explicit stage API is exercised independently by
`optimizer-staged-search.rkt` and `optimizer-adaptive-refinement.rkt`; the
solver-backed Moxon example stays focused on the automatic facade so its
already-expensive acceptance run is not duplicated.

### Expensive-backend demonstration

Prepare, but do not make routine tests depend on, an OpenEMS example that
demonstrates strict evaluation budgeting and the future value of persistent
memoization.

## Acceptance criteria for the spike

- The existing lightweight tracker remains usable and documented.
- One experiment can be evaluated and reranked under multiple fitness policies
  without rerunning its measurement function.
- Hard constraints, weighted normalized soft goals, and a continuing objective
  have distinct, inspectable behavior.
- At least two stages can be run with an inspection or policy decision between
  them, using cohorts rather than ad hoc result lists.
- Repeating a strategy with the same seed and inputs produces the same proposal
  sequence, subject to deterministic solver results.
- Proposed or surrogate-predicted candidates cannot be mistaken for completed
  simulations in rankings or plots.
- Evaluation budgets and stopping reasons are visible and tested.
- The analytic, small NEC2C, and Moxon examples exercise the same public data
  model.
- `auto-optimize` returns the complete inspectable experiment and can be
  continued through the expert API.
- The design admits a later SQLite/Deta store without making that database a
  prerequisite for optimization.

## Explicit non-goals for the first spike

- Implementing the persistent SQLite database or cross-session cache.
- Proving global optimality.
- Hiding all strategy and fitness choices behind automatic defaults.
- Treating surrogate predictions as physical evidence.
- Requiring OpenEMS runs in the ordinary test suite.
- Supporting arbitrary distributed execution in the first merge.
- Defining SQL schemas, persistence formats, attachment serializers, or a
  database query language.
- Reopening an experiment from a persistent store.
- Automatically resetting model declarations between candidates.  The expert
  API also never clears geometry; easy mode's documented geometry clearing is
  an intentional convenience contract.
