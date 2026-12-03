# Optimizer Framework Development Spike

Status: proposed next development spike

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

## Core data model

The precise struct names may change during the spike, but the concepts and
separations are required.

- **parameter-spec**: name, lower and upper bounds, numeric/integer/discrete
  domain, optional transform, units, and display precision.
- **parameterization**: canonical mapping from parameter names to values.
- **proposal**: unevaluated parameterization with strategy provenance,
  parents, predicted metrics, uncertainty, and acquisition score when present.
- **trial**: parameterization, model/run identity, status, authoritative raw
  measurements, artifacts, timing, and evaluation provenance.
- **fitness-policy**: primary objective, soft goals, hard constraints,
  normalization/tolerances, aggregation rule, and version identity.
- **score**: a derived interpretation of one trial under one fitness policy;
  it is recalculable and is not the stored physical evidence.
- **cohort**: a named, immutable selection of proposal or trial identifiers.
- **stage**: input cohorts, strategy/configuration, generated proposals,
  evaluated trials, output cohorts, budget use, and stopping state.
- **experiment**: parameter schema, model builder, measurement function, trial
  ledger, stages, policies, and store.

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
   #:builder build-moxon
   #:parameters
   (list (parameter 'width  0.25 0.40 #:units 'm)
         (parameter 'length 0.60 0.85 #:units 'm))
   #:measure measure-moxon
   #:store (memory-experiment-store)))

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
the choices and stopping reason.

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

1. **Inventory and compatibility**
   - Audit the existing optimization tracker and measurement/result structs.
   - Decide and test its compatibility relationship with the new ledger.
   - Establish the experiment-store protocol and in-memory implementation.

2. **Trial ledger and fitness policies**
   - Implement parameter validation, proposals, authoritative trials, cohorts,
     stages, raw measurements, policies, scores, and explanations.
   - Add deterministic serialization sufficient for in-process identity and a
     future persistent run key, without implementing the SQL database.

3. **Nonadaptive staged searches**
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

7. **SADEA decision point**
   - Use evidence from the adaptive proof and Moxon example to decide whether
     SADEA belongs in the first feature merge or a follow-on branch.

## Examples and tests

### Deterministic unit examples

Use inexpensive analytic functions with known optima and constraints to test
sampling, ranking, normalization, reproducibility, stopping, pause/resume,
reranking, and candidate/evaluation separation.  These tests must not require
an electromagnetic solver.

### Small NEC2C example

Use a quick parameterized wire model to demonstrate that a real solver-backed
measurement can flow through the same experiment API.  Keep its evaluation
budget low enough for routine opt-in testing.

### Moxon optimization example

Adapt the parameterized Moxon investigation as the principal acceptance
example.  Optimize gain and front-to-back ratio while requiring an acceptable
feedpoint match.  Record the parameter bounds, evaluation count, seeds, policy,
stage timeline, convergence history, winning and alternative designs, and
final high-resolution validation.  The example should show both explicit
stages and the automatic facade applied to the same builder.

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
