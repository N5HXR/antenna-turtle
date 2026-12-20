# Antenna Turtle MCP implementation plan

This plan implements the [MCP language and service design](MCP-LANGUAGE-DESIGN.md)
in small steps. Every milestone ends with a procedure for you to run on Linux.
Your reported PASS closes the milestone. The procedures below define the
observations that count as PASS. Each implementation milestone will ship a
standalone acceptance procedure with exact commands or client actions,
fixture inputs, expected output, and any setup or cleanup steps.

Run automated checks before handing a milestone over. During acceptance,
you run the procedure and inspect the specified evidence. A successful test
script alone leaves the milestone pending. If a step differs from the expected
behavior, report the milestone ID, the step, and the observed output. We will
agree whether to fix the implementation or revise the requirement, update the
procedure if needed, and repeat the affected checks. Start the next milestone
after you report PASS or agree to resequence the work.

Use fresh sessions and synthetic or repository fixtures for acceptance.
Numerical procedures must name the solver versions, units, fixture settings,
reference values and tolerances before you run them. Record any older example
forms that needed translation. If translation would alter geometry, feeds,
units or analysis semantics, bring the specific example and choices to you.

## M01 · Linux backend baseline

Deliver a dependency check and a reproducible baseline for the existing
NEC2C and OpenEMS adapters. Record Racket, native solver and geometry library
versions and reference inputs. Select one Linux distribution for initial acceptance.

**Accept.** Run the check and the provided small NEC2C dipole and OpenEMS
patch smoke runs on Linux. Inspect executable and library versions and confirm
that each run produces the expected finite feed or port measurements. Compare
the recorded geometry and configurations with the fixtures before reporting
PASS. Keep this output as the comparison baseline.

## M02 · Restricted reader

Deliver a local command that parses the versioned S-expression profile and
returns a validated syntax tree or source-located diagnostic.

**Accept.** Submit the short dipole source, a malformed expression, a
disallowed reader directive, and the supplied oversized or deeply nested
fixture. Confirm the first is accepted and the other three report the
documented errors. Check that the malformed expression points to the expected
line and column.

## M03 · Isolated build worker

Deliver the Linux worker launcher with execution and allocation limits,
restricted filesystem and network access, and cleanup on termination. Keep
the supervisor outside the worker.

**Accept.** Run the supplied benign denial probes and resource-limit fixture
through the worker diagnostic command. Check the reported denial categories,
the timeout or resource-limit result, and worker cleanup. Run a normal fixture
afterward and confirm the supervisor still accepts work.

## M04 · Racket-like evaluation and turtle forms

Deliver lexical functions, recursion, higher-order functions, conditionals,
collections, and the vetted wire-building forms. Include expansion and
evaluation limits and source locations for diagnostics.

**Accept.** Build a dipole and a small repeated-element model using the
provided function and iteration fixtures. Compare the wire endpoints and feed
with the ordinary Antenna Turtle versions. Submit the provided computation
that exceeds the evaluation budget and confirm it stops with the documented
diagnostic. Verify that a host-only form identifies the rejected source span.

## M05 · Model inspection and review

Deliver immutable model revisions, source retrieval, and structured geometry
inspection covering dimensions, connectivity, feeds, tolerances and explicit
assertions about intent.

**Accept.** Build a center-fed fixture, inspect its endpoint and feed tables,
and confirm the documented symmetry and connectivity checks pass. Move a
named endpoint to create the supplied near miss and confirm the check shows
the changed measurement and tolerance. Retrieve the original revision and
its source and verify they still describe the original geometry.

## M06 · Local Codex MCP connection

Deliver a stdio adapter and the first tools for capabilities, build, and
inspection on a locally hosted service. Associate local access with the Linux
account and keep MCP stdout reserved for protocol messages.

**Accept.** Connect from local Codex using the supplied configuration. Ask it
to build and then inspect a dipole across separate tool calls. Check the tool
results for the same revision ID and compare the reported dimensions and feed
with the fixture from M05. Confirm that reopening the client can resume an
unexpired workspace using the documented resume procedure.

## M07 · Fixed workspace expiry

Deliver owner-scoped session handles and fixed expiry. Use a short acceptance
configuration and controlled jobs to exercise invalidation and cleanup.

**Accept.** From two authorized test identities, check that one cannot open
the other's handles. In the owner session, poll before expiry and verify that
the deadline stays fixed. Leave one controlled job queued and another running.
After expiry, verify both stop or are removed, artifacts expire, and a new
session for the same user cannot retrieve old results. Inspect the supplied
cleanup report for the terminated worker and its scratch directory.

## M08 · Job lifecycle and cancellation

Deliver submission, status polling, idempotent retry, cancellation, and
worker cleanup using a predictable acceptance job.

**Accept.** Submit a job twice with the same idempotency key and compare its
job IDs. Close the connection while it runs, reconnect, and inspect updated
progress. Cancel it, poll to the terminal state, and confirm the worker has
exited. Cancel again and verify the same terminal outcome. Let a second job
finish and retrieve its result.

## M09 · NEC2C impedance and match

Deliver NEC2C wire-solver admission checks and a frequency sweep returning
complex impedance, reference impedance, and match measurements.

**Accept.** Build and submit the dipole from Codex. Compare selected sweep rows
and units with the M01 baseline within the documented tolerances. Request an
oversized sweep and check the rejection identifies the controlling limit and
gives an actionable estimate.

## M10 · NEC2C far field

Deliver wire far-field cuts and bounded numerical grid retrieval, including
coordinate, polarization and normalization metadata.

**Accept.** Run the wire Yagi fixture and retrieve the prescribed cuts and a
grid slice. Verify the major lobe direction and reference values against the
ordinary-language fixture. Confirm the response identifies which quantity it
reports and specifies angle units and reference conventions.

## M11 · OpenEMS scene and mesh preflight

Deliver the vetted solids, sheets, dielectric, port and wire-conversion forms
needed by the OpenEMS fixtures, along with mesh and workload estimates.

**Accept.** Inspect the patch and a small converted wire fixture. Check
substrate thickness, material, and port placement against fixture dimensions.
Run preflight and compare the mesh summary with the documented expectation.
Change to the supplied oversized profile and verify that the job is rejected
before solving and that the warning identifies the cost driver.

## M12 · OpenEMS one-port run and live control

Deliver headless OpenEMS execution, one-port results and far-field data, and
live progress from the real solver. Use the existing job and session contract.

**Accept.** Run the patch, disconnect while it solves, reconnect, and verify
the same job reports its current stage and available solver counters. Compare
its match and fixed far-field cut with the fixture. Cancel a second run and
confirm its process tree exits. Submit a smaller replacement suggested by
preflight and compare its reported settings and workload with the cancelled
run.

## M13 · OpenEMS two-port data

Deliver the full complex S-matrix, port order and reference impedances, and
per-excitation status. Represent incomplete matrices explicitly.

**Accept.** Run the microstrip through-line and inspect S11, S21, S12 and S22
at the documented frequencies. Verify ordering, units, phase and reference
values within the fixture tolerances. Use the controlled acceptance case that
ends after the first excitation and confirm that the response retains the
completed data and labels the missing terms and their cause.

## M14 · SVG and downloadable results

Deliver static SVG geometry views, fixed radiation cuts and sweep plots,
plus bounded numeric artifacts and text equivalents. Reuse session authorization
and expiry for retrieval.

**Accept.** Retrieve the three orthographic views and a sweep and pattern
plot. Open the SVG artifacts and check view labels, units, scale and feed
markers against the numerical summary. Download a numeric table and compare
selected samples with the result tool. Verify unauthorized and expired artifact
requests are rejected using the supplied test sessions.

## M15 · Recipes, reference, and export

Deliver curated recipes inspired by current examples, their parameters and
canonical expansions, a short client reference, and reviewable model export.

**Accept.** In a fresh Codex conversation, use the exposed reference to find
and customize a recipe. Inspect its expansion and assumptions. Export the
model with its analysis settings and use the documented ordinary Antenna
Turtle workflow to reproduce the reference geometry. Compare key dimensions
and feeds with the MCP scene.

## M16 · Private Linux deployment and ChatGPT sign-in

Deliver a reproducible private deployment with Streamable HTTP, a self-hosted
OAuth server, and an approved ChatGPT connection path. Test remote Codex on
the same service. Confirm the intended ChatGPT workspace and connection
eligibility before starting this milestone.

**Accept.** Sign in from ChatGPT web with a local test account. Build and inspect
a model, submit a short simulation, poll and retrieve values and an SVG
artifact or its text equivalent. Repeat discovery and a short run from remote
Codex. Sign in with a second test account and verify that the first account's
handles are inaccessible. Check the documented reconnection and sign-out
behavior.

## M17 · V1 release rehearsal

Deliver the installation instructions and a release acceptance run that
exercises both Linux hosting paths, both backends and the security and session
checks agreed in prior milestones.

**Accept.** Follow the install instructions on a fresh Linux target and run
the supplied release walkthrough. In local Codex, build, inspect and solve a
NEC2C fixture. In ChatGPT web connected to private hosting, run the OpenEMS
two-port fixture and retrieve its numeric data and a static view. Confirm
cancellation and fixed expiry using the short acceptance configuration.
Compare results and diagnostics with the prior accepted fixture records and
report PASS or any outstanding release blocker.
