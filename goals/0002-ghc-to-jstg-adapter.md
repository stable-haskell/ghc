# Goal 0002 — Implement the Pinned GHC Post-Unarise Adapter and Deterministic JSTG Export

- **Status:** complete
- **Mode:** compiler implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0001
- **Phase:** Phase B — compiler spine
- **Created:** 2026-08-20

## Context

The project needs a minimal, maintainable seam in the pinned GHC source. The adapter is the only component allowed to depend on GHC’s unstable STG representation. It must run after the selected STG transformations/unarisation and emit stable normalized data without Cmm assumptions.

## Objective

Implement the selected GHC integration hook and a deterministic adapter that exports enough normalized JSTG for the agreed v1 corpus, while preserving source/plugin frontend behavior and isolating all GHC-version-specific code.

## Hypotheses or required outcomes

- One documented hook at the verified post-unarise point.
- GHC-specific adapter package/module with no reverse dependency from the general backend.
- Deterministic module/unit/symbol/closure/control/RuntimeRep/source metadata export.
- Feature inventory and explicit rejection for unsupported STG forms.
- Smoke compatibility with ordinary frontend/typechecker/Core plugin activity before the seam.
- Rebase/update notes mapping GHC source locations and adapter assumptions.

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing documents, this goal, prerequisite completion records, and relevant Git history.
2. Verify every prerequisite goal is complete in `state/goal-state.json` and its final commit/artifact hashes match its completion record.
3. Run `make doctor`, `make review-status`, `make resources`, `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Fill in and commit an interface/path/ownership map for existing relevant code before broad changes.
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses.
7. Mark this goal `active` in a dedicated commit. Do not alter its acceptance criteria after implementation results are visible except through an explicit invalidating revision.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No general semantic JSTG validator beyond bootstrap checks.
- No bytecode emission or JVM runtime.
- No permanent fork-wide refactor of GHC.
- No support for multiple GHC versions yet.
- No Cmm/native backend imports in the normative adapter output.

## Protected surfaces

- Pinned GHC source revision and oracle corpus.
- JSTG major-version decisions and compatibility contract.
- GHC testsuite expected results.
- No edits to unrelated GHC frontend/optimizer semantics merely to simplify export.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Minimal GHC patch or integration package with exact source-location map.
- [ ] Adapter model separate from the canonical encoding.
- [ ] Canonical exporter producing stable JSON/NDJSON bootstrap bundles.
- [ ] Golden corpus covering functions, thunks, constructors, PAP-relevant calls, cases, recursion, unboxed reps/tuples/sums, statics/CAFs, source metadata, and representative primops/FFI declarations.
- [ ] Determinism harness across paths, process counts, and repeated builds.
- [ ] Unsupported-form diagnostic inventory and adapter maintenance guide.
- [ ] Plugin-before-seam smoke fixtures.

## Implementation sequence

1. Reconcile Goal 0001 decisions and freeze the minimum JSTG v1 producer interface with Goal 0003 ownership.
2. Map exact pinned GHC modules/passes and prove the hook sees post-unarise representation.
3. Add a minimal disabled-by-default export path with no semantic changes to normal GHC targets.
4. Implement deterministic identity/name/source normalization.
5. Export the agreed corpus and compare repeated canonical bytes/hashes.
6. Add negative diagnostics for unknown/unsupported forms rather than lossy fallback.
7. Run relevant GHC tests and plugin smoke cases.
8. Produce the adapter source map/rebase guide and adversarial boundary review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: GHC hook and source map in the pinned GHC worktree.
- Writer B: deterministic identity/canonical exporter and golden fixtures in adapter-owned paths.
- Reviewer: read-only audit for wrong pipeline location, Cmm leakage, nondeterminism, and unrelated GHC changes.
- Governor owns JSTG interface coordination and integration.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] The hook is demonstrated after unarisation with a source/revision citation and executable sentinel fixture.
- [ ] General backend/runtime code has no dependency on GHC internal modules.
- [ ] No Cmm register, native stack, info-table pointer, raw heap offset, or native calling convention enters canonical JSTG.
- [ ] The golden corpus emits byte-identical canonical bundles across at least three clean repeated builds and distinct checkout paths.
- [ ] Every symbol/reference is deterministic and referentially complete; deliberate collisions are detected.
- [ ] Unsupported STG forms fail with precise source/profile diagnostics.
- [ ] Normal native GHC behavior remains green for the selected smoke/tests; exporter disabled path is non-invasive.
- [ ] Representative frontend/typechecker/Core plugin transformations appear correctly in exported post-plugin JSTG.
- [ ] Adapter patch is small, documented, and isolated enough for a future release adapter.
- [ ] Independent review finds no unresolved critical/high seam or determinism issue.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Golden export corpus.
- [ ] Path/time/process-order determinism tests.
- [ ] Unknown form and ID collision negatives.
- [ ] Pinned GHC smoke/tests relevant to modified passes.
- [ ] Simple source/typechecker/Core plugin-before-seam fixtures.
- [ ] Dependency/import boundary check.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Cannot establish the post-unarise hook without invasive GHC semantic changes.
- Required information is already irreversibly lost at the chosen seam; create an ADR rather than moving silently.
- Canonical export depends on Cmm/native layout.
- Repeated output remains nondeterministic after bounded diagnosis.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Record exact GHC hook/interface map.
2. Add minimal exporter hook and feature flag.
3. Add normalized adapter model and deterministic identity.
4. Add corpus/encoding and unsupported diagnostics.
5. Add determinism/plugin/regression tests.
6. Add rebase guide, review fixes, and completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** pending
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending
