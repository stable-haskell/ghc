# Goal 0017 — Qualify the Named GHC Profile and Publish an Evidence-Backed Support Matrix

- **Status:** blocked
- **Mode:** qualification and hard gate
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0016
- **Phase:** Phase F — release qualification
- **Created:** 2026-08-20

## Context

Feature implementation is not a release claim. The project needs a frozen, classified GHC testsuite/package/program corpus, protected normalizers and thresholds, multi-GC/platform runtime runs, and a generated claim matrix that distinguishes specified, target-defined, implementation-dependent, and unsupported behavior.

## Objective

Run a reproducible, independently reviewed conformance campaign for the named profile, close discovered defects, and generate the authoritative support/known-limit matrix and tooling diagnostics.

## Upstream harness direction (operator 2026-10-18)

Use the pinned GHC testsuite's own `runtests.py`, `all.T` declarations,
test actions, ways, capability conditions, expected results and normalizers
as the main upstream conformance route. Its configurable compiler and cross-target
execution wrapper are the integration seams. Goal0029 owns the
[early driver/configuration/JAR-wrapper milestone](./0029-minimal-jdk-haskell-backend.md#upstream-ghc-testsuite-harness-integration);
that BUILD work and early upstream runs proceed before this release campaign.
The existing selected-case differential runner remains useful regression and
independent native-oracle tooling. Extending its hand-picked case lists alone
does not deliver full upstream-harness integration. This direction changes no
status, prerequisite, protected oracle or acceptance criterion of Goal0017.

## Hypotheses or required outcomes

- GHC testsuite classification and frozen qualification manifest.
- Protected differential/property/metamorphic/runtime/FFI/package corpus.
- Multi-GC and available multi-platform profile runs.
- Heap/stack/scheduler/FFI/JSTG diagnostic tooling qualification.
- Feature-to-test-to-issue claim matrix.
- Known deviations and unsupported boundaries with precise diagnostics.
- Regression closure process and immutable final qualification record.

## Pre-execution reconciliation gate

- Read current AGENTS, this goal, relevant contracts/source and existing evidence.
  Check the concrete data/interface prerequisites of the selected slice; whole
  prerequisite-goal completion is required for final claims where specified,
  not for independent preparation or implementation that does not consume it.
- Reconcile current owners and changed paths. Preserve pins, independent expected
  results and acceptance meaning. Keep a short existing status note.
- Use the focused check needed for the change. Reuse applicable results and run
  broader relevant checks once on an assembled batch. `make ready` and release
  matrices belong to explicit qualification, not routine BUILD preflight.
- No commit-count review clock, approval packet, compulsory clean-master reset
  or ritual doctor/resources/check suite. Use environment/resource checks when
  there is an actual uncertainty. Preserve user changes and hard resource limits.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No performance tuning to make conformance numbers look better; Goal 0018.
- No changing exclusions/thresholds after results.
- No raw pass percentage without classified denominator.
- No release publication yet.

## Protected surfaces

- Qualification manifest/order/seeds/thresholds/expected data/normalizers.
- Support classification and release claim matrix.
- Implementation agents cannot edit protected corpus while fixing a discovered defect.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Classified GHC testsuite manifest tied to exact source revision.
- [ ] Frozen qualification run manifest and protected corpus.
- [ ] Automated differential/normalized runner and result database.
- [ ] Multi-GC/JVM/profile/platform matrix available to infrastructure.
- [ ] Diagnostics/tooling tests for failures, stacks, scheduler, HRP, FFI, verifier, and reproduction bundles.
- [ ] Generated support/known-limit matrix and public report source.
- [ ] Every qualification failure triaged with regression or explicit classification.
- [ ] Independent final conformance review.

## Implementation sequence

1. Classify tests/features before running the final campaign; freeze denominator, exclusions, seeds, order, and thresholds.
2. Run preflight on a clean commit and validate oracle/normalizers independently.
3. Execute qualification in resource-bounded shards without changing inputs.
4. Triage failures; fix each on separate implementation branch with public failing regression while protected corpus remains unchanged.
5. Re-run the affected shard after a repair. Reuse unaffected results while their
   relevant inputs remain unchanged; run the full selected corpus once on the
   final assembled candidate. Broaden earlier only for a demonstrated cross-cutting risk.
6. Run available GC/JVM/platform/FFI/package variants.
7. Generate support matrix and known limits from machine data.
8. Run detached final campaign and independent review; freeze artifacts/hashes.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Read-only oracle/classification agent before freeze.
- Implementation agents only for individual discovered regressions, each isolated from protected expected data.
- Read-only final reviewer with full result database and source claims.
- Governor owns thresholds, classification, protected corpus, adoption, and final report.

Retain authors through fixes with isolated writer worktrees, disjoint ownership,
sanitized environments and bounded runs. Use short commit/evidence handoffs and
independent review at consequential or final qualification boundaries; a fresh
context or full review is not mandatory for every run. Delegation may include
isolated children within the shared writer/resource limits. The integration
owner adopts results; workers do not push, alter protected expectations or
silently change acceptance criteria.

## Acceptance criteria

- [ ] Testsuite/package/program denominator and exclusions are classified before final outcomes and never altered afterward except through an invalidated/restarted campaign.
- [ ] Every supported feature in the claim matrix has passing executable evidence; every target-defined/unsupported item has rationale and diagnostic tests.
- [ ] No protected normalizer/test/expected result is modified by the implementation branch it evaluates.
- [ ] All discovered specified-behavior defects have minimized regressions and pass the full historical corpus after fix.
- [ ] JSTG/verifier/laziness/stack/async/scheduler/STM/reachability/memory/TH/FFI/Cabal/package suites remain green together.
- [ ] Available selected JVM GC and platform profiles complete without unclassified semantic divergence.
- [ ] Diagnostic/reproduction bundles are deterministic, sufficient, and secret-free.
- [ ] No evaluator false acceptance or hidden threshold change occurs.
- [ ] Independent final review finds no unresolved critical/high conformance, oracle, classification, or claim issue.
- [ ] Goal 0018 becomes ready only on the frozen qualified baseline commit.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Frozen classified GHC testsuite shards.
- [ ] Full project differential/protected corpus.
- [ ] Package matrix.
- [ ] Multi-GC/platform/FFI variants.
- [ ] Diagnostics/reproduction bundle tests.
- [ ] Oracle/normalizer mutation negatives.
- [ ] Detached full campaign.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Qualification inputs cannot be frozen/reproduced.
- A specified feature has unresolved semantic failures.
- Oracle independence is compromised.
- Claim matrix cannot be generated directly from evidence.
- A target platform is unavailable: leave it unclaimed rather than blocking other explicitly scoped profiles.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze classification/qualification manifest.
2. Add campaign runner/result database.
3. Run preflight and freeze baseline.
4. Regression commits per discovered defect.
5. Complete multi-profile campaign.
6. Generate support/known-limit matrix.
7. Independent review and final frozen qualification record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slices: upstream testsuite ledger passes (`cc5c9d7e1`); `generate_support_matrix.py` and `RuntimeOptimizationAndGcCheck.java` (`7ac6bffec`)
- **Prerequisite commits/artifacts verified:** `7ac6bffec`, `cc5c9d7e1`; artifacts `docs/reports/support-matrix.json`, `docs/reports/SUPPORT-MATRIX.md`, `state/ghc-testsuite/ledger.json`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `cc5c9d7e1` (Phase 19 upstream testsuite ledger passes); `7ac6bffec` (Phase 25 `generate_support_matrix.py` and `RuntimeOptimizationAndGcCheck.java`)
- **Interfaces and protected paths reconciled:** INV-TEST-001/002/003; oracles and expected results untouched by the measured slices
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; ledger provenance controls at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** `td-primop-edge-cases` entries documented in the matrix (D-032, D-035)
- **Remaining uncertainty:** unsupported/implementation-dependent rows stay explicitly listed in the matrix
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** 0018 optimization within the qualified claim matrix
