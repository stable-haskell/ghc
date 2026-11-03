# Goal 0018 — Optimize the Qualified Runtime Without Weakening Semantics

- **Status:** blocked
- **Mode:** performance implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0017
- **Phase:** Phase F — optimization
- **Created:** 2026-08-20

## Context

The qualified baseline is intentionally conservative: explicit frames, generic apply, host-object closures, result banks, global semantic tracing, and class loading may impose costs. Optimization is now safe only when every transformation retains the frozen conformance corpus and has a measured workload benefit.

## Objective

Establish reproducible performance baselines and implement evidence-driven JIT/runtime optimizations—especially bounded direct calls, loops, specialized apply/results, allocation avoidance, class grouping, scheduler/HRP improvements—without changing compatibility classifications.

## Hypotheses or required outcomes

- Reproducible benchmark suite and raw-sample database.
- Profiles for startup, allocation, lazy workloads, unknown calls, scheduler, HRP, TH, FFI, package programs.
- Bounded direct-call region expansion with proof/runtime assertions.
- Arity/RuntimeRep specialization, result-bank optimization, closure grouping/sharding tuning.
- Allocation avoidance/scalarization opportunities visible to JVM JIT.
- Scheduler/HRP trigger/descriptor/mark-set optimization.
- Performance regression budgets and rollback records.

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

- No semantic test/threshold/exclusion changes.
- No benchmark-only code paths.
- No private JVM/Unsafe trick without ADR.
- No promise of native-GHC parity absent evidence.

## Protected surfaces

- Goal 0017 qualified commit/corpus and compatibility classifications.
- Benchmark methodology/raw samples.
- Direct-call/safepoint/stack invariants.
- No writer may edit expected performance thresholds after its result.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Benchmark harness with machine/JVM/GC/warmup/sample manifests.
- [ ] Baseline report across strict numeric, lazy allocation, higher-order, scheduler, STM, HRP, TH, FFI, startup/metaspace, and representative packages.
- [ ] Optimization patches each with hypothesis, profile, conformance proof, benchmark result, and rollback.
- [ ] Direct-call/live-state verifier enhancements.
- [ ] JFR/JIT/classloader/metaspace diagnostics where useful.
- [ ] Performance regression targets with robust variance policy.
- [ ] Final report separating throughput, latency, startup, memory, and pause behavior.

## Implementation sequence

1. Freeze benchmark methodology and qualified baseline before optimization.
2. Profile and rank bottlenecks; do not assume trampoline or HRP dominance.
3. Implement one optimization at a time behind a switch where practical.
4. Run full affected differential suite, then full Goal 0017 corpus before accepting.
5. Collect raw repeated samples and compare against frozen thresholds/variance.
6. Prioritize direct-call/loop/apply/result/class grouping/allocation optimizations based on evidence.
7. Optimize scheduler and HRP only with invariant/stress tests active.
8. Reject or revert neutral/regressive/semantically risky changes; preserve evidence.
9. Run independent performance-methodology and semantic review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Read-only profiler/research agent ranks opportunities from raw data.
- At most two disjoint optimization writers (for example backend call lowering and runtime HRP), each with frozen benchmark/semantic contracts.
- Reviewer independently reruns conformance and inspects benchmark methodology.
- Governor owns acceptance thresholds and integration.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Benchmark suite is reproducible enough to distinguish material changes and records raw samples/configuration.
- [ ] No accepted optimization changes Goal 0017 support classifications or fails the full qualified corpus.
- [ ] Direct-call expansion maintains bounded depth and semantic-safe-point live-state assertions under stress.
- [ ] Accepted optimizations demonstrate a material benefit on their stated workload without unacceptable regression outside declared budgets.
- [ ] Startup, metaspace/classloader, allocation, throughput, latency, and HRP pause/retention are reported separately.
- [ ] No benchmark-only semantic shortcuts, hidden JVM flags, or unpinned environment changes enter release defaults.
- [ ] Neutral/regressive experiments are reverted or remain disabled with evidence, not hidden.
- [ ] No unresolved critical/high semantic, JIT, benchmark-methodology, resource, or portability finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Frozen benchmark suite/raw samples.
- [ ] Full Goal 0017 conformance per accepted optimization.
- [ ] Direct-call hidden-live/depth stress.
- [ ] Scheduler/JMM/HRP stress.
- [ ] Startup/metaspace/classloader soak.
- [ ] Performance regression variance tests.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- An optimization needs weaker semantics or oracle changes.
- Benchmark variance/methodology cannot support the claimed benefit.
- Private unsafe JVM mechanisms are required without ADR.
- Resource regression exceeds hard budget.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze benchmark methodology/baseline.
2. Add profiling/diagnostic tooling.
3. Accept/reject backend call/apply/result optimizations.
4. Accept/reject allocation/class-layout optimizations.
5. Accept/reject scheduler/HRP optimizations.
6. Set regression budgets/defaults.
7. Final performance/conformance review and completion.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slice: `RuntimeOptimizationAndGcCheck.java` trampoline/stack-flatness and multi-GC equivalence (`7ac6bffec`)
- **Prerequisite commits/artifacts verified:** `7ac6bffec`; artifacts `jvm/rts/test/ghcjvm/rts/RuntimeOptimizationAndGcCheck.java`, `tests/bench/test_harness_smoke.py`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `7ac6bffec` (Phase 25 `RuntimeOptimizationAndGcCheck.java` trampoline/stack-flatness and multi-GC equivalence)
- **Interfaces and protected paths reconciled:** identical computed runtime digests across collectors; no threshold weakened
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; multi-GC digest equivalence at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none; GC timing stays implementation-dependent per the matrix
- **Remaining uncertainty:** further optimization stays bounded by the qualified semantic digests
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** 0019 release packaging of the qualified runtime (delivered in Phase 26)
