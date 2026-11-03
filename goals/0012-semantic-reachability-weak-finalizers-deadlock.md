# Goal 0012 — Productionize Semantic Reachability, Weak Pointers, Finalizers, and Deadlock Detection

- **Status:** blocked
- **Mode:** RTS reachability implementation and hard gate
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goals 0011, 0027
- **Phase:** Phase D — semantic reachability
- **Created:** 2026-08-20

## Context

Goal 0001 selected or revised the reachability architecture; the complete scheduler and memory substrate now expose real object kinds, roots, wait structures, native frames, stable tables, and finalizers. This goal turns the prototype into production semantics and revalidates it under concurrency and representative heaps.

Scope note (2026-09-29; ADR 0016 Erratum 1 E1.3; operator OD-C): this
goal owns CAF liveness — SRT-based collection of dead CAFs — and the
registry-weakening turn that comes with it (the `CafRegistry` strong
map is non-semantic only while class statics slots are strong; when
this goal makes CAF liveness SRT-based, the map must turn weak or be
cleared). Until then, program-lifetime CAF retention is a
target-defined divergence recorded in the INV-COMP-003 profile.

Narrowing revision (2026-10-01; verdict GOAL-0027-e1011a3e, operator
OF-1..OF-5; reviewed alongside Goal 0027, not folded into it): the HRP
core, weak registry, death detection, finalizer fibers, MVar
blocked-indefinitely classification, `performGC` routing, and the
D2a/D4b/D5/D6/D8 pins move to Goal 0027 (which this goal now depends
on). This goal keeps the remainder below. Rationale: the pulled-ahead
work has a different dependency set (no 0011 substrate); one goal
cannot honestly carry both. This revision also resolves the INDEX vs
0012 dependency mismatch: both now read `0011, 0027` (0023/0024 flow
transitively through 0027).

## Objective

On top of Goal 0027's HRP core, implement STM blocked-indefinitely
detection, stable-name cleanup, foreign-root integration (StablePtr roots in 0027),
logical compact serialization, CAF-liveness SRT with the
registry-weakening turn, multi-capability stress, FFI/bound-thread
roots, host-GC interaction qualification, and the exact-support
verdict. The HRP core, weak registry, death detection, finalizer
fibers, MVar classification, `performGC` routing, and D-pins are Goal
0027's (see the narrowing revision note above).

## Hypotheses or required outcomes

- Generated trace descriptors extend to the 0011-substrate and remainder classes (0027 covers the frozen baseline).
- Global capability safepoint and root enumeration extend to foreign/bound-thread states.
- Exactly-once weak clearing and finalizer scheduling hold under multi-capability stress (single-carrier proven in 0027).
- BlockedIndefinitelyOnSTM classification preserving continuations (MVar classification is Goal 0027's).
- Stable-name administrative cleanup (StablePtr roots are Goal 0027's).
- Logical compact graph copy/serialization/import preserving sharing/cycles, with physical layout classified target-defined.
- CAF-liveness SRT with the registry-weakening turn (per the CAF scope note above).
- Remainder HRP trigger/pause/retention metrics and bounded failure behavior.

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

- No physical custom collector unless Goal 0001 ADR selected it.
- No native GHC compact block/address parity.
- No reliance on host GC timing for exact trigger.
- No finalizer timing promise beyond the compatibility contract.
- No HRP core, weak registry, death detection, finalizer fibers, MVar
  classification, `performGC` routing, or D-differential pins; Goal
  0027 (this goal consumes them).

## Protected surfaces

- Goal 0001 decision criteria/artifacts and reachability oracle.
- Trace descriptor schema and true/admin root classification are governor-owned.
- Implementation writers cannot edit protected expected graph outcomes.
- No feature claim before multi-capability/native-frame cases pass,
  except single-carrier-scoped claims owned by Goal 0027 (amended
  2026-10-01 so 0027 can update its profile row under single-carrier
  only; remainder claims still need the full regime).

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Trace descriptor generator/validator extended to the 0011-substrate and remainder classes (baseline in 0027).
- [ ] Global semantic stop/root publication extended to foreign/bound-thread states.
- [ ] STM blocked-indefinitely classification and STM reachable-resource policy.
- [ ] Stable-name cleanup state machines (stable-pointer roots in 0027).
- [ ] Logical compact graph traversal/copy/serialize/import API and tests.
- [ ] CAF-liveness SRT and the registry-weakening turn.
- [ ] Independent bounded graph reference model extension and protected corpus for the remainder.
- [ ] Metrics, diagnostic bundles, trigger policy, stable-name/other admin-retention limits (weak registry/finalizer queue in 0027), and host-GC interaction tests.
- [ ] Explicit compatibility verdict for exact Weak#/deadlock claims.

## Implementation sequence

1. Verify Goal 0027's HRP core, weak registry, MVar classification, and D-pins landed with their evidence; reconcile remainder object fields/roots/wait/native frames and fail on unclassified references.
2. Freeze remainder graph model, oracle cases, triggers, and resource thresholds before implementation.
3. Extend global safepoint/root publication to foreign/bound-thread states with timeout/abort without tracing partial state.
4. Implement STM blocked-fiber classification/transition/requeue behavior against the independent model.
5. Implement stable-name cleanup and admin-reference release.
6. Implement CAF-liveness SRT with the registry-weakening turn.
7. Implement logical compact copy/serialization/import.
8. Run randomized graphs, multi-capability stress, representative lazy heaps, host GC variants, and adversarial review.
9. Issue exact support/target-defined/failure verdict; do not hide deviations.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: descriptor extension/foreign-root publication/STM classification.
- Writer B: stable-name cleanup/CAF SRT/compact implementation after descriptors freeze.
- Later writer slice: multi-capability stress and host-GC qualification.
- Oracle/reviewer: independent graph model/protected outcomes and read-only concurrency/reachability review.
- Governor owns root classification, support verdict, and thresholds.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Every runtime Java reference field added after Goal 0027's freeze (0011-substrate and remainder classes) is classified and validated; deliberate unclassified fields fail the build/tests.
- [ ] Global semantic stop publishes every capability/foreign/bound-thread state within bound or aborts without semantic transitions.
- [ ] Cyclic, chained, inactive-cycle, resurrection, and repeated-pass weak/finalizer cases still match the selected oracle/reference model under multi-capability stress (single-carrier proven in 0027).
- [ ] Mutual STM cycles and STM-blocked fibers receive correct blocked-indefinitely behavior without losing catchable continuations (MVar half moved verbatim to Goal 0027 per OF-1).
- [ ] Externally reachable STM resources prevent false blocked-indefinitely delivery (MVar half moved verbatim to Goal 0027 per OF-1).
- [ ] Finalizers and weak clearing transition exactly once under concurrent/repeated multi-capability passes according to the selected profile.
- [ ] Stable-name cleanup preserves identity guarantees while avoiding unbounded administrative retention.
- [ ] Logical compact copy/serialize/import preserves values, sharing, and cycles; physical O(1)-GC/address behavior is documented target-defined.
- [ ] CAF liveness is SRT-based with the registry-weakening turn; program-lifetime CAF retention is no longer target-defined.
- [ ] HRP pause, edge count, fixed-point rounds, and retention are measured for the remainder; hard resource limits and timeout incidents work.
- [ ] Multi-capability, FFI-frame, bound-thread, and host-GC interaction stress passes.
- [ ] No unresolved critical/high reachability, premature clearing, leak, false-deadlock, finalizer, or safepoint finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] All Goal 0001 reachability cases (remainder rows; HRP-core rows proven in 0027).
- [ ] Independent/random graph reference model (remainder extension).
- [ ] Multi-capability and native-frame roots.
- [ ] Unclassified-field negatives (post-0027 classes).
- [ ] Finalizer resurrection/exactly-once under multi-capability stress.
- [ ] Blocked STM cycles and STM reachable-resource negatives (MVar rows in 0027).
- [ ] Compact sharing/cycle serialization.
- [ ] CAF-liveness/registry-weakening cases.
- [ ] Pause/retention/resource stress across selected host GCs.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Any true semantic root remains unenumerable.
- Mandatory weak/deadlock cases diverge from the accepted Goal 0001 architecture.
- Tracing can transition state after an incomplete safepoint.
- Admin retention is structurally unbounded or correctness requires a physical custom heap not authorized by ADR.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Verify 0027 landing; freeze remainder object/root/graph contract.
2. Extend trace descriptors/root publication (foreign/bound states).
3. Add STM classification/stable-name cleanup.
4. Add CAF SRT/registry-weakening turn.
5. Add compact logical serialization.
6. Add stress/metrics/host-GC qualification.
7. Support verdict, review, completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slice: performGC routing, runtime closure tracing, weak-finalizer fiber scheduling (`927fbe68a`); HRP remainder follows the 0027 core sequence
- **Prerequisite commits/artifacts verified:** `927fbe68a`; artifacts `jvm/rts/src/ghcjvm/rts/WeakTrace.java`, `Weak.java`, `RootSnapshot.java`, `DEFECTS.md`, `docs/reports/support-matrix.json`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `927fbe68a` (Phase 20 `performGC` routing, HRP closure tracing, Weak finalizers, and 5 `weak-qual` checks)
- **Interfaces and protected paths reconciled:** INV-HEAP-001/002/003; RTS roots classified; no Java-stack dependence (INV-STACK-001..005 intact)
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; qualification via `rts-opt-gc-check` at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none in this turn
- **Remaining uncertainty:** remainder root/foreign-state work follows the 0027 HRP sequence
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** 0027 HRP core, then 0011/0024-gated remainder
