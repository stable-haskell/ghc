# Goal 0012 — Productionize Semantic Reachability, Weak Pointers, Finalizers, and Deadlock Detection

- **Status:** blocked
- **Mode:** RTS reachability implementation and hard gate
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0011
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

## Objective

Implement the accepted semantic reachability architecture, global safepoint tracing, Weak#/ephemeron fixed point, finalizer lifecycle, blocked-indefinitely detection for MVar/STM, stable-name cleanup, administrative-root release, logical compact serialization, and production metrics/failure handling.

## Hypotheses or required outcomes

- Complete generated trace descriptors for every runtime object/reference field.
- Global capability safepoint and root enumeration including foreign/bound-thread states.
- Ephemeron fixed-point activation/clearing and exactly-once finalizer scheduling.
- BlockedIndefinitelyOnMVar/STM classification preserving continuations.
- Stable-name administrative cleanup and stable-pointer root integration.
- Logical compact graph copy/serialization/import preserving sharing/cycles, with physical layout classified target-defined.
- HRP trigger/pause/retention metrics and bounded failure behavior.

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

- No physical custom collector unless Goal 0001 ADR selected it.
- No native GHC compact block/address parity.
- No reliance on host GC timing for exact trigger.
- No finalizer timing promise beyond the compatibility contract.

## Protected surfaces

- Goal 0001 decision criteria/artifacts and reachability oracle.
- Trace descriptor schema and true/admin root classification are governor-owned.
- Implementation writers cannot edit protected expected graph outcomes.
- No feature claim before multi-capability/native-frame cases pass.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Production trace descriptor generator/validator covering every runtime class.
- [ ] Global semantic stop/root publication/timeout protocol.
- [ ] HRP mark/fixed-point/transition implementation and bounded mark-set structures.
- [ ] Weak/finalizer/deadlock/stable cleanup state machines.
- [ ] Logical compact graph traversal/copy/serialize/import API and tests.
- [ ] Independent bounded graph reference model and protected corpus.
- [ ] Metrics, diagnostic bundles, trigger policy, admin-retention limits, and host-GC interaction tests.
- [ ] Explicit compatibility verdict for exact Weak#/deadlock claims.

## Implementation sequence

1. Reconcile all runtime object fields/roots/wait/native frames and fail on unclassified references.
2. Freeze production graph model, oracle cases, triggers, and resource thresholds before implementation.
3. Implement global safepoint/root publication and timeout/abort without tracing partial state.
4. Implement strong tracing and ephemeron/resource fixed point against the independent model.
5. Implement atomic weak clear/finalizer and blocked-fiber transition/requeue behavior.
6. Integrate stable tables, foreign roots, and admin-reference release.
7. Implement logical compact copy/serialization/import.
8. Run randomized graphs, multi-capability stress, representative lazy heaps, host GC variants, and adversarial review.
9. Issue exact support/target-defined/failure verdict; do not hide deviations.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: trace descriptors/root publication/global safepoint.
- Writer B: fixed-point/weak/finalizer/deadlock implementation after descriptors freeze.
- Later writer slice: compact logical serialization.
- Oracle/reviewer: independent graph model/protected outcomes and read-only concurrency/reachability review.
- Governor owns root classification, support verdict, and thresholds.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Every runtime Java reference field is classified and validated; deliberate unclassified fields fail the build/tests.
- [ ] Global semantic stop either publishes every capability/foreign state within bound or aborts without semantic transitions.
- [ ] Cyclic, chained, inactive-cycle, resurrection, and repeated-pass weak/finalizer cases match the selected oracle/reference model.
- [ ] Blocked fiber self-retaining MVar and mutual MVar/STM cycles receive correct blocked-indefinitely behavior without losing catchable continuations.
- [ ] Externally reachable resources prevent false blocked-indefinitely delivery.
- [ ] Finalizers and weak clearing transition exactly once under concurrent/repeated passes according to the selected profile.
- [ ] Stable-name cleanup preserves identity guarantees while avoiding unbounded administrative retention.
- [ ] Logical compact copy/serialize/import preserves values, sharing, and cycles; physical O(1)-GC/address behavior is documented target-defined.
- [ ] HRP pause, edge count, fixed-point rounds, and retention are measured; hard resource limits and timeout incidents work.
- [ ] Multi-capability, FFI-frame, bound-thread, and host-GC interaction stress passes.
- [ ] No unresolved critical/high reachability, premature clearing, leak, false-deadlock, finalizer, or safepoint finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] All Goal 0001 reachability cases.
- [ ] Independent/random graph reference model.
- [ ] Multi-capability and native-frame roots.
- [ ] Unclassified-field negatives.
- [ ] Finalizer resurrection/exactly-once.
- [ ] Blocked MVar/STM cycles and reachable-resource negatives.
- [ ] Compact sharing/cycle serialization.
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

1. Freeze production object/root/graph contract.
2. Add trace descriptors/root publication.
3. Add strong/fixed-point tracer.
4. Add weak/finalizer transitions.
5. Add blocked-indefinitely/stable cleanup.
6. Add compact logical serialization.
7. Add stress/metrics/host-GC qualification.
8. Support verdict, review, completion record.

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
