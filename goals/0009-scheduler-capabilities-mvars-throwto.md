# Goal 0009 — Implement Capabilities, Fibers, MVars, Masking, and Synchronous throwTo

- **Status:** blocked
- **Mode:** concurrent RTS implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0008
- **Phase:** Phase D — concurrent runtime
- **Created:** 2026-08-20

## Context

Sequential fiber semantics and asynchronous delivery now need a real M:N runtime. Delegating to Loom or one Java thread per Haskell thread would surrender the scheduler/reachability/safe-point control required by GHC semantics.

## Objective

Implement platform-thread capabilities, runtime-owned fibers, runnable/block queues, preemption/fairness, MVars, synchronous `throwTo` rendezvous, masking/interruptible blocking, cancellation cleanup, and deterministic scheduler instrumentation.

## Hypotheses or required outcomes

- Capability/fiber scheduler with configurable capability count.
- Deterministic single-capability mode and stress multi-capability mode.
- MVar full/empty/read/take/put/try operations and waiter policy.
- Synchronous sender acknowledgement semantics for `throwTo`.
- Fiber lifecycle, cancellation, target death, capability migration/affinity.
- Global semantic-safepoint handshake substrate for Goal 0012.
- Scheduler event log and deterministic replay/model tests.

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

- No STM/sparks/NIO/bound threads; Goal 0010.
- No production HRP/blocked-indefinitely decision; Goal 0012.
- No use of Loom as semantic scheduler.
- No performance tuning beyond eliminating obvious unbounded contention.

## Protected surfaces

- Scheduler state-machine/ordering contract and native oracle.
- Async semantics from Goal 0008.
- No Java interruption as delivery.
- No implementation-agent edits to protected deterministic schedules.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Capability/fiber scheduler, queues, lifecycle, migration/affinity.
- [ ] MVar implementation with waiter/cancellation metadata.
- [ ] `throwTo` sender-target handshake integrated with masks and target death.
- [ ] Preemption/poll/fairness accounting and global safepoint handshake.
- [ ] Deterministic scheduler/model checker or trace replay harness.
- [ ] Multi-capability JMM stress suite and event diagnostics.
- [ ] Resource/process shutdown and orphan-fiber checks.

## Implementation sequence

1. Freeze scheduler/MVar/throwTo state machines and deterministic event vocabulary.
2. Implement one-capability runnable scheduler and fiber lifecycle.
3. Add blocking/wakeup and MVars under deterministic schedules.
4. Add `throwTo` sender rendezvous, masks, cancellation, and target death.
5. Add multi-capability queues/migration and VarHandle/JMM ordering.
6. Add global safepoint handshake and timeout incident behavior.
7. Run model/replay/property cases, stress, and fresh concurrency review.
8. Keep blocked-indefinitely semantic decisions stubbed behind the Goal 0012 interface.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: capability/fiber scheduler/lifecycle.
- Writer B: MVar/throwTo state machines after shared interfaces freeze.
- Reviewer/oracle: read-only deterministic model/JMM/fairness and Java-thread API audit.
- Governor owns state machines, event vocabulary, and safe-point interface.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] Deterministic one-capability runs reproduce the same scheduler trace for committed seeds.
- [ ] MVar operations match the selected behavior for full/empty, read/take/put/try, FIFO/single wakeup where required, cancellation, and exception races.
- [ ] `throwTo` sender blocks/acknowledges according to the selected profile across mask, target blocking, target death, and competing delivery cases.
- [ ] No waiter remains registered after cancellation/async exception/target exit; no double wakeup occurs.
- [ ] Multi-capability stress passes JMM/race tests without Java monitor behavior becoming an accidental public guarantee.
- [ ] Global semantic safepoint handshake publishes all current fibers or fails with a bounded incident; it never traces partial state.
- [ ] Capability/fiber shutdown leaves no non-daemon thread/process/socket leak.
- [ ] At least 150 deterministic scheduler/MVar/throwTo cases and bounded multi-capability stress pass.
- [ ] No unresolved critical/high scheduler, JMM, fairness, lifecycle, or async-rendezvous finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Reference scheduler state model/traces.
- [ ] 150+ deterministic cases.
- [ ] MVar cancellation/wakeup race property tests.
- [ ] throwTo/mask/target-death matrix.
- [ ] Multi-capability stress/jcstress-style tests.
- [ ] Global safepoint timeout/publication tests.
- [ ] Shutdown/leak tests.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Correct `throwTo` requires host interruption or Java-stack capture.
- Waiter cleanup cannot be made race-safe.
- Global safepoint cannot publish all fibers under bounded conditions.
- Multi-capability memory ordering remains unexplained after two attempts.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze scheduler/MVar/throwTo contracts.
2. Add one-capability scheduler/lifecycle.
3. Add MVars/block/wakeup.
4. Add throwTo/masking/cancellation.
5. Add multi-capability queues/JMM.
6. Add global safepoint/shutdown.
7. Add model/stress/review and completion.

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
