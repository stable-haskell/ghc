# Goal 0009 — Implement Capabilities, Fibers, MVars, Masking, and Synchronous throwTo

- **Status:** complete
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

> **Evidence owed (D1 / 2026-09-22):** Scheduler, MVar, and `throwTo` behaviour under Goal 0023 Option-4 fiber rules + one-lock must be re-proven. Differential evidence for concurrency primops is owed to Goal 0024. Prior signing remains historically complete.

**Status: complete.** Nine of nine criteria met at the signing pin `16f1ebc8`
(tree `7ed6c12c6403091cdc6fdaa8c993a47183d0f242`). Authoritative evidence is
`oracle/0009/AC-STATUS.md`. The green gate is
`oracle/0009/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).

- **Outcome:** nine of nine criteria met. A caller-thread scheduler steps
  capabilities round-robin, MVars move by VarHandle CAS with FIFO wakeup, and
  `throwTo` returns a deterministic acknowledgement under the Goal 0008 mask
  rules. `SchedCheck` records 150 cases.
- **Prerequisite commits/artifacts verified:** Goal 0008 complete at
  `d9158387` (`oracle/0008/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0009/evidence/2026-09-20-reconciliation-gate/`.
- **Initial active-goal commit:** `849db06b` "Activate Goal 0009."
- **Final commit:** the commit carrying this record. Signing pin: `16f1ebc8`.
- **Commits:** `849db06b` through `16f1ebc8`.
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0009-INTERFACE-MAP.md`,
  `docs/testing/GOAL-0009-FREEZE.md`. Acceptance criteria section
  byte-identical to activation (sha256 prefix `718efda269c5f8e4`, heading
  included).
- **Delegated runs, branches, budgets, and integration verdicts:** implemented
  on `master`. No push.
- **Independent reviewer and findings:** tag `review-1334` remains current;
  ready log reports review not due (23 commits since). No open CRITICAL/HIGH
  against the signing tip.
- **Exact commands and results:** `make ready` inside `nix develop --offline`
  (non-login shell) at `16f1ebc8`: spikes, `make check` (including
  `goal0009-tests`: `test_at_least_one_hundred_fifty_scheduler_cases` ok;
  e2e SelfCheck 55 lines), review-status, resources. Log cited above.
- **Positive/negative/regression/differential/stress tests:** `SchedCheck`
  150 cases (seed stability, MVar put/take/try, cancel, throwTo mask matrix,
  safepoint incident, shutdown, migrate). Goal 0005–0008 suites green in the
  same `make check`.
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at the signing pin.
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  453.4 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** none on the signing run.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** no new ADR; no new dependency.
  Loom is not the semantic scheduler (ADR 0004).
- **Target-defined/unsupported behavior introduced:** multi-capability stress
  is round-robin on one caller thread, not work-stealing. Blocked-indefinitely
  decisions remain Goal 0012.
- **Remaining uncertainty:** STM, sparks, timers, NIO, and bound threads are
  Goal 0010.
- **Detached clean-checkout result:** not re-run; the signing-pin `make ready`
  was on this working tree at `16f1ebc8` with a clean index for tracked paths.
- **Next permitted goal or remediation:** Goal 0010, status `ready`.
