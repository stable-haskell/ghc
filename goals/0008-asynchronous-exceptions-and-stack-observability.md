# Goal 0008 — Implement Faithful Asynchronous Exceptions and Stack-Preserving Interruption

- **Status:** complete
- **Mode:** RTS semantics implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0007
- **Phase:** Phase C — sequential semantics
- **Created:** 2026-08-20

## Context

Asynchronous exceptions are the sharpest test that the Java stack is only an accelerator. Delivery during thunk evaluation must preserve/revert explicit update state without replaying observable `noDuplicate#`-protected effects or wedging black holes.

## Objective

Implement pending asynchronous exception queues, masking/interruptibility transitions, safe-point delivery, explicit-stack update preservation, preliminary `throwTo` rendezvous hooks, and stack-observability semantics sufficient for the later scheduler.

## Hypotheses or required outcomes

- Fiber async request queue and delivery state machine.
- Masking APIs/state and explicit restoration frames.
- Delivery only at semantic bounce/safe points.
- Thunk/black-hole/update preservation/reversion under interruption.
- `noDuplicate#` behavior and AP_STACK-like suspended computation representation where required by the profile.
- Pre-scheduler deterministic sender/target harness and complete event records.
- No use of Java thread interruption/forced termination as Haskell delivery.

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

- No full concurrent capability scheduler/MVar blocking; Goal 0009.
- No FFI interruptible-call implementation; Goal 0015.
- No optimization that delays delivery beyond declared profile bounds without tests.

## Protected surfaces

- Native-GHC noDuplicate/async oracle.
- Explicit-stack and safe-point invariants.
- Forbidden Java interruption/Thread.stop API checks.
- No test normalizer may erase duplicate observable effects.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Async request/delivery/mask state machines.
- [ ] Generated/runtime poll/bounce integration.
- [ ] Update-frame/black-hole handling and suspended-work representation.
- [ ] Deterministic event trace for enqueue, mask, delivery, unwind, acknowledgement, target death.
- [ ] Differential corpus for `throwTo`-relevant outcomes, noDuplicate/unsafePerformIO, black holes, stack capture, competing requests, and non-allocating loops.
- [ ] Static forbidden API scanner and runtime assertion that delivery occurs with accelerator stack quiescent.

## Implementation sequence

1. Freeze observable async/masking cases and oracle results before implementation.
2. Implement request queue, pending flags, mask state, and deterministic harness.
3. Add poll/bounce delivery and explicit unwind integration.
4. Implement update/black-hole preservation/revert and suspended work as required.
5. Add `noDuplicate#`/observable effect and competing-delivery cases.
6. Add non-allocating-loop poll profile and bounded delivery tests.
7. Run forbidden API/static and fresh adversarial async review.
8. Leave full synchronous `throwTo` sender scheduling to Goal 0009 while freezing the handshake interface.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: request/mask/delivery state machine and deterministic harness.
- Writer B: thunk/update/noDuplicate corpus and integration after interface freeze.
- Reviewer: read-only native oracle, hidden Java-stack state, forbidden API, and event ordering audit.
- Governor owns observable case matrix and handshake interface.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] No arbitrary Haskell exception is delivered through Java interruption, host stack exception injection, or forced thread termination.
- [ ] Delivery occurs only with explicit semantic state published and accelerator frames quiescent.
- [ ] Interruption at every thunk/update/black-hole transition leaves no wedged waiter or lost/duplicated update.
- [ ] `noDuplicate#`-protected observable-effect cases do not replay relative to the pinned native oracle.
- [ ] Masked, unmasked, interruptible, and uninterruptible transitions match the selected deterministic/native cases.
- [ ] Competing requests and target-death cases produce a deterministic valid state/event record.
- [ ] Non-allocating loops honor the declared poll profile and do not depend on allocation for all delivery.
- [ ] At least 100 async/mask/update differential or state-machine cases pass.
- [ ] No unresolved critical/high async, duplicate-effect, black-hole, or safe-point finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] Native differential async/noDuplicate corpus.
- [ ] State-machine injection at every update/delivery transition.
- [ ] Competing request/target death.
- [ ] Masked/interruptible matrix.
- [ ] Non-allocating loop polls.
- [ ] Forbidden Java API scan.
- [ ] Stack-quiescence assertions.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Any supported case requires capturing Java frames.
- Observable effects replay after interruption.
- Black holes/waiters can remain permanently wedged.
- Delivery latency cannot be bounded under the declared polling profile.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze async oracle/handshake contract.
2. Add request/mask state.
3. Add bounce delivery/unwind.
4. Add thunk/update/suspended-work behavior.
5. Add noDuplicate/competing/poll corpus.
6. Add forbidden API and event diagnostics.
7. Review and completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

> **Evidence owed (D1 / 2026-09-22):** Asynchronous exception delivery and masking under Goal 0023 ownership + one-lock must be re-proven. Differential corpus for throwTo-relevant outcomes is owed to Goal 0024 (WE-18 deferral remains visible). Prior signing remains historically complete.

**Status: complete.** Nine of nine criteria met at the signing pin `d9158387`
(tree `327b720486c16732483bdd385f5149619afcdb88`). Authoritative evidence is
`oracle/0008/AC-STATUS.md`. The green gate is
`oracle/0008/evidence/2026-09-20-completion-gate/make-ready.log`
(`GATE_DONE exit=0`, ends `ready: scaffold gates and spike gates passed`).

- **Outcome:** nine of nine criteria met. Async requests are a FIFO on the
  fiber, delivered only from the dispatcher when the freeze mask permits, and
  an interrupted thunk is published as an `ApStack` rather than replayed.
- **Prerequisite commits/artifacts verified:** Goal 0007 complete at
  `5d139ba4` (`oracle/0007/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0008/evidence/2026-09-19-reconciliation-gate/`.
- **Initial active-goal commit:** `ee862fe8` "Activate Goal 0008."
- **Final commit:** the commit carrying this record. Signing pin: `d9158387`.
- **Commits:** `ee862fe8` through `d9158387`.
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0008-INTERFACE-MAP.md`,
  `docs/testing/GOAL-0008-FREEZE.md`. Acceptance criteria section
  byte-identical to activation (sha256 prefix `c0a8b3d470c5d446`, heading
  included).
- **Delegated runs, branches, budgets, and integration verdicts:** implemented
  on `master`. No push.
- **Independent reviewer and findings:** read-only review of `e5f7d05e` found
  CRITICAL resume-snap, frame-order, second `ApStack` entry, and `blockedOn`
  gaps. Repairs landed in `d9158387` before the green gate. Tag `review-1334`
  remains current; ready log reports review not due (18 commits since).
- **Exact commands and results:** `make ready` inside `nix develop --offline`
  (non-login shell) at `d9158387`: spikes, `make check` (including
  `goal0008-tests`: `Ran 3 tests in 0.091s`, OK; e2e SelfCheck 55 lines),
  review-status, resources. Log cited above.
- **Positive/negative/regression/differential/stress tests:** `AsyncCheck`
  110 cases (mask matrix, competing requests, death records, ApStack update,
  non-allocating yield); forbidden-API scanner with a planted
  `Thread.currentThread().interrupt()` control.
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at the signing pin. STACK-006 expectations were not edited.
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  502.5 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** `0008-ready1` ran on a dirty tree and
  is not signing evidence. The signing run is `0008-ready2`.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** no new ADR; no new dependency.
  Java interruption is not Haskell delivery (ADR 0004, ADR 0013).
- **Target-defined/unsupported behavior introduced:** catch/raise/async remain
  RTS-only. `noDuplicate#` is single-entry `ApStack`, not a JSTG primop.
- **Remaining uncertainty:** synchronous `throwTo` sender blocking and
  multi-capability scheduling are Goal 0009.
- **Detached clean-checkout result:** not re-run; the signing-pin `make ready`
  was on this working tree at `d9158387` with a clean index for tracked paths.
- **Next permitted goal or remediation:** Goal 0009, status `ready`.

## D-036 guarded batch execution (2026-11-01)

`BlackholeInterruptCheck` (`40f9f3cf…`) now executes: 20/20 cases PASS in
0.092s at head `e8d895da9` (`ghc-jvm-rts.jar` SHA256
`32ee112fe39429a85c9a7ca3fe011ce82631133f8d415e62d8a9fd3c6267f807`),
bindings `/private/tmp/jvm-ghc-root-phase4-rts-batch-20261101/`. This pins
the native-faithful `RaiseAsync.c:404-420` `UNINTERRUPTIBLE` contract under
mask at the component RTS level. No production change; the report's
`INTERRUPTIBLE` fix direction stays NOT adopted and `DEFECTS.md` D-036 stays
`reported-contract-disputed`. Not compiled-Haskell, native-differential, or
whole-goal qualification.
