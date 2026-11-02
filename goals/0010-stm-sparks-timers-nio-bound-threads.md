# Goal 0010 — Implement STM, Sparks, Timers, NIO I/O, and Bound Threads

- **Status:** active
- **Mode:** concurrent RTS and IO implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009; completion also requires Goal 0023 plus differential evidence (operator D1, 2026-09-22)
- **Phase:** Phase D — concurrent runtime
- **Created:** 2026-08-20
- **Signing at `9060cffe`:** **VOID** (operator D1, 2026-09-22). Open CRITICAL
  findings contradict that signing. Evidence paths that establish the void:
  `oracle/0010/evidence/2026-09-21-adversarial-review-remediation/`,
  `oracle/0010/evidence/2026-09-21-repair2-independent-review/`,
  `oracle/0010/evidence/2026-09-21-repair3-independent-review/`.
  Goal 0010 returns to active and completes only through Goal 0023 plus honest
  differential evidence. Live status: `oracle/0010/AC-STATUS.md` (VOID / active).
## Context

The scheduler core is insufficient for modern `base`: STM, parallel sparks, timers, I/O waits, and OS-thread-bound Haskell execution introduce additional cancellation, wakeup, reachability, and FFI-facing state.

## Objective

Implement the remaining core concurrency and I/O substrate with explicit state machines, deterministic models, bounded native/platform integration, and no dependence on private GHC event-manager internals.

## Hypotheses or required outcomes

- TVars, transaction logs, validation/commit, retry watch sets, `orElse`, and async cleanup.
- Spark lifecycle and work-stealing deques.
- Timer manager and cancellation.
- NIO/Selector-backed wait/device substrate and encoding adapter boundaries.
- Bound Haskell threads on dedicated platform threads and thread-identity tests.
- Integration with scheduler events, safepoints, and later reachability metadata.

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

- No full high-level Handle/base port; Goal 0013.
- No ordinary C FFI implementation; Goal 0015.
- No private `GHC.Event` compatibility guarantee.
- No performance-first lock-free design without reference correctness.

## Protected surfaces

- STM reference model/expected traces.
- Scheduler/async invariants.
- Native thread identity fixtures.
- No broad network access in tests.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] STM runtime and independent small reference model.
- [ ] Spark/work-stealing structures and accounting.
- [ ] Timer service with deterministic virtual-time test mode.
- [ ] NIO selector/device abstraction and sandboxed pipe/socketpair fixtures.
- [ ] Bound-thread runtime and native thread-ID test helper.
- [ ] Cancellation/exception/close/wakeup/leak corpus.
- [ ] Observability and resource metrics.

## Implementation sequence

1. Freeze STM and I/O wait state machines plus reachability edge metadata.
2. Implement STM in deterministic one-capability mode, including retry/orElse.
3. Integrate async cancellation and multi-capability commit ordering; add stress.
4. Implement sparks and work stealing with deterministic accounting tests.
5. Implement virtual-time timers, then real timers.
6. Implement NIO wait/device abstraction and cancellation/close races.
7. Implement bound threads and native identity helper.
8. Run combined stress, shutdown/leak, and fresh concurrency/IO review.

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: STM/model/tests.
- Writer B: timers/NIO/bound threads after interfaces freeze; sparks may be a later sequential slice.
- Reviewer: read-only STM serializability, cancellation, selector lifecycle, and thread identity audit.
- Governor owns shared scheduler/reachability interfaces.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

- [ ] STM commits are atomic/validated under the reference model; retry/orElse/wakeup cases match the selected profile.
- [ ] Async exceptions/cancellation remove retry watches and do not produce stale/double wakeups.
- [ ] Bounded randomized STM schedules preserve invariants and terminate under test budgets.
- [ ] Spark creation/conversion/fizzle accounting and work stealing preserve at-most-once evaluation obligations.
- [ ] Virtual-time timer tests are deterministic; real timer behavior stays within declared tolerances without timing-sensitive flakiness.
- [ ] NIO waits unblock/cancel/close cleanly and do not leak selectors/channels/threads.
- [ ] Bound Haskell actions observe stable native OS-thread identity for the promised scope.
- [ ] All new wait structures expose classified reachability metadata for Goal 0012.
- [ ] No unresolved critical/high serializability, cancellation, I/O lifecycle, thread identity, or JMM finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] STM model/property/stress.
- [ ] retry/orElse/async cleanup.
- [ ] Spark/work-steal deterministic and stress.
- [ ] Virtual/real timer tests.
- [ ] NIO pipe/socketpair wait/cancel/close.
- [ ] Bound native thread ID.
- [ ] Combined shutdown/leak/resource tests.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- STM behavior cannot be reconciled with selected semantics.
- NIO implementation requires private/unportable APIs for the baseline profile.
- Bound-thread identity cannot be maintained.
- Wait structures cannot expose sufficient safe reachability metadata.

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Freeze STM/wait/reachability interfaces.
2. Add deterministic STM/reference model.
3. Add multi-capability STM/async stress.
4. Add sparks/work stealing.
5. Add timers.
6. Add NIO device/wait.
7. Add bound threads and combined review.
8. Completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

**Status: active.** The signing at `9060cffe` is **void** (operator D1,
2026-09-22). Evidence:
`oracle/0010/evidence/2026-09-21-adversarial-review-remediation/`,
`oracle/0010/evidence/2026-09-21-repair2-independent-review/`,
`oracle/0010/evidence/2026-09-21-repair3-independent-review/`.
Prior completion prose below is retained as historical context only and must
not be cited as a live completion claim. Completion requires Goal 0023 plus
differential evidence. Live AC-STATUS: `oracle/0010/AC-STATUS.md` (VOID / active).

> Historical (voided) completion claim at re-sign tip — do not cite:
> Status was complete; nine of nine criteria claimed met. Authoritative file was
> `oracle/0010/AC-STATUS.md` (now voided). Re-sign gate was
> `oracle/0010/evidence/2026-09-21-resign-gate/make-ready.log`.

- **Outcome:** signing void; goal active. Historical nine-of-nine claim retained
  only under the voided AC-STATUS heading.
- **Prerequisite commits/artifacts verified:** Goal 0009 complete at
  `16f1ebc8` (`oracle/0009/AC-STATUS.md`). Reconciliation evidence:
  `oracle/0010/evidence/2026-09-20-reconciliation-gate/`.
- **Initial active-goal commit:** `daabe52c` "Activate Goal 0010."
- **Remediation reopen:** `866932da` (void prior signing; park 0011).
- **Final commit:** the commit carrying this record. Signing tip before this
  completion commit: `7f2b46c4`.
- **Commits:** `daabe52c` through this completion (including `90c80b1b`,
  `c4c74eac`, H10/M* tip, hash refresh).
- **Interfaces and protected paths reconciled:**
  `docs/architecture/GOAL-0010-INTERFACE-MAP.md` (M1 §2a),
  `docs/testing/GOAL-0010-FREEZE.md` (H6 AC7). Acceptance criteria section
  byte-identical to activation (sha256 prefix `18686a1b774463dc`, heading
  included).
- **Delegated runs, branches, budgets, and integration verdicts:** implemented
  on `master`. No push.
- **Independent reviewer and findings:** multipass REVIEW
  `oracle/0010/evidence/2026-09-20-adversarial-review-multipass/REVIEW.md`
  drove remediation. Tag `review-1334` remains current; ready log reports
  review not due (38 commits since). No open CRITICAL/HIGH at re-sign; remaining
  MEDIUM explicitly bounded in AC-STATUS.
- **Exact commands and results:** `make ready` inside `nix develop` at
  `7f2b46c4`: spikes, `make check` (including `goal0010-tests`: both unittest
  methods ok), review-status, resources. Log cited above.
- **Positive/negative/regression/differential/stress tests:** `StmCheck` 199
  cases; `StmTraceDump` + model agreement; Goal 0005–0011 suites green in the
  same `make check` (0011 corpus present while 0011 stayed parked ready).
- **Oracle/profile/source/artifact hashes:** handoff `MANIFEST.json` /
  `SHA256SUMS` at `7f2b46c4`; post-remediation evidence under
  `oracle/0010/evidence/2026-09-21-*`.
- **CPU/RSS/disk/process/model/log use:** ready log records 32.0 GiB physical,
  129.1 GiB filesystem free at the end of the gate. One heavy job at a time.
- **Infrastructure retries/incidents:** first resign attempt failed validate
  (stale MANIFEST); fixed by hash refresh `7f2b46c4` then green ready.
- **Defects and permanent regressions:** none left open as CRITICAL or HIGH.
- **Architecture/security/licensing decisions:** no new ADR; FFM/NIO only;
  Loom is not the semantic scheduler (ADR 0004). Bound tid is JVM carrier id
  until FFM gettid (Goal 0015).
- **Target-defined/unsupported behavior introduced:** multi-capability STM
  stress remains one-caller-thread stepping; BlockedIndefinitelyOnSTM delivery
  is Goal 0012; REAL timers are polled via `Scheduler.pollIngress` (no private
  driver thread).
- **Remaining uncertainty:** Goal 0011 memory substrate; Goal 0012 HRP
  classification over WaitEdge descriptors.
- **Detached clean-checkout result:** signing-tip `make ready` on this working
  tree at `7f2b46c4` with a clean index for tracked paths required by the gate.
- **Next permitted goal or remediation:** Goal 0011, status `ready` (not
  auto-activated).

~~Voided prior claim at `e9c52b3f` (stm-cases 182 / pre-review) retained only
as historical context; do not cite it as evidence.~~

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). IDs owned here, all
`reported` unless noted, current checks pending: D-001 (NioWait
close), D-002 (unwind drops txn frame), D-003 (orElse resume),
D-005 (ingress drops IOExceptions), D-006 (SparkPool races),
D-007 (snapshot spin), D-010 (noDuplicate — reported-unreproduced,
no stack-copy proposal adopted), D-029 (orElse parent chain),
D-037 (STM lock recursion — source-superseded-only: iterative
lockAll/unlockAll observed, pointer `90c80b1b` untied, evidence
owed). Notes only: D-028, D-031 (owned by 0023). No product
change; no new acceptance requirements.

## Current defect remediation scope (2026-10-21, source only)

The [single defect ledger](../DEFECTS.md) carries per-ID bindings and
limitations. D-001 has a current structural fix and an existing NIO race
check; fresh execution remains pending. D-003 is currently demonstrated
only in the Java helper path, not compiled catchRetry#. D-037 now has
identified actual-StmTxn 20,000-TVar regressions introduced with iterative
locking in `2c31f3292`; no aggregate historical result is promoted.

D-002's first bounded implementation repairs only the outer ATOMICALLY
boundary during asynchronous unwind. Pinned matching GHC
`rts/RaiseAsync.c:1001-1042` requires replacing the aborted transaction's
residual stack with a fresh `atomically(saved action)` call when an UPDATE
can later resume it. The internal capture-free restart frame carries only
one explicit action reference; it invokes existing `AtomicallyFrame.push`
and `Stm.enterNullaryAction` under the resumer's current parent context.
Reserve failure precedes transaction mutation. Previously published inner
AP_STACKs, outer continuation/mask frames and thunk sharing remain intact.
No old transaction or watch state is serialized into the seed.

Source candidate `43c7ce61b08f8f87c239589dd73023f3f2810caa` changes
only AsyncUnwind and the new internal AtomicallyRestartFrame. Independent
regression `b011d994` followed by `1719396ce451dd08f4189265cf888f83079bc635`
uses real Thunk/UPDATE/AtomicallyFrame/Dispatcher paths and checks abort
isolation, fresh transaction identity, prefix/suffix preservation and sharing.
Complete product/regression source review is independently SOURCE CLEAR.
All compilation, parent RED, corrected GREEN and native/JVM execution are
UNRUN. Inner-UPDATE, mask, underflow and reserve-failure controls remain
uncovered. CatchRetry child-read retention and child-boundary-straddling
updates remain unresolved; no full D-002 or Goal 0010 completion is claimed.
No architecture/profile/public RTS ABI or acceptance criterion changes.

## Additional current-profile defect dispositions (2026-10-21, source only)

See the [single ledger's source reconciliation](../DEFECTS.md#current-d-005d-019d-030-source-reconciliation-2026-10-21)
for exact candidate/source bindings and scope. D-005 remains a Java NIO/Scheduler
unexpected-I/O-failure gap without a demonstrated compiled-Haskell path.
D-019's reported handler/unwind mask mechanism is source-superseded by
17f02a16a; current execution is still unrun. D-030's missing mask capture also
appears in the pinned GHC source, which explicitly documents that bug. A real
native/JVM mask-and-sharing discriminator is required before deciding behavior;
the report's broad mask-restoration proposal is not adopted. Preserve existing
oracles and acceptance meaning. These notes do not complete Goal 0010/0017/0029,
alter goal statuses, or admit a runtime job.

D-029's ancestor-log report is also source-superseded by 7bd918af1.
The [ledger's existing-repair bindings](../DEFECTS.md#d-022d-029-existing-repairs-identified-2026-10-21)
identify StmChildLogCheck coverage and the missing focused compiled
parent-write/orElse-read case. D-022's exact catch-install boundary already
has CatchCompiledGeomCheck.atomicReserve; no duplicate repair was dispatched.
These source dispositions do not supply current runtime passes.

## Guarded RTS / defect regression batch (2026-11-01)

Head `e8d895da9` (`ghc-jvm-rts.jar` SHA256
`32ee112fe39429a85c9a7ca3fe011ce82631133f8d415e62d8a9fd3c6267f807`);
guarded batch `exit_code: 0` in 21.63s wall (`rts-test-build-fast` 7.21s).
Bindings `/private/tmp/jvm-ghc-root-phase4-rts-batch-20261101/`. All results
are component RTS executions, not compiled-Haskell, native-differential,
upstream, performance, or whole-goal qualification.

- `SelfCheck`: rc 0 in 5.742s; `ok drain: Capability.drainInbox reachable
  via Dispatcher`.
- D-001 `NioBlockerCheck` (`5a62af09…`): rc 0 in 0.151s; 122 passed, 0 failed.
- D-004 `DeviceCheck` (`d8599a13…`): rc 0 in 7.227s; `ok exit: link-refused
  returns 3 with diagnostic and flush`.
- D-013 `ThunkClaimReserveFailureCheck` (`d3964fc3…`): rc 0 in 0.065s; 23
  cases.
- D-014 `ActiveInboxThrowToCheck` (`46ec9c3f…`): rc 0 in 0.118s; 29 cases.
- D-028 `StmMultiTVarRetryCheck` (`e5a7040b…`) 71 cases in 0.113s and
  `StmRetryCancelRaceCheck` (`c9b9feeb…`) 24 cases in 0.087s; both rc 0.
- D-019/D-037 `CatchStmCheck` (`6aec6776…`): rc 0 in 0.192s; 264 cases.
- D-022 `CatchCompiledGeomCheck` (`2da0fcd0…`): rc 0 in 0.045s; 36 checks,
  0 failures.
- D-029 `StmChildLogCheck` (`ce20a3c6…`): rc 0 in 0.044s; 45 cases.

The compiled two-module STM `catchSTM`/`orElse` 70B E2E (`d81e07696`,
`CatchStm-d81e07696.jar`
`cc0d1e6594f0b488e7502233b0554d655b9bb86fffe469184db05fc99e0d6088`,
`native-installed-catch-stm-check` 11/11 PASS in 78.60s) is the separate
compiled-E2E evidence for the STM rows above; per-row scope notes live in
`DEFECTS.md`. Broader open Haskell qualification remains unclaimed.

### Phase 11 defect closure (2026-11-02)

`D-003` (STM `orElse` resume/update boundary), `D-010` (multi-cap
duplicate eager blackhole) and `D-036` (blackhole interruptibility)
are closed with verification notes in `DEFECTS.md`:

- `D-003`: the retry arm stores `() -> orElse(...)` directly with
  outcome propagation and `orElse` re-arms on `RETRY`;
  `StmOrElseResumeCheck` 129 cases rc 0 and
  `StmOrElseUpdateBoundaryCheck` 12/12 rc 0.
- `D-010`: pinned on the RTS claim path without touching the emitter
  (`tests/primops/s2b_golden.json` SHA256 pin intact):
  `SelfCheck.checkNoDuplicateEagerBlackholeMultiCap` races 2
  capabilities with a shared sparked `Thunk` (spark claimed exactly
  once, body evaluates exactly once, thunk publishes); `SelfCheck`
  rc 0.
- `D-036`: closed as native-faithful target-defined behavior (the
  `INTERRUPTIBLE` fix direction stays NOT adopted; `Thunk`
  interruptibility stays `UNINTERRUPTIBLE`): `BlackholeInterruptCheck`
  re-run 20/20 PASS, rc 0.
