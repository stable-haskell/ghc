# Goal 0023 — Unify RTS wait/wake ownership

- **Status:** active
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009 complete; Wave 0 RTS interface freeze (W0.7)
- **Phase:** out-of-phase remediation (precedent Goal 0021); before Goal 0010/0011 complete and before Goal 0012
- **Activated:** 2026-09-22 (operator D2)
- **Protocol choice (D2):** ownership model of design revision 3 with **Option 4 fiber rules from day one** (each fiber owned by one capability; every cross-capability effect is a message through one `postToOwner`, applied by the owner at a semantic safe point) and **one single lock for all shared objects** (MVar, TVar, timer and NIO registries). Lock granularity deferred to Goal 0018.
- **Normative note:** `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r3.md`
- **Freeze:** `docs/testing/GOAL-0023-FREEZE.md`
- **Draft history:** `goals/DRAFT-wait-wake-ownership.md` (r1), `-r2.md`, `-r3.md` remain as drafts; this file is the registered goal.

## Objective

Make every block kind in revision 3 of the protocol note obey one wait/wake protocol under the D2 choice above: one `park`, one `Blocker.cancel` SPI with interruptibility, one fiber state machine, one `postToOwner` for every cross-fiber effect, `WaitEdge` as the classified reachability edge, and the seven pre-activation rules WE-1, WE-2, WE-3, WE-4, WE-5, WE-10, and WE-11 with WE-12.

Goals 0008–0010's concurrency claims that the ledger marks in scope must hold under schedules with two winners: no value lost, duplicated, or taken as null; no fiber left blocked after its wake condition is satisfied; no fiber readied after `DONE`; black-hole waiters share one claimed `ApStack` whose effects run once.

## Context

Three repair rounds closed named reproducers and added defects their tests could not see. The second design review judged revision 2 ready after minor revisions and did not choose an option. Revision 3 of the note is those revisions. Operator decision D2 chooses Option 4 fiber rules plus one object lock. The implementation parent is master. Repair2 and repair3 stay frozen and unintegrated.

## Hypotheses or required outcomes

- No agent delivers a value to, or enqueues, a fiber whose wait it does not own. Ownership is the fiber's owning capability; every cross-capability effect goes through `postToOwner`.
- `park` and `postToOwner` are the only preemption seams. `Blocker.cancel` is exactly-once and returns `removed`, `lost`, or `notInterruptible`. It is invoked on a target fiber only by the target's owning capability (via an inbox message when the caller is not the owner). A `lost` return is the WE-5 obligation in revision 3 of the note.
- Shared objects (MVar, TVar, timer and NIO registries) are guarded by **one** RTS object lock. Per-object lock stripes are Goal 0018.
- `timeout` is a timer-manager worker that calls throwTo. `threadDelay` in this RTS is a timer-manager registration plus an ordinary MVar wait. `registerDelay` is an STM wake. A fiber has one blocking wait.
- The harness in revision 3 of the note is gated. Its reference model is coordinator-owned. The implementation slice does not edit it.
- Every in-scope ledger id has a named failing-first test on master.

## Pre-execution reconciliation gate

- The second design review of revision 2 has returned (`…-wait-protocol-design-independent-review-r2/REVIEW.md`, verdict ready after minor revisions). Revision 3 of the note and this goal incorporate those revisions. Operator D2 records Option 4 + one lock.
- WE-1, WE-2, WE-3, WE-4, WE-5, WE-10, and WE-11 together with WE-12 are the seven that had to land before activation.
- This file is registered in `INDEX` / `goal-state` in the W0.1 activation commit.
- Repair2 and repair3 stay unintegrated. No repair4 branch.
- Goals 0006–0009 carry "evidence owed" annotations; Goal 0010's signing at `9060cffe` is void (D1).

## Non-goals

- Patching `jvm/rts` on `agent/grok/0010-repair3` or `agent/grok/0010-repair2`.
- Editing accepted ADR 0013 or `GOAL-0006-FREEZE` in this goal's implementation WPs (D8 is a separate ADR amendment WP).
- Performance work and lock-granularity tuning (Goal 0018).
- A packed heap, or treating Java interruption as Haskell async (INV-RTS-001).
- Emitting `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, or `delay#`. That differential is Goal 0013 / Goal 0024's. Goal 0008's unmet deliverable (WE-18) stays named and deferred.

## Reachability from compiled Haskell

Deferred. Owner goal: **0013**, which is blocked on Goal 0012. Until Goal 0013, the oracle for this protocol is `oracle/0010/model/wait_wake_ref.py` (coordinator-owned, INV-TEST-001). Trace comparison is inclusion against that model, as revision 3 of the note states.

## Protected surfaces

- Accepted ADRs, `goals/INDEX.md`, `state/goal-state.json`, the Goal 0008–0011 goal files, frozen oracle expected outputs, `agent/grok/0010-repair2`, `agent/grok/0010-repair3`.
- The reference model, once it exists.

## Prohibitions

- No test hooks in production classes. The structural rule (WE-17): no production class has a mutable static, or a public mutable instance field, whose only writer is a test. A grep for `beforeX` / `duringX` under `jvm/rts/src` is a tripwire only. It must not be aimed at `TimerService.advanceVirtual`, which is an existing ingress (WE-12), not a hook. Interleaving of `park` and `postToOwner` happens only in the test-tree scheduler. Lock-interior properties use the static lock-order check and the ADR 0013 plants (WE-11), not a new production seam.
- No threshold of the form "at least N ok-lines". Each test names the behaviour in the ledger column below.
- No single-threaded test as the sole evidence of a concurrency property. Each in-scope block kind has at least one test that starts two or more platform threads, and the deterministic layers run the two-winner schedules.
- No weakening of an invariant, a normalizer, or an expected output to make a gate pass (INV-TEST-003).
- No edit to the reference model by the implementation slice (INV-TEST-001).

## Deliverables

- The failing harness and the reference model, red on master, before production edits.
- `make rts-wait-litmus` added to `check` / `CHECKS` in the same commit as the harness.
- An accepted wait/wake ownership ADR (W0.2; proposed until operator-side review INTEGRATE).
- A completion record that lists every in-scope id as closed or still open.

## Implementation sequence

See wave-plan Goal 0023 WPs W1.1–W1.9 in
`goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`. Harness first; ownership
core second; then parallel MVar/STM/timers/throwTo/blackhole slices against the
frozen RTS interface.

## Multi-agent decomposition

File-disjoint WPs under ADR 0014. Single owners of `Fiber.java`,
`Dispatcher.java`, and the one object lock live in W0.7 / W1.2. No WP edits the
reference model.

## Finding ledger

Sources: `docs/research/review-2026-09-21/04-rts-concurrency.md` (CC-1..CC-20), `docs/research/review-2026-09-21/03-rts-core.md` (RC-1..RC-22), the repair2 review (R2-1..R2-12), the repair3 review (R3-1..R3-14). The third column is the invariant or prohibition that catches the id (WE-14). "Quiescence" means invariant 12 as restated in revision 3 of the note.

| ID | In this goal | Caught by |
|---|---|---|
| CC-1 | in scope | Invariant 1. Master `MVar.put` both stores and hands the same value to a taker. |
| CC-2 | in scope | Invariant 6, by identity, not by `MVar.waiters()`'s count (`MVar.java:137-139`). Package-private enumeration for the harness. Master `clearBlockForAsync` has no MVar arm. |
| CC-3 | in scope | Invariant 7. An ack is not `delivered` until unwind has begun. |
| CC-4 | in scope | Quiescence. Master `ackThrowers` is an empty loop. A sender blocked on a finished target becomes `READY`. |
| CC-5 | in scope | Quiescence. Master `Thunk.publish` never calls `ready`. Invariant 1 does not see it. |
| CC-6 | in scope | Invariants 5 and 7. `ready` refuses `DONE`. |
| CC-7 | in scope | Invariant 4. A parked fiber is not on a run queue. |
| CC-8 | in scope | Invariant 8. Take's refill leaves the cell FULL and does not skip `readQ`. |
| CC-9 | deferred | Goal 0008 disposition (D1). The SPI still reads the mask. |
| CC-10 | in scope | Quiescence, driving `NioWait.signal` / `poll` (WE-12). Two waiters, two signals. |
| CC-11 | in scope | Invariant 15. `close` and `shutdown` ready every waiter. |
| CC-12 | in scope | Invariant 10, the ADR 0013 §5 plant. A global lock is not this proof (RC-4, WE-11). |
| CC-13 | deferred | Bound-carrier daemon leak. Salvage `ff870d95`, outside the protocol. |
| CC-14 | deferred | Operator D1. Signing of Goal 0010. |
| CC-15 | in scope | Lock-order check, increasing `id`, not `identityHashCode`. Not a layer-2 seam (WE-11). |
| CC-16 | in scope | `TVar.snapshot` under the commit lock. Layer-3 stress. Not a layer-2 seam. |
| CC-17 | deferred | `orElse` nesting. Abandoning a branch still cancels that branch's watches (invariant 6). |
| CC-18 | deferred | Non-`RetrySignal` exceptions from `atomically`. Same owner as CC-17. |
| CC-19 | deferred | Goal 0010 sparks. Not the wait protocol. |
| CC-20 | in scope as a prohibition | No tautological ok-line evidence. |
| RC-1 | in scope | Same wake as CC-5. |
| RC-2 | in scope | `park` resumes through the explicit stack. Invariant 11. Compiler-installed labels stay the RC-2 note's later shape. |
| RC-3 | in scope | Invariant 11. `<<loop>>` is a Haskell exception on the explicit stack. |
| RC-4 | in scope as a prohibition | Invariant 10's plant must be able to fail. A global lock is not accepted as that proof. |
| RC-5 | deferred | Goal 0007 stack summary. |
| RC-6 | in scope | Invariant 9. `ApStack` claim. |
| RC-7 | in scope | Invariant 9. A synchronous exception does not re-run the thunk body by reverting it. |
| RC-8 | deferred | Same mask defect as CC-9. |
| RC-9 | deferred | Goal 0005 linker manifest errors. |
| RC-10 | deferred | Goal 0005 linker recursion. |
| RC-11 | deferred | Goal 0007 segmentation assertion. |
| RC-12 | deferred | Goal 0007 `ENTER` safepoint. `park`'s own safepoint is WE-1, in scope. |
| RC-13 | deferred | Goal 0006 PAP representations. |
| RC-14 | deferred | Goal 0006 apply faults. |
| RC-15 | deferred | Goal 0006 `Info.thunk` ref-args. |
| RC-16 | deferred | Goal 0005 module names. |
| RC-17 | in scope | Invariant 9. The claim replaces plain `ApStack.entered`. |
| RC-18 | deferred | `Main` turning `OutOfMemoryError` into exit 4. |
| RC-19 | deferred | Goal 0007 underflow fault. |
| RC-20 | deferred | `Linker.java:131-136`, last-wins entry binding (`L-rts-4`). Not the wait surface. |
| RC-21 | deferred | `Fiber.java:162` and `:230-233`, `grow` can return a shorter array. A `Fiber` defect, not a wait/wake rule. Not fixed here. |
| RC-22 | deferred | `Loader.java:122-141`, verifier before the allowlist. Not the wait surface. |
| R2-1 | in scope | Invariant 13. Retry on `a` and `b`; a write to `a` only must ready the fiber. |
| R2-2 | in scope | Invariant 14. Neither registration order cancels a wait it does not name. |
| R2-3 | deferred | `orElse` budget accounting, with CC-17. |
| R2-4 | in scope | Quiescence and the per-target sender queue. A sender is not stranded. |
| R2-5 | in scope | Invariant 7. FIFO async delivery. The inbox appends; GHC's prepend is not copied. |
| R2-6 | in scope | Invariant 11. `atomicallyValue` reruns inside the retry bound. Salvage `414c0459` after the stale-resume fix. |
| R2-7 | in scope as a rule | Parent-fail artifacts name the parent hash. No silent hybrid. |
| R2-8 | in scope as a prohibition | Do not canonise a broken timer result. |
| R2-9 | in scope as a prohibition | No public test hooks (WE-17). `advanceVirtual` stays. |
| R2-10 | in scope | Quiescence, same scenario as CC-10. Do not re-apply counted credits. |
| R2-11 | in scope | Invariant 6. No global sender list. |
| R2-12 | in scope | Snapshot progress bound. Documentation salvage `49e4fad5`. |
| R3-1 | in scope | Invariant 1. The repair3 commit that introduced the lost hand-off is discarded. |
| R3-2 | in scope | Invariant 2 as restated. `READY` while still linked fails. `BLOCKED` and unlinked with a hand-off message queued does not. |
| R3-3 | in scope | Invariants 6 and 14. throwTo cancels the STM watch set. |
| R3-4 | in scope | Invariant 11. A retry bound raises on the Haskell stack. |
| R3-5 | in scope | Invariant 9. |
| R3-6 | in scope | Invariant 7. The owner token is the fiber that is unwinding. The token-free overload is not part of the protocol. |
| R3-7 | in scope | One SPI, including the throwTo sender. |
| R3-8 | in scope | Invariants 5 and 7. |
| R3-9 | deferred | Goal 0013. throwTo from generated code. |
| R3-10 | in scope | Invariant 7. `tryDeliver` during a synchronous unwind follows the mask rules. |
| R3-11 | in scope | `atomicallyValue` clears the resume body on the retry arm. |
| R3-12 | in scope | Wakes after the commit locks are released. Static check (WE-11), not a layer-2 seam. |
| R3-13 | in scope as a prohibition | Remaining production hooks are removed, not added to. |
| R3-14 | in scope | Invariant 15. Close readies waiters. Level-triggered readiness, not a fabricated credit. |

## Salvage list

Frozen branches stay frozen. "Re-apply" means the behaviour may be rewritten onto master after the protocol lands. It does not mean cherry-pick the commit onto master now.

Repair3 commits, and the repair2 commits they share. Unchanged from revision 2:

| Commit | Verdict |
|---|---|
| `7b09476b` | re-apply the behaviour: unwind a throwTo that was installed and never raised |
| `7403c44a` | re-apply the behaviour inside `ready`: ack a finished fiber and do not re-queue it |
| `18b7a90f` | re-apply: a parked STM fiber is not dispatched |
| `ff870d95` | re-apply: bound carriers are daemon threads so timeout does not call `setDaemon` (CC-13) |
| `cd099a55` | superseded by the NIO row (one wake per signal without stranding). Do not re-apply the byte-count credit as the protocol |
| `1f3d3e24` | re-apply together with snapshot-under-lock, wakes outside the lock |
| `d3001d1a` | re-apply: re-execute an STM retry when park-time validation loses, under the retry bound (R3-4) |
| `4c651d1f` | discard the commit. The one-SPI idea is kept as a requirement. This commit left throwTo senders out and introduced R3-2, R3-3, R3-8 |
| `2cce8d03` | discard. The counter is never read (R3-4) |
| `80ce23d0` | re-apply only the FIFO per-sender ack. Discard the `tryDeliver` refusal (R3-10) |
| `414c0459` | re-apply, and clear the resume body on that path (R3-11) |
| `c259ae15` | re-apply `snapshot` under the lock and the real 2-writer litmus. Do not re-apply `ready` inside the commit locks (R3-12) |
| `cdd1427a` | re-apply: behavioural assertions, not a trace string, and not the superseded-timer expectation |
| `2f738ead` | re-apply: public TVar hooks removed |
| `03b26777` | discard. Counted credits and a fabricated signal (R3-14) |
| `49e4fad5` | re-apply: the progress-bound note |
| `a8fd3668` | re-apply `<<loop>>` as `Abi.RAISE` on the explicit stack (RC-3). Re-apply "publish readies waiters" only together with the `ApStack` claim. Discard the shared one-shot `ApStack` wake (R3-5) and the dead token overload (R3-6) |
| `3ead4ba2` | discard. Introduces R3-1. CC-12 was not closed |
| `c2151f57` | discard. Manifest of that tree |
| `27fe23bf` | discard. Notes of a gate on a tree that will not be the parent |
| `c28383c0` (repair2 tip only) | discard. Single-wait-owner that cancels a legitimate composed wait (R2-2) |

Normative copy of the ledger from `goals/DRAFT-wait-wake-ownership-r3.md` (G1-4). The draft remains historical; this registered goal owns the ids.

## Acceptance criteria

1. Every in-scope ledger id has a failing-first test that fails on master without the fix and passes with it.
2. Option 4: every cross-capability effect is a `postToOwner` message applied at a semantic safe point; no direct mutation of another capability's fiber wait state.
3. One object lock guards all shared objects named in D2; no second lock is introduced for MVar/TVar/timer/NIO in this goal.
4. `Blocker.cancel` returns `removed` / `lost` / `notInterruptible` exactly once per armed edge (WE-5).
5. Liveness and conservation under the harness schedules: value conservation; no fiber left blocked after its wake condition is satisfied; no double-ready; no ready-of-DONE; black-hole waiters share one claimed `ApStack` whose effects run once (operator D2 / revision 3 invariants).
6. No CRITICAL/HIGH from the Goal 0023 adversarial completion review remains open.
7. Repair2 and repair3 remain unintegrated.

## Test and evidence matrix

| Area | Evidence |
|---|---|
| Harness + ref model | `oracle/0010/model/`, `make rts-wait-litmus` |
| Ownership / postToOwner | W1.2 module gate + litmus |
| MVar / STM / timers / throwTo | W1.3–W1.6 failing-first + two-winner |
| Black holes | W1.7; re-proof of 0006 AC4 |
| Completion | `oracle/0023/AC-STATUS.md` (to be created) |

## Resource budget

Obey `docs/operations/RESOURCE-BUDGETS.md`. One heavy gate at a time machine-wide.

## Escalation and stop conditions

Stop on hard-cap breach, CRITICAL/HIGH left open at intended sign, or any attempt to integrate repair2/repair3. Ask the operator only at true forks via `coord/OPERATOR-QUESTIONS.md`.

## Commit plan

Small buildable commits per WP; governor integrates only on exact-tip INTEGRATE. WP branches never commit `MANIFEST.json` / `SHA256SUMS`.

## Completion record

- **Outcome:** active implementation slices landed on master; goal status in state/goal-state.json is active; in-scope slice: Phase 11 DEFECTS 48/48 closure (`207bfe121`)
- **Prerequisite commits/artifacts verified:** `927fbe68a`; artifacts `jvm/rts/src/ghcjvm/rts/Scheduler.java`, `MVar.java`, `Stm.java`, `DEFECTS.md` (D-015/D-028 notes)
- **Initial commit:** n/a for this turn (no activation change); earliest batch input `927fbe68a`
- **Final commit:** pending (status in state/goal-state.json is active); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `207bfe121` (Phase 11 DEFECTS 48/48 closure)
- **Delegated runs and review status:** none; direct single-writer turn, no subagent branches; Fable review owed; working tree left ready and uncommitted
- **Exact commands/results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; wait/wake qualification at delivery commit
- **Artifact/source/profile hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security review:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined behavior introduced:** none in this turn
- **Remaining uncertainty:** end-to-end Root confirmation for the shared-edge proposal stays scheduled
- **Next permitted goal:** Goal 0010 completion path; Goal 0012 after 0011+0023+0024

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). IDs owned here: D-028
(multi-TVar retry drops wake — reported, FIRST BATCH; current
shape still per-TVar edges + last-wins waitToken; shared-edge
proposal NOT adopted pending Root end-to-end confirmation),
D-031 (blocked-indefinitely not tied to wait — reported). Notes
only: D-001, D-005 (owned by 0010). No product change; no new
acceptance requirements.

### Routed first-batch remediation (2026-10-21 final triage, source-only)

CURRENT remediation owners route here (origins shown secondary;
origin goals are not reopened): D-013 → 0023 (origin 0006/0007),
D-014 → 0023 (origin 0008), D-015 → 0023 (origin 0009, design
only, NOT implementation this batch), D-028 stays here
(origin 0010). D-036 routes nowhere (contract-disputed, 0008
keeps the report); D-010 stays reported-unreproduced.
Active authors: thunk-claim-fix-writer (branch
`agent/muse/0023-thunk-claim-reserve-20261021`, WT
`/private/tmp/jvm-ghc-thunk-claim-fix-20261021`: Thunk.java
reserve-false arm + new ThunkClaimReserveFailureCheck);
inbox-throwto-repro-writer (branch
`agent/muse/0023-inbox-throwto-repro-20261021`, WT
`/private/tmp/jvm-ghc-inbox-throwto-repro-20261021`: new
ActiveInboxThrowToCheck only, production protected, fix-seam
proposal in return message). Both source-only, EXECUTION UNRUN,
retained for corrections; branches NOT integrated as qualified.
Next result: reviewed writer diffs + first runnable commands.
Blocked by: host swap HOLD (no admission/execution) and, for
D-028 production work, the v112 identity/cancel/HRP contract.
No acceptance or status-registry changes.

### D-015 partial scope (2026-10-21, source-only, UNRUN)

Bounded atomic-publication correction only: `Scheduler.postToOwner`
owner-cap resolution, cap validation, lookup, inbox append, and
trace in the SAME `RtsLock.LOCK` section, plus new
`PostToOwnerMigrationCheck` (one isolated test writer, new test file
only; gate-failure cleanup correction included) and the
`rts-post-owner-migration-check` prebuilt-artifact run leaf.
Checked runtime candidate `6ade1fab9` (tree `c681609d`); root FINAL
verdict SOURCE CLEAR on the product blob, the corrected test blob,
and the cleanup delta (catch-then-join semantics accepted as
meeting the cleanup behavior; the literal-finally recommendation
explicitly superseded, not a waiver). All compile/test/parent RED/
corrected GREEN/runtime executions UNRUN. Actors completed
(integrator + one test writer, original lineage preserved); no
further workers. No migrate protocol, active-owner bookkeeping,
pending destination, volatile-only fix, or old-R6 workaround in
this slice. D-015 stays open; no migration qualification claimed.
No goal, criteria, ADR, oracle, or manifest change.

### D-028 cancellation boundary (decision, bounded source contract only)

Cancel and claim are two sides of the same group state machine,
both guarded: claim + canonical-tryAwake run atomically under one
`RtsLock` section, and snapshot + clear + group pre-cancel + edge
cleanup run in one `RtsLock` section with pre-cancel BEFORE any
grouped edge settlement (no `TVar` commitLock there, nothing
posted). Registration links group + appends tokens together under
`RtsLock` while ordered commit locks are held. Order lock:
commitLocks → `RtsLock` → edge; no reverse acquisition. A
WAKE_CLAIMED group keeps its AWAKE canonical edge; a pre-cancelled
(CANCELLED) group is lost by collectors. Criteria unchanged; this
is the source contract the `b2240ab8`/`8f731fa9` code implements,
not new acceptance.
### D-015 adopted migration/ownership decision (2026-10-21; Root-reviewed exact-6ade source; source-only, UNRUN)

Ordered deferred migration requests, NOT latest-destination
coalescing: every accepted call is one request and emits migrate
ONLY when it commits. Eligible idle requests complete immediately;
active-owner requests return with cap/queue unchanged.
`IdentityHashMap<Fiber, ArrayDeque<Integer>>` pending queues under
`RtsLock`, empty queues removed; no queue cap, no eviction, no
constant-space claim. Allocation failure precedes accepted
publication; heap/resource caps unchanged.

`Capability` gains administrative `ownerActivityThread` +
`ownerActivityDepth` (NO sticky abort field). The ownership token
carries capability/thread/outermost-or-nested/single-close
validation; freeze a small package-private API (`beginOwnerActivity`,
normal-completion mark, close/finally) with no checked-close burden.
Nested release decrements only; the OUTERMOST outcome ALONE settles
or aborts. A nested exception consumed by `runOne` DONE/fault/ack
cleanup permits normal settlement. A `Throwable` escaping the
outermost boundary aborts only pending queues whose fiber CURRENT
`capId` is that capability; unrelated/moved queues preserved, the
original propagates unchanged. Never synthesize runnable state,
cleanup, or acks for an escaping `Error`, and never hide the
original beneath close diagnostics.

Activity starts before owner drain/dequeue and spans STM resume,
`runOne`, status, ack, and cleanup; same-thread nesting shares,
another thread cannot enter. Registration persists while `RtsLock`
is released across dispatch, message application, and native waits.
The publisher-only `pollIngress` need not acquire every cap; phase
and order otherwise preserved.

`drainInbox` protects whole poll-apply including public/direct
callers; direct `applyInboxMessage` is protected too, with stale
forwarding reading owner/range/lookup/append in the SAME lock
section and no cached destination. Direct owner-synchronous
`throwTo` selection+application registers activity atomically with
the owner decision, never caching owner/harness first. The D-014
separate in-dispatch marker and FIRST-action recursion refusal are
preserved; raw phase adapters wrap the complete takeNext sequence
so no unowned dequeue gap exists.

On successful outer exit, settle eligible pending heads under lock,
re-reading the CURRENT owner for EACH head (a prior move may land
on an active cap): defer there, never drain all heads from the
original source. Per-fiber request order and real runq membership
hold: move ONE existing entry, never infer enqueue from RUNNING;
BLOCKED keeps exact blocker/token/off-queue; DONE stays off-queue.

Queued messages move in order BEFORE cap/harness publication,
atomically; no old-owner in-flight apply survives transfer. The
ADR-0013 lock-based handoff/HB is preserved through
destination-activity/dequeue; administrative scope/request records
are excluded from semantic-root enumeration and carry no Haskell
continuation/exception state.

Caught `Dispatcher` `Exception` keeps DONE/fault/ack behavior then
settles normally; an escaping `Error` is never converted and gains
no new DONE/ack/enqueue. Main/IO stepping via standalone
scheduler-nullFiber/`step`/directMain drains is covered; no
Main/Dispatcher rewrite. Criteria and oracles unchanged.

### D-014 bounded production contract (decision, 2026-10-21; source-only, UNRUN)

Fresh independent `compiler_policy_review` decision CLEAR for this
bounded contract only (branch `agent/muse/0023-inbox-throwto-fix-20261021`,
`Scheduler.java` only; `Capability.java` needed no change):
per-capability ADMINISTRATIVE in-dispatch-fiber marker, all
reads/writes under `RtsLock`, never held across
`Dispatcher.run`, set before the call, finally-cleared for
normal/Exception/Error (no new Error catch), carrying no Haskell
state and no semantic root. `applyThrowToMessage` skips ONLY the
two `ready(target)` calls when the target is the exact active
fiber (pending enqueue, raise commit, sender ack untouched; no
reject-all-RUNNING, so queued fibers and YIELD still work).
Recursive carrier entry into this scheduler is refused whenever
the current carrier already dispatches on ANY cap, before
pollIngress/unbind/drain/dequeue, leaving queued siblings and
carrier bindings unchanged (unsupported carrier run, not Haskell
recursion; `runOne` marker set is defensive no-overwrite).
Terminal raw DONE/FAULT/EXIT_REQUEST publish DONE under the lock
BEFORE the post-return drain (existing DONE guard then meets
drained self-messages); original trace/ack/revert/exit arms and
idempotent DONE kept; marker cleared before BLOCK/YIELD drain so
those legs still wake/requeue. D-015 migration held;
`applyWake`/token contract EXACTLY unchanged. `Main.java`
direct `Dispatcher.run` path untouched (no marker; old behavior).
Adoption conditional on measured ActiveInboxThrowToCheck
red/green plus fresh adversarial review; not integrated as
qualified.
