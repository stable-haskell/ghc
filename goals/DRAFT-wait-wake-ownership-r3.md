<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal DRAFT revision 3 — Unify RTS wait/wake ownership

**NOT REGISTERED.** This file is a draft only. It is not in `goals/INDEX.md`. It is not in `state/goal-state.json`. It is not active. Do not activate it, do not edit Goal 0010's status, and do not treat this file as an accepted goal.

Revision 1 and revision 2 stay byte-unchanged. This revision answers `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review-r2/REVIEW.md` and follows `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r3.md`. Where a required outcome or an acceptance criterion below quotes a rule, the revision 3 note is the rule. Revision 2's note remains the record of what the second review read.

No option is pre-selected.

- **Status:** draft (unregistered)
- **Intended number, if activated:** 0023. Out of phase, on the precedent of Goal 0021. The number is reserved by this sentence only; `INDEX` is not edited here.
- **Mode:** research until the operator activates an implementation goal
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** none until activated (notes live on `agent/grok/0010-wait-protocol-design`)
- **Depends on:** an operator choice between the two reviewer inputs recorded in revision 3 of the note. The second design review has returned. Its verdict is ready after minor revisions, and those revisions are revision 3. Choosing Option 2 as the whole protocol also depends on a written decision about ledger row RC-4 before activation, because that row says a global lock is not the publication proof.
- **Blocks:** Goal 0012's blocked-indefinitely delivery and its consumption of classified wait edges. Goal 0012 stays blocked on Goal 0011 as well. This draft does not unblock Goal 0011.
- **Phase:** after the operator decision. Before any further RTS concurrency patch. Before Goal 0012's deadlock work. Lock granularity stays with Goal 0018.

## Context

Three repair rounds closed named reproducers and added defects their tests could not see. The second design review judged revision 2 ready after minor revisions and did not choose an option. Revision 3 of the note is those revisions. The implementation parent is master (`4230ecb0` at this branch's parent). Repair3 `27fe23bf` is frozen and is not the parent.

## Objective

Make every block kind in revision 3 of the protocol note obey one wait/wake protocol: one `park`, one `Blocker.cancel` SPI that carries interruptibility, one fiber state machine, one `postToOwner` entry for every cross-fiber effect, and `WaitEdge` as the classified reachability edge. Goals 0008–0010's concurrency claims that the ledger marks in scope hold under schedules with two winners: no value lost, duplicated, or taken as null; no fiber left blocked after its wake condition is satisfied; no fiber readied after `DONE`; black-hole waiters share one claimed `ApStack` whose effects run once.

## Hypotheses or required outcomes

Option-neutral. A token, a per-object CAS, a global lock, an owner capability, and an inbox are not required outcomes.

- No agent delivers a value to, or enqueues, a fiber whose wait it does not provably own. The ownership proof is whatever the accepted option specifies: the holder of the guard lock, or the owner of the fiber's capability.
- `park` and `postToOwner` are the only preemption seams. `Blocker.cancel` is exactly-once and returns `removed`, `lost`, or `notInterruptible`. It is invoked on a target fiber only by the agent that the accepted option makes responsible for it: the holder of the RTS lock, or the target's owning capability. A `lost` return is the WE-5 obligation in revision 3 of the note.
- `timeout` is a timer-manager worker that calls throwTo. `threadDelay` in this RTS is a timer-manager registration plus an ordinary MVar wait. `registerDelay` is an STM wake. A fiber has one blocking wait.
- The harness in revision 3 of the note is gated. Its reference model is coordinator-owned. The implementation slice does not edit it.
- Every in-scope ledger id has a named failing-first test on master.

## Pre-execution reconciliation gate

- The second design review of revision 2 has returned (`…-wait-protocol-design-independent-review-r2/REVIEW.md`, verdict ready after minor revisions). Revision 3 of the note and of this draft are the revisions it required. The operator records which option, if any, is accepted.
- WE-1, WE-2, WE-3, WE-4, WE-5, WE-10, and WE-11 together with WE-12 are the seven that had to land before activation. These seven can be checked by the coordinator without another full review, except that WE-5 and WE-11 must be re-read by whoever writes the harness before the first harness commit.
- This draft is copied to `goals/0023-…` and listed in `INDEX` / `goal-state` only in that activation commit.
- Repair2 and repair3 stay unintegrated. No repair4 branch.
- The activation commit annotates Goals 0008, 0009, and 0010: their concurrency acceptance criteria named in the ledger are known-falsified. It does not leave those records silently `complete` for those criteria. Voiding `9060cffe` remains operator decision D1; this draft does not edit those goal files.
- The same annotation names Goal 0008's unmet deliverable, which is not an acceptance criterion: "Differential corpus for `throwTo`-relevant outcomes, noDuplicate/unsafePerformIO, black holes, stack capture, competing requests, and non-allocating loops" (WE-18). The compiler emits no concurrency primops. The differential stays deferred to Goal 0013. The deliverable line is not dropped.

## Non-goals

- Patching `jvm/rts` on `agent/grok/0010-repair3` or `agent/grok/0010-repair2`.
- Editing accepted ADR 0013 or `GOAL-0006-FREEZE` in this draft.
- Choosing an option inside the draft.
- Performance work and lock-granularity tuning (Goal 0018).
- A packed heap, or treating Java interruption as Haskell async (INV-RTS-001).
- Emitting `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, or `delay#`. That differential is Goal 0013's. Goal 0008's deliverable above is named so the deferral is visible; it is not started here.

## Reachability from compiled Haskell

Deferred. Owner goal: **0013**, which is blocked on Goal 0012. Until Goal 0013, the oracle for this protocol is `oracle/0010/model/wait_wake_ref.py` (coordinator-owned, INV-TEST-001). Trace comparison is inclusion against that model, as revision 3 of the note states.

## Protected surfaces

- Accepted ADRs, `goals/INDEX.md`, `state/goal-state.json`, the Goal 0008–0011 goal files, frozen oracle expected outputs, `agent/grok/0010-repair2`, `agent/grok/0010-repair3`.
- The reference model, once it exists.

## Prohibitions

- No test hooks in production classes. The structural rule (WE-17): no production class has a mutable static, or a public mutable instance field, whose only writer is a test. A grep for `beforeX` / `duringX` under `jvm/rts/src` is a tripwire only. It must not be aimed at `TimerService.advanceVirtual`, which is an existing ingress (WE-12), not a hook. Interleaving of `park` and `postToOwner` happens only in the test-tree scheduler. Lock-interior properties use the static lock-order check and the ADR 0013 plants (WE-11), not a new production seam.
- No threshold of the form "at least N ok-lines". Each test names the behaviour in the ledger column below.
- No single-threaded test as the sole evidence of a concurrency property. Each in-scope block kind has at least one test that starts two or more platform threads, and the deterministic layers run the two-winner schedules.
- No weakening of an invariant, a normalizer, or an expected output to make a gate pass (INV-TEST-003). In particular, invariant 2 is not weakened to hide the Option 4 in-flight window, and RC-4 is not struck because an Option 2 harness failed to fail.
- No edit to the reference model by the implementation slice (INV-TEST-001).

## Deliverables

- The failing harness and the reference model, red on master, before production edits.
- `make rts-wait-litmus` added to `check` / `CHECKS` in the same commit as the harness.
- An ADR only if the operator opens one. The skeleton is in revision 2 of the note; revision 3 adds the inbox classification and the `id` scope.
- A completion record that lists every in-scope id as closed or still open.

## Implementation sequence

Not started. Blocked on the operator's option choice and on activation. When unblocked:

1. Reference model and harness that fail on master for each in-scope id. Repair3 is not the parent. The harness author re-reads WE-5 and WE-11 first.
2. `park` and `postToOwner`, with `ready` refusing `DONE`, and the WE-10 enqueue rule.
3. One block kind at a time, each with the ledger row that names it, before the next kind.

The names `token`, per-fiber CAS, and inbox appear only if the accepted option uses them. They are not steps of this sequence by default.

## Multi-agent decomposition

None in this draft. After activation, one writer for the seam and the harness. The reference model and the review are read-only and separate. No concurrent editors of `Fiber`.

## Acceptance criteria

Observable, once activated and implemented:

- Every in-scope ledger id has a named test that failed on the parent master commit and passes on the implementation. The test is the one named in that id's ledger cell.
- Invariants 1–15 of revision 3 of the note hold for the gated scenarios. Liveness is the quiescence form: at quiescence, no fiber is `BLOCKED` on a wait whose satisfying event has already occurred. The inbox-message bound is an Option 4 strengthening under an explicitly fair schedule, not a gate on a bounded-preemption run.
- `make rts-wait-litmus` is a prerequisite of `make check`.
- A fresh adversarial review of the implementation finds no open CRITICAL or HIGH on the wait/wake surface, and checks the structural no-hook rule (WE-17). Deferrals are the ledger rows marked deferred, not a hedge inside this sentence.
- `make check` and `make ready` pass, or the completion record lists the environmental residue below and the operator has accepted that residue. The tests are not weakened to get there.

## Environmental prerequisite for `make check` (WD-16)

In a fresh worktree these tests read gitignored artifacts and fail: `patches/ghc/sentinel` `test_real_evidence_passes` (build products postdate the recorded exit); `test_original_copy_tree_preserved` and `test_boundary_check_candidate_preservation_recorded` (`.cache/forensics`); `test_nondet_pair_hub_shas_match_classification` (gitignored `Hub.o`). Owner: the operator's environment decision, not this goal's implementation commits. This goal does not change those tests. Only the first of the four is a `patches/ghc/sentinel` test.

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

## Test and evidence matrix

The named behaviour for each in-scope id is that id's ledger cell. Counts of ok-lines are not evidence. CC-2's inspection is a package-private view, not a public hook.

## Resource budget

Design review: read-only. Implementation, when activated, obeys `docs/operations/RESOURCE-BUDGETS.md`. The litmus wall budget is 120 seconds for layers 1, 2, and 4, and 4000 stress rounds for layer 3. No network.

## Escalation and stop conditions

- Stop if a second implementation of the accepted option fails the same ownership invariant. Do not open a repair of a repair.
- Stop if the harness can be made green by weakening an invariant or by editing the reference model.
- ADR 0013 §1 changes only by a new accepted ADR.
- Stop if a production class grows a test hook. `advanceVirtual` already present is not that growth.

## Commit plan

The revision 3 commit on the design branch adds this file, the revision 3 note, and the second design review directory unchanged. It does not modify revision 1 or revision 2 of either document. No `jvm/rts` commit. No `INDEX` commit. Activation is a separate operator-authorized commit.

## Completion record

- **Outcome:** pending (draft; not started)
- **Prerequisite commits/artifacts verified:** second design review committed byte-identical with this revision; revisions 1 and 2 of the note and of this draft unchanged; repair3 left at `27fe23bf`; repair2 left at `c28383c0`
- **Initial commit:** the revision 3 commit on the design branch
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** revision 1 reviewed (acceptable after revisions, not a basis for Option 1). Revision 2 reviewed (ready after minor revisions; option choice ready, activation not). Those minor revisions are this draft and the revision 3 note. No third full design review is required for the seven named rules, except the WE-5 and WE-11 re-read before the first harness commit.
- **Exact commands/results:** pending
- **Positive/negative/regression/differential tests:** pending. Differential against native GHC is deferred to Goal 0013. Goal 0008's deliverable naming that corpus is recorded as unmet.
- **Artifact/source/profile hashes:** pending
- **CPU/RSS/disk/process/model use:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security review:** the revision 2 review is committed with this draft. A fresh adversarial review of the implementation is required before completion.
- **Target-defined behavior introduced:** none. `timeout` and the threaded `threadDelay` shape are specified as the pinned GHC source specifies them.
- **Remaining uncertainty:** which option the operator accepts. Both reviewer recommendations are input, recorded in revision 3 of the note, and neither is adopted here.
- **Next permitted goal:** none until the operator chooses.
