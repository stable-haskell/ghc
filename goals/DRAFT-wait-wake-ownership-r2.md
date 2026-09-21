<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal DRAFT revision 2 — Unify RTS wait/wake ownership

**NOT REGISTERED.** This file is a draft only. It is not in `goals/INDEX.md`. It is not in `state/goal-state.json`. It is not active. Do not activate it, do not edit Goal 0010's status, and do not treat this file as an accepted goal.

Revision 1 stays byte-unchanged: `goals/DRAFT-wait-wake-ownership.md`. This revision answers the design review `oracle/0010/evidence/2026-09-21-wait-protocol-design-independent-review/REVIEW.md` (WD-12, WD-13, WD-16, WD-20) and the protocol note revision 2 `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS-r2.md`.

No option is pre-selected. Activation waits for a second read-only adversarial review of revision 2, and then for an operator decision.

- **Status:** draft (unregistered)
- **Intended number, if activated:** 0023. Out of phase, on the precedent of Goal 0021. The number is reserved by this sentence only; `INDEX` is not edited here.
- **Mode:** research until the operator activates an implementation goal
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** none until activated (notes live on `agent/grok/0010-wait-protocol-design`)
- **Depends on:** a second design review of revision 2; an operator choice among the four options in the revision 2 note, recorded in an ADR if ADR 0013 §1's promise changes
- **Blocks:** Goal 0012's blocked-indefinitely delivery and its consumption of classified wait edges (Goal 0012 AC4 / the protocol's `WaitEdge` rule). Goal 0012 stays blocked on Goal 0011 as well. This draft does not unblock Goal 0011, and Goal 0011 does not become a reason to patch `jvm/rts` concurrency.
- **Phase:** after the operator decision. Before any further RTS concurrency patch. Before Goal 0012's deadlock work. Lock granularity stays with Goal 0018.

## Context

Three repair rounds closed named reproducers and added defects their tests could not see. The design review of revision 1 judged the diagnosis acceptable as a problem statement and rejected Option 1 as specified. Revision 2 of the note corrects the rules and still chooses nothing.

The implementation parent is master. The design branch's parent is `4230ecb0`. Repair3 `27fe23bf` is frozen and is not the parent. Failing-first runs against master. Repair3 may be an additional fixture only when the tree hash and the command are recorded.

## Objective

Make every block kind in revision 2 of the protocol note obey one wait/wake protocol: one `park`, one `Blocker.cancel` SPI that carries interruptibility, one fiber state machine, one `postToOwner` entry for every cross-fiber effect, and `WaitEdge` as the classified reachability edge. Goals 0008–0010's concurrency claims that the ledger marks in scope hold under schedules with two winners: no value lost, duplicated, or taken as null; no fiber left blocked after its wake condition is satisfied; no fiber readied after `DONE`; black-hole waiters share one claimed `ApStack` whose effects run once.

## Hypotheses or required outcomes

Option-neutral. A token, a per-object CAS, and a global lock are not required outcomes.

- No agent delivers a value to, or enqueues, a fiber whose wait it does not provably own. The ownership proof is whatever the accepted option specifies: a guard lock, a token, or ownership of the fiber's capability inbox.
- `park` and `postToOwner` are the only seams. `Blocker.cancel` is exactly-once, returns `removed`, `lost`, or `notInterruptible`, and is invoked on a target fiber only by its owner.
- `timeout` is a timer-manager worker that calls throwTo. `threadDelay` and `registerDelay` are the RTS timer waits. A fiber has one blocking wait.
- The harness in revision 2 of the note is gated. Its reference model is coordinator-owned. The implementation slice does not edit it.
- Every in-scope ledger id has a named failing-first test on master.

## Pre-execution reconciliation gate

- Revision 2 of the note has a fresh read-only adversarial review. The operator records which option, if any, is accepted.
- This draft is copied to `goals/0023-…` and listed in `INDEX` / `goal-state` only in that activation commit.
- Repair2 and repair3 stay unintegrated. No repair4 branch.
- The activation commit annotates Goals 0008, 0009, and 0010: their concurrency acceptance criteria named in the ledger are known-falsified. It does not leave those records silently `complete` for those criteria. Voiding `9060cffe` remains operator decision D1; this draft does not edit those goal files.

## Non-goals

- Patching `jvm/rts` on `agent/grok/0010-repair3` or `agent/grok/0010-repair2`.
- Editing accepted ADR 0013 or `GOAL-0006-FREEZE` in this draft.
- Choosing an option inside the draft.
- Performance work and lock-granularity tuning (Goal 0018).
- A packed heap, or treating Java interruption as Haskell async (INV-RTS-001).
- Emitting `fork#`, `takeMVar#`, `atomically#`, `throwTo#`, or `delay#`. That differential is Goal 0013's.

## Reachability from compiled Haskell

Deferred. Owner goal: **0013** (`goals/0013-primop-completeness-and-boot-libraries.md`), which is blocked on Goal 0012. No Haskell program in this repository calls `Control.Concurrent`, and the compiler's primop set does not emit the concurrency primops. Until Goal 0013, the oracle for this protocol is `oracle/0010/model/wait_wake_ref.py` (to be added by the coordinator, not by the implementation slice), protected under INV-TEST-001.

## Protected surfaces

- Accepted ADRs, `goals/INDEX.md`, `state/goal-state.json`, the Goal 0008–0011 goal files, frozen oracle expected outputs, `agent/grok/0010-repair2`, `agent/grok/0010-repair3`.
- The reference model, once it exists.

## Prohibitions

- No test hooks in production classes (`beforeX` / `duringX` fields, public mutable seams on `TVar` or `MVar`). Interleaving happens only in the test-tree scheduler behind `park` and `postToOwner`. A grep gate fails the build if those hook names appear under `jvm/rts/src`.
- No threshold of the form "at least N ok-lines". Each test names the behaviour in the harness table of the revision 2 note.
- No single-threaded test as the sole evidence of a concurrency property. Each in-scope block kind has at least one test that starts two or more platform threads, and the deterministic layers run the two-winner schedules.
- No weakening of an invariant, a normalizer, or an expected output to make a gate pass (INV-TEST-003).
- No edit to the reference model by the implementation slice (INV-TEST-001).

## Deliverables

- The failing harness and the reference model, red on master, before production edits.
- `make rts-wait-litmus` added to `check` / `CHECKS` in the same commit as the harness.
- An ADR only if the operator opens one. The skeleton is in the revision 2 note.
- A completion record that lists every in-scope id as closed or still open.

## Implementation sequence

Not started. Blocked on the second design review and on activation. When unblocked, and only after an option is chosen:

1. Reference model and harness that fail on master for each in-scope id. Repair3 is not the parent.
2. `park` and `postToOwner`, with `ready` refusing `DONE`.
3. One block kind at a time, each with the harness rows that name it, before the next kind.

The names `token` and per-fiber CAS appear only if the accepted option uses them. They are not steps of this sequence.

## Multi-agent decomposition

None in this draft. After activation, one writer for the seam and the harness. The reference model and the review are read-only and separate. No concurrent editors of `Fiber`.

## Acceptance criteria

Observable, once activated and implemented:

- Every in-scope ledger id has a named test that failed on the parent master commit and passes on the implementation.
- Invariants 1–15 of the revision 2 note hold for the gated scenarios, including the liveness rows (a parked fiber whose wake condition is satisfied becomes `READY` within the stated bound).
- `make rts-wait-litmus` is a prerequisite of `make check`.
- A fresh adversarial review of the implementation finds no open CRITICAL or HIGH on the wait/wake surface. Deferrals are the ledger rows marked deferred, not a hedge inside this sentence.
- `make check` and `make ready` pass, or the completion record lists the environmental residue below and the operator has accepted that residue. The tests are not weakened to get there.

## Environmental prerequisite for `make check` (WD-16)

In a fresh worktree these tests read gitignored artifacts and fail: `patches/ghc/sentinel` `test_real_evidence_passes` (build products postdate the recorded exit); `test_original_copy_tree_preserved` and `test_boundary_check_candidate_preservation_recorded` (`.cache/forensics`); `test_nondet_pair_hub_shas_match_classification` (gitignored `Hub.o`). Owner: the operator's environment decision, not this goal's implementation commits. This goal does not change those tests.

## Finding ledger

Sources: `docs/research/review-2026-09-21/04-rts-concurrency.md` (CC), `docs/research/review-2026-09-21/03-rts-core.md` (RC), `oracle/0010/evidence/2026-09-21-repair2-independent-review/REVIEW.md` (R2), `oracle/0010/evidence/2026-09-21-repair3-independent-review/REVIEW.md` (R3). The design review's WD items are specification defects closed by revision 2 of the note, or recorded there as still operator-owned (WD-14 attribution, already rewritten; WD-16 environment).

| ID | In this goal | Where it lives if not here |
|---|---|---|
| CC-1 | in scope | duplicated MVar put |
| CC-2 | in scope | async delivery leaves the MVar waiter queued; master has no MVar arm |
| CC-3 | in scope | throwTo acks delivered and never unwinds |
| CC-4 | in scope | empty `ackThrowers` |
| CC-5 | in scope | black-hole wake never readies |
| CC-6 | in scope | throwTo to a finished fiber re-queues it |
| CC-7 | in scope | parked STM fiber stays on the run queue |
| CC-8 | in scope | take's putter refill skips `readQ` |
| CC-9 | deferred | Goal 0008 disposition (D1); catch handler mask. The SPI still reads the mask |
| CC-10 | in scope | second NIO waiter stranded |
| CC-11 | in scope | close/shutdown ready nobody |
| CC-12 | in scope | unsynchronised shared structures; the publication rule |
| CC-13 | deferred | bound-carrier daemon leak; salvage `ff870d95` re-applies the daemon fix, outside the protocol |
| CC-14 | deferred | operator D1; signing of Goal 0010 |
| CC-15 | in scope | lock-order key is `id`, not `identityHashCode` |
| CC-16 | in scope | `TVar.snapshot` torn read; re-apply with the lock, wakes after release |
| CC-17 | deferred | `orElse` nesting. Watch-set cancel on abandon is in scope via the STM row |
| CC-18 | deferred | non-`RetrySignal` exceptions escaping `atomically`; STM semantics, same owner as CC-17, this goal's STM slice if the operator puts it there, otherwise a follow-on STM goal |
| CC-19 | deferred | Goal 0010 sparks; not the wait protocol |
| CC-20 | in scope as a prohibition | no tautological ok-line evidence |
| RC-1 | in scope | same wake as CC-5 |
| RC-2 | in scope | `Abi.BLOCK` resume through `park`. Compiler-installed labels stay the RC-2 note's later shape |
| RC-3 | in scope | `<<loop>>` through the explicit stack |
| RC-4 | in scope as a prohibition | the litmus must fail if the publication edge is removed; a global lock is not accepted as that proof |
| RC-5 | deferred | Goal 0007 stack summary |
| RC-6 | in scope | `ApStack` claim, invariant 9 |
| RC-7 | in scope | synchronous exception must not re-run the thunk body by reverting it; GHC's raise closure |
| RC-8 | deferred | same mask defect as CC-9; Goal 0008 disposition |
| RC-9 | deferred | Goal 0005 / linker manifest errors |
| RC-10 | deferred | Goal 0005 linker recursion |
| RC-11 | deferred | Goal 0007 segmentation assertion |
| RC-12 | deferred | Goal 0007; `ENTER` safepoint. `park`'s own safepoint is in scope |
| RC-13 | deferred | Goal 0006 PAP representations; infra work, not this protocol |
| RC-14 | deferred | Goal 0006 apply faults |
| RC-15 | deferred | Goal 0006 `Info.thunk` ref-args |
| RC-16 | deferred | Goal 0005 module names |
| RC-17 | in scope | `ApStack.entered` is plain; the claim replaces it |
| RC-18 | deferred | `Main` turning `OutOfMemoryError` into exit 4 |
| RC-19 | deferred | Goal 0007 underflow fault |
| R2-1 | in scope | invariant 13 |
| R2-2 | in scope | invariant 14; the N-timer composition is withdrawn |
| R2-3 | deferred | `orElse` budget accounting; with CC-17 |
| R2-4 | in scope | sender stranded; per-target queue and invariant 12 |
| R2-5 | in scope | FIFO async and per-sender ack; re-apply the ordering, not the `tryDeliver` refusal (R3-10) |
| R2-6 | in scope | `atomicallyValue` rerun; salvage `414c0459` after the stale-resume fix |
| R2-7 | in scope as a rule | parent-fail artifacts name the parent hash; no silent hybrid |
| R2-8 | in scope as a prohibition | do not canonise a broken timer result |
| R2-9 | in scope as a prohibition | no public test hooks |
| R2-10 | in scope | NIO credit must not strand the second waiter (CC-10). The counted-credit model of `03b26777` is not re-applied as-is (R3-14) |
| R2-11 | in scope | no global sender list |
| R2-12 | in scope | snapshot progress bound; documentation salvage `49e4fad5` |
| R3-1 | in scope | invariant 1. The repair3 commit that introduced it is discarded |
| R3-2 | in scope | invariant 2. The N-timer shape is not re-implemented |
| R3-3 | in scope | throwTo cancels the STM watch set |
| R3-4 | in scope | a retry bound is compared and raises on the Haskell stack |
| R3-5 | in scope | invariant 9 |
| R3-6 | in scope | owner token is the fiber that is unwinding; the token-free overload is not part of the protocol |
| R3-7 | in scope | one SPI, including the throwTo sender |
| R3-8 | in scope | invariants 5 and 7 |
| R3-9 | deferred | Goal 0013; throwTo from generated code |
| R3-10 | in scope | `tryDeliver` during a synchronous unwind is specified with the mask rules, not by refusing every installed exception |
| R3-11 | in scope | `atomicallyValue` clears the resume body on the retry arm |
| R3-12 | in scope | wakes after the commit locks are released |
| R3-13 | in scope as a prohibition | remaining production hooks are removed, not added to |
| R3-14 | in scope | close readies waiters; level-triggered readiness is the NIO row, not a fabricated credit |

## Salvage list

Frozen branches stay frozen. "Re-apply" means the behaviour may be rewritten onto master after the protocol lands. It does not mean cherry-pick the commit onto master now.

Repair3 commits, and the repair2 commits they share:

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

The named behaviours are the table "How the harness catches the named findings" in revision 2 of the note. Each in-scope id maps to one of those rows or to a prohibition row above. Counts of ok-lines are not evidence.

## Resource budget

Design review: read-only. Implementation, when activated, obeys `docs/operations/RESOURCE-BUDGETS.md`. The litmus wall budget is 120 seconds for layers 1, 2, and 4, and 4000 stress rounds for layer 3. No network.

## Escalation and stop conditions

- Stop if a second implementation of the accepted option fails the same ownership invariant. Do not open a repair of a repair.
- Stop if the harness can be made green by weakening an invariant or by editing the reference model.
- ADR 0013 §1 changes only by a new accepted ADR.
- Stop if a production class grows a test hook.

## Commit plan

The revision 2 commit on the design branch adds this file, the revision 2 note, and the design review directory unchanged. It does not modify revision 1 of either document. No `jvm/rts` commit. No `INDEX` commit. Activation is a separate operator-authorized commit.

## Completion record

- **Outcome:** pending (draft; not started)
- **Prerequisite commits/artifacts verified:** design review committed byte-identical with this revision; revision 1 of the note and of this draft unchanged; repair3 left at `27fe23bf`; repair2 left at `c28383c0`
- **Initial commit:** the revision 2 commit on the design branch
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** revision 1 reviewed (acceptable after revisions, not a basis for Option 1). Revision 2 not yet reviewed
- **Exact commands/results:** pending
- **Positive/negative/regression/differential tests:** pending. Differential against native GHC is deferred to Goal 0013
- **Artifact/source/profile hashes:** pending
- **CPU/RSS/disk/process/model use:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security review:** a fresh adversarial review of revision 2 before activation, and another of the implementation before completion
- **Target-defined behavior introduced:** none. `timeout` is specified as GHC specifies it
- **Remaining uncertainty:** which option the operator accepts after the second review
- **Next permitted goal:** none until that review returns
