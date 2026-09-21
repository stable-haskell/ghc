<!-- SPDX-License-Identifier: Apache-2.0 -->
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

## Acceptance criteria

1. Every in-scope ledger id has a failing-first test that fails on master without the fix and passes with it.
2. Option 4: every cross-capability effect is a `postToOwner` message applied at a semantic safe point; no direct mutation of another capability's fiber wait state.
3. One object lock guards all shared objects named in D2; no second lock is introduced for MVar/TVar/timer/NIO in this goal.
4. `Blocker.cancel` returns `removed` / `lost` / `notInterruptible` exactly once per armed edge (WE-5).
5. Value conservation, no double-ready, no ready-of-DONE, black-hole single ApStack claim hold under the harness schedules.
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

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial commit:** pending (W0.1 activation)
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** pending
- **Exact commands/results:** pending
- **Positive/negative/regression/differential tests:** pending
- **Artifact/source/profile hashes:** pending
- **CPU/RSS/disk/process/model use:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security review:** pending
- **Target-defined behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Next permitted goal:** Goal 0010 completion path; Goal 0012 after 0011+0023+0024
