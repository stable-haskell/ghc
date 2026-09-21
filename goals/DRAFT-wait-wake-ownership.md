<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal DRAFT — Unify RTS wait/wake ownership and make Goals 0008–0010 semantics hold under real concurrency

**NOT REGISTERED.** This file is a draft only. It is not in `goals/INDEX.md`. It is not in `state/goal-state.json`. It is not active. Do not activate it, do not edit Goal 0010's status, and do not treat this file as an accepted goal. Activation and any ADR are operator decisions after a fresh read-only adversarial review of `oracle/0010/evidence/2026-09-21-wait-protocol-design/WAIT-WAKE-PROTOCOL-OPTIONS.md` (AGENTS.md rule 7).

- **Status:** draft (unregistered)
- **Mode:** research
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** none until activated (design notes live on `agent/grok/0010-wait-protocol-design`)
- **Depends on:** operator acceptance of one option in the wait/wake design note; frozen `agent/grok/0010-repair3` at `27fe23bf` (DO-NOT-INTEGRATE, no repair4); ADR 0013 §1 re-derivation if the chosen option changes a confinement promise
- **Phase:** after Goals 0008–0010 concurrency semantics, before any further RTS concurrency patch

## Context

Three repair rounds closed named reproducers and added CRITICAL defects their tests could not see. `GROK_HANDOFF.md` stop condition "Two implementation attempts fail for the same architectural reason" applies. The reason is the absence of one wait/wake ownership protocol. The repair3 review (`oracle/0010/evidence/2026-09-21-repair3-independent-review/REVIEW.md`) records R3-1..R3-6 and R3-8. `jvm/rts` concurrency code stays frozen until a reviewed protocol exists.

## Objective

Make every block kind (black hole, MVar take/put/read, STM watch set, timer, NIO, throwTo sender, bound-thread park) obey one wait/wake protocol so that Goals 0008–0010 semantics hold under real concurrency: no value lost, duplicated, or taken as null; no fiber readied twice or readied after `DONE`; no armed edge after completion; black-hole waiters resume independently; `timeout` and throwTo compose with the blocking wait; `Abi.BLOCK` resumes without re-executing the parking block.

## Hypotheses or required outcomes

- A waker that does not win the fiber's current wait token cannot deliver a value or enqueue the fiber.
- `Blocker.cancel(fiber, token)` is exactly-once for every block kind, including throwTo senders, and the four races (cancel after wake, wake after cancel, double cancel, cancel during hand-off) are tested by enumerated schedules.
- One blocking wait plus N timers per fiber; a timer fire cancels the blocking wait and every STM watch.
- The chosen threading rule names which objects are capability-confined and which lock guards each shared object.
- The gate runs the deterministic harness and the stress invariants. `Repair2Check`-class suites have a Makefile driver or are deleted in favour of the harness.

## Pre-execution reconciliation gate

- Design note reviewed read-only; operator records which option (if any) is accepted, in an ADR if §1's promise changes.
- This draft is copied into `goals/` under the repository's numbering rules and listed in `INDEX` / `goal-state` only in that activation commit.
- Repair3 remains unintegrated. No repair4 branch exists.

## Non-goals

- Patching `MVar`, `TimerService`, `Stm`, or `ThunkUpdate` on `agent/grok/0010-repair3`.
- Editing accepted ADR 0013 or `GOAL-0006-FREEZE` in place.
- Changing Goal 0010 status, AC-STATUS, oracles, or thresholds in the draft commit.
- Performance work, a packed heap, or treating Java interruption as Haskell async (INV-RTS-001).

## Protected surfaces

- Accepted ADRs, `goals/INDEX.md`, `state/goal-state.json`, Goal 0010 goal file, frozen oracle expected outputs, `agent/grok/0010-repair3` (frozen at `27fe23bf`).

## Deliverables

- An accepted ADR only if the operator opens one after review.
- An implementation goal, activated separately, whose first commit adds the failing harness from the design note §e before production edits.
- Completion evidence: harness red on the repair3 tip's interleavings, green on the implementation, `make check` and `make ready` on that implementation tip.

## Implementation sequence

Not started. Blocked on review and activation. When unblocked, the sequence is: harness that fails on the known R3 interleavings; `park` / token / `Blocker.cancel` SPI; one block kind at a time (MVar, then timer+STM, then black hole, then throwTo); no kind ships without its four cancel races in the gate.

## Multi-agent decomposition

None in this draft. After activation, one writer for the SPI and harness; review is read-only and separate. No concurrent editors of `Fiber`.

## Acceptance criteria

Observable, once activated and implemented:

- The repair3 probe shapes (losing putter, 4×4 MVar traffic, `timeout (takeMVar)`, STM watch after timeout, two black-hole waiters, killed throwTo sender, retry budget) report zero lost, zero duplicated, zero null takes, zero double-ready, zero `StackOverflowError`, zero `"ApStack entered twice"`.
- `make rts-wait-litmus` is a prerequisite of `make check`.
- `make check` and `make ready` pass on the implementation tip.
- A fresh adversarial review of the implementation finds no open CRITICAL/HIGH of the R3 class.

## Test and evidence matrix

| Case | Kind | Required before claiming the kind |
|---|---|---|
| Losing putter clobber | negative | 0 clobbers / seeded rounds |
| 4×4 put/take | conservation | 0 dup, 0 lost |
| timeout × takeMVar | compose | value remains for a later taker; timed-out fiber not in `takeQ` |
| timeout × STM | compose | no watch left; body does not rerun |
| two BH waiters | positive | both resume; no shared one-shot `ApStack` |
| non-owner revert | negative | live owner BH unchanged |
| killed throwTo sender | negative | sender absent from `throwToSenders`; not readied after `DONE` |
| retry budget | boundary | Haskell exception at the bound, not Java stack overflow |
| enumerated cancel races | four per kind | each race a named schedule |

## Resource budget

Design review: read-only. Implementation, when activated, obeys `docs/operations/RESOURCE-BUDGETS.md`. Stress rounds are bounded and seeded. No network.

## Escalation and stop conditions

- Stop if a second implementation of the accepted option fails the same ownership invariant. Do not open repair-on-repair.
- Stop if the harness can be made green by weakening an invariant.
- ADR 0013 §1 changes only by a new accepted ADR.

## Commit plan

This draft commit adds only this file, the design note, and the repair3 review (unchanged). No `jvm/rts` commit. No `INDEX` commit. Later activation is a separate operator-authorized commit.

## Completion record

- **Outcome:** pending (draft; not started)
- **Prerequisite commits/artifacts verified:** repair3 review committed byte-identical with this draft; repair3 branch left at `27fe23bf`
- **Initial commit:** this draft commit
- **Final commit:** pending
- **Commits:** pending
- **Delegated runs and review status:** design review not yet run
- **Exact commands/results:** pending
- **Positive/negative/regression/differential tests:** pending
- **Artifact/source/profile hashes:** pending
- **CPU/RSS/disk/process/model use:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security review:** required before activation; not done
- **Target-defined behavior introduced:** none
- **Remaining uncertainty:** which option the operator accepts; whether option 1's lock order holds for STM commit versus timer fire
- **Next permitted goal:** none until the design review returns
