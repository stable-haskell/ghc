<!-- SPDX-License-Identifier: Apache-2.0 -->
# Mode 1 — the claimant identified. **The branch was already known.**

> **CORRECTION, written on discovering it after the fact.** This file was
> drafted as though the branch had never been observed. It had.
> **`e3b741e2` (2026-09-07) already diagnosed mode 1**, by instrumentation,
> reaching the identical conclusion: branch 8, `_slot_has_active_claims`, live
> condition `sole_wait_claimed and not wait_invoked`, with all five flags
> dumped — and it framed the remaining question as a contract decision in the
> same terms used below. Two claims here were wrong and are fixed in place:
> `retain_incomplete` has **eight** return-False sites, not six (counted by AST:
> lines 1094, 1096, 1099, 1101, 1103, 1119, 1121, 1123); and the earlier work
> measured that **the module alone reproduces** it, about one run in three to
> six, while the single test alone passed 20 of 20 — so the two-module framing
> below is my inference from one clean draw, not a measurement, and the earlier
> measurement supersedes it.
>
> **What is new here is only the claimant.** `e3b741e2` ends at *"Something
> claimed sole-wait on the launch-failure path and did not complete the wait."*
> The stack trace below names that something: the background reaper drain loop.
> That is a real but small increment, and the framing this file originally gave
> it — a cause "not diagnosed" being closed — was wrong.
>
> The frozen-gate report of 2026-09-08 said *"no branch has been observed"*.
> That was already false when written, by a day. Records defect, noted there.

`test_identity_verification_failure_enriches_exact_proc`
(`tests/provenance/test_d9c_p0_slice2_stable_supervisor.py:4570`) is the
failure that made the 2026-09-08 frozen-tree gate run rc=2. That report says
plainly: *"Its cause is not diagnosed and it is not called a flake."* Both
halves were right. This file supplies the first half only.

## The observation the earlier report stopped at

`retain_incomplete` returned False for the **exact** proc it was asked to
retain, having correctly returned False for the `unrelated` proc two
assertions earlier. The report refused to infer a mechanism from that, and was
right to: `retain_incomplete` (`scripts/d9c_subprocess_budget.py:1079`) has
**eight** paths that return False (AST count; see the correction above). But
the report was **stale, not merely cautious** — the branch had been identified
the previous day at `e3b741e2`.

## Evidence status, before the claims — read this first

Two things are on disk and re-derivable; one was observed once and is not.

* **Retained and reproducible:** the drain thread claims sole-wait on this
  slot on *every* run, passing ones included — `probe-claim-lifecycle.log` is
  a **passing** run (`OK`) and still shows the claim. And on that passing run
  `sole_wait_claimed` was False at the instant `retain_incomplete` was called
  (`probe-slot-state.log`, `has_active_claims False`, returns True).
* **Observed once, not currently reproducible:** the losing draw quoted below,
  with `has_active_claims True` at call time. It occurred twice in this
  session's first two probe runs. It did **not** recur in 25 further probe
  attempts or in the 12 gate draws (`DRAWS.md`), so no failing capture is on
  disk. The quotation is faithful to what was printed; it is not something a
  later reader can re-run to see.

That asymmetry is the finding's main limit and it is stated up front rather
than in a caveat at the end.

## Which of the six fires — measured, not read

`probe-slot-state.py` wraps `retain_incomplete` and reports every gate
condition at entry. It changes no source file. On the losing draw
(observed once, per the status above):

    --- call 2 (proc = EXACT) -> False
          registered_here          True
          launch_in_progress       False
          slot.proc is None        False
          slot.proc is proc        True      <- identity HOLDS
          lease_cleanup_active     False
          signal_claimed           False
          sole_wait_claimed        True      <- claim outstanding
          wait_invoked             False
          has_active_claims        True      <- THE GATE THAT FIRES

Identity is not the problem: `_require_exact_slot_proc` reduces to
`slot.proc is proc` (`:868`), and the test passes `slot.proc` itself. The
refusal comes from `_slot_has_active_claims` (`:838`), whose second clause is
`sole_wait_claimed and not wait_invoked`.

## Who holds the claim

`probe-claim-lifecycle.py` traces every claim, release and completion. One
event fires, and it is not on the launch path:

    try_claim_sole_wait -> True
          d9c_subprocess_budget.py:1383  _drain_loop
          d9c_subprocess_budget.py:1268  _drain_once
          d9c_subprocess_budget.py:1146  _attempt_sole_wait

**The background reaper drain thread claims sole-wait on the slot.** It is
doing its job: the launch raised, the slot is registered and incomplete, and
the child (`time.sleep(60)`) is alive, so the reaper claims the exclusive right
to wait on it. While that claim is outstanding and the wait has not returned,
`retain_incomplete` refuses every caller — correctly, by its own rule.

`release_sole_wait_claim` is reachable only from inside `_attempt_sole_wait`
(`:1163`, `:1172`, `:1175`), so the claim is released when that wait finishes
and not before.

## Why it is intermittent, and why the rate is what it is

Whether the drain thread has taken the claim at the instant the test asserts is
a thread race. Nothing in the test orders itself against the drain loop. That
accounts for the whole recorded history without any cross-test hypothesis:
0/32 isolated, then 1/8 isolated on draw 5, then the 2026-09-08 gate run. The
earlier finding already established the rate is the same in isolation as under
the full gate, and this is why.

The claim itself is not the race — the drain thread takes it every time, in
passing runs too. **What varies is whether the claim is still outstanding at
the instant the test calls `retain_incomplete`**, and the test does nothing to
order itself against the drain loop. `probe-claim-lifecycle.log` is a passing
run that nonetheless shows `try_claim_sole_wait -> True`; `probe-slot-state.log`
is a passing run showing `sole_wait_claimed False` at call time. The losing
draw differs from these only in that timing.

## The control is weak, and this is a second finding

The preceding assertion requires `retain_incomplete(unrelated, ...)` to be
False. On a losing draw it is False for **two** reasons at once — identity
fails *and* a claim is outstanding — and the probe shows
`has_active_claims True` on that call too. So the negative control cannot
distinguish "identity rejected" from "claim outstanding", and would stay green
if the identity check were deleted outright, whenever the race is lost.

That is this repository's dominant defect class again: a control whose red is
attributed to the property it names, when a second sufficient cause is present.

## What this does NOT establish

* **Not that the test is wrong, and not that the code is wrong.** Two readings
  survive: the reaper claiming sole-wait on an incomplete slot is correct and
  the test must order against it; or `retain_incomplete` should tolerate a
  sole-wait claim held by the reaper for the same proc. Choosing between them
  is a design decision, and `scripts/` is outside Goal 0004's allowed scope.
* **Not a rate, and not a fix.** 12 gate draws and 25 probe attempts were all
  clean. At the gate's own prior rate that happens more than one time in five;
  see `DRAWS.md`. Nothing was changed that would move the rate, and reading
  these clean runs as improvement would be the third instance of an error this
  investigation has already made twice.
* **Not a proven sufficient cause.** The mechanism is consistent with every
  recorded observation and with the source, and the losing capture shows the
  gate firing. It rests on one un-reproduced capture, so it is a strong
  explanation, not a demonstration.
* **No fix is proposed or applied here.** A fix would change a test, which
  needs explicit operator approval, and would touch infrastructure this goal
  may not modify.

## Reproducing

    python3 oracle/0004/evidence/2026-09-10-mode1-mechanism/probe-slot-state.py
    python3 oracle/0004/evidence/2026-09-10-mode1-mechanism/probe-claim-lifecycle.py

Both are read-only: they wrap methods at runtime and write nothing. Run from
the repository root — the fixtures resolve relative to it.
