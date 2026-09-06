<!-- SPDX-License-Identifier: Apache-2.0 -->
# The flaky-gate family re-measured: two were the confound, one is real and ungated

`2026-09-06-flaky-gate/FINDING.md` was committed **2026-09-06 16:03**, inside
the window in which ten orphaned busy-loops saturated all ten cores
(`6d275c9f`). It named three tests, all shelling out to `nix` under a timeout,
and it already saw the pattern — *"mirrors were running — a load-dependent
timeout"*. The mechanism was right and the attribution was wrong: the load was
the busy-loops.

Re-measured on an idle machine.

## Two collapse into the confound

    test_hook_evaluation_fail_fast_on_resource_hold   0/12 failures, 0.5-0.6s per run
      recorded failure: "preflight subprocess timeout: ['nix','path-info',…]"

    test_usagefile_drvpath                            0/12 failures, median 1.11s
      recorded: median 85.4s, max 120.2s, 2/28 timed out at a 120s budget

Neither is a flaky test. Both were a saturated machine, and both now run in
under two seconds.

## The third is real, and worse than recorded

`test_optp_stage2_rts_unique_rsp_shadow_mkdir_race_070800Z` asserts a race DID
fire. Contention makes a race MORE likely, so removing the load should make it
fail more often — the opposite direction, which is exactly why §8 described
two flakes needing opposite remedies.

    idle, 20 runs of the module     9 failures      45%

**And no gate runs it.** `grep -c mkdir_race Makefile` = **0**. The Makefile
names 97 distinct `tests/provenance` modules; this is not among them, which is
why `check-report` is 17/17 while a test in the tree fails nearly half the
time. Periodic review 928 recorded that 118 of 215 provenance modules are
named by no target; this is one of them, and it is not merely ungated but
ungated AND failing.

## What this changes

* **§8's timeout half is closed twice over** — `usagefile_drvpath` and now
  `hook_evaluation_fail_fast`. No remedy is needed for either.
* **§8's "opposite remedies" framing survives, with the other side sharpened.**
  The remaining flake is not a budget question at all. It asserts
  nondeterminism occurs, which is unfalsifiable in the direction that matters:
  a passing run proves the race fired once, and a failing run proves nothing
  except that it did not this time.
* **A new question that is not on the sheet.** A test failing 45% of the time,
  that no gate runs, is either worth gating (and then it must be made
  deterministic first) or worth retiring. Both are test changes.

## Bounds

20 draws bound the 45% estimate loosely; the point is that it is far from
zero, not that it is 45%. The two closed tests were measured at 12 draws each,
which bounds their rate at ~3/12 = 25% — that does NOT establish zero, and the
claim made here is narrower: their recorded failure mode was a timeout, and
they no longer approach the timeout by two orders of magnitude.

`test_optp_stage2_…mkdir_race` was not measured under load, so the direction
of its load dependence is inferred from the mechanism and is UNRESOLVED.
