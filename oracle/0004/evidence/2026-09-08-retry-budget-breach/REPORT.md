<!-- SPDX-License-Identifier: Apache-2.0 -->
# Infrastructure retry budget breached — and a handoff instead of another gate

`docs/operations/RESOURCE-BUDGETS.md` sets **one infrastructure retry per
slice**, a hard cap, and requires any increase to be a **committed goal
revision made before the run**. I exceeded it.

## Accounting

| # | run | outcome |
|---|---|---|
| 1 | post-integration gate on `18f23cbf…` | 3 failures in `test_d9c_p0_slice1_subprocess_deadlines`; exit status **lost** to a kill I aimed by `pgrep -f` substring |
| 2 | replacement launch | **cancelled** — stale manifest: I staged evidence files after `make hashes`, so `validate` would have failed |
| 3 | launch on `9d42cf0c…` | **cancelled for budget**. 930 lines, 0 failures at cancellation. Not a pass, not a failure |

**Cancelling an invalid run does not refund it.** Attempt 2 spent the single
retry; attempt 3 should not have started, and I started it. The semantic code
under test did not change across all three — only my own supervision did.

## Why no further gate

Another full gate cannot explain the open provenance failures. They are
intermittent, ~20 minutes per observation, and every rerun varies many
scheduling conditions at once. Re-running is resampling, not diagnosis, and
I have already retracted one claim that a rerun would "discriminate" the
cause.

## What the CASE-tag repair actually rests on

Reported with the evidence it has, and no more:

* **Narrow, verified by the governor in the main checkout after integration**
  — the tag predicate over 12 shapes: `__DEFAULT` and `0#` admit; `2.5#`
  (Float#), `5##` (Word#), `nonsense`, `2.0##` and `1e5##` (Double#, valid as
  atoms) refuse by name; `Long.MIN_VALUE`/`MAX_VALUE` admit and their
  neighbours refuse; 5000-nine and 4299-nine tags refuse by name with
  `sys.get_int_max_str_digits()` unchanged at 4300 either side.
* **Leading-zero spellings**: 8/8 after the value-based fix — twenty zeros
  (value 0), twenty digits ending `0001` (value 1), a zero-padded
  `Long.MAX_VALUE` all admit.
* **`test_lower` + `test_execute` in the main checkout after integration**:
  76 tests, OK.
* **Integration by reviewed hunks**, not by copying: the worktree patch
  applied onto main with disjoint hunks, and both changes verified present —
  the §2 declaration and `_check_case_tag`.
* **An external isolation check** confirmed the two fixture tests pass
  outside repository ancestry with no `agent-scratch` present.

**What it does NOT rest on: a passing full gate.** No `make ready` has passed
on the integrated tree. That is stated here rather than implied by a green
narrow suite.

## Handoff: the unresolved supervision failures

Not this goal's code, and not diagnosable by rerunning:

* **slice2** — `test_identity_verification_failure_enriches_exact_proc`:
  `retain_incomplete` returned False for the exact proc. The branch taken is
  unknown; `scripts/d9c_subprocess_budget.py:1079` has at least five paths to
  False.
* **slice1** — an empty `gc_text` parsed as int; a `TimeoutExpired` draining
  a 100000-byte stdout child; `0.364885875 > 0.35` seconds.

Bounded diagnosis, for whoever picks this up: instrument each assertion to
record what it observed — the actual `gc_text`, the child's drain state, the
measured elapsed against its budget — then vary one condition at a time. **Do
not widen the 0.35s budget**; a 15 ms miss is exactly where widening destroys
the instrument.
