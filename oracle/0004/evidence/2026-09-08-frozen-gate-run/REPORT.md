<!-- SPDX-License-Identifier: Apache-2.0 -->
# Frozen-tree gate run — rc=2, one failure, OPEN

Preserved before `gate.log` could be reused. This is the run whose inputs
were frozen: every tracked edit and evidence addition finished, manifest
regenerated after staging, nothing changed while it ran.

```
gate.rc                 2
completion marker       absent (make aborted on the failure)
FAILED/ERROR lines      1

TREE ACTUALLY TESTED     2df19358b7f95cf95ab1669b8af266b6b688afd42aea5910972029ab63860d84
                         the frozen snapshot, BEFORE the scope correction
later metadata state     fc1f9690bfd6d506f274b7860566978e988f3eac2eff834c485508da367df63c
                         AFTER unstaging seven agent-scratch/goal-0001 files;
                         this is NOT the run input and must not be read as it

timer                    finished-before-deadline. Attached ~13 min INTO the
                         run with 900s remaining -- a 900s residual bound, not
                         a 900s total wall bound. The run was unsupervised for
                         its first ~13 minutes.
```

The manifest failures that broke the two previous runs are **gone** — the
freeze-then-hash discipline worked. What remains is one failure.

## The failure, exactly

`tests/provenance/test_d9c_p0_slice2_stable_supervisor.py:4570`,
`NinthAdversarialRemediationTests.test_identity_verification_failure_enriches_exact_proc`:

```python
self.assertTrue(
    budget_mod._REAPER.retain_incomplete(
        proc, owned_pgid=None, slot=slot, monotonic_now=time.monotonic,
    )
)
```

`retain_incomplete` returned False for the **exact** proc it was asked to
retain, having correctly returned False for the `unrelated` proc two
assertions earlier.

**That is the whole observation.** An earlier draft of this file added "so
the reaper failed to recognise the process it owns" — a causal inference the
evidence does not support, and the third time in this session I have named a
mechanism I had not established. `retain_incomplete`
(`scripts/d9c_subprocess_budget.py:1079`) returns False for an unregistered
slot, for launch state, for lease cleanup, and for active claims, as well as
for an identity mismatch. **The log does not identify which branch fired.**
Diagnosis requires observing the slot lifecycle and the taken branch under
controlled scheduling, which has not been done.

> **2026-09-10: "no branch has been observed" was already false when this file
> was written.** `e3b741e2` diagnosed mode 1 on 2026-09-07 -- the day before --
> by instrumentation, naming branch 8 (`_slot_has_active_claims`) and the live
> condition `sole_wait_claimed and not wait_invoked`. This file did not cite it.
> That is a records defect in this report, not caution. (`retain_incomplete` has
> **eight** return-False sites, not "at least five".) What 2026-09-10 adds is
> only the identity of the claimant -- the background reaper drain loop, where
> `e3b741e2` stopped at "something":
> `evidence/2026-09-10-mode1-mechanism/` measures the gate that fires as
> `_slot_has_active_claims`, from `sole_wait_claimed=True` with
> `wait_invoked=False`, and traces the claimant to the background reaper drain
> thread (`_drain_loop` -> `_drain_once` -> `_attempt_sole_wait`). Identity is
> **not** the failing branch: `slot.proc is proc` holds on the failing call.
> The disposition below is otherwise unchanged and the failure stays OPEN --
> a mechanism is not a fix, and choosing between "the test must order against
> the reaper" and "`retain_incomplete` should tolerate this claim" is a design
> decision in `scripts/`, outside Goal 0004's scope.

## Disposition: OPEN, and deliberately not called a flake

I previously described this as "the known d9c flake, 2 failures in 16 runs".
**That was a rate, not a diagnosis, and I withdraw the characterisation.**
Observing a test fail intermittently says nothing about why; `~12%` is not a
cause, and a later green run would not resolve it.

What is true and checkable:

* the same module was repaired at `b3a8b889` — "Close the fixture race in both
  slice2 modules: 2/8 failures → 0/12" — so a **different** intermittent mode
  in this module has been closed before, which is a reason to suspect a
  second mode rather than to assume the first one is back;
* prior evidence for this area is under
  `oracle/0001/evidence/2026-08-27T093000Z-0020-rev47-d9c-p0-slice2-stable-supervisor/`;
* this failure is in `tests/provenance/`, owned by the Goal 0020 provenance
  stream, and touches no file Goal 0004 changed.

**It stays OPEN.** Treating it as noise because it is intermittent would be
the same error as reading a green suite as coverage.

An earlier draft equated this to catalogue **R01** (a supervisor reporting on
liveness it does not correctly track). That equation is withdrawn: it assumes
the identity-mismatch branch, which is one of at least five, and no branch has
been observed. R01 and this failure are both in supervision code and may or
may not share a cause; asserting they do would be the same unearned inference
twice over.

Goal 0004 does not claim this test passes. Any completion record for 0004
must state that the repository gate has an open failure in another goal's
suite, rather than quoting a green gate obtained by retrying.

## Retry budget

The resource budget allows one infrastructure retry. It is **not** spent on
re-running this gate to obtain a green number: a retry would produce a
different observation, not an explanation. Any diagnostic run is serialized
against the CASE-tag delegate under the one-heavy-job rule.
