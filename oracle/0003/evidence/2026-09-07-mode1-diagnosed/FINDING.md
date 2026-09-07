<!-- SPDX-License-Identifier: Apache-2.0 -->
# Mode 1 diagnosed: an unreleased sole-wait claim

`test_identity_verification_failure_enriches_exact_proc`, line 4555 — the flake
this project has chased since round 18. **Now diagnosed exactly**, by
instrumentation rather than argument.

## Reproduction shape

```
the single test, alone        20 pass / 0 fail
the whole module              5 pass / 1 fail  (repeated: fires ~1 in 3-6)
```

It needs the module. `tearDownModule` — which asserts
`owned_client_reaper_active_count() == 0` — did **not** fire on the failing
run, so nothing is leaked at module exit. That **refutes the leaked-slot
hypothesis** I had carried since H9.

## The branch, isolated

`retain_incomplete` has eight `return False` sites. Each was tagged in a mirror,
and the failing call was bracketed with markers so the tag could not be
mis-attributed across interleaved stdout/stderr:

```
>>>MARK_BEGIN
RETAIN_FALSE_BRANCH_8
>>>MARK_END result=False
```

Reproduced twice independently. Branch 8 is:

```python
if self._slot_has_active_claims(slot):
    return False
```

## The claim, isolated

`_slot_has_active_claims` has three conditions. Dumping all five flags at the
branch:

```
sig=False   sole=True   waitinv=False   aclaim=False   aclosed=False
```

So the live condition is exactly:

```python
if slot.sole_wait_claimed and not slot.wait_invoked:
    return True
```

**A sole-wait claim was taken on the slot and the wait was never invoked.**

Note these were set *separately*: `retain_incomplete`'s own
`if wait_invoked or proc.returncode is not None:` sets **both** flags together,
so this state did not come from there. Something claimed sole-wait
(`try_claim_sole_wait` / `_attempt_sole_wait`) on the launch-failure path and
did not complete the wait.

## What remains a design question, not a measurement

The test asserts the slot is retainable after `OwnedProcessGroupLease.launch`
raises. Whether the launch-failure path *should* release its sole-wait claim is
a **contract decision** about supervision semantics:

* if it should, this is a product defect in the failure path;
* if it legitimately may not, the test's expectation is too strong.

I am not choosing that blind. Editing the test to tolerate the claim would be
editing a test to match a program that may have become wrong, which the
standing rule bars; and redesigning a claim-release path in process-supervision
code on a guess is how this project lost time before.

## Scope, for the completion record

This is **d9c supervision provenance infrastructure**, not the JSTG validator
Goal 0003 delivers. Goal 0003's own deliverables — `validate`, `adapter-tests`,
`foundation-tests`, `corpus-phase-check` — are green. The defect predates this
goal and is now characterised far more precisely than when it was inherited.
