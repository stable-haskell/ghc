<!-- SPDX-License-Identifier: Apache-2.0 -->
# R15 closed — the same defect, one cast apart

`Verifier` classified an invocation's result from the **declared return
descriptor** alone, and popped the argument tags without reading them. So
`Object identity(Object)` produced `OTHER` however closure-shaped its argument
was, and a closure laundered through such a helper became invisible.

The laundered local is live across the safe point in exactly the way
`HiddenLocalBlock` is — and `HiddenLocalBlock` is **rejected** with 2 findings.
One cast apart, the same defect was accepted with **0 findings and 0
unresolved**.

The class contract says: *"Anything it does not model makes the method
UNRESOLVED (fail closed) rather than accepted."* This path did neither.

## Executably reproduced — `ErasedLocalBlock`

    before:  FAIL-ARCHITECTURE   ErasedLocalBlock findings=0 unresolved=[]
    after:   PASS                findings=0 unresolved=[... @1: closure provenance
             erased through ErasedLocalBlock.identity returning Ljava/lang/Object;
             (erased-reference provenance is not modelled)]

The control asserts only that the method is **not silently accepted** — rejected
*or* unresolved. It does not demand a finding, because the honest answer here is
that the flow is unmodelled, not that it is proven bad.

## The repair

`transfer` already returns a non-null reason to mark a method UNRESOLVED; that
is the fail-closed channel the contract promises. The invoke case now uses it:
when a `CLOSURE` is consumed by a call whose declared return is a reference that
is not the closure type, the method is reported UNRESOLVED instead of having the
tag silently downgraded.

Deliberately conservative. It fires whenever the tag *could* have flowed through
unseen, which is the correct direction for a fail-closed instrument. Provenance
through erased references is still **not modelled** — this reports that fact
rather than repairing it.

## Consequence for Goal 0001 — verdicts UNCHANGED

    stack check rc=0
    findings per probe: {GoodBlock=0, DeadLocalBlock=0, HiddenLocalBlock=2,
                         HiddenStackBlock=1, MergeBlock=1}
    GoodBlock, DeadLocalBlock       ACCEPTED   (unchanged)
    HiddenLocal, HiddenStack, Merge REJECTED   (unchanged)
    every negative control          OBSERVED-FAILING (unchanged)

**Byte-for-byte the same counts as before the change.** No existing probe moved
in either direction, so no Goal 0001 verdict is disturbed. R15 closes a gap that
none of them observed, and STACK-004 remains PASS-WITH-BOUND with its existing
bound intact.

## Bound

The new rule is a **reporting** rule, not an analysis. It says "a closure may
have flowed through here and I cannot follow it". It does **not** track
provenance, so it cannot distinguish a helper that genuinely returns the closure
from one that discards it — both become UNRESOLVED. Real generated code that
routes closures through erased signatures would therefore be reported
unresolved in bulk rather than analysed. That is the fail-closed direction, and
it is a bound, not a repair of the underlying modelling gap.
