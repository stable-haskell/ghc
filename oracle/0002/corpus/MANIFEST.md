# Goal 0002 golden export corpus — membership FIXED at activation

Fixed at `dd19801c` (Goal 0002 activation), before any adapter or exporter code
exists. Required by `docs/testing/GOAL-0002-FREEZE.md` section 4.

ADDING A MODULE AFTER SEEING AN EXPORT FAILURE IS FORBIDDEN. Removing one
requires an explicit invalidating revision that states what was learned. The
point of fixing membership now is that the corpus cannot be trimmed to whatever
the exporter happens to handle -- which is the failure mode that produces a
green suite over a shrinking question.

## Modules, one per required coverage class

| id | class | what it must contain |
|---|---|---|
| `C1Prim`   | 1. first-order over primitives | a function over both unboxed (`Int#`, `Double#`) and boxed (`Int`, `Double`) arguments, no closures |
| `C2Data`   | 2. data with mixed strictness | a type with >=3 constructors, at least one strict field (`!`) and one lazy, at least one nullary constructor |
| `C3Clos`   | 3. closure capturing free vars | a function returning a lambda over >=2 captured free variables, PAP-shaped: partially applied and used |
| `C4Rec`    | 4. recursive / knot-tied | a self-recursive binding AND a mutually recursive `let`; one lazily knot-tied value |
| `C5Unar`   | 5. post-unarise case | `case` scrutinising an unboxed tuple AND an unboxed sum. THIS IS THE CLASS THE HOOK'S SENTINEL DEPENDS ON: unarisation must provably rewrite it |
| `C6Xmod`   | 6. cross-module reference | imports `C2Data` and `C1Prim`, forcing cross-module symbol and unit references |
| `C7Reject` | 7. REJECTED form | an STG form the adapter must refuse, with a precise diagnostic |

## Class 7 is not optional

An exporter with no demonstrated rejection has an UNTESTED FAIL-CLOSED PATH.
That is the exact defect that left three Goal 0001 spikes unable to fail: `ffi`,
`stack` and `storage` each had no `System.exit` reaching their verdict, so every
"verified, exit 0" claim about them was empty until it was found and repaired.

`C7Reject` must be OBSERVED producing a non-zero exit and a precise
source/profile diagnostic. If the adapter accepts it, that is a defect in the
adapter, not a reason to reclassify the module.

## What is NOT fixed here

The exact Haskell source of each module is written during implementation. This
manifest fixes WHAT MUST BE COVERED, not the syntax that covers it. A module may
be rewritten to cover its class better; it may not be dropped, and its class may
not be reassigned to dodge a failure.

## Determinism obligations attached to this corpus

From the freeze, restated because they are easy to soften later:

  * N = 3 clean builds MINIMUM across at least TWO DISTINCT absolute checkout
    paths. Three builds at one path do NOT satisfy AC4.
  * A canonical bundle embedding an absolute path, timestamp, pid or hostname is
    NOT canonical, and the defect is in the exporter. Goal 0001 shipped three
    artifacts that embedded a checkout path and had to repair two of them.
  * 3 matching builds bound a variation rate at ~3/3. They are an ACCEPTANCE
    FLOOR, not evidence of determinism. Any stronger claim states its N and its
    ~3/N bound.
  * A build that "matches" because the exporter emitted nothing, was skipped, or
    produced an empty bundle is a VACUOUS PASS. The comparison asserts a
    non-empty bundle containing the expected module set BEFORE comparing hashes.

## Binding policy for this corpus's artifacts

Per the freeze, each artifact is classified at freeze time as FULLY
REPRODUCIBLE (bound by hash), CONDITIONED (bound with its condition named), or
NOT BINDABLE (declined, with the reason). Recording a hash for something that
cannot reproduce is a false statement inside the completion record.

Goal 0001 declined exactly one artifact on this basis, and Goal 0002's own
pre-execution gate then CONFIRMED the decision: that artifact's hash had changed
by the time this goal opened, and binding it would have blocked activation on a
value that was never reproducible by construction.
