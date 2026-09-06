<!-- SPDX-License-Identifier: Apache-2.0 -->
# Governor's check, and the tension the split exposes

Counts verified across the seven corpus dumps and `validate.py`:

    Arity=           16        RuntimeRep        0
    case             13        safe / Safepoint  0 / 0
    let              20        SRT / PAP         0 / 0
    let-no-escape     1        trace             0
    __primcall        0        ephemeron         0
    __ffi_ / ccall    0 / 0    weakKey           0

    validate.py: RuntimeRep 0, safepoint 0, live-root 0, trace-descriptor 0
    validate.py: "Arity" 8 hits -- all RECORD_ARITY / STATUS_ARITY, which are
                 FIELD COUNTS, not application arity

So the split is evidenced rather than argued. `Arity=`, `case` and `let` are
printed in the dumps, which is why four classes are ABSENT-BUT-POSSIBLE. Safe
points and trace descriptors appear nowhere at all — zero hits for every token
either concept would leave — which is why those two are IMPOSSIBLE rather than
merely unwritten.

## The tension this exposes, which is the actual decision

AC5 says errors are "rejected **before codegen**" and does not say WHERE.
`GOAL-0003-FREEZE.md` item 3 says: *"'Rejected before codegen' means the
validator refuses, not that downstream happens not to consume it."*

Those two do not agree, and it matters for exactly the four ABSENT classes:

* **Read AC5 on its own terms** — anything before codegen counts — and
  arity, RuntimeRep, case/tag and control-flow become writable work in
  `refuse.py`, which already sees the dump. FFI-profile's label half is then
  ALREADY rejected there. AC5 goes from 1 of 8 to 2 of 8 today and 6 of 8
  after work.
* **Read the freeze** — the validator must refuse — and all four are
  IMPOSSIBLE without an encoding change, because the document carries a digest
  of the STG body and nothing else. AC5 stays 1 of 8 until v1 changes, which
  is a version bump under the policy.

The freeze is one of the five frozen normative documents, so the stricter
reading is currently the binding one. That is not a detail: **it converts four
classes from "work someone could do" into "requires changing v1", without
anyone having decided that.**

## What is NOT in question

Two classes are impossible under either reading. Safe-point/live-root and
trace-descriptor have no representation in the document and no trace in the
dumps; ADR 0009 already reserved `safepoints` as a declared feature refused
under R2.6. No reading of AC5 makes those checkable with what v1 carries.
