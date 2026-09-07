<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0004 — two layout decisions the interface map could not make

`GOAL-0004-INTERFACE-MAP.md` §"Surfaces this map could not classify" names two
questions and says plainly they are governor decisions rather than things a map
can invent. Both are decided here, before step 4 needs them.

## 1. The minimal runtime classes live in `backend/`, not a new `runtime/`

**Decision: `backend/`.**

* `runtime/` is documented as **Goal 0005+**, and `boundary.py` carries it as
  `DENY_OPTIONAL` precisely because it does not exist yet. Creating it now
  would let Goal 0004 fix the layout of a tree a later goal owns.
* `boundary.py` already names `backend/` "the general-backend tree (Goal
  0004)" and requires it non-empty. The deliverable belongs where the boundary
  already points.
* Goal 0004's deliverable is a **minimal** skeleton — profile manifest,
  info/shape table, fiber result banks, dispatcher, strict closure/value
  forms, launcher. A minimal skeleton is not an RTS, and naming it `runtime/`
  would imply it is one.

**Consequence, stated so it is not discovered later:** when Goal 0005 creates
`runtime/`, moving this skeleton is a **rename under an already-passing
boundary scan**, not a redesign. Both trees are deny roots for GHC-internal
imports, so the constraint that shaped the code does not change.

## 2. `spikes/classfile`'s `Ir` is NOT reused

**Decision: replace, not reuse.**

The spike's `Ir` is a **test generator's shape enum** — `STRAIGHT`, `SWITCH`,
`POOL`, `NEST`, `MALFORMED` — for producing adversarial classfiles. It answers
"what shapes stress a verifier?", not "what does this JSTG binding mean?".

Goal 0004 requires JVM IR **separate from JSTG and from bytecode-library
APIs**, and step 3 has already delivered that in `backend/lowering/ir.py`:
`App`, `Unbox`, `Case`, `Jump`, `Ret`, `JoinBinder` over unarised slots. Those
are lowering nodes. The two IRs are different kinds of thing that share a
three-letter name.

**What IS reused:** the spike's `Generator` / `Splitter` are **precedent for
emission and splitting mechanics** against the JDK Class-File API, and its
adversarial corpus is precedent for AC4's oversized-input cases. Precedent,
not a dependency — step 4 may read them and must not import them, since AC7
requires the IR stay testable without a bytecode library.

## 3. What follows for step 4

* The emitter reads `backend/lowering/ir.py` and writes classfiles; the IR
  gains no bytecode-library import.
* Runtime skeleton classes land under `backend/`.
* Splitting is a **planning pass over the IR** (`GOAL-0004-JVM-IR-AND-BLOCK-ABI.md`
  §4), computed from Goal 0001's frozen budgets before emission — not a
  retry after an overflow.
