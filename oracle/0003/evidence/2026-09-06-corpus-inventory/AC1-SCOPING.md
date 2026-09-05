# What the corpus can and cannot scope for AC1

AC1 requires the normative spec to describe *"every v1 node, representation,
ID, edge, safe-point, feature, and error condition **used by the corpus**"*.
`JSTG-V1-INVENTORY.md` (delegate, filed here) measures what that is.

## Verified against source

The inventory's central claim checks out. Across all seven committed
post-unarise dumps the applied forms are:

    (#,#)  +#  +##  D#  I#  int2Double#  unpackClosure#  word2Int#

Eight forms, of which **five are primops** — `+#`, `+##`, `int2Double#`,
`word2Int#`, `unpackClosure#` — and three are constructors. The inventory says
"five primop names" and is correct to its stated scope. Zero `__primcall` or
`__ffi` tokens appear in any of the seven, also as reported.

One denied primop is applied anywhere: `unpackClosure#`, at
`C7Reject-stg.txt:17`.

## The consequence, which is the point of commissioning this

AC1's wording is bounded by "used by the corpus", so the criterion is
**satisfiable** with a spec covering these eight forms, one unboxed-sum type,
one unboxed-tuple application, one cross-module reference and one
let-no-escape.

**But a spec that stops there is not a spec of JSTG v1**, and the inventory
names six areas where the corpus cannot exercise what later goals require:

  1. Safe-points, stacks, TSOs, blackholes and PAPs — used by the Goal 0001
     architecture, never printed here.
  2. Width and Addr unarise casts — real post-unarise forms, measured on the
     scratch C8 shapes, that a validator meets the moment the corpus freeze
     lifts.
  3. FFI and `__primcall` — C7Reject is a primop, not a foreign call.
  4. Exceptions, STM, async, MutVars, weak and stable pointers, threads —
     later goals, zero tokens today.
  5. Unboxed sums and tuples beyond the 2-sum `Int#|Char#` and the 2-tuple,
     including the 3-tuple that `unpackClosure#` RETURNS but which is never
     constructed.
  6. Sized ints/words and `Float#` as payloads.

## Governor decision this forces, recorded not taken

JSTG major/minor semantics are a protected surface. Two readings of AC1 are
available and they differ materially:

  * **Narrow** — specify exactly what the corpus uses. AC1 is then met by the
    eight forms, and every area above is deferred to the goal that needs it.
    Honest, and leaves v1 unable to describe a program Goal 0005 will compile.
  * **Broad** — specify the areas above too, accepting that the corpus cannot
    validate them, so those rules have no negative fixture and AC4 ("at least
    one minimal negative fixture per semantic validation rule") cannot cover
    them.

The two conflict: AC4 demands a negative fixture per rule, and a rule the
corpus cannot express cannot have one drawn from the corpus. Resolving that is
a specification decision, and the freeze forbids altering the corpus to make it
easier.

Recorded now, before any normative text is written, so the choice is explicit
rather than made implicitly by whatever gets specified first.

## DECIDED, 2026-09-06: ADR 0009, the narrow reading

`docs/adr/0009-jstg-v1-scope-is-corpus-bounded.md`. v1 specifies what the
corpus uses; the six absent areas become DECLARED FEATURES that a v1 reader
refuses, using the fail-closed mechanism already built for AC8.

The decision was mine to make — JSTG semantics are governor-owned and I am the
governor here. I first recorded this as "blocked on a governor decision", which
was wrong: deferring a decision that is mine is not caution, it is stalling.

The reasoning in one line: the broad reading produces normative rules that no
fixture can falsify, and this project has spent a session establishing that a
check which cannot fail is worth nothing. The narrow reading's cost — v1 cannot
describe a program Goal 0005 will compile — is real, stated, and bounded by the
feature mechanism making the gap loud at the boundary.
