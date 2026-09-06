<!-- SPDX-License-Identifier: Apache-2.0 -->
# AC1's seven categories, graded — and "6 of 7 have some coverage" was hiding one

AC1 requires the spec to describe every v1 **node, representation, ID, edge,
safe-point, feature and error condition** the corpus uses. The earlier review
reported the node category uncovered and the other six as having "some
coverage". That phrase held a second finding.

## The grade, verified by the governor against source

| category | state | evidence |
|---|---|---|
| ID | **described** | `scheme=module.occ`, on what the document actually carries |
| edge | **described** | the three `ref` records |
| error condition | **described** | `unpackClosure#`, R5.1 |
| feature | **described as policy** | empty `requires`, §6 reserved names |
| representation | **PARTIAL** | R4.2 names two unboxed shapes. `Addr#` occurs **19 times across the seven adapter dumps** and is not among them |
| safe-point | **unused** | a reserved §6 name is not a description |
| node | **SCOPE, not gap** | forms stand in for the AST; ADR 0009 scoped v1 to eight forms, two shapes, one ref, one let-no-escape, one error — deliberately not the AST |

Four described, one partial, one unused, one scope. **Not six covered.**

## The node row is a scope decision already taken, not an omission

ADR 0009's inventory *did* count `case`, `let`, `\r` and `\u` as dump
constructs. Its decision paragraph did not take them — it did take
`let-no-escape`, which became R4.4. The cut was made deliberately. Reopening
it is an encoding change, not a digest-only prose fix. The spec uses the word
"node" exactly once, in R4.4, to say a join binder is *not* a node kind.

A `case` rule would also be unfalsifiable in the JSTG reader, which is R5.1a's
stated situation and the ADR's own reason for not specifying safepoints.

## The representation row is the AC5 pattern, third instance

Measured:

    Addr# in the seven ADAPTER dumps (*-stg.txt)  19   (all 7 modules)
    the same across BOTH dump phases              42   <- what I first
                                                       reported, and it
                                                       double-counts
    Addr# in docs/spec/JSTG-V1.md                  1   -- §6 only
    Addr# in patches/ghc/jstg/validate.py          0
    Addr# in patches/ghc/adapter/refuse.py         7
    Addr# in patches/ghc/corpus/observed/bundle.txt 0

The spec's single mention is in **section 6, reserved feature names**, under
`casts`: *"width and `Addr` unarise casts, incl. the UNRESOLVED
`int2Addr#`/`addr2Int#`"*. The corpus's usage is a different thing — a type
annotation on Typeable metadata, `$tc'One1 :: GHC.Internal.Prim.Addr#`.

And it never reaches a v1 document: the `stg` records carry a **sha256 digest
of the module**, so `Addr#` does not travel, and `validate.py` has no idea it
exists. The adapter does — `refuse.py` reasons about it explicitly, including
a recorded decision that `int2Addr#`/`addr2Int#` are UNRESOLVED *deliberately*,
because `Addr#` is the type `unpackClosure#` uses for an info-table pointer.

**So this is the same structure as AC5 and as AC1's node row: a criterion
phrased against artifacts the encoding does not carry.** It is graded PARTIAL
rather than a gap because §6 and `refuse.py` together are a documented,
deliberate non-specification, not an oversight.

## Correction to the delegate's report

The delegate reported `Addr#` as appearing **19 times** and as **not a spec
type**. Both are wrong as stated: the count is **42**, and the spec does
mention it once, in §6. The substance — that the representation category is
partial, and that "6 of 7 have some coverage" concealed the grade — survives
the correction and is sharper than reported.

## What this changes

AC1 as literally worded is not fully satisfied: two of seven categories are
described only by a scope decision, and one is partial. Whether that is a
FAILURE or a correctly-scoped criterion is the **same question AC5 raised**,
and belongs to the operator. Recorded as §9 of the operator handoff.
