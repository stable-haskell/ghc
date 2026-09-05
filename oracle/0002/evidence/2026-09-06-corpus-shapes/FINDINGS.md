# Corpus shapes: what the unexercised sum shapes actually produce

The tenth AC10 review recommended spending the next round's budget on the
corpus's unexercised shapes rather than re-attacking `_in_type_position`, which
four consecutive reviews had cleared. This is that measurement.

Both modules were compiled with the built overlay compiler at `-O0
-dsuppress-uniques -ddump-adapter-stg`. Dumps are filed beside this note.

## Result: the address pair is inseparable from the UNRESOLVED forms

`C8Casts.hs` shares a WordSlot between `Int#` and `Addr#`, which is the
smallest shape that forces unarise to emit address casts. Measured:

    forms observed : addr2Int# int2Addr# int64ToInt# word2Int#
                     word64ToInt64# word8ToWord# wordToWord8#
    verdict        : REFUSE ... form=int2Addr# reason=unclassified-stg-form

`C8Widths.hs` drops the `Addr#` payload and keeps only width conversions:

    forms observed : int64ToInt# word64ToInt64# word8ToWord# wordToWord8#
    address casts  : none

So the two families are separable, and that matters for what can be added:

  * **A width-conversion corpus module is addable.** All four forms are the
    `MO_SS_Conv` / `MO_UU_Conv` kind that `word2Int#`'s justification already
    covers — pure representation change, reaching no closure payload and no
    info table. They need classifying one at a time with their own grounding,
    not by analogy in bulk.

  * **An Addr#-payload module is BLOCKED, not merely unwritten.** You cannot
    exercise WordSlot sharing with an `Addr#` payload without generating
    `int2Addr#`/`addr2Int#`, and those are recorded UNRESOLVED: both lower to
    `opNop` with `code_size = 0`, which is `word2Int#`'s exact argument, but
    the result type is `Addr#` — the type `unpackClosure#` uses for an
    info-table pointer.

This turns that UNRESOLVED from an abstract question into a concrete blocker on
corpus coverage. Deciding it is an architectural call about whether a JVM
backend could turn such an `Addr#` into a closure reference, and it is the
operator's, not the supervisor's.

Fail-closed behaviour is correct meanwhile: `C8Casts` REFUSES.

## Not yet wired in

`identity.CORPUS_MOD` is `\b(C[1-7][A-Za-z0-9]*)\.` — hardcoded to C1-C7
(review 3, R8). Adding a C8 module needs that widened, in files a delegate is
currently working. The measurement is filed now; the wiring waits.
