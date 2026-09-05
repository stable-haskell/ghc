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


## Follow-up: the full width-conversion enumeration

`CORPUS-SHAPES-REPORT.md` (delegate, 2026-09-06) enumerates all 16
width-conversion forms. None DENY; none loads a closure or an info table;
native lowering is a convert MachOp or `opNop`.

Four are ALLOW-able on `word2Int#`'s exact ground — `word64ToInt64#`,
`int2Word#`, `int64ToWord64#`, `int8ToWord8#`. **None were added**, on the
standing doctrine that an unexercised allowlist entry is how the phase mismatch
hid: they go in when a corpus module emitting them goes in.

`int2Addr#` and `addr2Int#` remain UNRESOLVED, and verifying the citations
made the reason sharper than the report states. Measured in the GHC source:

    Prim.hs:1150  Int8ToWord8Op   -> \args -> opNop args
    Prim.hs:1156  Int64ToWord64Op -> \args -> opNop args
    Prim.hs:1157  Word64ToInt64Op -> \args -> opNop args
    Prim.hs:1158  IntToWordOp     -> \args -> opNop args
    Prim.hs:1160  IntToAddrOp     -> \args -> opNop args
    Prim.hs:1161  AddrToIntOp     -> \args -> opNop args

The four ALLOW-able forms and the two UNRESOLVED ones have **identical native
lowering**, both `opNop`, both `code_size = 0`. So the lowering argument does
not distinguish them; only the result type does. Allowing the address pair "by
analogy with `word2Int#`" would be allowing it on an argument that provably
fails to separate the cases — which is why it stays UNRESOLVED rather than
being waved through.

A width-only module is addable, with one correction to this file's earlier
note: ACCEPT needs `word64ToInt64#` allow-listed as well, not only the three
true width converts. Addr-payload modules stay blocked.

Blocked on: `identity.CORPUS_MOD` is `C[1-7]`-hardcoded (review 3, R8), so any
C8 module is SILENTLY invisible to reference extraction — no refs, no edges,
and `propagate_refusal` quietly refuses nothing. That is now a dispatched
joint.

**CORRECTION, 2026-09-06.** The block above was true when written and is no
longer. `d17c4446` generalised `CORPUS_MOD`, and `07db1987` added propagation
tests showing a `C8Widths` module refuses correctly. The finding is preserved
as recorded rather than rewritten; this note supersedes its "Blocked on"
paragraph. The 2026-09-06 periodic review flagged three documents carrying
this stale claim; grepping the class rather than the three named instances
turned up this fourth one.
