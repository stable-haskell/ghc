# Goal 0002 AC10 — SIXTH independent review

Read-only review at `7a6a48fd`. Verdict: **AC10 cannot be marked satisfied** —
one HIGH, no CRITICAL. All four findings CONFIRMED and FIXED.

## Finding 1 — HIGH. `SIG_END` treated the `=` of `<=` as an RHS `=`

Review 5 set `SIG_END = re.compile(r"=(?!>)")`, exempting `=>` and nothing
else. The `=` inside a type operator such as `GHC.TypeLits`' `<=` is followed
by a space, so the signature region still ended early and every `#`-type after
it was scanned as an application.

Measured on real `-ddump-adapter-stg` output:

    f :: (n <= 10) => Proxy n -> Array# [Int] -> Int
    (n GHC.Internal.Data.Type.Ord.<= 10) =>
    -> REFUSE module=T3 form=Array# reason=unclassified-stg-form

`Array#` is never applied. A `Symbol` literal containing `=` reproduces it
independently.

**Sixth consecutive defect in this one predicate, each inside the previous
fix.** The pattern is that every repair listed the exceptions it knew:
line-granular, then region-granular, then `=>`-exempting. A denylist of
operators cannot work.

The fix is structural instead. In STG the RHS `=` is always whitespace
delimited — `[GblId] =` then the body — while `<=`, `"a=b"`, `Arity=1` and
`Unf=OtherCon` all have a non-space character immediately before the `=`:

    SIG_END = re.compile(r"(?<=[\s\]])=(?=\s)")

Verified rather than reasoned: `forms_in_dump` is unchanged on all 14 committed
dumps and all fixtures; `constrained-sig-real.txt` and `typelits-le-real.txt`
report no `Array#`; H3's one-line signature still yields `unpackClosure#`;
C7Reject still yields `unpackClosure#`.

## Finding 2 — MEDIUM, and worse than its grade

`patches/ghc/corpus/Makefile` still built `%-stg.txt` with
`$(ORACLE_GHC) -ddump-stg-from-core` — PRE-unarise — while the pipeline reads
POST-unarise. `make -C patches/ghc/corpus check` would therefore have
overwritten the seven re-based dumps and silently reverted `5d3d848b`,
recoverable only by `git checkout`.

Worse: **the procedure that produced the committed AC4/AC6/AC8 evidence existed
nowhere in the tree.** The dumps came from a delegate whose code was not taken.

Both phases now have a rule: `%-stg.txt` from the overlay compiler with
`-ddump-adapter-stg`, `%-stg-initial.txt` from the oracle with
`-ddump-stg-from-core`. A missing overlay is a hard `verify-overlay` failure
(exit 2, verified) and never a silent fallback to the oracle, since falling
back would regenerate the wrong phase — the exact failure this finding is
about.

## Finding 3 — LOW. AC-STATUS contradicted itself

A section still read "AC8 and AC9 remain unbuildable … no GHC has been rebuilt",
false against the tree and against the table three screens above it. Removed.

## Finding 4 — LOW. Compiler stderr was classified as STG

The dump rules capture stderr, and a GHC warning echoes the offending SOURCE
LINE, so source text was tokenised: a warning quoting `Array# [Int]` counted as
an application. Classification now starts at the header banner.

## Verified clean by the reviewer

Every token disposition across all 14 committed dumps and 4 fixtures: all 30
`SKIP-type` tokens are genuine type mentions, no application hidden; all `KEPT`
tokens are genuine applications. Fail-open direction confirmed impossible —
every STG binding prints `=` between signature and body — checked against real
output for `~#`, `%1 ->`, `forall {a}.`, `[InlPrag=...]` before the `::`,
nested contexts, unboxed sums in signatures, and `let`-local `::`.

The unarise class: a five-sum-shape module introduces `int2Addr#`,
`intToInt8#`, `wordToWord16#` beyond `word2Int#`, and the pipeline REFUSES on
`int2Addr#`. Fail-closed holds and AC-STATUS's corrected claim is accurate.

Arms 12/12. The AC8 control fails for the RIGHT reason — `POST still contains
SUM_CON_LEFT/RIGHT/TUPLE_PAT (count=1)`, not a missing header. AC4 three
distinct paths, one hash `9917dd52`, control moves it. AC3 `scanned=7`.
