# Goal 0002 AC10 — FIFTH independent review

Started at `55610122`; the corpus re-base landed mid-review, and the reviewer
re-verified every finding at `0becd737`. Verdict: **AC10 cannot yet be marked
satisfied** — one HIGH, no CRITICAL.

Supervisor status: finding 1 CONFIRMED against real compiler output and FIXED
in the commit preceding `7a6a48fd`. Finding 2 accepted and recorded as open
work. Finding 3 corrected.

## Finding 1 — HIGH. A `=>` context ended the signature region

`_in_type_position` returned `"=" not in after`, where `after` is the text
between the `::` and the token. A class or equality context prints `=>`, whose
`=` ended the region early, so every type mention after the context was scanned
as an application.

Measured on real `-ddump-adapter-stg` output from the built overlay, a module
carrying `data Ex = forall a. Show a => Ex a (Array# [Int])` and a GADT
constructor:

    forms    = ['Array#', 'Array#', 'Array#']
    classify = REFUSE module=B2 form=Array# reason=unclassified-stg-form

`Array#` is never applied in that module. `BINDER_META` does not save it: the
bracket that follows is `[GHC.Internal.Types.Int]`, a type argument, not
`key=value`. Since `=>` is ordinary Haskell, this was a false REFUSE across a
large class of real modules — the R3 false-refuse class, reopened by the
review-4 repair.

**This is the fifth consecutive review to find a defect inside the previous
review's repair.**

Fix: an RHS `=` is never `=>`, so `SIG_END = re.compile(r"=(?!>)")`. Verified —
the constrained-signature fixture ACCEPTs and reports no `Array#`; H3's
one-line signature still REFUSEs `unpackClosure#`; the foreign fixture still
REFUSEs `stg_unpackClosurezh`. Both fixtures are real compiler output.

## Finding 2 — MEDIUM. `word2Int#` is not the only introduced form

Commit `55610122` called it "the form unarise introduces". It is one of several.
`GHC/Builtin/PrimOps/Casts.hs:getCasts`, which `Unarise.mkCast` draws on, covers
Float/Double, Addr/Word/Int and the sized Int/Word conversions. Measured on a
module with more unboxed-sum slot mismatches than the pinned corpus has:

    INTRODUCED: int2Addr# int2Word# int8ToWord8# intToInt8#
                word8ToWord# wordToWord16#
    classify POST: REFUSE ... form=int2Word# reason=unclassified-stg-form

Fail-closed, so not a soundness hole. But the corpus exercises ONE sum shape, so
the allowlist is under-exercised, and `int2Addr#` materialises a machine
address — `word2Int#`'s justification does not generalise to the class.
Recorded as open work in AC-STATUS. Deliberately NOT closed by pasting seven
names into `ALLOW_FORMS`.

## Finding 3 — LOW. Understated, not overstated

AC-STATUS said "all 10 harness arms"; there are 12. Corrected. Everything else
the reviewer checked in AC-STATUS was accurate.

## Verified sound by the reviewer (negative results)

  * **`FOREIGN_HEAD` cannot be evaded by wrapping.** `Syntax.hs:828` is
    `hsep [pprStgOp op, brackets (interppSP args)]`; none of `hcat`/`<>`/`<+>`/
    `hsep` break lines, so the head-to-`[` gap is unbreakable by construction.
  * **All three printed spellings measured**: `__primcall` DENY;
    `__ffi_static_ccall_safe` DENY; `capi` wrapper label REFUSE unclassified;
    `ccall "dynamic"` label `""` REFUSE unclassified. `StgOp` has exactly three
    constructors, and with `ALLOW_FOREIGN` empty any foreign head refuses, so
    the only evasion is invisibility.
  * **`ac8_rerun.py`** cannot report 0 vacuously: headers, witness bound both
    sides, needles pre>0 and post=0. Exit 3 is unreachable when the compiler is
    present — a broken one fails the compile and returns 2.
  * **`NOT_SIGNATURE`** false negative not reachable on any dump the reviewer
    could produce. Marked checked, not proven impossible.
