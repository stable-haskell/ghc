# Goal 0002 AC10 — FOURTH independent review

Read-only review at `98558485`, the first with the built overlay compiler
available. Verdict returned: **AC10 cannot be marked satisfied** — one CRITICAL,
two HIGH. All three CONFIRMED against real compiler output and FIXED.

This is the fourth consecutive review to find a defect inside the previous
review's repair.

## Finding 1 — CRITICAL. The R1 repair was a NO-OP against real GHC output

`FOREIGN_HEAD` was `r"(?:^|[\s(])(?:ccall|prim)\s+(\S+)"`. GHC 9.14 actually
prints:

    __primcall main stg_unpackClosurezh [ds_szq]
    __ffi_static_ccall_unsafe main:strlen :: [ds_szy ...]

The keyword is preceded by `_`, so neither `^` nor `[\s(]` could match.
Measured with the built compiler on a module using
`foreign import prim "stg_unpackClosurezh"`:

    foreign_heads=[]  forms_in_dump=[]  classify=('ACCEPT','ACCEPT module=FPrim')

Raw closure and info-table access — the literal key in `DENY_FOREIGN` — passed
on zero observations.

**Root cause is a supervisor process failure.** The third review's example,
`ccall stg_unpackClosurezh [x]`, was INVENTED and never measured. I verified
the R1 fix by running `classify_text` on that invented string, which naturally
confirmed it, and never checked what a compiler prints. The fixture
`adapter/fixtures/foreign-prim-real.txt` is now genuine compiler output so the
test cannot drift from reality again. Both spellings are matched: the real one
because it is real, the bare one so the earlier tests still constrain the code.

## Finding 2 — HIGH. `_in_type_position` swallowed a case body

GHC prints a `::` INSIDE an expression:

    case __ffi_static_ccall_unsafe main:strlen :: [p_s1] of {
      __DEFAULT -> unpackClosure# [p_s1]; };

The R3 signature-region rule ran from that `::` and skipped every token to the
region end, so the deny form was invisible; the same dump with an ordinary
scrutinee REFUSED. R3 replaced a line-granular exemption with a region-granular
one and reopened H3's hole. A `::` now counts as a signature only when no
expression syntax precedes it.

## Finding 3 — HIGH. AC7 could not see the regression it exists to catch

`DUMP_HEADERS` omitted `GHC-JVM-ADAPTER-STG:`. Verified against the real
compiler: a file holding 1225 bytes of post-stg2stg adapter STG passed the
non-invasiveness check with `dump_headers=[]`, exit 0. The hook becoming
default-on — one character in `enabledIfVerbose` — would not have been caught.

The first attempt at this fix silently did not apply: the anchor text did not
match, `DUMP_HEADERS` was unchanged, and the end-to-end check still returned 0.
It was caught by testing the behaviour rather than trusting the edit, which is
the "fix that was a no-op" class this repository has hit before.

## Finding 4 — MEDIUM. The overlay evidence is not reproducible from the repo

`rerun_criteria.py` has no overlay arm; the AC7-on-overlay products live in a
scratch directory; `compare.txt` records scratch paths; and `AC-STATUS.md` at
that commit still said AC8 "NOT STARTED". Partly addressed since — AC-STATUS now
records AC8/AC9 DEMONSTRATED — the reproducibility half is open and tracked.

## Confirmed sound by the reviewer

**AC8 is sound at source level.** The hook sits in `myCoreToStg` AFTER
`stg2stg`, printing the same `stg_binds_with_fvs` that `doCodeGen` consumes, and
both dumps use `pprGenStgTopBindings` with `initStgPprOpts dflags`, ruling out a
pretty-printer confound. The reviewer reproduced the comparison independently on
its own module: `binders pre=8 post=8`, all three needles 1 to 0, witness bound
both sides. C5Unar is not special-cased. The AC9 count is accurate: 7 added
lines, 0 removed, 3 files, and the built tree matches the recorded patch.
