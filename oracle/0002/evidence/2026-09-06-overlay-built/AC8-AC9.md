# AC8 and AC9 on a REAL patched compiler, 2026-09-06

The overlay GHC finished building by the no-E4-wrapper route. Until now the
post-unarise hook was DEMONSTRATED by observing pinned dumps; it is now
IMPLEMENTED and exercised.

    ghc --version -> The Glorious Glasgow Haskell Compilation System,
                     version 9.14 (Stable Haskell Edition)
    ghc --show-options | grep adapter -> -ddump-adapter-stg

## AC8 — the hook fires, and its output is post-unarise

Reproduce with `python3 patches/ghc/ac8_rerun.py` (exit 0 demonstrated, 2
failed, 3 compiler absent and nothing measured). It compiles
`oracle/0002/corpus/C5Unar.hs` with the patched compiler and compares
`-ddump-stg-from-core` against `-ddump-adapter-stg` through the SHIPPED
comparator, stripping paths so the artifact is checkout-independent
(`compare.txt`):

    witness='C5Unar.swapTup' bound_pre=True bound_post=True
    binders pre=7 post=7
    needle SUM_CON_LEFT  '(# _| #)' pre=1 post=0
    needle SUM_CON_RIGHT '(# |_ #)' pre=1 post=0
    needle TUPLE_PAT     '(#,#) a'  pre=1 post=0
    PASS: every unarise-sensitive needle is present in PRE and absent in POST

Every unarise-sensitive construct is present before and absent after, and the
witness is BOUND in both — the strengthened check from F6/H2, so an empty or
foreign dump could not have produced this.

## AC9 — the patch, measured

    7 added lines, 0 removed
    3 files, all compiler/GHC/Driver/: Flags.hs, Main.hs, Session.hs

Additive only: one flag constructor, one `enabledIfVerbose = False`, one
`putDumpFileMaybe` at the post-stg2stg point, one flag registration. Default
off; `-ddump-adapter-stg` is required to produce anything.

**Scope limit, stated so this does not overclaim.** This build did NOT use the
E4 wrapper, so its generated tool paths are not normalised and the compiler is
not byte-comparable with the pinned oracle. AC9 asks whether the PATCH is small,
documented and isolated enough for a release adapter, and the measurements above
answer that. No claim is made here about reproducibility of the built compiler;
see `../2026-09-06-overlay-blocker/UNRESOLVED.md`.

## Independently reproduced

The fourth AC10 review reproduced this on its OWN module rather than C5Unar:
`binders pre=8 post=8`, all three needles 1 to 0, witness bound both sides,
exit 0. C5Unar is not special-cased. It also confirmed at source level that the
hook sits in `myCoreToStg` AFTER `stg2stg`, printing the same
`stg_binds_with_fvs` that `doCodeGen` consumes, and that both dumps use
`pprGenStgTopBindings` with `initStgPprOpts dflags` — ruling out a
pretty-printer confound.

## AC7 — non-invasiveness, now on the real compiler

An ordinary compile with no dump flags: exit 0, **0 bytes** of output, no
adapter header, and `C5Unar.o`/`C5Unar.hi` produced. The shipped disabled check
passes against that real evidence, exit 0.

**That check was blind when this was first written** (fourth review, finding 3):
`DUMP_HEADERS` omitted `GHC-JVM-ADAPTER-STG:`, so 1225 bytes of real adapter STG
passed it with `dump_headers=[]`. The header was added in `af89ac50` and the
real dump is now a fixture in `patches/ghc/sentinel/fixtures/`, so the one
regression AC7 exists to catch — the hook going default-on — is covered.
