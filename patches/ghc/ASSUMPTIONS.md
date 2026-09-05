<!-- SPDX-License-Identifier: Apache-2.0 -->
# GHC-internal assumptions (rebase notes for a later adapter)

Slice 1 attaches no semantic GHC patch. The sentinel uses dump flags
already compiled into the Goal 0020 oracle. These are the internals a
future rebase of an exporter overlay must re-check.

## Source pin

- Tree: `github:stable-haskell/ghc`
- Rev: `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- Nar: `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`
- Not the upstream `ghc-9.14.1-release` tag (ADR 0007).

## Pipeline shape that must remain true

1. `GHC.Stg.Pipeline.stg2stg` still dumps `Opt_D_dump_stg_from_core`
   on its input, before any `StgToDo` pass.
2. `getStgToDo` still places `StgUnarise` first and marks it mandatory.
3. The `StgUnarise` case still calls `GHC.Stg.Unarise.unarise` and still
   dumps `Opt_D_dump_stg_unarised` on that result.
4. `GHC.Driver.Main.myCoreToStg` still feeds `stg2stg` output to
   `doCodeGen` / `stgToJS` without a Cmm conversion in between.
5. `doCodeGen` still dumps `Opt_D_dump_stg_final` immediately before
   `StgToCmm.codeGen`.

If any of (1)–(3) move, the sentinel dump flags observe the wrong
representation and this demonstration is void. Re-run
`make -C patches/ghc/sentinel check` on the new revision before
trusting a hook citation.

## Pretty-printer assumptions (sentinel needles)

Needles are substrings of `pprStgTopBindings` output for this revision:

| needle        | meaning                                         |
|---------------|-------------------------------------------------|
| `(# _| #)`    | 2-alternative unboxed-sum left DataCon          |
| `(# |_ #)`    | 2-alternative unboxed-sum right DataCon         |
| `(#,#) a`     | unboxed 2-tuple *pattern* (binder named `a`)    |

Return-position `(#,#) [..]` applications are allowed after unarise
(Note [Post-unarisation invariants] item 2) and must not be treated as
the tuple-pattern needle. The sentinel fixture names the first tuple
pattern binder `a` so that `(#,#) a` does not match `(#,#) [us us]`.

`-dsuppress-uniques` is a pretty-printer flag, not an optimisation
level. The sum-constructor needles match with or without it. The
Makefile passes it so dumps are readable.

## What this overlay does NOT assume

- No Cmm register names, native stack layout, info-table pointers,
  raw heap offsets, or calling-convention detail.
- No Java `<clinit>`, host GC, or spike semantics.
- No claim that `-O1` or `-O2` preserve these dumps; the freeze fixes
  `-O0` as a different experiment at any other level.
- PATH `ghc` (bootstrap 9.8.4) is not the oracle.

## Future exporter splice (not in this slice)

A later Goal 0002 slice that emits JSTG should consume the
`[CgStgTopBinding]` returned by `stg2stg` / `myCoreToStg`, at the same
point `stgToJS` already consumes it, behind a flag that defaults off.
That patch will list its own assumptions; these dump-flag assumptions
remain the regression check that the point is still post-unarise.
