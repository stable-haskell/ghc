<!-- SPDX-License-Identifier: Apache-2.0 -->
# Post-unarise hook citation — `ghc_rev 2c2ebfa8`

Pinned GHC: `github:stable-haskell/ghc` revision
`2c2ebfa8a18a017f023d3681efc98e6731281abd`
(`sources/manifest.json` id `ghc-src`, flake input `ghc-src`).
Store tree used for line numbers:
`/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source`.

This is a SOURCE CITATION, not a claim that a future exporter already
exists. The executable sentinel observes the dumps that this revision
already emits at these lines.

## Pass order (`getStgToDo`)

File: `compiler/GHC/Driver/Config/Stg/Pipeline.hs`
Function: `getStgToDo` lines 34–47.

```text
getStgToDo for_bytecode dflags =
  filter (/= StgDoNothing)
    [ mandatory StgUnarise
    -- Important that unarisation comes first
    -- See Note [StgCse after unarisation] in GHC.Stg.CSE
    , optional Opt_StgCSE StgCSE
    , optional Opt_StgLiftLams $ StgLiftLams $ initStgLiftConfig dflags
    , runWhen for_bytecode StgBcPrep
    , optional Opt_StgStats StgStats
    ]
```

`StgUnarise` is mandatory and first. At `-O0` the optional CSE / lambda-lift
passes are off. Bytecode prep is off for native `-c`. The STG that reaches
code generation has therefore been through `unarise` and then
`depSortWithAnnotStgPgm` + `enforceEpt` inside `stg2stg`.

## Pre-unarise observation point

File: `compiler/GHC/Stg/Pipeline.hs`
Function: `stg2stg` line 84.

```text
stg2stg logger extra_vars opts this_mod binds
  = do  { dump_when Opt_D_dump_stg_from_core "Initial STG:" binds
```

This dump is taken on the `CoreToStg` output, before `foldM do_stg_pass`
runs any STG-to-STG pass. Flag: `-ddump-stg-from-core`.
Header in the dump: `Initial STG:`.

## Immediate post-unarise observation point (sentinel POST)

File: `compiler/GHC/Stg/Pipeline.hs`
Function: `do_stg_pass`, case `StgUnarise`, lines 144–150.

```text
          StgUnarise -> do
            us <- getUniqueSupplyM
            liftIO (stg_linter False "Pre-unarise" binds)
            let binds' = {-# SCC "StgUnarise" #-} unarise us (stgPipeline_allowTopLevelConApp opts this_mod) binds
            liftIO (dump_when Opt_D_dump_stg_unarised "Unarised STG:" binds')
            liftIO (stg_linter True "Unarise" binds')
            return binds'
```

`unarise` itself is `GHC.Stg.Unarise.unarise` at
`compiler/GHC/Stg/Unarise.hs` line 486.

Flag: `-ddump-stg-unarised`. Header: `Unarised STG:`.

This is after unarisation and before Cmm: `StgToCmm` is not in this
module. Remaining STG work in `stg2stg` is dep-sort, free-var annotation,
and `enforceEpt` (tag inference). None of those reintroduce unboxed-sum
or unboxed-tuple binders (Note [Post-unarisation invariants] items 1 and 2,
`Unarise.hs` lines 368–374).

## Codegen-input observation point (future exporter splice)

File: `compiler/GHC/Driver/Main.hs`
Function: `myCoreToStg` lines 2383–2389.

```text
    (stg_binds_with_fvs,stg_cg_info)
        <- {-# SCC "Stg2Stg" #-}
           stg2stg logger ic_inscope (initStgPipelineOpts dflags for_bytecode)
                   this_mod stg_binds

    putDumpFileMaybe logger Opt_D_dump_stg_cg "CodeGenInput STG:" FormatSTG
```

The same `[CgStgTopBinding]` list is then consumed by:

- JS backend: `Driver.Main` ~2066–2070 (`Opt_D_dump_stg_final` then `stgToJS`)
- native backend: `doCodeGen` line 2298 (`Opt_D_dump_stg_final "Final STG:"`)
  then `StgToCmm.codeGen` at line 2308.

Flag: `-ddump-stg-final`. Header: `Final STG:`.

A JSTG exporter attaches here: after `stg2stg` returns, on the same value
`doCodeGen` / `stgToJS` consume, and **instead of** `StgToCmm`. That is
after unarisation and before Cmm. Slice 1 does not add that exporter.

## Why this is after unarisation and before Cmm

1. `StgUnarise` is mandatory and the first STG-to-STG pass.
2. The `-ddump-stg-unarised` dump is taken on `binds'` returned by `unarise`,
   inside the `StgUnarise` case, before later optional STG passes.
3. `StgToCmm` runs only from `doCodeGen`, after `stg2stg` has returned.
4. Note [Unarisation] (`Unarise.hs` lines 9–77): the pass eliminates all
   unboxed-tuple and unboxed-sum binders; after it, unboxed tuples exist
   only in return position and unboxed sums are gone.

The sentinel does not take this on trust: it compiles a fixture containing
both constructs and counts them in the PRE dump versus the POST dump.
