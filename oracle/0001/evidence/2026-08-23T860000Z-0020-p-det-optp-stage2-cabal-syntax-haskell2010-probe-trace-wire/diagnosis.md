<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 probe-trace capture — diagnosis (860000Z)

## Verdict (FACT)

Supervised NEW-drv `4238vijp…` (~1768s; nix exit 1). Capture ord=1 host
Cabal-syntax emitted **3** `OptPH2010ProbeTrace v1` lines. Live files restored.

## Predicate (FACT)

```
h2010_probe=1 fail_clause=none
make=1 building_cabal=1 haskell2010=1 nip_absent=1 no_hs_main_absent=1
hide_all=1 optp_include=1 out_macro=1 outputdir_or_odir=1
mod=140 forbidden_absent=1 query_absent=1 rsp=1 n=215
```

All reviewed Haskell2010 probe clauses **match** the captured 215-token rsp class.

## Transform branch (FACT)

`phase=branch name=h2010_library_make order=4`

Not `identify_source_dirs` (order=6). Differs from 790000Z path trace on
`de900dd4` (probe absent → materialize_one `dest_root_not_writable`).

## Shadow (FACT)

`phase=shadow role=library_make_shadow branch=writable topo_h=8be8800b85359909 w_ok=1`

Writable `-outputdir`/`-odir` candidate selected under shadow-root path.

## Exit cause (FACT)

`OptPCaptureExc v1 err=other msg=shadow relative path escapes cwd`

Post-match failure in `-optP` rewrite after probe match + shadow selection.
Host package log still shows `OptPOutStableError` then reaches Preprocessing/
Building without `[1 of 140]` (same 4-line skeleton extended with capture).

## vs 830000Z falsified semantic wire (INFERENCE)

830000Z wired `a95fd399` without capture; host log hash `9bf3ccec…` (4 lines,
no probe trace). **INFERENCE:** 830000Z failure was not provably predicate
mismatch; 860000Z capture shows **probe match** with post-match shadow-relative
`-optP` escape. Semantic probe class is sufficient; rewrite path is not.

## vs 790000Z path trace (FACT)

| Item | 790000Z (de900dd4 + PATH_TRACE) | 860000Z (5a7469c9 + H2010_TRACE) |
|------|-----------------------------------|-----------------------------------|
| Probe | absent | **h2010_probe=1** |
| Branch | identify (inferred) | **h2010_library_make** |
| Rejection | materialize dest_root_not_writable | **shadow relative path escapes cwd** |

## Build path (FACT, 740000Z)

stage2 build Cabal-syntax 140/140 completed; zero OptP lines in build log.
Not probe evidence.

## Unknowns

- Exact `-optP` relative token tripping `shadow relative path escapes cwd`
- Whether shadow dest topology `topo_h=8be8800b85359909` matches prior traces
- Why v1 capture shows `n=40` before v2 `n=215` on same invocation

## Hygiene

Helper/nix/flake restored. No incomplete-out mutation.
