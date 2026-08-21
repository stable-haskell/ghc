<!-- SPDX-License-Identifier: Apache-2.0 -->
# DX1 P-DIAG-STAGE2-FWRITE (not executed)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. This file is a **diagnostic
proposal**. It does **not** edit `nix/native-ghc.nix` or the live
wrapper. It does **not** start a compiler build. It is **not** E6
or E7. It is **not** an AC6 fix.

## Name

**DX1 P-DIAG-STAGE2-FWRITE** — store `IfaceDynFlags` in stage2 host
`.hi` files by prepending `-fwrite-if-self-recomp-flags` on the
existing E4 host-GHC wrap only.

Do **not** reuse forbidden live-recipe names E6 / E7.

## Hypothesis

E5 Dummy and ordinary `.hi` pairs differ in `mi_sr_flag_hash` because
some `IfaceDynFlags` member differs **in situ** (Cabal argv / hashed
DynFlags under E1–E5). Stage1 binary identity and `opt_P_signature`
are already **falsified** under equal argv (orig vs repaired-copy
Dummy/Empty: all members equal, `opt_P` fingerprint0).

If two realizations of the **same new DX1 drv** compile stage2 Haskell
with E1–E5 unchanged and host GHC 9.14 wrap also prepending
`-fwrite-if-self-recomp-flags`, then corresponding Dummy and ordinary
`.hi` files will contain stored `IfaceDynFlags`. The first differing
member (or all-equal) names the remaining hashed input.

`Opt_WriteSelfRecompFlags` is not in `codeGenFlags`; fwrite stores
detail and must not be treated as changing the flags fingerprint.
Diagnosis does **not** claim AC6 of drv `0qpldayc` or of the new drv.

## Smallest mapping (authorized wiring if review says MAY)

Keep E1 storedir, E2 builddir, E3 C filemap, E4 host farm,
E5 `THREADS=1` / `enableParallelBuilding = false`.

Change **only** `wrapper_script` in `nix/cabal-e1-storedir-wrapper.py`:

```text
exec "<real-stage1-ghc>" -fobject-determinism -fwrite-if-self-recomp-flags "$@"
```

Exact live diff is `proposed_live_wiring.diff`. Helper
`proposed_wrapper_script.py` is that function only.

Do **not** pass `--ghc-options -fwrite-if-self-recomp-flags`.
CLI `--ghc-options` reaches `build:` packages compiled by GHC 9.8.4.

Do **not** add a live `strip_fwrite` in `plan_host_farm`. Smallest
mapping never puts fwrite on the CLI. A leak must fail closed with
`ghc-9.8.4: unrecognised flag` (expected observation / falsifier).

`--with-build-compiler` stays bootstrap 9.8.4. Wrap is never that
binary (`is_stage1_ghc14_given` is false for `ghc-9.8.4`).

This produces a **new drv** (wrap NAR changes). Two realizations of
**that** drv. AC6 of `0qpldayc` remains failed and is not re-run.

## Proof fwrite cannot reach build GHC 9.8.4

| Gate | Evidence |
|---|---|
| 9.8.4 compile rejects the flag | `probes/ghc984-compile.json` rc 1; stderr `ghc-9.8.4: unrecognised flag: -fwrite-if-self-recomp-flags`. FACT: `--version`/`--info` with the flag can still rc 0; **compile** (`-c` / `--make` / `-e`) rc 1. Cabal compile is `-c`/`--make`. |
| 9.8.4 `--show-options` omits the flag | probe in `measurements.json` |
| Stage1/stage2 GHC 9.14 lists the flag | `ghc914-fwrite.options.txt`; orig `llniv2pm` stage1 and `$out/bin/ghc` |
| Wrap never targets 9.8.4 | `is_stage1_ghc14_given`: false if `ghc-9.8.4` in path; `materialize_host_farm` only after that predicate |
| Live farm does not inject fwrite | live `apply_host_farm` on stage1/stage2 argv does not add the flag |
| Authorized injection is wrap exec only | never CLI `--ghc-options` |

## Protected paths

- Goal 0001 criteria, `oracle/0001/contract.json`, `oracle/expected/`
- E6 (`-ghcversion-file` rewrite) and E7 (`-no_uuid`) stay forbidden
- Do not post-process `$out`, strip, UUID-normalize, or alter `.hi`
- Do not patch the GHC Makefile
- Pin `stable-ghc-9.14` @ `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- Preserve failed drvs `7kfih24k`, `wbjzpip6`, `r92vgm4a`/`rxsnqlz7`,
  `0qpldayc`/`llniv2pm`/`9zx9g6p3`
- Do not execute E5 check compiler `9zx9g6p3…/bin/ghc`

## Expected observations (diagnosis)

| Observation | Meaning |
|---|---|
| Both realizations store IfaceDynFlags (`no detailed info` absent) | fwrite reached host 9.14 |
| Dummy + ordinary pairs (`ghc-bignum` Dummy, `ghc-prim` Dummy, `Data.Maybe`, `Id`, `Paths_Cabal`) | shared root vs one-off |
| First differing IfaceDynFlags member | named hashed input |
| All members equal, flags hash still differs | ppr/decoder gap; do not invent a member |
| Flags hashes become equal | unexpected (fwrite not in `codeGenFlags`); stop and record |
| 9.8.4 `unrecognised flag` in the Nix log | mapping leaked; fail closed |
| AC6 of the DX1 drv still fails | in scope; DX1 is not an AC6 fix |
| AC6 of `0qpldayc` still failed | unchanged |

Do **not** normalize or alter outputs. Decode field-by-field from
raw `--show-iface` text. Reader: known-good first-realization
compiler (`$out/bin/ghc` or its stage1), never E5 `COPY/bin/ghc`.

IfaceDynFlags members to compare (constructor order):

- `ifaceMainIs` (`main-is`)
- `ifaceSafeMode` (`safe-mode`)
- `ifaceLang` (`lang`)
- `ifaceExts` (`exts`)
- `ifaceCppOptions` (`cpp-options` includes / opts / signature)
- `ifaceJsOptions` (`js-options`)
- `ifaceCmmOptions` (`cmm-options`)
- `ifacePaths` (`paths`, hashed `hcSuf`)
- `ifaceProf` (`prof`)
- `ifaceTicky` (`ticky`)
- `ifaceCodeGen` (`codegen`, from `codeGenFlags`)
- `ifaceFatIface` (`fat-iface`)
- `ifaceDebugLevel` (`debug-level`)
- `ifaceCallerCCFilters` (`caller-cc-filters`)

Hashed by `fingerprintDynFlags`: includes (`flattenIncludes` after
clearing quote-implicit), `picPOpts`, `opt_P_signature` /
`opt_JSP_signature` / `opt_CmmP_signature`, `hcSuf`, `codeGenFlags`,
`debugLevel`, plus the other constructor fields above.

## Realizations and budget

Same supervision as E5 (one heavy job, network disabled). Scripts
`supervise_nix_build.py` and `supervise_nix_rebuild.py` refuse to
run unless this directory contains file `AUTHORIZED` (absent now;
governor writes it **only** after isolated review says MAY proceed).

```text
nix build .#native-ghc -L --max-jobs 1 --cores 4 --offline --out-link .cache/native-ghc-dx1
nix build .#native-ghc --rebuild -L --max-jobs 1 --cores 4 --offline
```

`--rebuild` is the Nix 3 form of a second realization of the same
drv (classic `nix-build --check`; E5 used `--rebuild`). Wall cap
**14400 s per realization**. No-output cap **1200 s**. `THREADS=1`.
`--max-jobs 1 --cores 4 --offline`.

Preserve representative `.hi` from the first `$out` **before** the
`--rebuild`. If Nix reports a check output (invalid store path),
copy that tree to `.cache/forensics/` and keep matching `.hi` pairs.
Do not GC `llniv2pm` / `9zx9g6p3`.

## Non-goals

- No Goal 0020 completion
- No `oracle/expected/0001/`
- No E6/E7
- No treating wrap identity or fwrite presence as AC6
- No codesign in Nix
- No expected-oracle edit
- No push

## Authorization gate

`make check` stays green (`native-ghc-recipe` is **not** in `check`).
`make native-ghc-recipe` is **red** on
`test_contract_live_wrapper_script_prepends_fwrite` until DX1 is
wired after review says MAY proceed.

Reviewer questions:

- **Q1:** Is wrap-only fwrite the smallest mapping that cannot reach
  build GHC 9.8.4, with compile-mode reject proven?
- **Q2:** Are E1–E5, E6/E7, AC6 of `0qpldayc`, Goal 0001, and
  `oracle/expected/` protected?
- **Q3:** Are failing-first / guard tests correct (recipe still E5;
  contract red; 9.8.4 compile reject; pin `2c2ebfa8`)?
- **Q4:** MAY the governor wire `wrapper_script` only, write
  `AUTHORIZED`, and run two supervised realizations of the new drv?
- **Q5:** MUST NOT complete Goal 0020 / unblock 0001 / start E6/E7.

If any critical/high finding opposes the mapping, **MUST NOT** run.
If review forbids wiring, invert the contract test to assert fwrite
stays **out** of the live wrap.
