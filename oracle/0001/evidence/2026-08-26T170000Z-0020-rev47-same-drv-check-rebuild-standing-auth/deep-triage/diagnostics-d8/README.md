<!-- SPDX-License-Identifier: Apache-2.0 -->
# D8 — Paths_* → getFileHash / ms_hs_hash source-trace

Goal 0020 active. Read-only. No oracle build. No recipe edit. No retry/wire20/commit.

Parent: `2026-08-26T031500Z-0020-rev47-d7-src-hash-provenance-adversarial-review` (D8 permitted).

Pins: GHC `2c2ebfa8…` (`vxm9dwf6…-source`); Cabal `01d053ac…` (`capwlpx…-source`).

Applies to **Paths_Cabal** and **Paths_haddock_api** (same Cabal autogen + GHC --make chain).

## Chain (FACT, cited)

```text
Cabal writeBuiltinAutogenFiles
  → generatePathsModule → rewriteFileLBS
  → <componentBuildDir>/autogen/Paths_<pkg>.hs

Cabal GHC --make
  → ghcOptInputModules includes Paths_*
  → ghcOptSourcePath: hsSourceDirs ++ odir ++ autogenComponentModulesDir ++ autogenPackageModulesDir

GHC Finder
  → findInstalledHomeModule searches -i paths for Paths_*.hs
  → ModLocation.ml_hs_file

GHC Downsweep summariseModuleWithSource
  → src_fn = ml_hs_file
  → hash = getFileHash(src_fn)   [or fingerprintStringBuffer if buffer Target]
  → then preprocess(src_fn) → ms_hspp_file / buffer
  → ms_hs_hash = hash   (NOT hspp path)

GHC Iface Make
  → mkSelfRecomp … (ms_hs_hash) → mi_sr_src_hash ("src hash")
```

Key citations (excerpts under `excerpts/`): Downsweep.hs:1395–1507; Pipeline.hs:135–194,714–747; Execute.hs:731–758; Make.hs:127; Fingerprint.hs:74–87; Cabal Build.hs:1166–1270; Internal.hs:528–535; Modules.hs:180–186.

## Which physical path does getFileHash see?

| Mode | Hashed path | Preprocessed path (`ms_hspp_file`) |
|------|-------------|--------------------------------------|
| Cabal `--make` (Paths_*) | Finder `ml_hs_file` (expected: component `…/build/autogen/Paths_*.hs` under `-i`) | Output of `preprocess` (may be Temporary session file if Cpp/Unlit/HsPp ran, or original if none) |
| One-shot `-c` | `basename <.> suff` from PipeEnv | `input_fn` after preprocess |

**No invented temp names.** Temp creation is only via GHC `newTempName` / `Temporary TFL_*` when a preprocessor phase runs or a buffer Target is materialised.

## Can hscpp/hspp explain a src hash absent after build?

**No (FACT).**

Both preserved Paths modules start with `{-# LANGUAGE CPP #-}`. CPP can rewrite the **parsed** source into a temp (`preprocessPipeline` → `T_Cpp` / `T_HsPp`). That temp is stored as `ms_hspp_file`.

But `ms_hs_hash` / `mi_sr_src_hash` is set from **`getFileHash` of the original Finder path** (or buffer fingerprint) **before** `getPreprocessedImports`. So a src hash that is not MD5 of the preserved `Paths_*.hs` cannot be attributed to “GHC hashed the hspp output instead.”

If the Finder path at hash time **was** the preserved file, src hash must equal that file’s MD5 (D6 formula). Check violates that (D6/D7); therefore either a different path/content was hashed, or content changed after hashing — not “hashed hspp.”

## Canonicalization / optP shadow (FACT)

Repo `nix/optp_out_stable.py` maps `$out` `-I` / outdir-family into `.p-det-optp-out-stable` and materializes autogen trees for **includes**. Measured: shadow `Paths_Cabal.hs` MD5 `eafa2c92…` = real autogen. Wrapper does not replace `getFileHash`’s semantics.

## Persisted evidence (no invented variants)

| Item | Observation |
|------|-------------|
| Check hi src vs preserved `.hs` | Cabal `569b96ae…` ≠ `eafa2c92…`; haddock `080a2e0c…` ≠ `f86ae541…` |
| D7 content hunt | Both check MD5s **ABSENT** from outs/pin/evidence |
| Check tree Paths_*.hs (165) | All embed **baseline** out `rrrvffhf…`; **0** `mbc1anad…` |
| Check lib Paths_*.hi | Also embed `rrrvffhf…` (6), 0 `mbc1anad…` |
| Exact compile argv | **ABSENT** (D4) |

## Inference (labeled)

Compile-time hashed bytes for check Paths_* are not the preserved post-build Paths_*.hs bytes. hscpp/hspp is ruled out as the hash input. Exact path/content at hash time remains uncaptured. **Not a recipe fix.**

## Gates

`fix_permitted` / `retry` / `wire20` / AC6: **false** pending fresh adversarial review.

## Artifacts

- `d8-summary.json`, `citations.json`, `excerpts/*.txt`
