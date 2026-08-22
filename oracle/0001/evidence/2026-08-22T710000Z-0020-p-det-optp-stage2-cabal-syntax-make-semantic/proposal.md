<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE — semantic proposal (not wired)

## Problem (FACT)

700000Z v2 capture on helper `50fc152f` (removed post-capture; live `de900dd4`):

| Package | Result |
|---------|--------|
| base-4.22.0.0 | Completed |
| Cabal-syntax-3.17.0.0 | `OptPOutStableError` + v2 capture at **Configuring library** |

```
OptPCaptureExc v1 err=other msg=source dir is not writable
OptPArgvCapture v2 modes=--make leftover=140 rsp=1 n=215 err=other
OptPRspCapture v1 leftover=140 n=215
```

Expanded argv (sanitized): `--make -fbuilding-cabal-package -O -outputdir/-odir
… -optP-include -optP<macros> … -package-id×14 -XHaskell2010 -XNoImplicitPrelude
<140×module> -Wall … -O0`. `setup-config` strings confirm both language
extensions. Module list SHA `782b4152…` (670000Z verified).

## Root cause (FACT)

Live `transform()` when `is_cabal_library_make_optp_probe` is true:

1. `source_dirs = [realpath(cwd)]` (cwd-only shadow).
2. `rewrite_optp_argv` → `materialize_one(macros, out, dest_root=cwd, roots)`.
3. **`materialize_one` lines 971–972:** `os.access(dest_root, os.W_OK)` →
   `OptPOutStableError("source dir is not writable")`.

**Not** `identify_source_dirs`, **not** `missing-source` (probe match proved by
`err=other` vs `missing-source` without `-XNoImplicitPrelude` per 670000Z replay).

Captured Cabal-syntax host configure runs with **read-only process cwd** (package
dist root) while `-outputdir`/`-odir` point at writable `build/` under `$out`
(stable-ghc-9.14 stage2 layout; macros at
`…/Cabal-syntax-3.17.0.0/build/autogen/cabal_macros.h`).

## Hypothesis (falsifiable)

Add `library_make_shadow_root(cwd, expanded, out, roots)`:

- Prefer cwd when writable and under roots (preserves base/510000Z behavior).
- Else first writable `-outputdir` or `-odir` directory under roots.
- Rewrite `-optP` path as `relpath(shadow_file, realpath(cwd))` (handles
  `build/.p-det-optp-out-stable/…` when cwd is parent package dir).

`is_cabal_library_make_optp_probe` predicate **unchanged** (still requires
`-XNoImplicitPrelude`; present in captured argv via setup-config).

Falsifier: supervised first realization of **new** drv still fails Cabal-syntax
host configure with `OptPOutStableError`; or readonly-cwd unit replay fails.

## MAP (bounded; not wired; requires fresh 720000Z MAY)

1. Copy `proposed_optp_out_stable.py` (`9fab9f39…`) over `nix/optp_out_stable.py` only.
2. One supervised first realization of **new** drv (not `--rebuild` incomplete outs).
3. Capture env **off**; enablement **removed**.
4. No edit to `is_cabal_make_optp_probe`, install `--abi-hash` probe, or pure-query
   passthrough.

## MUST NOT

- Wire before operator authorizes 720000Z MAY semantic slice
- Broaden library-make probe to unconditional `--make` or drop `-XNoImplicitPrelude`
- Edit wrap / `native-ghc.nix` / flake capture outputs
- Leave capture enablement or `GHC_JVM_OPTP_CAPTURE_V2=1`
- `--rebuild`, E6/E7, Goal completion, oracle/expected change, push

## Live diff summary (~45 lines)

- `expanded_flag_path()`, `library_make_shadow_root()`
- `rewrite_optp_argv(..., cwd=cwd)` uses `relpath` from process cwd
- `transform()` library-make branch calls `library_make_shadow_root`
- Revision 14 docstring

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_make_semantic.py` — live
fail-first readonly cwd; proposed 140-module + rsp; base regression; negative/
boundary/cleanup/concurrency.

## Cleanup / resources

- Post-wire: remove capture enablement if any; no `--rebuild` of `5qbzcn4a…` /
  `bql5hykw…` / prior incomplete outs.
- Shadow headers under `build/.p-det-optp-out-stable/` are shared/immutable;
  `cleanup_created` still unlinks only unique `ghc.*.rsp` (510000Z lifecycle).
- Supervised NEW-drv budget: 660000Z/700000Z class (~1900–2000s wall, offline).

## Unknowns

- Exact in-build process cwd path (redacted in capture); inferred package dist
  root from stable-ghc stage2 layout + readonly replay.
- Whether every post-base library `--make` configure shares identical cwd vs
  `-outputdir` writability split (probe unchanged; fallback is conservative).
