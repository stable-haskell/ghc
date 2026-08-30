<!-- SPDX-License-Identifier: Apache-2.0 -->
# T1 implement — discovery wire (163000Z)

## Status

T1 normalize implemented. Cabal Option A and L1 untouched. No eeee for tools.
Unit tests 9/9 green. No heavy build. AC6 false. No push.

## Declared-out resolution

162500Z required drv-parse (literal out env is rewritten under `--check`).
Baking `finalAttrs.finalPackage.drvPath` into the builder **infinite-recurses**.
`overrideAttrs` embedding the pre-override `.drv` resolves the **wrong** out.

**Equivalent (implemented):** at normalize time, find the oracle `.drv` whose
`Derive(out)` equals live `$out` (first build) or whose Nix
`makeFallbackPath(drv, declared)` scratch equals `$out` (Darwin `--check`),
then parse that `.drv`. Optional `GHC_JVM_ORACLE_DRV` for unit tests.

L1 proof point: `make_fallback_scratch(crac99dk, 0rrzas9h) == hnaca7la` (unique).

## Files

- `nix/tool_paths_out_normalize.py` (new)
- `nix/optp_out_stable.py` (T1 hook; gated on ORACLE_DRV or `out`)
- `nix/cabal-e1-storedir-wrapper.py` (sibling copy)
- `nix/native-ghc.nix` (`GHC_JVM_TOOL_PATHS_NORMALIZE` export only)
- `tests/provenance/test_tool_paths_sticky_hi_162000Z.py`

## Next

Independent delta review of discovery-equivalent wire before Rule-14.
