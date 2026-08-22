<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH — semantic proposal (not wired)

## Problem (FACT)

600000Z capture on helper `8c4fb4f1` (library `--make` wire partial success):

| Package | Result |
|---------|--------|
| hp2ps / unlit | Completed |
| base-4.22.0.0 | 241/241 modules compiled; **Installing library** → `OptPArgvCapture err=missing-source` |

Captured shape: `modes=--abi-hash leftover=236 rsp=0 n=40 err=missing-source` with
`-fbuilding-cabal-package`, `-O`, `-outputdir`; nix-build.log truncated tail shows
`-XHaskell2010 -XNoImplicitPrelude <mod>`; **no** `--make`, **no** `-no-hs-main`.

Distinct from fn83yaj configure (`modes=--make leftover=241 rsp=1`).

Live `is_cabal_library_make_optp_probe` requires `--make`; pure
`is_pure_query_passthrough` is false when module leftovers exist →
`identify_source_dirs` → `resolve_via_finder` → `missing-source`.

## Hypothesis (falsifiable)

Adding bounded `is_cabal_library_abi_hash_install_optp_probe` (+ cwd-only shadow
for `--abi-hash` + `-fbuilding-cabal-package` + `-XNoImplicitPrelude` + `$out`
optP, excluding `--make` and `-no-hs-main`) transforms base install capture-class
argv without `-I.` and without editing existing MAKE probes or pure-query passthrough.

Falsifier: supervised first realization after wire still fails base install with
`OptPOutStableError` at the same site.

## MAP (bounded; not wired; requires fresh 620000Z MAY)

1. Copy `proposed_optp_out_stable.py` over `nix/optp_out_stable.py` only.
2. One supervised first realization of **new** drv (not `--rebuild` incomplete outs).
3. Capture env **off**; enablement **removed**.
4. No semantic broaden beyond captured install `--abi-hash` class tokens above.

## MUST NOT

- Edit `is_cabal_make_optp_probe`, `is_cabal_library_make_optp_probe`, or broaden
  pure `--abi-hash` leftover=0 passthrough
- Unconditional `--abi-hash` passthrough when module leftovers exist
- Leave capture enablement or `GHC_JVM_OPTP_CAPTURE=1` for AC6
- Set `ARGV_SHAPE_ON_ERROR True`
- Edit wrap / `native-ghc.nix`
- `--rebuild`, E6/E7, Goal completion, oracle change, push

## Live diff summary

- `is_cabal_library_abi_hash_install_optp_probe()` (~30 lines)
- `transform()` elif branch (cwd-only, same as library `--make`)
- Revision 12 docstring

## Tests

`tests/provenance/test_optp_stage2_base_install_abi_hash_semantic.py` — live
fail-first on install capture class; proposed transform OK; pure abi-hash
passthrough regression; negative/boundary predicates.
