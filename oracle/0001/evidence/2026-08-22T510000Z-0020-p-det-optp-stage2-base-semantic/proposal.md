<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE — semantic proposal (not wired)

## Problem (FACT)

500000Z capture on helper `40d54cf3` (MAKE wire partial success):

| Package | Result |
|---------|--------|
| hp2ps/unlit | Completed |
| base-4.22.0.0 | `OptPOutStableError` + `OptPArgvCapture err=missing-source` |

Captured shape: `modes=--make leftover=241 rsp=1 n=40 err=missing-source` with
`-fbuilding-cabal-package`, `-XNoImplicitPrelude`, module leftovers, **no**
`-no-hs-main`. Live `is_cabal_make_optp_probe` requires `-no-hs-main` (exe
class → `no-primary-source`); base falls through to `identify_source_dirs` →
`resolve_via_finder` → `missing-source`.

## Hypothesis (falsifiable)

Adding bounded `is_cabal_library_make_optp_probe` (+ cwd-only shadow branch for
`--make` + `-fbuilding-cabal-package` + `-XNoImplicitPrelude` + `$out` optP,
excluding `-no-hs-main`) transforms base capture-class argv without `-I.` and
without editing the reviewed exe MAKE predicate.

Falsifier: supervised first realization of new drv still fails base configure
with `OptPOutStableError` after wire.

## MAP (bounded; not wired; requires fresh 520000Z MAY)

1. Copy `proposed_optp_out_stable.py` (`8c4fb4f1…`) over `nix/optp_out_stable.py` only.
2. One supervised first realization of **new** drv (not `--rebuild fn83yaj` /
   `0c76rq9` / `vbnyvfq6`).
3. Capture env **off**; enablement **removed**.
4. No semantic broaden beyond captured library `--make` class tokens above.

## MUST NOT

- Edit `is_cabal_make_optp_probe` or apply hp2ps/unlit exe shape to base by
  dropping `-no-hs-main`
- Unconditional `--make` passthrough or QUERY broaden
- Leave capture enablement or `GHC_JVM_OPTP_CAPTURE=1` for AC6
- Set `ARGV_SHAPE_ON_ERROR True`
- Edit wrap / `native-ghc.nix`
- `--rebuild`, E6/E7, Goal completion, oracle change, push

## Live diff summary

- `is_cabal_library_make_optp_probe()` (~25 lines)
- `transform()` elif branch (cwd-only, same as configure/MAKE exe)
- Revision 11 docstring

## Tests

`tests/provenance/test_optp_stage2_base_semantic.py` — live fail-first on base
capture class; proposed transform OK; MAKE exe regression; negative/boundary
predicates.
