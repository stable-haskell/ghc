<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-MAKE — semantic proposal (not wired)

## Problem (FACT)

Captured actual argv (`440000Z`) is Cabal `--make -no-hs-main` with rsp=1 and
$out `-optP` macros. Live helper raises `no-primary-source` via
`identify_source_dirs` because configure-time argv has no resolvable bare
sources (see `root-cause-trace.md`). rev 9 `is_configure_optp_only_probe` does
not apply.

## Hypothesis (falsifiable)

Adding bounded `is_cabal_make_optp_probe` (+ cwd-only shadow branch for
`--make` + `-no-hs-main` + `$out` optP macros) transforms hp2ps/unlit
capture-class argv without `-I.` and without QUERY broaden.

Falsifier: supervised first realization of new drv still fails hp2ps/unlit
configure with `OptPOutStableError` after wire.

## MAP (bounded; not wired)

1. Copy `proposed_optp_out_stable.py` (`40d54cf3…`) over `nix/optp_out_stable.py` only.
2. One supervised first realization of **new** drv (not `--rebuild zw70mjmv` / `dr14aggp`).
3. Capture env **off** (`GHC_JVM_OPTP_CAPTURE` unset; enablement removed).
4. No semantic broaden beyond `--make`/`-no-hs-main`/`$out` optP class.

## MUST NOT

- Broaden from falsified optP-only synthetic probe alone
- Broaden `QUERY_PASSTHROUGH_TOKENS`
- Leave capture enablement or `GHC_JVM_OPTP_CAPTURE=1` for AC6
- Set `ARGV_SHAPE_ON_ERROR True`
- Edit wrap / `native-ghc.nix`
- `--rebuild`, E6/E7, Goal completion, oracle change, push

## Live diff summary

- `is_cabal_make_optp_probe()` (~20 lines)
- `transform()` elif branch (cwd-only, same as configure probe)
- Revision 10 docstring

## Tests

`tests/provenance/test_optp_stage2_make_semantic.py` — live fail-first on
capture-shaped hp2ps/unlit; proposed transform OK; configure optP-only
regression; negatives.
