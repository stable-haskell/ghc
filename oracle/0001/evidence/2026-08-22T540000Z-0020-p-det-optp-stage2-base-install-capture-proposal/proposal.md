<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE-INSTALL — capture enablement proposal (not wired)

## Problem (FACT)

Base semantic wire (`530000Z`, incomplete out `pgcg3a3n`) **partial success**:
hp2ps/unlit Completed; base compiled all modules then failed at **install**
with bare `OptPOutStableError`. Capture env **off** → no `OptPArgvCapture` for
the failing install invocation.

## Hypothesis (falsifiable)

Re-applying bounded enablement from `420000Z` (`proposed_native_ghc.nix`
`e9e2ad48…` + flake `native-ghc-capture` fragment) on live helper `8c4fb4f1…`
exports `GHC_JVM_OPTP_CAPTURE=1` inside **one** supervised NEW-drv
`.#native-ghc-capture --offline` build, yielding `OptPArgvCapture v1` for
**base-4.22.0.0 install-step** failure.

Falsifier: capture build reaches base install failure without `OptPArgvCapture`
in `base-4.22.0.0` package log.

## MAP (bounded; not wired; requires fresh 550000Z MAY **and** annotated
`review-196` before wire)

1. Copy `proposed_native_ghc.nix` over `nix/native-ghc.nix` only.
2. Insert `proposed_flake_packages.fragment` (`.#native-ghc-capture` only).
3. Remove enablement per `flake_enablement_removal.md` (no stray `};`).
4. One supervised NEW-drv `nix build .#native-ghc-capture --offline` (not
   `--rebuild i9337bf…` / `pgcg3a3n`).
5. Extract `OptPArgvCapture` from **base-4.22.0.0** log at install failure.
6. **Remove enablement** before any install semantic MAY or AC6.

## MUST NOT

- Wire before annotated `review-196` (45-commit reservation freezes wiring)
- Semantic guess or broadening of `is_cabal_library_make_optp_probe` /
  `is_cabal_make_optp_probe` without install capture + separate MAY
- Leave capture enablement for AC6 / routine `.#native-ghc`
- `--rebuild` failed drvs (`i9337bf…`, `pgcg3a3n`, `fn83yaj`, `0c76rq9`)
- Edit `nix/optp_out_stable.py` in this slice
- E6/E7, Goal completion, oracle change, push

## Flake removal regression

`flake_after_enablement_removal.nix` is golden post-removal flake (matches live).
Tests verify fragment insert/remove round-trips to golden and `nix flake metadata`
succeeds.

## Tests

`tests/provenance/test_optp_stage2_base_install_capture_proposal.py` — live
fail-first; pgcg3a3n install facts; enablement pins; flake eval guard.
