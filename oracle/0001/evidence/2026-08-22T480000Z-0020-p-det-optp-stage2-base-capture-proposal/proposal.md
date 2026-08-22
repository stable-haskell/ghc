<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-BASE — capture enablement proposal (not wired)

## Problem (FACT)

First MAKE-wire realization (`470000Z`, drv `vbnyvfq6`, incomplete out
`0c76rq9`) **partial success**:

| Package | stage2 log | OptP |
|---------|------------|------|
| hp2ps-0.1 | configure → install **Completed** | no error |
| unlit-0.1 | configure → install **Completed** | no error |
| base-4.22.0.0 | Configuring → bare **`OptPOutStableError`** | **blocker** |

Capture env **off** → no `OptPArgvCapture` line for base. Actual argv for
base configure is **unknown**. `is_cabal_make_optp_probe` must **not** be
generalized (library configure class ≠ captured exe `--make` class).

## Hypothesis (falsifiable)

Re-applying the bounded enablement from `420000Z` (`proposed_native_ghc.nix`
`e9e2ad48…` + flake `native-ghc-capture` fragment only) on live helper
`40d54cf3…` exports `GHC_JVM_OPTP_CAPTURE=1` inside **one** supervised NEW-drv
`.#native-ghc-capture --offline` build, yielding `OptPArgvCapture v1` for
**base-4.22.0.0** configure failure.

Falsifier: capture build reaches base configure failure without
`OptPArgvCapture` in `base-4.22.0.0` package log.

## MAP (bounded; not wired; requires fresh 490000Z MAY)

1. Copy `420000Z` `proposed_native_ghc.nix` over `nix/native-ghc.nix` only.
2. Insert `420000Z` `proposed_flake_packages.fragment` (`.#native-ghc-capture` only).
3. One supervised NEW-drv `nix build .#native-ghc-capture --offline` (not
   `--rebuild vbnyvfq6` / `0c76rq9`).
4. Extract `OptPArgvCapture` from **base-4.22.0.0** package log only.
5. **Remove enablement** before any base semantic MAY or AC6.

## MUST NOT

- Broaden `is_cabal_make_optp_probe` or apply hp2ps/unlit `--make` shape to base
- Semantic fix for base without capture-derived proposal + separate MAY
- Leave capture enablement wired for AC6 / routine `.#native-ghc`
- `--rebuild` failed drvs (`vbnyvfq6`, `0c76rq9`, `hr4ymp0`, `m75zq7di`)
- Edit `nix/optp_out_stable.py` in this slice
- E6/E7, Goal completion, oracle change, push

## Prior authority

`430000Z` MAY authorized hp2ps/unlit capture; enablement **removed** after
`440000Z` extraction. That one-build authority is **consumed**. This slice
requires a **fresh** adversarial MAY before re-enabling.

## Tests

`tests/provenance/test_optp_stage2_base_capture_proposal.py` — live fail-first
(no enablement); preserved `0c76rq9` log facts; proposed enablement pins from
`420000Z`.
