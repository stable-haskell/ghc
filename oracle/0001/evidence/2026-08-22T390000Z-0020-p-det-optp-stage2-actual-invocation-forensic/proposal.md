<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-ACTUAL-CAPTURE — proposal (not wired)

## Problem (FACT)

rev 9 wired helper still yields bare `OptPOutStableError` on hp2ps/unlit
configure (`m75zq7di`). Forensic replay shows Cabal-like argv includes non-optP
tokens → `is_configure_optp_only_probe` false. Exact argv **unknown** with
shape/capture off.

## Hypothesis (falsifiable)

If live helper gains env-gated `OptPArgvCapture v1` on OptPOutStableError
(`GHC_JVM_OPTP_CAPTURE=1` only), one supervised native-ghc build will recover
trusted redacted configure argv shape for hp2ps/unlit without enabling
`ARGV_SHAPE_ON_ERROR` or semantic broaden.

Falsifier: capture line absent on hp2ps configure failure, or capture shows
synthetic 2-token shape (would implicate probe bug not Cabal).

## MAP (bounded)

1. Copy `proposed_optp_out_stable.py` (SHA `9446361e…`) over `nix/optp_out_stable.py` only.
2. Run **one** supervised build with `GHC_JVM_OPTP_CAPTURE=1` in builder env only.
3. Extract `OptPArgvCapture` from hp2ps/unlit package logs / aggregated log.
4. Unset capture env; **no semantic fix** until fresh proposal+MAY from captured shape.
5. No `--rebuild` of failed drv until post-capture semantic MAY succeeds.

## MUST NOT

- Broaden QUERY / configure probe from synthetic wrap-probe alone
- Leave `GHC_JVM_OPTP_CAPTURE=1` for AC6
- Set `ARGV_SHAPE_ON_ERROR=True`
- Edit wrap / `native-ghc.nix` except optional **documented** builder env injection in separate MAY
- `--rebuild`, E6/E7, Goal 0020 completion, oracle change, push

## Live diff summary

- `CAPTURE_PREFIX`, `capture_on_error_enabled()`, `argv_shape_line(..., prefix=)`
- `main()` prints `OptPArgvCapture v1` when `GHC_JVM_OPTP_CAPTURE=1` and OptPOutStableError
- Default off; no behavior change without env

## Tests

`tests/provenance/test_optp_stage2_actual_capture.py` — live fail-first; proposed
capture on cabal-like argv with env=1.
