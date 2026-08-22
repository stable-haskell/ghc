<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX capture v2 proposal (680000Z, not wired)

## Problem (FACT)

670000Z forensic: reconstruction **incomplete**. v1 `OptPArgvCapture` truncates
at 40 tokens / 768 B; rsp contents and exact `OptPOutStableError` message not
retained. `err=other` maps to many helper messages; in-build text unknown.

## Hypothesis (falsifiable)

When `GHC_JVM_OPTP_CAPTURE=1` **and** `GHC_JVM_OPTP_CAPTURE_V2=1` inside one
supervised NEW-drv `.#native-ghc-capture` build (helper `50fc152f…` proposed),
package log at Cabal-syntax failure exports:

1. `OptPCaptureExc v1 err=<code> msg=<sanitized>`
2. `OptPArgvCapture v2` (4096 B / 256 tok redacted expanded argv)
3. `OptPRspCapture v1` (redacted rsp expansion) when `rsp=1`

Falsifier: capture build reaches Cabal-syntax failure with v2 env on but zero
`OptPCaptureExc` / `OptPArgvCapture v2` lines in package log.

## MAP (bounded; not wired; requires fresh 690000Z MAY)

1. Copy `proposed_optp_out_stable.py` over `nix/optp_out_stable.py` only.
2. Copy `proposed_native_ghc_v2.fragment` into capture enablement block (adds
   `GHC_JVM_OPTP_CAPTURE_V2=1` beside existing `GHC_JVM_OPTP_CAPTURE=1`).
3. One supervised NEW-drv `.#native-ghc-capture --offline` (not `--rebuild
   bql5hykw`).
4. Extract v2 capture lines from **host** `Cabal-syntax-3.17.0.0` package log.
5. Remove enablement + revert helper before any semantic MAY.

## MUST NOT

- Wire before 690000Z MAY
- Cabal-syntax semantic rule without verified v2 capture
- Leave v2 capture env for AC6 / routine `.#native-ghc`
- `--rebuild` incomplete outs
- E6/E7, Goal completion, oracle/expected change, push

## Live diff summary (proposed helper only)

- `capture_v2_enabled()`, `exc_capture_line()`, `rsp_capture_line()`
- v2 lines gated on `GHC_JVM_OPTP_CAPTURE_V2=1` (requires v1 capture env)
- v1 capture unchanged when v2 off

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_capture_v2_proposal.py`
