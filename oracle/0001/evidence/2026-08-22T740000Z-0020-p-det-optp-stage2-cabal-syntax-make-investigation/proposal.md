<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-MAKE — diagnostic combined capture (740000Z, not wired)

## Trigger (FACT)

`730000Z` wired semantic helper `9fab9f39…` falsified: stage2 host
`Cabal-syntax-3.17.0.0` still logs `OptPOutStableError` at configure and fails
exit 2. Stage2 **build** completed 140/140 with **no** OptP lines. Investigation
(`investigation-report.md`) proves build success is **not** wrapper-path proof
for `library_make_shadow_root`; host failure message / multi-invocation argv
remain **UNKNOWN** without capture.

## Hypothesis (falsifiable)

When `9fab9f39` semantic helper **and** v2 capture enablement run together in one
supervised `.#native-ghc-capture` NEW-drv, the stage2 **host** package log for
`Cabal-syntax-3.17.0.0` records **every** OptP failure with:

1. `OptPCaptureExc v1 err=<code> msg=<sanitized>`
2. `OptPArgvCapture v2` (256 tok / 4096 B redacted expanded argv)
3. `OptPRspCapture v1` when `rsp=1`

and enough ordering to classify configure vs build invocations and the final
exit-2 cause.

**Falsifier:** capture build reaches host Cabal-syntax failure with v2 env on but
zero v2 lines in the **host** package log, or fewer than one `OptPCaptureExc` when
`OptPOutStableError` is present.

## MAP (bounded; not wired; requires fresh `750000Z` MAY)

1. Copy `proposed_optp_out_stable.py` (`d55edb4a…`) over `nix/optp_out_stable.py`.
2. Apply `proposed_native_ghc_capture.fragment` (sets `GHC_JVM_OPTP_CAPTURE=1`
   and `GHC_JVM_OPTP_CAPTURE_V2=1` in capture drv only).
3. One supervised NEW-drv `.#native-ghc-capture --offline` (not `--rebuild`
   `d3402mv6…` / `5qbzcn4a…` / other incomplete outs).
4. Extract **all** OptP capture lines from stage2 **host** package logs (at
   minimum `Cabal-syntax-3.17.0.0`; retain any other host OptP lines seen).
5. Revert helper to live `de900dd4…` and remove capture enablement before any
   semantic MAY or AC6 work.

## MUST NOT

- Wire before operator authorizes `750000Z` MAY diagnostic slice
- Further semantic rule change without new verified capture
- Leave capture env on routine `.#native-ghc`
- `--rebuild` incomplete outs
- E6/E7, Goal completion, `oracle/expected/0001` change, push

## Live diff summary (proposed only)

- `proposed_optp_out_stable.py`: `9fab9f39` + v2 capture (`d55edb4a…`)
- `proposed_native_ghc_capture.fragment`: capture env export for capture drv

## Tests

`tests/provenance/test_optp_stage2_cabal_syntax_make_investigation.py` — pins
730000Z investigation facts; live fail-first (no v2 on live, no
`library_make_shadow_root`); proposed combined helper pins.

## Cleanup

Post-realization: restore `de900dd4…`, disable capture, preserve incomplete outs.
