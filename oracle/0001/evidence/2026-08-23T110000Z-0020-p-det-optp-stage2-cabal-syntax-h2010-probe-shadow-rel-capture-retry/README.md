<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture retry (110000Z)

Authorized from `1cfd283`. One supervised NEW-drv
`.#native-ghc-capture-cabal-syntax-h2010` using repaired `supervise_nix_build.py`
(109000Z `agent_supervisor` path).

**Prior evidence (read-only):** `107000Z` attempt-1 abort; broken script
`supervise_nix_build.attempt1-broken.py` and raw logs unchanged.

**Resume:** `fs0w5p55…` (capture drv), `pxnbg7z82…` (semantic wire). No `--rebuild`.

**Falsifier:** stage2-host Cabal-syntax ord=1 emits `OptPShadowRelTrace` with
`site=` and `gate=`.

## Outcome (FACT)

Aborted at 2026-08-23T17:28:47Z: `stop_reason=no-output` after 12148s wall.
Stage1 `unix-2.8.8.0` only; ord=1 **unevaluated**. Supervisor reaped child;
no orphans. See `diagnosis.md`, `measurements.json`, `orphan-cleanup.md`.
