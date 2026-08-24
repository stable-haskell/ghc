<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 capture resume (043100Z)

Operator authorized from `review-246` on `489eece`. One supervised resume of
`.#native-ghc-capture-cabal-syntax-h2010` with **no_output=3600s**,
**wall=14400s**. Resume `fs0w5p55…` / `pxnbg7z82…`; helper `594d9b63…`;
no `--rebuild`.

**Prior evidence (read-only):** `107000Z`, `110000Z`.

**Falsifier:** stage2-host Cabal-syntax ord=1 emits `OptPShadowRelTrace` with
`site=` and `gate=` plus argv/rsp hashes.

## Outcome (FACT)

Aborted 2026-08-24T03:33:53Z: `stop_reason=timeout` at wall 14400s.
Stage1 unix **configure** only; ord=1 **unevaluated**. No-output 3600s did not
fire (logs advancing). Child reaped; recipe restored; incomplete outs preserved.

