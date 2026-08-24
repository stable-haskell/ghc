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

Aborted 2026-08-24T03:33:53Z: `stop_reason=timeout` at wall 14400.4s,
`log_bytes=57097`. Stage1 unix **configure** only; ord=1 **unevaluated**.
No-output 3600s did not fire (logs advancing). Nix child 46851 gone; no
capture processes remain. Recipe restored; incomplete outs preserved.

## Host starvation (INFERENCE)

Post-run process evidence (Cabal 20364 waiting ~2h31m on clang conftest;
load ≈167 / 125 runnable / 0% idle; ≥86 unrelated `zw3rk/vnc` burners)
classifies this wall as **host-starvation contaminated** — not an intrinsic
four-hour native-GHC requirement. See `host-starvation.md`. No retry. Burners
not killed without operator authorization.

