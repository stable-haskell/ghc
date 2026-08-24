<!-- SPDX-License-Identifier: Apache-2.0 -->
# H2010 clean-host preflight capture retry (044400Z)

One supervised resume from HEAD `9cec6e0` after operator clean-host preflight.
Caps: **no_output=3600s**, **wall=14400s**. Resume `fs0w5p55…` / `pxnbg7z82…`;
helper `594d9b63…`; no `--rebuild`.

**Prior evidence (read-only):** `107000Z`, `110000Z`, `043100Z`.

**Falsifier:** stage2-host Cabal-syntax ord=1 emits `OptPShadowRelTrace` with
`site=` and `gate=` plus argv/rsp hashes.

See `preflight.md` — host is **not claimed fully idle**.

## Outcome (FACT)

Failed 2026-08-24T05:23:12Z: nix exit **1**, wall **2310.4s**, log_bytes=231828
(`stop=null`). Stage2 `host:Cabal-syntax` build failed exit 2; ord=1
**evaluated, not met** (`rel_has_store_hash` / `shadow relative path escapes cwd`).
Forensic: `stage2-cabal-syntax-diagnostic.md`. Recipe restored; outs preserved. No retry.
