<!-- SPDX-License-Identifier: Apache-2.0 -->
# 023000Z — D1-D3 diagnostics adversarial review

Read-only review of **021500Z** permitted diagnostics D1–D3.

## Verdict

| Gate | Value |
|------|-------|
| D1-D3 accepted | **true** |
| D2 measurement resolved | **true** (84916 authoritative; 6804 rejected) |
| fix_permitted | **false** |
| retry / wire20 | **false** |
| AC6 | **false** |

**P0:** 1 · **P1:** 3

## D1 (ghc-9.8.4 re-parse)

- **1257/1257** recovered; **0** parse failures
- Merged **9558/9558** parse_ok (prior 9140 census unchanged)
- Merged primary: flags-fp **49.4%**, abi/src **41.0%**, iface-only **9.7%**

## D2 (bin/ghc) — measurement audit

| Source | outside bytes | Notes |
|--------|--------------:|-------|
| Deep census `classify_macho` | **84916** | Full file; authoritative |
| D2 initial `d2-summary.json` | 6804 | **Defect:** `max_regions=500` truncated scan |

Payload diffs dominate `__TEXT/__text` (60139) and `__DATA/__data` (10552). Masked payload still unequal.

## D3 (Paths_* trace)

- **FACT:** Paths_*.hs + cabal_macros.h byte-identical baseline vs check
- **FACT:** lib `.hi` ABI/interface/src differ; flags fingerprint equal
- **HYPOTHESIS:** compile-session state not captured by on-disk autogen files (open)

## Smallest falsifiable next step

**D4 (read-only):** Compare preserved stage2 build logs for Paths_Cabal / Paths_haddock_api compile argv and timestamps baseline vs check.
