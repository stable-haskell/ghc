<!-- SPDX-License-Identifier: Apache-2.0 -->
# 032500Z — Rev47 D8 getFileHash path adversarial review

Cleared-context read-only review of D8.
Not an oracle. Does not authorize a fix.

## Verdict

| Gate | Value |
|------|-------|
| D8 accepted | **true** |
| getFileHash path (Cabal `--make` Paths_*) | Finder `ml_hs_file` (autogen), **before** preprocess |
| hscpp/hspp explains absent check src MD5s | **false** (ruled out) |
| AC6 | false |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |

**Smallest next:** **D9** — review-gated compile-time `ml_hs_file`+MD5 capture for Paths_*, and/or read-only Cabal post-iface rewrite call-graph. Still no recipe fix / retry / wire20.

## Pins

- GHC `2c2ebfa8a18a017f023d3681efc98e6731281abd`
- Cabal `01d053ac98e93b24f2f93234f0dbf185c63f1a88`

## Evidence

- D8: `…/170000Z-…/deep-triage/diagnostics-d8/`
- Prior: `2026-08-26T031500Z-0020-rev47-d7-src-hash-provenance-adversarial-review`
