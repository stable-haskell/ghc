<!-- SPDX-License-Identifier: Apache-2.0 -->
# 024500Z — Rev47 D4 Paths log/LBI adversarial review

Cleared-context read-only review of D4 diagnostics.
Not an oracle. Does not authorize a fix.

## Verdict

| Gate | Value |
|------|-------|
| D4 accepted | **true** |
| Exact argv present | **false** (ABSENT) |
| LBI argv = exact argv | **false** (reconstruction only) |
| AC6 | false |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |
| Characterization sufficient for fix | **false** |

**Smallest next:** **D5** — read-only compare Paths_* show-iface usage/import hashes against dependency `.hi` drift (no rebuild). Compile-time argv capture remains review-gated and is **not** authorized here.

## Independent checks

- 0 `.rsp`/`.args` under Cabal / haddock-api stage2 host trees
- LBI argv byte-identical: Cabal 70, haddock-api 86
- `Paths_Cabal.o` / `Paths_haddock_api.o` sha256-equal; `.hi` differ
- 0 Cabal/haddock-api among 19 changed logs

## Evidence

- D4: `…/170000Z-…/deep-triage/diagnostics-d4/`
- Prior: `2026-08-26T023000Z-0020-rev47-d1-d3-diagnostics-adversarial-review`
