<!-- SPDX-License-Identifier: Apache-2.0 -->
# 025500Z — Rev47 D5 Paths usage-hash adversarial review

Cleared-context read-only review of D5.
Not an oracle. Does not authorize a fix.

## Verdict

| Gate | Value |
|------|-------|
| D5 accepted | **true** |
| Inherited via usage/import hashes | **false** |
| Parallel Base/Types iface-hash drift | **true** |
| AC6 | false |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |

**Smallest next:** **D6** — read-only characterize Self-Recomp `src hash` when usages+source are identical; also Base/Types interface-hash-only drift. No recipe fix. Argv capture still review-gated.

## Independent checks

- Paths usage lists equal; usage hash == dep `ABI hash` field (observed)
- Base/Types: ABI+src equal; interface hash differs; depth-1 import drift = 0
- Paths: ABI+interface+src differ

## Evidence

- D5: `…/170000Z-…/deep-triage/diagnostics-d5/`
- Prior: `2026-08-26T024500Z-0020-rev47-d4-paths-log-lbi-adversarial-review`
