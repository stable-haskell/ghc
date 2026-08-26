<!-- SPDX-License-Identifier: Apache-2.0 -->
# 031500Z — Rev47 D7 src-hash provenance adversarial review

Cleared-context read-only review of D7.
Not an oracle. Does not authorize a fix.

## Verdict

| Gate | Value |
|------|-------|
| D7 accepted | **true** |
| Check Paths src MD5s in preserved trees | **ABSENT** (0 matches) |
| Negative control Paths_*.hs MD5s found | **true** |
| AC6 | false |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |

**Smallest next:** **D8** — read-only driver-source analysis of which path `getFileHash` would see for Paths_* (no invented temps); optionally later review-gated compile-time path capture. Still no recipe fix / retry / wire20.

## Scope verified

| Tree | Files hashed | Target matches |
|------|--------------|----------------|
| baseline_out | 23474 | 0 |
| check_out | 23474 | 0 |
| check_preserved_copy | 23474 | 0 |
| ghc_src_pin `2c2ebfa8…` | 25544 | 0 |
| evidence_170000Z | 163 | 0 |

Symlinks not followed. No fabricated variants.

## Evidence

- D7: `…/170000Z-…/deep-triage/diagnostics-d7/`
- Prior: `2026-08-26T030500Z-0020-rev47-d6-src-hash-characterization-adversarial-review`
