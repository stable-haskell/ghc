<!-- SPDX-License-Identifier: Apache-2.0 -->
# 030500Z — Rev47 D6 src-hash characterization adversarial review

Cleared-context read-only review of D6.
Not an oracle. Does not authorize a fix.

## Verdict

| Gate | Value |
|------|-------|
| D6 accepted | **true** |
| `src hash` = MD5(source) per pin | **true** |
| Check Paths src hash vs preserved `.hs` | **mismatch** |
| AC6 | false |
| `fix_permitted` | **false** |
| `retry_permitted` | **false** |
| `wire20_permitted` | **false** |

**Smallest next:** **D7** — find content whose MD5 equals check Paths src hashes, or prove absent from preserved outs.

## Pin

`2c2ebfa8a18a017f023d3681efc98e6731281abd` / `sha256-5MP5oafzXiOcz29nwPvVCIlMdffL8Py5a3kNjZNddFI=`

## Evidence

- D6: `…/170000Z-…/deep-triage/diagnostics-d6/`
- Prior: `2026-08-26T025500Z-0020-rev47-d5-paths-usage-hash-adversarial-review`
