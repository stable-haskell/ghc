<!-- SPDX-License-Identifier: Apache-2.0 -->
# attached -isrc include fix (120900Z)

Offline fix after 113200Z: 103000Z separate `-i` + path was wrong.

| Role | SHA-256 |
|------|---------|
| Base (103000Z / wire 7 helper) | `2208328d…` |
| Proposed / live | `8e49b028…` |

GHC 9.8.4 @rsp: separate `-i /abs/src` treats `/abs/src` as compile target;
attached `-i/abs/src` is include-path. See wire 7 `diagnosis.md`.
