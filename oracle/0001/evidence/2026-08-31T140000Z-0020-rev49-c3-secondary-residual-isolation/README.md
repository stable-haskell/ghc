<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3 secondary residual isolation (140000Z)

Bounded read-only isolation of secondary buckets from preserved outs
`hm27f8b1…` vs `1zczfqng…` after 130000Z ACCEPT-WITH-ERRATA review.

1. `stage2/build/build` `.hi` (iface 9084) via pinned GHC 9.8.4 show-iface census.
2. `stage2/src/.p-det-optp-out-stable` semantic-equal byte diffs: cmp/hex/mechanism tags.
3. All 357 non-`.hi` md5-differ files stratified by prefix/type/mechanism.

Corrects exclusive single-class interpretation via `prior-conclusion-correction.json`.
No build, retry, implementation, or fix naming. AC6 false. No push.
