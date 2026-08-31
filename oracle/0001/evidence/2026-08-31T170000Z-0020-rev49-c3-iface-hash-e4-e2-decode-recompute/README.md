<!-- SPDX-License-Identifier: Apache-2.0 -->
# E4/E2 decode/recompute — C3 host-shadow iface hash (170000Z)

Smallest falsifying read-only experiment after 160000Z errata acceptance.

## Method

One-off GHC 9.14 API probe (`one-off-probe/ProbeIfaceHashTuple.hs`) compiled
with oracle baseline `bin/ghc -package ghc` (not a Rule-14 build). For each of
the 50 deep-sample modules from 150000Z:

1. `readBinIface` baseline and check `.hi`
2. Recompute `computeFingerprint putNameLiterally (mi_mod_hash, mi_self_recomp_info, mi_deps)`
3. Compare arms; swap-test which arm moves the hash; dump UsageFile paths/hashes/labels

Preserved outs only. No implementation. No Rule-14. AC6 false. No push.
