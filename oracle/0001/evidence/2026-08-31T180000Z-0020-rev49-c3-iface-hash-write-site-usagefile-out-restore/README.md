<!-- SPDX-License-Identifier: Apache-2.0 -->
# Write-site provenance — UsageFile `$out` restore (180000Z)

Coordinator-scoped **read-only** probe after 170000Z. Tests the smallest concrete
hypothesis that check stored `mi_iface_hash` was computed against UsageFile paths
under the check realization `$out`, then host-shadow stabilization left written
paths at the baseline `$out` without recomputing the hash.

## Method

1. Search for a pre-stabilization/raw sibling `.hi` whose stored or recomputed
   hash equals check stored `mi_iface_hash` while UsageFiles still cite check `$out`.
2. When no such sibling survives, decode check/baseline ModIfaces with GHC 9.14
   API (`one-off-probe/ProbeWriteSiteUsageOutRestore.hs`) and recompute
   `computeFingerprint putNameLiterally (mi_mod_hash, mi_self_recomp_info, mi_deps)`
   after substituting **only** the baseline store-hash token → check store-hash
   token inside `UsageFile` path FastStrings on the check iface.
3. Positive/negative controls (exact full hashes):
   - baseline as-is recompute == baseline stored
   - check as-is recompute == baseline stored ≠ check stored
   - check restore-check-`$out` recompute == check stored
   - negative token subst ≠ check stored
   - identity subst equals as-is

Preserved outs only. No implementation. No Rule-14. AC6 false. No push.

## Population

Same 50 deep-sample det-src host-shadow `.hi` as 170000Z / 150000Z.

## Store pins

- baseline: `/nix/store/hm27f8b1gcd3ssbbxmrxyr649ypbh4qx-ghc-jvm-native-oracle-9.14`
- check: `/nix/store/1zczfqngn460k3s9kbssj6308znhnlhd-ghc-jvm-native-oracle-9.14`
- drv: `/nix/store/r85x55a0w4f1gi8w5rhrz05yj0ggsrj5-ghc-jvm-native-oracle-9.14.drv`
