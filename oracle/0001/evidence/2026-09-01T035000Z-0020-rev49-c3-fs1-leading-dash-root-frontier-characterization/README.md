<!-- SPDX-License-Identifier: Apache-2.0 -->
# 035000Z — leading-dash root-frontier characterization

Read-only under **034000Z** permission. Preserved outs only:

- baseline `/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14`
- check `/nix/store/r6za2zfbif1ig8ad73l9cy9dk6yljy5f-ghc-jvm-native-oracle-9.14`

## Arms
1. Exhaustive 88 stage1 non-`.hi`/`.o`/`.a` classification + content-cause tags
2. Stage1 host-ghc Mach-O UUID+codesign control
3. Det-src stage2 `.hi` seed vs propagation census (show-iface + UsageFile restore probe)
4. ghc-9.8.4 correction for build/build 9084 ifaces
5. Whole-tree `.hi` path-set comparison vs simple-include (5681 vs 5682)

## Key facts
- Stage1 non-hi classes: 63 cabal cache/config, 10 tool exe, 9 logs, 4 package-db, 2 setup exe
- Host ghc UUID+codesign-only; both outs embed baseline hash only
- Frontier 271; corrected seeds 233 / propagation 38; remap 199 (controls green)
- Minorities: 3 token-not-sole, 12 self-consistent (time), build/build 9084 equal-import 19
- `.hi` count −1 vs simple-include explained by 3-vs-4 exclusive Main.hi path-set delta

**No** build / Rule-14 / retry / fix / AC6 / push. See `conclusion.json`.
