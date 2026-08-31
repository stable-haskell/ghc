# 251000Z — root-frontier characterization (simple-include mismatch)

Read-only on preserved `6i4sqadh` vs `s2cc547l`. Authorized by 250000Z mismatch review.

## Precision
Stage1 **.hi/.o/.a** equal; **88** stage1 non-hi differ (not “all stage1 equal”).

## Headline facts
- 88 non-hi: mostly cabal cache/config (63), plus 10 tool exes, 4 package-db, …
- Stage1 ghc differs only by Mach-O UUID + codesign; both embed baseline out-hash only.
- Earliest stage2 seed `Data/Array/Base.hi`: UsageFile/$out self-ref + Nix remap (deps equal).

No impl / Rule-14 / build / retry / AC6 / push.
