# 255000Z — minority-root characterization (16 seeds)

Read-only on preserved `6i4sqadh` vs `s2cc547l`. Follows 254000Z permitted action.

## Headline

| item | value |
| --- | --- |
| minority seeds covered | 16/16 |
| true independent roots (usage-imports equal) | 5 |
| import propagation / mixed | 11 |
| all 16: equal `.hs` + equal `.o` | yes |
| `fix_surface_named` | false |

### Independent roots
- host `Data.Format` (no `$out` UsageFile token)
- host `Data.Time.Calendar.MonthDay` (no token)
- host `Data.Time.LocalTime.Internal.Foreign` (token + local ABI)
- haskeline `.../Posix/Encoder` (token + local ABI)
- build/build `MonthDay` (GHC 9.8.4 reader)

### Candidate fix surfaces (stated, not authorized)
1. **CANDIDATE_A** — iface ABI / declaration-fingerprint determinism over equal Core/.o
2. **CANDIDATE_B** — UsageFile `$out` path stabilization (token portion only)

Package-db / cabal / setup / non-host-ghc tools remain **open**. No impl/build/retry/Rule-14/AC6/push.
