# 253000Z — stage2 det-src seed census / propagation map

Read-only characterization on preserved outs only:

- baseline: `/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14`
- check: `/nix/store/s2cc547lzcy2l2i475s6zh375jnv7bh1-ghc-jvm-native-oracle-9.14`

Frontier: MD5-differing `.hi` under `stage2/src/**/.p-det-optp-out-stable/**/build/**`.

## Corrected headline

| metric | value |
| --- | --- |
| frontier differing `.hi` | 271 |
| equal-import seeds (corrected) | 215 |
| propagation (corrected) | 56 |
| pure UsageFile `$out` + Nix remap | 199 |
| UsageFile token present but not sole differing input | 3 |
| host `time-1.15` self-consistent / no `$out` UsageFile token | 12 |
| build/build 9084 ABI seed (no out token) | 1 |
| build/build 9084 reclassified as propagation | 23 |

**FACT:** not all independent seeds are the pure UsageFile `$out` self-ref + Nix scratch→canonical remap class.

**Permission posture:** no implementation, build, retry, Rule-14, fix, AC6, or push from this package. 252000Z errata preserved. Package-db / cabal / setup channels remain open.

Probe Mach-O / `.o` / `.hi` are not committed; only `ProbeWriteSiteUsageOutRestore.hs` + `compile.log`.
