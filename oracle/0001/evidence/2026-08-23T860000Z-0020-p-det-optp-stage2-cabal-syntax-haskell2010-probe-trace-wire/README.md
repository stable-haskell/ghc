<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-H2010-PROBE-TRACE capture wire (860000Z)

850000Z MAY: wired `5a7469c9…` helper + capture drv; one supervised NEW-drv;
live restored post-capture.

| Item | Value |
|------|-------|
| Drv | `4238vijpdfmh8w421i1jk8ggg3a2cav1-ghc-jvm-native-oracle-9.14.drv` |
| Incomplete out | `q1ggqd1l8xz3pq7bwx16k08xzydbrg8j-ghc-jvm-native-oracle-9.14` |
| Wall | ~1768s |
| Nix exit | 1 (`Cabal-7125` at stage2 host Cabal-syntax) |

## ord=1 host capture (FACT)

| Field | Value |
|-------|-------|
| `h2010_probe` | **1** |
| `fail_clause` | **none** |
| `mod` / `n` / `rsp` | 140 / 215 / 1 |
| `phase=branch` | `h2010_library_make` order=4 |
| `phase=shadow` | `library_make_shadow` branch=writable `topo_h=8be8800b85359909` |
| `OptPCaptureExc` | `shadow relative path escapes cwd` |

**Not predicate mismatch.** Post-match `-optP` rewrite failure after probe match
and writable shadow-root selection.

Live restored: `de900dd4…` / `33b3e1f4…` / `da4f6fc3…`.
