<!-- SPDX-License-Identifier: Apache-2.0 -->
# Package-only replay attempt — not achieved

Attempted 2026-08-25T161600Z against incomplete out
`794y7zb9ichcbkn6q39kadzp8m2p5sm6-ghc-jvm-native-oracle-9.14`.

## Intent

High-verbosity Cabal/Setup replay of preserved `host:hsc2hs` only, to surface
`GHC response file arguments:` from
`Distribution.Simple.Program.GHC.runGHCWithResponseFile` (`infoNoWrap`).
No full `native-ghc` build.

## What was available

| Asset | Status |
|-------|--------|
| Incomplete out package dir | Present (nixbld-owned) |
| Registered source `/nix/store/6qyyjmkl…-source` | Present |
| Stage1 host `ghc` in incomplete out | Present (Mach-O) |
| Stage2 `cabal` in incomplete out | **Absent** |
| Host store `cabal-install-3.17.0.1` | Present |

## Blockers

1. `rsync` of the package tree into a writable evidence workspace failed with
   `Permission denied` on nested `.p-det-optp-out-stable/.../cabal_macros.h`
   paths under the nixbld-owned incomplete out.
2. Even with a partial copy, `setup-config` embeds absolute production store
   paths and expects the full stage2 cabal project / store layout; a lone
   `cabal build exe:hsc2hs --builddir=…` from the source tarball is not a
   faithful preserved replay.

## Conclusion

Package-only preserved replay is **not currently achievable** from the
incomplete out alone without either privileged/store-aware copy tooling or a
larger rebuild. Fallback per review: opt-in **hsc2hs-only** diagnostic capture
listing the fields in `README.md` / `decision.json`.
