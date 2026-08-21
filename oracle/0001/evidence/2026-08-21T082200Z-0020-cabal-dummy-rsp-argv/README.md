<!-- SPDX-License-Identifier: Apache-2.0 -->
# Cabal Dummy `@rsp` argv reconstruction

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe **not** edited.
No native-ghc derivation build. Check compiler **not** executed.
E6/E7 **not** started.

## Result

No live-recipe proposal. Two clean offline Cabal Dummy builds with
identical `--builddir`/`--store-dir` and different source/tmp roots
produced equal Dummy flags hashes. Changing `--builddir` changed
hashed `-I`/`-outputdir` and the flags hashes. E5 trees contain
**zero** leftover response files.

## Method

Temp fail-closed `ghc` wrapper (`ghc_argv_wrap.py`) plus a probe-only
Darwin `ar` expander (`ar_rsp_wrap.py`; BSD `ar` rejected Cabal
`@rsp`). Wrapper copies/expands `@ghc.rsp`, injects
`-fwrite-if-self-recomp-flags` on compile invocations only, rejects
secret-like argv/env, execs `llniv2pm/bin/ghc`.

Packages are copies of pinned GHC 9.14 `libraries/ghc-bignum/Dummy.hs`
and `libraries/ghc-prim/Dummy.hs`. Cabal is pinned 3.17.0.1
`--offline`.

## Layout

- `e5-search/rsp-inventory.json` — zero hits
- `probes/A-stable-src-a`, `B-stable-src-b`, `NEG-diff-outputdir`
- `probes/comparison.json` — flags / hashed `-I`
- `proposal.md`, `conclusion.json`
