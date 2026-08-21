<!-- SPDX-License-Identifier: Apache-2.0 -->
# E5 `.hi` flags-hash root cause (read-only)

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent. Live recipe **not** edited.
No native-ghc rebuild. Check compiler **not** executed.
AC6 / I-063 are **not** weakened.

Known-good reader:
`/nix/store/llniv2pmphq6f86wqhg8iw8z48wl791x-ghc-jvm-native-oracle-9.14/bin/ghc`.
Preserved copy:
`.cache/forensics/9zx9g6p3wiz6bbnvzmcbwk20l3idpnf6-ghc-jvm-native-oracle-9.14`.

## Result

**No live-recipe proposal.** E6 and E7 are **falsified** as flags
closers. GHC 9.14 is deterministic for identical hashed argv.
The E5 sandbox strings that actually differ are **not** hashed.
The hashed Cabal `-I` / `-outputdir` paths that **are** hashed look
`$out`-stable in nonce-normalized `setup-config`.

See `proposal.md` and `conclusion.json`.

## Layout

- `sources/` pinned GHC 9.14 + Cabal 3.17 excerpts
- `show-iface/` raw + prefix-norm (`llniv2pm` / `9zx9g6p3` only) + diffs
- `setup-config/comparison.json`
- `probes/results.json` shared-`-outputdir` GHC 9.14 probes
- `collect.py` collector (not a recipe)

Prefix-norm placeholder: `$GHC_ORACLE_OUT`. Dummy dumps have no
output prefix, so norm still differs on the two hash lines.

## Method notes

A first probe pass used a unique `-outputdir` per case. That
contaminated every flags hash (`setStubDir` adds stub dir to
`includePaths`). That pass was **discarded**. The committed
`probes/results.json` uses one shared output dir, plus a dedicated
`-outputdir` pair.

Environment capture denied key/token/secret names. No check ghc.
No post-process of E5 artifacts.
