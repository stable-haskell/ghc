<!-- SPDX-License-Identifier: Apache-2.0 -->
# No live-recipe proposal (Cabal Dummy @rsp argv)

This is **not** a recipe change. It does **not** edit
`nix/native-ghc.nix` or `nix/cabal-e1-storedir-wrapper.py`.
E6/E7 remain **forbidden**. No native-ghc derivation build.

Goal 0020 stays **active**. Goal 0001 stays **blocked**.
`oracle/expected/0001/` is absent.

## Verdict

**No live-recipe knob.** The Cabal-generated GHC response-file argv
for Dummy was recovered. The hashed subset is `--builddir`-derived
`-I` / `-stubdir`/`-outputdir` / `-optP-include cabal_macros.h`.
Different source roots and TMPDIR do **not** change Dummy flags when
those output paths are identical. A different `--builddir` **does**.

E5 already rewrites `--builddir` to `$out/stageN` (E2). Both E5
`setup-config` trees record the same `$out` stage2 build path after
nonce normalization. This Cabal argv path therefore cannot be the
remaining every-`.hi` flags mismatch.

## E5 trees (FACT)

Zero surviving `*.rsp` / `ghc.rsp` under either E5 tree. Cabal 3.17
`withTempFileEx` uses `getTemporaryDirectory` and deletes the file
unless `--keep-temp-files` (`optKeepTempFiles` default false).

## Recovered argv (FACT, not setup-config inference)

Pinned cabal-install 3.17.0.1, known-good
`llniv2pm/bin/ghc`, GHC-source Dummy.hs (ghc-bignum src hash
`a0ab9e4268aa5e2cdb9ebff5488d04c5` matches E5 Dummy src; ghc-prim
Dummy as the second module). Temp wrapper logged raw argv, copied
`@ghc.rsp`, expanded it, injected `-fwrite-if-self-recomp-flags` on
compile only, then exec'd the real compiler. Real `$out` trees were
not written.

A and B: identical `--builddir` / `--store-dir`, different source
roots and TMPDIR.

- ghc-bignum Dummy flags both `a02cd9d2f8643cc04d8cfcc0380afeed`
- ghc-prim Dummy flags both `fe8ed25898719baafbee1d32e2057bcb`
- hashed `-I` / `-outputdir` / `-optP-include` all under the stable
  builddir, not under src or TMPDIR
- `-i.` is relative; extra `-i` paths are the same builddir
- no `-ghcversion-file`, no `-no_uuid`

NEG: different `--builddir`. Same Dummy src hashes. Flags change
(`3210d97c…` / `c64547e7…`). Hashed `-I`/`-outputdir` sit under
`…/neg/build/…`.

`-fwrite` dumps list those `--builddir` include paths in
`IfaceDynFlags` `includes:`.

## Why not propose `--builddir` again

E2 already maps `--builddir` to `$out`. A further rewrite cannot
explain two E5 realizations that already share that `$out` path in
`setup-config`. This slice **falsifies** source/tmp leakage through
Cabal Dummy argv. It does **not** name a new differing hashed input
on the E5 trees.

## Cheap falsifier

Same `--builddir` + different source/tmp → Dummy flags **must**
match. Different `--builddir` → Dummy flags **must** differ. If a
later slice claims sandbox source/tmp as the every-`.hi` flags
cause, this A/B pair rejects it without a compiler rebuild.

Do not proceed to E6/E7. Do not post-process `$out`.
