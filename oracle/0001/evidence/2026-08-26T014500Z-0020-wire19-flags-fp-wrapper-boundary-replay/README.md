<!-- SPDX-License-Identifier: Apache-2.0 -->
# 014500Z — Wire-19 flags-fp wrapper-boundary replay (Rev41)

Diagnostic only. Helper `84af39af…` (Revision 41). Drv `4wma2186…`.
No live recipe edit. No full build. No push.

## Verdict

**Dummy flags-fp pair reproduced.** Causal input named:
`fingerprintDynFlags` **includes** whose absolute strings embed realization
`$out` via Cabal **`-I$out/…`** and **`setStubDir(-outputdir/-stubdir)`**.

Rev41 wrap is **not** the differentiator: it only shadows `$out` `-optP` to
relative `.p-det-optp-out-stable/…`. Evidence-faithful wrap of identical
`1jsdhs6s…` LBI argv is byte-identical across `nix-16175` / `nix-42115`.

## Chain (ordinary Haskell module)

1. Cabal LBI `componentGhcOptions`+`renderGhcOptions` (011500Z argv).
2. Host farm: `$out/e4-host-ghc/bin/ghc` → `optp_out_stable.py --real-ghc … --out $out --`.
3. Branch **`h2010_library_make`** for `--make Dummy` + ghc-prim LBI.
4. Final argv: prepend `-fobject-determinism`; rewrite `-optP$out/…/cabal_macros.h`
   → `-optP.p-det-optp-out-stable/…/cabal_macros.h`; leave `-I`/`-outputdir` absolute.

## Controls

| Control | Result |
|---|---|
| Evidence-faithful wrap (cwd nonce only) | final argv identical |
| Shared writable `-outputdir` | identical FP |
| C5 full `$out` remap in argv | Dummy base+check FPs match |
| outdir family only | no check match |
| `-I` only | no check match |
| **outdir family + `-I`** | **Dummy pair match** |

## Hold

`fix_permitted` true for a **bounded** includes-path stabilization only after
failing-first tests. `retry_permitted` / `wire20_permitted` false until a tested fix.

## Hygiene (015500Z P1-02)

`controls/path-subset.json` and `controls/strict-one-var.json` were produced by
bounded supplemental one-var scripts during the 014500Z session (not by the
committed `run_wrapper_replay.py` C4/C5 path). Results are hashed in
`SHA256SUMS` and independently rechecked in the 015500Z review. Re-running
only `run_wrapper_replay.py` regenerates C4/C5 / shared-odir / evidence-faithful
argv captures, not the family-isolation JSONs.
