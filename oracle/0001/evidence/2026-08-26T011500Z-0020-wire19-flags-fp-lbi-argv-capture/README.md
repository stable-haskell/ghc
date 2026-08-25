<!-- SPDX-License-Identifier: Apache-2.0 -->
# Wire-19 LBI argv capture diagnostic (011500Z)

Goal 0020 **active**. AC6 **false**. `fix_permitted` **false**.
No live recipe edit. No wire 20. No standing-auth retry. No full build. No push.

Parents: `001500Z` (P1 closed; argv missing); `002500Z` (cause unknown).

## Verdict

**Causal input still UNKNOWN.** Cabal `LocalBuildInfo` deserialize +
`componentGhcOptions`/`renderGhcOptions` recovered ordered library argv for
`ghc-prim` and `base` from preserved `setup-config` files, but:

1. **baseline and check LBI argv are byte-identical** (both embed out
   `1jsdhs6s…` build/`-optP-include` paths);
2. Dummy compile from that argv (with writable `-ohi`) produced flags FP
   `819089a1…`, matching **neither** wire-19 Dummy `d5aff65c…` nor
   `ad5e2fcd…`;
3. Therefore preserved LBI **cannot** falsifiably name the differing
   compile-time input between the two `4wma2186…` realizations.

## Setup replay (FACT — not viable)

| Item | Result |
|------|--------|
| Cabal | `cabal-install` 3.17.0.1 (`psw1xriwr…`) |
| setup-config header | `written by Cabal-3.17.0.1 using ghc-9.8` (Cabal `System.Info`) |
| LBI target compiler | `ghc-9.14` |
| ghc-prim/base Setup exe | **absent** |
| package sources in out | **absent** (sandbox only; pin at `vxm9dwf6…/libraries/…`) |
| timestamps | epoch-normalized (`1970-01-01`) — not ordering-useful |

Direct Setup/`cabal build` capture-only replay was **not** viable without mutating
paths or inventing a package layout. Fell through to Cabal-library LBI render.

## LBI capture (FACT)

Helper: `helper/RenderLbiArgv.hs` (Cabal-3.17.0.1 via oracle package DB).

| Package | argv count | modules | baseline≡check |
|---------|------------|---------|----------------|
| ghc-prim | 32 | 1 (`Dummy`) | **yes** |
| base | 35 | 241 (incl. `Prelude`) | **yes** |

Representative hashed members (ghc-prim):

- `-optP-include` `-optP…/build/autogen/cabal_macros.h` under `1jsdhs6s…`
- `-I` / `-outputdir` / `-stubdir` → same `…/ghc-prim-0.13.1/build`
- `-package-db` → `…/cabal-store/stage2/…/package.conf.d`
- `-XHaskell2010`

Artifacts: `captures/{baseline,check}/{ghc-prim,base}.{argv,meta,summary,modules,odir,iface-fields}.*`

## Fingerprint reproduction (FACT)

| Strategy | Result |
|----------|--------|
| Exact LBI argv | **fail** — cannot write `.hi` into read-only store outdir |
| Writable outdir redirect | FP `05bcb696…` — not wire-19; stub path contaminated |
| Keep LBI paths; `-ohi`/`-o` writable | FP `819089a1…` — **not** wire-19 Dummy/Prelude |

`opt_P` signature under `-ohi` strategy: `5122c11e…` (same class as 001500Z
preserved-macros-base probe). Detailed IfaceDynFlags present in micro dumps.

## Labels

- **FACT:** LBI argv recovered via Cabal; baseline≡check; Dummy FP not reproduced.
- **INFERENCE:** Compile-time DynFlags for at least one realization differed from
  the persisted LBI render (sandbox/`$out` path class still the leading
  hypothesis from 001500Z, but **unproven** here).
- **MISSING (smallest prerequisite):** compile-time argv/response-file capture
  from both realizations, or `-fwrite-if-self-recomp-flags` on the preserved
  wire-19 `.hi` files.

## AC6 / gates

AC6 false. `fix_permitted` false. No recipe edit authorized.
