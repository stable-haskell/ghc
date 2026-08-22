<!-- SPDX-License-Identifier: Apache-2.0 -->
# P-DET-OPTP-STAGE2-CABAL-SYNTAX-HASKELL2010 semantic review (820000Z)

Isolated read-only adversarial review of `810000Z` proposal at parent `558612e`.

## Verdict

**MAY** wire semantic helper `a95fd399…` only (no capture env). **MUST NOT** wire here.

## Checklist

| Check | Result |
|-------|--------|
| Match sufficiency | PASS — probe requires Cabal library flags + Haskell2010-only + outputdir/odir + modules |
| Over-breadth | PASS with caveat — unrelated Haskell2010 app without `-fbuilding-cabal-package`/`-hide-all-packages` excluded |
| Source lookup semantics | PASS — skips `identify_source_dirs`; no module path resolution on match |
| Haskell2010 vs NoImplicitPrelude | PASS — mutual exclusion; existing NIP probe unchanged and tested |
| Shadow lifecycle/races | PASS — reuses reviewed `library_make_shadow_root`; concurrency tests pass |
| .hi determinism | UNKNOWN until wire — proposal does not alter GHC compile flags |
| stable-ghc-9.14 compatibility | PASS — helper-only change; no GHC pin |

## Caveats

- Falsifier requires supervised `.#native-ghc` build, not unit tests alone.
- 215-token fixture is synthetic replay; exact package-id count may differ in production while class matches.

## MUST NOT

- Wire before operator authorizes 820000Z MAY slice
- Enable capture env on semantic wire
- Merge Haskell2010 and NoImplicitPrelude probes
- `--rebuild` incomplete outs
- E6/E7, Goal completion, oracle/expected, push
