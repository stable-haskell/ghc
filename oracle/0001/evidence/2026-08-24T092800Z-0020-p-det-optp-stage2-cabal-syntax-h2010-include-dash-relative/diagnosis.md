<!-- SPDX-License-Identifier: Apache-2.0 -->
# include dash-relative — diagnosis (092800Z)

Bounded offline diagnosis of 082400Z stage2-host Cabal-syntax failure.

## Preserved production facts (082400Z)

| Field | Value |
|-------|--------|
| GHC error | `target …/capwlpx…-source/Cabal-syntax/-isrc is not a module…` |
| Cabal-syntax log | **4 lines** — no OptP stderr |
| Prior fix | 081200Z package-env verified (no `…/=-` in this wire) |

## Verified mechanism

1. **FACT:** Error path suffix is `{cabal-src-cwd}/-isrc`.

2. **VERIFIED offline** on base `b8c58f6f…`:
   - separate `-i` `-isrc` → `abs_val("-isrc")` → `{cwd}/-isrc`
   - attached `-i-isrc` → `-i` + `abs_val("-isrc")` → `-i{cwd}/-isrc`

3. **VERIFIED:** attached `-isrc` (remainder `src`) still → `-i{cwd}/src`.

## Fix (Revision 28 — live `11071dc8…`)

In `abs_val`, preserve relative values starting with `-` (after package-env
sentinels). Real non-dash relatives still absolutize.

No heavy build; H2010 production falsifier still unevaluated until next wire.
