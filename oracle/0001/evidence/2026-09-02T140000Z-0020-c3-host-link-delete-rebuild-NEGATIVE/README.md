<!-- SPDX-License-Identifier: Apache-2.0 -->
# C3-HOST-LINK delete-and-rebuild: NEGATIVE result

**The link-order fix did not achieve reproducibility.** This package exists so
the refutation is committed alongside the first realization's success record,
not after it. The `100000Z` package records a valid first realization and
`harvest_proof_holds=true`; read on its own it would suggest progress toward
AC6. It is not.

## Result (FACT)

Same drv `y3gbgndn884r1f563wvzqjhyj58l660j-ghc-jvm-native-oracle-9.14.drv`,
same declared `$out` `yazzhana403rr18mkgi5939d83d2mjrr`, preserve → delete →
rebuild.

| subtree | first | second | |
| --- | --- | --- | --- |
| `bin` | `sha256-ayLUpjiPRHLVOYuKx5Y1FQ45kMgEPgey2gw8gZQ2LB8=` | `sha256-sdG1QG47rpwUxR4vYKrPb6EhRKMVha7RofwAZdPvk9s=` | differs |
| `lib` | `sha256-by64HkE1kw34Beda89UMpjGY2ZcEF2i2d9b7KknkBUU=` | `sha256-iTCbytiEeayCm3n7614P7qc9RAA8YzfM60NoPQxWjPc=` | differs |
| `share` | `sha256-M5QYdZ/kvANYIq3qk79oiz7i9GJ4PyU8wR6WQZxyzE0=` | same | equal |

`bin/ghc` `d1dfe946…` → `feb75525…`.

## What the fix did do (FACT)

Ten `OptPHostLinkSerialJobsTrace v1` lines on **both** realizations, all
`jobs_after=-j1`. `harvest_proof.py` gives `proof_holds=true` post-fix and
`false` pre-fix on the same 27 `Linking` lines and the same 8/19 split. Link
order is pinned. The output still varies, so link order was never a sufficient
theory of `bin/ghc`.

## Why (FACT / HYPOTHESIS)

Of 8,149 `.o`/`.a` compared, 7 differ; one is a **module** object,
`GHC/Cmm/Info/Build.o` (`df866a0b…` 193,656 B vs `80bdd894…` 193,336 B — primary
measurement in `2026-09-02T130000Z-0020-root2-build-o-primary-measurement/`).
The merged `HSghc-9.14.o` and `libHSghc-9.14.a` deltas are propagation from it;
ld64 is exonerated. Two Unique-order-dependent roots:

- **Root 1 (CONFIRMED)** `compiler/GHC/Tc/Gen/Export.hs:662` sorts export
  warnings with `Ord Name` → `nonDetCmpUnique`. Warnings are in the ABI
  fingerprint. Proxy: `proxy-root1-CONCLUSION.json`.
- **Root 2 (phenomenon FACT, mechanism HYPOTHESIS)** a Core simplifier
  join-point-vs-duplication flip. Not reproduced by opposed seeds:
  `proxy-root2-CONCLUSION.json`.

## Methodological findings (FACT)

- **Opposed `-dinitial-unique` seeds do not model `-j` unique nondeterminism.**
  They give clean gap-free sequences; a `--make -j` session shares one
  atomically-incremented supply, giving run-varying gaps. GHC's own determinism
  idiom (`determ002`–`determ022`) cannot see this class.
- **A zero-flip pair is not evidence of determinism.** Flip counts across pairs
  have been 0, 2 and ~5. One matching rebuild bounds a rate; it never
  establishes zero. This inference wrongly closed the root cause twice.
- **The `-j1` route is not cheaply pre-validated.** `j1-validation-CONCLUSION.json`
  is INCONCLUSIVE (`supports_j1_route: null`): 29 trials over three fixtures,
  zero flips under `-j`, so the fixture never reproduced the mechanism and
  bounds nothing. Optimization level was checked and is not the confound (real
  argv carries bare `-O`; batches ran `-O1`).

`ac6: false`. No push.
