<!-- SPDX-License-Identifier: Apache-2.0 -->
# Platform NoRegs argv + CPP `-I` order (133500Z)

Parent review: `132000Z` DO_NOT_IMPLEMENT (needed Platform CG argv + CPP `-I` order).
Method: **zero-heavy** — Cabal LBI render from preserved `setup-config`, optp dry-run,
bootstrap GHC 9.8.4 micro-probes. No whole-compiler rebuild.

## Facts

1. LBI argv for `ghc-9.14`: **no** `-I…/rts-headers…`; has `-package-id rts-headers-1.0.3`.
2. Absolute rts-headers path first appears in `rts-headers-1.0.3.conf` `include-dirs`.
3. optp shadows autogen/`cabal_macros.h`; leaves `-package-id rts-headers` untouched.
4. GHC 9.8.4: earlier cmdline `-I` wins; cmdline `-I` beats package `include-dirs` for
   `#include` / `addDependentFile` path.

## Inference

Extending `_is_materialize_include_suffix` alone is insufficient (no `-I` to rewrite).
**L1:** inject materialized `-I<SHADOW/rts-headers/include>` to replace UsageFile path
metadata only (same header bytes).

## Status

AC6 false. No fix yet. No Option A broaden. Awaiting L1 adversarial review.
